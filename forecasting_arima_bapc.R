library(dplyr)
library(tidyr)
library(forecast)
library(tseries)
library(bapc)
library(INLA)
library(cowplot)

# NOTE: If INLA is not installed, run:
# install.packages("INLA", repos = "https://inla.r-inla-download.org/R/stable", dep = TRUE)

# ---- 1. Setup directories and parameters ----
input_dir  <- "./data/processed"
output_dir <- "./results"
fig_dir    <- "./figures"
for(d in c(output_dir, fig_dir, paste0(fig_dir, "/diagnostics"))) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

HORIZON    <- 27
START_YEAR <- 1990
END_YEAR   <- 2023
MEASURES   <- c("DALYs", "Deaths", "Incidence", "Prevalence")
LOCATIONS  <- c("China", "G20 overall")

# Metric labels for plotting (must match Figure 7 order: DALY, mortality, incidence, prevalence)
METRIC_LABELS <- c(
  "DALYs"      = "Age-standardized DALY rate",
  "Deaths"     = "Age-standardized mortality rate",
  "Incidence"  = "Age-standardized incidence rate",
  "Prevalence" = "Age-standardized prevalence rate"
)

# WHO 2000-2025 standard weights for >=40 (renormalized)
WHO_WEIGHTS <- c(
  "40-44" = 7000, "45-49" = 7000, "50-54" = 7000, "55-59" = 6000,
  "60-64" = 6000, "65-69" = 6000, "70-74" = 5000, "75-79" = 4000,
  "80-84" = 3000, "85-89" = 2000, "90-94" = 1000, "95+"   = 500
)
WHO_WEIGHTS <- WHO_WEIGHTS / sum(WHO_WEIGHTS)

# ---- 2. Load data ----
asr_file <- file.path(input_dir, "asr_china_g20_1990_2023.csv")
if(!file.exists(asr_file)) stop("ASR data not found. Run 01_GBD_data_preparation.R first.")
asr_data <- read.csv(asr_file, stringsAsFactors = FALSE)

if(!"Both" %in% unique(asr_data$sex)) {
  asr_both <- asr_data %>%
    filter(sex %in% c("Male", "Female")) %>%
    group_by(location, year, measure) %>%
    summarise(
      asr = weighted.mean(asr, total_pop, na.rm = TRUE),
      asr_lower = weighted.mean(asr_lower, total_pop, na.rm = TRUE),
      asr_upper = weighted.mean(asr_upper, total_pop, na.rm = TRUE),
      total_cases = sum(total_cases, na.rm = TRUE),
      total_pop = sum(total_pop, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(sex = "Both")
} else {
  asr_both <- asr_data %>% filter(sex == "Both")
}

gbd_long_file <- file.path(input_dir, "gbd_40plus_long.csv")
if(!file.exists(gbd_long_file)) stop("Age-stratified data not found. Run 01_GBD_data_preparation.R first.")
gbd_long <- read.csv(gbd_long_file, stringsAsFactors = FALSE)

# ---- 3. ARIMA with multi-level CIs ----
run_arima <- function(df, measure_name, location_name) {
  df <- df %>% arrange(year)
  ts_vec <- ts(df$asr, start = START_YEAR, frequency = 1)
  yrs <- df$year; n <- length(ts_vec)

  cat("
[ARIMA]", location_name, "-", measure_name, "
")
  cat("  Observations:", n, "(", min(yrs), "-", max(yrs), ")
")

  adf_res <- adf.test(ts_vec, k = trunc((n - 1)^(1/3)))
  cat("  ADF p-value:", format(adf_res$p.value, digits = 3, scientific = TRUE), "
")

  fit <- auto.arima(ts_vec, seasonal = FALSE, stepwise = FALSE,
                    approximation = FALSE, ic = "aic", trace = FALSE)
  p <- fit$arma[1]; d <- fit$arma[6]; q <- fit$arma[2]
  model_str <- paste0("ARIMA(", p, ",", d, ",", q, ")")
  cat("  Model:", model_str, "| AIC:", round(fit$aic, 1), "| BIC:", round(fit$bic, 1), "
")

  lb_res <- Box.test(residuals(fit), lag = 10, type = "Ljung-Box", fitdf = p + q)
  cat("  Ljung-Box p:", format(lb_res$p.value, digits = 3), "
")

  # Q-Q plot
  qq_file <- file.path(fig_dir, "diagnostics",
                       paste0("QQ_", gsub(" ", "_", location_name), "_", gsub(" ", "_", measure_name), ".png"))
  png(qq_file, width = 800, height = 600, res = 120)
  qqnorm(residuals(fit), main = paste("Q-Q:", location_name, "-", measure_name))
  qqline(residuals(fit), col = "red")
  dev.off()

  # Multi-level forecasts: 50%, 80%, 95% in one call
  fc <- forecast(fit, h = HORIZON, level = c(50, 80, 95))
  fc_years <- (END_YEAR + 1):(END_YEAR + HORIZON)

  fc_df <- data.frame(
    year = fc_years,
    location = location_name,
    measure = measure_name,
    model = "ARIMA",
    point = as.numeric(fc$mean),
    lower_95 = as.numeric(fc$lower[, 3]),
    upper_95 = as.numeric(fc$upper[, 3]),
    lower_80 = as.numeric(fc$lower[, 2]),
    upper_80 = as.numeric(fc$upper[, 2]),
    lower_50 = as.numeric(fc$lower[, 1]),
    upper_50 = as.numeric(fc$upper[, 1])
  )

  # Back-testing (same as before)
  mape_bt <- max_err_bt <- ci_cover_bt <- NA
  if(n >= 34) {
    train_ts <- ts(ts_vec[1:29], start = START_YEAR, frequency = 1)
    test_actual <- as.numeric(ts_vec[30:34])
    fit_bt <- auto.arima(train_ts, seasonal = FALSE, stepwise = FALSE,
                         approximation = FALSE, ic = "aic")
    fc_bt <- forecast(fit_bt, h = 5)
    pred_bt <- as.numeric(fc_bt$mean)
    mape_bt <- mean(abs((test_actual - pred_bt) / test_actual), na.rm = TRUE) * 100
    max_err_bt <- max(abs((test_actual - pred_bt) / test_actual), na.rm = TRUE) * 100
    ci_cover_bt <- all(test_actual >= as.numeric(fc_bt$lower[, 1]) &
                       test_actual <= as.numeric(fc_bt$upper[, 1]))
    cat("  Time-split MAPE:", round(mape_bt, 2), "% | MaxErr:", round(max_err_bt, 2), "%
")
  }

  rolling_mapes <- c(); ci_covers <- c()
  if(n >= 29) {
    for(i in 1:6) {
      start_tr <- i; end_tr <- i + 23; start_te <- end_tr + 1; end_te <- min(start_te + 4, n)
      if(end_te > n) break
      train_roll <- ts(ts_vec[start_tr:end_tr], start = START_YEAR + start_tr - 1, frequency = 1)
      test_roll <- as.numeric(ts_vec[start_te:end_te])
      fit_roll <- auto.arima(train_roll, seasonal = FALSE, stepwise = FALSE,
                             approximation = FALSE, ic = "aic")
      fc_roll <- forecast(fit_roll, h = length(test_roll))
      pred_roll <- as.numeric(fc_roll$mean)
      mape_roll <- mean(abs((test_roll - pred_roll) / test_roll), na.rm = TRUE) * 100
      rolling_mapes <- c(rolling_mapes, mape_roll)
      ci_cover <- all(test_roll >= as.numeric(fc_roll$lower[, 1]) & test_roll <= as.numeric(fc_roll$upper[, 1]))
      ci_covers <- c(ci_covers, ci_cover)
    }
    cat("  Rolling MAPE (mean):", round(mean(rolling_mapes, na.rm = TRUE), 2), "%
")
    cat("  Rolling MAPE (max):", round(max(rolling_mapes, na.rm = TRUE), 2), "%
")
  }

  list(location = location_name, measure = measure_name, model = model_str,
       aic = fit$aic, bic = fit$bic, adf_p = adf_res$p.value, ljung_box_p = lb_res$p.value,
       backtest_mape = mape_bt, backtest_max_err = max_err_bt, backtest_ci_cover = ci_cover_bt,
       rolling_mape_mean = ifelse(length(rolling_mapes) == 0, NA, mean(rolling_mapes, na.rm = TRUE)),
       rolling_mape_max = ifelse(length(rolling_mapes) == 0, NA, max(rolling_mapes, na.rm = TRUE)),
       rolling_ci_cover = ifelse(length(ci_covers) == 0, NA, sum(ci_covers, na.rm = TRUE)),
       n_rolling_rounds = length(rolling_mapes),
       forecast = fc_df,
       fitted = data.frame(year = yrs, fitted = as.numeric(fitted(fit)), residuals = as.numeric(residuals(fit)))
  )
}

# ---- 4. BAPC with multi-level CIs ----
run_bapc <- function(cases_df, measure_name, location_name) {
  cat("
[BAPC]", location_name, "-", measure_name, "
")

  df <- cases_df %>%
    mutate(age_group = factor(age_group, levels = names(WHO_WEIGHTS))) %>%
    arrange(year, age_group)

  age_levels <- levels(df$age_group); years <- sort(unique(df$year))
  n_age <- length(age_levels); n_yr <- length(years)

  cases_mat <- matrix(0, nrow = n_age, ncol = n_yr, dimnames = list(age_levels, years))
  pop_mat <- matrix(0, nrow = n_age, ncol = n_yr, dimnames = list(age_levels, years))
  for(i in seq_len(nrow(df))) {
    a <- as.character(df$age_group[i]); y <- as.character(df$year[i])
    if(a %in% age_levels && y %in% years) { cases_mat[a, y] <- df$cases[i]; pop_mat[a, y] <- df$population[i] }
  }
  pop_mat[pop_mat == 0] <- 0.5

  fit <- bapc(cases = cases_mat, population = pop_mat,
              secondDiffTrend = TRUE, secondDiffAge = TRUE,
              lenAge = n_age, lenPeriod = n_yr + HORIZON, forecast = HORIZON)
  pred <- predict(fit)

  # Validate prediction dimensions
  stopifnot(
    "pred$mean must have n_age rows" = nrow(pred$mean) == n_age,
    "pred$mean must have n_yr + HORIZON columns" = ncol(pred$mean) == n_yr + HORIZON
  )

  # Extract age-specific predictions for forecast period
  pred_mean  <- pred$mean[, (n_yr + 1):(n_yr + HORIZON), drop = FALSE]
  pred_sd    <- pred$sd[,   (n_yr + 1):(n_yr + HORIZON), drop = FALSE]

  w <- WHO_WEIGHTS[age_levels]; w <- w / sum(w)

  # Age-standardize: weighted mean and approximate weighted SD
  asr_mean <- apply(pred_mean, 2, function(x) sum(x * w))
  asr_sd   <- apply(pred_sd,   2, function(x) sqrt(sum((x * w)^2)))  # approximate

  fc_years <- (END_YEAR + 1):(END_YEAR + HORIZON)

  # Multi-level CIs from normal approximation
  fc_df <- data.frame(
    year = fc_years, location = location_name, measure = measure_name, model = "BAPC",
    point = asr_mean,
    lower_95 = asr_mean - 1.96 * asr_sd,
    upper_95 = asr_mean + 1.96 * asr_sd,
    lower_80 = asr_mean - 1.28 * asr_sd,
    upper_80 = asr_mean + 1.28 * asr_sd,
    lower_50 = asr_mean - 0.67 * asr_sd,
    upper_50 = asr_mean + 0.67 * asr_sd
  )

  # Posterior predictive checks (in-sample)
  in_mean <- pred$mean[, 1:n_yr, drop = FALSE]
  in_sd   <- pred$sd[,   1:n_yr, drop = FALSE]
  obs_asr <- apply(cases_mat / pop_mat * 100000, 2, function(x) sum(x * w))
  prd_asr <- apply(in_mean, 2, function(x) sum(x * w))
  prd_sd  <- apply(in_sd,   2, function(x) sqrt(sum((x * w)^2)))
  pp_pvals <- pnorm(obs_asr, mean = prd_asr, sd = prd_sd)

  cat("  PP p-values range:", round(min(pp_pvals, na.rm = TRUE), 3), "-",
      round(max(pp_pvals, na.rm = TRUE), 3), "
")
  cat("  p-values in [0.42, 0.58]:", sum(pp_pvals >= 0.42 & pp_pvals <= 0.58, na.rm = TRUE),
      "/", length(pp_pvals), "
")

  list(location = location_name, measure = measure_name, model = "BAPC_RW2_INLA",
       pp_pval_min = min(pp_pvals, na.rm = TRUE), pp_pval_max = max(pp_pvals, na.rm = TRUE),
       pp_pval_median = median(pp_pvals, na.rm = TRUE), forecast = fc_df)
}

# ---- 5. Execute ARIMA ----
cat("
========================================
")
cat("ARIMA FORECASTING
")
cat("========================================
")

arima_results <- list()
for(loc in LOCATIONS) {
  for(meas in MEASURES) {
    sub <- asr_both %>% filter(location == loc, measure == meas)
    if(nrow(sub) >= 20) {
      arima_results[[paste(loc, meas, sep = "_")]] <- run_arima(sub, meas, loc)
    }
  }
}

arima_diag <- do.call(rbind, lapply(arima_results, function(x) {
  data.frame(location = x$location, measure = x$measure, model = x$model,
             AIC = round(x$aic, 1), BIC = round(x$bic, 1),
             ADF_p = format(x$adf_p, digits = 3, scientific = TRUE),
             LjungBox_p = format(x$ljung_box_p, digits = 3),
             Backtest_MAPE = round(x$backtest_mape, 2),
             Backtest_MaxErr = round(x$backtest_max_err, 2),
             Rolling_MAPE_mean = round(x$rolling_mape_mean, 2),
             Rolling_MAPE_max = round(x$rolling_mape_max, 2))
}))
write.csv(arima_diag, file.path(output_dir, "arima_model_diagnostics.csv"), row.names = FALSE)
cat("
[OK] ARIMA diagnostics saved.
")

# ---- 6. Execute BAPC ----
cat("
========================================
")
cat("BAPC FORECASTING
")
cat("========================================
")

bapc_results <- list()
for(loc in LOCATIONS) {
  for(meas in MEASURES) {
    sub <- gbd_long %>% filter(location == loc, measure == meas, sex == "Both") %>%
      select(age_group, year, cases = val, population)
    if(nrow(sub) > 100) {
      bapc_results[[paste(loc, meas, sep = "_")]] <- run_bapc(sub, meas, loc)
    }
  }
}

bapc_diag <- do.call(rbind, lapply(bapc_results, function(x) {
  data.frame(location = x$location, measure = x$measure, model = x$model,
             PP_pval_min = round(x$pp_pval_min, 3), PP_pval_max = round(x$pp_pval_max, 3),
             PP_pval_median = round(x$pp_pval_median, 3))
}))
write.csv(bapc_diag, file.path(output_dir, "bapc_model_diagnostics.csv"), row.names = FALSE)
cat("
[OK] BAPC diagnostics saved.
")

# ---- 7. Combine data ----
hist_df <- asr_both %>%
  select(year, location, measure, asr) %>%
  mutate(model = "Observed", lower_95 = NA, upper_95 = NA, lower_80 = NA, upper_80 = NA,
         lower_50 = NA, upper_50 = NA) %>%
  rename(point = asr)

all_fc <- bind_rows(
  hist_df,
  bind_rows(lapply(arima_results, function(x) x$forecast)),
  bind_rows(lapply(bapc_results, function(x) x$forecast))
)
write.csv(all_fc, file.path(output_dir, "forecasts_to_2050.csv"), row.names = FALSE)

# Pre-bind all predictions for efficient plotting
arima_fc_all <- bind_rows(lapply(arima_results, function(x) x$forecast))
bapc_fc_all  <- bind_rows(lapply(bapc_results, function(x) x$forecast))

# ---- 8. Visualization: Replicate Figure 7 layout ----
# Color scheme matching the figure
COL_OBS  <- "black"
COL_PRED <- "#1f4e79"
RIBBON_COLS <- c("95" = "#d6e4f0", "80" = "#8ab6d6", "50" = "#4a90c2")

# Function to draw one metric subplot
plot_metric <- function(data_hist, data_pred, y_title) {

  # Combine observed + predicted for continuous line
  line_data <- bind_rows(
    data_hist %>% select(year, point) %>% mutate(type = "obs"),
    data_pred %>% select(year, point) %>% mutate(type = "pred")
  )

  ggplot() +
    # Multi-layer ribbons (outer to inner)
    geom_ribbon(data = data_pred, aes(x = year, ymin = lower_95, ymax = upper_95),
                fill = RIBBON_COLS["95"], alpha = 0.6) +
    geom_ribbon(data = data_pred, aes(x = year, ymin = lower_80, ymax = upper_80),
                fill = RIBBON_COLS["80"], alpha = 0.6) +
    geom_ribbon(data = data_pred, aes(x = year, ymin = lower_50, ymax = upper_50),
                fill = RIBBON_COLS["50"], alpha = 0.6) +
    # Prediction line
    geom_line(data = data_pred, aes(x = year, y = point), color = COL_PRED, linewidth = 0.7) +
    # Observed line + points
    geom_line(data = data_hist, aes(x = year, y = point), color = COL_OBS, linewidth = 0.5) +
    geom_point(data = data_hist, aes(x = year, y = point), color = COL_OBS, size = 0.8) +
    # Vertical separator
    geom_vline(xintercept = END_YEAR + 0.5, linetype = "dashed", color = "grey60", linewidth = 0.3) +
    # Labels
    labs(title = y_title, x = "Period", y = NULL) +
    scale_x_continuous(breaks = seq(1990, 2050, 10), expand = c(0, 0)) +
    coord_cartesian(xlim = c(START_YEAR, END_YEAR + HORIZON)) +
    theme_minimal(base_size = 10) +
    theme(
      plot.title = element_text(size = 10, face = "bold", hjust = 0.5, margin = margin(b = 4)),
      axis.title.x = element_text(size = 9, color = "grey30"),
      axis.text = element_text(size = 8, color = "grey30"),
      panel.grid.major = element_line(color = "grey90", linewidth = 0.2),
      panel.grid.minor = element_blank(),
      plot.margin = margin(4, 4, 4, 4)
    )
}

# Function to assemble one big panel (2x2 grid for one location-model combo)
make_big_panel <- function(loc, mod, panel_title) {

  # Get observed data for this location
  hist_sub <- hist_df %>% filter(location == loc)

  # Get predicted data for this location-model (use pre-bound data)
  if(mod == "ARIMA") {
    pred_sub <- arima_fc_all %>% filter(location == loc)
  } else {
    pred_sub <- bapc_fc_all %>% filter(location == loc)
  }

  # Generate 4 subplots in Figure 7 order: DALYs, Deaths, Incidence, Prevalence
  plots <- list()
  for(meas in MEASURES) {
    h <- hist_sub %>% filter(measure == meas)
    p <- pred_sub %>% filter(measure == meas)
    plots[[meas]] <- plot_metric(h, p, METRIC_LABELS[meas])
  }

  # Arrange 2x2
  inner_grid <- plot_grid(
    plots[["DALYs"]], plots[["Deaths"]],
    plots[["Incidence"]], plots[["Prevalence"]],
    ncol = 2, align = "hv", axis = "tblr"
  )

  # Add panel title
  panel <- ggdraw(inner_grid) +
    draw_label(panel_title, x = 0.5, y = 0.98, size = 14, fontface = "bold")

  panel
}

# ---- 9. Generate 4 big panels ----
panel_A <- make_big_panel("China", "ARIMA", "ARIMA China")
panel_B <- make_big_panel("G20 overall", "ARIMA", "ARIMA G20")
panel_C <- make_big_panel("China", "BAPC", "BAPC China")
panel_D <- make_big_panel("G20 overall", "BAPC", "BAPC G20")

# Combine into final Figure 7 (2x2 layout of big panels)
fig7 <- plot_grid(panel_A, panel_B, panel_C, panel_D, ncol = 2, align = "hv")

# Add overall figure labels A, B, C, D
fig7_labeled <- ggdraw(fig7) +
  draw_label("A", x = 0.02, y = 0.98, size = 18, fontface = "bold") +
  draw_label("B", x = 0.52, y = 0.98, size = 18, fontface = "bold") +
  draw_label("C", x = 0.02, y = 0.48, size = 18, fontface = "bold") +
  draw_label("D", x = 0.52, y = 0.48, size = 18, fontface = "bold")

# Save high-resolution figure
ggsave(file.path(fig_dir, "Figure7_forecast_trajectories.png"), fig7_labeled,
       width = 16, height = 18, dpi = 300, bg = "white")

# Also save a single-panel version for quick inspection
for(loc in LOCATIONS) {
  for(mod in c("ARIMA", "BAPC")) {
    p <- make_big_panel(loc, mod, paste(mod, loc))
    fname <- file.path(fig_dir, paste0("Figure7_", gsub(" ", "_", loc), "_", mod, ".png"))
    ggsave(fname, p, width = 10, height = 10, dpi = 300, bg = "white")
  }
}

# ---- 10. Summary table ----
summary_2050 <- all_fc %>%
  filter(year %in% c(1990, 2023, 2050)) %>%
  group_by(location, measure, model) %>%
  summarise(
    val_1990 = point[which(year == 1990)[1]],
    val_2023 = point[which(year == 2023)[1]],
    val_2050 = point[which(year == 2050)[1]],
    .groups = "drop"
  ) %>%
  mutate(change_1990_2050_pct = round((val_2050 - val_1990) / val_1990 * 100, 1))
write.csv(summary_2050, file.path(output_dir, "forecast_summary_1990_2050.csv"), row.names = FALSE)

cat("
========================================
")
cat("FORECASTING COMPLETE
")
cat("========================================
")
cat("  Figure 7:", file.path(fig_dir, "Figure7_forecast_trajectories.png"), "
")
cat("  Summary:", file.path(output_dir, "forecast_summary_1990_2050.csv"), "
")
