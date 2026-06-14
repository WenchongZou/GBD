library(tidyverse)
library(ggplot2)

# ----------------------------------------------------------------------------
# 1. Data Loading and Preparation
# ----------------------------------------------------------------------------

data <- read.csv("原始数据.csv", stringsAsFactors = FALSE, encoding = "UTF-8")

# Filter: Both sexes, years 1990 & 2023
data_sub <- data %>%
  filter(sex_name == "Both", year %in% c(1990, 2023))

# Pivot to wide format: Number and Rate for 1990 and 2023
data_wide <- data_sub %>%
  pivot_wider(
    id_cols = c(measure_name, location_name, age_name),
    names_from = c(metric_name, year),
    values_from = val
  )

# Safety check for expected column names
expected_cols <- c("Number_1990", "Rate_1990", "Number_2023", "Rate_2023")
if (!all(expected_cols %in% names(data_wide))) {
  stop("Expected columns not found after pivot_wider. Please check metric_name and year values.")
}

# Derive age-group population and per-person rate from Number and Rate
data_wide <- data_wide %>%
  mutate(
    pop_1990  = ifelse(Rate_1990 == 0, 0, Number_1990 / (Rate_1990 / 100000)),
    pop_2023  = ifelse(Rate_2023 == 0, 0, Number_2023 / (Rate_2023 / 100000)),
    rate_1990 = Rate_1990 / 100000,
    rate_2023 = Rate_2023 / 100000
  )

# Age group order (12 groups)
age_order <- c(
  "40-44 years", "45-49 years", "50-54 years", "55-59 years",
  "60-64 years", "65-69 years", "70-74 years", "75-79 years",
  "80-84 years", "85-89 years", "90-94 years", "95+ years"
)

# ----------------------------------------------------------------------------
# 2. Das Gupta Decomposition Function (6-path average)
# ----------------------------------------------------------------------------
# Decomposes the change in absolute case counts between two time points
# into three components:
#   1. Population growth   — total population size change
#   2. Aging               — age-structure change
#   3. Epidemiological     — age-specific rate change
# ----------------------------------------------------------------------------

dasgupta_decompose <- function(N1, N2, r1, r2) {
  Cases1 <- sum(N1 * r1)
  Cases2 <- sum(N2 * r2)
  overall <- Cases2 - Cases1

  Tot1 <- sum(N1)
  Tot2 <- sum(N2)

  p1 <- N1 / Tot1
  p2 <- N2 / Tot2

  # Path 1: Population → Aging → Epidemiological
  pop1   <- (Tot2 - Tot1) * sum(p1 * r1)
  aging1 <- Tot2 * sum((p2 - p1) * r1)
  epi1   <- Tot2 * sum(p2 * (r2 - r1))

  # Path 2: Population → Epidemiological → Aging
  pop2   <- (Tot2 - Tot1) * sum(p1 * r1)
  epi2   <- Tot2 * sum(p1 * (r2 - r1))
  aging2 <- Tot2 * sum((p2 - p1) * r2)

  # Path 3: Aging → Population → Epidemiological
  aging3 <- Tot1 * sum((p2 - p1) * r1)
  pop3   <- (Tot2 - Tot1) * sum(p2 * r1)
  epi3   <- Tot2 * sum(p2 * (r2 - r1))

  # Path 4: Aging → Epidemiological → Population
  aging4 <- Tot1 * sum((p2 - p1) * r1)
  epi4   <- Tot1 * sum(p2 * (r2 - r1))
  pop4   <- (Tot2 - Tot1) * sum(p2 * r2)

  # Path 5: Epidemiological → Population → Aging
  epi5   <- Tot1 * sum(p1 * (r2 - r1))
  pop5   <- (Tot2 - Tot1) * sum(p1 * r2)
  aging5 <- Tot2 * sum((p2 - p1) * r2)

  # Path 6: Epidemiological → Aging → Population
  epi6   <- Tot1 * sum(p1 * (r2 - r1))
  aging6 <- Tot1 * sum((p2 - p1) * r2)
  pop6   <- (Tot2 - Tot1) * sum(p2 * r2)

  pop_effect   <- mean(c(pop1, pop2, pop3, pop4, pop5, pop6))
  aging_effect <- mean(c(aging1, aging2, aging3, aging4, aging5, aging6))
  epi_effect   <- mean(c(epi1, epi2, epi3, epi4, epi5, epi6))

  pop_pct   <- pop_effect   / overall * 100
  aging_pct <- aging_effect / overall * 100
  epi_pct   <- epi_effect   / overall * 100

  return(list(
    overall         = overall,
    population      = pop_effect,
    aging           = aging_effect,
    epidemiological = epi_effect,
    population_pct  = pop_pct,
    aging_pct       = aging_pct,
    epidemiological_pct = epi_pct
  ))
}

# ----------------------------------------------------------------------------
# 3. Run Decomposition for All Measures and Locations
# ----------------------------------------------------------------------------

measures  <- unique(data_wide$measure_name)
locations <- unique(data_wide$location_name)

results_list <- list()

for (meas in measures) {
  for (loc in locations) {

    group <- data_wide %>%
      filter(measure_name == meas, location_name == loc) %>%
      mutate(age_name = factor(age_name, levels = age_order)) %>%
      arrange(age_name) %>%
      filter(!is.na(pop_1990), !is.na(pop_2023), !is.na(rate_1990), !is.na(rate_2023))

    if (nrow(group) == 12) {
      res <- dasgupta_decompose(
        N1 = group$pop_1990,
        N2 = group$pop_2023,
        r1 = group$rate_1990,
        r2 = group$rate_2023
      )

      results_list[[length(results_list) + 1]] <- data.frame(
        measure             = meas,
        location            = loc,
        overall             = res$overall,
        population          = res$population,
        aging               = res$aging,
        epidemiological     = res$epidemiological,
        population_pct      = res$population_pct,
        aging_pct           = res$aging_pct,
        epidemiological_pct = res$epidemiological_pct
      )
    }
  }
}

results_df <- bind_rows(results_list)

# Standardize measure names
results_df <- results_df %>%
  mutate(measure = case_when(
    measure == "Deaths" ~ "Mortality",
    measure == "DALYs (Disability-Adjusted Life Years)" ~ "DALYs",
    TRUE ~ measure
  ))

# Reorder for display
results_df$location <- factor(results_df$location,
                                levels = c("Global", "G20", "China"))
results_df$measure  <- factor(results_df$measure,
                             levels = c("DALYs", "Mortality", "Incidence", "Prevalence"))
results_df <- results_df %>% arrange(measure, location)

# ----------------------------------------------------------------------------
# 4. Export Results (Absolute Counts + Percentage)
# ----------------------------------------------------------------------------

write.csv(results_df %>%
            select(measure, location, overall, population, aging, epidemiological),
          "decomposition_absolute_counts.csv", row.names = FALSE)

write.csv(results_df %>%
            select(measure, location, population_pct, aging_pct, epidemiological_pct),
          "decomposition_percentage.csv", row.names = FALSE)

print("Decomposition results saved:")
print(results_df %>%
        select(measure, location, overall, population, aging, epidemiological,
               population_pct, aging_pct, epidemiological_pct))

# ----------------------------------------------------------------------------
# 5. Visualization — Individual Measure Plots
# ----------------------------------------------------------------------------
# Color scheme:
#   Population growth      → #ED7D31 (Orange)
#   Aging                  → #C0392B (Red)
#   Epidemiological change → #4472C4 (Deep Blue)
# ----------------------------------------------------------------------------

plot_data <- results_df %>%
  select(measure, location, population, aging, epidemiological) %>%
  pivot_longer(
    cols = c(population, aging, epidemiological),
    names_to = "factor",
    values_to = "contribution"
  )

plot_data$factor <- factor(plot_data$factor,
                           levels = c("population", "aging", "epidemiological"),
                           labels = c("Population growth", "Aging",
                                      "Epidemiological change"))

colors <- c(
  "Population growth"      = "#ED7D31",
  "Aging"                  = "#C0392B",
  "Epidemiological change" = "#4472C4"
)

# Define single-measure plotting function
plot_single_measure <- function(meas) {
  plot_data %>%
    filter(measure == meas) %>%
    ggplot(aes(x = location, y = contribution, fill = factor)) +
    geom_bar(stat = "identity", position = "stack", width = 0.65,
             color = "white", linewidth = 0.2) +
    scale_fill_manual(values = colors, name = "Decomposition factor") +
    labs(
      title = paste0("Decomposition of ", meas, " burden (1990–2023)"),
      subtitle = "Global, G20 countries, and China",
      x = NULL,
      y = "Absolute change in number of cases"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle    = element_text(size = 11, hjust = 0.5, color = "gray40"),
      axis.text.x      = element_text(size = 11, color = "black"),
      axis.text.y      = element_text(size = 10, color = "black"),
      axis.title.y     = element_text(size = 11, face = "bold", color = "black"),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold", size = 10),
      legend.text      = element_text(size = 10),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      plot.margin      = margin(10, 10, 10, 10)
    )
}

# Generate and save individual plots for each measure
measure_list <- c("DALYs", "Mortality", "Incidence", "Prevalence")

for (meas in measure_list) {
  p <- plot_single_measure(meas)

  # Save PNG (300 dpi) and PDF
  ggsave(
    filename = paste0(meas, "_decomposition.png"),
    plot = p,
    width = 8, height = 5, dpi = 300, bg = "white"
  )
  ggsave(
    filename = paste0(meas, "_decomposition.pdf"),
    plot = p,
    width = 8, height = 5
  )
}

# ----------------------------------------------------------------------------
# 6. Completion Message
# ----------------------------------------------------------------------------

cat("
========== DECOMPOSITION ANALYSIS COMPLETE ==========
")
cat("Output files:
")
cat("  1. decomposition_absolute_counts.csv  — Absolute number contributions
")
cat("  2. decomposition_percentage.csv       — Percentage contributions
")
cat("  3. DALYs_decomposition.png/.pdf     — DALYs stacked bar chart
")
cat("  4. Mortality_decomposition.png/.pdf  — Mortality stacked bar chart
")
cat("  5. Incidence_decomposition.png/.pdf  — Incidence stacked bar chart
")
cat("  6. Prevalence_decomposition.png/.pdf — Prevalence stacked bar chart
")
cat("=====================================================
")
