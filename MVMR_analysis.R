setwd("D:/HENAN/10月/AD/")
library(TwoSampleMR)
library(MendelianRandomization)
library(MVMR)
library(dplyr)

exposure_ids <- c(
  "ieu-a-1239",
  "ebi-a-GCST006250",
  "ieu-b-4808",
  "ieu-a-832",
  "ukb-b-6066"
)

exposure_names <- c(
  "Years of schooling",
  "Intelligence",
  "25-hydroxyvitamin D",
  "Rheumatoid arthritis",
  "Tea intake"
)

outcome_id <- "ieu-a-297"
n_exp <- length(exposure_ids)

mv_exposure_dat <- mv_extract_exposures(
  id_exposure = exposure_ids,
  clump = TRUE,
  clump_r2 = 0.001,
  clump_kb = 10000,
  pval_threshold = 5e-08
)

save(mv_exposure_dat, file = "MVMR_exposure_data.Rdata")
write.csv(mv_exposure_dat, "MVMR_exposure_data.csv", row.names = FALSE)

outcome_dat <- extract_outcome_data(
  snps = unique(mv_exposure_dat$SNP),
  outcomes = outcome_id,
  proxies = FALSE,
  maf_threshold = 0.01
)

save(outcome_dat, file = "MVMR_outcome_data.Rdata")
write.csv(outcome_dat, "MVMR_outcome_data.csv", row.names = FALSE)

mv_harmonised_dat <- mv_harmonise_data(
  exposure_dat = mv_exposure_dat,
  outcome_dat = outcome_dat,
  harmonise_strictness = 2
)

save(mv_harmonised_dat, file = "MVMR_harmonised_data.Rdata")

mv_ivw <- mv_multiple(
  mv_harmonised_dat,
  pval_threshold = 1,
  intercept = FALSE,
  instrument_specific = FALSE
)

mv_egger <- mv_multiple(
  mv_harmonised_dat,
  pval_threshold = 1,
  intercept = TRUE,
  instrument_specific = FALSE
)

mv_mr_input <- dat_to_MRInput(mv_harmonised_dat)

mv_lasso_result <- mr_mvlasso(
  object = mv_mr_input,
  distribution = "normal",
  alpha = 0.05,
  lambda = seq(0, 1, by = 0.01)
)

mv_median_result <- mr_mvmedian(
  object = mv_mr_input,
  distribution = "normal",
  alpha = 0.05
)

exposure_list <- lapply(exposure_ids, function(id) {
  subset(mv_harmonised_dat, exposure == id)
})
names(exposure_list) <- exposure_ids

common_snps <- Reduce(intersect, lapply(exposure_list, function(x) x$SNP))
n_snps <- length(common_snps)

betaX <- matrix(NA, nrow = n_snps, ncol = n_exp)
seX   <- matrix(NA, nrow = n_snps, ncol = n_exp)
colnames(betaX) <- colnames(seX) <- exposure_names

for (i in 1:n_exp) {
  tmp <- exposure_list[[i]][match(common_snps, exposure_list[[i]]$SNP), ]
  betaX[, i] <- tmp$beta.exposure
  seX[, i]   <- tmp$se.exposure
}

betaY <- tmp$beta.outcome
seY   <- tmp$se.outcome

mvmr_input <- list(betaX = betaX, betaY = betaY, seX = seX, seY = seY)

mvmr_ivw <- ivw_mvmr(r_input = mvmr_input)
mvmr_egger <- egger_mvmr(r_input = mvmr_input)
mvmr_lasso <- lasso_mvmr(r_input = mvmr_input, nboot = 1000)
mvmr_median <- median_mvmr(r_input = mvmr_input, nboot = 1000)

ivw_results <- mv_ivw$result %>%
  mutate(method = "MVMR-IVW", OR = exp(b), CI_lower = exp(b - 1.96 * se), CI_upper = exp(b + 1.96 * se)) %>%
  select(exposure, method, nsnp, b, se, pval, OR, CI_lower, CI_upper)

egger_results <- mv_egger$result %>%
  mutate(method = "MVMR-Egger", OR = exp(b), CI_lower = exp(b - 1.96 * se), CI_upper = exp(b + 1.96 * se)) %>%
  select(exposure, method, nsnp, b, se, pval, OR, CI_lower, CI_upper)

lasso_df <- data.frame(
  exposure = exposure_names,
  method = "MVMR-LASSO",
  nsnp = n_snps,
  b = as.numeric(mv_lasso_result@Estimate),
  se = as.numeric(mv_lasso_result@StdError),
  pval = as.numeric(mv_lasso_result@Pvalue),
  OR = exp(as.numeric(mv_lasso_result@Estimate)),
  CI_lower = exp(as.numeric(mv_lasso_result@Estimate) - 1.96 * as.numeric(mv_lasso_result@StdError)),
  CI_upper = exp(as.numeric(mv_lasso_result@Estimate) + 1.96 * as.numeric(mv_lasso_result@StdError))
)

median_df <- data.frame(
  exposure = exposure_names,
  method = "MVMR-Median",
  nsnp = n_snps,
  b = as.numeric(mv_median_result@Estimate),
  se = as.numeric(mv_median_result@StdError),
  pval = as.numeric(mv_median_result@Pvalue),
  OR = exp(as.numeric(mv_median_result@Estimate)),
  CI_lower = exp(as.numeric(mv_median_result@Estimate) - 1.96 * as.numeric(mv_median_result@StdError)),
  CI_upper = exp(as.numeric(mv_median_result@Estimate) + 1.96 * as.numeric(mv_median_result@StdError))
)

mvmr_ivw_df <- data.frame(
  exposure = exposure_names, method = "MVMR-IVW (MVMR pkg)", nsnp = n_snps,
  b = mvmr_ivw$coef, se = mvmr_ivw$se, pval = mvmr_ivw$pval,
  OR = exp(mvmr_ivw$coef), CI_lower = exp(mvmr_ivw$coef - 1.96 * mvmr_ivw$se),
  CI_upper = exp(mvmr_ivw$coef + 1.96 * mvmr_ivw$se)
)

mvmr_egger_df <- data.frame(
  exposure = exposure_names, method = "MVMR-Egger (MVMR pkg)", nsnp = n_snps,
  b = mvmr_egger$coef[-1], se = mvmr_egger$se[-1], pval = mvmr_egger$pval[-1],
  OR = exp(mvmr_egger$coef[-1]), CI_lower = exp(mvmr_egger$coef[-1] - 1.96 * mvmr_egger$se[-1]),
  CI_upper = exp(mvmr_egger$coef[-1] + 1.96 * mvmr_egger$se[-1])
)

mvmr_lasso_df <- data.frame(
  exposure = exposure_names, method = "MVMR-LASSO (MVMR pkg)", nsnp = n_snps,
  b = mvmr_lasso$coef, se = mvmr_lasso$se, pval = mvmr_lasso$pval,
  OR = exp(mvmr_lasso$coef), CI_lower = exp(mvmr_lasso$coef - 1.96 * mvmr_lasso$se),
  CI_upper = exp(mvmr_lasso$coef + 1.96 * mvmr_lasso$se)
)

mvmr_median_df <- data.frame(
  exposure = exposure_names, method = "MVMR-Median (MVMR pkg)", nsnp = n_snps,
  b = mvmr_median$coef, se = mvmr_median$se, pval = mvmr_median$pval,
  OR = exp(mvmr_median$coef), CI_lower = exp(mvmr_median$coef - 1.96 * mvmr_median$se),
  CI_upper = exp(mvmr_median$coef + 1.96 * mvmr_median$se)
)

all_results <- bind_rows(
  ivw_results, egger_results, lasso_df, median_df,
  mvmr_ivw_df, mvmr_egger_df, mvmr_lasso_df, mvmr_median_df
) %>%
  arrange(exposure, method)

write.csv(all_results, "MVMR_all_results.csv", row.names = FALSE, fileEncoding = "UTF-8")

table_s9 <- all_results %>%
  filter(method %in% c("MVMR-IVW", "MVMR-Egger", "MVMR-LASSO", "MVMR-Median",
                       "MVMR-IVW (MVMR pkg)", "MVMR-Egger (MVMR pkg)",
                       "MVMR-LASSO (MVMR pkg)", "MVMR-Median (MVMR pkg)")) %>%
  select(Exposure = exposure, Method = method, OR, `CI lower` = CI_lower, `CI upper` = CI_upper, P = pval) %>%
  mutate(across(c(OR, `CI lower`, `CI upper`), ~round(., 3)),
         P = ifelse(P < 0.001, sprintf("%.2e", P), sprintf("%.3f", P)))

write.csv(table_s9, "Table_S9_MVMR_results.csv", row.names = FALSE, fileEncoding = "UTF-8")

cond_f_stats <- strength_mvmr(r_input = mvmr_input)

q_stats <- qhet_mvmr(r_input = mvmr_input, pcor = diag(n_exp))

diagnostics <- data.frame(
  Exposure = exposure_names,
  Conditional_F = cond_f_stats,
  Q_statistic = q_stats$Q[1:n_exp],
  Q_pval = q_stats$Q_pval[1:n_exp]
)

write.csv(diagnostics, "MVMR_diagnostics.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("
===== MVMR Results Summary (MV-IVW) =====

")
summary_ivw <- all_results %>% filter(method == "MVMR-IVW")
for (i in 1:nrow(summary_ivw)) {
  r <- summary_ivw[i, ]
  cat(sprintf("%s: OR = %.3f (95%% CI: %.3f–%.3f), P = %s
",
              r$exposure, r$OR, r$CI_lower, r$CI_upper,
              ifelse(r$pval < 0.001, sprintf("%.2e", r$pval), sprintf("%.3f", r$pval))))
}

cat("
===== Conditional F-statistics =====
")
print(diagnostics)

cat("
All results saved to working directory.
")
