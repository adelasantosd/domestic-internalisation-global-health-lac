# =============================================================================
# 09B_baseline_comparison.R  —  Baseline Comparison for Model C (LOOCV)
# Phase 2A | ICI Prediction Pipeline
# =============================================================================
#
# PURPOSE:
#   Test whether Model C (RF strict) provides predictive value beyond simple
#   baselines using the identical LOOCV country-held-out structure.
#
# METHODOLOGICAL RULES:
#   - All baselines use leave-one-country-out structure (22 folds)
#   - Imputation occurs inside each fold from training data only
#   - ICI_lag1 is a BENCHMARK ONLY — not a strict model predictor
#   - D1_legal is FORBIDDEN as predictor; used only for outcome construction
#   - No circular variables, no ICI components as predictors
#
# BASELINES:
#   1. Global mean (training countries only)
#   2. Year mean (other countries in that year)
#   3. Country historical mean (prior years same country; temporal only)
#   4. ICI_lag1 — PERSISTENCE BENCHMARK, not publication predictor
#   5. Linear (OLS) using safe Model C variables, validated by country fold
#
# INPUTS:
#   - 01_data/intermediate/panel_model_R.csv
#   - 04_outputs/tables/loocv_predictions_external_strict_R.csv
#   - 04_outputs/tables/loocv_overall_metrics_external_strict_R.csv
#   - 04_outputs/tables/bootstrap_loocv_ci95_external_strict_R.csv
#
# OUTPUTS:
#   - 04_outputs/tables/baseline_comparison_metrics_R.csv
#   - 04_outputs/tables/baseline_comparison_predictions_R.csv
#   - 04_outputs/figures/fig07_baseline_comparison_R.pdf
#   - 04_outputs/figures/fig07_baseline_comparison_R.png
#   - 05_docs/baseline_comparison_interpretation.md
#
# PASS/FAIL CHECKS: printed at end of script
# =============================================================================

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ggplot2)
  library(tibble)
  library(purrr)   # required for map_dfr used in baseline loops
})

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

cat("\n")
cat(strrep("=", 78), "\n")
cat("09B_baseline_comparison.R — BASELINE COMPARISON (Phase 2A)\n")
cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=", 78), "\n\n")

# Circularity guard —--------------------------------------------------------
FORBIDDEN_IN_BASELINES <- c(
  "ICI", "D1_legal", "D2_ratification", "D3_fctc", "D4_wha",
  "D5_norm_change", "D5_norm_covid", "spar_all_raw", "pandem_index",
  "lex_emergency_score", "participation_event_it", "leadership_event_it",
  "IHR_2005", "IHR_A2022", "IHR_A2024", "IHR_rejection_article",
  "FCTC_party", "FCTC_year"
)

# =============================================================================
# STEP 1 — LOAD DATA
# =============================================================================

cat("STEP 1: Load data\n")

panel_raw <- read_csv(
  here::here("01_data", "intermediate", "panel_model_R.csv"),
  show_col_types = FALSE
)

loocv_rf <- read_csv(
  here::here("04_outputs", "tables", "loocv_predictions_external_strict_R.csv"),
  show_col_types = FALSE
)

loocv_overall <- read_csv(
  here::here("04_outputs", "tables", "loocv_overall_metrics_external_strict_R.csv"),
  show_col_types = FALSE
)

boot_ci <- read_csv(
  here::here("04_outputs", "tables", "bootstrap_loocv_ci95_external_strict_R.csv"),
  show_col_types = FALSE
)

cat("  Panel:", nrow(panel_raw), "obs,", n_distinct(panel_raw$iso3), "countries\n")
cat("  LOOCV predictions:", nrow(loocv_rf), "\n")

# Load features_C from audit table — NOT by sourcing 04_define_variable_roles.R.
# Reading from the CSV ensures the exact same variable set used in the audited
# pipeline is reproduced here, independent of runtime state.
roles_tbl  <- read_csv(
  here::here("04_outputs", "tables", "table_variable_roles_used_R.csv"),
  show_col_types = FALSE
)
if (!"in_model_C" %in% names(roles_tbl)) {
  stop("[FAIL] Column 'in_model_C' not found in table_variable_roles_used_R.csv. ",
       "Available: ", paste(names(roles_tbl), collapse = ", "))
}
features_C <- roles_tbl %>% filter(in_model_C == TRUE) %>% pull(variable)

# ── AUDIT: Model C must have 46 variables ─────────────────────────────────────
# The audited Model C (strictly external, no ICI components, no SPAR/PANDEM/
# FCTC/IHR engagement, no D1–D5, no future data) contains exactly 46 variables.
# Any script, report, or log claiming "3 variables" (or any other count) is wrong.
if (length(features_C) != 46) {
  warning("[AUDIT] features_C has ", length(features_C),
          " variables — expected 46. Check 04_define_variable_roles.R.")
} else {
  cat("  [CHECK] Model C has 46 variables: PASS\n")
}

# Verify no forbidden variable entered features_C
forbidden_in_C <- intersect(features_C, FORBIDDEN_IN_BASELINES)
if (length(forbidden_in_C) > 0) {
  stop("[FAIL] Forbidden variables in features_C: ", paste(forbidden_in_C, collapse = ", "))
}
cat("  [CHECK] No forbidden variables in features_C: PASS\n\n")

# Build analysis data
panel <- panel_raw %>%
  filter(!is.na(ICI)) %>%
  select(iso3, year, ICI, all_of(features_C)) %>%
  arrange(iso3, year)

countries <- sort(unique(panel$iso3))
n_countries <- length(countries)
cat("  Analysis panel:", nrow(panel), "obs,", n_countries, "countries\n\n")

# =============================================================================
# STEP 2 — HELPER: COMPUTE METRICS
# =============================================================================

compute_metrics <- function(observed, predicted, label = "") {
  valid <- !is.na(observed) & !is.na(predicted)
  obs   <- observed[valid]
  pred  <- predicted[valid]
  n     <- length(obs)
  if (n == 0) {
    return(tibble(model = label, n = 0L,
                  RMSE = NA_real_, MAE = NA_real_, R2 = NA_real_,
                  correlation = NA_real_, mean_bias = NA_real_))
  }
  resid    <- obs - pred
  rmse     <- sqrt(mean(resid^2))
  mae      <- mean(abs(resid))
  ss_tot   <- sum((obs - mean(obs))^2)
  ss_res   <- sum(resid^2)
  r2       <- 1 - ss_res / ss_tot
  cor_val  <- if (n > 1) cor(obs, pred, use = "complete.obs") else NA_real_
  tibble(model = label, n = n, RMSE = rmse, MAE = mae, R2 = r2,
         correlation = cor_val, mean_bias = mean(resid))
}

# =============================================================================
# STEP 3 — BASELINE 1: GLOBAL MEAN (leave-one-country-out)
# =============================================================================

cat("STEP 3: Baseline 1 — Global mean (LOOCV)\n")

b1_preds <- map_dfr(countries, function(co) {
  train <- panel %>% filter(iso3 != co)
  test  <- panel %>% filter(iso3 == co)
  gm    <- mean(train$ICI, na.rm = TRUE)
  test %>% select(iso3, year, ICI) %>%
    mutate(predicted = gm, baseline = "global_mean")
})
cat("  Predictions:", nrow(b1_preds), "\n\n")

# =============================================================================
# STEP 4 — BASELINE 2: YEAR MEAN (other countries that year)
# =============================================================================

cat("STEP 4: Baseline 2 — Year mean (LOOCV)\n")

b2_preds <- map_dfr(countries, function(co) {
  train <- panel %>% filter(iso3 != co)
  test  <- panel %>% filter(iso3 == co)
  ym    <- train %>% group_by(year) %>%
    summarise(year_mean = mean(ICI, na.rm = TRUE), .groups = "drop")
  gm    <- mean(train$ICI, na.rm = TRUE)
  test %>% select(iso3, year, ICI) %>%
    left_join(ym, by = "year") %>%
    mutate(predicted = coalesce(year_mean, gm),
           baseline = "year_mean") %>%
    select(iso3, year, ICI, predicted, baseline)
})
cat("  Predictions:", nrow(b2_preds), "\n\n")

# =============================================================================
# STEP 5 — BASELINE 3: COUNTRY HISTORICAL MEAN (temporal only)
# Note: uses prior years of the held-out country; does NOT use future years.
# Only available when prior observations exist; fallback = training global mean.
# =============================================================================

cat("STEP 5: Baseline 3 — Country historical mean (temporal)\n")

b3_preds <- map_dfr(countries, function(co) {
  train <- panel %>% filter(iso3 != co)
  test  <- panel %>% filter(iso3 == co) %>% arrange(year)
  gm    <- mean(train$ICI, na.rm = TRUE)
  # Country obs from test sorted chronologically
  test_rows <- map_dfr(seq_len(nrow(test)), function(i) {
    yr      <- test$year[i]
    prior   <- test %>% filter(year < yr) %>% pull(ICI)
    hist_m  <- if (length(prior) > 0) mean(prior, na.rm = TRUE) else NA_real_
    test[i, c("iso3", "year", "ICI")] %>%
      mutate(predicted = coalesce(hist_m, gm))
  })
  test_rows %>% mutate(baseline = "country_hist_mean")
})
cat("  Predictions:", nrow(b3_preds), "\n\n")

# =============================================================================
# STEP 6 — BASELINE 4: ICI_lag1  ** PERSISTENCE BENCHMARK ONLY **
# IMPORTANT: ICI_lag1 is NOT allowed as a Model C predictor.
# Its use here is purely diagnostic — to quantify path dependence.
#
# ORACLE NOTE (LOOCV context):
#   In Leave-One-Country-Out CV, ICI_lag1 for the test country is drawn from
#   that country's own historical ICI, which sits in the TEST partition and is
#   not available from the training set alone. This makes the lag1 benchmark
#   oracle-like in the LOOCV context: it cannot be reproduced at inference time
#   without prior knowledge of the test country's ICI history.
#   It serves as an upper-bound persistence reference only — not a deployable
#   predictor and not used for PASS/FAIL classification of Model C.
# =============================================================================

cat("STEP 6: Baseline 4 — ICI_lag1 [ORACLE PERSISTENCE BENCHMARK\n")
cat("         uses test-country historical ICI, not deployable from training set alone]\n")

panel_lag <- panel %>%
  group_by(iso3) %>%
  arrange(year) %>%
  mutate(ICI_lag1 = lag(ICI)) %>%
  ungroup()

b4_preds <- map_dfr(countries, function(co) {
  train <- panel_lag %>% filter(iso3 != co)
  test  <- panel_lag %>% filter(iso3 == co)
  gm    <- mean(train$ICI, na.rm = TRUE)
  test %>% select(iso3, year, ICI, ICI_lag1) %>%
    mutate(predicted = coalesce(ICI_lag1, gm),
           baseline = "lag1_persistence [benchmark only]") %>%
    select(iso3, year, ICI, predicted, baseline)
})
cat("  Predictions:", nrow(b4_preds), "\n\n")

# =============================================================================
# STEP 7 — BASELINE 5: LINEAR OLS using safe Model C variables
# Imputation inside fold. No ridge (keeping R base-only dependency).
# =============================================================================

cat("STEP 7: Baseline 5 — Linear OLS (country-held-out folds, in-fold imputation)\n")

# Parsimonious variable set for linear model (reduce multicollinearity)
linear_features <- c(
  "rq_est", "v2exl_legitlead", "sh_xpd_chex_gd_zs",
  "log_gdp_pc", "v2xcl_rol", "gov_unified", "election_year",
  "year_trend", "covid_period", "ihr_age_2005"
)
linear_features <- intersect(linear_features, features_C)
cat("  Linear features used:", length(linear_features), "—",
    paste(linear_features, collapse = ", "), "\n")

b5_preds <- map_dfr(countries, function(co) {
  train <- panel %>% filter(iso3 != co)
  test  <- panel %>% filter(iso3 == co)
  # In-fold imputation
  tr_means <- colMeans(train[, linear_features, drop = FALSE], na.rm = TRUE)
  for (f in linear_features) {
    train[[f]][is.na(train[[f]])] <- tr_means[[f]]
    test[[f]][is.na(test[[f]])]   <- tr_means[[f]]
  }
  fmla <- as.formula(paste("ICI ~", paste(linear_features, collapse = " + ")))
  fit  <- tryCatch(lm(fmla, data = train), error = function(e) NULL)
  if (is.null(fit)) {
    gm  <- mean(train$ICI, na.rm = TRUE)
    pred <- rep(gm, nrow(test))
  } else {
    pred <- predict(fit, newdata = test)
  }
  test %>% select(iso3, year, ICI) %>%
    mutate(predicted = pred, baseline = "linear_ols")
})
cat("  Predictions:", nrow(b5_preds), "\n\n")

# =============================================================================
# STEP 8 — COMPILE ALL PREDICTIONS
# =============================================================================

cat("STEP 8: Compile all predictions\n")

rf_preds_long <- loocv_rf %>%
  select(iso3, year, ICI = ICI_observed, predicted = ICI_predicted) %>%
  mutate(baseline = "rf_model_c")

all_preds <- bind_rows(
  rf_preds_long,
  b1_preds %>% select(iso3, year, ICI, predicted, baseline),
  b2_preds %>% select(iso3, year, ICI, predicted, baseline),
  b3_preds %>% select(iso3, year, ICI, predicted, baseline),
  b4_preds %>% select(iso3, year, ICI, predicted, baseline),
  b5_preds %>% select(iso3, year, ICI, predicted, baseline)
) %>%
  mutate(error = ICI - predicted,
         abs_error = abs(error))

write_csv(all_preds,
  here::here("04_outputs", "tables", "baseline_comparison_predictions_R.csv"))
cat("  ✓ baseline_comparison_predictions_R.csv written:", nrow(all_preds), "rows\n\n")

# =============================================================================
# STEP 9 — COMPUTE METRICS FOR ALL MODELS
# =============================================================================

cat("STEP 9: Compute overall metrics\n")

model_order <- c("rf_model_c", "global_mean", "year_mean",
                 "country_hist_mean", "lag1_persistence [benchmark only]",
                 "linear_ols")

metrics_all <- all_preds %>%
  group_by(baseline) %>%
  summarise(
    n = sum(!is.na(predicted)),
    RMSE = sqrt(mean((ICI - predicted)^2, na.rm = TRUE)),
    MAE  = mean(abs(ICI - predicted), na.rm = TRUE),
    R2   = {
      valid <- !is.na(predicted)
      o <- ICI[valid]; p <- predicted[valid]
      1 - sum((o - p)^2) / sum((o - mean(o))^2)
    },
    correlation = cor(ICI, predicted, use = "pairwise.complete.obs"),
    mean_bias   = mean(ICI - predicted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(model = baseline) %>%
  mutate(model = factor(model, levels = model_order)) %>%
  arrange(model) %>%
  mutate(model = as.character(model))

# Add RF bootstrap CI from corrected bootstrap
rf_rmse_ci <- boot_ci %>% filter(metric == "RMSE")
rf_r2_ci   <- boot_ci %>% filter(metric == "R2")

metrics_all <- metrics_all %>%
  mutate(
    boot_RMSE_lo = if_else(model == "rf_model_c",
                           rf_rmse_ci$ci_lower_2.5,  NA_real_),
    boot_RMSE_hi = if_else(model == "rf_model_c",
                           rf_rmse_ci$ci_upper_97.5, NA_real_),
    boot_R2_lo   = if_else(model == "rf_model_c",
                           rf_r2_ci$ci_lower_2.5,    NA_real_),
    boot_R2_hi   = if_else(model == "rf_model_c",
                           rf_r2_ci$ci_upper_97.5,   NA_real_),
    note = if_else(grepl("benchmark", model),
                   "BENCHMARK ONLY — not a publication predictor", "")
  )

write_csv(metrics_all,
  here::here("04_outputs", "tables", "baseline_comparison_metrics_R.csv"))
cat("  ✓ baseline_comparison_metrics_R.csv written\n")
print(metrics_all %>% select(model, n, RMSE, MAE, R2, note))

# =============================================================================
# STEP 10 — FIGURE 07: BASELINE COMPARISON
# =============================================================================

cat("\nSTEP 10: Generate fig07_baseline_comparison_R\n")

# Reorder and label for plot
label_map <- c(
  "rf_model_c"                          = "RF Model C",
  "global_mean"                          = "Global mean",
  "year_mean"                            = "Year mean",
  "country_hist_mean"                    = "Country hist. mean",
  "lag1_persistence [benchmark only]"   = "ICI lag-1\n(benchmark only)",
  "linear_ols"                           = "Linear OLS"
)
plot_order <- rev(names(label_map))

plot_df <- metrics_all %>%
  mutate(
    label = label_map[model],
    label = factor(label, levels = rev(label_map)),
    is_rf = model == "rf_model_c",
    is_bench = grepl("benchmark", model)
  )

# RMSE plot
p_rmse <- ggplot(plot_df, aes(x = RMSE, y = label,
                               colour = is_rf, shape = is_bench)) +
  geom_segment(aes(xend = 0, yend = label), colour = "grey80") +
  geom_point(size = 4) +
  # RF bootstrap CI
  geom_errorbarh(
    data = plot_df %>% filter(!is.na(boot_RMSE_lo)),
    aes(xmin = boot_RMSE_lo, xmax = boot_RMSE_hi),
    height = 0.3, colour = PALETTE$accent, linewidth = 0.8
  ) +
  scale_colour_manual(values = c("FALSE" = PALETTE$neutral, "TRUE" = PALETTE$accent),
                      guide = "none") +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 17), guide = "none") +
  labs(x = "RMSE (lower = better)", y = NULL,
       title = "RMSE: Model C vs baselines",
       subtitle = "LOOCV country-held-out | N=286 | Red bar = RF 95% CI (corrected bootstrap)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())

# R² plot
p_r2 <- ggplot(plot_df, aes(x = R2, y = label,
                              colour = is_rf, shape = is_bench)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_segment(aes(xend = 0, yend = label), colour = "grey80") +
  geom_point(size = 4) +
  geom_errorbarh(
    data = plot_df %>% filter(!is.na(boot_R2_lo)),
    aes(xmin = boot_R2_lo, xmax = boot_R2_hi),
    height = 0.3, colour = PALETTE$accent, linewidth = 0.8
  ) +
  scale_colour_manual(values = c("FALSE" = PALETTE$neutral, "TRUE" = PALETTE$accent),
                      guide = "none") +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 17), guide = "none") +
  labs(x = "R² (higher = better)", y = NULL,
       title = "R²: Model C vs baselines",
       subtitle = "Dashed line = zero (no explanatory power)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())

# Country-level RMSE dotplot for RF
country_errors <- all_preds %>%
  group_by(iso3, baseline) %>%
  summarise(RMSE = sqrt(mean(error^2, na.rm = TRUE)), .groups = "drop") %>%
  filter(baseline %in% c("rf_model_c", "global_mean", "lag1_persistence [benchmark only]")) %>%
  mutate(
    label = label_map[baseline],
    iso3 = reorder(iso3, RMSE, median)
  )

p_country <- ggplot(country_errors,
    aes(x = RMSE, y = iso3, colour = label, shape = label)) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_colour_manual(
    values = c("RF Model C" = PALETTE$accent,
               "Global mean" = PALETTE$neutral,
               "ICI lag-1\n(benchmark only)" = "#5A9FD4")) +
  labs(x = "Country RMSE", y = "Country",
       title = "Country-level RMSE: RF vs selected baselines",
       colour = "Model", shape = "Model") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

# Combine panels and save
# NOTE: gridExtra availability is checked BEFORE any gridExtra call.
if (!requireNamespace("gridExtra", quietly = TRUE)) {
  # Fallback: save RMSE panel only if gridExtra unavailable
  ggsave(here::here("04_outputs", "figures", "fig07_baseline_comparison_R.pdf"),
         p_rmse, width = 9, height = 5)
  ggsave(here::here("04_outputs", "figures", "fig07_baseline_comparison_R.png"),
         p_rmse, width = 9, height = 5, dpi = 150)
  cat("  NOTE: gridExtra not available — saved RMSE panel only\n")
} else {
  pdf(here::here("04_outputs", "figures", "fig07_baseline_comparison_R.pdf"),
      width = 12, height = 9)
  gridExtra::grid.arrange(p_rmse, p_r2, p_country, ncol = 2,
                          layout_matrix = rbind(c(1, 2), c(3, 3)))
  dev.off()

  png(here::here("04_outputs", "figures", "fig07_baseline_comparison_R.png"),
      width = 1800, height = 1350, res = 150)
  gridExtra::grid.arrange(p_rmse, p_r2, p_country, ncol = 2,
                          layout_matrix = rbind(c(1, 2), c(3, 3)))
  dev.off()
}

cat("  ✓ fig07_baseline_comparison_R.pdf/png written\n\n")

# =============================================================================
# STEP 11 — INTERPRETATION AND CLASSIFICATION
# =============================================================================

cat("STEP 11: Classify Model C relative to baselines\n\n")

rf_row   <- metrics_all %>% filter(model == "rf_model_c")
gm_row   <- metrics_all %>% filter(model == "global_mean")
ym_row   <- metrics_all %>% filter(model == "year_mean")
lag_row  <- metrics_all %>% filter(model == "lag1_persistence [benchmark only]")
lin_row  <- metrics_all %>% filter(model == "linear_ols")

rf_rmse_val   <- rf_row$RMSE
gm_rmse_val   <- gm_row$RMSE
ym_rmse_val   <- ym_row$RMSE
lag_rmse_val  <- lag_row$RMSE
lin_rmse_val  <- lin_row$RMSE
rf_r2_val     <- rf_row$R2

beats_global <- rf_rmse_val < gm_rmse_val
beats_year   <- rf_rmse_val < ym_rmse_val
beats_lag    <- rf_rmse_val < lag_rmse_val
beats_linear <- rf_rmse_val < lin_rmse_val

cat(sprintf("  RF RMSE:             %.4f\n", rf_rmse_val))
cat(sprintf("  Global mean RMSE:    %.4f  — RF beats: %s\n", gm_rmse_val,
            ifelse(beats_global, "YES", "NO")))
cat(sprintf("  Year mean RMSE:      %.4f  — RF beats: %s\n", ym_rmse_val,
            ifelse(beats_year, "YES", "NO")))
cat(sprintf("  ICI lag-1 RMSE:      %.4f  — RF beats: %s\n", lag_rmse_val,
            ifelse(beats_lag, "YES", "NO")))
cat(sprintf("  Linear OLS RMSE:     %.4f  — RF beats: %s\n", lin_rmse_val,
            ifelse(beats_linear, "YES", "NO")))

# Classification
if (beats_global && beats_year && beats_lag && beats_linear) {
  classification <- "beats_all_baselines"
} else if (beats_global || beats_year || beats_linear) {
  classification <- "beats_some_baselines"
} else if (!beats_lag) {
  classification <- "does_not_beat_persistence"
} else {
  classification <- "does_not_beat_simple_baselines"
}

cat(sprintf("\n  CLASSIFICATION: %s\n\n", toupper(classification)))

# Path-dependence flag — fires whenever RF does not outperform ICI_lag1,
# regardless of how it compares against other baselines.
if (!beats_lag) {
  cat("  ⚠ PATH DEPENDENCE FLAG:\n")
  cat("    RF Model C does not outperform the ICI lag-1 persistence benchmark.\n")
  cat("    The evidence supports path dependence (autocorrelation of ICI over time)\n")
  cat("    rather than strong out-of-sample cross-country structural prediction.\n")
  cat("    Model C is best interpreted as a configurational/diagnostic tool.\n\n")
} else {
  cat("  Model C outperforms ICI lag-1 — structural cross-country signal present.\n\n")
}

# =============================================================================
# STEP 12 — WRITE INTERPRETATION MARKDOWN
# =============================================================================

cat("STEP 12: Write interpretation document\n")

md_lines <- c(
  "# Baseline Comparison — Interpretation",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  "## Summary",
  "",
  paste0("**Model C classification: ", toupper(classification), "**"),
  "",
  "## Metric table",
  "",
  paste(c("| Model | RMSE | MAE | R² | Note |",
          "|-------|------|-----|-----|------|"),
        collapse = "\n"),
  paste(apply(metrics_all %>% select(model, RMSE, MAE, R2, note), 1,
              function(r) paste0("| ", r["model"], " | ", round(as.numeric(r["RMSE"]), 4),
                                 " | ", round(as.numeric(r["MAE"]), 4),
                                 " | ", round(as.numeric(r["R2"]), 4),
                                 " | ", r["note"], " |")),
        collapse = "\n"),
  "",
  "## RF Model C bootstrap uncertainty (corrected)",
  "",
  paste0("- RMSE 95% CI: [",
         round(rf_rmse_ci$ci_lower_2.5, 3), ", ",
         round(rf_rmse_ci$ci_upper_97.5, 3), "]"),
  paste0("- R² 95% CI: [",
         round(rf_r2_ci$ci_lower_2.5, 3), ", ",
         round(rf_r2_ci$ci_upper_97.5, 3), "]"),
  "",
  "## Classification rationale",
  "",
  if (beats_lag) {
    "Model C outperforms the ICI lag-1 persistence benchmark, suggesting it captures
cross-country structural variation beyond simple path dependence. This supports
cautious use as a configurational/diagnostic tool with some predictive signal."
  } else {
    paste0(
      "**ICI lag-1 outperforms or ties Model C (lag-1 RMSE = ", round(lag_rmse_val,4),
      "; RF RMSE = ", round(rf_rmse_val,4), ").**\n\n",
      "The evidence supports path dependence (autocorrelation of ICI over time) rather ",
      "than strong out-of-sample cross-country structural prediction. ",
      "Model C should be used for structural characterisation and configurational diagnosis, ",
      "not for cross-country forecasting."
    )
  },
  "",
  if (beats_global && beats_year) {
    "Model C also outperforms the global and year-mean naive baselines."
  } else {
    "Model C does not consistently outperform year-mean or global-mean baselines.
This suggests limited structural cross-country signal in the strict predictor set."
  },
  "",
  "## Methodological notes",
  "",
  "- All baselines use identical LOOCV country-held-out structure.",
  "- ICI_lag1 is a BENCHMARK ONLY. It is not used as a predictor in Model C.",
  "- D1_legal and other ICI components are not used as predictors.",
  "- Imputation occurs within each fold from training data only.",
  "- Linear OLS uses a 10-variable subset of safe Model C features.",
  "",
  "## Defensible claims",
  "",
  if (beats_lag) {
    "- Model C provides cross-country predictive signal beyond persistence."
  } else {
    "- **Path dependence is the dominant signal.** Use Model C for structural
  characterisation, not cross-country forecasting."
  },
  "- Model C results are best described as a configurational/diagnostic tool.",
  "- Do not claim causal effects.",
  "- Do not claim direct prediction of Pandemic Agreement implementation.",
  "",
  paste0("*Script: 09B_baseline_comparison.R | ",
         format(Sys.time(), "%Y-%m-%d"), "*")
)

writeLines(md_lines,
  here::here("05_docs", "baseline_comparison_interpretation.md"))
cat("  ✓ baseline_comparison_interpretation.md written\n\n")

# =============================================================================
# STEP 13 — PASS/FAIL CHECKS
# =============================================================================

cat(strrep("=", 78), "\n")
cat("PASS/FAIL CHECKS\n")
cat(strrep("=", 78), "\n")

checks <- list(
  list(name = "No forbidden vars in features_C",
       pass = length(forbidden_in_C) == 0),
  list(name = "Baseline predictions N = 286 for RF",
       pass = nrow(loocv_rf) == 286),
  list(name = "baseline_comparison_metrics_R.csv written",
       pass = file.exists(here::here("04_outputs","tables","baseline_comparison_metrics_R.csv"))),
  list(name = "baseline_comparison_predictions_R.csv written",
       pass = file.exists(here::here("04_outputs","tables","baseline_comparison_predictions_R.csv"))),
  list(name = "fig07_baseline_comparison_R.pdf written",
       pass = file.exists(here::here("04_outputs","figures","fig07_baseline_comparison_R.pdf"))),
  list(name = "fig07_baseline_comparison_R.png written",
       pass = file.exists(here::here("04_outputs","figures","fig07_baseline_comparison_R.png"))),
  list(name = "baseline_comparison_interpretation.md written",
       pass = file.exists(here::here("05_docs","baseline_comparison_interpretation.md"))),
  list(name = "All 5 baselines computed",
       pass = all(c("global_mean","year_mean","country_hist_mean",
                    "lag1_persistence [benchmark only]","linear_ols")
                  %in% metrics_all$model)),
  list(name = "Classification assigned",
       pass = !is.null(classification) && nchar(classification) > 0)
)

all_pass <- TRUE
for (ch in checks) {
  status <- if (ch$pass) "PASS" else "FAIL"
  if (!ch$pass) all_pass <- FALSE
  cat(sprintf("  [%s] %s\n", status, ch$name))
}

cat("\n")
if (all_pass) {
  cat("=== 09B BASELINE COMPARISON: ALL CHECKS PASSED ===\n\n")
} else {
  cat("=== 09B BASELINE COMPARISON: SOME CHECKS FAILED — review above ===\n\n")
}

cat(sprintf("  Model C classification: %s\n", toupper(classification)))
cat(sprintf("  RF RMSE: %.4f  |  R²: %.4f\n", rf_rmse_val, rf_r2_val))
cat(sprintf("  Lag-1 RMSE: %.4f\n", lag_rmse_val))
cat(sprintf("  Bootstrap RMSE 95%% CI: [%.3f, %.3f]\n",
            rf_rmse_ci$ci_lower_2.5, rf_rmse_ci$ci_upper_97.5))
cat(sprintf("  Bootstrap R² 95%% CI:   [%.3f, %.3f]\n\n",
            rf_r2_ci$ci_lower_2.5, rf_r2_ci$ci_upper_97.5))
