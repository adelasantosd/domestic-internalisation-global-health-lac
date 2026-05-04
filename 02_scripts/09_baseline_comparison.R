# =============================================================================
# 09_baseline_comparison.R — Baseline Comparison for Model C (LOOCV)
# =============================================================================
#
# OBJETIVO:
#   Comparar predicciones LOOCV del Modelo C (Random Forest estricto) contra
#   baseline ingenuas usando la MISMA estructura de predicciones (286 obs).
#
# METODOLOGÍA CRÍTICA:
#   - Baselines deben usar la MISMA estructura leave-one-country-out
#   - Comparación justa: todos los baselines vs RF en idénticas divisiones
#
# BASELINES:
#   1. Global mean (media de ICI en países de entrenamiento por fold)
#   2. Year mean (media de ICI por año, excluido país holdout)
#   3. Country temporal only (media histórica de país, fallback a global)
#   4. ICI_lag1 (dependencia temporal: ICI_t-1)
#   5. D1_legal_lag1 (proxy diagnóstico de componente legal; USE ONLY FOR DIAGNOSTICS)
#   6. Ridge regression (parsimonioso: 10 vars core)
#
# OUTPUTS:
#   - table_baseline_comparison_R.csv (modelo × métricas)
#   - table_baseline_country_errors_R.csv (país × modelo × error)
#   - fig_model_vs_baselines_R.pdf & .png
#
# =============================================================================

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ranger)
  library(ggplot2)
  library(here)
  library(tibble)
  library(purrr)
})

cat("\n=== 09. BASELINE COMPARISON (LOOCV STRUCTURE) ===\n\n")

# ── Define %+% operator for string concatenation ───────────────────────────────
"%+%" <- function(a, b) paste0(a, b)

# =============================================================================
# 9.0 LOAD LOOCV PREDICTIONS (Model C RF)
# =============================================================================

cat("  Loading LOOCV predictions (Model C)...\n")

loocv_preds_rf <- read_csv(
  file.path(PATHS$out_tables, "loocv_predictions_external_strict_R.csv"),
  show_col_types = FALSE
)

cat("    ✓ Loaded:", nrow(loocv_preds_rf), "predictions\n\n")

# =============================================================================
# 9.1 LOAD PANEL DATA FOR BASELINE COMPUTATION
# =============================================================================

cat("  Loading panel data for baseline computation...\n")

# Load processed panel with ICI
panel <- read_csv(
  file.path(PATHS$data_proc, "panel_with_ICI_R.csv"),
  show_col_types = FALSE
)

# Select: iso3, year, ICI, and features_C for ridge regression
if (!exists("features_C")) {
  source(here::here("02_scripts", "04_define_variable_roles.R"))
}

panel_model <- panel %>%
  filter(!is.na(ICI)) %>%
  select(iso3, year, ICI, all_of(features_C), D1_legal) %>%  # D1_legal for diagnostic only
  as_tibble()

cat("    ✓ Panel:", nrow(panel_model), "observations,", n_distinct(panel_model$iso3), "countries\n\n")

# =============================================================================
# 9.2 HELPER FUNCTION: Compute metrics
# =============================================================================

compute_metrics <- function(observed, predicted, label = "") {
  # Remove NA pairs
  valid_idx <- !is.na(observed) & !is.na(predicted)
  obs_clean <- observed[valid_idx]
  pred_clean <- predicted[valid_idx]

  n <- length(obs_clean)
  if (n == 0) {
    return(tibble(
      model = label,
      n = 0,
      RMSE = NA_real_,
      MAE = NA_real_,
      R2 = NA_real_,
      correlation = NA_real_,
      mean_bias = NA_real_
    ))
  }

  # Residuals and metrics
  residuals <- obs_clean - pred_clean
  mse <- mean(residuals^2)
  rmse <- sqrt(mse)
  mae <- mean(abs(residuals))
  mean_bias <- mean(residuals)

  # R² = 1 - (SS_res / SS_tot)
  ss_tot <- sum((obs_clean - mean(obs_clean))^2)
  ss_res <- sum(residuals^2)
  r2 <- 1 - (ss_res / ss_tot)

  # Pearson correlation
  cor_val <- if (n > 1) cor(obs_clean, pred_clean, use = "complete.obs") else NA_real_

  tibble(
    model = label,
    n = n,
    RMSE = rmse,
    MAE = mae,
    R2 = r2,
    correlation = cor_val,
    mean_bias = mean_bias
  )
}

# =============================================================================
# 9.3 BASELINE 1: Global mean (leave-one-country-out)
# =============================================================================

cat("  Computing Baseline 1: Global mean (leave-one-country-out)...\n")

countries <- sort(unique(panel_model$iso3))
global_mean_preds <- tibble()

for (holdout_country in countries) {
  train_data <- panel_model %>% filter(iso3 != holdout_country)
  test_data  <- panel_model %>% filter(iso3 == holdout_country)

  # Global mean from training data only
  global_mean_train <- mean(train_data$ICI, na.rm = TRUE)

  # Apply to test
  test_baseline <- test_data %>%
    select(iso3, year, ICI) %>%
    mutate(ICI_pred = global_mean_train)

  global_mean_preds <- bind_rows(global_mean_preds, test_baseline)
}

global_mean_preds <- global_mean_preds %>%
  arrange(iso3, year) %>%
  mutate(error = ICI - ICI_pred)

cat("    ✓ Global mean predictions:", nrow(global_mean_preds), "\n\n")

# =============================================================================
# 9.4 BASELINE 2: Year mean (leave-one-country-out)
# =============================================================================

cat("  Computing Baseline 2: Year mean (leave-one-country-out)...\n")

year_mean_preds <- tibble()

for (holdout_country in countries) {
  train_data <- panel_model %>% filter(iso3 != holdout_country)
  test_data  <- panel_model %>% filter(iso3 == holdout_country)

  # Year means from training data
  year_means_train <- train_data %>%
    group_by(year) %>%
    summarise(year_mean = mean(ICI, na.rm = TRUE), .groups = "drop")

  # Apply to test
  test_baseline <- test_data %>%
    select(iso3, year, ICI) %>%
    left_join(year_means_train, by = "year") %>%
    mutate(
      # If year not in training, use global train mean as fallback
      global_fallback = mean(train_data$ICI, na.rm = TRUE),
      ICI_pred = if_else(is.na(year_mean), global_fallback, year_mean)
    ) %>%
    select(iso3, year, ICI, ICI_pred)

  year_mean_preds <- bind_rows(year_mean_preds, test_baseline)
}

year_mean_preds <- year_mean_preds %>%
  arrange(iso3, year) %>%
  mutate(error = ICI - ICI_pred)

cat("    ✓ Year mean predictions:", nrow(year_mean_preds), "\n\n")

# =============================================================================
# 9.5 BASELINE 3: Country temporal only (historical country mean)
# =============================================================================

cat("  Computing Baseline 3: Country temporal only (lagged country mean)...\n")

temporal_only_preds <- tibble()

for (holdout_country in countries) {
  train_data <- panel_model %>% filter(iso3 != holdout_country)
  test_data  <- panel_model %>% filter(iso3 == holdout_country)

  global_fallback <- mean(train_data$ICI, na.rm = TRUE)

  test_baseline <- test_data %>%
    select(iso3, year, ICI) %>%
    rowwise() %>%
    mutate(
      # For each test year, compute mean of ICI for that country in EARLIER years (from train)
      historical_mean = {
        hist_data <- train_data %>%
          filter(iso3 == .data$iso3 & year < .data$year)
        if (nrow(hist_data) > 0) {
          mean(hist_data$ICI, na.rm = TRUE)
        } else {
          NA_real_
        }
      },
      # Fallback to global mean if no prior obs
      ICI_pred = if_else(is.na(historical_mean), global_fallback, historical_mean)
    ) %>%
    ungroup() %>%
    select(iso3, year, ICI, ICI_pred)

  temporal_only_preds <- bind_rows(temporal_only_preds, test_baseline)
}

temporal_only_preds <- temporal_only_preds %>%
  arrange(iso3, year) %>%
  mutate(error = ICI - ICI_pred)

cat("    ✓ Country temporal predictions:", nrow(temporal_only_preds), "\n\n")

# =============================================================================
# 9.6 BASELINE 4: ICI_lag1 (path dependence test)
# =============================================================================

cat("  Computing Baseline 4: ICI_lag1...\n")

# Create lagged ICI in panel
panel_with_lag <- panel_model %>%
  arrange(iso3, year) %>%
  group_by(iso3) %>%
  mutate(ICI_lag1 = lag(ICI, 1)) %>%
  ungroup() %>%
  select(iso3, year, ICI, ICI_lag1)

# For LOOCV structure: for each country holdout, use train data to compute global mean
ici_lag1_preds <- tibble()

for (holdout_country in countries) {
  test_data <- panel_with_lag %>% filter(iso3 == holdout_country)

  # Global mean from train data (all other countries)
  train_data <- panel_with_lag %>% filter(iso3 != holdout_country)
  global_fallback <- mean(train_data$ICI, na.rm = TRUE)

  test_baseline <- test_data %>%
    select(iso3, year, ICI, ICI_lag1) %>%
    mutate(
      ICI_pred = if_else(is.na(ICI_lag1), global_fallback, ICI_lag1)
    )

  ici_lag1_preds <- bind_rows(ici_lag1_preds, test_baseline)
}

ici_lag1_preds <- ici_lag1_preds %>%
  arrange(iso3, year) %>%
  mutate(error = ICI - ICI_pred)

cat("    ✓ ICI_lag1 predictions:", nrow(ici_lag1_preds), "\n\n")

# =============================================================================
# 9.7 BASELINE 5: D1_legal_lag1 (DIAGNOSTIC ONLY — NOT A PREDICTOR)
# =============================================================================

cat("  Computing Baseline 5: D1_legal_lag1 (DIAGNOSTIC ONLY)...\n")

# Create lagged D1_legal in panel
panel_d1 <- panel_model %>%
  arrange(iso3, year) %>%
  group_by(iso3) %>%
  mutate(D1_legal_lag1 = lag(D1_legal, 1)) %>%
  ungroup() %>%
  select(iso3, year, ICI, D1_legal_lag1)

d1_lag1_preds <- tibble()

for (holdout_country in countries) {
  test_data <- panel_d1 %>% filter(iso3 == holdout_country)

  # Global mean from train data
  train_data <- panel_d1 %>% filter(iso3 != holdout_country)
  global_fallback <- mean(train_data$ICI, na.rm = TRUE)

  # Scale D1_legal_lag1 to ICI scale (0-100)
  # D1_legal is binary, so we treat it as proxy:
  # If D1_legal_lag1 = 1, predict high ICI; if 0, predict low ICI
  test_baseline <- test_data %>%
    select(iso3, year, ICI, D1_legal_lag1) %>%
    mutate(
      # Simple scaling: 0 -> 40th percentile, 1 -> 80th percentile
      ICI_pred = if_else(
        is.na(D1_legal_lag1),
        global_fallback,
        if_else(D1_legal_lag1 == 1, 65, 45)  # Heuristic mapping
      )
    )

  d1_lag1_preds <- bind_rows(d1_lag1_preds, test_baseline)
}

d1_lag1_preds <- d1_lag1_preds %>%
  arrange(iso3, year) %>%
  mutate(error = ICI - ICI_pred)

cat("    ✓ D1_legal_lag1 predictions:", nrow(d1_lag1_preds), "\n\n")

# =============================================================================
# 9.8 BASELINE 6: Ridge regression (parsimonious OLS)
# =============================================================================

cat("  Computing Baseline 6: Ridge regression (parsimonious)...\n")

# Core features for parsimonious model (theory-selected, ~10 vars)
core_features <- c(
  "v2x_libdem", "rq_est", "cc_est", "health_exp_gdp", "log_gdp_pc",
  "gov1_seats_pct", "year_trend", "ihr_age_2005", "election_year", "covid_period"
)

# Check which are available
core_features <- core_features[core_features %in% colnames(panel_model)]

cat("    Core features available:", length(core_features), "\n")

# Try glmnet; fallback to lm
ridge_available <- requireNamespace("glmnet", quietly = TRUE)

ridge_preds <- tibble()

for (holdout_country in countries) {
  train_data <- panel_model %>% filter(iso3 != holdout_country)
  test_data  <- panel_model %>% filter(iso3 == holdout_country)

  # Prepare data
  X_train <- train_data %>%
    select(all_of(core_features)) %>%
    as.matrix()
  y_train <- train_data$ICI

  X_test <- test_data %>%
    select(all_of(core_features)) %>%
    as.matrix()

  # Impute missing values in training and test
  train_means <- colMeans(X_train, na.rm = TRUE)
  X_train[is.na(X_train)] <- rep(train_means, colSums(is.na(X_train)))
  X_test[is.na(X_test)]   <- rep(train_means, colSums(is.na(X_test)))

  # Fit model (ridge or lm)
  if (ridge_available) {
    ridge_model <- glmnet::cv.glmnet(X_train, y_train, alpha = 0)  # alpha=0 for ridge
    y_pred <- as.numeric(predict(ridge_model, newx = X_test, s = "lambda.min"))
  } else {
    # Fallback to lm
    fit_data <- as.data.frame(cbind(y_train, X_train))
    colnames(fit_data)[1] <- "ICI"
    fit_lm <- lm(ICI ~ ., data = fit_data)

    test_df <- as.data.frame(X_test)
    y_pred <- predict(fit_lm, newdata = test_df)
  }

  test_baseline <- test_data %>%
    select(iso3, year, ICI) %>%
    mutate(ICI_pred = y_pred)

  ridge_preds <- bind_rows(ridge_preds, test_baseline)
}

ridge_preds <- ridge_preds %>%
  arrange(iso3, year) %>%
  mutate(error = ICI - ICI_pred)

cat("    ✓ Ridge regression predictions:", nrow(ridge_preds), "\n\n")

# =============================================================================
# 9.9 COMPUTE OVERALL METRICS FOR ALL MODELS
# =============================================================================

cat("  Computing overall metrics...\n\n")

metrics_overall <- bind_rows(
  compute_metrics(loocv_preds_rf$ICI_observed, loocv_preds_rf$ICI_predicted, "RF_strict (Model C)"),
  compute_metrics(global_mean_preds$ICI, global_mean_preds$ICI_pred, "Global mean"),
  compute_metrics(year_mean_preds$ICI, year_mean_preds$ICI_pred, "Year mean"),
  compute_metrics(temporal_only_preds$ICI, temporal_only_preds$ICI_pred, "Country temporal only"),
  compute_metrics(ici_lag1_preds$ICI, ici_lag1_preds$ICI_pred, "ICI_lag1"),
  compute_metrics(d1_lag1_preds$ICI, d1_lag1_preds$ICI_pred, "D1_legal_lag1 (diagnostic)"),
  compute_metrics(ridge_preds$ICI, ridge_preds$ICI_pred, "Ridge regression")
)

# Export overall metrics
write_csv(metrics_overall, file.path(PATHS$out_tables, "table_baseline_comparison_R.csv"))
cat("    ✓ Overall metrics exported to:", file.path(PATHS$out_tables, "table_baseline_comparison_R.csv"), "\n\n")

print(metrics_overall)

# =============================================================================
# 9.10 COMPUTE COUNTRY-LEVEL METRICS
# =============================================================================

cat("\n  Computing country-level metrics...\n\n")

country_metrics <- bind_rows(
  loocv_preds_rf %>%
    group_by(iso3) %>%
    summarise(
      RMSE = sqrt(mean(error^2)),
      MAE = mean(abs(error)),
      mean_bias = mean(error),
      .groups = "drop"
    ) %>%
    mutate(model = "RF_strict (Model C)"),
  global_mean_preds %>%
    group_by(iso3) %>%
    summarise(
      RMSE = sqrt(mean(error^2)),
      MAE = mean(abs(error)),
      mean_bias = mean(error),
      .groups = "drop"
    ) %>%
    mutate(model = "Global mean"),
  year_mean_preds %>%
    group_by(iso3) %>%
    summarise(
      RMSE = sqrt(mean(error^2)),
      MAE = mean(abs(error)),
      mean_bias = mean(error),
      .groups = "drop"
    ) %>%
    mutate(model = "Year mean"),
  temporal_only_preds %>%
    group_by(iso3) %>%
    summarise(
      RMSE = sqrt(mean(error^2)),
      MAE = mean(abs(error)),
      mean_bias = mean(error),
      .groups = "drop"
    ) %>%
    mutate(model = "Country temporal only"),
  ici_lag1_preds %>%
    group_by(iso3) %>%
    summarise(
      RMSE = sqrt(mean(error^2)),
      MAE = mean(abs(error)),
      mean_bias = mean(error),
      .groups = "drop"
    ) %>%
    mutate(model = "ICI_lag1"),
  ridge_preds %>%
    group_by(iso3) %>%
    summarise(
      RMSE = sqrt(mean(error^2)),
      MAE = mean(abs(error)),
      mean_bias = mean(error),
      .groups = "drop"
    ) %>%
    mutate(model = "Ridge regression")
) %>%
  select(iso3, model, RMSE, MAE, mean_bias)

write_csv(country_metrics, file.path(PATHS$out_tables, "table_baseline_country_errors_R.csv"))
cat("    ✓ Country metrics exported to:", file.path(PATHS$out_tables, "table_baseline_country_errors_R.csv"), "\n\n")

# =============================================================================
# 9.11 VISUALIZATION: Model vs Baselines
# =============================================================================

cat("  Creating visualization: Model vs Baselines...\n\n")

# Prepare data for plotting
plot_data <- metrics_overall %>%
  select(model, RMSE, MAE, R2) %>%
  pivot_longer(cols = c(RMSE, MAE, R2), names_to = "metric", values_to = "value")

# Reorder models for clarity (RF first, then baselines)
model_order <- c(
  "RF_strict (Model C)",
  "ICI_lag1",
  "Year mean",
  "Global mean",
  "Country temporal only",
  "Ridge regression",
  "D1_legal_lag1 (diagnostic)"
)
plot_data$model <- factor(plot_data$model, levels = model_order)

# Create figure
fig <- ggplot(plot_data, aes(x = model, y = value, fill = model)) +
  geom_col(colour = "black", size = 0.3) +
  facet_wrap(~ metric, scales = "free_y", labeller = labeller(metric = c(
    RMSE = "RMSE (lower is better)",
    MAE = "MAE (lower is better)",
    R2 = "R² (higher is better)"
  ))) +
  labs(
    title = "Model C (RF) vs Baseline Predictions | LOOCV Structure",
    subtitle = "22 Latin American countries × 13 years (N=286)",
    x = "Model / Baseline",
    y = "Metric value",
    fill = "Model"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

# Save as PDF and PNG
pdf_path <- file.path(PATHS$out_figs, "fig_model_vs_baselines_R.pdf")
png_path <- file.path(PATHS$out_figs, "fig_model_vs_baselines_R.png")

ggsave(pdf_path, fig, width = 10, height = 7, device = "pdf")
ggsave(png_path, fig, width = 10, height = 7, device = "png")

cat("    ✓ Figure saved:\n")
cat("      PDF:", pdf_path, "\n")
cat("      PNG:", png_path, "\n\n")

# =============================================================================
# 9.12 DIAGNOSTIC INTERPRETATION
# =============================================================================

cat("\n=== DIAGNOSTIC SUMMARY ===\n\n")

# RF performance vs baselines
rf_rmse <- metrics_overall %>% filter(model == "RF_strict (Model C)") %>% pull(RMSE)
global_mean_rmse <- metrics_overall %>% filter(model == "Global mean") %>% pull(RMSE)
year_mean_rmse <- metrics_overall %>% filter(model == "Year mean") %>% pull(RMSE)
ici_lag1_rmse <- metrics_overall %>% filter(model == "ICI_lag1") %>% pull(RMSE)
ridge_rmse <- metrics_overall %>% filter(model == "Ridge regression") %>% pull(RMSE)

cat("Q1: Does RF improve over global/year mean baselines?\n")
rf_vs_global <- ((global_mean_rmse - rf_rmse) / global_mean_rmse) * 100
rf_vs_year <- ((year_mean_rmse - rf_rmse) / year_mean_rmse) * 100
cat(sprintf("    - vs Global mean: %+.1f%% improvement\n", rf_vs_global))
cat(sprintf("    - vs Year mean:   %+.1f%% improvement\n", rf_vs_year))

if (rf_rmse < global_mean_rmse && rf_rmse < year_mean_rmse) {
  cat("    ✓ YES: RF outperforms both naive baselines.\n")
} else {
  cat("    ✗ NO: RF does not clearly outperform naive baselines. Low additional structure.\n")
}

cat("\nQ2: Does RF improve over ICI_lag1 (path dependence)?\n")
rf_vs_lag1 <- ((ici_lag1_rmse - rf_rmse) / ici_lag1_rmse) * 100
cat(sprintf("    - vs ICI_lag1: %+.1f%% improvement\n", rf_vs_lag1))

if (rf_rmse < ici_lag1_rmse) {
  cat("    ✓ YES: RF outperforms ICI_lag1. Model captures additional dynamics.\n")
} else {
  cat("    ✗ FLAG: ICI_lag1 outperforms or equals RF. Strong path dependence detected.\n")
  cat("    ⚠  Recommendation: Consider autoregressive models (AR/ARIMA) or temporal features.\n")
}

cat("\nQ3: RF vs Ridge regression (nonlinearity test)?\n")
rf_vs_ridge <- ((ridge_rmse - rf_rmse) / ridge_rmse) * 100
cat(sprintf("    - vs Ridge regression: %+.1f%% improvement\n", rf_vs_ridge))

if (rf_rmse < ridge_rmse) {
  cat("    ✓ RF captures nonlinearities or interactions beyond linear model.\n")
} else {
  cat("    → Linear approximation sufficient; RF not adding much value.\n")
}

cat("\nMODEL CHARACTERIZATION:\n")
rf_r2 <- metrics_overall %>% filter(model == "RF_strict (Model C)") %>% pull(R2)
if (rf_r2 > 0.15) {
  cat("    Type: PREDICTIVE (R² > 0.15) — Model has moderate predictive power.\n")
} else if (rf_r2 > 0.05) {
  cat("    Type: WEAK PREDICTIVE (R² 0.05–0.15) — Some structure, mostly noise.\n")
} else {
  cat("    Type: DIAGNOSTIC (R² < 0.05) — Model is exploratory; use for interpretation.\n")
}

cat("\n=== END BASELINE COMPARISON ===\n\n")
