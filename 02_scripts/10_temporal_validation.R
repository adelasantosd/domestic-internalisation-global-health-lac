# =============================================================================
# 10_temporal_validation.R — Temporal Validation (Rolling Forward)
# =============================================================================
#
# OBJETIVO:
#   Evaluar capacidad del Modelo C para predecir AÑOS FUTUROS no vistos
#   (evaluación temporal, no solo países holdout).
#
# METODOLOGÍA:
#   Rolling forward splits:
#     Split 1: Train 2011–2018 → Test 2019–2023 (n_test = 110)
#     Split 2: Train 2011–2019 → Test 2020–2023 (n_test = 88)
#     Split 3: Train 2011–2020 → Test 2021–2023 (n_test = 66)
#     Split 4: Train 2011–2021 → Test 2022–2023 (n_test = 44)
#
#   Para cada split:
#     - Imputación se calcula SOLO desde TRAIN
#     - Se entrena RF con features_C en datos imputados
#     - Se predice TODOS los países en años de TEST
#     - Comparar vs baselines (global mean, year mean, ICI_lag1)
#
# OUTPUTS:
#   - table_temporal_validation_R.csv (split × modelo × métricas)
#   - temporal_validation_predictions_R.csv (predicciones individuales)
#   - fig_temporal_validation_observed_predicted_R.pdf & .png
#   - fig_temporal_validation_errors_R.pdf & .png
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

cat("\n=== 10. TEMPORAL VALIDATION (ROLLING FORWARD) ===\n\n")

# ── Define %+% operator ────────────────────────────────────────────────────────
"%+%" <- function(a, b) paste0(a, b)

# =============================================================================
# 10.0 LOAD PANEL DATA
# =============================================================================

cat("  Loading panel data...\n")

panel <- read_csv(
  file.path(PATHS$data_proc, "panel_with_ICI_R.csv"),
  show_col_types = FALSE
)

# Load features_C
if (!exists("features_C")) {
  source(here::here("02_scripts", "04_define_variable_roles.R"))
}

panel_model <- panel %>%
  filter(!is.na(ICI)) %>%
  select(iso3, year, ICI, all_of(features_C)) %>%
  as_tibble()

cat("    ✓ Panel:", nrow(panel_model), "observations,", n_distinct(panel_model$iso3), "countries\n")
cat("    ✓ Years:", min(panel_model$year), "–", max(panel_model$year), "\n\n")

# =============================================================================
# 10.1 DEFINE TEMPORAL SPLITS
# =============================================================================

cat("  Defining temporal splits...\n\n")

splits <- list(
  list(
    label = "Split 1",
    train_end = 2018,
    test_start = 2019,
    test_end = 2023
  ),
  list(
    label = "Split 2",
    train_end = 2019,
    test_start = 2020,
    test_end = 2023
  ),
  list(
    label = "Split 3",
    train_end = 2020,
    test_start = 2021,
    test_end = 2023
  ),
  list(
    label = "Split 4",
    train_end = 2021,
    test_start = 2022,
    test_end = 2023
  )
)

# =============================================================================
# 10.2 HELPER FUNCTION: Compute metrics
# =============================================================================

compute_metrics <- function(observed, predicted, label = "") {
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
      correlation = NA_real_
    ))
  }

  residuals <- obs_clean - pred_clean
  mse <- mean(residuals^2)
  rmse <- sqrt(mse)
  mae <- mean(abs(residuals))

  ss_tot <- sum((obs_clean - mean(obs_clean))^2)
  ss_res <- sum(residuals^2)
  r2 <- 1 - (ss_res / ss_tot)

  cor_val <- if (n > 1) cor(obs_clean, pred_clean, use = "complete.obs") else NA_real_

  tibble(
    model = label,
    n = n,
    RMSE = rmse,
    MAE = mae,
    R2 = r2,
    correlation = cor_val
  )
}

# =============================================================================
# 10.3 PROCESS EACH SPLIT
# =============================================================================

all_metrics <- tibble()
all_predictions <- tibble()

for (split_idx in seq_along(splits)) {
  split_info <- splits[[split_idx]]
  split_label <- split_info$label
  train_end <- split_info$train_end
  test_start <- split_info$test_start
  test_end <- split_info$test_end

  cat(sprintf("\n%s: Train 2011–%d → Test %d–%d\n", split_label, train_end, test_start, test_end))

  # Partition
  train_data <- panel_model %>% filter(year <= train_end)
  test_data  <- panel_model %>% filter(year >= test_start & year <= test_end)

  n_test <- nrow(test_data)
  train_years <- sprintf("2011–%d", train_end)
  test_years <- sprintf("%d–%d", test_start, test_end)

  cat(sprintf("  n_train=%d, n_test=%d\n", nrow(train_data), n_test))

  # ── 10.3a: Imputation from TRAINING only ─────────────────────────────────
  train_means <- train_data %>%
    select(all_of(features_C)) %>%
    summarise(across(all_of(features_C), ~ mean(., na.rm = TRUE)))

  # Apply to train and test
  for (feat in features_C) {
    train_data[[feat]][is.na(train_data[[feat]])] <- train_means[[feat]]
    test_data[[feat]][is.na(test_data[[feat]])] <- train_means[[feat]]
  }

  # ── 10.3b: Train RF ─────────────────────────────────────────────────────
  X_train <- train_data %>%
    select(all_of(features_C)) %>%
    as.matrix()
  y_train <- train_data$ICI

  mtry_val <- floor(sqrt(length(features_C)))

  rf_model <- ranger(
    x = X_train,
    y = y_train,
    num.trees = MODEL_PARAMS$num_trees,
    mtry = mtry_val,
    min.node.size = MODEL_PARAMS$min_node_size,
    seed = MODEL_PARAMS$seed
  )

  cat(sprintf("  ✓ RF trained: %d trees, mtry=%d\n", rf_model$num.trees, rf_model$mtry))

  # ── 10.3c: Predict test ─────────────────────────────────────────────────
  X_test <- test_data %>%
    select(all_of(features_C)) %>%
    as.matrix()

  pred_rf <- predict(rf_model, X_test)$predictions

  # ── 10.3d: Baseline 1 - Global train mean ─────────────────────────────
  global_mean_train <- mean(train_data$ICI, na.rm = TRUE)
  pred_global <- rep(global_mean_train, nrow(test_data))

  # ── 10.3e: Baseline 2 - Year mean (from train) ─────────────────────────
  year_means_train <- train_data %>%
    group_by(year) %>%
    summarise(year_mean = mean(ICI, na.rm = TRUE), .groups = "drop")

  pred_year <- test_data %>%
    left_join(year_means_train, by = "year") %>%
    mutate(
      pred = if_else(is.na(year_mean), global_mean_train, year_mean)
    ) %>%
    pull(pred)

  # ── 10.3f: Baseline 3 - ICI_lag1 (actual observed values) ──────────────
  # For temporal validation, we use the ACTUAL observed ICI_lag1 values
  # (not predictions). This tests whether past real values outperform the model.
  test_data_with_lag <- test_data %>%
    arrange(iso3, year) %>%
    group_by(iso3) %>%
    mutate(ICI_lag1 = lag(ICI, 1)) %>%
    ungroup()

  pred_lag1 <- test_data_with_lag %>%
    mutate(
      pred = if_else(is.na(ICI_lag1), global_mean_train, ICI_lag1)
    ) %>%
    pull(pred)

  # ── 10.3g: Compute metrics for this split ───────────────────────────────
  split_metrics <- bind_rows(
    compute_metrics(test_data$ICI, pred_rf, "RF_strict (Model C)"),
    compute_metrics(test_data$ICI, pred_global, "Global train mean"),
    compute_metrics(test_data$ICI, pred_year, "Year mean (from train)"),
    compute_metrics(test_data$ICI, pred_lag1, "ICI_lag1 (actual)")
  ) %>%
    mutate(
      split_label = split_label,
      train_years = train_years,
      test_years = test_years,
      n_train = nrow(train_data),
      n_test = n_test,
      .before = model
    )

  all_metrics <- bind_rows(all_metrics, split_metrics)

  cat(sprintf("  ✓ Metrics computed\n"))

  # ── 10.3h: Store individual predictions ──────────────────────────────
  split_preds <- test_data %>%
    select(iso3, year, ICI) %>%
    mutate(
      split_label = split_label,
      ICI_predicted_rf = pred_rf,
      ICI_predicted_global_mean = pred_global,
      ICI_predicted_year_mean = pred_year,
      ICI_predicted_ICI_lag1 = pred_lag1
    ) %>%
    select(iso3, year, split_label, ICI, ICI_predicted_rf, ICI_predicted_global_mean,
           ICI_predicted_year_mean, ICI_predicted_ICI_lag1)

  all_predictions <- bind_rows(all_predictions, split_preds)
}

# =============================================================================
# 10.4 EXPORT RESULTS
# =============================================================================

cat("\n\n=== EXPORTING RESULTS ===\n\n")

# Export metrics summary
write_csv(all_metrics, file.path(PATHS$out_tables, "table_temporal_validation_R.csv"))
cat("  ✓ Metrics summary exported:\n")
cat("    ", file.path(PATHS$out_tables, "table_temporal_validation_R.csv"), "\n\n")

# Export predictions
write_csv(all_predictions, file.path(PATHS$out_tables, "temporal_validation_predictions_R.csv"))
cat("  ✓ Individual predictions exported:\n")
cat("    ", file.path(PATHS$out_tables, "temporal_validation_predictions_R.csv"), "\n\n")

# Print summary table
cat("TEMPORAL VALIDATION SUMMARY:\n\n")
print(all_metrics)

# =============================================================================
# 10.5 FIGURE 1: Observed vs Predicted by Split
# =============================================================================

cat("\n\nCreating Figure 1: Observed vs Predicted by Split...\n")

# Reshape predictions for plotting
plot_data_obs_pred <- all_predictions %>%
  pivot_longer(
    cols = starts_with("ICI_predicted"),
    names_to = "model_type",
    values_to = "predicted",
    names_prefix = "ICI_predicted_"
  ) %>%
  mutate(
    model_type = gsub("_", " ", model_type),
    model_type = ifelse(model_type == "rf", "RF_strict (Model C)", model_type)
  )

# Country ordering by mean ICI (for visual clarity)
country_order <- all_predictions %>%
  group_by(iso3) %>%
  summarise(mean_ICI = mean(ICI), .groups = "drop") %>%
  arrange(desc(mean_ICI)) %>%
  pull(iso3)

plot_data_obs_pred$iso3 <- factor(plot_data_obs_pred$iso3, levels = country_order)

# Create faceted scatter plot
fig1 <- ggplot(plot_data_obs_pred, aes(x = ICI, y = predicted, color = iso3)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black", alpha = 0.3) +
  facet_grid(model_type ~ split_label) +
  labs(
    title = "Temporal Validation: Observed vs Predicted ICI by Model and Split",
    subtitle = "22 countries, 13 years; colored by country",
    x = "Observed ICI",
    y = "Predicted ICI",
    color = "Country"
  ) +
  theme_minimal() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 7),
    strip.text = element_text(size = 9)
  ) +
  coord_fixed(xlim = c(0, 100), ylim = c(0, 100))

# Save
pdf_path_1 <- file.path(PATHS$out_figs, "fig_temporal_validation_observed_predicted_R.pdf")
png_path_1 <- file.path(PATHS$out_figs, "fig_temporal_validation_observed_predicted_R.png")

ggsave(pdf_path_1, fig1, width = 12, height = 8, device = "pdf")
ggsave(png_path_1, fig1, width = 12, height = 8, device = "png")

cat("  ✓ Figure 1 saved:\n")
cat("    PDF:", pdf_path_1, "\n")
cat("    PNG:", png_path_1, "\n\n")

# =============================================================================
# 10.6 FIGURE 2: RMSE and R² by Model across Splits
# =============================================================================

cat("Creating Figure 2: RMSE and R² by Model across Splits...\n")

plot_data_metrics <- all_metrics %>%
  select(split_label, model, RMSE, R2) %>%
  pivot_longer(
    cols = c(RMSE, R2),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = factor(metric, levels = c("RMSE", "R2")),
    split_label = factor(split_label, levels = c("Split 1", "Split 2", "Split 3", "Split 4"))
  )

# Reorder models
model_order <- c("RF_strict (Model C)", "ICI_lag1 (actual)", "Year mean (from train)", "Global train mean")
plot_data_metrics$model <- factor(plot_data_metrics$model, levels = model_order)

fig2 <- ggplot(plot_data_metrics, aes(x = split_label, y = value, fill = model, group = model)) +
  geom_col(position = "dodge", colour = "black", size = 0.2) +
  facet_wrap(~ metric, scales = "free_y", nrow = 1) +
  labs(
    title = "Temporal Validation: Model Performance across Rolling Splits",
    subtitle = "RMSE (lower better) | R² (higher better)",
    x = "Test Period",
    y = "Metric Value",
    fill = "Model"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

pdf_path_2 <- file.path(PATHS$out_figs, "fig_temporal_validation_errors_R.pdf")
png_path_2 <- file.path(PATHS$out_figs, "fig_temporal_validation_errors_R.png")

ggsave(pdf_path_2, fig2, width = 10, height = 6, device = "pdf")
ggsave(png_path_2, fig2, width = 10, height = 6, device = "png")

cat("  ✓ Figure 2 saved:\n")
cat("    PDF:", pdf_path_2, "\n")
cat("    PNG:", png_path_2, "\n\n")

# =============================================================================
# 10.7 DIAGNOSTIC INTERPRETATION
# =============================================================================

cat("\n=== DIAGNOSTIC SUMMARY ===\n\n")

# Extract key stats
loocv_metrics <- read_csv(
  file.path(PATHS$out_tables, "loocv_overall_metrics_external_strict_R.csv"),
  show_col_types = FALSE
) %>% filter(metric %in% c("RMSE", "R2")) %>% pivot_wider(names_from = metric, values_from = value)

loocv_r2 <- loocv_metrics$R2
loocv_rmse <- loocv_metrics$RMSE

# Temporal metrics
temporal_rf <- all_metrics %>%
  filter(model == "RF_strict (Model C)") %>%
  summarise(
    mean_RMSE = mean(RMSE),
    mean_R2 = mean(R2)
  )

temporal_lag1 <- all_metrics %>%
  filter(model == "ICI_lag1 (actual)") %>%
  summarise(
    mean_RMSE = mean(RMSE),
    mean_R2 = mean(R2)
  )

cat("COMPARISON: LOOCV (country holdout) vs TEMPORAL (future years)\n\n")
cat(sprintf("LOOCV (Model C):\n  RMSE = %.4f\n  R² = %.4f\n\n", loocv_rmse, loocv_r2))
cat(sprintf("Temporal (avg across splits):\n  RF RMSE = %.4f\n  RF R² = %.4f\n",
            temporal_rf$mean_RMSE, temporal_rf$mean_R2))

if (temporal_rf$mean_RMSE < loocv_rmse && temporal_rf$mean_R2 > loocv_r2) {
  cat("  ✓ Temporal RMSE LOWER and R² HIGHER than LOOCV.\n")
  cat("    → Model is BETTER at predicting future years than unseen countries.\n")
} else if (temporal_rf$mean_RMSE > loocv_rmse && temporal_rf$mean_R2 < loocv_r2) {
  cat("  ✗ Temporal RMSE HIGHER and R² LOWER than LOOCV.\n")
  cat("    → Model is WORSE at predicting future years. Country structure is important.\n")
} else {
  cat("  ~ Mixed: Trade-off between country and temporal generalization.\n")
}

cat("\nPATH DEPENDENCE (ICI_lag1 vs RF):\n\n")
cat(sprintf("ICI_lag1 (actual) temporal RMSE = %.4f\n", temporal_lag1$mean_RMSE))
cat(sprintf("RF temporal RMSE = %.4f\n\n", temporal_rf$mean_RMSE))

if (temporal_rf$mean_RMSE < temporal_lag1$mean_RMSE) {
  cat("  ✓ RF outperforms ICI_lag1 in temporal prediction.\n")
  cat("    → Model captures dynamics beyond simple path dependence.\n")
} else {
  cat("  ✗ ICI_lag1 outperforms or equals RF.\n")
  cat("    → Strong path dependence: Current ICI largely determined by prior year.\n")
  cat("    → Recommendation: Use autoregressive (AR) models or GARCH variants.\n")
}

cat("\nTEMPORAL DEGRADATION (Test window extension):\n\n")
temporal_by_split <- all_metrics %>%
  filter(model == "RF_strict (Model C)") %>%
  arrange(split_label)

print(temporal_by_split %>% select(split_label, RMSE, R2))

rmse_trend <- temporal_by_split %>% pull(RMSE)
r2_trend <- temporal_by_split %>% pull(R2)

if (all(diff(rmse_trend) > 0)) {
  cat("\n  ✓ MONOTONIC degradation: RMSE increases as test horizon extends.\n")
  cat("    → Natural: harder to predict further into the future.\n")
} else if (all(diff(rmse_trend) < 0)) {
  cat("\n  ✗ IMPROVEMENT across splits: RMSE decreases. Anomaly detected.\n")
  cat("    → Investigate: may indicate overfitting to later years in training.\n")
} else {
  cat("\n  ~ MIXED trend: RMSE fluctuates across splits.\n")
}

cat("\n=== END TEMPORAL VALIDATION ===\n\n")
