# =============================================================================
# 06_validate_LOOCV_external_strict.R — Leave-One-Country-Out CV
# =============================================================================
#
# OBJETIVO:
#   Implementar Leave-One-Country-Out Cross-Validation (LOOCV) para el modelo
#   estricto (Modelo C) en un panel de 22 países × 13 años (N=286).
#
# METODOLOGÍA CRÍTICA:
#   La IMPUTACIÓN ocurre DENTRO de cada fold (no global).
#   Para cada país holdout:
#     1. Entrenar datos = todos excepto país holdout
#     2. Computar medias de imputación SOLO desde entrenar
#     3. Aplicar esas medias a entrenar Y prueba
#     4. Entrenar ranger RF en entrenar
#     5. Predecir prueba
#     6. Guardar predicciones
#
# MODELO:
#   - ranger (Random Forest)
#   - num.trees = 1000
#   - mtry = floor(sqrt(n_features))
#   - min.node.size = 5
#   - importance = "permutation"
#   - seed = 42
#
# OUTPUTS:
#   - loocv_predictions_external_strict_R.csv (N=286)
#   - loocv_country_metrics_external_strict_R.csv (N=22)
#   - loocv_overall_metrics_external_strict_R.csv (N=1)
# =============================================================================

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ranger)
  library(tibble)
})

cat("\n=== 06. LOOCV VALIDATION: EXTERNAL STRICT MODEL (MODELO C) ===\n")

# ── 6.0 Verificar dependencias ───────────────────────────────────────────────
if (!exists("panel_model")) {
  source(here::here("02_scripts", "01_load_clean_sources.R"))
  source(here::here("02_scripts", "02_build_master_panel.R"))
  source(here::here("02_scripts", "03_construct_ICI.R"))
}
if (!exists("features_C")) {
  source(here::here("02_scripts", "04_define_variable_roles.R"))
}

# ── 6.1 Cargar modelo entrenado para obtener hiperparámetros ────────────────
rf_reference <- readRDS(file.path(PATHS$models, "rf_external_strict_R.rds"))
cat("  Modelo entrenado cargado de:", file.path(PATHS$models, "rf_external_strict_R.rds"), "\n")
cat("  Hyperparámetros de referencia:\n")
cat("    num.trees:", rf_reference$num.trees, "\n")
cat("    mtry:", rf_reference$mtry, "\n")
cat("    min.node.size:", rf_reference$min.node.size, "\n\n")

# ── 6.2 Preparar datos base para LOOCV ──────────────────────────────────────
# Seleccionar solo: iso3, year, ICI, y features_C
model_data <- panel_model %>%
  filter(!is.na(ICI)) %>%
  select(iso3, year, ICI, all_of(features_C)) %>%
  as_tibble()

cat("  Datos preparados:\n")
cat(sprintf("    N observaciones: %d\n", nrow(model_data)))
cat(sprintf("    Años: %d-%d\n", min(model_data$year), max(model_data$year)))
cat(sprintf("    Países: %d\n", n_distinct(model_data$iso3)))
cat(sprintf("    Features: %d\n\n", length(features_C)))

# ── 6.3 LOOCV: Dejar un país fuera en cada fold ─────────────────────────────
countries <- sort(unique(model_data$iso3))
n_countries <- length(countries)
loocv_predictions <- list()

cat("  Iniciando LOOCV con", n_countries, "países...\n\n")

for (i in seq_along(countries)) {
  holdout_country <- countries[i]

  # Partición train/test
  train_data <- model_data %>% filter(iso3 != holdout_country)
  test_data  <- model_data %>% filter(iso3 == holdout_country)

  message(sprintf("LOOCV fold %d/%d: holding out %s (n_test=%d)",
                  i, n_countries, holdout_country, nrow(test_data)))

  # ── Imputación: computar medias SOLO desde TRAIN ──────────────────────────
  train_means <- train_data %>%
    select(all_of(features_C)) %>%
    summarise(across(all_of(features_C), ~mean(., na.rm = TRUE)))

  # Fallback: medias globales si todas las obs de train para una variable son NA
  global_means <- train_means

  # ── Imputar TRAIN usando train_means ────────────────────────────────────────
  for (col in features_C) {
    missing_mask <- is.na(train_data[[col]])
    if (any(missing_mask)) {
      fill_value <- train_means[[col]]
      # Si la media de train es NA (todos NA en train), usar 0 como fallback
      if (is.na(fill_value)) {
        fill_value <- 0
      }
      train_data[[col]][missing_mask] <- fill_value
    }
  }

  # ── Imputar TEST usando train_means (NUNCA test_means) ────────────────────
  for (col in features_C) {
    missing_mask <- is.na(test_data[[col]])
    if (any(missing_mask)) {
      fill_value <- train_means[[col]]
      # Si la media de train es NA, usar fallback
      if (is.na(fill_value)) {
        fill_value <- 0
      }
      test_data[[col]][missing_mask] <- fill_value
    }
  }

  # ── Entrenar Random Forest ──────────────────────────────────────────────────
  formula_str <- paste("ICI", "~", paste(features_C, collapse = " + "))

  set.seed(MODEL_PARAMS$seed)
  rf_fold <- ranger::ranger(
    formula       = as.formula(formula_str),
    data          = train_data,
    num.trees     = MODEL_PARAMS$num_trees,
    mtry          = max(1, floor(sqrt(length(features_C)))),
    min.node.size = MODEL_PARAMS$min_node_size,
    importance    = "permutation",
    seed          = MODEL_PARAMS$seed,
    verbose       = FALSE
  )

  # ── Predicción en TEST ──────────────────────────────────────────────────────
  preds <- predict(rf_fold, data = test_data)$predictions

  # ── Guardar predicciones ────────────────────────────────────────────────────
  fold_predictions <- tibble(
    iso3           = test_data$iso3,
    year           = test_data$year,
    ICI_observed   = test_data$ICI,
    ICI_predicted  = preds,
    error          = preds - test_data$ICI
  )

  loocv_predictions[[i]] <- fold_predictions
}

# ── 6.4 Consolidar predicciones ──────────────────────────────────────────────
all_predictions <- bind_rows(loocv_predictions) %>%
  arrange(iso3, year)

cat("\n  Predicciones consolidadas:", nrow(all_predictions), "observaciones\n")

# ── 6.5 Validación básica ───────────────────────────────────────────────────
if (nrow(all_predictions) != 286) {
  warning("LOOCV no generó 286 predicciones. Obtenido:", nrow(all_predictions))
}
if (anyNA(all_predictions$ICI_predicted)) {
  warning("Hay NA en predicciones. Revisar imputación en LOOCV.")
}

# ── 6.6 Métricas globales (sobre todas las 286 predicciones) ────────────────
rmse_overall <- sqrt(mean((all_predictions$ICI_predicted -
                           all_predictions$ICI_observed)^2, na.rm = TRUE))
mae_overall  <- mean(abs(all_predictions$ICI_predicted -
                         all_predictions$ICI_observed), na.rm = TRUE)

# R² usando sum of squares
ss_res <- sum((all_predictions$ICI_predicted -
               all_predictions$ICI_observed)^2, na.rm = TRUE)
ss_tot <- sum((all_predictions$ICI_observed -
               mean(all_predictions$ICI_observed, na.rm = TRUE))^2, na.rm = TRUE)
r2_overall <- 1 - (ss_res / ss_tot)

overall_metrics <- tibble(
  RMSE  = round(rmse_overall, 4),
  MAE   = round(mae_overall, 4),
  R2    = round(r2_overall, 4),
  n_obs = nrow(all_predictions),
  n_countries = n_distinct(all_predictions$iso3),
  model = "rf_external_strict",
  note  = "Leave-One-Country-Out CV (Modelo C, publicación)"
)

# ── 6.7 Métricas por país ───────────────────────────────────────────────────
country_metrics <- all_predictions %>%
  group_by(iso3) %>%
  summarise(
    n_obs                = n(),
    RMSE                 = round(sqrt(mean((ICI_predicted - ICI_observed)^2)), 4),
    MAE                  = round(mean(abs(ICI_predicted - ICI_observed)), 4),
    mean_ICI_observed    = round(mean(ICI_observed, na.rm = TRUE), 2),
    mean_ICI_predicted   = round(mean(ICI_predicted, na.rm = TRUE), 2),
    mean_error           = round(mean(ICI_predicted - ICI_observed), 4),
    .groups = "drop"
  ) %>%
  arrange(desc(RMSE))

# ── 6.8 Guardar outputs ─────────────────────────────────────────────────────
dir.create(PATHS$out_tables, recursive = TRUE, showWarnings = FALSE)

# Predicciones detalladas
out_pred <- file.path(PATHS$out_tables, "loocv_predictions_external_strict_R.csv")
write_csv(all_predictions, out_pred)
cat("\n✓ Predicciones guardadas:", out_pred, "\n")

# Métricas por país
out_country <- file.path(PATHS$out_tables, "loocv_country_metrics_external_strict_R.csv")
write_csv(country_metrics, out_country)
cat("✓ Métricas por país guardadas:", out_country, "\n")

# Métricas globales
out_overall <- file.path(PATHS$out_tables, "loocv_overall_metrics_external_strict_R.csv")
write_csv(overall_metrics, out_overall)
cat("✓ Métricas globales guardadas:", out_overall, "\n")

# ── 6.9 Resumen impreso ──────────────────────────────────────────────────────
cat("\n" %+% strrep("=", 70) %+% "\n")
cat("RESULTADOS LOOCV — MODELO ESTRICTO (PUBLICACIÓN)\n")
cat(strrep("=", 70) %+% "\n")

cat("\n📊 MÉTRICAS GLOBALES (N=286 observaciones):\n")
cat(sprintf("  RMSE: %.4f\n", overall_metrics$RMSE))
cat(sprintf("  MAE:  %.4f\n", overall_metrics$MAE))
cat(sprintf("  R²:   %.4f\n", overall_metrics$R2))
cat(sprintf("  Países: %d | Años: 2011-2023\n\n", overall_metrics$n_countries))

cat("🏆 MEJOR PREDICCIÓN (RMSE mínimo):\n")
best_country <- country_metrics %>% slice(n())
cat(sprintf("  País: %s | RMSE: %.4f | MAE: %.4f | n: %d\n",
            best_country$iso3, best_country$RMSE, best_country$MAE, best_country$n_obs))

cat("\n❌ PEOR PREDICCIÓN (RMSE máximo):\n")
worst_country <- country_metrics %>% slice(1)
cat(sprintf("  País: %s | RMSE: %.4f | MAE: %.4f | n: %d\n",
            worst_country$iso3, worst_country$RMSE, worst_country$MAE, worst_country$n_obs))

cat("\n📋 DISTRIBUCIÓN DE PAÍSES POR ERROR:\n")
cat(sprintf("  Media RMSE país: %.4f\n", mean(country_metrics$RMSE)))
cat(sprintf("  Desv.Est RMSE país: %.4f\n", sd(country_metrics$RMSE)))
cat(sprintf("  Mediana RMSE país: %.4f\n", median(country_metrics$RMSE)))

cat("\n" %+% strrep("=", 70) %+% "\n")
cat("✓ LOOCV completado exitosamente.\n")
cat("✓ Validación lista para publicación.\n\n")

# Limpiar variable temporal
rm(loocv_predictions, all_predictions, rf_reference,
   model_data, countries, i, holdout_country, train_data, test_data,
   train_means, global_means, formula_str, rf_fold, preds, fold_predictions,
   rmse_overall, mae_overall, ss_res, ss_tot, r2_overall,
   col, missing_mask, fill_value)
