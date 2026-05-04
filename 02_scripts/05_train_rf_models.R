# =============================================================================
# 05_train_rf_models.R — Entrenamiento de los tres modelos Random Forest
# =============================================================================
#
# MODELOS:
#   A. rf_internal_R    — Descomposición interna (incluye componentes ICI)
#                         PROPÓSITO: Diagnóstico (qué dimensión pesa más)
#                         NO usar para publicación de predicción externa
#   B. rf_external_R    — Predictores externos (excluye componentes ICI)
#   C. rf_external_strict_R — Modelo estricto para publicación
#                              MÁXIMA exclusión de variables problemáticas
#
# MÉTODO: ranger (Random Forest, implementación rápida)
#   - num.trees = 1000
#   - mtry = floor(sqrt(p))
#   - min.node.size = 5
#   - importance = "permutation"
#   - seed = 42
#
# NOTA: El modelo C es el ÚNICO que debe citarse para conclusiones externas.
#       Los modelos A y B son diagnósticos o intermedios.
# =============================================================================

source(here::here("00_config", "config.R"))
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ranger)
  library(tibble)
})

cat("\n=== 05. ENTRENAMIENTO DE MODELOS RANDOM FOREST ===\n")

# ── 5.0 Dependencias ────────────────────────────────────────────────────────
if (!exists("panel_model")) {
  source(here::here("02_scripts", "01_load_clean_sources.R"))
  source(here::here("02_scripts", "02_build_master_panel.R"))
  source(here::here("02_scripts", "03_construct_ICI.R"))
}
if (!exists("features_C")) {
  source(here::here("02_scripts", "04_define_variable_roles.R"))
}

# ── 5.1 Función auxiliar: preparar datos para un modelo ──────────────────────
prepare_model_data <- function(panel, features, outcome = "ICI") {
  # Seleccionar variables relevantes
  cols_needed <- c("iso3", "year", outcome, features)
  cols_available <- intersect(cols_needed, names(panel))

  d <- panel %>%
    select(all_of(cols_available)) %>%
    filter(!is.na(.data[[outcome]]))

  # Imputar NA en features (media por país — para el modelo completo, no para LOOCV)
  # NOTA: En LOOCV se imputará DENTRO de cada fold (script 06).
  feat_in_data <- intersect(features, names(d))
  d <- d %>%
    group_by(iso3) %>%
    mutate(across(all_of(feat_in_data),
                  ~if_else(is.na(.), mean(., na.rm = TRUE), .))) %>%
    ungroup() %>%
    mutate(across(all_of(feat_in_data),
                  ~if_else(is.na(.), median(., na.rm = TRUE), .))) %>%
    # Reemplazar NaN por 0 si quedan
    mutate(across(all_of(feat_in_data), ~if_else(is.nan(.), 0, .)))

  list(data = d, features = feat_in_data)
}

# ── 5.2 Función auxiliar: entrenar Random Forest ─────────────────────────────
train_rf <- function(data, features, outcome = "ICI",
                     num_trees = MODEL_PARAMS$num_trees,
                     min_node = MODEL_PARAMS$min_node_size,
                     seed = MODEL_PARAMS$seed) {

  feat_available <- intersect(features, names(data))
  mtry_val <- max(1, floor(sqrt(length(feat_available))))

  formula_str <- paste(outcome, "~", paste(feat_available, collapse = " + "))

  set.seed(seed)
  rf <- ranger::ranger(
    formula       = as.formula(formula_str),
    data          = data,
    num.trees     = num_trees,
    mtry          = mtry_val,
    min.node.size = min_node,
    importance    = "permutation",
    seed          = seed,
    verbose       = FALSE
  )
  rf
}

# ── 5.3 Modelo A: Descomposición interna ─────────────────────────────────────
cat("\n  [A] Modelo de descomposición interna (diagnóstico)...\n")
prep_A <- prepare_model_data(panel_model, features_A)
rf_A   <- train_rf(prep_A$data, prep_A$features)
cat(sprintf("    R² OOB: %.4f | RMSE OOB: %.4f | Features: %d\n",
            rf_A$r.squared,
            sqrt(rf_A$prediction.error),
            length(prep_A$features)))

# ── 5.4 Modelo B: Predictores externos ───────────────────────────────────────
cat("\n  [B] Modelo de predictores externos...\n")
prep_B <- prepare_model_data(panel_model, features_B)
rf_B   <- train_rf(prep_B$data, prep_B$features)
cat(sprintf("    R² OOB: %.4f | RMSE OOB: %.4f | Features: %d\n",
            rf_B$r.squared,
            sqrt(rf_B$prediction.error),
            length(prep_B$features)))

# ── 5.5 Modelo C: Estricto (publicación) ─────────────────────────────────────
cat("\n  [C] Modelo estricto — PUBLICACIÓN...\n")

# Verificación final de seguridad
cat("  [SAFETY] Verificación final: ningún componente ICI en features_C...\n")
forbidden_check <- intersect(features_C,
  c("ICI", "D1_legal", "D2_ratification", "D3_fctc", "D4_wha",
    "D5_norm_change", "spar_cap1", "spar_all_raw", "wha_engagement",
    "pandem_index", "health_capacity", "institutional_quality",
    "ghsi_score", "v2ex_legconhog", "who_contrib_pc"))

if (length(forbidden_check) > 0) {
  stop("\n❌ STOP CRÍTICO: Variables prohibidas en features_C:\n",
       paste(forbidden_check, collapse = ", "),
       "\nEl pipeline no puede continuar. Revisar 04_define_variable_roles.R.")
}
cat("  ✓ Verificación pasada. Ninguna variable prohibida.\n\n")

prep_C <- prepare_model_data(panel_model, features_C)
rf_C   <- train_rf(prep_C$data, prep_C$features)
cat(sprintf("    R² OOB: %.4f | RMSE OOB: %.4f | Features: %d\n",
            rf_C$r.squared,
            sqrt(rf_C$prediction.error),
            length(prep_C$features)))

# ── 5.6 Importancia de variables (Modelo C) ──────────────────────────────────
vimp_C <- tibble(
  variable   = names(rf_C$variable.importance),
  importance = rf_C$variable.importance
) %>%
  arrange(desc(importance))

cat("\n  Top 15 variables por importancia (Modelo C, permutation):\n")
print(vimp_C %>% head(15), n = 15)

# ── 5.7 Guardar modelos ──────────────────────────────────────────────────────
dir.create(PATHS$models, recursive = TRUE, showWarnings = FALSE)

saveRDS(rf_A, file.path(PATHS$models, "rf_internal_R.rds"))
saveRDS(rf_B, file.path(PATHS$models, "rf_external_R.rds"))
saveRDS(rf_C, file.path(PATHS$models, "rf_external_strict_R.rds"))

cat("\n  Modelos guardados en:", PATHS$models, "\n")

# ── 5.8 Tabla de métricas OOB ───────────────────────────────────────────────
metrics_oob <- tibble(
  model       = c("A_internal", "B_external", "C_external_strict"),
  n_features  = c(length(prep_A$features),
                  length(prep_B$features),
                  length(prep_C$features)),
  n_obs       = c(nrow(prep_A$data), nrow(prep_B$data), nrow(prep_C$data)),
  R2_oob      = round(c(rf_A$r.squared, rf_B$r.squared, rf_C$r.squared), 4),
  RMSE_oob    = round(sqrt(c(rf_A$prediction.error,
                              rf_B$prediction.error,
                              rf_C$prediction.error)), 4),
  note        = c("Diagnóstico únicamente — incluye componentes ICI",
                  "Predictores externos sin componentes ICI",
                  "MODELO PUBLICACIÓN — máxima exclusión de variables problemáticas")
)

out_file <- file.path(PATHS$out_tables, "table_model_metrics_oob_R.csv")
write_csv(metrics_oob, out_file)
cat("\n  Métricas OOB guardadas:", out_file, "\n")
print(metrics_oob)

cat("\n✓ Los tres modelos entrenados exitosamente.\n")
cat("✓ Modelo para publicación: rf_external_strict_R.rds\n")
