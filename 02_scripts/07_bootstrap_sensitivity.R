# =============================================================================
# 07_bootstrap_sensitivity.R — DEPRECATED
# =============================================================================
#
# ██████████████████████████████████████████████████████████████████████████
# ██  DEPRECATED — DO NOT USE OUTPUTS FOR PUBLICATION                     ██
# ██  Audit date: 2026-05-02                                               ██
# ██  Reason: Two compounding bugs produce invalid CIs (7.76–7.76):        ██
# ██  BUG 1: set.seed(42) INSIDE loop → same model every iteration        ██
# ██  BUG 2: predicts on original_data (in-sample), NOT OOB countries     ██
# ██  Use: 12_bootstrap_loocv_uncertainty.R (corrected bootstrap)         ██
# ██  See: 05_docs/audit_bootstrap_circularity_report.md                  ██
# ██  Old outputs: 04_outputs/_deprecated_bootstrap/                      ██
# ██████████████████████████████████████████████████████████████████████████
#
# OBJETIVO ORIGINAL:
#   Implementar cluster bootstrap (por país) para estimar intervalos de
#   confianza al 95% para las métricas de rendimiento del modelo estricto
#   (Modelo C) sobre el panel de 22 países × 13 años (N=286).
#
# METODOLOGÍA CRÍTICA:
#   Bootstrap CLUSTER: en cada iteración k (k=1,...,500):
#     1. Muestrear 22 países CON REEMPLAZO (algunos países pueden repetirse)
#     2. Extraer TODOS los años para esos países (respeta estructura panel)
#     3. Si un país se muestrea m veces, sus observaciones aparecen m veces
#     4. Imputar DENTRO del sample bootstrap (medias de boot_data)
#     5. Entrenar ranger RF en datos bootstrap con hiperparámetros fijos
#     6. Predecir en el PANEL ORIGINAL (con imputación de paso 4)
#     7. Computar RMSE, MAE, R² en predicciones sobre panel original
#     8. Guardar métricas del bootstrap
#
# MODELO:
#   - ranger (Random Forest)
#   - num.trees = 1000
#   - mtry = floor(sqrt(n_features))
#   - min.node.size = 5
#   - importance = "permutation"
#   - seed = 42 (fijo, antes del loop)
#
# MANEJO DE ERRORES:
#   - Si una variante bootstrap crea un dataset con varianza cero en alguna
#     feature, saltear con tryCatch e incrementar contador de fallos.
#   - Al final, reportar número de fallos y avisos si hay muchos.
#
# OUTPUTS:
#   - bootstrap_results_external_strict_R.csv (500 rows)
#     Columnas: boot_id, RMSE, MAE, R2
#   - bootstrap_ci95_external_strict_R.csv (3 rows, una por métrica)
#     Columnas: metric, mean, sd, ci_lower_2.5, ci_upper_97.5, n_boot
#
# PROGRESO:
#   - Cada 50 iteraciones: print "Bootstrap iteration X/500..."
# =============================================================================

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ranger)
  library(tibble)
  library(purrr)
})

cat("\n=== 07. BOOTSTRAP SENSITIVITY: CLUSTER BOOTSTRAP CONFIDENCE INTERVALS ===\n")

# ── 7.0 Verificar dependencias ───────────────────────────────────────────────
if (!exists("panel_model")) {
  source(here::here("02_scripts", "01_load_clean_sources.R"))
  source(here::here("02_scripts", "02_build_master_panel.R"))
  source(here::here("02_scripts", "03_construct_ICI.R"))
}
if (!exists("features_C")) {
  source(here::here("02_scripts", "04_define_variable_roles.R"))
}

# ── 7.1 Cargar tabla de roles de variables ──────────────────────────────────
var_roles_file <- file.path(PATHS$out_tables, "table_variable_roles_used_R.csv")
if (!file.exists(var_roles_file)) {
  stop("\n❌ No se encontró table_variable_roles_used_R.csv en ",
       PATHS$out_tables, "\nEjecutar 04_define_variable_roles.R primero.")
}

var_roles_table <- read_csv(var_roles_file, show_col_types = FALSE)
cat("  Tabla de roles cargada de:", var_roles_file, "\n")

# Extraer features_C desde la tabla (variables donde in_model_C == TRUE)
features_C_from_table <- var_roles_table %>%
  filter(in_model_C == TRUE) %>%
  pull(variable)

cat("  features_C desde tabla: ", length(features_C_from_table), "variables\n")

# Verificar consistencia: ¿features_C en memoria coincide con tabla?
if (!setequal(features_C, features_C_from_table)) {
  warning("⚠️  ADVERTENCIA: features_C en memoria ≠ features_C en tabla.")
  warning("   Usando features_C_from_table de la tabla guardada.")
  features_C <- features_C_from_table
}

# ── 7.2 VERIFICACIÓN CRÍTICA: no hay variables prohibidas en features_C ─────
FORBIDDEN_STRICT <- c(
  # Outcome
  "ICI", "ICI_alta", "ICI_categoria", "ICI_high",
  # Componentes ICI directos
  "D1_legal", "D2_ratification", "D3_fctc", "D4_wha", "D5_norm_change",
  # Proxies y bases de componentes ICI
  "spar_cap1", "spar_all_raw",
  "wha_engagement",
  "pandem_index", "D5_norm_covid", "lex_emergency_score",
  # Sub-componentes de D2 (bases de ratification)
  "IHR_2005", "IHR_A2016", "IHR_A2022", "IHR_A2024",
  "IHR_rejection_article", "FCTC_party", "FCTC_year",
  # Bases de D4
  "participation_event_it", "leadership_event_it",
  # Variables marcadas como sensitivity_only
  "v2ex_legconhog", "who_contrib_pc",
  # Compuestos circulares
  "health_capacity", "institutional_quality",
  # Scores GHSI (sospechoso, no en Blueprint)
  "ghsi_score",
  # Lags de componentes ICI
  "D1_legal_lag1", "wha_engagement_lag1", "spar_cap1_lag1",
  # Variables de identificación y metadata
  "obs_id", "pais",
  # Sub-indices pandem (bases de D5)
  "pandem_leg_limits", "pandem_disinformation", "pandem_media",
  # Contribuciones WHO
  "who_contrib_usd"
)

cat("\n  [SAFETY] Verificando que no hay variables prohibidas en features_C...\n")
violations <- intersect(features_C, FORBIDDEN_STRICT)

if (length(violations) > 0) {
  cat("\n  ❌ STOP: Variables prohibidas detectadas en features_C:\n")
  cat("     ", paste(violations, collapse = ", "), "\n")
  stop(
    "CIRCULARIDAD DETECTADA: Las siguientes variables están prohibidas ",
    "pero fueron seleccionadas como features:\n",
    paste(violations, collapse = ", "),
    "\nRevisa variable_roles.csv y la lógica de exclusión."
  )
} else {
  cat("  ✓ Ninguna variable prohibida en features_C.\n\n")
}

# ── 7.3 Preparar datos base para bootstrap ───────────────────────────────────
model_data <- panel_model %>%
  filter(!is.na(ICI)) %>%
  select(iso3, year, ICI, all_of(features_C)) %>%
  as_tibble()

cat("  Datos preparados para bootstrap:\n")
cat(sprintf("    N observaciones: %d\n", nrow(model_data)))
cat(sprintf("    Años: %d-%d\n", min(model_data$year), max(model_data$year)))
cat(sprintf("    Países: %d\n", n_distinct(model_data$iso3)))
cat(sprintf("    Features: %d\n\n", length(features_C)))

# ── 7.4 Parámetros del bootstrap ────────────────────────────────────────────
n_boot <- MODEL_PARAMS$n_boot  # 500
countries_unique <- sort(unique(model_data$iso3))
n_countries <- length(countries_unique)

cat("  Parámetros del bootstrap:\n")
cat(sprintf("    n_boot: %d\n", n_boot))
cat(sprintf("    n_países únicos: %d\n", n_countries))
cat(sprintf("    Diseño: cluster (muestra países con reemplazo)\n\n"))

# ── 7.5 Función auxiliar: entrenar RF y predecir ────────────────────────────
fit_and_predict_bootstrap <- function(boot_data, original_data, features,
                                      outcome = "ICI",
                                      num_trees = MODEL_PARAMS$num_trees,
                                      min_node = MODEL_PARAMS$min_node_size,
                                      seed = MODEL_PARAMS$seed) {
  #
  # INPUT:
  #   boot_data: datos bootstrap con iso3, year, outcome, features
  #   original_data: panel original (completo) para predicción
  #   features: vector de nombres de variables
  #
  # OUTPUT:
  #   Lista con RMSE, MAE, R2 calculados en original_data
  #
  # METODOLOGÍA:
  #   1. Imputar NA en boot_data (medias de boot_data)
  #   2. Entrenar RF en boot_data
  #   3. Imputar NA en original_data usando medias de boot_data
  #   4. Predecir en original_data imputado
  #   5. Computar métricas
  #

  # --- Imputación DENTRO de boot_data ---
  boot_means <- boot_data %>%
    select(all_of(features)) %>%
    summarise(across(all_of(features), ~mean(., na.rm = TRUE)))

  for (col in features) {
    missing_mask <- is.na(boot_data[[col]])
    if (any(missing_mask)) {
      fill_value <- boot_means[[col]]
      if (is.na(fill_value)) {
        fill_value <- 0
      }
      boot_data[[col]][missing_mask] <- fill_value
    }
  }

  # --- Imputar original_data usando medias de boot_data ---
  original_imputed <- original_data

  for (col in features) {
    missing_mask <- is.na(original_imputed[[col]])
    if (any(missing_mask)) {
      fill_value <- boot_means[[col]]
      if (is.na(fill_value)) {
        fill_value <- 0
      }
      original_imputed[[col]][missing_mask] <- fill_value
    }
  }

  # --- Entrenar RF en boot_data ---
  formula_str <- paste(outcome, "~", paste(features, collapse = " + "))

  set.seed(seed)
  rf_boot <- ranger::ranger(
    formula       = as.formula(formula_str),
    data          = boot_data,
    num.trees     = num_trees,
    mtry          = max(1, floor(sqrt(length(features)))),
    min.node.size = min_node,
    importance    = "permutation",
    seed          = seed,
    verbose       = FALSE
  )

  # --- Predecir en original_imputed ---
  preds <- predict(rf_boot, data = original_imputed)$predictions

  # --- Computar métricas ---
  obs <- original_imputed[[outcome]]

  rmse <- sqrt(mean((preds - obs)^2, na.rm = TRUE))
  mae  <- mean(abs(preds - obs), na.rm = TRUE)

  # R² usando sum of squares
  ss_res <- sum((preds - obs)^2, na.rm = TRUE)
  ss_tot <- sum((obs - mean(obs, na.rm = TRUE))^2, na.rm = TRUE)
  r2 <- 1 - (ss_res / ss_tot)

  list(RMSE = rmse, MAE = mae, R2 = r2)
}

# ── 7.6 LOOP BOOTSTRAP CON CLUSTER DESIGN ───────────────────────────────────
cat("  Iniciando bootstrap con cluster design...\n\n")

bootstrap_results <- list()
n_failed <- 0

for (b in seq_len(n_boot)) {

  # --- Reportar progreso cada 50 iteraciones ---
  if (b %% 50 == 0 || b == 1) {
    cat(sprintf("  Bootstrap iteration %d/%d...\n", b, n_boot))
  }

  # --- CLUSTER SAMPLE: muestrear 22 países CON REEMPLAZO ---
  countries_boot <- sample(countries_unique, size = n_countries, replace = TRUE)

  # --- Construir dataset bootstrap: bind all rows for sampled countries ---
  boot_data <- map_dfr(countries_boot, function(country) {
    model_data %>% filter(iso3 == country)
  })

  # --- Intentar entrenar y predecir; capturar errores por varianza cero ---
  tryCatch(
    {
      metrics <- fit_and_predict_bootstrap(
        boot_data, model_data, features_C,
        outcome = "ICI",
        num_trees = MODEL_PARAMS$num_trees,
        min_node = MODEL_PARAMS$min_node_size,
        seed = MODEL_PARAMS$seed
      )

      bootstrap_results[[b]] <- tibble(
        boot_id = b,
        RMSE    = round(metrics$RMSE, 4),
        MAE     = round(metrics$MAE, 4),
        R2      = round(metrics$R2, 4)
      )
    },
    error = function(e) {
      # Capturar error (e.g., varianza cero)
      warning(sprintf(
        "Bootstrap iteration %d: Error al entrenar. Saltando.\n  Detalle: %s",
        b, conditionMessage(e)
      ))
      n_failed <<- n_failed + 1
      NULL
    }
  )
}

# Consolidar resultados válidos (puede haber NULL si hubo errores)
bootstrap_results_valid <- compact(bootstrap_results)
bootstrap_df <- bind_rows(bootstrap_results_valid)

cat(sprintf("\n  Bootstrap completado: %d iteraciones válidas, %d fallos.\n",
            nrow(bootstrap_df), n_failed))

if (n_failed > 20) {
  warning(sprintf(
    "⚠️  ADVERTENCIA: %d iteraciones fallaron (>20). ",
    n_failed,
    "Verificar datos o revisar features_C."
  ))
}

# ── 7.7 Computar intervalos de confianza ────────────────────────────────────
cat("\n  Computando intervalos de confianza al 95%...\n")

ci_results <- tibble(
  metric         = c("RMSE", "MAE", "R2"),
  mean           = round(c(
    mean(bootstrap_df$RMSE, na.rm = TRUE),
    mean(bootstrap_df$MAE, na.rm = TRUE),
    mean(bootstrap_df$R2, na.rm = TRUE)
  ), 4),
  sd             = round(c(
    sd(bootstrap_df$RMSE, na.rm = TRUE),
    sd(bootstrap_df$MAE, na.rm = TRUE),
    sd(bootstrap_df$R2, na.rm = TRUE)
  ), 4),
  ci_lower_2.5   = round(c(
    quantile(bootstrap_df$RMSE, probs = 0.025, na.rm = TRUE),
    quantile(bootstrap_df$MAE, probs = 0.025, na.rm = TRUE),
    quantile(bootstrap_df$R2, probs = 0.025, na.rm = TRUE)
  ), 4),
  ci_upper_97.5  = round(c(
    quantile(bootstrap_df$RMSE, probs = 0.975, na.rm = TRUE),
    quantile(bootstrap_df$MAE, probs = 0.975, na.rm = TRUE),
    quantile(bootstrap_df$R2, probs = 0.975, na.rm = TRUE)
  ), 4),
  n_boot         = nrow(bootstrap_df)
)

# ── 7.8 Cargar modelo entrenado para OOB como referencia ────────────────────
rf_reference <- readRDS(file.path(PATHS$models, "rf_external_strict_R.rds"))

oob_rmse <- sqrt(rf_reference$prediction.error)
oob_r2   <- rf_reference$r.squared

cat("  Métricas OOB del modelo entrenado (referencia):\n")
cat(sprintf("    OOB RMSE: %.4f\n", oob_rmse))
cat(sprintf("    OOB R²: %.4f\n\n", oob_r2))

# ── 7.9 Guardar resultados ──────────────────────────────────────────────────
dir.create(PATHS$out_tables, recursive = TRUE, showWarnings = FALSE)

# Archivo 1: resultados detallados del bootstrap (500 filas)
out_results <- file.path(PATHS$out_tables, "bootstrap_results_external_strict_R.csv")
write_csv(bootstrap_df, out_results)
cat("\n✓ Resultados bootstrap guardados:", out_results, "\n")

# Archivo 2: ICs resumidos (3 filas, una por métrica)
out_ci <- file.path(PATHS$out_tables, "bootstrap_ci95_external_strict_R.csv")
write_csv(ci_results, out_ci)
cat("✓ ICs al 95% guardados:", out_ci, "\n")

# ── 7.10 Resumen impreso ────────────────────────────────────────────────────
cat("\n" %+% strrep("=", 75) %+% "\n")
cat("RESULTADOS BOOTSTRAP — MODELO ESTRICTO (PUBLICACIÓN)\n")
cat("Cluster bootstrap (n=500 iteraciones, muestreo de países con reemplazo)\n")
cat(strrep("=", 75) %+% "\n")

cat("\n📊 INTERVALOS DE CONFIANZA AL 95% (Percentil 2.5 - 97.5):\n\n")

print(ci_results, n = nrow(ci_results))

cat("\n🎯 COMPARACIÓN CON OOB (modelo entrenado como referencia):\n")
cat(sprintf("  OOB RMSE: %.4f  |  Bootstrap media RMSE: %.4f\n",
            oob_rmse,
            ci_results %>% filter(metric == "RMSE") %>% pull(mean)))
cat(sprintf("  OOB R²:   %.4f  |  Bootstrap media R²:   %.4f\n",
            oob_r2,
            ci_results %>% filter(metric == "R2") %>% pull(mean)))

cat("\n📈 INFORMACIÓN DE BOOTSTRAP:\n")
cat(sprintf("  Iteraciones válidas: %d / %d\n", nrow(bootstrap_df), n_boot))
cat(sprintf("  Iteraciones fallidas: %d\n", n_failed))
cat(sprintf("  Diseño: Cluster bootstrap (muestreo de %d países con reemplazo)\n", n_countries))

cat("\n" %+% strrep("=", 75) %+% "\n")
cat("✓ Bootstrap sensitivity completado exitosamente.\n")
cat("✓ Archivos guardados listos para publicación.\n\n")

# Limpiar variables temporales
rm(bootstrap_results, bootstrap_results_valid, model_data, b, countries_boot,
   boot_data, metrics, countries_unique, n_countries, n_boot, n_failed,
   var_roles_file, var_roles_table, features_C_from_table, violations,
   rf_reference, oob_rmse, oob_r2)
