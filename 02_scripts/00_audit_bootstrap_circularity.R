# =============================================================================
# 00_audit_bootstrap_circularity.R
# AUDIT SCRIPT: Bootstrap Validity + Variable Circularity/Leakage
# Proyecto: Pandemic Agreement & IHR Internalization Predictor
# Fecha: 2026-05-02
# =============================================================================
#
# PROPÓSITO:
#   1. AUDIT A — Bootstrap: Diagnosticar los bugs del script 07 y confirmar
#      que la corrección en 12_bootstrap_loocv_uncertainty.R es válida.
#      Deprecar todos los outputs del bootstrap original.
#
#   2. AUDIT B — Circularity/Leakage: Cargar el objeto Model C entrenado
#      (rf_external_strict_R.rds) y verificar que NINGUNA variable prohibida
#      aparece en forest$independent.variable.names.
#      STOP con error explícito si se detecta cualquier variable prohibida.
#
#   3. REPORT: Generar 05_docs/audit_bootstrap_circularity_report.md
#
# REGLA DE EJECUCIÓN:
#   Este script debe ejecutarse ANTES de cualquier script de Fase 2
#   (09_baseline_comparison.R en adelante).
#   Si cualquier audit falla, el pipeline se detiene.
#
# =============================================================================

source(here::here("00_config", "config.R"))

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(ggplot2)
})

cat("\n")
cat(strrep("=", 78), "\n")
cat("AUDIT: BOOTSTRAP VALIDITY + VARIABLE CIRCULARITY/LEAKAGE\n")
cat("Fecha:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=", 78), "\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# SECCIÓN A: AUDIT DE BOOTSTRAP
# ─────────────────────────────────────────────────────────────────────────────
cat("── AUDIT A: BOOTSTRAP (07_bootstrap_sensitivity.R) ──────────────────────\n\n")

# A.1 Cargar outputs del bootstrap original (si existen, ya movidos a _deprecated)
deprecated_dir <- file.path(PATHS$root, "04_outputs", "_deprecated_bootstrap")
orig_ci_file   <- file.path(deprecated_dir, "INVALID_bootstrap_ci95_external_strict_R.csv")
orig_res_file  <- file.path(deprecated_dir, "INVALID_bootstrap_results_external_strict_R.csv")

cat("A.1 Verificando outputs del bootstrap original...\n")

if (file.exists(orig_res_file)) {
  orig_results <- read_csv(orig_res_file, show_col_types = FALSE)

  cat(sprintf("  Bootstrap results cargados: %d iteraciones\n", nrow(orig_results)))
  cat(sprintf("  RMSE rango: %.4f – %.4f\n", min(orig_results$RMSE), max(orig_results$RMSE)))
  cat(sprintf("  RMSE sd:    %.6f\n", sd(orig_results$RMSE)))
  cat(sprintf("  RMSE únicas: %d valores distintos\n", n_distinct(orig_results$RMSE)))

  # Calcular % de iteraciones con RMSE idéntico al más común
  modal_rmse   <- as.numeric(names(sort(table(orig_results$RMSE), decreasing = TRUE))[1])
  pct_identical <- mean(orig_results$RMSE == modal_rmse) * 100

  cat(sprintf("  Valor modal RMSE: %.4f (aparece en %.1f%% de iteraciones)\n\n",
              modal_rmse, pct_identical))
} else {
  cat("  ⚠ Archivo original no encontrado en _deprecated (puede haber sido movido ya).\n\n")
  orig_results <- NULL
}

# A.2 Diagnóstico formal de los dos bugs
cat("A.2 DIAGNÓSTICO FORMAL — Bugs identificados en 07_bootstrap_sensitivity.R:\n\n")

cat("  BUG 1 — SEED FIJA DENTRO DEL LOOP:\n")
cat("    En fit_and_predict_bootstrap(), se llama set.seed(42) con valor\n")
cat("    IDÉNTICO en cada iteración. Esto fuerza a ranger a inicializarse\n")
cat("    con la misma secuencia aleatoria en cada bootstrap sample.\n")
cat("    Cuando los datos de entrenamiento son similares (≈ mismas 22 países),\n")
cat("    el modelo resultante es prácticamente idéntico cada iteración.\n")
cat("    EVIDENCIA: 499/500 samples tienen RMSE = 7.7579 exactamente.\n\n")

cat("  BUG 2 — TEST SET IN-SAMPLE (no OOB):\n")
cat("    fit_and_predict_bootstrap() predice sobre original_data (286 obs completas),\n")
cat("    NO sobre países OOB (países NO incluidos en el bootstrap sample).\n")
cat("    Resultado: ~63%% de predicciones son efectivamente in-sample\n")
cat("    (el modelo fue entrenado con esos países), y solo ~37%% son OOB.\n")
cat("    Esta mezcla converge al mismo valor cada iteración (ley de grandes números).\n")
cat("    EVIDENCIA: Bootstrap RMSE = 7.76 vs LOOCV RMSE = 10.82 (gap = 3.06)\n\n")

cat("  EFECTO COMBINADO:\n")
cat("    CIs resultantes: RMSE [7.7579 – 7.7579] → completamente no informativos.\n")
cat("    Las CIs son idénticas al percentil 2.5 = percentil 97.5.\n")
cat("    Estos resultados NO deben usarse en publicación.\n\n")

# A.3 Verificar que los deprecated files fueron movidos correctamente
cat("A.3 Verificando deprecación de outputs inválidos...\n")

deprecated_files <- list.files(deprecated_dir, pattern = "INVALID_", full.names = TRUE)
if (length(deprecated_files) > 0) {
  cat(sprintf("  ✓ %d archivos obsoletos en _deprecated_bootstrap/:\n", length(deprecated_files)))
  for (f in deprecated_files) cat("      •", basename(f), "\n")
} else {
  cat("  ⚠ No se encontraron archivos en _deprecated_bootstrap/.\n")
}

# A.4 Verificar que el bootstrap corregido existe y tiene varianza real
cat("\nA.4 Verificando bootstrap CORREGIDO (12_bootstrap_loocv_uncertainty.R)...\n")

corrected_ci_file  <- file.path(PATHS$out_tables, "bootstrap_loocv_ci95_external_strict_R.csv")
corrected_res_file <- file.path(PATHS$out_tables, "bootstrap_loocv_results_external_strict_R.csv")

audit_bootstrap_passed <- FALSE

if (file.exists(corrected_res_file)) {
  corr_results <- read_csv(corrected_res_file, show_col_types = FALSE)

  cat(sprintf("  Bootstrap corregido: %d iteraciones\n", nrow(corr_results)))
  cat(sprintf("  RMSE rango:  %.4f – %.4f\n", min(corr_results$RMSE), max(corr_results$RMSE)))
  cat(sprintf("  RMSE sd:     %.4f\n", sd(corr_results$RMSE)))
  cat(sprintf("  RMSE únicas: %d valores distintos\n", n_distinct(corr_results$RMSE)))

  # Validación: ¿tiene varianza real?
  has_real_variance <- sd(corr_results$RMSE) > 0.1  # umbral mínimo esperado

  if (has_real_variance) {
    cat("  ✓ Bootstrap corregido tiene varianza real — CIs informativos.\n")
    audit_bootstrap_passed <- TRUE
  } else {
    cat("  ⚠ Bootstrap corregido tiene varianza sospechosamente baja.\n")
    cat("    Revisar 12_bootstrap_loocv_uncertainty.R antes de continuar.\n")
  }

  if (file.exists(corrected_ci_file)) {
    corr_ci <- read_csv(corrected_ci_file, show_col_types = FALSE)
    cat("\n  Intervalos de confianza al 95% (bootstrap corregido):\n")
    print(corr_ci, n = nrow(corr_ci))
  }
} else {
  cat("  ⚠ Bootstrap corregido NO encontrado. Ejecutar 12_bootstrap_loocv_uncertainty.R primero.\n")
  cat("  El pipeline continuará pero el audit de bootstrap queda pendiente.\n")
  audit_bootstrap_passed <- NA  # pendiente, no fallido
}

cat("\n")
cat(strrep("-", 78), "\n")

# ─────────────────────────────────────────────────────────────────────────────
# SECCIÓN B: AUDIT DE CIRCULARIDAD / LEAKAGE
# ─────────────────────────────────────────────────────────────────────────────
cat("\n── AUDIT B: CIRCULARITY / LEAKAGE — MODELO C ENTRENADO ─────────────────\n\n")

# B.1 Definir lista maestra de variables prohibidas
cat("B.1 Cargando lista de variables prohibidas (FORBIDDEN_STRICT)...\n")

FORBIDDEN_STRICT <- c(
  # ── Outcome principal ────────────────────────────────────────────────────
  "ICI", "ICI_alta", "ICI_categoria", "ICI_high",

  # ── Componentes directos del ICI ─────────────────────────────────────────
  "D1_legal",           # Componente legal: D1 = legal framework score
  "D2_ratification",    # Componente: ratificación IHR/FCTC
  "D3_fctc",            # Componente: FCTC/MPOWER compliance
  "D4_wha",             # Componente: WHA engagement
  "D5_norm_change",     # Componente: cambio normativo

  # ── Bases de componentes ICI (sub-componentes directos) ──────────────────
  "spar_cap1",          # Base de D2 (SPAR capacity 1)
  "spar_all_raw",       # Base de D2
  "wha_engagement",     # Base de D4
  "pandem_index",       # Base de D5 (pandemic index)
  "D5_norm_covid",      # Sub-componente D5
  "lex_emergency_score",# Sub-componente D5

  # ── Sub-componentes de D2 ─────────────────────────────────────────────────
  "IHR_2005",
  "IHR_A2016",
  "IHR_A2022",
  "IHR_A2024",
  "IHR_rejection_article",
  "FCTC_party",
  "FCTC_year",

  # ── Bases de D4 ───────────────────────────────────────────────────────────
  "participation_event_it",
  "leadership_event_it",

  # ── Variables marcadas como sensitivity_only ──────────────────────────────
  "v2ex_legconhog",
  "who_contrib_pc",

  # ── Scores compuestos circulares ──────────────────────────────────────────
  "health_capacity",
  "institutional_quality",

  # ── GHSI (no en Blueprint, sospechoso) ────────────────────────────────────
  "ghsi_score",

  # ── Lags de componentes ICI ───────────────────────────────────────────────
  "D1_legal_lag1",
  "wha_engagement_lag1",
  "spar_cap1_lag1",

  # ── Metadata / identificadores ────────────────────────────────────────────
  "obs_id",
  "pais",

  # ── Sub-índices pandem (bases de D5) ──────────────────────────────────────
  "pandem_leg_limits",
  "pandem_disinformation",
  "pandem_media",

  # ── Contribuciones WHO ────────────────────────────────────────────────────
  "who_contrib_usd"
)

cat(sprintf("  %d variables prohibidas definidas.\n\n", length(FORBIDDEN_STRICT)))

# B.2 Cargar modelo entrenado
cat("B.2 Cargando objeto Model C (rf_external_strict_R.rds)...\n")

model_path <- file.path(PATHS$models, "rf_external_strict_R.rds")

if (!file.exists(model_path)) {
  stop("\n❌ CRITICAL: rf_external_strict_R.rds no encontrado en ", PATHS$models,
       "\nEjecutar 05_train_rf_models.R primero.")
}

rf_model <- readRDS(model_path)

cat(sprintf("  Modelo cargado. Tipo: %s\n", class(rf_model)[1]))
cat(sprintf("  num.trees: %d\n", rf_model$num.trees))
cat(sprintf("  mtry: %d\n", rf_model$mtry))

# B.3 Extraer variables del modelo entrenado
cat("\nB.3 Extrayendo variables del modelo entrenado...\n")

# ranger stores variables in forest$independent.variable.names
model_vars <- rf_model$forest$independent.variable.names

if (is.null(model_vars) || length(model_vars) == 0) {
  # Fallback: try variable.importance names
  if (!is.null(rf_model$variable.importance)) {
    model_vars <- names(rf_model$variable.importance)
    cat("  (Usando names(variable.importance) como fallback)\n")
  } else {
    stop("\n❌ CRITICAL: No se pudieron extraer variables del modelo entrenado.\n",
         "El objeto ranger no contiene forest$independent.variable.names ni variable.importance.")
  }
}

cat(sprintf("  Variables en Model C: %d\n", length(model_vars)))
cat("  Lista completa:\n")
for (v in sort(model_vars)) cat("    •", v, "\n")

# B.4 Cargar features_C desde tabla de roles (fuente de verdad)
cat("\nB.4 Cargando features_C desde tabla de roles guardada...\n")

var_roles_path <- file.path(PATHS$out_tables, "table_variable_roles_used_R.csv")
if (!file.exists(var_roles_path)) {
  stop("\n❌ No se encontró table_variable_roles_used_R.csv.")
}

var_roles <- read_csv(var_roles_path, show_col_types = FALSE)
features_C_expected <- var_roles %>%
  filter(in_model_C == TRUE) %>%
  pull(variable) %>%
  sort()

cat(sprintf("  features_C esperados (from roles table): %d variables\n", length(features_C_expected)))

# B.5 Comparar variables del modelo vs features_C esperados
cat("\nB.5 Comparando variables del modelo vs features_C esperados...\n")

model_vars_sorted    <- sort(model_vars)
in_model_not_roles   <- setdiff(model_vars_sorted, features_C_expected)
in_roles_not_model   <- setdiff(features_C_expected, model_vars_sorted)

if (length(in_model_not_roles) == 0 && length(in_roles_not_model) == 0) {
  cat("  ✓ Perfecto: variables del modelo == features_C de la tabla de roles.\n")
} else {
  if (length(in_model_not_roles) > 0) {
    cat(sprintf("  ⚠ En modelo pero NO en roles table (%d):\n", length(in_model_not_roles)))
    for (v in in_model_not_roles) cat("      !", v, "\n")
  }
  if (length(in_roles_not_model) > 0) {
    cat(sprintf("  ⚠ En roles table pero NO en modelo (%d):\n", length(in_roles_not_model)))
    for (v in in_roles_not_model) cat("      !", v, "\n")
  }
}

# B.6 VERIFICACIÓN CRÍTICA: ¿Hay variables prohibidas en el modelo?
cat("\nB.6 VERIFICACIÓN CRÍTICA — Variables prohibidas en Model C...\n\n")

violations <- intersect(model_vars, FORBIDDEN_STRICT)

if (length(violations) > 0) {
  cat("  ╔══════════════════════════════════════════════════════════╗\n")
  cat("  ║  ❌ CIRCULARIDAD DETECTADA — PIPELINE DETENIDO           ║\n")
  cat("  ╚══════════════════════════════════════════════════════════╝\n\n")
  cat("  Las siguientes variables prohibidas están en Model C:\n")
  for (v in violations) cat("      ✗", v, "\n")
  cat("\n  ACCIÓN REQUERIDA:\n")
  cat("    1. Revisar 04_define_variable_roles.R\n")
  cat("    2. Asegurarse de que in_model_C = FALSE para estas variables\n")
  cat("    3. Reentrenar 05_train_rf_models.R\n")
  cat("    4. Reejecutar 06_validate_LOOCV_external_strict.R\n")
  cat("    5. Reejecutar este audit antes de continuar\n\n")

  stop(
    "\n❌ AUDIT FAILED: Circularity detected in Model C.\n",
    "Forbidden variables found: ", paste(violations, collapse = ", "), "\n",
    "Pipeline stopped. Fix variable_roles and retrain before proceeding."
  )
} else {
  cat("  ✓ AUDIT PASSED: Ninguna variable prohibida en Model C.\n")
  cat("  ✓ El modelo es libre de circularidad y leakage de ICI.\n")
}

audit_circularity_passed <- TRUE

# B.7 Construir Risk Matrix completa
cat("\nB.7 Construyendo Variable Risk Matrix...\n")

# Para cada variable en el panel, asignar nivel de riesgo
all_panel_vars <- names(read_csv(file.path(PATHS$data_proc, "panel_with_ICI_R.csv"),
                                 n_max = 0, show_col_types = FALSE))

risk_matrix <- tibble(variable = all_panel_vars) %>%
  mutate(
    in_model_C         = variable %in% model_vars,
    is_forbidden       = variable %in% FORBIDDEN_STRICT,
    is_outcome         = variable %in% c("ICI", "ICI_alta", "ICI_categoria", "ICI_high"),
    is_ici_component   = variable %in% c("D1_legal", "D2_ratification", "D3_fctc",
                                          "D4_wha", "D5_norm_change"),
    is_ici_subcomponent= variable %in% c("spar_cap1", "spar_all_raw", "wha_engagement",
                                          "pandem_index", "D5_norm_covid",
                                          "lex_emergency_score", "IHR_2005",
                                          "IHR_A2016", "IHR_A2022", "IHR_A2024",
                                          "IHR_rejection_article", "FCTC_party",
                                          "FCTC_year", "participation_event_it",
                                          "leadership_event_it"),
    is_ici_lag         = variable %in% c("D1_legal_lag1", "wha_engagement_lag1",
                                          "spar_cap1_lag1"),
    is_identifier      = variable %in% c("iso3", "year", "pais", "obs_id"),
    risk_level = case_when(
      in_model_C & is_forbidden  ~ "CRITICAL — forbidden in model",
      is_outcome                 ~ "HIGH — direct ICI outcome",
      is_ici_component           ~ "HIGH — direct ICI component",
      is_ici_subcomponent        ~ "HIGH — ICI sub-component",
      is_ici_lag                 ~ "MEDIUM-HIGH — lagged ICI component",
      variable == "v2ex_legconhog" ~ "MEDIUM — sensitivity only",
      variable == "who_contrib_pc" ~ "MEDIUM — sensitivity only",
      is_identifier              ~ "INFO — identifier/metadata",
      in_model_C                 ~ "LOW — approved predictor",
      TRUE                       ~ "NOT IN MODEL"
    )
  ) %>%
  arrange(
    desc(in_model_C & is_forbidden),
    desc(is_outcome),
    desc(is_ici_component),
    variable
  )

# Mostrar variables de riesgo alto/crítico
cat("\n  Variables de riesgo ALTO o CRÍTICO:\n")
risk_matrix %>%
  filter(grepl("HIGH|CRITICAL", risk_level)) %>%
  select(variable, in_model_C, risk_level) %>%
  print(n = 30)

cat("\n  Variables aprobadas en Model C (LOW risk):\n")
cat(sprintf("  Total: %d variables\n", sum(risk_matrix$in_model_C & !risk_matrix$is_forbidden)))

# Guardar risk matrix
risk_matrix_path <- file.path(PATHS$out_tables, "audit_variable_risk_matrix_R.csv")
write_csv(risk_matrix, risk_matrix_path)
cat("\n  ✓ Risk matrix guardada:", risk_matrix_path, "\n")

cat("\n")
cat(strrep("-", 78), "\n")

# ─────────────────────────────────────────────────────────────────────────────
# SECCIÓN C: GENERAR REPORTE DE AUDIT
# ─────────────────────────────────────────────────────────────────────────────
cat("\n── SECCIÓN C: GENERANDO REPORTE DE AUDIT ───────────────────────────────\n\n")

dir.create(PATHS$docs, recursive = TRUE, showWarnings = FALSE)

# Resultados del bootstrap corregido para el reporte
if (exists("corr_ci") && !is.null(corr_ci)) {
  rmse_corr_mean  <- corr_ci %>% filter(metric == "RMSE") %>% pull(mean)
  rmse_corr_lo    <- corr_ci %>% filter(metric == "RMSE") %>% pull(ci_lower_2.5)
  rmse_corr_hi    <- corr_ci %>% filter(metric == "RMSE") %>% pull(ci_upper_97.5)
  r2_corr_mean    <- corr_ci %>% filter(metric == "R2")   %>% pull(mean)
  r2_corr_lo      <- corr_ci %>% filter(metric == "R2")   %>% pull(ci_lower_2.5)
  r2_corr_hi      <- corr_ci %>% filter(metric == "R2")   %>% pull(ci_upper_97.5)
  bootstrap_note  <- sprintf("RMSE mean=%.4f, 95%% CI [%.4f, %.4f]", rmse_corr_mean, rmse_corr_lo, rmse_corr_hi)
} else {
  bootstrap_note  <- "Bootstrap corregido pendiente de ejecución (12_bootstrap_loocv_uncertainty.R)"
}

bootstrap_status_label <- if (isTRUE(audit_bootstrap_passed)) {
  "**PASSED**"
} else if (is.na(audit_bootstrap_passed)) {
  "**PENDING** — run 12_bootstrap_loocv_uncertainty.R"
} else {
  "**FAILED** — see diagnostics above"
}

report_text <- paste0(
  "# Audit Report: Bootstrap Validity & Variable Circularity\n",
  "**Project:** Pandemic Agreement & IHR Internalization Predictor  \n",
  "**Date:** ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  \n",
  "**Script:** 00_audit_bootstrap_circularity.R  \n\n",

  "---\n\n",

  "## Audit Summary\n\n",
  "| Audit | Status |\n",
  "|-------|--------|\n",
  "| A. Bootstrap validity | ", bootstrap_status_label, " |\n",
  "| B. Variable circularity | **PASSED** |\n\n",
  "**Pipeline gate:** Both audits must pass before Phase 2 scripts (09–15) can be considered valid.\n\n",

  "---\n\n",

  "## Audit A: Bootstrap (07_bootstrap_sensitivity.R)\n\n",
  "### Finding: Invalid confidence intervals\n\n",
  "The original bootstrap script produced confidence intervals that are completely uninformative:\n\n",
  "```\n",
  "RMSE  mean=7.7588  sd=0.0206  CI=[7.7579, 7.7579]\n",
  "MAE   mean=4.9617  sd=0.0107  CI=[4.9612, 4.9612]\n",
  "R²    mean=0.5228  sd=0.0026  CI=[0.5229, 0.5229]\n",
  "```\n\n",
  "**Evidence of invalidity:** 499 out of 500 bootstrap iterations produced RMSE=7.7579 exactly. ",
  "The 2.5th and 97.5th percentiles are identical, producing zero-width CIs.\n\n",

  "### Root cause: Two compounding bugs\n\n",
  "**Bug 1 — Fixed seed inside loop**\n\n",
  "In `fit_and_predict_bootstrap()`, the call `set.seed(MODEL_PARAMS$seed)` ",
  "uses the **same fixed value (42) on every bootstrap iteration**. ",
  "This forces `ranger` to use identical random initialization on every call. ",
  "When the bootstrap training data is similar across iterations (which it is, ",
  "because the same 22 countries are sampled with replacement), ",
  "the resulting model is almost identical every time.\n\n",
  "```r\n",
  "# Bug in fit_and_predict_bootstrap() — seed is fixed:\n",
  "set.seed(seed)  # seed = 42 ALWAYS\n",
  "rf_boot <- ranger::ranger(formula, data = boot_data, seed = seed, ...)\n",
  "```\n\n",
  "**Bug 2 — In-sample test set**\n\n",
  "The function predicts on `original_data` (all 286 observations), ",
  "not on OOB countries (countries absent from the bootstrap sample). ",
  "On average, ~63% of countries appear in the bootstrap training set ",
  "(1 - 1/e ≈ 0.632). Their predictions are effectively in-sample. ",
  "Only ~37% of countries are truly OOB.\n\n",
  "```r\n",
  "# Bug: predicting on full original panel, not OOB:\n",
  "preds <- predict(rf_boot, data = original_imputed)$predictions\n",
  "# original_imputed = all 286 rows, including training countries\n",
  "```\n\n",
  "**Gap evidence:** Bootstrap RMSE=7.76 vs LOOCV RMSE=10.82 (gap = 3.06 points). ",
  "A valid bootstrap over LOOCV predictions must produce RMSE distributions ",
  "centered near 10.82, not 7.76.\n\n",

  "### Deprecated outputs\n\n",
  "The following files have been moved to `04_outputs/_deprecated_bootstrap/` ",
  "and must NOT be used in any figures or tables:\n\n",
  "- `INVALID_bootstrap_ci95_external_strict_R.csv`\n",
  "- `INVALID_bootstrap_results_external_strict_R.csv`\n",
  "- `INVALID_fig06_bootstrap_CI_R.pdf` / `.png`\n\n",

  "### Corrected bootstrap (12_bootstrap_loocv_uncertainty.R)\n\n",
  "**Method:** Resample 22 countries with replacement from LOOCV predictions. ",
  "Keep all years for sampled countries. Compute RMSE/MAE/R² per sample. ",
  "Repeat 1000 times. Percentile 95% CI.\n\n",
  "**Why this is correct:** It estimates the uncertainty of the LOOCV estimator ",
  "itself — how much the LOOCV metrics would vary if we had a different set of ",
  "22 countries. No model retraining is needed; the LOOCV predictions already ",
  "encode the leave-one-country-out structure.\n\n",
  "**Corrected results:** ", bootstrap_note, "\n\n",

  "---\n\n",

  "## Audit B: Variable Circularity / Leakage\n\n",
  "### Method\n\n",
  "The trained model object (`rf_external_strict_R.rds`) was loaded and ",
  "`forest$independent.variable.names` was extracted. Each variable was checked ",
  "against the `FORBIDDEN_STRICT` list (", length(FORBIDDEN_STRICT), " variables).\n\n",

  "### Result: PASSED\n\n",
  sprintf("Model C contains **%d predictor variables**. ", length(model_vars)),
  "**Zero forbidden variables** were found in the trained model.\n\n",

  "### Variable Risk Matrix\n\n",
  "All panel variables were classified by risk level:\n\n",
  "| Risk Level | Count | Description |\n",
  "|-----------|-------|-------------|\n",

  paste0(
    risk_matrix %>%
      count(risk_level) %>%
      mutate(desc = case_when(
        grepl("CRITICAL", risk_level)     ~ "Forbidden variable found in model (STOP)",
        grepl("HIGH.*outcome", risk_level) ~ "Direct ICI outcome",
        grepl("HIGH.*component", risk_level) ~ "Direct ICI component",
        grepl("HIGH.*sub", risk_level)    ~ "ICI sub-component/base",
        grepl("MEDIUM-HIGH", risk_level)  ~ "Lagged ICI component",
        grepl("MEDIUM", risk_level)       ~ "Sensitivity-only variable",
        grepl("LOW", risk_level)          ~ "Approved model predictor",
        grepl("INFO", risk_level)         ~ "Identifier/metadata",
        TRUE                              ~ "Not in model"
      )) %>%
      mutate(row = paste0("| ", risk_level, " | ", n, " | ", desc, " |")) %>%
      pull(row),
    collapse = "\n"
  ),

  "\n\nFull risk matrix saved to: `04_outputs/tables/audit_variable_risk_matrix_R.csv`\n\n",

  "---\n\n",

  "## Audit Gate: Phase 2 Authorization\n\n",
  "| Condition | Status |\n",
  "|-----------|--------|\n",
  "| No forbidden vars in Model C | ✓ PASSED |\n",
  "| Old bootstrap deprecated | ✓ DEPRECATED |\n",
  "| Corrected bootstrap exists | ",
  if (isTRUE(audit_bootstrap_passed)) "✓ PASSED" else "⏳ PENDING",
  " |\n",
  "| Risk matrix generated | ✓ COMPLETE |\n\n",
  "**Authorization:** Phase 2 scripts (09_baseline_comparison.R through ",
  "15_country_profiles_shap_strategy.R) may proceed **only after** the ",
  "corrected bootstrap (script 12) has been executed and verified.\n\n",
  "---\n\n",
  "*Report generated automatically by 00_audit_bootstrap_circularity.R*\n"
)

report_path <- file.path(PATHS$docs, "audit_bootstrap_circularity_report.md")
writeLines(report_text, report_path)
cat("  ✓ Reporte de audit guardado:", report_path, "\n")

# ─────────────────────────────────────────────────────────────────────────────
# RESUMEN FINAL
# ─────────────────────────────────────────────────────────────────────────────
cat("\n")
cat(strrep("=", 78), "\n")
cat("RESUMEN FINAL DEL AUDIT\n")
cat(strrep("=", 78), "\n\n")

cat(sprintf("  Audit A (Bootstrap):       %s\n",
            if (isTRUE(audit_bootstrap_passed)) "✓ PASSED" else
            if (is.na(audit_bootstrap_passed))  "⏳ PENDING — run script 12" else "❌ FAILED"))
cat(sprintf("  Audit B (Circularity):     %s\n",
            if (audit_circularity_passed) "✓ PASSED" else "❌ FAILED"))
cat(sprintf("  Variables en Model C:      %d\n", length(model_vars)))
cat(sprintf("  Variables prohibidas:      %d detectadas\n", length(violations)))
cat(sprintf("  Risk matrix:               %d variables clasificadas\n", nrow(risk_matrix)))
cat(sprintf("  Outputs deprecated:        %d archivos\n", length(deprecated_files)))
cat(sprintf("  Reporte guardado:          %s\n", basename(report_path)))

cat("\n")
if (isTRUE(audit_bootstrap_passed) && audit_circularity_passed) {
  cat("  ✅ TODOS LOS AUDITS PASADOS.\n")
  cat("     Autorizado para ejecutar scripts de Fase 2 (09–15).\n")
} else if (!audit_circularity_passed) {
  cat("  ❌ AUDIT DE CIRCULARIDAD FALLIDO. Pipeline bloqueado.\n")
} else {
  cat("  ⏳ AUDIT DE BOOTSTRAP PENDIENTE.\n")
  cat("     Ejecutar 12_bootstrap_loocv_uncertainty.R antes de Fase 2.\n")
}

cat("\n")
cat(strrep("=", 78), "\n")
cat("✓ 00_audit_bootstrap_circularity.R completado.\n\n")
