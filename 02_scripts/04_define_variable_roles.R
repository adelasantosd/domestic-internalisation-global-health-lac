# =============================================================================
# 04_define_variable_roles.R — Definición y verificación de roles de variables
# =============================================================================
#
# OBJETIVO:
#   Leer variable_roles.csv y construir las tres listas de features:
#   - features_A: modelo de descomposición interna (incluye componentes ICI)
#   - features_B: modelo de predictores externos (excluye componentes ICI)
#   - features_C: modelo estricto para publicación (máxima exclusión)
#
# REGLA CRÍTICA:
#   El pipeline se detiene si alguna variable prohibida entra en features_C.
#   Variables prohibidas en el modelo estricto:
#   ICI, D1_legal, D2_ratification, D3_fctc, D4_wha, D5_norm_change,
#   spar_cap1, spar_all_raw, wha_engagement, pandem_index,
#   health_capacity, institutional_quality, ghsi_score,
#   v2ex_legconhog, who_contrib_pc, IHR_2005, IHR_A2022, IHR_A2024,
#   IHR_rejection_article, FCTC_party, FCTC_year, D4_wha, D5_norm_covid,
#   lex_emergency_score, participation_event_it, leadership_event_it,
#   D1_legal_lag1, wha_engagement_lag1, spar_cap1_lag1, ICI_alta, ICI_categoria
#
# INPUT:  var_roles (de 01_load_clean_sources.R), panel_model
# OUTPUT: features_A, features_B, features_C (vectores en memoria)
#         04_outputs/tables/table_variable_roles_used_R.csv
# =============================================================================

source(here::here("00_config", "config.R"))
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

cat("\n=== 04. DEFINICIÓN DE ROLES DE VARIABLES ===\n")

# ── 4.0 Verificar dependencias ───────────────────────────────────────────────
if (!exists("panel_model")) {
  source(here::here("02_scripts", "01_load_clean_sources.R"))
  source(here::here("02_scripts", "02_build_master_panel.R"))
}
if (!exists("var_roles")) {
  var_roles <- read_csv(file.path(PATHS$codebook, "variable_roles.csv"),
                        show_col_types = FALSE)
}

# ── 4.1 Variables ABSOLUTAMENTE PROHIBIDAS en el modelo estricto ─────────────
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
  # Contribuciones WHO (relacionadas con who_contrib_pc)
  "who_contrib_usd",
  # Otras
  "pandem_disinformation"
)

# ── 4.2 Variables disponibles en el panel ────────────────────────────────────
all_panel_cols <- names(panel_model)

# Identificadores (nunca son features)
ID_COLS <- c("iso3", "year")

# Columnas candidatas a features (ni ID ni outcome ni prohibidas)
candidate_features <- setdiff(all_panel_cols, c(ID_COLS, FORBIDDEN_STRICT))
cat("  Columnas candidatas iniciales:", length(candidate_features), "\n")

# ── 4.3 Modelo A: Descomposición interna ─────────────────────────────────────
# Puede incluir componentes ICI como predictores (análisis diagnóstico)
INTERNAL_COMPONENTS <- c("D1_legal", "D2_ratification", "D3_fctc",
                          "D4_wha", "D5_norm_change", "spar_all_raw")
NOT_FEATURES_A <- c("ICI", "ICI_alta", "ICI_categoria", "ICI_high",
                     "obs_id", "pais", "iso3", "year",
                     "who_contrib_usd", "participation_event_it",
                     "leadership_event_it", "D5_norm_covid",
                     "lex_emergency_score", "IHR_2005", "IHR_A2022",
                     "IHR_A2024", "IHR_rejection_article",
                     "FCTC_party", "FCTC_year", "ICI_categoria",
                     "pandem_leg_limits", "pandem_disinformation", "pandem_media")

features_A <- intersect(
  setdiff(all_panel_cols, NOT_FEATURES_A),
  all_panel_cols
)

# ── 4.4 Modelo B: Predictores externos (excluye componentes ICI) ─────────────
features_B <- setdiff(features_A, c(INTERNAL_COMPONENTS, "ghsi_score",
                                     "pandem_index", "wha_engagement",
                                     "spar_cap1", "health_capacity",
                                     "institutional_quality",
                                     "D1_legal_lag1", "wha_engagement_lag1",
                                     "spar_cap1_lag1"))

# ── 4.5 Modelo C: Estricto para publicación ──────────────────────────────────
# Excluye además variables problemáticas y sensitivity-only
ADDITIONAL_STRICT_EXCLUSIONS <- c(
  "v2ex_legconhog",   # sensitivity_only: distribución muy concentrada
  "who_contrib_pc"    # sensitivity_only: mayormente invariante en el tiempo
)

features_C_raw <- setdiff(features_B, ADDITIONAL_STRICT_EXCLUSIONS)

# Solo mantener variables presentes en el panel
features_C <- intersect(features_C_raw, all_panel_cols)

# ── 4.6 VERIFICACIÓN CRÍTICA DE SEGURIDAD ────────────────────────────────────
cat("\n  [SAFETY CHECK] Verificando que no hay variables prohibidas en features_C...\n")
violations <- intersect(features_C, FORBIDDEN_STRICT)

if (length(violations) > 0) {
  cat("\n  ❌ STOP: Variables prohibidas detectadas en el modelo estricto:\n")
  cat("     ", paste(violations, collapse = ", "), "\n")
  stop(
    "CIRCULARIDAD DETECTADA: Las siguientes variables están prohibidas en el ",
    "modelo estricto pero fueron seleccionadas como features:\n",
    paste(violations, collapse = ", "),
    "\nRevisa variable_roles.csv y la lógica de exclusión."
  )
} else {
  cat("  ✓ Ninguna variable prohibida en features_C.\n")
}

# ── 4.7 Verificar varianza de features_C ────────────────────────────────────
cat("\n  Verificando varianza de features_C...\n")
model_data_check <- panel_model %>%
  filter(!is.na(ICI)) %>%
  select(all_of(features_C))

low_var_features <- character(0)
for (v in features_C) {
  x <- model_data_check[[v]]
  if (all(is.na(x))) {
    cat("    AVISO:", v, "- completamente NA. Excluido de features_C.\n")
    features_C <- setdiff(features_C, v)
    next
  }
  sd_v <- sd(x, na.rm = TRUE)
  if (!is.na(sd_v) && sd_v < 0.001) {
    cat("    AVISO:", v, "- varianza casi cero (sd =", round(sd_v, 6), "). Considerar exclusión.\n")
    low_var_features <- c(low_var_features, v)
  }
  # Missingness excesivo
  miss_pct <- mean(is.na(x)) * 100
  if (miss_pct > 30) {
    cat("    AVISO:", v, sprintf("- %.1f%% faltante. Considerar exclusión.\n", miss_pct))
  }
}

# ── 4.8 Resumen de features ──────────────────────────────────────────────────
cat("\n  RESUMEN DE FEATURES:\n")
cat("    Modelo A (descomposición interna):", length(features_A), "variables\n")
cat("    Modelo B (externos):", length(features_B), "variables\n")
cat("    Modelo C (estricto, publicación):", length(features_C), "variables\n")

cat("\n  Features del Modelo C (estricto):\n")
cat("   ", paste(sort(features_C), collapse = "\n    "), "\n")

# ── 4.9 Tabla de roles usados ────────────────────────────────────────────────
role_table <- tibble(
  variable = sort(features_C),
  in_model_A = variable %in% features_A,
  in_model_B = variable %in% features_B,
  in_model_C = TRUE,
  forbidden_strict = FALSE
) %>%
  bind_rows(
    tibble(
      variable = sort(FORBIDDEN_STRICT[FORBIDDEN_STRICT %in% all_panel_cols]),
      in_model_A = FALSE,
      in_model_B = FALSE,
      in_model_C = FALSE,
      forbidden_strict = TRUE
    )
  )

out_file <- file.path(PATHS$out_tables, "table_variable_roles_used_R.csv")
write_csv(role_table, out_file)
cat("\n✓ Tabla de roles guardada:", out_file, "\n")
cat("✓ features_C definido con", length(features_C), "variables. Ninguna circular.\n")
