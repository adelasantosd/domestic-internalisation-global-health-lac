# =============================================================================
# config.R — Configuración global del pipeline
# Proyecto: Pandemic Agreement & IHR Internalization Predictor
# Investigadora: Adela Beatriz Santos Domínguez
# Global Health Centre, Geneva Graduate Institute
# Fecha: Mayo 2026 | Versión: 3.1 — Fase 2 + Audit Gate
# =============================================================================
#
# METODOLOGÍA:
#   ICI = 0.30*D1 + 0.20*D2 + 0.15*D3 + 0.20*D4 + 0.15*D5
#   Modelo para publicación: rf_external_strict (Modelo C)
#   Excluye: todos los componentes ICI, proxies y variables problemáticas
#   Validación: Leave-One-Country-Out Cross-Validation
#   SHAP: fastshap permutation (nsim=200)
#
# AUDIT NOTES (2026-05-02):
#   - Script 07_bootstrap_sensitivity.R DEPRECATED (dos bugs: seed fija + test in-sample)
#   - Outputs inválidos movidos a: 04_outputs/_deprecated_bootstrap/
#   - Bootstrap corregido: 02_scripts/12_bootstrap_loocv_uncertainty.R
#   - Audit completo: 02_scripts/00_audit_bootstrap_circularity.R
#   - Reporte: 05_docs/audit_bootstrap_circularity_report.md
# =============================================================================

library(here)

# ── Rutas base (relativas al root del proyecto) ─────────────────────────────
PATHS <- list(
  root        = here::here(),
  data_raw    = here::here("01_data", "raw"),
  data_interm = here::here("01_data", "intermediate"),
  data_proc   = here::here("01_data", "processed"),
  codebook    = here::here("01_data", "codebook"),
  scripts     = here::here("02_scripts"),
  models      = here::here("03_models"),
  out_tables  = here::here("04_outputs", "tables"),
  out_figs    = here::here("04_outputs", "figures"),
  out_valid   = here::here("04_outputs", "validation"),
  out_shap    = here::here("04_outputs", "shap"),
  docs        = here::here("05_docs")
)

# ── Crear directorios si no existen ─────────────────────────────────────────
invisible(lapply(PATHS, dir.create, recursive = TRUE, showWarnings = FALSE))

# ── Parámetros del modelo ────────────────────────────────────────────────────
MODEL_PARAMS <- list(
  # Random Forest
  num_trees     = 1000,
  mtry_strategy = "sqrt",   # "sqrt" = floor(sqrt(p))
  min_node_size = 5,
  seed          = 42,
  # LOOCV
  n_countries   = 22,
  # Bootstrap — CORRECTED (script 12)
  # NOTE: n_boot_legacy=500 from deprecated script 07 should NOT be referenced.
  n_boot        = 1000,     # corrected bootstrap (script 12): 1000 iterations
  ci_level      = 0.95,
  # SHAP
  nsim_shap     = 200,      # Para publicación; reducir a 50 para pruebas rápidas
  # ICI
  ici_threshold_high = 65   # Umbral de alta internalización
)

# ── Publicación: qué modelo y bootstrap usar ─────────────────────────────────
PUBLICATION_SETTINGS <- list(
  # Modelo para publicación
  model_id           = "rf_external_strict",  # Model C
  validation_method  = "LOOCV_by_country",
  # Bootstrap a reportar (CORREGIDO)
  bootstrap_file     = "bootstrap_loocv_ci95_external_strict_R.csv",
  bootstrap_method   = "cluster_bootstrap_countries_1000iter",
  # NUNCA usar estos outputs (inválidos)
  deprecated_bootstrap = c(
    "INVALID_bootstrap_ci95_external_strict_R.csv",
    "INVALID_bootstrap_results_external_strict_R.csv"
  )
)

# ── Parámetros ICI ───────────────────────────────────────────────────────────
ICI_WEIGHTS <- c(
  D1 = 0.30,
  D2 = 0.20,
  D3 = 0.15,
  D4 = 0.20,
  D5 = 0.15
)

# ── Panel: cobertura esperada ────────────────────────────────────────────────
PANEL_SPEC <- list(
  n_countries = 22,
  year_min    = 2011,
  year_max    = 2023,
  n_obs       = 286   # 22 x 13
)

# ── Paleta de colores (consistente en todas las figuras) ────────────────────
PALETTE <- list(
  primary   = "#1F4E79",
  secondary = "#2E75B6",
  accent    = "#C00000",
  neutral   = "#767676",
  light     = "#D6E4F0",
  # Subregiones
  subregion = c(
    "Cono Sur"    = "#1F4E79",
    "Andino"      = "#2E75B6",
    "Mesoamérica" = "#70AD47",
    "Caribe"      = "#ED7D31"
  )
)

cat("✓ config.R cargado | Root:", PATHS$root, "\n")
