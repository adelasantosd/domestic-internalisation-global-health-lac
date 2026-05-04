# =============================================================================
# 01_load_clean_sources.R — Carga y verificación de fuentes de datos
# =============================================================================
#
# OBJETIVO:
#   Cargar el panel maestro validado (panel_with_ICI_R.csv) y el codebook
#   de roles de variables. Verificar integridad básica.
#
# INPUT:
#   01_data/processed/panel_with_ICI_R.csv  — panel con ICI calculado (R)
#   01_data/codebook/variable_roles.csv     — tabla maestra de roles
#
# OUTPUT:
#   panel_raw   — panel como fue leído (tibble)
#   var_roles   — tabla de roles de variables
#   (ambos en memoria; guardados en intermediate si se necesita)
#
# NOTA METODOLÓGICA:
#   El ICI ya fue calculado en 03_ICI_construction.R (pipeline existente).
#   Este script lo carga y verifica. No recalcula el ICI.
# =============================================================================

source(here::here("00_config", "config.R"))
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

cat("\n=== 01. CARGA DE FUENTES ===\n")

# ── 1.1 Cargar panel con ICI ─────────────────────────────────────────────────
panel_file <- file.path(PATHS$data_proc, "panel_with_ICI_R.csv")
stopifnot("panel_with_ICI_R.csv no encontrado" = file.exists(panel_file))

panel_raw <- read_csv(panel_file, show_col_types = FALSE)
cat("  Panel cargado:", nrow(panel_raw), "filas x", ncol(panel_raw), "cols\n")

# ── 1.2 Cargar roles de variables ────────────────────────────────────────────
roles_file <- file.path(PATHS$codebook, "variable_roles.csv")
stopifnot("variable_roles.csv no encontrado" = file.exists(roles_file))

var_roles <- read_csv(roles_file, show_col_types = FALSE)
cat("  Roles cargados:", nrow(var_roles), "variables documentadas\n")

# ── 1.3 Verificaciones de integridad ─────────────────────────────────────────
cat("\n  [CHECK] Estructura del panel:\n")

# Cobertura temporal y geográfica
n_countries <- n_distinct(panel_raw$iso3)
n_years     <- n_distinct(panel_raw$year)
n_obs       <- nrow(panel_raw)
year_range  <- range(panel_raw$year)

cat("    Países:", n_countries, "(esperado:", PANEL_SPEC$n_countries, ")\n")
cat("    Años:", year_range[1], "-", year_range[2],
    "(esperado:", PANEL_SPEC$year_min, "-", PANEL_SPEC$year_max, ")\n")
cat("    Observaciones:", n_obs, "(esperado:", PANEL_SPEC$n_obs, ")\n")

if (n_countries != PANEL_SPEC$n_countries)
  warning("Número de países no coincide con especificación.")
if (n_obs != PANEL_SPEC$n_obs)
  warning("Número de observaciones no coincide con especificación.")

# ICI fuera de rango
ici_out <- sum(panel_raw$ICI < 0 | panel_raw$ICI > 100, na.rm = TRUE)
if (ici_out > 0)
  stop("ICI fuera del rango [0, 100]: ", ici_out, " observaciones.")

cat("    ICI rango:", round(min(panel_raw$ICI, na.rm=TRUE), 2),
    "-", round(max(panel_raw$ICI, na.rm=TRUE), 2), "| NA:", sum(is.na(panel_raw$ICI)), "\n")

# Duplicados
dupes <- panel_raw %>% count(iso3, year) %>% filter(n > 1)
if (nrow(dupes) > 0) {
  cat("    AVISO: Filas duplicadas encontradas:\n")
  print(dupes)
  panel_raw <- panel_raw %>% distinct(iso3, year, .keep_all = TRUE)
  cat("    -> Duplicados eliminados.\n")
} else {
  cat("    Sin duplicados país-año.\n")
}

# iso3 y year completos
miss_id <- panel_raw %>% filter(is.na(iso3) | is.na(year)) %>% nrow()
if (miss_id > 0) stop("Filas con iso3 o year faltante: ", miss_id)
cat("    Identificadores completos (iso3, year).\n")

# ── 1.4 Mostrar países disponibles ──────────────────────────────────────────
cat("\n  Países:", paste(sort(unique(panel_raw$iso3)), collapse = ", "), "\n")
cat("  Años:   ", paste(sort(unique(panel_raw$year)), collapse = ", "), "\n")

cat("\n✓ Fuentes cargadas y verificadas.\n")
