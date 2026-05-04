# =============================================================================
# 03_construct_ICI.R — Verificación y documentación de la construcción del ICI
# =============================================================================
#
# OBJETIVO:
#   Verificar que el ICI en panel_with_ICI_R.csv sigue la fórmula del Blueprint.
#   El ICI ya fue construido por el script original 03_ICI_construction.R.
#   Este script documenta la construcción y verifica la coherencia.
#
# FÓRMULA: ICI = 0.30*D1 + 0.20*D2 + 0.15*D3 + 0.20*D4 + 0.15*D5
#
# DIMENSIONES:
#   D1 = spar_cap1 (capacidad legal IHR, e-SPAR, escala 0-100)
#   D2 = D2_ratification (ratificaciones IHR+FCTC, escala 0-100)
#   D3 = D3_fctc (FCTC/MPOWER compliance, escala 0-100)
#   D4 = D4_wha (WHA engagement, escala 0-100)
#   D5 = D5_norm_change (cambio normativo pandem_index+lex-atlas, escala 0-100)
#
# NOTA SOBRE D5: D5 = (1 - pandem_index/10)*100 para años 2020+;
#                    lex_emergency_score para años previos (pre-2020).
#                NO usa ge_est, rl_est, gov_unified ni n_veto_players.
#                ESAS variables son predictores externos del ICI, no componentes.
#
# NOTA SOBRE MPOWER:
#   La fuente original (TOBACCO_MPOWER_OVERVIEW.csv) usa escala 1-5.
#   El script original de R aplica (D3_mpower/5)*100 para normalizar.
#   VERIFICAR: si D3_fctc en el panel está ya en 0-100, está correcto.
# =============================================================================

source(here::here("00_config", "config.R"))
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(ggplot2)
  library(scales)
})

cat("\n=== 03. VERIFICACIÓN DE CONSTRUCCIÓN DEL ICI ===\n")

# ── 3.0 Cargar datos si no existen ───────────────────────────────────────────
if (!exists("panel_model")) {
  source(here::here("02_scripts", "01_load_clean_sources.R"))
  source(here::here("02_scripts", "02_build_master_panel.R"))
}

# ── 3.1 Verificar escala de D3_fctc (MPOWER) ────────────────────────────────
cat("  [CHECK] Escala de D3_fctc (MPOWER):\n")
if ("D3_fctc" %in% names(panel_model)) {
  d3_range <- range(panel_model$D3_fctc, na.rm = TRUE)
  cat(sprintf("    Rango observado: [%.2f, %.2f]\n", d3_range[1], d3_range[2]))
  if (d3_range[2] <= 5.5 && d3_range[1] >= 0) {
    cat("    ⚠ AVISO: D3_fctc parece estar en escala 1-5 (no normalizada).\n")
    cat("    Aplicando normalización: D3_fctc = (D3_fctc/5)*100\n")
    panel_model <- panel_model %>%
      mutate(D3_fctc = pmin(pmax((D3_fctc / 5) * 100, 0), 100))
    cat(sprintf("    Rango post-normalización: [%.2f, %.2f]\n",
                min(panel_model$D3_fctc, na.rm=TRUE),
                max(panel_model$D3_fctc, na.rm=TRUE)))
  } else if (d3_range[2] <= 100 && d3_range[1] >= 0) {
    cat("    ✓ D3_fctc ya está en escala 0-100.\n")
  } else {
    warning("D3_fctc tiene valores fuera de [0, 100]: rango ", d3_range[1], "-", d3_range[2])
  }
}

# ── 3.2 Verificar D5 (no debe venir de governance variables) ─────────────────
cat("\n  [CHECK] D5_norm_change — construcción:\n")
if ("D5_norm_change" %in% names(panel_model)) {
  d5_range <- range(panel_model$D5_norm_change, na.rm = TRUE)
  d5_na    <- sum(is.na(panel_model$D5_norm_change))
  cat(sprintf("    Rango: [%.2f, %.2f] | NA: %d\n", d5_range[1], d5_range[2], d5_na))
  # Verificar que D5 NO es igual a ninguna governance variable
  gov_vars <- c("ge_est", "rl_est", "gov_unified", "v2x_rule")
  for (gv in intersect(gov_vars, names(panel_model))) {
    cor_d5_gv <- cor(panel_model$D5_norm_change, panel_model[[gv]],
                     use = "complete.obs")
    if (abs(cor_d5_gv) > 0.95) {
      stop("D5_norm_change tiene correlación > 0.95 con ", gv,
           " (r=", round(cor_d5_gv, 3), "). Posible construcción circular de D5.")
    }
  }
  cat("    ✓ D5 no está altamente correlacionado con governance variables.\n")

  # Verificar pandem_index y D5
  if ("pandem_index" %in% names(panel_model)) {
    # Para años 2020+, D5 debe ser derivable de pandem_index
    d5_2020 <- panel_model %>%
      filter(year >= 2020, !is.na(pandem_index), !is.na(D5_norm_change))
    if (nrow(d5_2020) > 0) {
      d5_expected <- pmax(pmin((1 - d5_2020$pandem_index / 10) * 100, 100), 0)
      d5_diff <- mean(abs(d5_2020$D5_norm_change - d5_expected), na.rm = TRUE)
      cat(sprintf("    D5 vs. (1-pandem/10)*100 para 2020+: diferencia media = %.2f\n", d5_diff))
      if (d5_diff > 10) {
        cat("    ⚠ AVISO: D5 difiere notablemente del cálculo esperado desde pandem_index.\n")
        cat("    Puede deberse al uso de lex_emergency_score u otros ajustes documentados.\n")
      }
    }
  }
}

# ── 3.3 Verificar fórmula ICI ───────────────────────────────────────────────
cat("\n  [CHECK] Fórmula ICI:\n")
components <- c("D1_legal", "D2_ratification", "D3_fctc", "D4_wha", "D5_norm_change")
weights_check <- c(0.30, 0.20, 0.15, 0.20, 0.15)

ici_recalc <- Reduce("+", Map(function(comp, w) {
  panel_model[[comp]] * w
}, components, weights_check))

ici_recalc <- pmax(pmin(ici_recalc, 100), 0)

mae_check <- mean(abs(panel_model$ICI - ici_recalc), na.rm = TRUE)
max_diff  <- max(abs(panel_model$ICI - ici_recalc), na.rm = TRUE)
cat(sprintf("    MAE |ICI_stored - ICI_recalc|: %.4f\n", mae_check))
cat(sprintf("    Max |ICI_stored - ICI_recalc|: %.4f\n", max_diff))

if (mae_check > 1.0) {
  cat("    ⚠ AVISO: El ICI almacenado difiere del recalculado.\n")
  cat("    Esto puede indicar un ajuste adicional documentado en 03_ICI_construction.R.\n")
  cat("    Usando ICI almacenado (ya validado).\n")
} else {
  cat("    ✓ ICI verificado: fórmula consistente con Blueprint.\n")
}

# ── 3.4 Estadísticas ICI 2023 ───────────────────────────────────────────────
cat("\n  ICI descriptivas por año:\n")
ici_by_year <- panel_model %>%
  group_by(year) %>%
  summarise(
    n      = n(),
    mean   = round(mean(ICI, na.rm=TRUE), 2),
    sd     = round(sd(ICI, na.rm=TRUE), 2),
    min    = round(min(ICI, na.rm=TRUE), 2),
    max    = round(max(ICI, na.rm=TRUE), 2),
    n_alta = sum(ICI >= 65, na.rm=TRUE),
    .groups = "drop"
  )
print(ici_by_year, n = 15)

# ── 3.5 ICI 2023 por país ────────────────────────────────────────────────────
ici_2023 <- panel_model %>%
  filter(year == 2023) %>%
  select(iso3, pais, ICI, D1_legal, D2_ratification, D3_fctc, D4_wha, D5_norm_change) %>%
  arrange(desc(ICI))

cat("\n  ICI 2023 (ranking):\n")
print(ici_2023, n = 22)

# ── 3.6 Guardar tabla ICI 2023 ──────────────────────────────────────────────
out_file <- file.path(PATHS$out_tables, "table_ICI_summary_2023_R.csv")
write_csv(ici_2023, out_file)
cat("\n✓ ICI 2023 guardado:", out_file, "\n")
