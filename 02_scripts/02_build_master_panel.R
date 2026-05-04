# =============================================================================
# 02_build_master_panel.R — Construcción del panel de modelado
# =============================================================================
#
# OBJETIVO:
#   A partir de panel_raw (con ICI ya calculado), construir el panel
#   listo para modelado con variables derivadas y verificaciones.
#
# INPUT:  panel_raw (de 01_load_clean_sources.R)
# OUTPUT: panel_model — panel limpio con variables derivadas
#         01_data/intermediate/panel_model_R.csv
#
# VARIABLES DERIVADAS CONSTRUIDAS:
#   - exec_years_sq   : años en poder al cuadrado
#   - gov_honeymoon   : indicador primer año de mandato
#   - libdem_x_unified: democracia x gobierno unificado (interacción)
#   - popul_x_lr      : populismo x ideología (interacción)
#   - ihr_age_2005    : años desde IHR 2005
#   - year_trend      : ya existe; verificar
#
# NOTA: year_trend, covid_period y otras derivadas ya existen en el panel.
# =============================================================================

source(here::here("00_config", "config.R"))
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

cat("\n=== 02. CONSTRUCCIÓN DEL PANEL DE MODELADO ===\n")

# ── 2.1 Verificar que panel_raw existe ──────────────────────────────────────
if (!exists("panel_raw")) {
  source(here::here("02_scripts", "01_load_clean_sources.R"))
}

panel_model <- panel_raw

# ── 2.2 Variables derivadas ─────────────────────────────────────────────────
cat("  Construyendo variables derivadas...\n")

panel_model <- panel_model %>%
  group_by(iso3) %>%
  arrange(year) %>%
  mutate(
    # Lag democracia liberal (si no existe ya)
    v2x_libdem_lag1 = if ("v2x_libdem_lag1" %in% names(.)) v2x_libdem_lag1
                      else lag(v2x_libdem, 1),
    # Años en poder al cuadrado (no-linealidad)
    exec_years_sq   = exec_years^2,
    # Primer año de mandato (luna de miel)
    gov_honeymoon   = as.integer(exec_years <= 1),
    # IHR age (años desde 2005, proxy de experiencia institucional IHR)
    ihr_age_2005    = year - 2005
  ) %>%
  ungroup() %>%
  mutate(
    # Interacción: democracia x gobierno unificado
    libdem_x_unified = v2x_libdem * gov_unified,
    # Interacción: populismo x ideología L-R
    popul_x_lr       = if (all(c("populism_score", "lr_score") %in% names(.)))
                         populism_score * lr_score else NA_real_,
    # gov_quality: media WGI si no existe
    gov_quality = if ("gov_quality" %in% names(.)) gov_quality
                  else rowMeans(select(., any_of(c("ge_est","cc_est","rl_est","va_est"))),
                                na.rm = TRUE)
  )

# ── 2.3 Verificar escala de los componentes ICI ──────────────────────────────
cat("  Verificando escalas de componentes ICI [0-100]...\n")
ici_components <- c("D1_legal", "D2_ratification", "D3_fctc", "D4_wha", "D5_norm_change")

for (v in ici_components) {
  if (!v %in% names(panel_model)) {
    cat("    AVISO: componente", v, "no encontrado en panel.\n")
    next
  }
  r <- range(panel_model[[v]], na.rm = TRUE)
  out_of_range <- sum(panel_model[[v]] < 0 | panel_model[[v]] > 100, na.rm = TRUE)
  na_count     <- sum(is.na(panel_model[[v]]))
  cat(sprintf("    %-20s rango [%.1f, %.1f] | NA: %d | fuera [0-100]: %d\n",
              v, r[1], r[2], na_count, out_of_range))
  if (out_of_range > 0)
    warning(v, " tiene valores fuera de [0, 100]: ", out_of_range, " observaciones.")
}

# ── 2.4 Verificar ICI calculado ─────────────────────────────────────────────
cat("  Verificando ICI:\n")
panel_model <- panel_model %>%
  mutate(
    ICI_recalc = 0.30 * D1_legal +
                 0.20 * D2_ratification +
                 0.15 * D3_fctc +
                 0.20 * D4_wha +
                 0.15 * D5_norm_change
  )

ici_diff <- mean(abs(panel_model$ICI - panel_model$ICI_recalc), na.rm = TRUE)
cat(sprintf("    Diferencia media |ICI - ICI_recalc|: %.4f\n", ici_diff))
if (ici_diff > 0.5) {
  warning("Diferencia notable entre ICI almacenado y recalculado. Verificar componentes.")
} else {
  cat("    ICI verificado correctamente.\n")
}

# Eliminar columna de verificación
panel_model <- panel_model %>% select(-ICI_recalc)

# ── 2.5 Estadísticas descriptivas del ICI ───────────────────────────────────
ici_stats <- panel_model %>%
  summarise(
    n         = n(),
    mean_ICI  = round(mean(ICI, na.rm=TRUE), 2),
    sd_ICI    = round(sd(ICI, na.rm=TRUE), 2),
    min_ICI   = round(min(ICI, na.rm=TRUE), 2),
    max_ICI   = round(max(ICI, na.rm=TRUE), 2),
    n_alta    = sum(ICI >= MODEL_PARAMS$ici_threshold_high, na.rm=TRUE)
  )
cat("  ICI descriptivas:", paste(names(ici_stats), round(unlist(ici_stats), 2), sep="=", collapse=" | "), "\n")

# ── 2.6 Guardar panel de modelado ───────────────────────────────────────────
out_file <- file.path(PATHS$data_interm, "panel_model_R.csv")
write_csv(panel_model, out_file)
cat("\n✓ Panel de modelado guardado:", out_file, "\n")
cat("  Dimensiones:", nrow(panel_model), "x", ncol(panel_model), "\n")
