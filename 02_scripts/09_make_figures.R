# =============================================================================
# 09_make_figures.R — Publication-quality figures for ML paper
# =============================================================================
#
# OBJETIVO:
#   Generar todas las figuras de publicación para el paper sobre predicción ML
#   de internalización de tratados (ICI, escala 0-100) en 22 países de
#   América Latina 2011-2023.
#
# FIGURAS:
#   1. Distribución ICI por año (boxplot + jitter)
#   2. Ranking ICI por país 2023 (barras horizontales)
#   3. Observado vs Predicho LOOCV (scatter + línea de regresión)
#   4. Error de predicción por país (lollipop chart)
#   5. SHAP Top 15 predictores (barras horizontales)
#   6. Bootstrap CI para métricas de desempeño (error bars)
#
# OUTPUT:
#   Todas las figuras en PDF + PNG (300 dpi)
#   Ubicación: PATHS$out_figs (04_outputs/figures/)
#
# =============================================================================

source(here::here("00_config", "config.R"))

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(here)
  library(tibble)
})

cat("\n=== 09. GENERACIÓN DE FIGURAS DE PUBLICACIÓN ===\n\n")

# ── 9.0 CARGAR DATOS ──────────────────────────────────────────────────────────

# Panel principal con ICI
panel_file <- file.path(PATHS$data_interm, "panel_model_R.csv")
if (file.exists(panel_file)) {
  cat("  ✓ Cargando panel principal:", panel_file, "\n")
  panel_model <- read_csv(panel_file, show_col_types = FALSE)
} else {
  cat("  ⚠ AVISO: Panel principal no encontrado:", panel_file, "\n")
  panel_model <- NULL
}

# LOOCV predictions
loocv_pred_file <- file.path(PATHS$out_tables, "loocv_predictions_external_strict_R.csv")
if (file.exists(loocv_pred_file)) {
  cat("  ✓ Cargando predicciones LOOCV:", loocv_pred_file, "\n")
  loocv_predictions <- read_csv(loocv_pred_file, show_col_types = FALSE)
} else {
  cat("  ⚠ AVISO: Predicciones LOOCV no encontradas\n")
  loocv_predictions <- NULL
}

# LOOCV country metrics
loocv_country_file <- file.path(PATHS$out_tables, "loocv_country_metrics_external_strict_R.csv")
if (file.exists(loocv_country_file)) {
  cat("  ✓ Cargando métricas por país LOOCV:", loocv_country_file, "\n")
  loocv_country_metrics <- read_csv(loocv_country_file, show_col_types = FALSE)
} else {
  cat("  ⚠ AVISO: Métricas LOOCV por país no encontradas\n")
  loocv_country_metrics <- NULL
}

# LOOCV overall metrics (para R² y RMSE)
loocv_overall_file <- file.path(PATHS$out_tables, "loocv_overall_metrics_external_strict_R.csv")
if (file.exists(loocv_overall_file)) {
  cat("  ✓ Cargando métricas generales LOOCV:", loocv_overall_file, "\n")
  loocv_overall_metrics <- read_csv(loocv_overall_file, show_col_types = FALSE)
} else {
  cat("  ⚠ AVISO: Métricas LOOCV generales no encontradas\n")
  loocv_overall_metrics <- NULL
}

# SHAP importance
shap_file <- file.path(PATHS$out_tables, "shap_importance_external_strict_nsim200_R.csv")
if (file.exists(shap_file)) {
  cat("  ✓ Cargando importancia SHAP:", shap_file, "\n")
  shap_importance <- read_csv(shap_file, show_col_types = FALSE)
} else {
  cat("  ⚠ AVISO: Importancia SHAP no encontrada\n")
  shap_importance <- NULL
}

# Bootstrap CI — CORRECTED (cluster bootstrap over LOOCV predictions, 1000 iter)
# NOTE: bootstrap_ci95_external_strict_R.csv is DEPRECATED (two bugs: fixed seed +
#       in-sample predictions). Only the corrected file is loaded here.
bootstrap_file <- file.path(PATHS$out_tables, "bootstrap_loocv_ci95_external_strict_R.csv")
if (file.exists(bootstrap_file)) {
  cat("  ✓ Cargando Bootstrap CI (corrected):", bootstrap_file, "\n")
  bootstrap_ci <- read_csv(bootstrap_file, show_col_types = FALSE)
  cat("  ✓ Bootstrap CI columns:", paste(names(bootstrap_ci), collapse=", "), "\n")
} else {
  cat("  ⚠ AVISO: Bootstrap CI (corrected) no encontrada:", bootstrap_file, "\n")
  bootstrap_ci <- NULL
}

cat("\n")

# ── 9.1 DEFINIR CUSTOM THEME ──────────────────────────────────────────────────

theme_pandgov <- function() {
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    # Fondo blanco
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    # Grid light grey
    panel.grid.major = element_line(color = "#E8E8E8", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    # Leyenda al fondo
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    # Títulos
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle = element_text(color = "#666666", size = 11, hjust = 0, margin = margin(t = 5, b = 10)),
    # Ejes
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10, color = "#333333"),
    # Márgenes
    plot.margin = margin(10, 15, 10, 10)
  )
}

# ── 9.2 HELPER FUNCTION: Guardar figura (PDF + PNG) ──────────────────────────

save_figure <- function(p, base_filename, width = 8, height = 6) {
  # PDF
  pdf_file <- file.path(PATHS$out_figs, paste0(base_filename, ".pdf"))
  ggsave(pdf_file, plot = p, width = width, height = height, dpi = 300)
  cat("  ✓ PDF guardado:", pdf_file, "\n")

  # PNG
  png_file <- file.path(PATHS$out_figs, paste0(base_filename, ".png"))
  ggsave(png_file, plot = p, width = width, height = height, dpi = 300)
  cat("  ✓ PNG guardado:", png_file, "\n")

  return(list(pdf = pdf_file, png = png_file))
}

# ── 9.3 FIGURA 1: Distribución ICI por año ─────────────────────────────────────

cat("═══ FIGURA 1: ICI Distribution by Year ═══\n")

fig1_tryCatch <- tryCatch({
  if (is.null(panel_model)) {
    stop("Panel model no cargado")
  }

  p1 <- panel_model %>%
    filter(!is.na(ICI)) %>%
    ggplot(aes(x = factor(year), y = ICI)) +
    geom_boxplot(fill = PALETTE$primary, alpha = 0.3, outlier.alpha = 0) +
    geom_jitter(width = 0.2, alpha = 0.4, size = 1.5, color = PALETTE$primary) +
    geom_hline(yintercept = 65, linetype = "dashed", color = PALETTE$accent, linewidth = 0.8) +
    annotate("text", x = 1.5, y = 67, label = "High internalization threshold (ICI ≥ 65)",
             size = 3.5, color = PALETTE$accent, hjust = 0) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
    labs(
      title = "Evolution of the Internalization Capacity Index (ICI), 2011-2023",
      subtitle = "22 Latin American countries; dashed line = high internalization threshold (ICI ≥ 65)",
      x = "Year",
      y = "ICI (0-100 scale)"
    ) +
    theme_pandgov()

  saved_files <- save_figure(p1, "fig01_ICI_distribution_by_year_R", width = 10, height = 6)
  cat("\n")

  saved_files
}, error = function(e) {
  cat("  ✗ ERROR en Figura 1:", as.character(e), "\n\n")
  NULL
})

# ── 9.4 FIGURA 2: ICI Country Ranking 2023 ──────────────────────────────────────

cat("═══ FIGURA 2: ICI Country Ranking 2023 ═══\n")

fig2_tryCatch <- tryCatch({
  if (is.null(panel_model)) {
    stop("Panel model no cargado")
  }

  ranking_2023 <- panel_model %>%
    filter(year == 2023, !is.na(ICI)) %>%
    arrange(desc(ICI)) %>%
    mutate(
      iso3 = factor(iso3, levels = iso3),
      alta_ici = ICI >= 65
    )

  p2 <- ranking_2023 %>%
    ggplot(aes(x = iso3, y = ICI, fill = alta_ici)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = round(ICI, 1), y = ICI + 2), hjust = 0, vjust = 0, size = 3) +
    scale_fill_manual(
      values = c("FALSE" = PALETTE$light, "TRUE" = PALETTE$primary),
      labels = c("FALSE" = "ICI < 65", "TRUE" = "ICI ≥ 65")
    ) +
    scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25)) +
    coord_flip() +
    labs(
      title = "ICI Country Ranking, 2023",
      x = "Country (ISO3)",
      y = "ICI (0-100 scale)",
      fill = NULL
    ) +
    theme_pandgov() +
    theme(legend.position = "bottom")

  saved_files <- save_figure(p2, "fig02_ICI_ranking_2023_R", width = 8, height = 7)
  cat("\n")

  saved_files
}, error = function(e) {
  cat("  ✗ ERROR en Figura 2:", as.character(e), "\n\n")
  NULL
})

# ── 9.5 FIGURA 3: Observed vs Predicted (LOOCV) ──────────────────────────────────

cat("═══ FIGURA 3: Observed vs Predicted ICI (LOOCV) ═══\n")

fig3_tryCatch <- tryCatch({
  if (is.null(loocv_predictions)) {
    stop("LOOCV predictions no cargadas")
  }

  # Obtener RMSE y R² del archivo de métricas generales si existe
  # NOTE: loocv_overall_metrics is WIDE format — columns are RMSE, MAE, R2
  # (not long format with metric/value columns)
  rmse_val <- NA
  r2_val <- NA
  if (!is.null(loocv_overall_metrics)) {
    if ("RMSE" %in% names(loocv_overall_metrics)) {
      rmse_val <- loocv_overall_metrics$RMSE[1]
    }
    if ("R2" %in% names(loocv_overall_metrics)) {
      r2_val <- loocv_overall_metrics$R2[1]
    }
  }

  # Subtitle con métricas
  subtitle_text <- "Leave-One-Country-Out CV | Each point = country-year observation"
  if (!is.na(rmse_val) && !is.na(r2_val)) {
    subtitle_text <- paste0(
      "Leave-One-Country-Out CV | ",
      "RMSE = ", round(rmse_val, 2), " | ",
      "R² = ", round(r2_val, 3)
    )
  }

  p3 <- loocv_predictions %>%
    filter(!is.na(ICI_observed), !is.na(ICI_predicted)) %>%
    ggplot(aes(x = ICI_observed, y = ICI_predicted, color = iso3)) +
    geom_point(alpha = 0.6, size = 2) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.8) +
    geom_smooth(aes(color = NA), method = "lm", se = TRUE, color = PALETTE$primary, fill = PALETTE$light) +
    geom_text(aes(label = iso3), size = 2.5, alpha = 0.7, check_overlap = TRUE) +
    scale_x_continuous(limits = c(30, 100), breaks = seq(30, 100, 10)) +
    scale_y_continuous(limits = c(30, 100), breaks = seq(30, 100, 10)) +
    guides(color = "none") +
    labs(
      title = "Observed vs. Predicted ICI — Leave-One-Country-Out CV",
      subtitle = subtitle_text,
      x = "Observed ICI",
      y = "Predicted ICI"
    ) +
    theme_pandgov() +
    coord_equal()

  saved_files <- save_figure(p3, "fig03_observed_vs_predicted_LOOCV_R", width = 8, height = 7)
  cat("\n")

  saved_files
}, error = function(e) {
  cat("  ✗ ERROR en Figura 3:", as.character(e), "\n\n")
  NULL
})

# ── 9.6 FIGURA 4: Country-Level Prediction Error (Lollipop) ────────────────────

cat("═══ FIGURA 4: Country Prediction Error (LOOCV) ═══\n")

fig4_tryCatch <- tryCatch({
  if (is.null(loocv_country_metrics)) {
    stop("LOOCV country metrics no cargadas")
  }

  error_data <- loocv_country_metrics %>%
    filter(!is.na(mean_error)) %>%
    arrange(mean_error) %>%
    mutate(
      iso3 = factor(iso3, levels = iso3),
      error_sign = if_else(mean_error > 0, "over", "under")
    )

  p4 <- error_data %>%
    ggplot(aes(x = iso3, y = mean_error, color = error_sign)) +
    geom_segment(aes(y = 0, yend = mean_error, xend = iso3), color = "grey70", linewidth = 0.6) +
    geom_point(size = 3) +
    geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +
    scale_color_manual(
      values = c("over" = PALETTE$accent, "under" = PALETTE$secondary),
      labels = c("over" = "Overestimate", "under" = "Underestimate")
    ) +
    coord_flip() +
    labs(
      title = "Mean Prediction Error by Country (LOOCV)",
      subtitle = "Positive = model overestimates ICI; Negative = model underestimates",
      x = "Country (ISO3)",
      y = "Mean Error (Predicted - Observed)",
      color = NULL
    ) +
    theme_pandgov() +
    theme(legend.position = "bottom")

  saved_files <- save_figure(p4, "fig04_country_prediction_error_R", width = 8, height = 7)
  cat("\n")

  saved_files
}, error = function(e) {
  cat("  ✗ ERROR en Figura 4:", as.character(e), "\n\n")
  NULL
})

# ── 9.7 FIGURA 5: SHAP Feature Importance (Top 15) ──────────────────────────────

cat("═══ FIGURA 5: SHAP Feature Importance ═══\n")

fig5_tryCatch <- tryCatch({
  if (is.null(shap_importance)) {
    stop("SHAP importance no cargada")
  }

  shap_top15 <- shap_importance %>%
    arrange(desc(mean_abs_shap)) %>%
    slice(1:15) %>%
    mutate(
      variable = factor(variable, levels = rev(variable)),
      pct_label = paste0(round(pct_contribution, 1), "%")
    )

  p5 <- shap_top15 %>%
    ggplot(aes(x = variable, y = mean_abs_shap)) +
    geom_col(fill = PALETTE$primary, width = 0.7) +
    geom_text(aes(label = pct_label), hjust = -0.1, size = 3) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = "SHAP Feature Importance — Strict External Model (Modelo C)",
      subtitle = "Mean |SHAP value| across 286 country-year observations; nsim=200",
      x = "Variable",
      y = "Mean |SHAP Value|"
    ) +
    theme_pandgov()

  saved_files <- save_figure(p5, "fig05_SHAP_importance_external_strict_R", width = 9, height = 7)
  cat("\n")

  saved_files
}, error = function(e) {
  cat("  ✗ ERROR en Figura 5:", as.character(e), "\n\n")
  NULL
})

# ── 9.8 FIGURA 6: Bootstrap Confidence Intervals ──────────────────────────────

cat("═══ FIGURA 6: Bootstrap Confidence Intervals ═══\n")

fig6_tryCatch <- tryCatch({
  if (is.null(bootstrap_ci)) {
    stop("Bootstrap CI no cargada")
  }

  # Reformatear si es necesario (algunos formatos)
  bootstrap_long <- bootstrap_ci

  # Si tiene columnas de CI, procesarlas
  if (all(c("metric", "mean", "ci_lower_2.5", "ci_upper_97.5") %in% names(bootstrap_ci))) {
    bootstrap_long <- bootstrap_ci
  } else if (all(c("metric", "estimate", "ci_lower", "ci_upper") %in% names(bootstrap_ci))) {
    bootstrap_long <- bootstrap_ci %>%
      rename(mean = estimate, ci_lower_2.5 = ci_lower, ci_upper_97.5 = ci_upper)
  }

  p6 <- bootstrap_long %>%
    filter(!is.na(mean), !is.na(ci_lower_2.5), !is.na(ci_upper_97.5)) %>%
    mutate(metric = factor(metric, levels = c("RMSE", "MAE", "R_squared", "R2"))) %>%
    ggplot(aes(x = metric, y = mean)) +
    geom_pointrange(aes(ymin = ci_lower_2.5, ymax = ci_upper_97.5),
                    size = 1.2, color = PALETTE$primary) +
    facet_wrap(~metric, scales = "free_y", ncol = 3) +
    labs(
      title = "Corrected LOOCV Cluster Bootstrap Uncertainty — Strict External Model (Model C)",
      subtitle = "1000 corrected LOOCV cluster bootstrap iterations (country resampling, no fixed seed)",
      x = NULL,
      y = "Metric Value"
    ) +
    theme_pandgov() +
    theme(
      axis.text.x = element_blank(),
      strip.text = element_text(face = "bold", size = 10)
    )

  saved_files <- save_figure(p6, "fig06_bootstrap_loocv_uncertainty_R", width = 9, height = 5)
  cat("\n")

  saved_files
}, error = function(e) {
  cat("  ✗ ERROR en Figura 6:", as.character(e), "\n\n")
  NULL
})

# ── 9.9 RESUMEN FINAL ─────────────────────────────────────────────────────────

cat("\n")
cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║            RESUMEN DE GENERACIÓN DE FIGURAS                   ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Ubicación de salidas:", PATHS$out_figs, "\n\n")

# Contar figuras generadas exitosamente
figs_generated <- list(
  "Fig 1: ICI Distribution by Year" = fig1_tryCatch,
  "Fig 2: ICI Country Ranking 2023" = fig2_tryCatch,
  "Fig 3: Observed vs Predicted (LOOCV)" = fig3_tryCatch,
  "Fig 4: Country Prediction Error" = fig4_tryCatch,
  "Fig 5: SHAP Feature Importance" = fig5_tryCatch,
  "Fig 6: LOOCV Uncertainty (Corrected Bootstrap)" = fig6_tryCatch
)

for (fig_name in names(figs_generated)) {
  status <- if (!is.null(figs_generated[[fig_name]])) "✓ Generated" else "✗ Skipped"
  cat(sprintf("  %s | %s\n", status, fig_name))
}

cat("\n✓ Script 09_make_figures.R completado.\n")
