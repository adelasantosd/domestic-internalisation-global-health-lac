# =============================================================================
# 10_export_tables.R — Export all final publication tables
# =============================================================================
#
# OBJETIVO:
#   Ensamblar y exportar todas las tablas de publicación para el paper sobre
#   predicción ML de internalización de tratados (ICI, 0-100) en 22 países
#   de América Latina 2011-2023.
#
# TABLAS:
#   1. Descriptive Statistics of ICI by Country and Period
#   2. Model Performance Comparison (OOB vs LOOCV vs Bootstrap)
#   3. SHAP Top 15 Predictors
#   4. Country-Level LOOCV Performance
#   5. Variable Roles Summary (for methods appendix)
#   + Manifest of all publication-ready files
#
# OUTPUT:
#   Todas las tablas en .csv en PATHS$out_tables (04_outputs/tables/)
#   Manifest en raíz del proyecto
#
# =============================================================================

source(here::here("00_config", "config.R"))

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(here)
  library(tibble)
})

cat("\n=== 10. EXPORTACIÓN DE TABLAS DE PUBLICACIÓN ===\n\n")

# =============================================================================
# 10.0 CARGAR TODOS LOS INPUTS CON TRYCATCH
# =============================================================================

cat("  Cargando todos los inputs necesarios...\n\n")

# ── LOOCV overall metrics ──
loocv_overall_metrics <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "loocv_overall_metrics_external_strict_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando loocv_overall_metrics:", e$message))
  NULL
})

# ── LOOCV country metrics ──
loocv_country_metrics <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "loocv_country_metrics_external_strict_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando loocv_country_metrics:", e$message))
  NULL
})

# ── LOOCV predictions ──
loocv_predictions <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "loocv_predictions_external_strict_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando loocv_predictions:", e$message))
  NULL
})

# ── Bootstrap CI — CORRECTED (cluster bootstrap over LOOCV predictions, 1000 iter) ──
# NOTE: bootstrap_ci95_external_strict_R.csv is DEPRECATED (fixed seed + in-sample bug).
# Only the corrected LOOCV bootstrap file is loaded here.
bootstrap_ci <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "bootstrap_loocv_ci95_external_strict_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "(corrected LOOCV bootstrap)\n")
    df <- read_csv(file_path, show_col_types = FALSE)
    cat("      Columns:", paste(names(df), collapse=", "), "\n")
    df
  } else {
    warning(paste("No encontrado (corrected bootstrap):", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando bootstrap_ci (corrected):", e$message))
  NULL
})

# ── SHAP importance ──
shap_importance <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "shap_importance_external_strict_nsim200_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando shap_importance:", e$message))
  NULL
})

# ── OOB model metrics (from script 05) ──
table_model_metrics_oob <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "table_model_metrics_oob_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando table_model_metrics_oob:", e$message))
  NULL
})

# ── Variable roles (from script 04) ──
table_variable_roles <- tryCatch({
  file_path <- file.path(PATHS$out_tables, "table_variable_roles_used_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando table_variable_roles:", e$message))
  NULL
})

# ── Panel model (data) ──
panel_model <- tryCatch({
  file_path <- file.path(PATHS$data_interm, "panel_model_R.csv")
  if (file.exists(file_path)) {
    cat("    ✓", basename(file_path), "\n")
    read_csv(file_path, show_col_types = FALSE)
  } else {
    warning(paste("No encontrado:", file_path))
    NULL
  }
}, error = function(e) {
  warning(paste("Error cargando panel_model:", e$message))
  NULL
})

cat("\n")

# =============================================================================
# 10.1 TABLE 1: DESCRIPTIVE STATISTICS OF ICI BY COUNTRY AND PERIOD
# =============================================================================

cat("═══ TABLE 1: Descriptive Statistics of ICI by Country and Period ═══\n")

table01 <- tryCatch({
  if (is.null(panel_model)) {
    stop("Panel model no cargado")
  }

  table01_ici_desc <- panel_model %>%
    filter(!is.na(ICI)) %>%
    group_by(iso3) %>%
    summarise(
      # Period-specific means
      mean_ici_2011_2015 = mean(ICI[year >= 2011 & year <= 2015], na.rm = TRUE),
      mean_ici_2016_2019 = mean(ICI[year >= 2016 & year <= 2019], na.rm = TRUE),
      mean_ici_2020_2023 = mean(ICI[year >= 2020 & year <= 2023], na.rm = TRUE),
      # Overall statistics
      mean_ici = mean(ICI, na.rm = TRUE),
      sd_ici = sd(ICI, na.rm = TRUE),
      # Change from 2011 to 2023
      ici_2011 = ICI[year == 2011],
      ici_2023 = ICI[year == 2023],
      change_2011_2023 = ici_2023 - ici_2011,
      # Sample size
      n_obs = n(),
      .groups = "drop"
    ) %>%
    # Round numeric columns
    mutate(
      across(starts_with("mean_") | starts_with("sd_"), ~round(., 2)),
      across(starts_with("ici_") | starts_with("change_"), ~round(., 1))
    ) %>%
    # Sort by 2023 ICI descending
    arrange(desc(ici_2023)) %>%
    # Reorder columns for clarity
    select(
      iso3, n_obs,
      mean_ici_2011_2015, mean_ici_2016_2019, mean_ici_2020_2023,
      mean_ici, sd_ici,
      ici_2011, ici_2023, change_2011_2023
    ) %>%
    # Rename for publication
    rename(
      Country = iso3,
      `N Observations` = n_obs,
      `Mean ICI 2011-2015` = mean_ici_2011_2015,
      `Mean ICI 2016-2019` = mean_ici_2016_2019,
      `Mean ICI 2020-2023` = mean_ici_2020_2023,
      `Overall Mean ICI` = mean_ici,
      `SD ICI` = sd_ici,
      `ICI 2011` = ici_2011,
      `ICI 2023` = ici_2023,
      `Change (2023-2011)` = change_2011_2023
    )

  # Save
  out_file <- file.path(PATHS$out_tables, "table01_ICI_descriptives_by_country_R.csv")
  write_csv(table01_ici_desc, out_file)
  cat("  ✓ Guardado:", out_file, "\n")
  cat("    Filas:", nrow(table01_ici_desc), "\n\n")

  table01_ici_desc
}, error = function(e) {
  cat("  ✗ ERROR en Tabla 1:", as.character(e), "\n\n")
  NULL
})

# =============================================================================
# 10.2 TABLE 2: MODEL PERFORMANCE COMPARISON
# =============================================================================

cat("═══ TABLE 2: Model Performance Comparison (OOB vs LOOCV vs Bootstrap) ═══\n")

table02 <- tryCatch({
  if (is.null(table_model_metrics_oob) & is.null(loocv_overall_metrics)) {
    stop("Necesita al menos OOB o LOOCV metrics")
  }

  # OOB metrics
  oob_data <- NULL
  if (!is.null(table_model_metrics_oob)) {
    oob_data <- table_model_metrics_oob %>%
      mutate(
        metric_type = "OOB",
        note = "OOB metrics from training (biased)"
      ) %>%
      # Standardize column names
      rename_all(tolower) %>%
      select(model, metric_type, matches("rmse|mae|r2|r_squared"), note)
  }

  # LOOCV metrics
  loocv_data <- NULL
  if (!is.null(loocv_overall_metrics)) {
    loocv_data <- loocv_overall_metrics %>%
      mutate(
        metric_type = "LOOCV",
        note = "Leave-One-Country-Out CV (honest out-of-sample)"
      ) %>%
      rename_all(tolower) %>%
      select(model, metric_type, matches("rmse|mae|r2|r_squared"), note)
  }

  # Bootstrap CI (corrected LOOCV cluster bootstrap)
  bootstrap_data <- NULL
  if (!is.null(bootstrap_ci)) {
    bootstrap_data <- bootstrap_ci %>%
      mutate(
        metric_type = "Bootstrap_CI_95_corrected",
        note = "1000 corrected LOOCV cluster bootstrap iterations (country resampling, no fixed seed)"
      ) %>%
      rename_all(tolower)
    # Select available columns
    bootstrap_data <- bootstrap_data %>%
      select(metric_type, any_of(c("metric", "mean", "sd", "ci_lower_2.5", "ci_upper_97.5", "method")), note)
  }

  # Combine all
  table02_performance <- bind_rows(oob_data, loocv_data, bootstrap_data) %>%
    distinct() %>%
    rename_all(~gsub("_", " ", .)) %>%
    rename_all(stringr::str_to_title)

  # Save
  out_file <- file.path(PATHS$out_tables, "table02_model_performance_R.csv")
  write_csv(table02_performance, out_file)
  cat("  ✓ Guardado:", out_file, "\n")
  cat("    Filas:", nrow(table02_performance), "\n\n")

  table02_performance
}, error = function(e) {
  cat("  ✗ ERROR en Tabla 2:", as.character(e), "\n\n")
  NULL
})

# =============================================================================
# 10.3 TABLE 3: SHAP TOP 15 PREDICTORS
# =============================================================================

cat("═══ TABLE 3: SHAP Top 15 Predictors ═══\n")

table03 <- tryCatch({
  if (is.null(shap_importance)) {
    stop("SHAP importance no cargada")
  }

  # Variable labels lookup
  var_labels <- c(
    "v2x_libdem" = "Liberal democracy index",
    "v2x_libdem_lag1" = "Liberal democracy (lagged)",
    "v2x_polyarchy" = "Electoral democracy",
    "gov1_seats_pct" = "Gov't legislative seat share",
    "exec_years_in_office" = "Executive tenure (years)",
    "exec_years_sq" = "Executive tenure (squared)",
    "gov_honeymoon" = "First year in office (dummy)",
    "libdem_x_unified" = "Democracy x Unified government",
    "popul_x_lr" = "Populism x Left-right ideology",
    "ihr_age_2005" = "Years since IHR 2005",
    "n_veto_players" = "Number of veto players",
    "regime_type" = "Regime type",
    "hdi" = "Human Development Index",
    "gdp_per_capita_log" = "GDP per capita (log)",
    "population_log" = "Population (log)",
    "trade_openness" = "Trade openness",
    "ge_est" = "Government effectiveness (WGI)",
    "rl_est" = "Rule of law (WGI)",
    "cc_est" = "Control of corruption (WGI)",
    "v2exl_legitperf" = "Executive legitimacy (performance)"
  )

  table03_shap_top15 <- shap_importance %>%
    arrange(desc(mean_abs_shap)) %>%
    slice(1:15) %>%
    mutate(
      rank = row_number(),
      mean_abs_shap = round(mean_abs_shap, 3),
      pct_contribution = paste0(round(pct_contribution, 1), "%"),
      interpretation = ifelse(
        variable %in% names(var_labels),
        var_labels[variable],
        variable
      )
    ) %>%
    select(rank, variable, mean_abs_shap, pct_contribution, interpretation) %>%
    rename(
      Rank = rank,
      Variable = variable,
      `Mean |SHAP|` = mean_abs_shap,
      `% Contribution` = pct_contribution,
      Interpretation = interpretation
    )

  # Save
  out_file <- file.path(PATHS$out_tables, "table03_SHAP_top15_predictors_R.csv")
  write_csv(table03_shap_top15, out_file)
  cat("  ✓ Guardado:", out_file, "\n")
  cat("    Filas:", nrow(table03_shap_top15), "\n\n")

  table03_shap_top15
}, error = function(e) {
  cat("  ✗ ERROR en Tabla 3:", as.character(e), "\n\n")
  NULL
})

# =============================================================================
# 10.4 TABLE 4: COUNTRY-LEVEL LOOCV PERFORMANCE
# =============================================================================

cat("═══ TABLE 4: Country-Level LOOCV Performance ═══\n")

table04 <- tryCatch({
  if (is.null(loocv_country_metrics)) {
    stop("LOOCV country metrics no cargadas")
  }

  # NOTE: actual column names in loocv_country_metrics are:
  #   iso3, n_obs, RMSE, MAE, mean_ICI_observed, mean_ICI_predicted, mean_error
  table04_country_perf <- loocv_country_metrics %>%
    filter(!is.na(RMSE)) %>%
    mutate(
      RMSE = round(RMSE, 2),
      MAE = round(MAE, 2),
      mean_ICI_observed = round(mean_ICI_observed, 1),
      mean_ICI_predicted = round(mean_ICI_predicted, 1),
      mean_error = round(mean_error, 2),
      # Performance tier
      performance_tier = case_when(
        RMSE < 5 ~ "Excellent",
        RMSE >= 5 & RMSE < 8 ~ "Good",
        RMSE >= 8 & RMSE < 12 ~ "Moderate",
        RMSE >= 12 ~ "Poor",
        TRUE ~ NA_character_
      )
    ) %>%
    arrange(RMSE) %>%
    select(iso3, n_obs, RMSE, MAE, mean_ICI_observed, mean_ICI_predicted, mean_error, performance_tier) %>%
    rename(
      Country = iso3,
      `N Obs` = n_obs,
      `Observed Mean ICI` = mean_ICI_observed,
      `Predicted Mean ICI` = mean_ICI_predicted,
      `Mean Error` = mean_error,
      `Performance Tier` = performance_tier
    )

  # Save
  out_file <- file.path(PATHS$out_tables, "table04_LOOCV_country_performance_R.csv")
  write_csv(table04_country_perf, out_file)
  cat("  ✓ Guardado:", out_file, "\n")
  cat("    Filas:", nrow(table04_country_perf), "\n\n")

  table04_country_perf
}, error = function(e) {
  cat("  ✗ ERROR en Tabla 4:", as.character(e), "\n\n")
  NULL
})

# =============================================================================
# 10.5 TABLE 5: VARIABLE ROLES SUMMARY (METHODS APPENDIX)
# =============================================================================

cat("═══ TABLE 5: Variable Roles Summary (Methods Appendix) ═══\n")

table05 <- tryCatch({
  if (is.null(table_variable_roles)) {
    stop("Variable roles no cargadas")
  }

  # NOTE: actual columns in table_variable_roles_used_R.csv are:
  #   variable, in_model_A, in_model_B, in_model_C, forbidden_strict
  # Use in_model_C to filter to Model C (external strict) predictors
  cat("  ✓ Variable roles columns:", paste(names(table_variable_roles), collapse=", "), "\n")
  table05_var_roles <- table_variable_roles %>%
    # Filter to Model C (External Strict) predictors only
    filter(in_model_C == TRUE) %>%
    # Keep only columns that exist in the CSV
    select(variable, in_model_A, in_model_B, in_model_C, forbidden_strict) %>%
    # Sort alphabetically
    arrange(variable) %>%
    # Rename for publication
    rename(
      Variable = variable,
      `In Model A (Internal)` = in_model_A,
      `In Model B (Mixed)` = in_model_B,
      `In Model C (External Strict)` = in_model_C,
      `Forbidden (Circularity)` = forbidden_strict
    )

  # Save
  out_file <- file.path(PATHS$out_tables, "table05_variable_roles_appendix_R.csv")
  write_csv(table05_var_roles, out_file)
  cat("  ✓ Guardado:", out_file, "\n")
  cat("    Filas:", nrow(table05_var_roles), "\n\n")

  table05_var_roles
}, error = function(e) {
  cat("  ✗ ERROR en Tabla 5:", as.character(e), "\n\n")
  NULL
})

# =============================================================================
# 10.6 CREATE PUBLICATION FILES MANIFEST
# =============================================================================

cat("═══ Creating Publication Files Manifest ═══\n")

manifest_text <- tryCatch({
  manifest <- c(
    "================================================================================",
    "PUBLICATION FILES MANIFEST",
    "================================================================================",
    "Project: ML Prediction of Pandemic Treaty Internalization (ICI)",
    "Author: Adela Beatriz Santos Domínguez",
    "Affiliation: Global Health Centre, Geneva Graduate Institute",
    "Date: May 2026",
    "",
    "================================================================================",
    "PUBLICATION-QUALITY TABLES (04_outputs/tables/)",
    "================================================================================",
    "",
    "TABLE 1: table01_ICI_descriptives_by_country_R.csv",
    "  Description: Descriptive statistics of ICI by country and period",
    "  Rows: 22 countries",
    "  Columns: Mean ICI by period (2011-2015, 2016-2019, 2020-2023), overall mean,",
    "           SD, 2011 and 2023 ICI values, change, sample size",
    "  Use: Main manuscript Table 1",
    "",
    "TABLE 2: table02_model_performance_R.csv",
    "  Description: Model performance comparison (OOB vs LOOCV vs Bootstrap CI)",
    "  Metrics: RMSE, MAE, R²",
    "  Note: OOB metrics from training (biased); LOOCV is honest out-of-sample",
    "  Use: Methods section and supplementary material",
    "",
    "TABLE 3: table03_SHAP_top15_predictors_R.csv",
    "  Description: Top 15 predictors by SHAP importance",
    "  Columns: Rank, variable name, mean |SHAP|, % contribution, interpretation",
    "  Method: fastshap permutation with nsim=200",
    "  Use: Results section / Feature importance discussion",
    "",
    "TABLE 4: table04_LOOCV_country_performance_R.csv",
    "  Description: Country-level LOOCV prediction performance",
    "  Rows: 22 countries, sorted by RMSE (ascending)",
    "  Columns: Country, n observations, RMSE, MAE, observed/predicted mean ICI,",
    "           mean error, performance tier (Excellent/Good/Moderate/Poor)",
    "  Use: Supplementary material / Country-level analysis",
    "",
    "TABLE 5: table05_variable_roles_appendix_R.csv",
    "  Description: Variable roles — Model C (External Strict) predictors (Methods appendix)",
    "  Rows: All predictors in Model C (in_model_C == TRUE)",
    "  Columns: Variable, In Model A, In Model B, In Model C (External Strict),",
    "           Forbidden (Circularity)",
    "  Use: Methods appendix / Variable selection documentation",
    "",
    "================================================================================",
    "PUBLICATION-QUALITY FIGURES (04_outputs/figures/)",
    "================================================================================",
    ""
  )

  # List figures if directory exists
  if (dir.exists(PATHS$out_figs)) {
    fig_files <- list.files(PATHS$out_figs, pattern = "\\.(pdf|png)$", full.names = FALSE)
    if (length(fig_files) > 0) {
      manifest <- c(
        manifest,
        "FIGURES (PDF and PNG versions available):",
        ""
      )
      for (fig in sort(fig_files)) {
        manifest <- c(manifest, paste0("  - ", fig))
      }
      manifest <- c(manifest, "")
    }
  }

  manifest <- c(
    manifest,
    "FIGURE DESCRIPTIONS:",
    "  Fig 1: ICI Distribution by Year (2011-2023)",
    "  Fig 2: ICI Country Ranking 2023",
    "  Fig 3: Observed vs Predicted ICI (LOOCV validation)",
    "  Fig 4: Country-Level Prediction Error",
    "  Fig 5: SHAP Feature Importance (Top 15)",
    "  Fig 6: Bootstrap Confidence Intervals (Performance metrics)",
    "",
    "================================================================================",
    "MODEL FILES (03_models/)",
    "================================================================================",
    ""
  )

  # List RDS models if directory exists
  if (dir.exists(PATHS$models)) {
    model_files <- list.files(PATHS$models, pattern = "\\.rds$", full.names = FALSE)
    if (length(model_files) > 0) {
      for (model in sort(model_files)) {
        manifest <- c(manifest, paste0("  - ", model))
      }
      manifest <- c(manifest, "")
    } else {
      manifest <- c(manifest, "  (No .rds model files found)", "")
    }
  }

  manifest <- c(
    manifest,
    "================================================================================",
    "VALIDATION AND SUPPORTING DATA (04_outputs/)",
    "================================================================================",
    "",
    "INTERMEDIATE TABLES (used to generate publication tables):",
    "  - loocv_overall_metrics_external_strict_R.csv",
    "  - loocv_country_metrics_external_strict_R.csv",
    "  - loocv_predictions_external_strict_R.csv",
    "  - bootstrap_loocv_ci95_external_strict_R.csv  [CORRECTED — 1000 iter, cluster by country]",
    "  - bootstrap_loocv_results_external_strict_R.csv  [CORRECTED — 1000 iter raw results]",
    "  - shap_importance_external_strict_nsim200_R.csv",
    "  - table_model_metrics_oob_R.csv",
    "  - table_variable_roles_used_R.csv",
    "  DEPRECATED (do not use):",
    "  - 04_outputs/_deprecated_bootstrap/INVALID_bootstrap_ci95_external_strict_R.csv",
    "  - 04_outputs/_deprecated_bootstrap/INVALID_bootstrap_results_external_strict_R.csv",
    "",
    "DATA FILES (01_data/intermediate/):",
    "  - panel_model_R.csv (22 countries x 13 years = 286 observations)",
    "",
    "================================================================================",
    "NOTES ON FILE USAGE",
    "================================================================================",
    "",
    "PUBLICATION-QUALITY FILES (use these for manuscript and supplementary material):",
    "  ✓ table01_ICI_descriptives_by_country_R.csv",
    "  ✓ table02_model_performance_R.csv",
    "  ✓ table03_SHAP_top15_predictors_R.csv",
    "  ✓ table04_LOOCV_country_performance_R.csv",
    "  ✓ table05_variable_roles_appendix_R.csv",
    "  ✓ All .pdf and .png figures in 04_outputs/figures/",
    "",
    "DO NOT USE (Python-generated outputs, kept for audit purposes only):",
    "  ✗ Python pickle files (.pkl) — use R versions instead",
    "  ✗ Python .csv outputs with '_py' suffix — R versions are authoritative",
    "  Reason: R pipeline is the official publication pipeline per audit",
    "",
    "VALIDATION APPROACH:",
    "  - Leave-One-Country-Out Cross-Validation (honest out-of-sample)",
    "  - Bootstrap CI (1000 iterations, corrected LOOCV cluster bootstrap by country)",
    "  - SHAP interpretation (fastshap, nsim=200)",
    "  - All validation on external features only (no ICI components as predictors)",
    "",
    "================================================================================",
    "VERSION CONTROL",
    "================================================================================",
    "Script: 10_export_tables.R (R version)",
    "Generated: ", format(Sys.Date(), "%Y-%m-%d"),
    "R Version: ", paste0(R.version$major, ".", R.version$minor),
    "",
    "For reproducibility, all .rds model files and intermediate .csv outputs",
    "are retained in the outputs directory.",
    "================================================================================"
  )

  manifest
}, error = function(e) {
  cat("  ✗ ERROR creating manifest:", as.character(e), "\n\n")
  NULL
})

# Write manifest
if (!is.null(manifest_text)) {
  manifest_file <- file.path(PATHS$root, "PUBLICATION_FILES_MANIFEST_R.txt")
  writeLines(manifest_text, manifest_file)
  cat("  ✓ Manifest guardado:", manifest_file, "\n\n")
}

# =============================================================================
# 10.7 SUMMARY OF EXPORTED TABLES
# =============================================================================

cat("\n")
cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║             RESUMEN DE EXPORTACIÓN DE TABLAS                  ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Ubicación de salidas:", PATHS$out_tables, "\n\n")

# Track which tables were successfully generated
tables_generated <- list(
  "Table 1: ICI Descriptives" = table01,
  "Table 2: Model Performance" = table02,
  "Table 3: SHAP Top 15" = table03,
  "Table 4: LOOCV Country Performance" = table04,
  "Table 5: Variable Roles (Appendix)" = table05
)

for (table_name in names(tables_generated)) {
  if (!is.null(tables_generated[[table_name]])) {
    nrows <- nrow(tables_generated[[table_name]])
    status <- paste0("✓ Exported (", nrows, " rows)")
  } else {
    status <- "✗ Skipped (missing inputs)"
  }
  cat(sprintf("  %s | %s\n", status, table_name))
}

cat("\n")

# Summary statistics
total_exported <- sum(!sapply(tables_generated, is.null))
cat(sprintf("  Total tables exported: %d / 5\n", total_exported))

cat("\n✓ Script 10_export_tables.R completado.\n")
