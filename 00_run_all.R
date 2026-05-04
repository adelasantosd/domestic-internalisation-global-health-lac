################################################################################
# 00_run_all.R
# Master runner script for the ICI (Índice de Capacidad de Internalización)
# prediction pipeline for 22 Latin American countries, 2011-2023
#
# DESCRIPTION:
# This is the single entry point for the complete ML pipeline. Running this
# script sources all downstream analysis scripts in the correct order and
# produces the final models, figures, and tables. Estimated runtime ~45 minutes
# for full run (SHAP nsim=200 and Phase 2 validation dominate runtime).
# Uses Leave-One-Country-Out cross-validation and Random Forest.
#
# PIPELINE STRUCTURE:
#   CORE:       Scripts 01–08  — data, model, LOOCV, SHAP
#   AUDIT:      Script  00     — bootstrap + circularity audit (GATE)
#   PHASE 2:    Scripts 09–15  — baselines, temporal, parsimonious, bootstrap fix,
#                                 windows, configurations, country profiles
#   EXPORT:     Scripts figures/tables — publication outputs
#
# REQUIREMENTS:
# - R >= 4.2.0
# - Packages: here, tidyverse, ranger, fastshap, ggplot2, cluster
# - Data files in 01_data/ (see 01_load_clean_sources.R)
#
# SWITCHES — set to FALSE to skip optional modules:
#   RUN_CORE           Core pipeline (data → model → LOOCV → SHAP)
#   RUN_AUDIT          Bootstrap + circularity audit  ← GATE for Phase 2
#   RUN_BASELINES      Phase 2A: baseline comparison
#   RUN_TEMPORAL       Phase 2B: temporal validation
#   RUN_PARSIMONIOUS   Phase 2C: parsimonious model
#   RUN_BOOTSTRAP_FIX  Phase 2D: corrected bootstrap CIs
#   RUN_WINDOWS        Phase 2E: window of opportunity model
#   RUN_CONFIGURATIONS Phase 2F: strategic configurations
#   RUN_COUNTRY_PROFILES Phase 2G: country-level profiles (needs SHAP + configs)
#
# AUTHOR: A.B. Santos Domínguez
# DATE: 2026-05-02
################################################################################

# Set global seed for reproducibility
set.seed(42)

# ── Pipeline switches ──────────────────────────────────────────────────────────
RUN_CORE             <- TRUE
RUN_AUDIT            <- TRUE   # MUST be TRUE before any Phase 2
RUN_BASELINES        <- TRUE
RUN_TEMPORAL         <- TRUE
RUN_PARSIMONIOUS     <- TRUE
RUN_BOOTSTRAP_FIX    <- TRUE
RUN_WINDOWS          <- TRUE
RUN_CONFIGURATIONS   <- TRUE
RUN_COUNTRY_PROFILES <- TRUE   # depends on SHAP + configurations

# ── Establish project root ─────────────────────────────────────────────────────
library(here)
here::i_am("00_run_all.R")

# ── Package check ──────────────────────────────────────────────────────────────
required_packages <- c("here", "tidyverse", "ranger", "fastshap", "ggplot2", "cluster")
missing_packages  <- required_packages[!sapply(required_packages, requireNamespace,
                                               quietly = TRUE)]

if (length(missing_packages) > 0) {
  cat("\n=== MISSING PACKAGES ===\n")
  for (pkg in missing_packages) cat(sprintf("  - %s\n", pkg))
  cat(sprintf("\ninstall.packages(c(\"%s\"))\n",
              paste(missing_packages, collapse = "\", \"")))
  stop("Pipeline cannot proceed without required packages.")
}

# ── Helper: source with timing and error handling ──────────────────────────────
run_script <- function(script_rel_path, label = NULL) {
  lbl  <- if (!is.null(label)) label else script_rel_path
  path <- here::here(script_rel_path)
  cat(sprintf("\n[%s] ── %s\n", format(Sys.time(), "%H:%M:%S"), lbl))
  tryCatch(
    { source(path); cat("    ✓ OK\n") },
    error = function(e) {
      cat(sprintf("    ✗ ERROR: %s\n", e$message))
      stop(sprintf("Pipeline halted at: %s\n%s", lbl, e$message), call. = FALSE)
    }
  )
}

cat("\n################################################################################\n")
cat("ICI PREDICTION PIPELINE — START\n")
cat("Time:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("################################################################################\n")

# ══════════════════════════════════════════════════════════════════════════════
# CORE PIPELINE  (scripts 01–08)
# ══════════════════════════════════════════════════════════════════════════════
if (RUN_CORE) {
  cat("\n══ CORE PIPELINE ════════════════════════════════════════════════════════════\n")
  run_script("00_config/config.R",                        "00 config")
  run_script("02_scripts/01_load_clean_sources.R",        "01 load & clean")
  run_script("02_scripts/02_build_master_panel.R",        "02 build panel")
  run_script("02_scripts/03_construct_ICI.R",             "03 construct ICI")
  run_script("02_scripts/04_define_variable_roles.R",     "04 variable roles")
  run_script("02_scripts/05_train_rf_models.R",           "05 train RF models")
  run_script("02_scripts/06_validate_LOOCV_external_strict.R", "06 LOOCV validation")
  # 07 is DEPRECATED — bootstrap with two bugs (fixed seed + in-sample test)
  # run_script("02_scripts/07_bootstrap_sensitivity.R", "07 bootstrap [DEPRECATED]")
  run_script("02_scripts/08_SHAP_external_strict.R",      "08 SHAP nsim=200")
  run_script("02_scripts/09_make_figures.R",              "09 make figures (core)")
  run_script("02_scripts/10_export_tables.R",             "10 export tables (core)")
}

# ══════════════════════════════════════════════════════════════════════════════
# AUDIT GATE  (must pass before Phase 2)
# ══════════════════════════════════════════════════════════════════════════════
if (RUN_AUDIT) {
  cat("\n══ AUDIT GATE ═══════════════════════════════════════════════════════════════\n")
  cat("   Bootstrap validity + variable circularity check\n")
  cat("   Pipeline will STOP if any forbidden variable is found in Model C.\n")
  run_script("02_scripts/00_audit_bootstrap_circularity.R", "00 AUDIT (bootstrap + circularity)")
} else {
  cat("\n⚠ AUDIT SKIPPED — RUN_AUDIT=FALSE\n")
  cat("  Phase 2 results should NOT be trusted until audit passes.\n")
}

# ══════════════════════════════════════════════════════════════════════════════
# PHASE 2 — METHODOLOGICAL STRENGTHENING
# ══════════════════════════════════════════════════════════════════════════════
cat("\n══ PHASE 2: METHODOLOGICAL STRENGTHENING ════════════════════════════════════\n")

# Phase 2D — Bootstrap fix (run FIRST: other Phase 2 scripts may reference CIs)
if (RUN_BOOTSTRAP_FIX) {
  run_script("02_scripts/12_bootstrap_loocv_uncertainty.R",
             "12 corrected bootstrap CIs [Phase 2D]")
}

# Phase 2A — Baseline comparison
# NOTE: Using 09B to avoid naming conflict with 09_make_figures.R
if (RUN_BASELINES) {
  run_script("02_scripts/09B_baseline_comparison.R",
             "09B baseline comparison [Phase 2A]")
}

# Phase 2B — Temporal validation
# NOTE: Using 10B to avoid naming conflict with 10_export_tables.R
if (RUN_TEMPORAL) {
  run_script("02_scripts/10B_temporal_validation.R",
             "10B temporal validation [Phase 2B]")
}

# Phase 2C — Parsimonious model
if (RUN_PARSIMONIOUS) {
  run_script("02_scripts/11_model_parsimonious_strict.R",
             "11 parsimonious model [Phase 2C]")
}

# Phase 2E — Window of opportunity model
if (RUN_WINDOWS) {
  run_script("02_scripts/13_window_model.R",
             "13 window model [Phase 2E]")
}

# Phase 2F — Strategic configurations
if (RUN_CONFIGURATIONS) {
  run_script("02_scripts/14_strategic_configurations.R",
             "14 strategic configurations [Phase 2F]")
}

# Phase 2G — Country profiles (depends on SHAP + configurations)
if (RUN_COUNTRY_PROFILES) {
  if (!RUN_CONFIGURATIONS) {
    cat("  ⚠ Skipping country profiles: RUN_CONFIGURATIONS=FALSE (dependency)\n")
  } else {
    run_script("02_scripts/15_country_profiles_shap_strategy.R",
               "15 country profiles [Phase 2G]")
  }
}

# ══════════════════════════════════════════════════════════════════════════════
# COMPLETION SUMMARY
# ══════════════════════════════════════════════════════════════════════════════
cat("\n################################################################################\n")
cat("=== PIPELINE COMPLETE ===\n")
cat("Time:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("################################################################################\n\n")

# Key output file check
key_outputs <- c(
  # Core
  "03_models/rf_external_strict_R.rds",
  "04_outputs/tables/loocv_overall_metrics_external_strict_R.csv",
  "04_outputs/tables/loocv_predictions_external_strict_R.csv",
  "04_outputs/tables/shap_importance_external_strict_nsim200_R.csv",
  # Audit
  "04_outputs/tables/audit_variable_risk_matrix_R.csv",
  "05_docs/audit_bootstrap_circularity_report.md",
  # Phase 2 — bootstrap fix
  "04_outputs/tables/bootstrap_loocv_ci95_external_strict_R.csv",
  # Phase 2A — baselines (09B)
  "04_outputs/tables/baseline_comparison_metrics_R.csv",
  "04_outputs/figures/fig07_baseline_comparison_R.pdf",
  # Phase 2B — temporal (10B)
  "04_outputs/tables/temporal_validation_metrics_R.csv",
  "04_outputs/figures/fig08_temporal_validation_R.pdf",
  # Phase 2C — parsimonious (11)
  "04_outputs/tables/parsimonious_vs_full_model_R.csv",
  "04_outputs/figures/fig09_parsimonious_vs_full_model_R.pdf",
  # Phase 2E — windows (13)
  "04_outputs/tables/window_model_metrics_R.csv",
  "04_outputs/figures/fig10_window_event_distribution_R.pdf",
  # Phase 2F — configurations (14)
  "04_outputs/tables/strategic_configuration_assignments_R.csv",
  "04_outputs/figures/fig12_strategic_configurations_map_or_heatmap_R.pdf",
  # Phase 2G — country profiles (15)
  "04_outputs/tables/country_profiles_shap_strategy_R.csv",
  "05_docs/country_profiles_overview.md"
)

cat("Key output files:\n")
for (f in key_outputs) {
  exists <- file.exists(here::here(f))
  cat(sprintf("  %s %s\n", ifelse(exists, "✓", "✗"), f))
}

# Save session info
session_file <- here::here("04_outputs", "session_info_R.txt")
dir.create(dirname(session_file), showWarnings = FALSE, recursive = TRUE)
writeLines(capture.output(sessionInfo()), session_file)
cat(sprintf("\n✓ Session info: %s\n\n", session_file))

cat("NOTE: Script 07_bootstrap_sensitivity.R is DEPRECATED.\n")
cat("      Use 12_bootstrap_loocv_uncertainty.R for valid bootstrap CIs.\n")
cat("      See 04_outputs/_deprecated_bootstrap/README_DEPRECATED.txt\n\n")
