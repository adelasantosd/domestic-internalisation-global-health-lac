# ==============================================================================
# SCRIPT: 08_SHAP_external_strict.R
# PROJECT: Pandemic Agreement & IHR Internalization Predictor
# OBJECTIVE: Compute SHAP values for strict external RF model (Modelo C)
# METHODOLOGY: fastshap permutation (nsim=200)
# PANEL: 22 Latin American countries × 13 years = 286 observations
# TARGET: ICI (0-100) - Internacionalization Compliance Index
#
# CRITICAL: Model DOES NOT include any ICI internal variables
#   EXCLUDED: D1_legal, D2_ratification, D3_fctc, D4_wha, D5_norm_change
#   EXCLUDED: spar variables (except as proxy), health_capacity, ghsi_score
#   EXCLUDED: institutional_quality
#
# INPUTS:
#   - panel_with_ICI_R.csv (01_data/processed)
#   - rf_external_strict_no_ICI_components_no_problematic_R.rds (04_models)
#   - variable_roles.csv (01_data/codebook)
#
# OUTPUTS:
#   - shap_values_external_strict_R.csv (with iso3, year)
#   - shap_importance_external_strict_nsim200_R.csv (rank, variable, mean_abs_shap, pct_contribution)
#   - fig_shap_importance_external_strict_R.pdf/.png (bar plot, top 15)
#   - fig_shap_beeswarm_external_strict_R.pdf/.png (scatter by feature value, top 10)
#   - fig_shap_country_heatmap_R.pdf/.png (mean SHAP by country, top 5)
#
# AUTHOR: Adela Santos | Global Health Centre, Geneva Graduate Institute
# DATE: Mayo 2026 | VERSION: 3.0
# ==============================================================================

# ── Load configuration and dependencies ─────────────────────────────────────
source(here::here("00_config", "config.R"))

library(tidyverse)
library(ranger)
library(ggplot2)
library(here)
library(patchwork)
library(viridis)

# Check for fastshap; install if needed
if (!require("fastshap", quietly = TRUE)) {
  cat("\n✗ fastshap not found. Installing...\n")
  install.packages("fastshap", repos = "https://cran.r-project.org")
  library(fastshap)
}

# Check for ggbeeswarm; install if needed for plotting
if (!require("ggbeeswarm", quietly = TRUE)) {
  cat("\n✗ ggbeeswarm not found. Will use geom_jitter as fallback.\n")
  has_ggbeeswarm <- FALSE
} else {
  has_ggbeeswarm <- TRUE
}

# Check for pheatmap for heatmap
if (!require("pheatmap", quietly = TRUE)) {
  cat("\n✗ pheatmap not found. Installing...\n")
  install.packages("pheatmap", repos = "https://cran.r-project.org")
  library(pheatmap)
}

cat("\n✓ All dependencies loaded\n")

# ── 1. LOAD DATA ────────────────────────────────────────────────────────────

cat("\n[1/6] Loading panel data...\n")

panel_file <- file.path(PATHS$data_interm, "panel_model_R.csv")
if (!file.exists(panel_file)) {
  # fallback to processed if intermediate not available
  panel_file <- file.path(PATHS$data_proc, "panel_with_ICI_R.csv")
  cat("  NOTE: Using processed panel (intermediate not found)\n")
}
if (!file.exists(panel_file)) {
  stop("Panel file not found: ", panel_file)
}

panel <- read.csv(panel_file, stringsAsFactors = FALSE)
cat("✓ Panel loaded: ", nrow(panel), " observations x ", ncol(panel), " variables\n")

# Verify panel dimensions
expected_obs <- PANEL_SPEC$n_countries * (PANEL_SPEC$year_max - PANEL_SPEC$year_min + 1)
if (nrow(panel) != expected_obs) {
  cat("✗ WARNING: Panel has ", nrow(panel), " observations, expected ", expected_obs, "\n")
}

# ── 2. LOAD RF MODEL ────────────────────────────────────────────────────────

cat("\n[2/6] Loading Random Forest model...\n")

model_file <- file.path(PATHS$models, "rf_external_strict_R.rds")
if (!file.exists(model_file)) {
  stop("Model file not found: ", model_file)
}

rf_model <- readRDS(model_file)
cat("✓ RF model loaded\n")
cat("  Model class: ", class(rf_model), "\n")

# ── 3. DEFINE FORBIDDEN VARIABLES (CIRCULAR/PROBLEMATIC) ───────────────────

cat("\n[3/6] Building feature set and checking for forbidden variables...\n")

# These variables MUST NEVER appear in SHAP analysis
FORBIDDEN_STRICT <- c(
  # ICI components
  "D1_legal", "D2_ratification", "D3_fctc", "D4_wha", "D5_norm_change",
  # ICI proxies and problematic composites
  "spar_all_raw",        # Proxy of D1
  "spar_cap1",           # IS D1_legal (alternate name in Python)
  "D1_legal_lag1",       # Lagged ICI component
  "pandem_index",        # Base for D5_norm_change calculation
  # Health capacity composite (50% spar_cap1 = D1)
  "health_capacity",
  # Institutional quality (contains ge_est, rl_est that build D5 in Python)
  "institutional_quality",
  # Other problematic
  "ghsi_score",          # Included in some models but problematic
  "who_contrib_pc",      # Mostly cross-sectional / invariant
  # Lagged ICI component variants
  "wha_engagement_lag1", # Lag of D4 base
  "spar_cap1_lag1"       # Lag of D1
)

cat("  Forbidden variables (n=", length(FORBIDDEN_STRICT), "):\n")
cat("    ", paste(FORBIDDEN_STRICT, collapse=", "), "\n")

# ── 4. EXTRACT FEATURES FROM TRAINED MODEL (CANONICAL SOURCE OF TRUTH) ──────
# Using the model's own feature list ensures SHAP uses exactly what was trained.
# This avoids any mismatch between script 04 and script 08.

features_external_strict <- rf_model$forest$independent.variable.names
cat("  Features from trained model (n=", length(features_external_strict), "):\n")
cat("   ", paste(head(features_external_strict, 10), collapse=", "), "...\n")

# Verify none of the model's features are forbidden
forbidden_in_features <- intersect(features_external_strict, FORBIDDEN_STRICT)
if (length(forbidden_in_features) > 0) {
  stop("CIRCULAR ERROR: Forbidden variables found in trained model features:\n  ",
       paste(forbidden_in_features, collapse=", "),
       "\nThis should have been caught by script 04. Investigate 05_train_rf_models.R.")
}
cat("  ✓ No forbidden variables in model feature set\n")

# ── 5. PREPARE DATA FOR SHAP ────────────────────────────────────────────────

cat("\n[4/6] Preparing SHAP input matrix...\n")

# Ensure all features are present in panel
missing_features <- setdiff(features_external_strict, colnames(panel))
if (length(missing_features) > 0) {
  stop("Missing features in panel:\n  ", paste(missing_features, collapse=", "))
}

# Create a complete panel for SHAP (impute with column means)
panel_imputed <- panel[, features_external_strict]

# Impute missing values with column means (global panel means for SHAP visualization)
for (col in colnames(panel_imputed)) {
  missing_mask <- is.na(panel_imputed[[col]])
  if (any(missing_mask)) {
    col_mean <- mean(panel_imputed[[col]], na.rm = TRUE)
    panel_imputed[missing_mask, col] <- col_mean
    cat("  Imputed ", sum(missing_mask), " missing values in '", col, "'\n")
  }
}

# Create X matrix (no iso3, year, or outcome)
X <- as.matrix(panel_imputed)

cat("  ✓ SHAP input matrix: ", nrow(X), " × ", ncol(X), "\n")
cat("    Features: ", paste(colnames(X), collapse=", "), "\n")

# ── 6. COMPUTE SHAP VALUES (fastshap with tryCatch) ────────────────────────

cat("\n[5/6] Computing SHAP values with fastshap::explain()...\n")
cat("  Parameters: nsim=", MODEL_PARAMS$nsim_shap, ", seed=", MODEL_PARAMS$seed, "\n")

# Create prediction wrapper for fastshap
pfun <- function(object, newdata) {
  predict(object, data = newdata)$predictions
}

# Compute SHAP with error handling
shap_vals <- tryCatch({
  set.seed(MODEL_PARAMS$seed)

  library(fastshap)
  explain(
    object = rf_model,
    X = X,
    pred_wrapper = pfun,
    nsim = MODEL_PARAMS$nsim_shap,
    adjust = TRUE
  )
}, error = function(e) {
  stop("SHAP computation failed:\n", e$message)
})

cat("  ✓ SHAP values computed: ", nrow(shap_vals), " × ", ncol(shap_vals), "\n")

# Verify SHAP matrix dimensions
if (nrow(shap_vals) != nrow(X)) {
  stop("SHAP matrix has wrong number of rows: ", nrow(shap_vals), " (expected ", nrow(X), ")")
}

if (ncol(shap_vals) != ncol(X)) {
  stop("SHAP matrix has wrong number of columns: ", ncol(shap_vals), " (expected ", ncol(X), ")")
}

# ── 7. COMPUTE MEAN |SHAP| IMPORTANCE ───────────────────────────────────────

cat("\n[6/6] Computing SHAP-based variable importance...\n")

shap_importance <- shap_vals %>%
  as.data.frame() %>%
  summarise(across(everything(), ~mean(abs(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "mean_abs_shap") %>%
  arrange(desc(mean_abs_shap)) %>%
  mutate(
    rank = row_number(),
    pct_contribution = mean_abs_shap / sum(mean_abs_shap) * 100
  )

cat("  ✓ SHAP importance computed\n")
cat("  Top 5 predictors:\n")
print(shap_importance %>% slice(1:5) %>%
      select(rank, variable, mean_abs_shap, pct_contribution))

# ── 8. EXPORT SHAP VALUES ──────────────────────────────────────────────────

cat("\nExporting SHAP matrices...\n")

# Create output dataframe with iso3 and year
shap_df <- as.data.frame(shap_vals) %>%
  bind_cols(
    iso3 = panel$iso3,
    year = panel$year
  ) %>%
  select(iso3, year, everything())

shap_file <- file.path(PATHS$out_tables, "shap_values_external_strict_R.csv")
write.csv(shap_df, shap_file, row.names = FALSE)
cat("✓ SHAP values exported: ", shap_file, "\n")

# Export importance table
importance_file <- file.path(PATHS$out_tables,
                            "shap_importance_external_strict_nsim200_R.csv")
write.csv(shap_importance, importance_file, row.names = FALSE)
cat("✓ SHAP importance exported: ", importance_file, "\n")

# ── 9. PRINT SUMMARY ────────────────────────────────────────────────────────

cat("\n", strrep("=", 80), "\n")
cat("SHAP IMPORTANCE SUMMARY (Top 15 Predictors)\n")
cat(strrep("=", 80), "\n\n")

top15 <- shap_importance %>% slice(1:15)
for (i in 1:nrow(top15)) {
  row <- top15[i, ]
  cat(sprintf("%2d. %-25s | mean|SHAP| = %8.5f | %%contrib = %6.2f%%\n",
              row$rank, row$variable, row$mean_abs_shap, row$pct_contribution))
}

cat("\n", strrep("=", 80), "\n\n")

# ── 10. CREATE FIGURES ──────────────────────────────────────────────────────

cat("\nGenerating publication-quality figures...\n\n")

# ── 10a. SHAP IMPORTANCE BAR PLOT (Top 15) ────────────────────────────────

cat("[10a] Creating SHAP importance bar plot (top 15)...\n")

top15_data <- shap_importance %>% slice(1:15) %>%
  mutate(variable = factor(variable, levels = rev(variable)))

p_importance <- ggplot(top15_data, aes(x = mean_abs_shap, y = variable)) +
  geom_col(aes(fill = mean_abs_shap), alpha = 0.85) +
  scale_fill_gradient(low = PALETTE$light, high = PALETTE$primary,
                      name = "Mean |SHAP|") +
  labs(
    title = "SHAP Importance: External Strict RF Model",
    subtitle = paste("n =", PANEL_SPEC$n_obs, "observations (22 countries × 13 years)"),
    x = "Mean Absolute SHAP Value",
    y = "Variable"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = PALETTE$neutral),
    legend.position = "right",
    panel.grid.major.x = element_line(color = "gray90"),
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 10)
  )

# Save as PDF and PNG
fig_importance_pdf <- file.path(PATHS$out_figs, "fig_shap_importance_external_strict_R.pdf")
fig_importance_png <- file.path(PATHS$out_figs, "fig_shap_importance_external_strict_R.png")

ggsave(fig_importance_pdf, p_importance, width = 8, height = 6, units = "in")
ggsave(fig_importance_png, p_importance, width = 8, height = 6, units = "in", dpi = 300)

cat("  ✓ Saved: ", fig_importance_pdf, "\n")
cat("  ✓ Saved: ", fig_importance_png, "\n")

# ── 10b. SHAP BEESWARM/SCATTER PLOT (Top 10) ───────────────────────────────

cat("[10b] Creating SHAP beeswarm plot (top 10 predictors)...\n")

top10_vars <- shap_importance %>% slice(1:10) %>% pull(variable)

# Create long-format data for plotting
shap_long <- shap_df %>%
  select(iso3, year, all_of(top10_vars)) %>%
  pivot_longer(-c(iso3, year), names_to = "variable", values_to = "shap_value")

# Add feature values for coloring
feature_values <- X %>%
  as.data.frame() %>%
  bind_cols(iso3 = panel$iso3, year = panel$year) %>%
  select(iso3, year, all_of(top10_vars)) %>%
  pivot_longer(-c(iso3, year), names_to = "variable", values_to = "feature_value")

# Combine
shap_plot_data <- shap_long %>%
  left_join(feature_values, by = c("iso3", "year", "variable")) %>%
  mutate(variable = factor(variable, levels = top10_vars))

# Create plot with jitter (using ggbeeswarm if available, else jitter)
if (has_ggbeeswarm) {
  p_beeswarm <- ggplot(shap_plot_data, aes(x = variable, y = shap_value, color = feature_value)) +
    ggbeeswarm::geom_beeswarm(size = 2, alpha = 0.6, cex = 2) +
    facet_wrap(~variable, scales = "free_x", ncol = 5) +
    scale_color_viridis_c(name = "Feature Value", option = "plasma") +
    labs(
      title = "SHAP Beeswarm: Top 10 Predictors",
      subtitle = "Each dot = one observation; color = feature value (blue=low, red=high)",
      x = "Variable",
      y = "SHAP Value"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = PALETTE$neutral),
      axis.text.x = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "right"
    )
} else {
  # Fallback to geom_jitter
  p_beeswarm <- ggplot(shap_plot_data, aes(x = variable, y = shap_value, color = feature_value)) +
    geom_jitter(size = 2, alpha = 0.6, width = 0.2) +
    facet_wrap(~variable, scales = "free_x", ncol = 5) +
    scale_color_viridis_c(name = "Feature Value", option = "plasma") +
    labs(
      title = "SHAP Scatter: Top 10 Predictors",
      subtitle = "Each dot = one observation; color = feature value (blue=low, red=high)",
      x = "Variable",
      y = "SHAP Value"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = PALETTE$neutral),
      axis.text.x = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "right"
    )
}

fig_beeswarm_pdf <- file.path(PATHS$out_figs, "fig_shap_beeswarm_external_strict_R.pdf")
fig_beeswarm_png <- file.path(PATHS$out_figs, "fig_shap_beeswarm_external_strict_R.png")

ggsave(fig_beeswarm_pdf, p_beeswarm, width = 10, height = 8, units = "in")
ggsave(fig_beeswarm_png, p_beeswarm, width = 10, height = 8, units = "in", dpi = 300)

cat("  ✓ Saved: ", fig_beeswarm_pdf, "\n")
cat("  ✓ Saved: ", fig_beeswarm_png, "\n")

# ── 10c. COUNTRY MEAN SHAP HEATMAP (Top 5) ────────────────────────────────

cat("[10c] Creating country mean SHAP heatmap (top 5 predictors)...\n")

top5_vars <- shap_importance %>% slice(1:5) %>% pull(variable)

# Compute mean SHAP per country for top 5 variables
country_shap_means <- shap_df %>%
  select(iso3, all_of(top5_vars)) %>%
  group_by(iso3) %>%
  summarise(across(all_of(top5_vars), ~mean(., na.rm = TRUE)))

# Convert to matrix for heatmap
country_shap_matrix <- country_shap_means %>%
  column_to_rownames("iso3") %>%
  as.matrix()

# Create heatmap with pheatmap
fig_heatmap_pdf <- file.path(PATHS$out_figs, "fig_shap_country_heatmap_R.pdf")
fig_heatmap_png <- file.path(PATHS$out_figs, "fig_shap_country_heatmap_R.png")

pdf(fig_heatmap_pdf, width = 10, height = 5)
pheatmap::pheatmap(
  country_shap_matrix,
  main = "Mean SHAP by Country (Top 5 Predictors)",
  color = viridis::viridis(256, option = "plasma"),
  scale = "none",
  display_numbers = TRUE,
  number_format = "%.3f",
  cluster_rows = TRUE,
  cluster_cols = FALSE,
  fontsize_number = 8
)
dev.off()

cat("  ✓ Saved: ", fig_heatmap_pdf, "\n")

# Save PNG version as well
png(fig_heatmap_png, width = 10*72, height = 5*72, res = 300)
pheatmap::pheatmap(
  country_shap_matrix,
  main = "Mean SHAP by Country (Top 5 Predictors)",
  color = viridis::viridis(256, option = "plasma"),
  scale = "none",
  display_numbers = TRUE,
  number_format = "%.3f",
  cluster_rows = TRUE,
  cluster_cols = FALSE,
  fontsize_number = 8
)
dev.off()

cat("  ✓ Saved: ", fig_heatmap_png, "\n")

# ── FINAL SUMMARY ───────────────────────────────────────────────────────────

cat("\n", strrep("=", 80), "\n")
cat("SCRIPT EXECUTION COMPLETED SUCCESSFULLY\n")
cat(strrep("=", 80), "\n\n")

cat("OUTPUTS GENERATED:\n\n")
cat("1. SHAP VALUES MATRIX:\n")
cat("   ", shap_file, "\n")
cat("   Dimensions: ", nrow(shap_df), " × ", ncol(shap_df), "\n\n")

cat("2. SHAP IMPORTANCE TABLE:\n")
cat("   ", importance_file, "\n")
cat("   Top 5 predictors:\n")
for (i in 1:min(5, nrow(shap_importance))) {
  row <- shap_importance[i, ]
  cat(sprintf("     %d. %s (%.5f, %.2f%%)\n",
              row$rank, row$variable, row$mean_abs_shap, row$pct_contribution))
}

cat("\n3. PUBLICATION FIGURES:\n")
cat("   [PDF]", fig_importance_pdf, "\n")
cat("   [PNG]", fig_importance_png, "\n")
cat("   [PDF]", fig_beeswarm_pdf, "\n")
cat("   [PNG]", fig_beeswarm_png, "\n")
cat("   [PDF]", fig_heatmap_pdf, "\n")
cat("   [PNG]", fig_heatmap_png, "\n\n")

cat("VALIDATION CHECKS:\n")
cat("   ✓ No forbidden variables in SHAP analysis\n")
cat("   ✓ SHAP matrix complete: ", nrow(shap_vals), " observations\n")
cat("   ✓ All features accounted for: ", ncol(shap_vals), " variables\n")
cat("   ✓ nsim = ", MODEL_PARAMS$nsim_shap, " (publication quality)\n")
cat("   ✓ Random seed = ", MODEL_PARAMS$seed, " (reproducible)\n\n")

cat("Ready for manuscript preparation.\n")
cat(strrep("=", 80), "\n\n")
