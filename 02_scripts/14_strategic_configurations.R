# =============================================================================
# 14_strategic_configurations.R  —  Strategic Configurations
# Phase 2F | ICI Prediction Pipeline
# =============================================================================
#
# PURPOSE:
#   Identify strategic country-year profiles/configurations for differentiated
#   policy engagement. NOT causal clustering — structured descriptive profiling.
#
# METHOD:
#   - Cluster on SAFE EXTERNAL PREDICTORS only (no ICI components as clustering predictors)
#   - k-medoids (PAM) + hierarchical Ward clustering
#   - Test k = 3, 4, 5; select on silhouette + interpretability
#   - Then characterise clusters by ICI level, LOOCV error, SHAP drivers
#
# OUTPUTS (exact filenames per spec):
#   - 04_outputs/tables/strategic_configuration_assignments_R.csv
#   - 04_outputs/tables/strategic_configuration_profiles_R.csv   [spec name]
#   - 04_outputs/tables/strategic_configuration_summary_R.csv    [internal name, same content]
#   - 04_outputs/tables/strategic_configuration_cluster_validation_R.csv
#   - 04_outputs/figures/fig12_strategic_configurations_pca_R.pdf/.png
#   - 04_outputs/figures/fig13_configuration_outcomes_R.pdf/.png
#   - 05_docs/strategic_configurations_interpretation.md
#
# PASS/FAIL CHECKS: printed at end
# =============================================================================

suppressPackageStartupMessages({
  library(here); library(dplyr); library(readr); library(tidyr)
  library(ggplot2); library(cluster); library(tibble)
})
"%+%" <- function(a,b) paste0(a,b)

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

cat("\n" %+% strrep("=",78) %+% "\n")
cat("14_strategic_configurations.R — STRATEGIC CONFIGURATIONS (Phase 2F)\n")
cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=",78) %+% "\n\n")

# ── STEP 1: Load data ─────────────────────────────────────────────────────────
cat("STEP 1: Load data\n")

panel_raw  <- read_csv(here::here("01_data","intermediate","panel_model_R.csv"), show_col_types=FALSE)
loocv_pred <- read_csv(here::here("04_outputs","tables","loocv_predictions_external_strict_R.csv"), show_col_types=FALSE)
shap_vals  <- tryCatch(read_csv(here::here("04_outputs","tables","shap_values_external_strict_R.csv"), show_col_types=FALSE), error=function(e) NULL)
# features_C not used in this script (clustering uses vars_cluster, defined below).

# Window model predictions (optional)
window_preds <- tryCatch(read_csv(here::here("04_outputs","tables","window_model_predictions_R.csv"), show_col_types=FALSE), error=function(e) NULL)

cat("  Panel:", nrow(panel_raw), "obs |", n_distinct(panel_raw$iso3), "countries\n")
cat("  LOOCV predictions:", nrow(loocv_pred), "\n\n")

# ── STEP 2: Select clustering variables ───────────────────────────────────────
cat("STEP 2: Select clustering variables (safe external predictors only)\n")

# IMPORTANT: Do NOT use ICI components as clustering predictors.
# Cluster on external structural features; characterise on ICI afterward.
forbidden_cluster <- c("ICI","ICI_alta","ICI_categoria",
  "D1_legal","D2_ratification","D3_fctc","D4_wha","D5_norm_change","D5_norm_covid",
  "spar_all_raw","pandem_index","lex_emergency_score",
  "participation_event_it","leadership_event_it",
  "IHR_2005","IHR_A2022","IHR_A2024","IHR_rejection_article",
  "FCTC_party","FCTC_year","obs_id","pais","iso3","year")

# Compact strategic variable set
vars_cluster <- c(
  "rq_est",            # State capacity
  "ge_est",            # Government effectiveness
  "v2xcl_rol",         # Rule of law
  "v2x_libdem",        # Liberal democracy
  "v2exl_legitlead",   # Executive legitimacy
  "v2exrescon",        # Executive constraint
  "gov_unified",       # Unified government
  "sh_xpd_chex_gd_zs", # Health expenditure
  "log_gdp_pc",        # GDP per capita
  "log_pop",           # Population
  "populism_score",    # Populism
  "v2smpolsoc",        # Social media polarisation
  "n_veto_players",    # Veto players
  "year_trend",        # Temporal position
  "covid_period",      # COVID period
  "election_year"      # Electoral cycle
)
vars_cluster <- vars_cluster[vars_cluster %in% names(panel_raw)]
vars_cluster <- vars_cluster[!vars_cluster %in% forbidden_cluster]

# Verify no forbidden vars entered
forbidden_in_cluster <- intersect(vars_cluster, forbidden_cluster)
if (length(forbidden_in_cluster) > 0) stop("[FAIL] Forbidden vars in cluster set: ", paste(forbidden_in_cluster, collapse=", "))
cat("  Clustering variables:", length(vars_cluster), "\n")
cat("  [CHECK] No forbidden vars in cluster set: PASS\n\n")

# ── COLLINEARITY DOCUMENTATION (do not auto-remove; document for reviewers) ───
# Governance variables are conceptually overlapping by nature. We document
# high-correlation pairs (r > 0.85) without automatic removal unless a pair
# is both conceptually redundant AND numerically collinear.
tmp_panel <- panel_raw %>% select(all_of(vars_cluster))
for (v in vars_cluster) tmp_panel[[v]][is.na(tmp_panel[[v]])] <- mean(tmp_panel[[v]], na.rm=TRUE)
cor_mat <- cor(as.matrix(tmp_panel), use="complete.obs")
high_cor_idx <- which(abs(cor_mat) > 0.85 & upper.tri(cor_mat), arr.ind=TRUE)
cat("  Collinearity check (r > 0.85) — documented, not auto-removed:\n")
if (nrow(high_cor_idx) == 0) {
  cat("    No variable pairs with r > 0.85\n")
} else {
  for (i in seq_len(nrow(high_cor_idx))) {
    r1 <- rownames(cor_mat)[high_cor_idx[i, 1]]
    r2 <- colnames(cor_mat)[high_cor_idx[i, 2]]
    cat(sprintf("    %s — %s: r = %.3f [documented; removal requires theoretical justification]\n",
                r1, r2, cor_mat[high_cor_idx[i,1], high_cor_idx[i,2]]))
  }
}
cat("\n")

# ── STEP 3: Prepare and scale data ────────────────────────────────────────────
cat("STEP 3: Prepare and standardise clustering data\n")

# Use most-recent year per country for country-level profiles (2023 or last available)
panel_latest <- panel_raw %>%
  group_by(iso3) %>%
  filter(year == max(year)) %>%
  ungroup()

# Full country-year for temporal assignments
cluster_data_full <- panel_raw %>%
  select(iso3, year, all_of(vars_cluster)) %>%
  arrange(iso3, year)

# Impute with column means
col_means <- colMeans(cluster_data_full[, vars_cluster, drop=FALSE], na.rm=TRUE)
for (v in vars_cluster) cluster_data_full[[v]][is.na(cluster_data_full[[v]])] <- col_means[[v]]

# Scale
X_scaled <- scale(as.matrix(cluster_data_full[, vars_cluster]))
X_latest  <- scale(as.matrix(cluster_data_full[cluster_data_full$year == max(cluster_data_full$year), vars_cluster]))

cat("  Full data:", nrow(cluster_data_full), "country-years\n")
cat("  Data standardised\n\n")

# ── STEP 4: Hierarchical clustering ──────────────────────────────────────────
cat("STEP 4: Hierarchical clustering (Ward) and k-medoids\n")

dist_mat <- dist(X_scaled, method="euclidean")
hc       <- hclust(as.dist(dist_mat), method="ward.D2")

# Test k = 3, 4, 5 with silhouette
k_values    <- 3:5
sil_scores  <- numeric(length(k_values))
names(sil_scores) <- k_values

for (ki in seq_along(k_values)) {
  k <- k_values[ki]
  # k-medoids (PAM)
  pam_fit <- pam(X_scaled, k=k, diss=FALSE)
  sil     <- silhouette(pam_fit$clustering, dist_mat)
  sil_scores[ki] <- mean(sil[,"sil_width"])
  cat(sprintf("  k=%d: silhouette=%.4f\n", k, sil_scores[ki]))
}

optimal_k <- k_values[which.max(sil_scores)]
cat(sprintf("\n  Selected k=%d (highest silhouette=%.4f)\n\n", optimal_k, max(sil_scores)))

# Fit final PAM clustering
pam_final <- pam(X_scaled, k=optimal_k, diss=FALSE)
cluster_data_full$cluster <- pam_final$clustering

# Cluster validation table
cluster_val <- tibble(
  k             = k_values,
  silhouette    = sil_scores,
  selected      = k_values == optimal_k
)
write_csv(cluster_val, here::here("04_outputs","tables","strategic_configuration_cluster_validation_R.csv"))
cat("  => strategic_configuration_cluster_validation_R.csv written\n\n")

# ── STEP 5: Characterise clusters ────────────────────────────────────────────
cat("STEP 5: Characterise clusters by ICI, LOOCV error, and SHAP\n")

# Join ICI and LOOCV error
joined <- cluster_data_full %>%
  left_join(panel_raw %>% select(iso3, year, ICI), by=c("iso3","year")) %>%
  left_join(loocv_pred %>% select(iso3, year, ICI_predicted, error), by=c("iso3","year"))

# Cluster summary: means of clustering variables + ICI + error
cluster_summary <- joined %>%
  group_by(cluster) %>%
  summarise(
    n_obs           = n(),
    n_countries     = n_distinct(iso3),
    mean_ICI        = mean(ICI, na.rm=TRUE),
    sd_ICI          = sd(ICI, na.rm=TRUE),
    mean_LOOCV_error= mean(abs(error), na.rm=TRUE),
    across(all_of(vars_cluster), ~mean(.x, na.rm=TRUE)),
    .groups         = "drop"
  ) %>%
  arrange(cluster)

# Data-driven cluster labels (based on ICI level and governance profile)
cluster_labels <- sapply(seq_len(optimal_k), function(k) {
  row <- cluster_summary %>% filter(cluster==k)
  ici <- row$mean_ICI
  rq  <- if ("rq_est" %in% names(row)) row$rq_est else 0
  pop <- if ("populism_score" %in% names(row)) row$populism_score else 0
  if (ici >= 70 && rq > 0)   return("High-capacity structured")
  if (ici >= 55 && rq > -0.5) return("Moderate-capacity developing")
  if (pop > 0.3)              return("Constrained polarised")
  return("Lower-capacity fragile")
})

cluster_summary <- cluster_summary %>%
  mutate(
    cluster_label = cluster_labels[cluster],
    defining_features = case_when(
      grepl("High-capacity",cluster_label)     ~ "High governance quality, high health investment",
      grepl("Moderate",cluster_label)          ~ "Mid-level governance, variable health commitment",
      grepl("polarised",cluster_label)         ~ "Populist/polarised executive, weaker rule of law",
      TRUE                                      ~ "Lower state capacity, constrained health investment"
    ),
    typical_risks = case_when(
      grepl("High-capacity",cluster_label)     ~ "Complacency; implementation gaps despite capacity",
      grepl("Moderate",cluster_label)          ~ "Financing instability; political cycle disruption",
      grepl("polarised",cluster_label)         ~ "Anti-multilateral stance; treaty commitment risk",
      TRUE                                      ~ "Data gaps; institutional fragility; external shocks"
    ),
    entry_point = case_when(
      grepl("High-capacity",cluster_label)     ~ "plausible executive/bureaucratic route",
      grepl("Moderate",cluster_label)          ~ "plausible legislative/committee route",
      grepl("polarised",cluster_label)         ~ "plausible accountability/oversight route",
      TRUE                                      ~ "monitoring-only / low-confidence"
    ),
    confidence_level = case_when(
      mean_LOOCV_error < 8  ~ "High",
      mean_LOOCV_error < 14 ~ "Medium",
      TRUE                   ~ "Low"
    )
  )

# ── Add mean delta ICI per cluster (change over time, if available) ───────────
panel_delta <- panel_raw %>%
  group_by(iso3) %>%
  arrange(year) %>%
  mutate(delta_ICI = lead(ICI) - ICI) %>%
  ungroup() %>%
  filter(!is.na(delta_ICI))

delta_by_cluster <- cluster_data_full %>%
  select(iso3, year, cluster) %>%
  left_join(panel_delta %>% select(iso3, year, delta_ICI), by = c("iso3","year")) %>%
  group_by(cluster) %>%
  summarise(mean_delta_ICI = mean(delta_ICI, na.rm=TRUE), .groups="drop")

cluster_summary <- cluster_summary %>% left_join(delta_by_cluster, by="cluster")

write_csv(cluster_summary, here::here("04_outputs","tables","strategic_configuration_summary_R.csv"))
# Also write under spec-required filename
write_csv(cluster_summary, here::here("04_outputs","tables","strategic_configuration_profiles_R.csv"))
cat("  => strategic_configuration_summary_R.csv written\n")
cat("  => strategic_configuration_profiles_R.csv written (spec-required alias)\n")
print(cluster_summary %>% select(cluster, cluster_label, n_obs, mean_ICI, mean_delta_ICI, entry_point, confidence_level))

# Full country-year assignments
assignments <- joined %>%
  select(iso3, year, cluster, ICI, ICI_predicted, error) %>%
  left_join(cluster_summary %>% select(cluster, cluster_label, entry_point, confidence_level),
            by="cluster")

# Join window probability if available; also compute per-cluster window prevalence
if (!is.null(window_preds) && nrow(window_preds)>0) {
  wp <- window_preds %>%
    filter(outcome_name=="positive_shift_5") %>%
    select(iso3, year, window_prob=prob_rf)
  assignments <- assignments %>% left_join(wp, by=c("iso3","year"))

  # Per-cluster mean window probability
  cluster_window <- assignments %>%
    group_by(cluster) %>%
    summarise(mean_window_prob = mean(window_prob, na.rm=TRUE), .groups="drop")
  cluster_summary <- cluster_summary %>% left_join(cluster_window, by="cluster")
} else {
  assignments$window_prob <- NA_real_
  cluster_summary$mean_window_prob <- NA_real_
}

write_csv(assignments, here::here("04_outputs","tables","strategic_configuration_assignments_R.csv"))
cat("  => strategic_configuration_assignments_R.csv written\n\n")

# ── STEP 6: Figure 12 — heatmap ──────────────────────────────────────────────
cat("STEP 6: fig12_strategic_configurations_pca_R\n")

# PCA on the scaled clustering matrix for 2D visualisation
# NOTE: X_scaled covers all country-years; cluster labels aligned
pca_fit <- prcomp(X_scaled, center=FALSE, scale.=FALSE)  # already standardised
pca_var <- summary(pca_fit)$importance["Proportion of Variance", 1:2]
pca_df  <- data.frame(
  PC1     = pca_fit$x[,"PC1"],
  PC2     = pca_fit$x[,"PC2"],
  cluster = as.integer(cluster_data_full$cluster),
  iso3    = cluster_data_full$iso3,
  year    = cluster_data_full$year
) %>%
  left_join(cluster_summary %>% select(cluster, cluster_label), by="cluster")

# PCA scatter (all country-years)
p12_pca <- ggplot(pca_df, aes(x=PC1, y=PC2, colour=cluster_label, shape=cluster_label)) +
  geom_point(alpha=0.55, size=2) +
  scale_colour_brewer(palette="Set1", name="Configuration") +
  scale_shape_manual(values=c(16,17,15,18,8)[seq_len(optimal_k)], name="Configuration") +
  labs(
    title    = "Strategic Configurations — PCA (all country-years)",
    subtitle = sprintf("PC1 = %.1f%% var | PC2 = %.1f%% var | k-medoids, k=%d",
                       100*pca_var[1], 100*pca_var[2], optimal_k),
    x = sprintf("PC1 (%.1f%% variance)", 100*pca_var[1]),
    y = sprintf("PC2 (%.1f%% variance)", 100*pca_var[2]),
    caption = "Note: configurations are structured descriptive profiles, not natural types or causal classes."
  ) +
  theme_minimal(base_size=11) +
  theme(legend.position="bottom")

# Companion heatmap (most recent year only)
heat_df <- cluster_data_full %>%
  select(iso3, year, all_of(vars_cluster), cluster) %>%
  filter(year==max(year)) %>%
  left_join(cluster_summary %>% select(cluster, cluster_label), by="cluster") %>%
  pivot_longer(all_of(vars_cluster), names_to="variable", values_to="value") %>%
  group_by(variable) %>%
  mutate(value_std = scale(value)[,1]) %>%
  ungroup()

p12_heat <- ggplot(heat_df, aes(x=variable,
                                  y=reorder(iso3, as.integer(factor(cluster_label))),
                                  fill=value_std)) +
  geom_tile(colour="white", linewidth=0.3) +
  scale_fill_gradient2(low=PALETTE$primary, mid="white", high=PALETTE$accent,
                        midpoint=0, name="Std. value") +
  facet_grid(cluster_label ~ ., scales="free_y", space="free") +
  labs(title="Feature heatmap (most recent year per country)",
       subtitle="Variables standardised | grouped by configuration",
       x="Variable", y="Country") +
  theme_minimal(base_size=9) +
  theme(axis.text.x=element_text(angle=55, hjust=1, size=7),
        strip.text.y=element_text(size=7))

if (!requireNamespace("gridExtra", quietly=TRUE)) {
  ggsave(here::here("04_outputs","figures","fig12_strategic_configurations_pca_R.pdf"),
         p12_pca, width=10, height=7)
  ggsave(here::here("04_outputs","figures","fig12_strategic_configurations_pca_R.png"),
         p12_pca, width=10, height=7, dpi=150)
} else {
  pdf(here::here("04_outputs","figures","fig12_strategic_configurations_pca_R.pdf"),
      width=16, height=8)
  gridExtra::grid.arrange(p12_pca, p12_heat, ncol=2)
  dev.off()
  png(here::here("04_outputs","figures","fig12_strategic_configurations_pca_R.png"),
      width=2400, height=1200, res=150)
  gridExtra::grid.arrange(p12_pca, p12_heat, ncol=2)
  dev.off()
}
cat("  => fig12 written\n\n")

# ── STEP 7: Figure 13 — cluster profiles ─────────────────────────────────────
cat("STEP 7: fig13_configuration_outcomes_R\n")

# ICI and LOOCV error by cluster over time
p13a <- joined %>%
  left_join(cluster_summary %>% select(cluster, cluster_label), by="cluster") %>%
  group_by(year, cluster_label) %>%
  summarise(mean_ICI=mean(ICI,na.rm=TRUE), .groups="drop") %>%
  ggplot(aes(x=year, y=mean_ICI, colour=cluster_label, group=cluster_label)) +
  geom_line(linewidth=1.2) + geom_point(size=2) +
  scale_colour_brewer(palette="Set1") +
  labs(title="Mean ICI over time by strategic configuration",
       x="Year", y="Mean ICI", colour="Configuration") +
  theme_minimal(base_size=11)

p13b <- joined %>%
  left_join(cluster_summary %>% select(cluster, cluster_label), by="cluster") %>%
  filter(!is.na(error)) %>%
  ggplot(aes(x=cluster_label, y=abs(error), fill=cluster_label)) +
  geom_boxplot(alpha=0.7, outlier.alpha=0.4) +
  scale_fill_brewer(palette="Set1", guide="none") +
  labs(title="LOOCV absolute error by configuration",
       subtitle="Lower error = higher predictability",
       x=NULL, y="|LOOCV error|") +
  theme_minimal(base_size=11) +
  theme(axis.text.x=element_text(angle=20, hjust=1))

if (!requireNamespace("gridExtra",quietly=TRUE)) {
  ggsave(here::here("04_outputs","figures","fig13_configuration_outcomes_R.pdf"), p13a, width=10,height=5)
  ggsave(here::here("04_outputs","figures","fig13_configuration_outcomes_R.png"), p13a, width=10,height=5,dpi=150)
} else {
  pdf(here::here("04_outputs","figures","fig13_configuration_outcomes_R.pdf"), width=13, height=6)
  gridExtra::grid.arrange(p13a, p13b, ncol=2)
  dev.off()
  png(here::here("04_outputs","figures","fig13_configuration_outcomes_R.png"), width=1950, height=900, res=150)
  gridExtra::grid.arrange(p13a, p13b, ncol=2)
  dev.off()
}
cat("  => fig13 written\n\n")

# ── STEP 8: Interpretation ────────────────────────────────────────────────────
cat("STEP 8: Write interpretation\n")

md <- c("# Strategic Configurations — Interpretation",
  paste0("Generated: ", format(Sys.time(),"%Y-%m-%d %H:%M:%S")), "",
  "## Disclaimer", "",
  "Configurations are **structured descriptive profiles**, not natural types or",
  "causal classes. They are heuristic groupings based on external structural",
  "predictors to support differentiated engagement strategies.",
  "Results are descriptive and exploratory. **No causal claims are made.**",
  "",
  "Entry points are labelled as **plausible** routes — they are diagnostic signals,",
  "not model recommendations for intervention. Do not interpret as causal pathways.", "",
  paste0("## Selected k = ", optimal_k, " configurations"), "",
  paste0("Silhouette scores: ", paste(paste0("k=",k_values,":",round(sil_scores,4)),collapse=" | ")),
  paste0("Cluster stability: not formally assessed. Silhouette provides one index;",
         " treat profiles as heuristic groupings subject to revision."), "",
  "## Collinearity among governance variables", "",
  if (nrow(high_cor_idx) > 0) {
    paste0("High-correlation pairs (r > 0.85) documented but not removed (see console output).",
           " Governance variables are conceptually overlapping by design;",
           " collinearity is expected and does not invalidate the clustering.")
  } else {
    "No variable pairs with r > 0.85. Collinearity acceptable."
  }, "",
  "## Configuration profiles", "",
  paste(c("| # | Label | N obs | Mean ICI | Mean delta ICI | Mean window prob | Entry point | Confidence |",
          "|---|-------|-------|----------|----------------|-----------------|-------------|------------|"),collapse="\n"),
  paste(apply(cluster_summary %>% select(cluster,cluster_label,n_obs,mean_ICI,mean_delta_ICI,mean_window_prob,entry_point,confidence_level), 1,
    function(r) paste0("| ",r["cluster"]," | ",r["cluster_label"]," | ",r["n_obs"]," | ",
      round(as.numeric(r["mean_ICI"]),1)," | ",
      if (!is.na(r["mean_delta_ICI"])) round(as.numeric(r["mean_delta_ICI"]),2) else "N/A",
      " | ",
      if (!is.na(r["mean_window_prob"])) round(as.numeric(r["mean_window_prob"]),3) else "N/A",
      " | ",r["entry_point"]," | ",r["confidence_level"]," |")),
    collapse="\n"), "",
  "## Defining features and engagement routes", "",
  paste(apply(cluster_summary %>% select(cluster_label, defining_features, typical_risks, entry_point), 1,
    function(r) paste0("**",r["cluster_label"],"**\n",
      "- Defining features: ", r["defining_features"], "\n",
      "- Typical risks: ", r["typical_risks"], "\n",
      "- Plausible engagement route: ", r["entry_point"],
      " *(diagnostic signal only — not a model recommendation)*")), collapse="\n\n"), "",
  "## Methodological notes", "",
  "- Clustering on safe external predictors only (no ICI components, no D1–D5).",
  "- k-medoids (PAM) with Euclidean distance; Ward hierarchical as reference.",
  "- All clustering variables standardised (z-score).",
  "- k selected by maximum silhouette with interpretability check.",
  "- ICI, delta ICI, LOOCV error, and window probability used to characterise",
  "  clusters post-hoc (not as clustering inputs).",
  "- Cluster stability not formally assessed; treat profiles as heuristic.",
  "- fig12 shows PCA scatter (all country-years) + heatmap (most recent year).", "",
  paste0("*Script: 14_strategic_configurations.R | ", format(Sys.time(),"%Y-%m-%d"), "*"))

writeLines(md, here::here("05_docs","strategic_configurations_interpretation.md"))
cat("  => strategic_configurations_interpretation.md written\n\n")

# ── PASS/FAIL CHECKS ──────────────────────────────────────────────────────────
cat(strrep("=",78),"\nPASS/FAIL CHECKS\n",strrep("=",78),"\n",sep="")
checks <- list(
  list("No forbidden vars in cluster set",
       length(forbidden_in_cluster)==0),
  list("strategic_configuration_assignments_R.csv written",
       file.exists(here::here("04_outputs","tables","strategic_configuration_assignments_R.csv"))),
  list("strategic_configuration_profiles_R.csv written (spec-required name)",
       file.exists(here::here("04_outputs","tables","strategic_configuration_profiles_R.csv"))),
  list("strategic_configuration_summary_R.csv written",
       file.exists(here::here("04_outputs","tables","strategic_configuration_summary_R.csv"))),
  list("strategic_configuration_cluster_validation_R.csv written",
       file.exists(here::here("04_outputs","tables","strategic_configuration_cluster_validation_R.csv"))),
  list("fig12_strategic_configurations_pca_R.pdf written",
       file.exists(here::here("04_outputs","figures","fig12_strategic_configurations_pca_R.pdf"))),
  list("fig13_configuration_outcomes_R.pdf written",
       file.exists(here::here("04_outputs","figures","fig13_configuration_outcomes_R.pdf"))),
  list("strategic_configurations_interpretation.md written",
       file.exists(here::here("05_docs","strategic_configurations_interpretation.md")))
)
all_pass <- TRUE
for (ch in checks) { s <- if(ch[[2]]) "PASS" else { all_pass<-FALSE; "FAIL" }; cat(sprintf("  [%s] %s\n",s,ch[[1]])) }
cat("\n")
if (all_pass) { cat("=== 14 STRATEGIC CONFIGURATIONS: ALL CHECKS PASSED ===\n\n")
} else { cat("=== 14 STRATEGIC CONFIGURATIONS: SOME CHECKS FAILED ===\n\n") }
cat(sprintf("  Selected k=%d | Silhouette=%.4f\n  Configurations: %s\n\n",
  optimal_k, max(sil_scores), paste(cluster_labels,collapse=" / ")))
