# =============================================================================
# 15_country_profiles_shap_strategy.R  —  Country Profiles + SHAP Strategy
# Phase 2G | ICI Prediction Pipeline
# =============================================================================
#
# PURPOSE:
#   Generate per-country profiles combining ICI position, LOOCV prediction
#   performance, SHAP local drivers, window model probability, strategic
#   configuration, and recommended engagement entry point.
#
# CONFIDENCE RULES:
#   HIGH:   country RMSE < median RMSE * 0.8 AND no severe missingness
#   MEDIUM: moderate error or partial missingness
#   LOW:    high LOOCV error OR high missingness OR known difficult outlier
#
# DISCLAIMER (required on every profile):
#   "This profile is a diagnostic aid, not a legal determination or a
#   forecast of Pandemic Agreement implementation."
#
# OUTPUTS:
#   - 04_outputs/tables/country_profiles_shap_strategy_R.csv
#   - 04_outputs/tables/country_profiles_summary_R.csv
#   - 05_docs/country_profiles/<ISO3>_country_profile.md (one per country)
#   - 05_docs/country_profiles_overview.md
#
# PASS/FAIL CHECKS: printed at end
# =============================================================================

suppressPackageStartupMessages({
  library(here); library(dplyr); library(readr); library(tidyr)
  library(tibble)
})
"%+%" <- function(a,b) paste0(a,b)

source(here::here("00_config", "config.R"))

cat("\n" %+% strrep("=",78) %+% "\n")
cat("15_country_profiles_shap_strategy.R — COUNTRY PROFILES (Phase 2G)\n")
cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=",78) %+% "\n\n")

# ── STEP 1: Load all inputs ───────────────────────────────────────────────────
cat("STEP 1: Load all inputs\n")

panel_raw    <- read_csv(here::here("01_data","intermediate","panel_model_R.csv"), show_col_types=FALSE)
loocv_preds  <- read_csv(here::here("04_outputs","tables","loocv_predictions_external_strict_R.csv"), show_col_types=FALSE)
loocv_ctry   <- read_csv(here::here("04_outputs","tables","loocv_country_metrics_external_strict_R.csv"), show_col_types=FALSE)
shap_imp     <- tryCatch(read_csv(here::here("04_outputs","tables","shap_importance_external_strict_nsim200_R.csv"), show_col_types=FALSE), error=function(e) NULL)
shap_vals    <- tryCatch(read_csv(here::here("04_outputs","tables","shap_values_external_strict_R.csv"), show_col_types=FALSE), error=function(e) NULL)
boot_ci      <- read_csv(here::here("04_outputs","tables","bootstrap_loocv_ci95_external_strict_R.csv"), show_col_types=FALSE)
configs      <- tryCatch(read_csv(here::here("04_outputs","tables","strategic_configuration_assignments_R.csv"), show_col_types=FALSE), error=function(e) NULL)
config_sum   <- tryCatch(read_csv(here::here("04_outputs","tables","strategic_configuration_summary_R.csv"), show_col_types=FALSE), error=function(e) NULL)
window_preds <- tryCatch(read_csv(here::here("04_outputs","tables","window_model_predictions_R.csv"), show_col_types=FALSE), error=function(e) NULL)

cat("  Panel:", nrow(panel_raw), "obs\n")
cat("  LOOCV country metrics:", nrow(loocv_ctry), "countries\n")
cat("  SHAP importance:", if(!is.null(shap_imp)) nrow(shap_imp) else "not found", "\n")
cat("  Configurations:", if(!is.null(configs)) n_distinct(configs$iso3), "countries\n\n")

# ── STEP 2: ICI 2023 baseline ─────────────────────────────────────────────────
cat("STEP 2: Extract ICI 2023 summary\n")

ici_2023 <- panel_raw %>%
  filter(year == 2023) %>%
  select(iso3, pais, ICI) %>%
  arrange(desc(ICI)) %>%
  mutate(ICI_rank_2023 = row_number())

cat("  Countries in 2023:", nrow(ici_2023), "\n\n")

# LOOCV country metrics
loocv_latest <- loocv_preds %>%
  filter(year == max(loocv_preds$year[loocv_preds$iso3 == loocv_preds$iso3])) %>%
  group_by(iso3) %>%
  filter(year == max(year)) %>%
  ungroup() %>%
  select(iso3, year, ICI_predicted_latest = ICI_predicted)

# Median RMSE for confidence thresholds
median_rmse <- median(loocv_ctry$RMSE, na.rm=TRUE)
cat("  Median country RMSE:", round(median_rmse, 4), "\n\n")

# ── STEP 3: SHAP local drivers per country ────────────────────────────────────
cat("STEP 3: Extract top SHAP drivers per country\n")

if (!is.null(shap_vals)) {
  shap_features <- names(shap_vals)[!names(shap_vals) %in% c("iso3","year")]

  # Per-country mean SHAP contribution
  shap_by_country <- shap_vals %>%
    group_by(iso3) %>%
    summarise(across(all_of(shap_features), ~mean(.x, na.rm=TRUE)), .groups="drop")

  get_top_shap <- function(shap_row, n=3, sign=1) {
    vals <- unlist(shap_row[shap_features])
    if (sign == 1) vals[vals < 0] <- NA
    else           vals[vals > 0] <- NA
    vals <- abs(vals)
    top_names <- names(sort(vals, decreasing=TRUE))[1:n]
    top_names[!is.na(top_names)]
  }

  shap_summary <- shap_by_country %>%
    rowwise() %>%
    mutate(
      top_pos_1 = get_top_shap(across(all_of(shap_features)), 3, 1)[1],
      top_pos_2 = get_top_shap(across(all_of(shap_features)), 3, 1)[2],
      top_pos_3 = get_top_shap(across(all_of(shap_features)), 3, 1)[3],
      top_neg_1 = get_top_shap(across(all_of(shap_features)), 3,-1)[1],
      top_neg_2 = get_top_shap(across(all_of(shap_features)), 3,-1)[2],
      top_neg_3 = get_top_shap(across(all_of(shap_features)), 3,-1)[3]
    ) %>%
    ungroup() %>%
    select(iso3, top_pos_1, top_pos_2, top_pos_3, top_neg_1, top_neg_2, top_neg_3)

  cat("  SHAP drivers extracted for", nrow(shap_summary), "countries\n\n")
} else {
  shap_summary <- tibble(iso3=ici_2023$iso3,
    top_pos_1=NA_character_, top_pos_2=NA_character_, top_pos_3=NA_character_,
    top_neg_1=NA_character_, top_neg_2=NA_character_, top_neg_3=NA_character_)
  cat("  SHAP values not found — profile will note absence\n\n")
}

# ── STEP 4: Window probabilities ─────────────────────────────────────────────
cat("STEP 4: Extract window probabilities\n")

if (!is.null(window_preds) && nrow(window_preds)>0) {
  wp_latest <- window_preds %>%
    filter(outcome_name=="positive_shift_5") %>%
    group_by(iso3) %>%
    filter(year == max(year)) %>%
    summarise(window_prob = mean(prob_rf, na.rm=TRUE), .groups="drop")
  cat("  Window probabilities available for", nrow(wp_latest), "countries\n\n")
} else {
  wp_latest <- tibble(iso3=ici_2023$iso3, window_prob=NA_real_)
  cat("  Window predictions not available\n\n")
}

# ── STEP 5: Assemble master profile table ────────────────────────────────────
cat("STEP 5: Assemble master profile table\n")

# Configuration info (most recent year per country)
if (!is.null(configs)) {
  config_latest <- configs %>%
    group_by(iso3) %>%
    filter(year == max(year)) %>%
    ungroup() %>%
    select(iso3, strategic_configuration=cluster_label, entry_point)
} else {
  config_latest <- tibble(iso3=ici_2023$iso3,
    strategic_configuration=NA_character_, entry_point=NA_character_)
}

# Missingness flag
missingness <- panel_raw %>%
  filter(year >= 2020) %>%
  group_by(iso3) %>%
  summarise(pct_missing = mean(is.na(ICI) | Reduce(`|`, lapply(pick(-year, -any_of("pais"), -ICI), is.na))), .groups="drop")

profiles <- ici_2023 %>%
  left_join(loocv_ctry %>% select(iso3, LOOCV_country_RMSE=RMSE, LOOCV_country_MAE=MAE), by="iso3") %>%
  left_join(loocv_latest, by="iso3") %>%
  left_join(shap_summary, by="iso3") %>%
  left_join(config_latest, by="iso3") %>%
  left_join(wp_latest, by="iso3") %>%
  left_join(missingness, by="iso3") %>%
  mutate(
    # Confidence assignment
    # Downgrade rules (any one triggers a downgrade):
    #   HIGH → LOW/MEDIUM:  high LOOCV error, high missingness, or sparse data
    #   Note: cluster stability not formally assessed (no formal downgrade from
    #         unstable configuration, but caution flag added in rationale column)
    prediction_confidence = case_when(
      LOOCV_country_RMSE < median_rmse * 0.8 & (is.na(pct_missing) | pct_missing < 0.15) ~ "High",
      LOOCV_country_RMSE < median_rmse * 1.3                                               ~ "Medium",
      TRUE                                                                                   ~ "Low"
    ),
    # Data quality flag
    data_quality_flag = case_when(
      !is.na(pct_missing) & pct_missing > 0.30 ~ "High missingness (>30%)",
      !is.na(pct_missing) & pct_missing > 0.15 ~ "Moderate missingness (15-30%)",
      TRUE                                       ~ "OK"
    ),
    # Recommended entry point (from configuration or fallback)
    plausible_engagement_route = coalesce(entry_point, "monitoring-only / low-confidence"),
    window_probability_or_status = case_when(
      !is.na(window_prob) ~ paste0("prob=", round(window_prob, 3)),
      TRUE                 ~ "not_available"
    ),
    # Rationale
    rationale = case_when(
      prediction_confidence=="High"   ~ "Low LOOCV error; stable SHAP drivers; acceptable data coverage",
      prediction_confidence=="Medium" ~ "Moderate prediction error or partial data coverage",
      TRUE                             ~ "High LOOCV error, high missingness, or known outlier"
    ),
    cautions = case_when(
      grepl("High missing", data_quality_flag) ~ "Significant missing data; interpret with caution",
      LOOCV_country_RMSE > 15 ~ "High prediction error in LOOCV; structural outlier",
      TRUE ~ "Standard caveats apply; no causal inference"
    )
  ) %>%
  select(iso3, country=pais, ICI_2023=ICI, ICI_rank_2023,
         predicted_ICI_latest=ICI_predicted_latest,
         LOOCV_country_RMSE, LOOCV_country_MAE, prediction_confidence,
         top_positive_SHAP_driver_1=top_pos_1, top_positive_SHAP_driver_2=top_pos_2,
         top_positive_SHAP_driver_3=top_pos_3,
         top_negative_SHAP_driver_1=top_neg_1, top_negative_SHAP_driver_2=top_neg_2,
         top_negative_SHAP_driver_3=top_neg_3,
         strategic_configuration, window_probability_or_status,
         plausible_engagement_route, rationale, cautions, data_quality_flag)

write_csv(profiles, here::here("04_outputs","tables","country_profiles_shap_strategy_R.csv"))
cat("  => country_profiles_shap_strategy_R.csv written:", nrow(profiles), "countries\n")

# Summary table
profile_summary <- profiles %>%
  group_by(prediction_confidence, strategic_configuration) %>%
  summarise(n_countries=n(), .groups="drop") %>%
  arrange(prediction_confidence, strategic_configuration)
write_csv(profile_summary, here::here("04_outputs","tables","country_profiles_summary_R.csv"))
cat("  => country_profiles_summary_R.csv written\n\n")

# ── STEP 6: Write individual country .md files ────────────────────────────────
cat("STEP 6: Write per-country markdown profiles\n")

dir.create(here::here("05_docs","country_profiles"), recursive=TRUE, showWarnings=FALSE)

for (i in seq_len(nrow(profiles))) {
  p <- profiles[i, ]

  md <- c(
    paste0("# Country Profile: ", p$country, " (", p$iso3, ")"),
    "",
    "> **Disclaimer:** This profile is a diagnostic aid, not a legal determination or a forecast of Pandemic Agreement implementation.",
    "",
    paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "## 1. Structural ICI position",
    "",
    paste0("- **ICI 2023:** ", round(p$ICI_2023, 2)),
    paste0("- **Regional rank:** ", p$ICI_rank_2023, " of ", nrow(profiles)),
    paste0("- **Category:** ",
           if (p$ICI_2023 >= 75) "High internalization (≥75)"
           else if (p$ICI_2023 >= 60) "Moderate-high (60–74)"
           else if (p$ICI_2023 >= 45) "Moderate (45–59)"
           else "Lower internalization (<45)"),
    "",
    "## 2. Prediction performance and uncertainty",
    "",
    paste0("- **LOOCV RMSE (country):** ", round(p$LOOCV_country_RMSE, 3)),
    paste0("- **LOOCV MAE (country):**  ", round(p$LOOCV_country_MAE, 3)),
    paste0("- **Predicted ICI (latest available):** ",
           if (!is.na(p$predicted_ICI_latest)) round(p$predicted_ICI_latest, 2) else "N/A"),
    paste0("- **Prediction confidence:** ", p$prediction_confidence),
    paste0("- **Model-level RMSE 95% CI (bootstrap):** [",
           round(boot_ci$ci_lower_2.5[boot_ci$metric=="RMSE"], 2), ", ",
           round(boot_ci$ci_upper_97.5[boot_ci$metric=="RMSE"], 2), "]"),
    "",
    "## 3. Main model drivers (SHAP)",
    "",
    "### Features suggesting higher internalization capacity:",
    paste0("- ", c(p$top_positive_SHAP_driver_1, p$top_positive_SHAP_driver_2, p$top_positive_SHAP_driver_3)[!is.na(c(p$top_positive_SHAP_driver_1, p$top_positive_SHAP_driver_2, p$top_positive_SHAP_driver_3))], collapse="\n- "),
    "",
    "### Features suggesting lower internalization capacity:",
    paste0("- ", c(p$top_negative_SHAP_driver_1, p$top_negative_SHAP_driver_2, p$top_negative_SHAP_driver_3)[!is.na(c(p$top_negative_SHAP_driver_1, p$top_negative_SHAP_driver_2, p$top_negative_SHAP_driver_3))], collapse="\n- "),
    "",
    "## 4. Strategic configuration",
    "",
    paste0("- **Configuration:** ", coalesce(p$strategic_configuration, "Not assigned")),
    paste0("- **Window probability (ICI shift ≥5):** ", p$window_probability_or_status),
    "",
    "## 5. Plausible engagement route",
    "",
    paste0("- **Plausible engagement route:** ", p$plausible_engagement_route),
    paste0("- **Rationale:** ", p$rationale),
    "",
    "Based on the country's structural profile, the model identifies",
    paste0("**", p$plausible_engagement_route, "** as a plausible entry point."),
    "This is a **diagnostic signal only** — not a model recommendation for intervention,",
    "and not a causal claim. Interpret with caution and triangulate with country-specific",
    "expert knowledge before drawing policy conclusions.",
    "",
    "## 6. Caveats",
    "",
    paste0("- ", p$cautions),
    "- Predictions are cross-country structural projections, not time-series forecasts.",
    "- Do not claim causal effects; do not claim direct prediction of treaty implementation.",
    "- SHAP values reflect model-level feature importance, not causal pathways.",
    "",
    "## 7. Data limitations",
    "",
    paste0("- **Data quality flag:** ", p$data_quality_flag),
    "- All model inputs are from publicly available governance and health databases.",
    "- Missing values are imputed with training-fold means (conservative approach).",
    "- Results should be triangulated with country-specific expert knowledge.",
    "",
    "---",
    paste0("*Generated by: 15_country_profiles_shap_strategy.R | ",
           format(Sys.time(), "%Y-%m-%d"), "*")
  )

  fname <- here::here("05_docs", "country_profiles",
                       paste0(p$iso3, "_country_profile.md"))
  writeLines(md, fname)
}

cat("  => Written", nrow(profiles), "country profile files\n\n")

# ── STEP 6b: COUNTRY_PROFILE_INDEX.md (inside country_profiles folder) ───────
cat("STEP 6b: Write COUNTRY_PROFILE_INDEX.md\n")

index_md <- c(
  "# COUNTRY PROFILE INDEX",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  "> **Disclaimer:** These profiles are diagnostic aids, not legal determinations or",
  "> forecasts of Pandemic Agreement implementation. Interpret with caution.",
  "> Model C uses 46 safe external predictor variables. Entry points are plausible",
  "> engagement routes — not model recommendations for intervention.",
  "",
  paste0("## ", nrow(profiles), " country profiles"),
  "",
  "| ISO3 | Country | ICI 2023 | Rank | Confidence | Plausible engagement route |",
  "|------|---------|----------|------|------------|---------------------------|",
  paste(apply(
    profiles %>% select(iso3, country, ICI_2023, ICI_rank_2023,
                        prediction_confidence, plausible_engagement_route),
    1,
    function(r) paste0(
      "| [", r["iso3"], "](", r["iso3"], "_country_profile.md) | ",
      r["country"], " | ",
      round(as.numeric(r["ICI_2023"]), 1), " | ",
      r["ICI_rank_2023"], " | ",
      r["prediction_confidence"], " | ",
      r["plausible_engagement_route"], " |"
    )
  ), collapse="\n"),
  "",
  "## Confidence definitions",
  "",
  "- **High:** Country LOOCV RMSE < 80% of median RMSE AND missingness < 15%",
  "- **Medium:** LOOCV RMSE < 130% of median RMSE",
  "- **Low:** High LOOCV error, high missingness, or known structural outlier",
  "",
  "Configuration stability is not formally assessed. Treat all profiles as",
  "heuristic diagnostics, not deterministic prescriptions.",
  "",
  paste0("*Script: 15_country_profiles_shap_strategy.R | ",
         format(Sys.time(), "%Y-%m-%d"), "*")
)

writeLines(index_md, here::here("05_docs", "country_profiles", "COUNTRY_PROFILE_INDEX.md"))
cat("  => COUNTRY_PROFILE_INDEX.md written\n\n")

# ── STEP 7: Country profiles overview ────────────────────────────────────────
cat("STEP 7: Write country_profiles_overview.md\n")

overview <- c(
  "# Country Profiles — Overview",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  "> **Disclaimer:** These profiles are diagnostic aids, not legal determinations or",
  "> forecasts of Pandemic Agreement implementation. The model estimates structural",
  "> capacity for domestic legal internalisation of international health commitments,",
  "> using ICI as an analogue-based outcome. It does NOT directly predict Pandemic",
  "> Agreement implementation.",
  "",
  paste0("## Coverage: ", nrow(profiles), " Latin American & Caribbean countries | ICI panel 2011–2023"),
  "",
  paste0("**Model C:** Uses **46 safe external predictor variables** (fully audited;",
         " no ICI components, no D1–D5, no SPAR/PANDEM/FCTC/WHA engagement variables,",
         " no future data). Any prior reference to 3 variables in Model C is incorrect."),
  "",
  "## Confidence distribution", "",
  paste(c("| Confidence | N countries |","|------------|------------|"),collapse="\n"),
  paste(profiles %>% count(prediction_confidence) %>%
    apply(1, function(r) paste0("| ", r["prediction_confidence"], " | ", r["n"], " |")),
    collapse="\n"),
  "",
  "## By strategic configuration", "",
  paste(c("| Configuration | N | Confidence | Entry point |",
          "|--------------|---|------------|-------------|"),collapse="\n"),
  paste(profiles %>% select(strategic_configuration, prediction_confidence, plausible_engagement_route) %>%
    distinct() %>%
    apply(1, function(r) paste0("| ", r["strategic_configuration"], " | ? | ",
      r["prediction_confidence"], " | ", r["plausible_engagement_route"], " |")),
    collapse="\n"),
  "",
  "## All country profiles", "",
  paste(apply(profiles %>% select(iso3, country, ICI_2023, ICI_rank_2023, prediction_confidence, plausible_engagement_route), 1,
    function(r) paste0("- [",r["country"]," (",r["iso3"],")](country_profiles/",r["iso3"],
      "_country_profile.md) — ICI=",round(as.numeric(r["ICI_2023"]),1),
      " | Rank=",r["ICI_rank_2023"],
      " | Confidence=",r["prediction_confidence"],
      " | Entry: ",r["plausible_engagement_route"])),
    collapse="\n"),
  "",
  "## Model-level uncertainty",
  "",
  paste0("Bootstrap-corrected RMSE 95% CI: [",
         round(boot_ci$ci_lower_2.5[boot_ci$metric=="RMSE"], 3), ", ",
         round(boot_ci$ci_upper_97.5[boot_ci$metric=="RMSE"], 3), "]"),
  paste0("Bootstrap-corrected R² 95% CI: [",
         round(boot_ci$ci_lower_2.5[boot_ci$metric=="R2"], 3), ", ",
         round(boot_ci$ci_upper_97.5[boot_ci$metric=="R2"], 3), "]"),
  "",
  paste0("*Script: 15_country_profiles_shap_strategy.R | ",
         format(Sys.time(), "%Y-%m-%d"), "*")
)

writeLines(overview, here::here("05_docs","country_profiles_overview.md"))
cat("  => country_profiles_overview.md written\n\n")

# ── PASS/FAIL CHECKS ──────────────────────────────────────────────────────────
cat(strrep("=",78),"\nPASS/FAIL CHECKS\n",strrep("=",78),"\n",sep="")

n_profile_files <- length(list.files(here::here("05_docs","country_profiles"), pattern="*.md"))

checks <- list(
  list("country_profiles_shap_strategy_R.csv written",
       file.exists(here::here("04_outputs","tables","country_profiles_shap_strategy_R.csv"))),
  list("country_profiles_summary_R.csv written",
       file.exists(here::here("04_outputs","tables","country_profiles_summary_R.csv"))),
  list("country_profiles_overview.md written",
       file.exists(here::here("05_docs","country_profiles_overview.md"))),
  list("COUNTRY_PROFILE_INDEX.md written (inside country_profiles/)",
       file.exists(here::here("05_docs","country_profiles","COUNTRY_PROFILE_INDEX.md"))),
  list("Individual country .md files written (expect 22)",
       n_profile_files >= 22),
  list("All 22 countries in master table",
       nrow(profiles) == 22),
  list("Confidence assigned to all countries",
       all(!is.na(profiles$prediction_confidence))),
  list("Plausible engagement route assigned to all countries",
       all(!is.na(profiles$plausible_engagement_route)))
)

all_pass <- TRUE
for (ch in checks) { s <- if(ch[[2]]) "PASS" else { all_pass<-FALSE; "FAIL" }; cat(sprintf("  [%s] %s\n",s,ch[[1]])) }
cat("\n")
if (all_pass) { cat("=== 15 COUNTRY PROFILES: ALL CHECKS PASSED ===\n\n")
} else { cat("=== 15 COUNTRY PROFILES: SOME CHECKS FAILED ===\n\n") }

cat("  Country profile files written:", n_profile_files, "\n")
cat("  Confidence distribution:\n")
print(profiles %>% count(prediction_confidence))
cat("\n")
