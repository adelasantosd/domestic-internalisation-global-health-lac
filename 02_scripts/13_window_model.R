# =============================================================================
# 13_window_model.R  —  Window-of-Opportunity Model
# Phase 2E | ICI Prediction Pipeline
# =============================================================================
#
# PURPOSE:
#   Model windows of institutional opportunity: predict which country-years
#   are followed by meaningful positive changes in internalization capacity.
#
#   This module answers: "When do internalization-capacity shifts become more
#   likely?" — NOT "What causes reform?"
#
# OUTCOME VARIABLES (all constructed from t+1 data; D1/D5 used ONLY as outcome
# construction, never as predictors):
#   A. delta_ICI              = ICI_(t+1) - ICI_t
#   B. positive_ICI_shift_5   = 1 if delta_ICI >= 5
#   C. positive_ICI_shift_10  = 1 if delta_ICI >= 10
#   D. legal_shift_5          = 1 if D1_legal_(t+1) - D1_legal_t >= 5
#   E. norm_shift             = 1 if D5_norm_change_(t+1) - D5_norm_change_t >= threshold
#
# Because t+1 is required, year 2023 is DROPPED as predictor-year.
#
# PREDICTORS: only safe external predictors measured at t (no ICI components)
#
# MODELS: logistic regression (penalised), RF classification, summary tree
#
# VALIDATION: LOOCV classification (leave-one-country-out)
#             + prevalence-adjusted interpretation
#
# OUTPUTS (exact filenames per spec):
#   - 04_outputs/tables/window_outcome_distribution_R.csv
#   - 04_outputs/tables/window_model_metrics_R.csv
#   - 04_outputs/tables/window_model_predictions_R.csv
#   - 04_outputs/tables/window_country_event_summary_R.csv
#   - 04_outputs/figures/fig10_window_frequency_R.pdf/.png
#   - 04_outputs/figures/fig11_window_model_performance_R.pdf/.png
#   - 05_docs/window_model_interpretation.md
#
# PASS/FAIL CHECKS: printed at end
# =============================================================================

suppressPackageStartupMessages({
  library(here); library(dplyr); library(readr); library(tidyr)
  library(ggplot2); library(ranger); library(tibble)
  library(purrr)   # required for map_dfr used in event distribution step
})
"%+%" <- function(a,b) paste0(a,b)

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

cat("\n" %+% strrep("=",78) %+% "\n")
cat("13_window_model.R — WINDOW OF OPPORTUNITY MODEL (Phase 2E)\n")
cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=",78) %+% "\n\n")

# ── STEP 1: Load data ─────────────────────────────────────────────────────────
cat("STEP 1: Load data\n")

panel_raw <- read_csv(here::here("01_data","intermediate","panel_model_R.csv"), show_col_types=FALSE)
# Load features_C from audit table — not by sourcing 04_define_variable_roles.R
roles_tbl  <- read_csv(here::here("04_outputs","tables","table_variable_roles_used_R.csv"), show_col_types=FALSE)
if (!"in_model_C" %in% names(roles_tbl)) stop("[FAIL] 'in_model_C' column not found in table_variable_roles_used_R.csv.")
features_C <- roles_tbl %>% filter(in_model_C == TRUE) %>% pull(variable)

cat("  Panel:", nrow(panel_raw), "obs |", n_distinct(panel_raw$iso3), "countries\n")

# ── STEP 2: Construct window outcomes ─────────────────────────────────────────
cat("\nSTEP 2: Construct window outcomes\n")

# D1_legal and D5_norm_change: used ONLY for outcome construction, never as predictors
panel_sorted <- panel_raw %>%
  arrange(iso3, year) %>%
  group_by(iso3) %>%
  mutate(
    ICI_next           = lead(ICI),
    D1_legal_next      = lead(D1_legal),
    D5_norm_next       = lead(D5_norm_change),
    # Outcome A: continuous delta
    delta_ICI          = ICI_next - ICI,
    # Outcome B: ICI shift >= 5
    positive_shift_5   = as.integer(delta_ICI >= 5),
    # Outcome C: ICI shift >= 10
    positive_shift_10  = as.integer(delta_ICI >= 10),
    # Outcome D: legal shift >= 5 points
    legal_shift_5      = as.integer((D1_legal_next - D1_legal) >= 5),
    # Outcome E: norm change shift >= 10 points (meaningful threshold)
    norm_shift_10      = as.integer((D5_norm_next - D5_norm_change) >= 10)
  ) %>%
  ungroup()

# Drop 2023 (no t+1 available) and observations with NA outcome
panel_windows <- panel_sorted %>%
  filter(year < 2023, !is.na(delta_ICI))

cat("  Window dataset: ", nrow(panel_windows), "obs (year 2023 dropped)\n")
cat("  Countries:", n_distinct(panel_windows$iso3), "\n\n")

# ── STEP 3: Event distribution ────────────────────────────────────────────────
cat("STEP 3: Event distribution\n")

outcomes <- c("positive_shift_5","positive_shift_10","legal_shift_5","norm_shift_10")

event_dist <- map_dfr(outcomes, function(oc) {
  x <- panel_windows[[oc]]
  if (all(is.na(x))) return(tibble(outcome=oc, n_total=0, n_events=0, prevalence=NA_real_))
  tibble(
    outcome    = oc,
    n_total    = sum(!is.na(x)),
    n_events   = sum(x==1, na.rm=TRUE),
    prevalence = mean(x==1, na.rm=TRUE)
  )
})

delta_summary <- panel_windows %>%
  summarise(n_total=n(), n_events=n(), prevalence=1,
            outcome="delta_ICI") %>%
  select(outcome, n_total, n_events, prevalence)

outcome_dist <- bind_rows(delta_summary, event_dist)
write_csv(outcome_dist, here::here("04_outputs","tables","window_outcome_distribution_R.csv"))
cat("  => window_outcome_distribution_R.csv written\n")
print(outcome_dist)

# Country-level event summary
country_events <- panel_windows %>%
  group_by(iso3) %>%
  summarise(
    n_years           = n(),
    mean_delta_ICI    = mean(delta_ICI, na.rm=TRUE),
    n_shift5          = sum(positive_shift_5==1, na.rm=TRUE),
    n_shift10         = sum(positive_shift_10==1, na.rm=TRUE),
    n_legal_shift5    = sum(legal_shift_5==1, na.rm=TRUE),
    pct_shift5        = mean(positive_shift_5==1, na.rm=TRUE),
    .groups           = "drop"
  )
write_csv(country_events, here::here("04_outputs","tables","window_country_event_summary_R.csv"))
cat("  => window_country_event_summary_R.csv written\n\n")

# ── STEP 4: Feature selection for window model ────────────────────────────────
cat("STEP 4: Select window model features\n")

# Use safe predictors only (no ICI components, no D1/D5 as predictors)
# Subset of features_C that are available in window dataset
forbidden_window <- c("ICI","D1_legal","D2_ratification","D3_fctc","D4_wha",
  "D5_norm_change","D5_norm_covid","spar_all_raw","pandem_index",
  "lex_emergency_score","participation_event_it","leadership_event_it",
  "IHR_2005","IHR_A2022","IHR_A2024","IHR_rejection_article",
  "FCTC_party","FCTC_year",
  # also drop ICI_next, D1/D5 next (outcomes, not predictors)
  "ICI_next","D1_legal_next","D5_norm_next",
  "delta_ICI","positive_shift_5","positive_shift_10",
  "legal_shift_5","norm_shift_10")

features_window <- features_C[!features_C %in% forbidden_window]
features_window <- intersect(features_window, names(panel_windows))

cat("  Window model features:", length(features_window), "\n")
forbidden_in_window <- intersect(features_window, forbidden_window)

# ── AUTOMATIC STOP: D1/D5/ICI components must never enter predictor matrix ────
# D1_legal and D5_norm_change are used ONLY for outcome construction (t+1).
# ICI and its components are the outcome-analogue, not predictors.
# Any leakage here would constitute severe circularity.
ici_leakage <- intersect(features_window, c("ICI","D1_legal","D2_ratification","D3_fctc",
  "D4_wha","D5_norm_change","D5_norm_covid","spar_all_raw","pandem_index"))
if (length(ici_leakage) > 0) {
  stop("[AUTOMATIC STOP] D1/D5/ICI components detected in window predictor matrix: ",
       paste(ici_leakage, collapse=", "),
       "\n  These variables may ONLY be used for outcome construction, never as predictors.")
}
if (length(forbidden_in_window) > 0) {
  stop("[FAIL] Forbidden vars in window features: ", paste(forbidden_in_window, collapse=", "))
}
cat("  [CHECK] No forbidden/ICI-component variables in window features: PASS\n\n")

# ── STEP 5: LOOCV classification ──────────────────────────────────────────────
cat("STEP 5: LOOCV classification (leave-one-country-out)\n\n")

countries <- sort(unique(panel_windows$iso3))
n_c <- length(countries)

# We run classification for primary outcome: positive_shift_5
# If prevalence too low, fall back to descriptive analysis
main_outcome <- "positive_shift_5"
prevalence_main <- mean(panel_windows[[main_outcome]]==1, na.rm=TRUE)
cat("  Primary outcome:", main_outcome, "| prevalence:", round(prevalence_main,3), "\n")

# SCARCITY THRESHOLDS (per methodological audit specification):
# < 5% or < 20 events  → skip classification entirely; descriptive only
# 5%–15%              → run classification but flag as exploratory
# > 15%               → run normally
too_rare        <- prevalence_main < 0.05 || sum(panel_windows[[main_outcome]]==1, na.rm=TRUE) < 20
warn_exploratory <- !too_rare && prevalence_main < 0.15

if (too_rare) {
  cat("  ⚠ Events too rare (< 5% or < 20 events). Skipping classification.\n")
  cat("    Using descriptive event analysis only.\n\n")
  run_classification <- FALSE
} else {
  run_classification <- TRUE
  if (warn_exploratory) {
    cat("  ⚠ EXPLORATORY WARNING: Event prevalence =", round(prevalence_main, 3),
        "(<15%).\n")
    cat("    The window model is exploratory due to event scarcity.\n")
    cat("    Results should be interpreted with caution; do not overstate predictive performance.\n\n")
  } else {
    cat("  Sufficient events (prevalence >= 15%). Running LOOCV classification.\n\n")
  }
}

loocv_window_preds <- tibble()
loocv_window_metrics <- tibble()

if (run_classification) {

  # Run for both shift_5 and shift_10
  for (oc_name in c("positive_shift_5","positive_shift_10")) {

    prev <- mean(panel_windows[[oc_name]]==1, na.rm=TRUE)
    if (prev < 0.05) { cat("  Skipping", oc_name, "(too rare)\n"); next }

    oc_preds <- tibble()

    for (i in seq_along(countries)) {
      co <- countries[i]
      train <- panel_windows %>% filter(iso3 != co)
      test  <- panel_windows %>% filter(iso3 == co)

      y_train <- train[[oc_name]]
      y_test  <- test[[oc_name]]
      valid   <- !is.na(y_train) & !is.na(y_test[1])
      train   <- train[!is.na(y_train), ]
      y_train <- y_train[!is.na(y_train)]

      if (length(unique(y_train)) < 2) next

      # In-fold imputation
      tr_means <- colMeans(train[,features_window,drop=FALSE], na.rm=TRUE)
      for (f in features_window) {
        train[[f]][is.na(train[[f]])] <- tr_means[[f]]
        test[[f]][is.na(test[[f]])]   <- tr_means[[f]]
      }

      # RF classification
      rf_fit <- tryCatch(
        ranger(x=as.matrix(train[,features_window]), y=factor(y_train),
               num.trees=500, mtry=floor(sqrt(length(features_window))),
               min.node.size=10, probability=TRUE, seed=MODEL_PARAMS$seed, verbose=FALSE),
        error=function(e) { cat("  RF error:", e$message, "\n"); NULL }
      )
      if (is.null(rf_fit)) next

      prob_rf <- predict(rf_fit, data=as.matrix(test[,features_window]))$predictions[,"1"]
      pred_rf <- as.integer(prob_rf >= 0.5)

      oc_preds <- bind_rows(oc_preds, tibble(
        iso3=test$iso3, year=test$year,
        ICI=test$ICI, outcome_name=oc_name,
        observed=test[[oc_name]], prob_rf=prob_rf, pred_rf=pred_rf
      ))
    }

    if (nrow(oc_preds) == 0) next

    # Compute metrics
    obs <- oc_preds$observed; prob <- oc_preds$prob_rf; pred <- oc_preds$pred_rf

    # Prevalence baseline: always predict majority class
    baseline_pred <- rep(as.integer(prev >= 0.5), length(obs))

    # AUC (manual)
    auc_val <- tryCatch({
      r <- rank(prob); n1 <- sum(obs==1); n0 <- sum(obs==0)
      (sum(r[obs==1]) - n1*(n1+1)/2) / (n1*n0)
    }, error=function(e) NA_real_)

    accuracy  <- mean(pred==obs, na.rm=TRUE)
    prec_1    <- if (sum(pred==1)>0) sum(obs==1 & pred==1)/sum(pred==1) else NA_real_
    rec_1     <- if (sum(obs==1)>0) sum(obs==1 & pred==1)/sum(obs==1) else NA_real_
    f1        <- if (!is.na(prec_1) && !is.na(rec_1) && (prec_1+rec_1)>0)
                    2*prec_1*rec_1/(prec_1+rec_1) else NA_real_
    brier     <- mean((prob - obs)^2, na.rm=TRUE)
    baseline_brier <- mean((prev - obs)^2, na.rm=TRUE)
    bal_acc   <- mean(c(mean(pred[obs==1]==1,na.rm=TRUE), mean(pred[obs==0]==0,na.rm=TRUE)), na.rm=TRUE)

    loocv_window_metrics <- bind_rows(loocv_window_metrics, tibble(
      outcome=oc_name, n_obs=length(obs), prevalence=prev,
      AUC=auc_val, accuracy=accuracy, balanced_accuracy=bal_acc,
      precision=prec_1, recall=rec_1, F1=f1,
      brier_score=brier, baseline_brier=baseline_brier,
      brier_skill=1-brier/baseline_brier
    ))
    loocv_window_preds <- bind_rows(loocv_window_preds, oc_preds)
  }
}

# If no classification run, create empty tables
if (nrow(loocv_window_metrics)==0) {
  loocv_window_metrics <- tibble(
    outcome="positive_shift_5", n_obs=nrow(panel_windows), prevalence=prevalence_main,
    AUC=NA_real_, accuracy=NA_real_, balanced_accuracy=NA_real_,
    precision=NA_real_, recall=NA_real_, F1=NA_real_,
    brier_score=NA_real_, baseline_brier=NA_real_, brier_skill=NA_real_,
    note="Classification not run: too few events or insufficient variation"
  )
}

write_csv(loocv_window_metrics, here::here("04_outputs","tables","window_model_metrics_R.csv"))
cat("  => window_model_metrics_R.csv written\n")
print(loocv_window_metrics)

write_csv(loocv_window_preds, here::here("04_outputs","tables","window_model_predictions_R.csv"))
cat("  => window_model_predictions_R.csv written:", nrow(loocv_window_preds), "rows\n\n")

# ── STEP 6: Figure 10 — event distribution ───────────────────────────────────
cat("STEP 6: fig10_window_frequency_R\n")

# Delta ICI distribution
p1a <- ggplot(panel_windows, aes(x=delta_ICI)) +
  geom_histogram(binwidth=5, fill=PALETTE$secondary, colour="grey30", alpha=0.8) +
  geom_vline(xintercept=c(5,10), linetype="dashed", colour=PALETTE$accent) +
  annotate("text", x=6, y=Inf, label="threshold +5", hjust=0, vjust=1.5, size=3, colour=PALETTE$accent) +
  annotate("text", x=11, y=Inf, label="threshold +10", hjust=0, vjust=1.5, size=3, colour=PALETTE$accent) +
  labs(title="Distribution of delta_ICI (ICI at t+1 minus ICI at t)",
       subtitle="Dashed lines = window thresholds", x="delta ICI", y="Count") +
  theme_minimal(base_size=11)

# Event prevalence by country
country_event_plot <- country_events %>%
  arrange(pct_shift5) %>%
  mutate(iso3=factor(iso3, levels=iso3))

p1b <- ggplot(country_event_plot, aes(x=pct_shift5, y=iso3)) +
  geom_col(fill=PALETTE$primary, alpha=0.8) +
  geom_vline(xintercept=mean(country_event_plot$pct_shift5,na.rm=TRUE),
             linetype="dashed", colour=PALETTE$accent) +
  scale_x_continuous(labels=scales::percent_format()) +
  labs(title="Country prevalence: ICI shifts >= 5 points",
       subtitle="Dashed = panel average", x="Proportion of years with shift ≥5", y=NULL) +
  theme_minimal(base_size=10)

if (!requireNamespace("gridExtra",quietly=TRUE)) {
  ggsave(here::here("04_outputs","figures","fig10_window_frequency_R.pdf"), p1a, width=9, height=5)
  ggsave(here::here("04_outputs","figures","fig10_window_frequency_R.png"), p1a, width=9, height=5, dpi=150)
} else {
  pdf(here::here("04_outputs","figures","fig10_window_frequency_R.pdf"), width=12, height=5)
  gridExtra::grid.arrange(p1a, p1b, ncol=2)
  dev.off()
  png(here::here("04_outputs","figures","fig10_window_frequency_R.png"), width=1800, height=750, res=150)
  gridExtra::grid.arrange(p1a, p1b, ncol=2)
  dev.off()
}
cat("  => fig10 written\n\n")

# ── STEP 7: Figure 11 — model performance ────────────────────────────────────
cat("STEP 7: fig11_window_model_performance_R\n")

if (nrow(loocv_window_preds) > 0) {
  p2 <- ggplot(loocv_window_preds, aes(x=prob_rf, fill=factor(observed))) +
    geom_histogram(binwidth=0.05, position="identity", alpha=0.6) +
    facet_wrap(~outcome_name, scales="free_y") +
    scale_fill_manual(values=c("0"=PALETTE$neutral,"1"=PALETTE$accent),
                      labels=c("No shift","Shift occurred")) +
    labs(title="Predicted probabilities by actual outcome (LOOCV)",
         subtitle="RF classifier | Leave-one-country-out",
         x="Predicted probability of shift", y="Count", fill="Observed") +
    theme_minimal(base_size=11)
} else {
  p2 <- ggplot() + annotate("text", x=0.5, y=0.5,
    label="Classification not run:\nInsufficient events or variation",
    hjust=0.5, vjust=0.5, size=5, colour=PALETTE$neutral) +
    labs(title="Window model performance (not run)") + theme_minimal()
}

ggsave(here::here("04_outputs","figures","fig11_window_model_performance_R.pdf"), p2, width=9, height=5)
ggsave(here::here("04_outputs","figures","fig11_window_model_performance_R.png"), p2, width=9, height=5, dpi=150)
cat("  => fig11 written\n\n")

# ── STEP 8: Interpretation ────────────────────────────────────────────────────
cat("STEP 8: Write interpretation\n")

md <- c("# Window-of-Opportunity Model — Interpretation",
  paste0("Generated: ", format(Sys.time(),"%Y-%m-%d %H:%M:%S")), "",
  "## Framing", "",
  "This module answers: 'When do internalization-capacity shifts become more likely?'",
  "It does NOT answer: 'What causes reform?'",
  "",
  "**Core interpretive rule:** Windows of opportunity are probabilistic diagnostics,",
  "not causal events. A high predicted probability indicates a structural context",
  "associated with past shifts — it does not mean a shift will occur, and does not",
  "identify the mechanism that would produce one.",
  "",
  "All results are predictive diagnostics, not causal estimates.",
  "",
  if (warn_exploratory) {
    paste0("⚠ **Exploratory warning:** Event prevalence = ",
           round(prevalence_main, 3),
           " (<15%). This window model is exploratory due to event scarcity. ",
           "Performance metrics should be interpreted with caution and not overstated.")
  } else if (too_rare) {
    paste0("⚠ **Classification not run:** Event prevalence = ",
           round(prevalence_main, 3),
           " is too low (<5% or <20 events) for reliable LOOCV classification. ",
           "Descriptive event analysis only.")
  } else {
    paste0("Event prevalence = ", round(prevalence_main, 3),
           " (>= 15%); classification run with standard reliability caveats.")
  },
  "",
  "## Outcome prevalence", "",
  paste(c("| Outcome | N | Events | Prevalence |","|---------|---|--------|------------|"),collapse="\n"),
  paste(apply(outcome_dist %>% filter(outcome!="delta_ICI"), 1, function(r)
    paste0("| ",r["outcome"]," | ",r["n_total"]," | ",r["n_events"]," | ",
           round(as.numeric(r["prevalence"]),3)," |")), collapse="\n"), "",
  if (run_classification) {
    c("## Classification performance (LOOCV)","",
      paste(c("| Outcome | AUC | F1 | Balanced Acc | Brier skill |",
              "|---------|-----|-----|-------------|-------------|"),collapse="\n"),
      paste(apply(loocv_window_metrics %>% select(outcome,AUC,F1,balanced_accuracy,brier_skill), 1, function(r)
        paste0("| ",r["outcome"]," | ",round(as.numeric(r["AUC"]),3)," | ",
               round(as.numeric(r["F1"]),3)," | ",round(as.numeric(r["balanced_accuracy"]),3),
               " | ",round(as.numeric(r["brier_skill"]),3)," |")), collapse="\n"))
  } else {
    c("## Classification not run","",
      paste0("Event prevalence = ", round(prevalence_main,3),
             ". Insufficient events for reliable LOOCV classification."),
      "Presenting descriptive event analysis only.")
  },
  "", "## Methodological notes", "",
  "- D1_legal and D5_norm_change used ONLY for outcome construction.",
  "- Year 2023 excluded (no t+1 available).",
  "- LOOCV by country (leave-one-country-out).",
  "- Imputation inside each fold from training data only.",
  "- No ICI components used as predictors.", "",
  paste0("*Script: 13_window_model.R | ", format(Sys.time(),"%Y-%m-%d"), "*"))

writeLines(md, here::here("05_docs","window_model_interpretation.md"))
cat("  => window_model_interpretation.md written\n\n")

# ── PASS/FAIL CHECKS ──────────────────────────────────────────────────────────
cat(strrep("-",78), "\n")
cat("SCOPE: This model identifies historically observed window-like shifts;\n")
cat("       it does not estimate causal reform effects.\n")
cat(strrep("-",78), "\n\n")

cat(strrep("=",78),"\nPASS/FAIL CHECKS\n",strrep("=",78),"\n",sep="")
checks <- list(
  list("No forbidden vars in window features",            length(forbidden_in_window)==0),
  list("window_outcome_distribution_R.csv written",       file.exists(here::here("04_outputs","tables","window_outcome_distribution_R.csv"))),
  list("window_model_metrics_R.csv written",              file.exists(here::here("04_outputs","tables","window_model_metrics_R.csv"))),
  list("window_model_predictions_R.csv written",          file.exists(here::here("04_outputs","tables","window_model_predictions_R.csv"))),
  list("window_country_event_summary_R.csv written",      file.exists(here::here("04_outputs","tables","window_country_event_summary_R.csv"))),
  list("fig10_window_frequency_R.pdf written",   file.exists(here::here("04_outputs","figures","fig10_window_frequency_R.pdf"))),
  list("fig11_window_model_performance_R.pdf written",    file.exists(here::here("04_outputs","figures","fig11_window_model_performance_R.pdf"))),
  list("window_model_interpretation.md written",          file.exists(here::here("05_docs","window_model_interpretation.md")))
)
all_pass <- TRUE
for (ch in checks) { s <- if(ch[[2]]) "PASS" else { all_pass<-FALSE; "FAIL" }; cat(sprintf("  [%s] %s\n",s,ch[[1]])) }
cat("\n")
if (all_pass) { cat("=== 13 WINDOW MODEL: ALL CHECKS PASSED ===\n\n")
} else { cat("=== 13 WINDOW MODEL: SOME CHECKS FAILED ===\n\n") }
cat(sprintf("  Primary outcome prevalence: %.3f\n  Classification run: %s\n\n",
  prevalence_main, run_classification))
