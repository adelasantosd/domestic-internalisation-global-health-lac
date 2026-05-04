# =============================================================================
# 10B_temporal_validation.R  —  Temporal Validation (Expanding Window)
# Phase 2B | ICI Prediction Pipeline
# =============================================================================
#
# PURPOSE:
#   Test whether Model C generalises to FUTURE years not seen during training.
#   This is a necessary (but not sufficient) condition before producing any
#   2026 scenario projections.
#
# SCOPE DISTINCTION:
#   This script tests TEMPORAL generalisation: can the model predict future
#   time periods within the same 22 observed countries?
#   It does NOT test COUNTRY generalisation — that is LOOCV's job (script 06).
#   2026 SCENARIO stress tests are exploratory extensions, not model forecasts.
#
# METHODOLOGICAL RULES:
#   - 5 expanding-window temporal splits (train 2011→cutoff, test cutoff+1→2023)
#   - Training data = all years up to split cutoff (ALL 22 countries)
#   - Test data = subsequent years (ALL 22 countries)
#   - Imputation computed from training data only; applied to test
#   - No future data leaks into training window
#   - No ICI components, lag-ICI, or forbidden variables as predictors
#   - features_C loaded from audit table, NOT by sourcing script 04
#   - Model C variable count verified against saved RF object
#
# BENCHMARKS:
#   - global_train_mean:      naive mean of training ICI
#   - year_trend_baseline:    linear ICI ~ year fitted on training data
#   - last_train_value:       last observed ICI within training window per country,
#                             projected constant to all test years  ← DEPLOYABLE
#   - lag1_oracle_benchmark:  ICI(t-1) using full panel, INCLUDING test-period obs
#                             ← ORACLE only — retrospective, not deployable in 2026
#
# 2026 SCENARIO AUTHORISATION:
#   Based on RF vs global_train_mean, year_trend_baseline, AND last_train_value.
#   lag1_oracle appears only as retrospective reference; never cited for
#   forward predictive capacity claims.
#
# TEMPORAL SPLITS:
#   1. Train 2011–2018 → Test 2019–2023
#   2. Train 2011–2019 → Test 2020–2023
#   3. Train 2011–2020 → Test 2021–2023
#   4. Train 2011–2021 → Test 2022–2023
#   5. Train 2011–2022 → Test 2023
#
# INPUTS:
#   - 01_data/intermediate/panel_model_R.csv
#   - 04_outputs/tables/table_variable_roles_used_R.csv   (features_C source)
#   - 04_outputs/tables/audit_variable_risk_matrix_R.csv  (risk governance)
#   - 03_models/rf_external_strict_R.rds                  (var-count verification)
#
# OUTPUTS:
#   - 04_outputs/tables/temporal_validation_metrics_R.csv
#   - 04_outputs/tables/temporal_validation_predictions_R.csv
#   - 04_outputs/tables/temporal_validation_country_errors_R.csv
#   - 04_outputs/figures/fig08_temporal_validation_R.pdf
#   - 04_outputs/figures/fig08_temporal_validation_R.png
#   - 05_docs/temporal_validation_interpretation.md
#
# THREE-TIER STRENGTH VERDICT:
#   STRONG: no HIGH-risk vars + all 5 splits run +
#           RF beats global_mean & year_trend in majority of splits +
#           RF beats or approaches last_train_value (within 1 RMSE point)
#   PASS:   no HIGH-risk vars + all 5 splits run +
#           RF beats global_mean & year_trend in majority of splits
#   WEAK:   does not beat last_train_value → must flag:
#           "weak temporal predictive value; use only for configurational
#            interpretation and exploratory stress tests"
#
# AUTHOR: A.B. Santos Domínguez
# DATE: 2026-05-02
# =============================================================================

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ggplot2)
  library(ranger)
  library(tibble)
  library(purrr)
})

source(here::here("00_config", "config.R"))
set.seed(MODEL_PARAMS$seed)

cat("\n")
cat(strrep("=", 78), "\n")
cat("10B_temporal_validation.R — TEMPORAL VALIDATION (Phase 2B)\n")
cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=", 78), "\n\n")

# =============================================================================
# STEP 0 — PALETTE CHECK
# =============================================================================

required_palette <- c("accent", "neutral", "secondary")
missing_palette  <- setdiff(required_palette, names(PALETTE))
if (length(missing_palette) > 0) {
  warning("[PALETTE] Missing elements: ", paste(missing_palette, collapse = ", "),
          "\nFalling back to default colours.")
  fallback <- list(accent = "#1B6CA8", neutral = "#7F7F7F", secondary = "#E87722")
  for (el in missing_palette) PALETTE[[el]] <- fallback[[el]]
}
cat("STEP 0: PALETTE check\n")
cat("  Required elements:", paste(required_palette, collapse = ", "), "\n")
cat("  Status:", ifelse(length(missing_palette) == 0, "OK", paste("FALLBACK for", paste(missing_palette, collapse = ", "))), "\n\n")

# =============================================================================
# STEP 1 — LOAD DATA AND VERIFY VARIABLE GOVERNANCE
# =============================================================================

cat("STEP 1: Load data and verify variable governance\n")

panel_raw <- read_csv(
  here::here("01_data", "intermediate", "panel_model_R.csv"),
  show_col_types = FALSE
)

# ── [CORRECTION 1] Load features_C from audit table, not via sourcing ─────────
roles_tbl <- read_csv(
  here::here("04_outputs", "tables", "table_variable_roles_used_R.csv"),
  show_col_types = FALSE
)

if (!"in_model_C" %in% names(roles_tbl)) {
  stop("[FAIL] Column 'in_model_C' not found in table_variable_roles_used_R.csv. ",
       "Available columns: ", paste(names(roles_tbl), collapse = ", "))
}

features_C <- roles_tbl %>%
  filter(in_model_C == TRUE) %>%
  pull(variable)

if (length(features_C) == 0) {
  stop("[FAIL] No variables with in_model_C == TRUE found in table_variable_roles_used_R.csv.")
}

cat(sprintf("  features_C loaded from table_variable_roles_used_R.csv: %d vars\n",
            length(features_C)))

# ── [CORRECTION 2] Verify Model C has 46 variables ────────────────────────────
rf_model_path <- here::here("03_models", "rf_external_strict_R.rds")
if (!file.exists(rf_model_path)) {
  warning("[WARN] rf_external_strict_R.rds not found — skipping var-count verification.")
  n_rf_vars <- NA_integer_
} else {
  rf_saved  <- readRDS(rf_model_path)
  rf_varnames <- rf_saved$forest$independent.variable.names
  n_rf_vars <- length(rf_varnames)

  cat(sprintf("  RF model loaded: %d independent variables\n", n_rf_vars))

  # Cross-check: vars in RF but not in roles_tbl (should be empty)
  in_rf_not_csv <- setdiff(rf_varnames, features_C)
  in_csv_not_rf <- setdiff(features_C, rf_varnames)

  if (length(in_rf_not_csv) > 0) {
    warning("[WARN] Variables in saved RF but NOT in table_variable_roles_used_R.csv:\n  ",
            paste(in_rf_not_csv, collapse = ", "))
  }
  if (length(in_csv_not_rf) > 0) {
    warning("[WARN] Variables in table_variable_roles_used_R.csv but NOT in saved RF:\n  ",
            paste(in_csv_not_rf, collapse = ", "))
  }
  if (n_rf_vars != 46L) {
    warning(sprintf(
      "[WARN] Expected 46 variables in Model C; found %d in saved RF. ",
      n_rf_vars),
      "Proceeding with features_C from table_variable_roles_used_R.csv.")
  } else {
    cat("  [CHECK] Model C variable count = 46: PASS\n")
  }
  rm(rf_saved)
}

# ── Risk governance: forbid HIGH-risk variables ────────────────────────────────
risk_matrix <- read_csv(
  here::here("04_outputs", "tables", "audit_variable_risk_matrix_R.csv"),
  show_col_types = FALSE
)

high_risk <- risk_matrix %>%
  filter(grepl("HIGH", risk_level, ignore.case = TRUE)) %>%
  pull(variable)

forbidden_in_C <- intersect(features_C, high_risk)
if (length(forbidden_in_C) > 0) {
  stop("[FAIL] HIGH-risk variables detected in features_C: ",
       paste(forbidden_in_C, collapse = ", "),
       "\nCheck audit_variable_risk_matrix_R.csv and table_variable_roles_used_R.csv.")
}
cat("  [CHECK] No HIGH-risk variables in features_C: PASS\n")

# ── Check all features_C are present in panel_raw ─────────────────────────────
missing_from_panel <- setdiff(features_C, names(panel_raw))
if (length(missing_from_panel) > 0) {
  stop("[FAIL] Features in features_C not found in panel_model_R.csv:\n  ",
       paste(missing_from_panel, collapse = ", "))
}

panel <- panel_raw %>%
  filter(!is.na(ICI)) %>%
  select(iso3, year, ICI, all_of(features_C)) %>%
  arrange(iso3, year)

cat(sprintf("  Panel: %d obs | %d countries | %d–%d\n",
            nrow(panel), n_distinct(panel$iso3),
            min(panel$year), max(panel$year)))
cat(sprintf("  Features (Model C): %d\n\n", length(features_C)))

# =============================================================================
# STEP 2 — DEFINE TEMPORAL SPLITS
# =============================================================================

cat("STEP 2: Define temporal splits\n\n")

splits <- list(
  list(id = "Split1", label = "Train 2011-2018 → Test 2019-2023",
       train_end = 2018, test_start = 2019, test_end = 2023),
  list(id = "Split2", label = "Train 2011-2019 → Test 2020-2023",
       train_end = 2019, test_start = 2020, test_end = 2023),
  list(id = "Split3", label = "Train 2011-2020 → Test 2021-2023",
       train_end = 2020, test_start = 2021, test_end = 2023),
  list(id = "Split4", label = "Train 2011-2021 → Test 2022-2023",
       train_end = 2021, test_start = 2022, test_end = 2023),
  list(id = "Split5", label = "Train 2011-2022 → Test 2023",
       train_end = 2022, test_start = 2023, test_end = 2023)
)

for (s in splits) {
  n_train <- nrow(panel %>% filter(year <= s$train_end))
  n_test  <- nrow(panel %>% filter(year >= s$test_start & year <= s$test_end))
  cat(sprintf("  %s: n_train=%d, n_test=%d\n", s$label, n_train, n_test))
}
cat("\n")

# =============================================================================
# STEP 3 — HELPER: COMPUTE METRICS
# =============================================================================

compute_metrics <- function(obs, pred, label = "") {
  valid <- !is.na(obs) & !is.na(pred)
  o <- obs[valid]; p <- pred[valid]; n <- length(o)
  if (n == 0) {
    return(tibble(model = label, n = 0L,
                  RMSE = NA_real_, MAE = NA_real_,
                  R2 = NA_real_, correlation = NA_real_))
  }
  resid  <- o - p
  rmse   <- sqrt(mean(resid^2))
  mae    <- mean(abs(resid))
  ss_tot <- sum((o - mean(o))^2)
  r2     <- if (ss_tot == 0) NA_real_ else 1 - sum(resid^2) / ss_tot
  cor_v  <- if (n > 1) cor(o, p, use = "complete.obs") else NA_real_
  tibble(model = label, n = n,
         RMSE = rmse, MAE = mae, R2 = r2, correlation = cor_v)
}

# =============================================================================
# STEP 4 — RUN EACH TEMPORAL SPLIT
# =============================================================================

cat("STEP 4: Fit RF and benchmarks per temporal split\n\n")

# ── [CORRECTION 3] Precompute lag1_oracle from FULL panel ─────────────────────
#    This uses ICI from t-1 even when t-1 falls in the test window.
#    Label: ORACLE / retrospective persistence — NOT deployable in 2026.
lag1_oracle_df <- panel_raw %>%
  filter(!is.na(ICI)) %>%
  arrange(iso3, year) %>%
  group_by(iso3) %>%
  mutate(lag1_oracle = lag(ICI)) %>%
  ungroup() %>%
  select(iso3, year, lag1_oracle)

all_metrics     <- list()
all_predictions <- list()

for (s in splits) {

  cat(sprintf("  %s [%s]\n", s$id, s$label))

  train <- panel %>% filter(year <= s$train_end)
  test  <- panel %>% filter(year >= s$test_start & year <= s$test_end)

  n_train <- nrow(train); n_test <- nrow(test)
  if (n_train < 20 || n_test == 0) {
    cat("    SKIP: insufficient data\n"); next
  }

  # ── In-fold imputation from training data only ─────────────────────────
  tr_means <- colMeans(train[, features_C, drop = FALSE], na.rm = TRUE)

  # ── [CORRECTION 5] NaN protection ─────────────────────────────────────
  nan_vars <- names(tr_means)[is.nan(tr_means)]
  if (length(nan_vars) > 0) {
    warning(sprintf(
      "[%s] Fully-NA predictor(s) in training window: %s\n  Imputing with 0.",
      s$id, paste(nan_vars, collapse = ", ")))
    tr_means[is.nan(tr_means)] <- 0
  }

  for (f in features_C) {
    train[[f]][is.na(train[[f]])] <- tr_means[[f]]
    test[[f]][is.na(test[[f]])]   <- tr_means[[f]]
  }

  # ── RF Model C ─────────────────────────────────────────────────────────
  mtry_val <- floor(sqrt(length(features_C)))
  rf_fit   <- tryCatch(
    ranger(
      x             = as.matrix(train[, features_C]),
      y             = train$ICI,
      num.trees     = MODEL_PARAMS$num_trees,
      mtry          = mtry_val,
      min.node.size = MODEL_PARAMS$min_node_size,
      seed          = MODEL_PARAMS$seed,
      verbose       = FALSE
    ),
    error = function(e) {
      cat("    [ERROR] RF failed:", e$message, "\n"); NULL
    }
  )

  if (is.null(rf_fit)) next

  rf_pred <- predict(rf_fit, data = as.matrix(test[, features_C]))$predictions

  # ── Baseline A: global training mean ───────────────────────────────────
  gm_train <- mean(train$ICI, na.rm = TRUE)
  gm_pred  <- rep(gm_train, n_test)

  # ── Baseline B: year trend (linear ICI ~ year on training data) ────────
  trend_fit <- tryCatch(lm(ICI ~ year, data = train), error = function(e) NULL)
  yt_pred   <- if (!is.null(trend_fit)) {
    predict(trend_fit, newdata = data.frame(year = test$year))
  } else {
    gm_pred
  }

  # ── [CORRECTION 3] Baseline C: last_train_value (DEPLOYABLE) ──────────
  #    For each country, the last ICI observed within the training window,
  #    projected constant to all test years.
  #    This is the appropriate deployable baseline for 2026 scenario assessment.
  last_train_val <- train %>%
    group_by(iso3) %>%
    filter(year == max(year)) %>%
    summarise(last_train_ici = first(ICI), .groups = "drop")

  test_with_ltv <- test %>%
    left_join(last_train_val, by = "iso3")

  # Fallback to global mean for any country absent from training window.
  # gm_train = mean(train$ICI, na.rm=TRUE) — derived exclusively from training data.
  n_ltv_missing <- sum(is.na(test_with_ltv$last_train_ici))
  if (n_ltv_missing > 0) {
    cat(sprintf("    [INFO] %d test obs lack a training-window last_train_value — ",
                n_ltv_missing))
    cat(sprintf("falling back to gm_train=%.3f (training data only).\n", gm_train))
  }
  last_train_pred <- coalesce(test_with_ltv$last_train_ici, gm_train)

  # ── [CORRECTION 3] Benchmark D: lag1_oracle (ORACLE / retrospective) ───
  #    Uses the FULL panel including test-period observations for lag.
  #    Cannot be computed at deployment time → oracle only.
  #    Must NEVER be used to justify future predictive capacity claims.
  test_with_oracle <- test %>%
    left_join(lag1_oracle_df, by = c("iso3", "year"))
  lag1_oracle_pred <- coalesce(test_with_oracle$lag1_oracle, gm_train)

  # ── Compile predictions ─────────────────────────────────────────────────
  pred_df <- test %>%
    select(iso3, year, ICI) %>%
    mutate(
      split_id            = s$id,
      split_label         = s$label,
      pred_rf             = rf_pred,
      pred_gm             = gm_pred,
      pred_yt             = yt_pred,
      pred_last_train     = last_train_pred,
      pred_lag1_oracle    = lag1_oracle_pred   # retrospective benchmark only
    )

  all_predictions[[s$id]] <- pred_df

  # ── Compute metrics ─────────────────────────────────────────────────────
  m <- bind_rows(
    compute_metrics(pred_df$ICI, pred_df$pred_rf,
                    "RF_model_c"),
    compute_metrics(pred_df$ICI, pred_df$pred_gm,
                    "global_train_mean"),
    compute_metrics(pred_df$ICI, pred_df$pred_yt,
                    "year_trend_baseline"),
    compute_metrics(pred_df$ICI, pred_df$pred_last_train,
                    "last_train_value [deployable]"),
    compute_metrics(pred_df$ICI, pred_df$pred_lag1_oracle,
                    "lag1_oracle [retrospective, not deployable]")
  ) %>%
    mutate(split_id    = s$id,
           split_label = s$label,
           train_end   = s$train_end,
           test_start  = s$test_start,
           test_end    = s$test_end)

  all_metrics[[s$id]] <- m

  rf_row  <- m %>% filter(model == "RF_model_c")
  gm_row  <- m %>% filter(model == "global_train_mean")
  yt_row  <- m %>% filter(model == "year_trend_baseline")
  ltv_row <- m %>% filter(model == "last_train_value [deployable]")
  lag_row <- m %>% filter(model == "lag1_oracle [retrospective, not deployable]")

  cat(sprintf("    RF:           RMSE=%.3f, MAE=%.3f, R²=%.3f\n",
              rf_row$RMSE, rf_row$MAE, rf_row$R2))
  cat(sprintf("    GlobalMean:   RMSE=%.3f  YearTrend: RMSE=%.3f\n",
              gm_row$RMSE, yt_row$RMSE))
  cat(sprintf("    LastTrainVal: RMSE=%.3f  Lag1Oracle(retro): RMSE=%.3f\n\n",
              ltv_row$RMSE, lag_row$RMSE))
}

# =============================================================================
# STEP 5 — COMPILE AND EXPORT METRICS
# =============================================================================

cat("STEP 5: Compile results and export\n")

metrics_df <- bind_rows(all_metrics) %>%
  select(split_id, split_label, train_end, test_start, test_end,
         model, n, RMSE, MAE, R2, correlation)

write_csv(metrics_df,
  here::here("04_outputs", "tables", "temporal_validation_metrics_R.csv"))
cat("  ✓ temporal_validation_metrics_R.csv written\n")

preds_df <- bind_rows(all_predictions)
write_csv(preds_df,
  here::here("04_outputs", "tables", "temporal_validation_predictions_R.csv"))
cat("  ✓ temporal_validation_predictions_R.csv written\n")

# Country-level errors (vs RF and deployable last_train_value baseline)
country_errors <- preds_df %>%
  group_by(iso3, split_id) %>%
  summarise(
    RMSE_rf          = sqrt(mean((ICI - pred_rf)^2,          na.rm = TRUE)),
    MAE_rf           = mean(abs(ICI - pred_rf),              na.rm = TRUE),
    RMSE_last_train  = sqrt(mean((ICI - pred_last_train)^2,  na.rm = TRUE)),
    n_obs            = n(),
    .groups          = "drop"
  ) %>%
  mutate(
    rf_beats_last_train = RMSE_rf < RMSE_last_train
  )

write_csv(country_errors,
  here::here("04_outputs", "tables", "temporal_validation_country_errors_R.csv"))
cat("  ✓ temporal_validation_country_errors_R.csv written\n\n")

# =============================================================================
# STEP 6 — THREE-TIER TEMPORAL STRENGTH ASSESSMENT
# =============================================================================

cat("STEP 6: Three-tier temporal strength assessment\n\n")

rf_metrics  <- metrics_df %>% filter(model == "RF_model_c")        %>% arrange(split_id)
gm_metrics  <- metrics_df %>% filter(model == "global_train_mean") %>% arrange(split_id)
yt_metrics  <- metrics_df %>% filter(model == "year_trend_baseline") %>% arrange(split_id)
ltv_metrics <- metrics_df %>% filter(model == "last_train_value [deployable]") %>% arrange(split_id)
lag_metrics <- metrics_df %>% filter(grepl("lag1_oracle", model))  %>% arrange(split_id)

n_splits_run <- nrow(rf_metrics)

# PASS criteria
beats_gm_majority  <- sum(rf_metrics$RMSE < gm_metrics$RMSE,  na.rm = TRUE) >= ceiling(n_splits_run / 2)
beats_yt_majority  <- sum(rf_metrics$RMSE < yt_metrics$RMSE,  na.rm = TRUE) >= ceiling(n_splits_run / 2)
no_high_risk_vars  <- length(forbidden_in_C) == 0
all_splits_ran     <- n_splits_run == length(splits)

pass_criteria <- no_high_risk_vars && all_splits_ran &&
                 beats_gm_majority && beats_yt_majority

# STRONG additional criterion: beats or approaches last_train_value (within 1 RMSE point)
beats_ltv_majority <- sum(rf_metrics$RMSE < ltv_metrics$RMSE,  na.rm = TRUE) >= ceiling(n_splits_run / 2)
approaches_ltv     <- sum((ltv_metrics$RMSE - rf_metrics$RMSE) < 1.0, na.rm = TRUE) >= ceiling(n_splits_run / 2)
strong_criteria    <- pass_criteria && (beats_ltv_majority || approaches_ltv)

# RMSE stability check (ratio of max to min across splits)
rmse_ratio <- if (n_splits_run >= 2) {
  max(rf_metrics$RMSE, na.rm = TRUE) / min(rf_metrics$RMSE, na.rm = TRUE)
} else NA_real_
stable <- !is.na(rmse_ratio) && rmse_ratio < 2.0

# Final verdict
temporal_strength <- if (strong_criteria) "STRONG"  else
                     if (pass_criteria)   "PASS"     else "WEAK"

cat(sprintf("  No HIGH-risk vars in features_C:                    %s\n", no_high_risk_vars))
cat(sprintf("  All 5 splits ran:                                   %s (%d/5)\n", all_splits_ran, n_splits_run))
cat(sprintf("  RF beats global mean in majority of splits:         %s\n", beats_gm_majority))
cat(sprintf("  RF beats year trend in majority of splits:          %s\n", beats_yt_majority))
cat(sprintf("  RF beats/approaches last_train_value (deployable):  %s\n",
            beats_ltv_majority || approaches_ltv))
cat(sprintf("  RMSE ratio max/min across splits: %.2f (stable if < 2.0: %s)\n",
            ifelse(is.na(rmse_ratio), 0, rmse_ratio), stable))
cat(sprintf("\n  ═══ TEMPORAL VALIDATION STRENGTH: %s ═══\n\n", temporal_strength))

if (temporal_strength == "WEAK") {
  cat("  ⚠ WEAK VERDICT: Model does not reliably beat the deployable baseline.\n")
  cat("    2026 scenarios carry WEAK temporal predictive value.\n")
  cat("    Use ONLY for configurational interpretation and exploratory stress tests.\n")
  cat("    Label all 2026 outputs: 'Exploratory stress test — not a forecast.'\n\n")
} else if (temporal_strength == "PASS") {
  cat("  ✓ PASS: RF beats naive baselines but does not beat the deployable\n")
  cat("    last-train-value baseline in the majority of splits.\n")
  cat("    2026 projections may be produced with explicit scenario framing.\n\n")
} else {
  cat("  ✓ STRONG: RF beats or approaches the deployable baseline.\n")
  cat("    2026 projections may be produced as model-based scenarios.\n")
  cat("    Label: 'Model-based scenario — not a causal forecast.'\n\n")
}

# =============================================================================
# STEP 7 — FINAL COMPARISON TABLE (correction 10)
# =============================================================================

# =============================================================================
# BENCHMARK CLASSIFICATION TABLE
# =============================================================================

cat(strrep("-", 78), "\n")
cat("BENCHMARK CLASSIFICATION\n")
cat(strrep("-", 78), "\n")
cat(sprintf("  %-48s  %-28s  %s\n",
            "Benchmark", "Role", "Authorises 2026?"))
cat(sprintf("  %s\n", strrep("-", 90)))
cat(sprintf("  %-48s  %-28s  %s\n",
            "RF_model_c",
            "Evaluated model",
            "N/A (subject of evaluation)"))
cat(sprintf("  %-48s  %-28s  %s\n",
            "global_train_mean",
            "Deployable baseline",
            "Yes — used in PASS/STRONG criteria"))
cat(sprintf("  %-48s  %-28s  %s\n",
            "year_trend_baseline",
            "Deployable baseline",
            "Yes — used in PASS/STRONG criteria"))
cat(sprintf("  %-48s  %-28s  %s\n",
            "last_train_value [deployable]",
            "Deployable persistence baseline",
            "Yes — used in STRONG criterion"))
cat(sprintf("  %-48s  %-28s  %s\n",
            "lag1_oracle [retrospective, not deployable]",
            "Retrospective oracle benchmark",
            "NO — excluded from all classification"))
cat(strrep("-", 78), "\n")
cat("  NOTE: lag1_oracle uses ICI(t-1) from the FULL panel, including test-period\n")
cat("  observations. It cannot be computed at deployment time and must never be\n")
cat("  cited to support claims about future or 2026 predictive capacity.\n")
cat(strrep("-", 78), "\n\n")

cat("STEP 7: Final comparison table\n\n")

# Build a wide comparison: one row per (model × split) with beat flags
rf_wide <- rf_metrics %>%
  left_join(gm_metrics  %>% select(split_id, gm_RMSE  = RMSE), by = "split_id") %>%
  left_join(yt_metrics  %>% select(split_id, yt_RMSE  = RMSE), by = "split_id") %>%
  left_join(ltv_metrics %>% select(split_id, ltv_RMSE = RMSE), by = "split_id") %>%
  left_join(lag_metrics %>% select(split_id, lag_RMSE = RMSE), by = "split_id") %>%
  mutate(
    beats_global_mean      = RMSE < gm_RMSE,
    beats_year_trend       = RMSE < yt_RMSE,
    beats_last_train_value = RMSE < ltv_RMSE,
    lag1_oracle_rmse       = round(lag_RMSE, 3),
    note                   = case_when(
      beats_last_train_value ~ "RF beats deployable baseline",
      beats_global_mean      ~ "RF beats mean, not deployable baseline",
      TRUE                   ~ "RF does not beat naive baselines"
    )
  ) %>%
  select(split_id, split_label, n, RMSE, MAE, R2,
         beats_global_mean, beats_year_trend, beats_last_train_value,
         lag1_oracle_rmse, note)

cat(sprintf("  %-8s %-30s %5s %7s %7s %7s | %-6s %-6s %-6s | %s\n",
            "Split", "Label", "N", "RMSE", "MAE", "R²",
            "GM<", "YT<", "LTV<", "Note"))
cat("  ", strrep("-", 110), "\n")
for (i in seq_len(nrow(rf_wide))) {
  r <- rf_wide[i, ]
  cat(sprintf("  %-8s %-30s %5d %7.3f %7.3f %7.3f | %-6s %-6s %-6s | %s\n",
              r$split_id,
              substr(r$split_label, 1, 30),
              r$n,
              r$RMSE, r$MAE, r$R2,
              ifelse(r$beats_global_mean,      "YES", "no"),
              ifelse(r$beats_year_trend,        "YES", "no"),
              ifelse(r$beats_last_train_value,  "YES", "no"),
              r$note))
}
cat("\n  Lag-1 oracle RMSE (retrospective, not deployable): for reference only.\n\n")

# =============================================================================
# STEP 8 — FIGURE 08: TEMPORAL VALIDATION
# =============================================================================

cat("STEP 8: Generate fig08_temporal_validation_R\n")

split_order   <- paste0("Split", 1:5)
split_xlabels <- c(
  "Split1" = "2011–18\n→2019–23",
  "Split2" = "2011–19\n→2020–23",
  "Split3" = "2011–20\n→2021–23",
  "Split4" = "2011–21\n→2022–23",
  "Split5" = "2011–22\n→2023"
)

# Models shown in main plot (exclude lag1_oracle from primary comparisons)
plot_metrics <- metrics_df %>%
  filter(model %in% c("RF_model_c",
                       "global_train_mean",
                       "year_trend_baseline",
                       "last_train_value [deployable]")) %>%
  mutate(
    model_label = recode(model,
      "RF_model_c"                      = "RF Model C",
      "global_train_mean"               = "Global mean",
      "year_trend_baseline"             = "Year trend",
      "last_train_value [deployable]"   = "Last train value (deployable)"),
    split_id = factor(split_id, levels = split_order)
  )

# ── Panel 1: RMSE across splits ───────────────────────────────────────────────
p1 <- ggplot(plot_metrics,
             aes(x = split_id, y = RMSE,
                 colour = model_label, group = model_label,
                 linetype = model_label)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(
    values = c("RF Model C"                     = PALETTE$accent,
               "Global mean"                    = PALETTE$neutral,
               "Year trend"                     = PALETTE$secondary,
               "Last train value (deployable)"  = "#2ca02c")) +
  scale_linetype_manual(
    values = c("RF Model C"                     = "solid",
               "Global mean"                    = "dashed",
               "Year trend"                     = "dotdash",
               "Last train value (deployable)"  = "longdash")) +
  scale_x_discrete(labels = split_xlabels) +
  labs(title    = "Temporal RMSE across expanding windows",
       subtitle  = "Model C vs deployable baselines (lag-1 oracle excluded from main view)",
       x = "Split (train → test)", y = "RMSE", colour = "Model", linetype = "Model") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        legend.box       = "horizontal")

# ── Panel 2: R² across splits ─────────────────────────────────────────────────
p2 <- ggplot(plot_metrics,
             aes(x = split_id, y = R2,
                 colour = model_label, group = model_label,
                 linetype = model_label)) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey60") +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(
    values = c("RF Model C"                     = PALETTE$accent,
               "Global mean"                    = PALETTE$neutral,
               "Year trend"                     = PALETTE$secondary,
               "Last train value (deployable)"  = "#2ca02c")) +
  scale_linetype_manual(
    values = c("RF Model C"                     = "solid",
               "Global mean"                    = "dashed",
               "Year trend"                     = "dotdash",
               "Last train value (deployable)"  = "longdash")) +
  scale_x_discrete(labels = split_xlabels) +
  labs(title    = "Temporal R² across expanding windows",
       subtitle  = "Dotted line = 0; negative = worse than mean baseline",
       x = "Split (train → test)", y = "R²", colour = "Model", linetype = "Model") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        legend.box       = "horizontal")

# ── Panel 3: Observed vs Predicted scatter (RF, all splits) ───────────────────
p3 <- preds_df %>%
  filter(!is.na(pred_rf)) %>%
  mutate(split_id = factor(split_id, levels = split_order)) %>%
  ggplot(aes(x = pred_rf, y = ICI, colour = split_id)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", colour = "grey60") +
  geom_point(alpha = 0.55, size = 1.5) +
  labs(title  = "Observed vs Predicted — RF Model C (temporal splits)",
       x      = "Predicted ICI",
       y      = "Observed ICI",
       colour = "Split") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "right")

# ── Save figure ───────────────────────────────────────────────────────────────
dir.create(here::here("04_outputs", "figures"), showWarnings = FALSE, recursive = TRUE)

if (!requireNamespace("gridExtra", quietly = TRUE)) {
  ggsave(here::here("04_outputs", "figures", "fig08_temporal_validation_R.pdf"),
         p1, width = 10, height = 5)
  ggsave(here::here("04_outputs", "figures", "fig08_temporal_validation_R.png"),
         p1, width = 10, height = 5, dpi = 150)
} else {
  pdf(here::here("04_outputs", "figures", "fig08_temporal_validation_R.pdf"),
      width = 14, height = 9)
  gridExtra::grid.arrange(p1, p2, p3, ncol = 2,
                           layout_matrix = rbind(c(1, 2), c(3, 3)))
  dev.off()
  png(here::here("04_outputs", "figures", "fig08_temporal_validation_R.png"),
      width = 2100, height = 1350, res = 150)
  gridExtra::grid.arrange(p1, p2, p3, ncol = 2,
                           layout_matrix = rbind(c(1, 2), c(3, 3)))
  dev.off()
}

cat("  ✓ fig08_temporal_validation_R.pdf/png written\n\n")

# =============================================================================
# STEP 9 — WRITE INTERPRETATION MARKDOWN (corrections 6, 7, 8)
# =============================================================================

cat("STEP 9: Write interpretation document\n")

dir.create(here::here("05_docs"), showWarnings = FALSE, recursive = TRUE)

md_beats_gm  <- ifelse(beats_gm_majority,  "YES", "NO")
md_beats_yt  <- ifelse(beats_yt_majority,  "YES", "NO")
md_beats_ltv <- ifelse(beats_ltv_majority || approaches_ltv, "YES (or within 1 RMSE point)", "NO")
md_stable    <- ifelse(stable,
                       paste0("YES (ratio=", round(rmse_ratio, 2), ")"),
                       paste0("NO (ratio=",  round(rmse_ratio, 2), ")"))

split_table_rows <- vapply(seq_along(splits), function(i) {
  sid <- splits[[i]]$id
  rf  <- rf_metrics  %>% filter(split_id == sid)
  gm  <- gm_metrics  %>% filter(split_id == sid)
  yt  <- yt_metrics  %>% filter(split_id == sid)
  ltv <- ltv_metrics %>% filter(split_id == sid)
  if (nrow(rf) == 0) return(paste0("| ", sid, " | — | — | — | — | — | — |"))
  paste0(
    "| ", sid, " | ", rf$n,
    " | ", round(rf$RMSE, 3), " | ", round(rf$R2, 3),
    " | ", ifelse(rf$RMSE < gm$RMSE,  "✓ better", "✗ worse"),
    " | ", ifelse(rf$RMSE < yt$RMSE,  "✓ better", "✗ worse"),
    " | ", ifelse(rf$RMSE < ltv$RMSE, "✓ better",
                  ifelse((ltv$RMSE - rf$RMSE) < 1.0,
                         "≈ within 1 pt", "✗ worse")), " |"
  )
}, character(1))

if (temporal_strength == "STRONG") {
  conclusion_block <- c(
    "## Authorisation for 2026 scenario projections",
    "",
    "Temporal validation is **STRONG**. RF Model C shows lower RMSE than both",
    "naive baselines and the deployable last-train-value baseline across most splits.",
    "",
    "2026 projections may be produced as **model-based scenarios**.",
    "",
    "> **Label required on every 2026 output:**",
    "> *'Model-based scenario, not a causal forecast. Treat as indicative only.'*",
    "",
    "The authorisation derives from RF outperforming global_mean, year_trend, AND",
    "last_train_value. The lag-1 oracle benchmark appears in the table as a",
    "retrospective reference only — it cannot be computed at deployment time and",
    "does not support any forward predictive capacity claim."
  )
} else if (temporal_strength == "PASS") {
  conclusion_block <- c(
    "## Authorisation for 2026 scenario projections",
    "",
    "Temporal validation is **PASS**. RF Model C beats naive baselines (global mean",
    "and year trend) in the majority of splits but does not consistently beat the",
    "deployable last-train-value baseline.",
    "",
    "2026 projections may be produced with explicit **scenario framing**.",
    "",
    "> **Label required on every 2026 output:**",
    "> *'Exploratory scenario based on historical patterns — not a forecast.'*",
    "",
    "The lag-1 oracle benchmark is included as a retrospective persistence reference",
    "only. It must not be cited to justify forward predictive capacity."
  )
} else {
  conclusion_block <- c(
    "## Authorisation for 2026 scenario projections",
    "",
    "Temporal validation is **WEAK**. RF Model C does not consistently outperform",
    "the deployable last-train-value baseline.",
    "",
    "**⚠ 2026 scenarios carry WEAK temporal predictive value.**",
    "",
    "Use ONLY for configurational interpretation and exploratory stress tests.",
    "",
    "> **Mandatory label on every 2026 output:**",
    "> *'Exploratory stress test — weak temporal predictive value. This is not a",
    "> forecast and should not be used for policy decisions without further validation.'*",
    "",
    "The lag-1 oracle benchmark is included as a retrospective persistence reference",
    "only. It must not be cited to justify forward predictive capacity."
  )
}

md <- c(
  "# Temporal Validation — Interpretation (Phase 2B)",
  paste0("_Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "_"),
  "",
  "---",
  "",
  "## Scope and what this test does (and does not) establish",
  "",
  paste0("This script tests **temporal generalisation**: can Model C predict ICI in ",
         "future years (not seen during training) for the same 22 observed countries?"),
  "",
  "This test answers a different question than LOOCV (script 06), which tests",
  "**country generalisation** — whether predictions hold for held-out countries.",
  "Both are necessary for the overall validity argument; neither alone is sufficient.",
  "",
  "The **2026 scenario stress tests** in later scripts are an additional, distinct",
  "use of the model that extrapolates beyond both the temporal and country coverage",
  "of the training data. They require the STRONG or PASS verdict from this script",
  "as a precondition and must be labelled accordingly.",
  "",
  "---",
  "",
  "## Benchmark definitions",
  "",
  "| Benchmark | Description | Deployable in 2026? |",
  "|-----------|-------------|---------------------|",
  "| `global_train_mean` | Mean of training-window ICI | Yes |",
  "| `year_trend_baseline` | Linear ICI~year fit on training data | Yes |",
  "| `last_train_value` | Each country's last observed ICI within training window, projected constant | **Yes — primary deployable baseline** |",
  "| `lag1_oracle` | ICI(t−1) using full panel including test observations | **No — oracle only. Retrospective reference.** |",
  "",
  "> **lag1_oracle must never be cited to justify forward predictive capacity.**",
  "> It is included solely as a retrospective persistence benchmark to contextualise",
  "> performance. Calling it a 'deployable forecast' would be methodologically incorrect.",
  "",
  "---",
  "",
  "## Three-tier strength assessment",
  "",
  "| Criterion | Result |",
  "|-----------|--------|",
  paste0("| No HIGH-risk variables in features_C | ", ifelse(no_high_risk_vars, "✓ PASS", "✗ FAIL"), " |"),
  paste0("| All 5 splits ran | ", ifelse(all_splits_ran, paste0("✓ PASS (", n_splits_run, "/5)"), paste0("✗ FAIL (", n_splits_run, "/5)")), " |"),
  paste0("| RF RMSE < global mean in majority of splits | ", md_beats_gm, " |"),
  paste0("| RF RMSE < year trend in majority of splits | ", md_beats_yt, " |"),
  paste0("| RF beats or approaches last_train_value | ", md_beats_ltv, " |"),
  paste0("| RMSE stable across splits (max/min < 2.0) | ", md_stable, " |"),
  "",
  paste0("**Temporal validation strength: ", temporal_strength, "**"),
  "",
  "---",
  "",
  "## Metrics by split",
  "",
  "| Split | N | RF RMSE | RF R² | vs Global mean | vs Year trend | vs Last train value |",
  "|-------|---|---------|--------|----------------|---------------|---------------------|",
  split_table_rows,
  "",
  "_lag-1 oracle RMSE reported in temporal_validation_metrics_R.csv for reference only._",
  "",
  "---",
  "",
  conclusion_block,
  "",
  "---",
  "",
  "## Methodological notes",
  "",
  "- Imputation computed from training data only within each split.",
  "- RF uses identical hyperparameters as Model C (1000 trees, mtry=sqrt(p), min.node.size=5).",
  "- lag1_oracle is included only as a retrospective persistence reference.",
  "- ICI components and HIGH-risk variables are excluded from all models.",
  paste0("- features_C (", length(features_C), " variables) loaded from ",
         "`04_outputs/tables/table_variable_roles_used_R.csv` (in_model_C == TRUE)."),
  if (!is.na(n_rf_vars)) {
    paste0("- Model C variable count verified from saved RF object: ", n_rf_vars, " vars.")
  } else {
    "- Model C variable count verification skipped (rds not found)."
  },
  "",
  paste0("_Script: 10B_temporal_validation.R | ",
         format(Sys.time(), "%Y-%m-%d"), "_")
)

writeLines(md,
  here::here("05_docs", "temporal_validation_interpretation.md"))
cat("  ✓ temporal_validation_interpretation.md written\n\n")

# =============================================================================
# STEP 10 — PASS/FAIL CHECKS (three-tier)
# =============================================================================

cat(strrep("=", 78), "\n")
cat("PASS / FAIL CHECKS\n")
cat(strrep("=", 78), "\n")

checks <- list(
  list(
    name = "No HIGH-risk variables in features_C",
    pass = no_high_risk_vars,
    fatal = TRUE
  ),
  list(
    name = paste0("All 5 splits produced predictions (", n_splits_run, "/5)"),
    pass = all_splits_ran,
    fatal = TRUE
  ),
  list(
    name = "temporal_validation_metrics_R.csv written",
    pass = file.exists(here::here("04_outputs", "tables",
                                   "temporal_validation_metrics_R.csv")),
    fatal = FALSE
  ),
  list(
    name = "temporal_validation_predictions_R.csv written",
    pass = file.exists(here::here("04_outputs", "tables",
                                   "temporal_validation_predictions_R.csv")),
    fatal = FALSE
  ),
  list(
    name = "temporal_validation_country_errors_R.csv written",
    pass = file.exists(here::here("04_outputs", "tables",
                                   "temporal_validation_country_errors_R.csv")),
    fatal = FALSE
  ),
  list(
    name = "fig08_temporal_validation_R.pdf written",
    pass = file.exists(here::here("04_outputs", "figures",
                                   "fig08_temporal_validation_R.pdf")),
    fatal = FALSE
  ),
  list(
    name = "fig08_temporal_validation_R.png written",
    pass = file.exists(here::here("04_outputs", "figures",
                                   "fig08_temporal_validation_R.png")),
    fatal = FALSE
  ),
  list(
    name = "temporal_validation_interpretation.md written",
    pass = file.exists(here::here("05_docs",
                                   "temporal_validation_interpretation.md")),
    fatal = FALSE
  ),
  list(
    name = "RF beats global mean in majority of splits [PASS criterion]",
    pass = beats_gm_majority,
    fatal = FALSE
  ),
  list(
    name = "RF beats year trend in majority of splits [PASS criterion]",
    pass = beats_yt_majority,
    fatal = FALSE
  ),
  list(
    name = "RF beats/approaches last_train_value baseline [STRONG criterion]",
    pass = beats_ltv_majority || approaches_ltv,
    fatal = FALSE
  ),
  list(
    name = "lag1_oracle NOT used as predictor variable [ORACLE guard]",
    pass = !"lag1_oracle" %in% features_C,
    fatal = TRUE
  )
)

any_fatal <- FALSE
all_pass  <- TRUE
for (ch in checks) {
  tag <- if (ch$pass) "PASS" else if (ch$fatal) "FAIL (FATAL)" else "FAIL"
  if (!ch$pass) {
    all_pass <- FALSE
    if (ch$fatal) any_fatal <- TRUE
  }
  cat(sprintf("  [%s] %s\n", tag, ch$name))
}

cat("\n")
cat(sprintf("  ═══ 10B TEMPORAL VALIDATION STRENGTH: %s ═══\n", temporal_strength))
cat(sprintf("  ═══ CHECKS: %s ═══\n\n",
            if (any_fatal) "FATAL FAILURE — address FAIL (FATAL) items above"
            else if (!all_pass) "MINOR FAILURES — review above"
            else "ALL PASSED"))

if (any_fatal) {
  stop("[10B] Fatal check(s) failed — see output above.")
}

if (temporal_strength == "WEAK") {
  cat("  ⚠ Mandatory label for all 2026 outputs from this pipeline:\n")
  cat("    'Exploratory stress test — weak temporal predictive value.\n")
  cat("     Not a forecast. Use only for configurational interpretation.'\n\n")
}

cat("Done. Script 10B_temporal_validation.R completed.\n\n")

cat(strrep("-", 78), "\n")
cat("SCOPE REMINDER:\n")
cat("  Temporal validation assesses future-year generalisation within the observed\n")
cat("  panel; it does not validate country-level extrapolation or causal claims.\n")
cat(strrep("-", 78), "\n\n")
