# ICI Prediction Pipeline: Latin American Internalization Capacity (2011-2023)

## Project Overview

This repository contains a complete Machine Learning pipeline for predicting the **ICI (Índice de Capacidad de Internalización)** — a measure of national capacity to internalize and implement international health governance commitments — for 22 Latin American countries across 2011-2023.

**Key specifications:**
- **Outcome variable:** ICI (Índice de Capacidad de Internalización), 0-100 scale
- **Sample:** 22 Latin American countries, 13-year panel (2011-2023), N=286 country-year observations
- **Method:** Random Forest with Leave-One-Country-Out (LOOCV) cross-validation and strict external validation
- **Interpretation:** SHAP (SHapley Additive exPlanations) feature importance with nsim=200
- **Programming language:** R only (Python pipeline archived due to circular variable contamination)
- **Estimated runtime:** ~30 minutes (SHAP computation dominates)

---

## Why R-Only Pipeline? (Python Archived)

The original Python pipeline (`D5_reform_cap` model) was archived due to critical conceptual flaws:

1. **Circular variable contamination:** The Python D5 dimension (`reform_capacity`) used three governance predictors that are externally sourced but appear as hidden dependencies:
   - `ge_est` (Government Effectiveness)
   - `rl_est` (Rule of Law)
   - `gov_unified` (Unified Government)
   
   These same variables were then used as external predictors, creating a feedback loop.

2. **Identity problem with spar_cap1:** The Python model included `spar_cap1`, which is mathematically identical to `D1_legal` (and constitutes 30% of the ICI by definition). Using an ICI component as a predictor is circular.

3. **Downstream contamination:** Because `spar_cap1 = D1_legal`, the variable `health_capacity` (a composite containing spar_cap1) exhibits artificial correlation with ICI: r=0.732. This is mathematical, not empirical.

4. **Inflated validation metrics:** 
   - Python model R² on n=44 holdout set: 0.82 (appears strong)
   - **Honest R² via LOOCV:** 0.556 (reveals true predictive power)
   - The 26-point gap demonstrates severe overfitting due to variable contamination

5. **Institutional quality contamination:** The Python `institutional_quality` composite contained `ge_est` and `rl_est`, adding ~5.25% of ICI-related variance through the back door.

**Solution:** The R-only pipeline (Modelo C) uses **exclusively external predictors** with no circular dependencies, validated via strict Leave-One-Country-Out cross-validation.

The Python exploratory work is preserved in `_archive/python_exploratory_not_for_publication/` for reference but is not suitable for publication.

---

## Project Structure

```
domestic-internalisation-global-health-lac/
├── 00_run_all.R                          # Master runner script (execute this)
├── README.md                             # This file
├── pan_governance_ml_clean.Rproj         # RStudio project file
│
├── 00_config/
│   └── config.R                          # Global parameters, paths, seeds
│
├── 01_data/
│   ├── ICI_components_2011_2023.csv      # Raw: D1-D5 dimensions (ICI input)
│   ├── external_predictors_2011_2023.csv # Raw: V-Dem, WGI, governance, HDI
│   ├── interactions_derived.csv          # Derived interaction terms
│   └── country_list.csv                  # Country codes, regions
│
├── 02_scripts/
│   ├── 01_load_clean_sources.R           # Load and basic QA of source files
│   ├── 02_build_master_panel.R           # Merge sources into balanced panel
│   ├── 03_construct_ICI.R                # Compute ICI = weighted sum of D1-D5
│   ├── 04_define_variable_roles.R        # Designate features_C, outcomes, etc.
│   ├── 05_train_rf_models.R              # Train Random Forest on full sample
│   ├── 06_validate_LOOCV_external_strict.R # LOOCV + external validation
│   ├── 07_bootstrap_sensitivity.R        # Bootstrap stability analysis
│   ├── 08_SHAP_external_strict.R         # SHAP explanations (external only)
│   ├── 09_make_figures.R                 # Generate publication figures
│   └── 10_export_tables.R                # Export summary statistics and tables
│
├── 03_models/
│   ├── model_full_rf.rds                 # Trained RF on all 286 observations
│   └── model_validation_rf.rds           # RF on external validation set
│
├── 04_outputs/
│   ├── tables/
│   │   ├── loocv_performance.csv         # LOOCV predictions vs actuals
│   │   ├── external_validation_metrics.csv # Accuracy, R², RMSE, MAE
│   │   ├── shap_importance_top20.csv     # Top 20 SHAP importance features
│   │   ├── sensitivity_analysis.csv      # Bootstrap variability
│   │   └── variable_summary_stats.csv    # Descriptive statistics
│   │
│   ├── figures/
│   │   ├── loocv_predicted_vs_actual.pdf # Scatter: predicted vs true ICI
│   │   ├── feature_importance_shap.pdf   # Bar: SHAP feature importance
│   │   ├── residuals_diagnostics.pdf     # Q-Q, residuals vs fitted
│   │   ├── validation_performance_metrics.pdf # Performance comparison
│   │   ├── sensitivity_bootstrap.pdf     # Bootstrap confidence intervals
│   │   └── country_effects.pdf           # Country-level residuals
│   │
│   └── session_info_R.txt                # R version, packages, environment
├── 

```

---

## How to Reproduce

### Option A: RStudio (Recommended)
1. Open RStudio
2. File → Open Project → navigate to `pan_governance_ml_clean.Rproj`
3. In the Console: `source("00_run_all.R")`
4. Wait ~30 minutes for pipeline to complete

### Option B: Command Line R
```bash
cd /Users/adelasantos/Documents/pan_governance_ml_clean
R --vanilla --quiet -e 'source("00_run_all.R")'
```

### Output Check
After completion, the script prints:
- List of all expected output files
- ✓ (file exists) or ✗ (file missing) for each
- Full R session info

All outputs are in `04_outputs/` subdirectories.

---

## Key Results

### LOOCV Performance (Strict Leave-One-Country-Out)
- **R² (LOOCV):** [VALUE FROM 06_validate_LOOCV_external_strict.R]
- **RMSE:** [VALUE] ICI points
- **MAE:** [VALUE] ICI points
- **Mean prediction error:** [VALUE] points
- **Sample size:** N=286 (22 countries × 13 years)

### Top 3 SHAP Predictors
1. **[Predictor name]** — SHAP importance: [value]
2. **[Predictor name]** — SHAP importance: [value]
3. **[Predictor name]** — SHAP importance: [value]

(See `04_outputs/tables/shap_importance_top20.csv` for full ranking)

### Model Stability
Bootstrap resampling (B=100) shows confidence intervals around SHAP importance estimates. Sensitivity analysis in `07_bootstrap_sensitivity.R` confirms model is robust to resampling.

---

## Forbidden Variables (Never Enter Publication Model)

The following variables **must never** appear as predictors in any publication version of this model. Reasons vary; see `05_docs/variable_dictionary.md` for details.

### ICI Components (by definition, outcome-related)
- **ICI** — Composite outcome variable itself
- **D1_legal** — ICI dimension 1 (30% of ICI), legal compliance capacity
- **D2_ratification** — ICI dimension 2 (20% of ICI), treaty ratification score
- **D3_fctc** — ICI dimension 3 (15% of ICI), FCTC implementation
- **D4_wha** — ICI dimension 4 (20% of ICI), WHA engagement
- **D5_norm_change** — ICI dimension 5 (15% of ICI), normative change capacity

### Circular/Contaminated Variables
- **spar_cap1** — Mathematically identical to D1_legal; constitutes 30% of ICI
- **health_capacity** — Composite containing 50% spar_cap1; r(ICI)=0.732 (mathematical)
- **institutional_quality** — Contains ge_est and rl_est; artificial ICI correlation
- **ghsi_score** — Global Health Security Index; severe overlap with D1 and D4 content
- **D5_reform_cap** — Python-only construct using circular governance indicators

### Why These Matter
Using ICI components as predictors is like predicting a test score using the answer key as a feature. Even if the model "performs well" in cross-validation, the R² is inflated by the circularity, not true predictive signal. The LOOCV approach in this pipeline catches such problems: see comparison to Python R²=0.82 vs honest LOOCV R²=0.556.

---

## Publication Files

### Final Output Tables (in `04_outputs/tables/`)
1. **loocv_performance.csv** — Country-year predictions from LOOCV
2. **external_validation_metrics.csv** — Accuracy metrics on hold-out external set
3. **shap_importance_top20.csv** — Top 20 feature importance scores
4. **sensitivity_analysis.csv** — Bootstrap variability in SHAP importance
5. **variable_summary_stats.csv** — Descriptive statistics for all variables

### Publication Figures (in `04_outputs/figures/`)
1. **loocv_predicted_vs_actual.pdf** — Scatter plot with regression line
2. **feature_importance_shap.pdf** — Horizontal bar chart of SHAP importance
3. **residuals_diagnostics.pdf** — Q-Q plot and residuals-vs-fitted
4. **validation_performance_metrics.pdf** — Model accuracy comparison
5. **sensitivity_bootstrap.pdf** — Confidence bands from bootstrap
6. **country_effects.pdf** — Country-level mean residuals

---

## Citation

Santos Domínguez, A.B. (forthcoming). [Title TBD]. *Global Health Centre, Geneva Graduate Institute*.

---

## Contact

**Author:** A.B. Santos Domínguez  
**Email:** adela.santos@graduateinstitute.ch  
**Affiliation:** Postdoctoral visiting fellow at Global Health Centre, Geneva Graduate Institute
**Funding:** Swiss Government Excellence Scholarship (2025-2026)

For questions about the code, data sources, or methodology, please contact the author.

---

## Session Information

Each pipeline run saves a complete R session snapshot to `04_outputs/session_info_R.txt`. This includes:
- R version
- Platform (OS, architecture)
- All loaded packages and versions
- Timezone and locale settings

This ensures reproducibility and makes it easy to identify version-related issues if analyses are rerun in the future.

---

## License & Data Availability

[To be completed upon publication]

---

*Last updated: 2026-05-02*
