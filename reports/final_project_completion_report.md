# Final Project Completion Report

**Project Title:** Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System  
**Technology Stack:** **100% Pure R** (`R 4.6.1`, `44` verified CRAN packages; zero Python, YOLOv8, CNN/ResNet50, OpenCV, TensorFlow, or PyTorch)  
**Dataset:** Official UK Department for Transport (DfT) STATS19 Personal-Injury Collisions (`2023–2025`; `306,710` collisions; Open Government Licence v3.0)  
**Status:** **COMPLETE & END-TO-END VERIFIED (Phases 1–10)**

---

## 1. Transformation Summary & Architecture

This project completely transformed a legacy Python/YOLOv8/CNN CCTV computer-vision prototype (safely archived externally in `../AI-Powered Road Accident Detection_Legacy_CV_Backup`) into a modular, reproducible, academically rigorous **Pure-R Data Science Platform**:

- **Core Pipeline (`R/`):** `schema_config.R`, `data_import.R`, `data_cleaning.R`, `exploratory_analysis.R`, `statistical_analysis.R`, `geographical_analysis.R`, `predictive_modeling.R`, `model_evaluation.R`.
- **Interactive Dashboard (`dashboard/`):** `app.R`, `global.R`, `ui.R`, `server.R`, `www/custom.css`, and `7` modular page files (`mod_overview.R`, `mod_eda.R`, `mod_statistics.R`, `mod_geographical.R`, `mod_ml.R`, `mod_prediction.R`, `mod_methodology.R`).
- **Saved Models & Spatial Bundles:** `models/*.rds` (`7` artifacts including `phase7_dashboard_bundle.rds` with `B = 2,000` bootstrap CIs) and `outputs/spatial/phase6_spatial_results.rds`.
- **Analytical Outputs & Automated Reports:** `60` CSV tables (`outputs/tables/`), `31` publication-quality 300-DPI figures + interactive Leaflet map (`outputs/figures/`), `reports/final_analytical_report.Rmd` → `reports/final_analytical_report.html`, `README.md`, `main.R`, and `tests/test_pipeline.R`.

---

## 2. Phases Completed (Phases 1–10)

| Phase | Deliverable | Status & Key Outcome |
|---|---|---|
| **Phase 1** | Existing Project Analysis | Audited legacy CV project; archived Python/CCTV codebase safely outside workspace. |
| **Phase 2** | Dataset Collection & Understanding | Acquired & harmonized UK DfT STATS19 `2023–2025` collision & vehicle data (`306,710 × 34`, `0` duplicates) using official `2025` Excel Data Guide. |
| **Phase 3** | Data Cleaning & Preprocessing | Preserved 100% of `306,710` rows (`79` columns), resolved structural non-junction missingness (`144,706` rows), isolated post-outcome leakage in `ml_feature_role_manifest.csv`. |
| **Phase 4** | Exploratory Data Analysis | Generated `14` EDA tables, `15` 300-DPI figures (`01`–`15`), and `reports/phase4_eda_report.md`. |
| **Phase 5** | Statistical Analysis & Verification | Executed family-wise BH-FDR Chi-square tests (Monte Carlo where required), Cramér's $V$ (`V <= 0.101`), 95% conditional proportion-difference CIs, and 5-variable ordinal/numeric Spearman matrix (`10` tables, Figures `16`–`20`). |
| **Phase 6** | Geographical & Hotspot Analysis | Performed `EPSG:27700` British National Grid spatial econometrics on a complete Great Britain land lattice (`3,040` `10 km` hexagons including `501` zero-collision cells): Global Moran's $I = 0.7846$ (`p = 0.001`), `374` LISA High–High cells holding `63.78%` of collisions, complete-lattice `Gini = 0.8087`, and $3 \times 3$ projected DBSCAN sensitivity (`9` tables, Figures `21`–`25`, interactive HTML map). |
| **Phase 7** | Predictive Modeling & Final Audit | Trained 4 pure-R model families + baselines strictly on `2023–2024` (`205,185` rows) using `21` pre-outcome features (`58` excluded); evaluated once on untouched `2025` holdout (`101,525` rows) with **`B = 2,000`** stratified bootstrap 95% CIs, calibration assessment, complete-substantive-record sensitivity audit, and exact TreeSHAP (`13` tables, Figures `26`–`31`). |
| **Phase 8** | Interactive R Shiny Dashboard | Built and verified a 7-page modular Shiny dashboard with dynamic EDA filters, Leaflet hotspot maps, ML diagnostics, and a live pre-outcome predictor clearly separating **Original XGBoost Predicted Probabilities** from **OOF-Threshold-Adjusted Triage Classification**. |
| **Phase 9** | Automated Reporting & Documentation | Created `reports/final_analytical_report.Rmd` (rendered to self-contained HTML), `README.md`, and `main.R`. |
| **Phase 10** | Final Testing & Integration | Created and executed `tests/test_pipeline.R` (`83/83` `testthat` assertions passed), verified live HTTP launch, HTML report rendering, `main.R --check`, and dataset MD5 immutability. |

---

## 3. Key Analytical & Modeling Results (Untouched 2025 Holdout, `n = 101,525`)

- **Overall Macro-F1 Leader:** `XGBoost (Unweighted + OOF Threshold 1.0 / 2.4 / 12.0)` — `0.432` (95% CI `[0.427, 0.437]`).
- **Fatal Recall & Balanced Accuracy Leader:** `Decision Tree (Weighted)` (`31.5%` Fatal recall at `5.1%` prec) and `XGBoost (Weighted, γ = 0.75)` (`30.2%` Fatal recall at `7.1%` prec; highest Balanced Accuracy `0.473` `[0.465, 0.480]`).
- **Non-Trivial Fatal Precision Leader:** `XGBoost (Inside-Fold Downsampled 6:4:1)` — `13.0%` Fatal precision (`9.1×` prevalence) at `9.1%` recall.
- **Original Probability Estimation & Ranking Leader:** `XGBoost (Unweighted)` — `Log-Loss = 0.589`, `Brier = 0.368`, empirical `Fatal ECE = 0.00078`, `Fatal PR-AUC = 0.0722` (`5.05×` prevalence), `Macro ROC-AUC = 0.712`.
- **Sensitivity & Interpretability:** Physical crash predictors (`speed_limit_clean`, `number_of_vehicles`, `primary_vehicle_type_clean`, `involves_motorcycle`, `urban_rural_clean`, `hour`, `light_conditions_clean`) dominate exact TreeSHAP; `"Unknown"` reporting-proxy levels account for only `3.10%` of Fatal and `8.03%` of Serious SHAP.

---

## 4. Phase 10 Testing & Verification Outcomes

| Verification Check | Command / Tool | Result |
|---|---|---|
| **End-to-End Test Suite** | `testthat::test_file("tests/test_pipeline.R")` | **PASS** (`83/83` assertions passed, `0` failures, `0` errors; `0` Python/CV files; all `44` R packages; all `7` Shiny modules + live predictor verified) |
| **Automated HTML Report** | `Rscript main.R --report` | **PASS** (`33/33` chunks rendered cleanly to `reports/final_analytical_report.html`) |
| **Live Shiny HTTP Launch** | `shiny::runApp("dashboard", port = 7891)` | **PASS** (HTTP `200 OK`, title verified, clean boot in `~6 s`) |
| **Project Integrity & MD5** | `Rscript main.R --check` | **PASS** — Raw MD5 `c76b8e8001631355369365a41d703994` (**MATCH**); Cleaned MD5 `9e523a3f08fee5d011894862e35a2893` (**MATCH**) |

---

## 5. Remaining Methodological Limitations

1. **No Exposure Denominators:** STATS19 lacks traffic volume, vehicle-kilometres travelled, or population-at-risk denominators; spatial counts and models do not measure exposure-adjusted road-safety risk.
2. **Conditional Severity Scope:** Predictive models estimate severity conditional on a police-reported collision, not accident occurrence probability.
3. **Reporting Bias & 2024 Schema Transition:** Under-reporting of minor collisions, regional self-reporting variation, and the 2024 STATS19 modernization (`+1.90 pp` Serious share, `"Unknown"` junction-detail rise) introduce non-stationary reporting effects.
4. **Extreme Minority Imbalance (`1.43%` Fatal) & Unobserved Crash Physics:** High Fatal recall inherently entails modest precision (~7–10%), and pre-outcome metadata lacks impact velocity, seatbelt/helmet compliance, driver impairment, and emergency response times.
5. **No Post-Hoc Probability Calibration Fitted:** Unweighted `XGBoost` outputs original predicted probabilities (which show strong empirical calibration on 2025, `Fatal ECE = 0.00078`); OOF multipliers (`1.0 / 2.4 / 12.0`) adjust only hard-class triage decisions.

---

## 6. Exact Launch Instructions (from Project Root)

```r
# 1. Install / verify all 44 pure-R packages (first-time setup)
source("requirements.R")

# 2. Launch the 7-page interactive R Shiny dashboard
shiny::runApp("dashboard")

# 3. Or use main.R from PowerShell / terminal:
#   Rscript main.R --dashboard
#   Rscript main.R --report
#   Rscript main.R --check
#   Rscript tests/test_pipeline.R
```
