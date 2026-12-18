# Phase 8 Completion Report: Interactive R Shiny Dashboard

**Project:** Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System  
**Technology Stack:** 100% Pure R (`shiny`, `shinydashboard`, `plotly`, `leaflet`, `DT`, `sf`, `dplyr`, `recipes`, `xgboost`, `Matrix`)  
**Launch Command (from project root):**
```r
shiny::runApp("dashboard")
```
*(Or from PowerShell / terminal: `Rscript -e "shiny::runApp('dashboard', launch.browser = TRUE)"`)*

---

## 1. Files Created (`dashboard/`)

| File | Role |
|---|---|
| `dashboard/global.R` | Path-portable one-time loader for the lightweight 21-column EDA slice of `data/processed/cleaned_accidents.rds`, precomputed Phase 2–5 CSV tables, `outputs/spatial/phase6_spatial_results.rds`, `models/phase7_dashboard_bundle.rds`, `models/ml_recipe_preproc.rds`, and `models/model_xgboost.rds` (`xgb.load.raw()`), plus `predict_collision_severity()` helper. Zero model retraining or recomputation. |
| `dashboard/ui.R` | Responsive 7-page `shinydashboard` layout with slate-navy sidebar navigation and persistent STATS19 scope disclaimer. |
| `dashboard/server.R` | Connects all 7 modular page servers cleanly. |
| `dashboard/app.R` | Standard Shiny entrypoint sourcing `global.R`, `ui.R`, and `server.R` (`shinyApp(ui, server)`). |
| `dashboard/www/custom.css` | Clean custom navy/slate styling, elevated cards, KPI value boxes, scope/caution callout banners, and triage badges. |
| `dashboard/modules/mod_overview.R` | **Page 1 (Overview):** 4 KPI value boxes (`306,710` collisions; `4,477` Fatal; `72,196` Serious; `230,037` Slight), Plotly severity donut chart, 2023–2025 volume & conditional KSI trend chart, and synthesized Phase 3–7 findings. |
| `dashboard/modules/mod_eda.R` | **Page 2 (EDA):** 7 interactive filters (`Year`, `Month`, `Location (Urban/Rural)`, `Road Type`, `Weather`, `Lighting`, `Primary Vehicle Type`), Reset button, live matched-record badge, graceful empty-filter validation, and 4 dynamic Plotly charts. |
| `dashboard/modules/mod_statistics.R` | **Page 3 (Statistical Analysis):** Cramér's $V$ substantive vs. all-records chart, 5-variable Spearman correlation heatmap, conditional KSI proportion-difference CI chart, and BH-FDR family-filtered `DT` master hypothesis table. |
| `dashboard/modules/mod_geographical.R` | **Page 4 (Geographical & Hotspots):** Interactive `leaflet` map of the `3,040`-cell complete GB `10 km` hexagonal lattice (`EPSG:27700` projected analysis rendered in WGS84) with layer toggle (`LISA BH-FDR 5%` vs. `log10 Collision Density`), Top 30 DBSCAN cluster overlay, minimum-count slider, and searchable `353`-district ONS table. |
| `dashboard/modules/mod_ml.R` | **Page 5 (Machine Learning):** Untouched `2025` holdout (`n = 101,525`; `B = 2,000` bootstrap CIs) model comparison selector, interactive row-normalized confusion matrix heatmap, `XGBoost` exact TreeSHAP vs. `ranger` permutation importance toggle, per-class calibration curves, and full 10-model `DT` table. |
| `dashboard/modules/mod_prediction.R` | **Page 6 (Severity Prediction):** Strict 21-feature pre-outcome input form with input validation and 2 contrasting preset scenarios; displays **(1) Original XGBoost Predicted Probabilities (Unweighted; no post-hoc calibration fitted; 2025 empirical `Fatal ECE = 0.00078`)** separately from **(2) OOF-Threshold-Adjusted Triage Classification (`1.0 / 2.4 / 12.0`)**, with explicit conditional-scope and decision-rule disclaimers. |
| `dashboard/modules/mod_methodology.R` | **Page 7 (Data & Methodology):** UK DfT STATS19 OGL v3.0 attribution, verified MD5 checksums, limitations, downloadable CSV summary reports (`downloadHandler`), and 4 tabbed `DT` tables (Before/After Cleaning, Missing Values Audit, Data Dictionary, and 79-Column ML Leakage Audit). |

---

## 2. Automated Verification & Tests Performed

All 7 Shiny modules, reactive filters, map layers, ML selectors, and live prediction scenarios were tested via `shiny::testServer()`:

- **App Boot & Data Loading:** `global.R`, `ui.R`, `server.R`, and `shinyApp()` loaded cleanly with zero errors.
- **Module 1 (Overview):** Verified all 4 KPI boxes and both Plotly charts; fixed initial `add_lines(mode = "lines+markers")` Plotly notice to `add_trace(type = "scatter", mode = "lines+markers")`.
- **Module 2 (EDA):** Verified default full dataset (`306,710` rows) and dynamic multi-filter query (`2025 + Rural + Motorcycle` → `5,375` rows) updating all 4 charts cleanly.
- **Module 3 (Statistical Analysis):** Verified Cramér's $V$, Spearman heatmap, conditional proportion CIs, and BH-FDR master table.
- **Module 4 (Geographical):** Caught and fixed a LISA palette key-name mismatch (`"High-High (Concentration Core)"`, etc. from `geo_lisa_cluster_summary.csv`) so all `3,040` hexagons map cleanly with zero `NA` color warnings across both `LISA` and `Density` layers + DBSCAN overlay + `353`-district table.
- **Module 5 (Machine Learning):** Verified metric selector (`macro_f1`, `log_loss`), confusion matrix selector, TreeSHAP/Ranger toggle, calibration curves (`Fatal`, `Serious`), and 10-model `DT` table.
- **Module 6 (Live Severity Prediction):** Verified probability sum = `1.0`, valid `[0, 1]` bounds, and expected physical sensitivity across contrasting presets:
  - *Urban 30 mph Car Daylight (2 vehicles, 16:00):* `Slight = 87.10% | Serious = 12.64% | Fatal = 0.26% | OOF Triage = Slight`
  - *Rural 60 mph Motorcycle Unlit Night (1 vehicle, 23:00):* `Slight = 35.76% | Serious = 55.36% | Fatal = 8.89% (6.2× base rate) | OOF Triage = Serious`
- **Module 7 (Data & Methodology):** Verified all 4 audit tables and CSV download handlers.
- **Terminology Verification:** Replaced all "Calibrated Probabilities" labels in Page 6 (`mod_prediction.R`) with **"Original XGBoost Predicted Probabilities"** since no post-hoc calibration model (e.g., Platt scaling or isotonic regression) was fitted; original predicted probabilities remain strictly separated from the OOF-threshold-adjusted triage classification.
- **Live HTTP Server Launch Verification:** Confirmed `shiny::runApp("dashboard", host = "127.0.0.1", port = 7891)` starts cleanly and serves HTTP `200 OK` HTML containing `"Road Accident Analytics"` before shutting down cleanly.
- **Preservation & Dataset Immutability Checksums:**
  - All Phase 1–7 scripts, tables, figures, and models remain completely intact and unmodified.
  - Raw CSV (`data/raw/uk_stats19_collisions_2023_2025_enriched.csv`): `c76b8e8001631355369365a41d703994` (**MATCH**)
  - Cleaned CSV (`data/processed/cleaned_accidents.csv`): `9e523a3f08fee5d011894862e35a2893` (**MATCH**)
