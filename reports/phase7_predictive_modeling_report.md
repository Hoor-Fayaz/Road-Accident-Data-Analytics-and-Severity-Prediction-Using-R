# Phase 7 Report: Machine Learning & Predictive Modeling

**Project:** Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System  
**Dataset:** UK Department for Transport (DfT) STATS19 Personal-Injury Collisions (`2023–2025`; `306,710` collisions)  
**Implementation:** 100% Pure R (`R 4.6.1`, `recipes`, `nnet`, `rpart`, `ranger`, `xgboost`, `yardstick`, `pROC`)  
**Scripts:** `R/predictive_modeling.R`, `R/model_evaluation.R`  
**Saved Artifacts:** `models/ml_recipe_preproc.rds`, `models/model_multinom.rds`, `models/model_rpart.rds`, `models/model_ranger.rds`, `models/model_xgboost.rds`, `models/phase7_dashboard_bundle.rds`

---

## 1. Executive Summary

Phase 7 developed, tuned, and rigorously evaluated a pure-R multi-class machine learning suite to predict **conditional collision severity** (`Slight`, `Serious`, `Fatal`) given a police-reported UK STATS19 collision, using strictly **21 pre-outcome road, environmental, temporal, and vehicle-involvement predictors**. All preprocessing (`recipes`), hyperparameter selection, class-weight tempering, inside-fold resampling, and decision-threshold optimization were confined strictly to the `2023–2024` training/validation period (`n = 205,185`), leaving the entire `2025` calendar year (`n = 101,525`) as an untouched temporal holdout test set.

### Headline Findings on Untouched 2025 Holdout Test Set (`n = 101,525`; `B = 2,000` Bootstrap CIs)

1. **No Single Model Is Universally Best — Objective-Specific Leaders:**
   - **Strongest for Overall Macro-F1:** `XGBoost (Unweighted + OOF Threshold)` (`Macro-F1 = 0.4316`, 95% CI `[0.4265, 0.4367]`), significantly outperforming `XGBoost (Inside-Fold Downsampled)` (`+0.0086`, 95% CI `[+0.0042, +0.0130]`, `100.0%` of `2,000` bootstrap replicates) and `XGBoost (Weighted)` (`+0.0120`, 95% CI `[+0.0084, +0.0156]`, `100.0%` of replicates).
   - **Strongest for Fatal-Class Recall & Balanced Accuracy:** `Decision Tree (Weighted, γ = 0.75)` achieved the highest raw `Fatal Recall` (`31.52%`, `458 / 1,453`, at `5.12%` precision), while `XGBoost (Weighted, γ = 0.75)` achieved the highest `Balanced Accuracy` (`0.4725`, 95% CI `[0.4646, 0.4803]`) with `30.21%` `Fatal Recall` (`439 / 1,453`) at superior `7.09%` precision (`4.95×` prevalence lift).
   - **Strongest for Non-Trivial Fatal-Class Precision:** `XGBoost (Inside-Fold Downsampled 6:4:1)` achieved `13.04%` `Fatal Precision` (`9.1×` prevalence lift) at `9.08%` recall (`132 / 1,453`). *(Note: `Multinomial Logistic (Unweighted)` shows `16.67%` precision on only `1 / 6` predicted Fatal cases — `0.07%` recall — which is operationally degenerate.)*
   - **Strongest for Probability Estimation & Threshold-Free Ranking:** `XGBoost (Unweighted)` achieved the lowest `Log-Loss` (`0.5888`), lowest `Brier Score` (`0.3685`), lowest `Fatal ECE` (`0.00078`), highest `Fatal PR-AUC` (`0.0722`, 95% CI `[0.0650, 0.0813]` — `5.05×` prevalence), and highest `Macro OvR ROC-AUC` (`0.7120`, 95% CI `[0.7076, 0.7164]`).
2. **Strict Test Isolation & Calibration Distinction:**
   - The `2025` holdout (`n = 101,525`) was never used for feature selection, preprocessing, CV tuning, class-weight selection, threshold optimization, or calibration.
   - All calibration metrics (`Log-Loss`, `Brier`, `Fatal ECE`, and reliability curves) evaluate the **original, unmodified** probability estimates (`max diff = 0.000000000000` between `XGBoost (Unweighted)` and `XGBoost (Unweighted + OOF Threshold)`). The `2023–2024` OOF multipliers (`1.0 / 2.4 / 12.0`) adjust only the hard-class `argmax` decision boundary and are **not** presented as calibrated probabilities.
3. **Resampling vs. Weighting vs. Baselines:**
   - All imbalance-aware models substantially outperformed both the **Majority Baseline (`All-Slight`)** (`Macro-F1 = 0.2830`, `Balanced Acc = 0.3333`, `Fatal Recall = 0%`) and **Unweighted Models** (`XGBoost Unweighted Macro-F1 = 0.3310`, `Fatal Recall = 0%`) on minority-class detection.
4. **Physical Crash Mechanics Dominate Over Reporting-Channel Proxies:**
   - Exact TreeSHAP on `2025` confirmed that `speed_limit_clean`, `number_of_vehicles`, `urban_rural_clean`, `primary_vehicle_type_clean`, `involves_motorcycle`, `road_type_clean`, `hour`, and `light_conditions_clean` drive conditional severity predictions.
   - `"Unknown / Unrecorded"` reporting-proxy levels account for only **`3.10%` of total Fatal TreeSHAP** and **`8.03%` of total Serious TreeSHAP**. Evaluating strictly on the `83,595` (`82.34%`) complete-substantive `2025` records actually *increased* `Fatal PR-AUC` (`0.0722 → 0.0741`) and `Serious PR-AUC` (`0.3819 → 0.3924`).
5. **Dataset Immutability Verified:** Raw (`c76b8e8001631355369365a41d703994`) and cleaned (`9e523a3f08fee5d011894862e35a2893`) CSV MD5 checksums remained bit-for-bit identical.

---

## 2. Prediction Scope, Feature Selection & Leakage Audit

### 2.1 Conditional Prediction Objective
Models estimate $P(Y = c \mid \mathbf{X}_{\text{pre}}, \text{Collision Recorded in STATS19})$ for $c \in \{\text{Slight}, \text{Serious}, \text{Fatal}\}$. Because STATS19 contains no traffic-volume, vehicle-kilometre, or population exposure denominators, predictions represent **conditional severity probabilities given a recorded personal-injury collision**, not accident occurrence risk or exposure-adjusted road danger.

### 2.2 Automated 79-Column Leakage Audit (`outputs/tables/ml_feature_selection_audit.csv`)
All `79` columns in `data/processed/cleaned_accidents.rds` were programmatically partitioned and audited via `stopifnot()` assertions:
- **21 Included Pre-Outcome Predictors (Zero `NA`s):**
  - *Road & Site Geometry (9):* `speed_limit_clean`, `urban_rural_clean`, `first_road_class_clean`, `road_type_clean`, `junction_detail_clean`, `junction_control_clean`, `pedestrian_crossing_clean`, `special_conditions_clean`, `carriageway_hazards_clean`.
  - *Environment & Lighting (3):* `light_conditions_clean`, `weather_clean`, `road_surface_clean`.
  - *Vehicle Composition (6):* `number_of_vehicles`, `primary_vehicle_type_clean`, `involves_motorcycle`, `involves_hgv`, `involves_pedal_cycle`, `vehicle_age_band`.
  - *Temporal Context (3):* `hour` (cyclical $\sin/\cos$ for linear model), `day_of_week_ordered`, `month_name`.
- **58 Strictly Excluded Columns:**
  - *Target Variables (3):* `target_severity`, `collision_severity`, `target_ksi_binary`.
  - *Forbidden Post-Outcome Leakage (4):* `number_of_casualties`, `post_outcome_casualties`, `did_police_officer_attend_scene_of_accident`, `post_outcome_police_attended`.
  - *Full-Dataset Scaled Duplicates (4):* `number_of_vehicles_zscore`, `number_of_vehicles_minmax`, `speed_limit_zscore`, `speed_limit_minmax` (excluded because they were scaled across all `306,710` rows including 2025; scaling was instead refitted strictly inside training folds).
  - *Temporal Split Leakage (1):* `year`.
  - *Jurisdictional Reporting Metadata (4):* `police_force`, `police_force_name`, `local_authority_ons_district`, `local_authority_district_name` (excluded to prevent learning regional self-reporting thresholds such as Police Scotland vs. Metropolitan Police).
  - *Spatial Coordinates & IDs (13):* `collision_index`, `collision_year`, `date`, `time`, `day_of_week`, `accident_date`, `collision_time`, `accident_datetime`, `longitude`, `latitude`, `location_easting_osgr`, `location_northing_osgr`, `has_valid_coordinates`.
  - *Collinear Deterministic Rollups & Raw Copies (29):* `month`, `season`, `weekend_weekday`, `time_of_day`, `is_rush_hour`, `speed_zone_category`, `vehicle_count_group`, `is_at_junction`, `is_adverse_weather`, `is_wet_or_icy_surface`, `is_darkness`, plus 14 raw uncleaned columns and 4 cleaning audit flags.

---

## 3. Temporal Split & 2023 vs. 2024 Schema-Shift Validation

### 3.1 Partition Distribution (`outputs/tables/ml_split_class_distribution.csv`)

| Partition | Years | Total Rows | Slight (`%`) | Serious (`%`) | Fatal (`%`) |
|---|---|---:|---:|---:|---:|
| **Train/CV Sub-year 2023** | 2023 | 104,258 | 76.06% | 22.48% | 1.46% |
| **Train/CV Sub-year 2024** | 2024 | 100,927 | 75.16% | 23.35% | 1.49% |
| **Full Train/CV Pool** | **2023–2024** | **205,185** | **75.62%** | **22.91%** | **1.47%** |
| **Untouched Final Holdout** | **2025** | **101,525** | **73.76%** | **24.81%** | **1.43%** |

### 3.2 Stratified 5-Fold CV & Year-Separated Validation (`outputs/tables/ml_validation_2023_vs_2024.csv`)
Every `recipes` transformation (`step_novel`, `step_other`, `step_dummy`, `step_zv`, `step_normalize`) and class-weighting/resampling step was fitted strictly inside each training fold. Separating out-of-fold (OOF) validation metrics by year and running a strict forward diagnostic (`Train 2023 → Val 2024`) reveals the exact impact of the 2024 STATS19 modernization:

| Model | Validation Slice | Macro-F1 | Balanced Acc | Fatal PR-AUC | Macro ROC-AUC | Log-Loss |
|---|---|---:|---:|---:|---:|---:|
| `XGBoost (Unweighted)` | CV OOF 2023 | 0.3339 | 0.3537 | 0.0684 | 0.7224 | 0.5573 |
| `XGBoost (Unweighted)` | CV OOF 2024 | 0.3308 | 0.3527 | 0.0755 | 0.7133 | 0.5731 |
| `XGBoost (Unweighted)` | Forward `2023 → 2024` | 0.3308 | 0.3527 | 0.0727 | 0.7075 | 0.5797 |
| `XGBoost (Weighted, γ=0.75)` | CV OOF 2023 | 0.4246 | 0.4783 | 0.0654 | 0.7114 | 0.7350 |
| `XGBoost (Weighted, γ=0.75)` | CV OOF 2024 | 0.4199 | 0.4692 | 0.0733 | 0.7030 | 0.7414 |
| `XGBoost (Weighted, γ=0.75)` | Forward `2023 → 2024` | 0.4210 | 0.4655 | 0.0705 | 0.6986 | 0.7315 |
| `XGBoost (Unwt + OOF Thresh)` | CV OOF 2023 | 0.4360 | 0.4483 | 0.0684 | 0.7224 | 0.5573 |
| `XGBoost (Unwt + OOF Thresh)` | CV OOF 2024 | 0.4308 | 0.4401 | 0.0755 | 0.7133 | 0.5731 |

**Interpretation:** Moving from 2023 to 2024 induces a modest, consistent calibration shift (`Log-Loss +0.0158` in unweighted XGBoost, tracking the `+0.87 pp` Serious share increase) and a small `-0.009` Macro ROC-AUC dip, while `Fatal PR-AUC` actually increased (`0.0684 → 0.0755`). Forward generalization (`Train 2023 → Val 2024`) closely mirrors 5-fold CV (`Macro-F1 = 0.4210` vs. `0.4199`), confirming strong temporal stability across the 2024 schema transition.

---

## 4. Untouched 2025 Holdout Test Results (`n = 101,525`)

All 10 models (2 baselines + 8 trained variants) were evaluated once on the untouched `2025` test set with **`B = 2,000`** stratified nonparametric bootstrap 95% confidence intervals (`outputs/tables/ml_model_comparison_2025.csv`, `outputs/tables/ml_paired_bootstrap_tests_2025.csv`).

| Model | Macro-F1 (95% CI) | Balanced Acc (95% CI) | Fatal Prec | Fatal Recall | Fatal PR-AUC (95% CI) | Serious PR-AUC | Macro ROC-AUC | Log-Loss | Brier | Accuracy |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Majority Baseline (All-Slight) | 0.283 (0.283–0.283) | 0.333 (0.333–0.333) | 0.000 | 0.000 | 0.0143 (0.014–0.014) | 0.248 | 0.500 | 9.064 | 0.525 | 0.738 |
| Stratified Prior Random | 0.337 (0.334–0.341) | 0.338 (0.334–0.341) | 0.020 | 0.021 | 0.0143 (0.014–0.014) | 0.248 | 0.500 | 0.632 | 0.395 | 0.616 |
| Multinom Logistic (Unweighted) | 0.305 (0.303–0.306) | 0.342 (0.341–0.343) | 0.167* | 0.001 | 0.0480 (0.044–0.053) | 0.358 | 0.674 | 0.605 | 0.377 | 0.740 |
| Multinom Logistic (Weighted, γ=0.75) | 0.397 (0.394–0.401) | 0.449 (0.441–0.457) | 0.058 | 0.288 | 0.0502 (0.046–0.056) | 0.328 | 0.667 | 0.781 | 0.476 | 0.655 |
| Decision Tree (rpart, γ=0.75) | 0.400 (0.397–0.404) | 0.460 (0.452–0.469) | 0.051 | **0.315** | 0.0512 (0.046–0.057) | 0.344 | 0.669 | 0.780 | 0.474 | 0.646 |
| Random Forest (ranger, γ=0.75) | 0.416 (0.411–0.421) | 0.416 (0.410–0.421) | 0.083 | 0.096 | 0.0495 (0.045–0.055) | 0.356 | 0.691 | 0.683 | 0.426 | 0.686 |
| XGBoost (Unweighted, γ=0.00) | 0.331 (0.329–0.333) | 0.354 (0.353–0.355) | 0.000 | 0.000 | **0.0722** (0.065–0.081) | **0.382** | **0.712** | **0.589** | **0.368** | **0.743** |
| XGBoost (Weighted, γ=0.75) | 0.420 (0.416–0.423) | **0.473** (0.465–0.480) | 0.071 | 0.302 | 0.0689 (0.062–0.077) | 0.351 | 0.702 | 0.752 | 0.457 | 0.657 |
| XGBoost (Inside-Fold Downsampled) | 0.423 (0.417–0.429) | 0.416 (0.410–0.421) | **0.130** | 0.091 | 0.0675 (0.061–0.075) | 0.366 | 0.704 | 0.681 | 0.421 | 0.701 |
| **XGBoost (Unwt + OOF Thresh)** | **0.432** (0.427–0.437) | 0.443 (0.437–0.450) | 0.098 | 0.164 | **0.0722** (0.065–0.081) | **0.382** | **0.712** | **0.589** | **0.368** | 0.678 |

*\*`Multinomial Logistic (Unweighted)` predicted `Fatal` on only 6 of `101,525` collisions (`1` true positive, `0.07%` recall), making its `16.7%` precision statistically degenerate.*

![Phase 7 Model Comparison](../outputs/figures/26_ml_model_comparison_2025.png)

![Row-Normalized Confusion Matrices](../outputs/figures/27_ml_confusion_matrices_2025.png)

![One-vs-Rest PR and ROC Curves](../outputs/figures/28_ml_pr_and_roc_curves_2025.png)

### 4.1 Multi-Objective Model Selection Matrix (Why No Single Model Is Universally Best)

Because `Fatal` collisions represent only `1.43%` of `2025` records, improving minority recall unavoidably increases false-positive alerts (reducing precision) and—when achieved via training weights or resampling—distorts probability calibration. Accordingly, model selection depends on the analytical objective:

| Analytical Objective | Strongest Model | Key 2025 Performance | Trade-Off / Operational Caveat |
|---|---|---|---|
| **Overall Balanced 3-Class Classification (Macro-F1)** | `XGBoost (Unweighted + OOF Threshold)` | Macro-F1 `0.4316` `[0.4265, 0.4367]`; Fatal F1 `0.1231`; Serious F1 `0.3806` | Moderate Fatal recall (`16.45%`) at `9.84%` precision; relies on OOF decision multipliers (`1.0 / 2.4 / 12.0`) |
| **Maximum Fatal Recall / High-Sensitivity Triage** | `Decision Tree (Weighted)` (raw recall) / `XGBoost (Weighted, γ=0.75)` (best recall–precision balance) | `rpart`: `31.52%` Fatal recall (`5.12%` prec); `XGB Weighted`: `30.21%` Fatal recall (`7.09%` prec), highest Balanced Acc `0.4725` | ~13–19 false positives per true Fatal collision; probabilities are uncalibrated (`Log-Loss = 0.752–0.780`, `Fatal ECE = 0.119–0.130`) |
| **Highest Non-Trivial Fatal Precision** | `XGBoost (Inside-Fold Downsampled 6:4:1)` | `13.04%` Fatal precision (`9.1×` prevalence lift), `Macro-F1 = 0.4230` | Misses ~91% of Fatal collisions (`9.08%` recall); moderate probability inflation (`Fatal ECE = 0.0646`) |
| **Calibrated Probability Estimation & Risk Ranking** | `XGBoost (Unweighted)` | `Log-Loss = 0.5888`, `Brier = 0.3685`, `Fatal ECE = 0.00078`, `Fatal PR-AUC = 0.0722`, `Macro ROC-AUC = 0.7120` | Default `argmax` predicts `0` Fatal collisions (`Fatal Recall = 0%`) unless paired with explicit decision thresholds |

### 4.2 Threshold Isolation & Out-of-Fold Multiplier Selection Audit
- **Strict Test Isolation:** In `R/predictive_modeling.R`, `test_df` (`year == 2025`) is never referenced during feature selection, fold creation, `recipes` fitting, CV hyperparameter tuning, class-weight selection, or threshold optimization. It is touched exactly once at Section 8 (`predict()`).
- **Exact OOF Multiplier Derivation:** The decision multipliers `(Slight = 1.0, Serious = 2.4, Fatal = 12.0)` were selected via an `81`-point grid search (`a_serious ∈ {1.2, 1.4, ..., 2.8}`, `a_fatal ∈ {4, 6, ..., 20}`) maximizing Macro-F1 strictly on `oof_xgb_u` (`205,185` rows from `2023–2024`). Every observation $i$ in fold $k \in \{1..5\}$ received its probability vector exclusively from the model trained on the other 4 folds (`train_df[-cv_folds[[k]], ]`) using a fold-isolated `recipes` pipeline—zero in-sample training predictions entered threshold tuning.

---

## 5. Probability Calibration & Class-Weighting Trade-Off

![Probability Calibration and Gamma Trade-off](../outputs/figures/30_ml_calibration_and_weight_tradeoff.png)

- **Unweighted Calibration Excellence:** On untouched `2025` data, `XGBoost (Unweighted)` achieves **`Fatal ECE = 0.00078`** and **`Mean ECE = 0.0108`** (`Log-Loss = 0.5888`, `Brier = 0.3685`), hugging the 45° calibration diagonal on `Fatal` and sitting just slightly above the diagonal on `Serious` (directly reflecting the `+1.90 pp` observed 2025 Serious-share shift).
- **Distortion from Weighting & Resampling:** Tempering at `γ = 0.75` inflates predicted `Fatal` probabilities (e.g., top decile predicts `~0.42` when observed frequency is `~0.062`), driving `Fatal ECE` from `0.00078` to `0.1193` and `Log-Loss` from `0.5888` to `0.7522`. Inside-fold downsampling (`6:4:1`) causes milder distortion (`Fatal ECE = 0.0646`, `Log-Loss = 0.6813`).
- **Original Probabilities vs. Threshold-Adjusted Decisions:** All calibration metrics (`Log-Loss = 0.5888`, `Brier = 0.3685`, `Fatal ECE = 0.00078`, and Figure 30A) evaluate the **original, unmodified** `XGBoost (Unweighted)` probability estimates (`max diff = 0.000000000000`). The `2023–2024` OOF multipliers (`1.0 / 2.4 / 12.0`) are applied strictly as a decision-rule scaling factor inside `argmax_c (α_c · p_c)` to assign hard class labels; if rescaled scores were renormalized to sum to 1, those adjusted values would **not** be calibrated probabilities.
- **Practical Deployment Architecture:** Display **original `XGBoost (Unweighted)` probabilities** in the Phase 8 Shiny dashboard for calibrated conditional severity estimation, and clearly label any threshold-triggered class flag as a **decision-rule triage output** rather than a calibrated probability.

---

## 6. Complete-Substantive-Record Sensitivity Audit (`outputs/tables/ml_unknown_proxy_sensitivity_2025.csv`)

In `2025`, `83,595` collisions (`82.34%`) have complete substantive environmental/road records (zero `"Unknown"` or `"Unallocated"` codes), while `17,930` (`17.66%`) contain $\ge 1$ `"Unknown"` code (where Slight prevalence is `83.44%` vs. `71.68%` in substantive records, reflecting online self-reporting).

| Model | Full 2025 (`n = 101,525`) | Complete Substantive (`n = 83,595`) | Has $\ge 1$ Unknown (`n = 17,930`) |
|---|---|---|---|
| **XGBoost (Unwt + OOF Thresh)** | Macro-F1 `0.4316` \| Fatal PR-AUC `0.0722` \| ROC `0.7120` | Macro-F1 `0.4290` \| Fatal PR-AUC **`0.0741`** \| ROC `0.6948` | Macro-F1 `0.3869` \| Fatal PR-AUC `0.0438` \| ROC `0.7479` |
| **XGBoost (Weighted, γ=0.75)** | Macro-F1 `0.4196` \| Fatal PR-AUC `0.0689` \| ROC `0.7019` | Macro-F1 `0.4148` \| Fatal PR-AUC **`0.0710`** \| ROC `0.6831` | Macro-F1 `0.4008` \| Fatal PR-AUC `0.0291` \| ROC `0.7417` |
| **Random Forest (Weighted)** | Macro-F1 `0.4158` \| Fatal PR-AUC `0.0495` \| ROC `0.6906` | Macro-F1 `0.4130` \| Fatal PR-AUC **`0.0513`** \| ROC `0.6731` | Macro-F1 `0.3777` \| Fatal PR-AUC `0.0322` \| ROC `0.7261` |

**Conclusion:** Removing all records with `"Unknown"` codes leaves `Macro-F1` virtually unchanged (`-0.0026`) and *increases* `Fatal PR-AUC` (`+0.0019`) and `Serious PR-AUC` (`+0.0105`). Combined with the TreeSHAP audit (`3.10%` Fatal / `8.03%` Serious SHAP share from `"Unknown"` dummies), this proves model discrimination is driven predominantly by physical crash attributes rather than self-reporting artifacts.

---

## 7. Model Interpretability (Non-Causal Predictive Associations)

![Feature Importance and TreeSHAP](../outputs/figures/29_ml_feature_importance_and_shap.png)

![Pruned Decision Tree Rules](../outputs/figures/31_ml_decision_tree_rules.png)

### Top Conditional Severity Drivers (`outputs/tables/ml_feature_importance_summary.csv`)
1. **`speed_limit_clean`** (TreeSHAP Fatal Rank `#1`, Overall `#2`; Ranger `#4`): Posted speed limit is the single strongest conditional predictor of Fatal severity (`Fatal` mean $|\text{SHAP}| = 0.479$; Multinomial `Fatal vs. Slight` standardized OR = `1.67` per SD increase). In the pruned decision tree (Figure 31), the root split is `speed_limit_clean < 35 mph`.
2. **`number_of_vehicles`** (TreeSHAP Overall `#1`, Fatal `#2`; Ranger `#2`): Single-vehicle collisions (which in STATS19 include pedestrian strikes and high-speed run-off-road impacts) carry sharply higher conditional Fatal/Serious log-odds than multi-vehicle urban rear-end collisions.
3. **`primary_vehicle_type_clean` & `involves_motorcycle`** (Ranger `#1` & `#3`; TreeSHAP Overall `#3` & `#4`): Motorcycle involvement strongly elevates conditional Fatal and Serious odds (`Fatal vs. Slight` OR = `1.72` for `involves_motorcycle`), while `involves_hgv` ranks `#11` specifically for Fatal severity (`mean |SHAP| = 0.076`).
4. **`urban_rural_clean`**, **`hour`**, **`light_conditions_clean`**, and **`road_type_clean`** (TreeSHAP Fatal Ranks `#3, #4, #5, #8`): Rural roads, late-night/early-morning hours, unlit darkness, and single carriageways are consistently associated with elevated conditional Fatal log-odds (e.g., `Daylight` lowers `Fatal vs. Slight` conditional odds by `OR = 0.67`).

> [!IMPORTANT]
> **Predictive Association ≠ Causation:** All feature importances, TreeSHAP values, and Multinomial Odds Ratios describe **conditional statistical associations among police-reported STATS19 collisions**. They do not establish causal intervention effects (e.g., changing a speed limit or street lighting without controlling for traffic flow, road design, and driver behavior).

---

## 8. Limitations & Methodological Caveats

1. **No Exposure Denominators:** Models predict conditional severity given a recorded collision, not collision frequency or road-user risk per kilometre travelled.
2. **STATS19 Reporting Bias:** Non-fatal slight collisions are systematically under-reported, and online self-reporting rates vary across police forces and years.
3. **Extreme Class Imbalance (`1.43%` Fatal):** Even with a `5.05×` Fatal PR-AUC lift (`0.0722` vs. `0.0143`), high Fatal recall (`~30%`) entails low precision (`~7%`, ~13 false alarms per true fatal crash)—appropriate for triage/risk stratification, not deterministic fatality prediction.
4. **Temporal Label & Schema Shift:** The `+1.90 pp` rise in Serious share between `2023–2024` and `2025` caused slight downward bias in `2025` Serious predicted probabilities even for well-calibrated unweighted models.
5. **Unobserved Crash-Physics Variables:** STATS19 lacks actual impact velocity, seatbelt/helmet use, driver impairment/medical factors, vehicle mass/crashworthiness, and ambulance response time—creating a natural ceiling on pre-outcome predictive discrimination (`Macro ROC-AUC ≈ 0.71`).

---

## 9. Verification & Reproducibility Summary (`outputs/tables/ml_run_metadata.csv`)

- **R Version & Seed:** `R version 4.6.1 (2026-06-24 ucrt)`, `seed = 2026`, `B = 2,000` stratified bootstrap replicates (verified exact machine-precision equivalence vs. `yardstick::pr_auc_vec` / `roc_auc_vec`, `diff = 0.00e+00`).
- **Leakage & Split Checks:** `21` included pre-outcome features, `58` excluded, `0` NAs, `0` overlapping IDs between `2023–2024` (`205,185`) and `2025` (`101,525`), all probability row sums verified to `1.0 ± 1e-5`.
- **Saved Model Artifacts Verified (`models/`):** `ml_recipe_preproc.rds`, `model_multinom.rds`, `model_rpart.rds`, `model_ranger.rds`, `model_xgboost.rds`, `test_2025_predictions.rds`, and `phase7_dashboard_bundle.rds` (`B = 2,000`).
- **Dataset Immutability Checksums:**
  - Raw (`data/raw/uk_stats19_collisions_2023_2025_enriched.csv`): `c76b8e8001631355369365a41d703994` (**MATCH**)
  - Cleaned (`data/processed/cleaned_accidents.csv`): `9e523a3f08fee5d011894862e35a2893` (**MATCH**)
