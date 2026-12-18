# Viva Preparation Guide (Simple & Easy Words)

**Project Title:** Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System  
**Language:** 100% Pure R (`R 4.6.1`, 44 packages — zero Python, zero computer vision)  
**Dataset:** Official UK Government (DfT) STATS19 Road Collisions (`2023–2025`, `306,710` collisions)

---

## 1. Your 30-Second Opening Pitch (Memorize This!)

> *"Originally, this project was a Python computer-vision app using YOLOv8 and CNNs to detect crashes in CCTV videos. I completely transformed it into a **100% Pure-R Data Science system** that analyzes **306,710 real police-reported road collisions** from the official UK Department for Transport (STATS19) dataset from 2023 to 2025. My project follows the complete data science lifecycle: data cleaning, exploratory analysis, hypothesis testing, spatial hotspot mapping, machine learning to predict collision severity (Slight, Serious, or Fatal), an interactive 7-page R Shiny dashboard, automated HTML reporting, and automated testing."*

---

## 2. Step-by-Step Walkthrough of Every Phase (In Plain English)

### Phase 1: Analyzing & Replacing the Old Project
- **What existed before:** A Python/Streamlit app using YOLOv8 and ResNet50 on CCTV images/videos. It had **no structured historical accident table** (only images/videos).
- **Why we replaced it:** You cannot do statistical hypothesis testing, spatial econometrics, or tabular machine learning on raw CCTV images. So we safely moved the old Python project into a separate backup folder and built a brand-new, pure-R data science project from scratch.

---

### Phase 2: Dataset Collection & Understanding (`R/data_import.R`)
- **Where the data came from:** Official **UK Department for Transport (DfT) STATS19 Open Data** for **2023, 2024, and 2025** (free public government data under Open Government Licence v3.0), plus the official **2025 Excel Data Guide** (codebook).
- **Why 2 datasets were merged:** We downloaded both the **Collision** table (road, weather, lighting, speed limit, location, severity) and the **Vehicle** table (what types of vehicles were involved and how old they were), then summarized the vehicle data to the collision level so each row = **1 unique road collision**.
- **2024 Schema Challenge:** In 2024, the UK government modernized some STATS19 column names and numeric codes. Using the official 2025 Excel Data Guide, we harmonized 2023 historic columns with 2024–2025 modernized columns so all 3 years match seamlessly.
- **Final raw dataset:** **306,710 rows × 34 columns**, **0 duplicate IDs**.
  - **Slight:** `230,037` (`75.00%`)
  - **Serious:** `72,196` (`23.54%`)
  - **Fatal:** `4,477` (`1.46%`)

---

### Phase 3: Data Cleaning & Preprocessing (`R/data_cleaning.R`)
- **Golden Rule:** We **never overwrote the raw data** and **never blindly deleted rows**—all **306,710 rows were preserved** (`0` dropped).
- **How we handled missing values smartly (not blindly filling with mean/mode):**
  - **Structural Missingness (`junction_control`):** Over `128,000` crashes didn't happen at a junction at all (they happened on a straight road), so `junction_control` was blank (`NA`). Instead of treating it as "missing," we properly labeled it **`"Not Applicable (Non-Junction)"`** (`144,706` rows total after also flagging `16,476` cross-field conflicts).
  - **Missing Coordinates (`14` rows):** Kept as `has_valid_coordinates = FALSE` rather than inventing fake GPS locations.
  - **Missing Vehicle Age (`38,996` rows):** Kept raw `NA`s intact and created an 8-level `vehicle_age_band` category (including `"Unrecorded"` and `"Not Applicable (Pedal Cycle)"`).
- **New Features Created:** Extracted `year`, `month`, `day_of_week_ordered`, `hour`, `weekend_weekday`, `time_of_day`, `season`, `is_rush_hour`, etc. (bringing the cleaned file to **306,710 rows × 79 columns**).
- **Data Leakage Firewall (`ml_feature_role_manifest.csv`):** We explicitly separated **post-outcome variables** (`number_of_casualties` and `did_police_officer_attend_scene_of_accident`) from predictive features—because you only know how many people were injured or whether police attended *after* the crash severity happens!

---

### Phase 4: Exploratory Data Analysis — EDA (`R/exploratory_analysis.R`)
We generated **14 summary tables** and **15 charts** to understand the data visually:
- **Time Patterns:** Most crashes happen during **weekday afternoon rush hour (15:00–18:00)** because traffic is heaviest. However, the **highest percentage of Fatal/Serious crashes** happens **late at night / early morning (00:00–05:00)** when speeds are higher and roads are dark.
- **Speed & Rural Roads:** As the posted speed limit goes up (`20 mph → 70 mph`), the Fatal percentage rises sharply. Rural roads have fewer total crashes than cities, but a **much higher share of Fatal/Serious crashes** when a crash does occur.
- **Vehicles:** Cars are involved in the most crashes overall, but **Motorcycles** and **Heavy Goods Vehicles (HGVs)** have much higher Fatal/Serious percentages when involved in a crash.
- **2024–2025 Trend:** Fatal share stayed almost flat (`1.46% → 1.49% → 1.43%`), while Serious share rose slightly (`22.48% → 24.81%`) and `"Unknown"` junction codes rose (`2.30% → 8.01%`) due to the 2024 STATS19 modernization and online self-reporting.

---

### Phase 5: Statistical Analysis (`R/statistical_analysis.R`)
In EDA we *saw* patterns; in Phase 5 we **mathematically tested** whether those patterns could just be random chance:
- **Chi-Square Tests of Independence:** Tested whether severity is statistically related to urban/rural area, lighting, weather, road type, speed limit, vehicle type, and time of day. Where expected cell counts were small, we used **Monte Carlo simulation (`B = 10,000`)** instead of blindly trusting the standard approximation.
- **Multiple-Testing Correction (Benjamini–Hochberg FDR):** When you run many tests at once, some look significant just by luck. BH-FDR adjusts p-values across **5 defined hypothesis families** to control false discoveries.
- **Effect Size (Cramér's $V$):** With `306,710` rows, even tiny differences get `p < 0.001`! So we calculated **Cramér's $V$** (from `0` = no relationship to `1` = perfect relationship). All values were **modest (`V <= 0.101`)**, proving that **no single variable alone** explains crash severity—it's a combination of factors.
- **95% Confidence Intervals:** Computed conditional KSI proportion differences (e.g., Rural vs. Urban, Darkness vs. Daylight, Motorcycle vs. Non-Motorcycle). We carefully called them **conditional proportion differences** (not exposure-adjusted risk).
- **Spearman Correlation:** Calculated **only on 5 numeric or genuinely ordered variables** (never on unordered category codes like weather or road type!).

---

### Phase 6: Geographical & Hotspot Analysis (`R/geographical_analysis.R`)
- **Coordinate System (`EPSG:27700`):** We projected all `306,696` geocoded crashes into **British National Grid (`EPSG:27700`, planar meters)**. Why? Because longitude/latitude degrees are curved and stretched near the poles—you must use meters to measure real distances!
- **Complete Great Britain Hexagonal Grid:** We divided Great Britain's land into **3,040 hexagons (10 km wide)**—including **501 hexagons with zero crashes** (we also tested `5 km` and `20 km` grids for sensitivity). Including zero-crash land cells prevents distorting spatial statistics!
- **Global Moran's $I$ (`0.7846`, `p = 0.001`):** Measures whether high-crash areas cluster next to other high-crash areas. `0.7846` (on a `-1` to `+1` scale) proves very strong spatial clustering.
- **Local Moran's $I$ (LISA, BH-FDR 5%):** Pinpoints *where* the clusters are. **374 "High–High" hotspot hexagons** (mostly London, Birmingham, Manchester, Leeds, etc.) contain **63.78% of all recorded collisions** in Great Britain!
- **Gini Index (`0.8087`):** Just like income inequality, a Gini of `0.81` shows collisions are heavily concentrated in a small fraction of land area.
- **DBSCAN Clustering:** Tested `9` parameter combinations (`250 m / 500 m / 1,000 m` × `15 / 25 / 50` min points) and showed urban crashes are `4.1×` denser than rural crashes (`519 m` vs. `2,132 m` median distance to 25th nearest crash).
- **Crucial Disclaimer:** We explicitly avoided Empirical-Bayes rate smoothing and never called London "the most dangerous" because we have **no traffic volume data**—London simply has millions more cars on the road!

---

### Phase 7: Machine Learning & Predictive Modeling (`R/predictive_modeling.R` & `R/model_evaluation.R`)
- **Goal:** Predict **3-class severity (`Slight`, `Serious`, `Fatal`)** *given that a collision occurred*, using **strictly 21 pre-outcome features** (zero leakage—we excluded 58 columns including casualties, police attendance, IDs, GPS coordinates, police force, year, and full-dataset scaled duplicates).
- **Strict Temporal Split (No Peeking!):**
  - **Training & 5-Fold Cross-Validation:** `2023–2024` (`205,185` rows)
  - **Untouched Final Holdout Test Set:** `2025` (`101,525` rows) — locked away and NEVER used for feature selection, preprocessing, hyperparameter tuning, or threshold selection!
- **Handling Extreme Class Imbalance (`1.46%` Fatal):**
  - If you train a normal model, it gets `74%` accuracy by predicting `Slight` almost every time and catching **`0%` of Fatal crashes**!
  - We compared **4 strategies** (strictly inside training folds):
    1. **Unweighted models** (`γ = 0.0`)
    2. **Tempered Class Weights** (`γ = 0.5, 0.75, 1.0`, giving Fatal and Serious higher penalty weights)
    3. **Inside-Fold Stratified Downsampling (`6:4:1`)** (reducing Slight/Serious rows only inside training folds)
    4. **OOF Decision Threshold Multipliers (`1.0 / 2.4 / 12.0`)** tuned strictly on `2023–2024` out-of-fold predictions of unweighted XGBoost.
- **Models Compared (10 total):** Majority Baseline (`All-Slight`), Stratified Random Baseline, Multinomial Logistic Regression (Unweighted & Weighted), Decision Tree (`rpart`), Random Forest (`ranger`, 500 trees), and XGBoost (Unweighted, Weighted, Downsampled, and Unweighted + OOF Threshold).
- **Untouched 2025 Results (with `B = 2,000` Stratified Bootstrap 95% CIs):**
  - **Best Overall Macro-F1:** `XGBoost (Unweighted + OOF Threshold)` = **`0.432`** (vs. `0.283` Majority Baseline).
  - **Best Fatal Recall / Balanced Accuracy:** `Decision Tree (Weighted)` (`31.5%` Fatal recall) and `XGBoost (Weighted, γ=0.75)` (`30.2%` Fatal recall, highest Balanced Accuracy **`0.473`**).
  - **Best Non-Trivial Fatal Precision:** `XGBoost (Inside-Fold Downsampled)` = **`13.0%`** precision (`9.1×` better than random `1.43%`!).
  - **Best Probability Estimates & Ranking:** `XGBoost (Unweighted)` = lowest `Log-Loss` (**`0.589`**), empirical `Fatal ECE = 0.00078`, highest `Fatal PR-AUC` (**`0.0722`**, **`5.05×`** the `0.0143` base rate), and highest `Macro ROC-AUC` (**`0.712`**).
- **Interpretability (Exact TreeSHAP & Ranger Permutation):** Top predictors of Fatal severity are **speed limit**, **number of vehicles** (single-vehicle crashes are deadlier), **urban vs. rural**, **hour of day**, **lighting**, **primary vehicle type**, and **motorcycle involvement**.
- **Reporting-Proxy Sensitivity Check:** `"Unknown"` codes contributed only `3.10%` of Fatal TreeSHAP, and removing all `"Unknown"` rows actually *improved* `Fatal PR-AUC` (`0.0722 → 0.0741`), proving the model relies on real physical crash mechanics!

---

### Phase 8: Interactive R Shiny Dashboard (`dashboard/`)
A professional **7-page modular R Shiny web app** (`shiny::runApp("dashboard")`):
1. **Overview:** KPI boxes, severity donut chart, 2023–2025 trends, key findings.
2. **EDA:** 7 live filters (Year, Month, Location, Road Type, Weather, Lighting, Vehicle Type) updating 4 Plotly charts.
3. **Statistical Analysis:** Cramér's $V$, Spearman heatmap, 95% CI differences, BH-FDR searchable table.
4. **Geographical & Hotspots:** Interactive Leaflet map (10 km LISA hotspots + collision density + Top 30 DBSCAN overlay) + 353-district table.
5. **Machine Learning:** Model comparison (`B = 2,000` CIs), interactive confusion matrices, TreeSHAP vs. Ranger importance, calibration curves.
6. **Severity Prediction:** Live pre-outcome form (with Urban vs. Rural preset buttons) that shows **(1) Original XGBoost Predicted Probabilities** strictly separate from **(2) OOF-Threshold-Adjusted Triage Classification**.
7. **Data & Methodology:** STATS19 OGL v3.0 attribution, limitations, CSV download buttons, and 4 audit tables.

---

### Phase 9 & Phase 10: Automated Reporting, Documentation & Testing
- **Phase 9:** Created `reports/final_analytical_report.Rmd` (rendered cleanly to self-contained `reports/final_analytical_report.html`), comprehensive `README.md`, and `main.R` (`--dashboard`, `--report`, `--check`).
- **Phase 10:** Built an automated `testthat` test suite (`tests/test_pipeline.R`) that verified **83/83 assertions passed** (zero Python files, all 44 R packages, exact MD5 checksums of raw and cleaned CSVs, leakage checks, all 7 Shiny modules, live HTTP `200 OK` dashboard launch, and HTML report rendering).

---

## 3. Key Numbers Cheat Sheet (Quick Memory Card)

| Fact | Exact Number |
|---|---|
| Total Collisions (`2023–2025`) | **`306,710`** (`0` duplicates, `0` dropped) |
| Severity Split | **Slight `75.00%`** \| **Serious `23.54%`** \| **Fatal `1.46%`** |
| Train/CV (`2023–2024`) vs. Test (`2025`) | **`205,185`** (`66.9%`) vs. **`101,525`** (`33.1%`) |
| Total Columns → ML Predictors | **`79`** total → **`21`** pre-outcome predictors (**`58`** excluded) |
| Largest Cramér's $V$ (Phase 5) | **`<= 0.101`** (statistically significant, modest individual magnitude) |
| Complete GB `10 km` Hex Grid (`EPSG:27700`) | **`3,040`** cells (`501` zero-crash cells); Global Moran's $I$ = **`0.7846`** |
| LISA High–High Hotspots (BH-FDR 5%) | **`374`** hexes holding **`63.78%`** of GB collisions (Gini = **`0.8087`**) |
| Best Macro-F1 (2025 Holdout, `B = 2,000` CIs) | **`0.432`** (`XGBoost Unweighted + OOF Threshold 1.0/2.4/12.0`) |
| Best Balanced Acc & Fatal Recall | **`0.473`** & **`30.2%`** (`XGBoost Weighted, γ = 0.75`) |
| Best Probability Quality & Ranking | **`Log-Loss = 0.589`**, **`Fatal PR-AUC = 0.0722`** (`5.05×` prev), **`ROC-AUC = 0.712`** |
| Automated Verification | **`83/83`** `testthat` assertions PASS \| **`44/44`** R packages |

---

## 4. Top 15 Viva Questions & Ready-to-Speak Answers

### Q1. Why did you change your project from Python/YOLOv8 to R?
> *"YOLOv8 on CCTV videos is a computer-vision object-detection task, not a statistical data science study. By switching to pure R and the official UK STATS19 structured dataset of 306,710 collisions, we could perform rigorous data cleaning, hypothesis testing, spatial econometrics, tabular machine learning with bootstrap confidence intervals, and interactive analytics."*

### Q2. Does your model predict whether an accident will happen?
> *"No—and that is a critical distinction. Our dataset only contains records of collisions that already happened. Therefore, our model predicts **conditional severity** (Slight, Serious, or Fatal) **given that a collision occurred**. Predicting whether an accident will occur requires traffic-volume exposure data (like vehicles per hour on every road), which STATS19 does not include."*

### Q3. Why can't you say London is the "most dangerous" city if it has the most hotspots?
> *"Because collision counts are not exposure-adjusted risk. London has millions of daily trips and dense road networks, so naturally it has more recorded collisions. Without traffic-volume or vehicle-kilometre denominators, high counts indicate **collision concentration**, not per-kilometre danger."*

### Q4. What is Data Leakage, and how did you prevent it?
> *"Data leakage happens when a model accidentally uses information from the future or from after the outcome occurred. I prevented it in four ways: (1) excluded post-outcome columns like `number_of_casualties` and `did_police_officer_attend_scene_of_accident`; (2) excluded `year`, `police_force`, and `district`; (3) excluded Phase-3 full-dataset z-score/min-max columns because they used 2025 statistics; and (4) fitted all `recipes` encoding, scaling, class weights, and thresholds strictly inside 2023–2024 training folds—never touching 2025."*

### Q5. Why did you exclude `police_force` and GPS coordinates from ML features?
> *"In Phases 5 and 6, we saw huge regional reporting differences—for example, Police Scotland had ~44% KSI while Metropolitan Police had ~17%, largely due to differences in local self-reporting thresholds for minor crashes. Excluding `police_force` and coordinates stops the model from memorizing regional administrative bias and forces it to learn generalizable physical crash factors."*

### Q6. Why didn't you just use Accuracy to pick the best ML model?
> *"Because 75% of collisions are Slight and only 1.46% are Fatal. A lazy baseline that predicts 'Slight' for every single crash gets 73.8% accuracy on 2025 while catching 0% of Fatal crashes! Instead, we used **Macro-F1**, **Balanced Accuracy**, **Fatal Precision/Recall**, **One-vs-Rest PR-AUC**, **Macro ROC-AUC**, and **Log-Loss**."*

### Q7. Why is Fatal Precision only ~7% to 13%? Is the model bad?
> *"Not at all—you have to compare precision against the base rate! Fatal collisions are only **1.43%** of the 2025 test set. Getting **9.8% to 13.0% precision** is a **7× to 9× lift over random**, and our Fatal PR-AUC of **0.0722** is **5.05×** the prevalence baseline (`0.0143`). Also, STATS19 doesn't record actual impact speed, seatbelt use, or driver impairment, which puts a natural ceiling on pre-outcome prediction."*

### Q8. Which single model is the best?
> *"No single model is universally best—it depends on the goal! For **original predicted probabilities and ranking**, `XGBoost (Unweighted)` is best (`Log-Loss = 0.589`, `Fatal PR-AUC = 0.0722`). For **overall balanced classification (Macro-F1)**, `XGBoost (Unweighted + OOF Threshold)` wins (`0.432`). For **maximum Fatal recall / triage**, `XGBoost (Weighted, γ = 0.75)` (`30.2%` recall, `Balanced Acc = 0.473`) or `Decision Tree (Weighted)` (`31.5%` recall) lead. For **highest Fatal precision**, `XGBoost (Inside-Fold Downsampled)` leads (`13.0%`)."*

### Q9. How did you choose the threshold multipliers (`1.0 / 2.4 / 12.0`), and did you cheat using 2025?
> *"We never touched 2025. We ran an 81-point grid search strictly on the `2023–2024` 5-fold **out-of-fold** predictions of unweighted XGBoost—meaning every row's probability came from a model that never saw that row during training—and picked the multipliers maximizing Macro-F1. And in the dashboard, we clearly separate those triage labels from the original unweighted probabilities."*

### Q10. Did you fit a probability calibration model like Platt scaling?
> *"No—we evaluated the **original predicted probabilities** directly and did not fit a post-hoc calibration model. On the untouched 2025 test set, unweighted XGBoost naturally had very low empirical calibration error (`Fatal ECE = 0.00078`), whereas weighted and downsampled models systematically inflated minority probabilities. That's why we label them 'Original XGBoost Predicted Probabilities' rather than 'Calibrated Probabilities.'"*

### Q11. Why did you split by year (`2023–2024` → `2025`) instead of a random 80/20 split?
> *"In real life, you train on past years to score next year's crashes. A random split leaks seasonal and policy patterns from 2025 into training and gives overly optimistic scores. A temporal split honestly tests generalization across the 2024 STATS19 modernization shift."*

### Q12. Why did you use `B = 2,000` bootstrap replicates?
> *"A single test score doesn't tell you how uncertain it is, especially with only 1,453 Fatal crashes in 2025. Stratified nonparametric bootstrapping (`B = 2,000` resamples) gave us tight 95% confidence intervals and paired difference tests proving that XGBoost's lead over Random Forest, Multinomial Logistic, and Downsampled XGBoost is statistically robust."*

### Q13. Why did you convert coordinates to `EPSG:27700` instead of using latitude and longitude?
> *"Latitude and longitude are angles on a curved sphere—1 degree of longitude in Scotland is much shorter in kilometers than near the equator. `EPSG:27700` (British National Grid) projects Great Britain onto a flat planar meter grid so distances for DBSCAN (`250 m / 500 m / 1,000 m`), $k$-NN, and `10 km` hexagons are geometrically valid."*

### Q14. What is the difference between Global Moran's $I$ and Local Moran's $I$ (LISA)?
> *"Global Moran's $I$ gives **one number** (`0.7846`) telling us that collisions are clustered across Great Britain as a whole. Local Moran's $I$ (LISA) tells us **exactly where** those clusters are—highlighting the 374 High–High hotspot hexagons (with BH-FDR 5% correction)."*

### Q15. What does Cramér's $V \le 0.101$ mean if your Chi-square p-values are all `< 0.001`?
> *"With 306,710 observations, Chi-square p-values detect even tiny associations. Cramér's $V$ measures how strong the relationship actually is. Values around `0.05–0.10` mean the association is real, not random noise, but **modest on its own**—which explains why combining 21 variables in a nonlinear model like XGBoost works much better than looking at any single variable."*

---

## 5. Your 5-Minute Live Shiny Dashboard Demo Script

Launch with `shiny::runApp("dashboard")` and walk the examiners through in this exact order:

1. **Page 1 (Overview) — 30 sec:** Point out the `306,710` collisions, the `1.46%` Fatal imbalance, the 2023–2025 trend, and the blue scope banner at the top.
2. **Page 2 (EDA) — 45 sec:** Filter to `Year = 2025`, `Location = Rural`, `Primary Vehicle = Motorcycle / Powered Two-Wheeler` → show all 4 charts update live (`5,375` matched rows) and click **Reset Filters**.
3. **Page 3 (Statistical Analysis) — 45 sec:** Show the Cramér's $V$ chart (`V <= 0.101`), the 5-variable Spearman heatmap, and the BH-FDR family filter on the table.
4. **Page 4 (Geographical & Hotspots) — 45 sec:** Toggle between **LISA Clusters (BH-FDR 5%)** and **10 km Collision Density**, click one red London/Manchester hexagon to show the popup, and mention `EPSG:27700` + non-exposure-adjusted concentration.
5. **Page 5 (Machine Learning) — 45 sec:** Switch the metric dropdown (`Macro-F1` → `Fatal PR-AUC`), toggle `XGBoost Exact TreeSHAP` vs. `Random Forest Permutation`, and show the Calibration Curve proving unweighted XGBoost hugs the diagonal.
6. **Page 6 (Severity Prediction) — 60 sec (Best Crowd-Pleaser!):**
   - Click **`Preset: Urban 30 mph Car Daylight`** → click **Estimate Conditional Severity** → show **`Fatal = 0.26%`, `Triage = Slight`**.
   - Click **`Preset: Rural 60 mph Motorcycle Night`** → click **Estimate Conditional Severity** → show **`Fatal = 8.89%` (`6.2×` base rate), `Triage = Serious`**!
   - Point out that **Box 1 (Original XGBoost Predicted Probabilities)** is kept strictly separate from **Box 2 (OOF-Threshold Triage Classification)**.
7. **Page 7 (Data & Methodology) — 30 sec:** Briefly show the 79-column ML Leakage Audit tab, MD5 checksums, and CSV download buttons.


---

## 6. Complete Concept-by-Concept Study Guide (Nothing Missed!)

If an examiner asks *"What does [term] mean and why did you use it?"*, use these simple, plain-English explanations:

### A. Data Engineering & Cleaning Concepts
1. **Structural Missingness vs. Ordinary Missingness:**
   - *Ordinary missingness:* Someone forgot to write down the weather (`Unknown`).
   - *Structural missingness:* A crash happened on a straight road with no junction, so `junction_control` is blank (`NA`) because a junction doesn't exist! In Phase 3, we labeled `144,706` such rows `"Not Applicable (Non-Junction)"` instead of deleting or imputing them, and flagged `16,476` cross-field conflicts in `flag_junction_inconsistency`.
2. **Multi-Vehicle Priority Hierarchy (`70.13%` of collisions involve 2+ vehicles):**
   - Because one collision can involve a Car + a Motorcycle + an HGV at the same time, you cannot assign just one random vehicle type. We created a clear priority hierarchy (`HGV > Motorcycle > Bus > Pedal Cycle > Van > Other > Car-only`) for `primary_vehicle_type_clean` **AND** kept separate yes/no flags (`involves_motorcycle`, `involves_hgv`, `involves_pedal_cycle`) plus `number_of_vehicles` so no multi-vehicle information is lost.
3. **Configurable Schema Mapping (`R/schema_config.R`):**
   - Instead of hardcoding column names everywhere, we put column mappings in `schema_config.R` so the system can adapt to other structured road-accident datasets in the future.
4. **MD5 Checksums (Data Immutability):**
   - An MD5 checksum is a 32-character digital fingerprint of a file. If even **one single number or comma** changes in the CSV, the MD5 completely changes. We verified `c76b8e8001631355369365a41d703994` (raw) and `9e523a3f08fee5d011894862e35a2893` (cleaned) after every single phase to prove we never tampered with the datasets.
5. **`"Unknown"` Reporting-Proxy Bias:**
   - In the UK, minor (Slight) crashes are often self-reported online without police attending, so people frequently leave weather, road surface, or junction fields `"Unknown"`. That makes `"Unknown"` look statistically correlated with Slight crashes! We explicitly guarded against this in **Phase 5** (comparing Cramér's $V$ with and without `"Unknown"`) and **Phase 7** (testing on the `83,595` complete-substantive `2025` records and checking TreeSHAP, where `"Unknown"` was only `3.10%` of Fatal importance).

---

### B. Statistical Analysis Concepts (Phase 5)
6. **Chi-Square Assumptions & Monte Carlo Simulation (`B = 10,000`):**
   - Standard Chi-square requires enough expected observations in each table cell (Cochran's rule: no cell `< 1` and `<= 20%` of cells `< 5`). Whenever a table had sparse categories (like rare weather × Fatal), we used **Monte Carlo Chi-square** (simulating `10,000` random tables) so p-values stay mathematically accurate.
7. **Multiple-Testing Correction (Benjamini–Hochberg FDR) & Hypothesis Families:**
   - If you run 20 hypothesis tests at $\alpha = 0.05$, by pure luck ~1 test can look "significant" even when nothing is real (Type I false positive). **Benjamini–Hochberg False Discovery Rate (BH-FDR)** adjusts p-values to control the expected proportion of false discoveries. We applied it inside **5 clearly defined hypothesis families** so unrelated tests don't distort each other.
8. **Parametric vs. Non-Parametric Tests (Kruskal–Wallis & Spearman):**
   - Parametric tests (like ANOVA or Pearson correlation) assume bell-shaped (normal) distributions and equal variances. Because crash counts, speed limits, and vehicle counts are skewed/discrete, we checked assumptions first and used non-parametric **Kruskal–Wallis** (comparing medians/ranks across groups) and **Spearman rank correlation** (strictly on 5 numeric or genuinely ordered variables—never on unordered nominal categories!).
9. **Conditional Proportion Ratio vs. Exposure-Adjusted Relative Risk:**
   - If rural collisions have `40%` KSI and urban have `20%` KSI, the **conditional proportion ratio** is `2.0×` *among recorded collisions*. We never call it "relative risk of having a crash" because we don't know how many total kilometers people drove on rural vs. urban roads.

---

### C. Spatial & Geographical Concepts (Phase 6)
10. **British National Grid (`EPSG:27700`) — Conformal, Not Equal-Area:**
    - `EPSG:27700` is a **Transverse Mercator conformal projection** (preserves local angles and measures planar meters across Great Britain), **not** an equal-area projection. We used it because `250 m / 500 m / 1,000 m` DBSCAN radii and `10 km` hex grids require planar meters, not curved lat/lon degrees.
11. **Complete Lattice vs. Active-Only Lattice & MAUP Sensitivity:**
    - **MAUP (Modifiable Areal Unit Problem):** Spatial results can change depending on grid size! That's why we tested **`5 km` (`11,388` cells), `10 km` (`3,040` cells), and `20 km` (`857` cells)** hexagons AND compared **Queen Contiguity** (touching neighbors) vs. **$k$-Nearest Neighbors (`k = 6, 8`)** spatial weights.
    - **Why include `501` zero-collision land hexagons?** Excluding rural land with 0 crashes artificially shrinks the map and biases Moran's $I$ and Gini downward (`0.8087` complete vs. `0.7709` active-only).
12. **DBSCAN vs. K-Means Clustering:**
    - **K-Means (`K = 12`):** Forces every single crash into 12 round zones—even sparse rural areas—and you have to guess `K` upfront.
    - **DBSCAN (`eps`, `minPts`):** Finds natural, arbitrary-shaped dense pockets (like city corridors) and labels isolated rural crashes as "noise." We inspected **$k$-distance plots** first (`Urban median = 519 m` vs. `Rural median = 2,132 m`) and tested a **$3 \times 3$ sensitivity grid** (`250/500/1,000 m × 15/25/50 minPts`) instead of pretending one setting is "the only truth."
13. **Why We Excluded Empirical-Bayes Smoothing (`EBImoran.mc`):**
    - Empirical-Bayes rate smoothing shrinks noisy small-area rates toward the national mean using a population/exposure denominator. Because STATS19 has **no exposure denominator**, applying EB smoothing would be statistically invalid—so we used honest permutation-based Moran's $I$ on `log10(1 + count)` instead.

---

### D. Machine Learning & Modeling Concepts (Phase 7)
14. **How Each of Our 4 ML Algorithms Works (2-Sentence Summary Each):**
    - **Multinomial Logistic Regression (`nnet::multinom`):** A linear baseline that predicts log-odds for each severity class vs. `Slight`. Easy to interpret via **Odds Ratios** (e.g., `speed_limit_clean` OR = `1.67`, `involves_motorcycle` OR = `1.72`, `Daylight` OR = `0.67`), but cannot automatically learn complex nonlinear interactions.
    - **Decision Tree (`rpart`):** Builds a simple flowchart of yes/no rules (its very first split is `speed_limit_clean < 35 mph`). Very easy to visualize and explain, but a single tree has higher variance.
    - **Random Forest (`ranger`, 500 trees):** Trains 500 independent decision trees on random bootstrap subsets of rows and features (**bagging**), then averages their probabilities. Much more stable than a single tree and provides **Permutation Importance** (randomly shuffles one feature and measures how much accuracy/probability quality drops).
    - **XGBoost (`xgboost`, `multi:softprob`, `hist`):** Builds trees **one after another** (**gradient boosting**), where each new tree focuses on fixing the errors of the previous trees, with L1/L2 regularization and **early stopping** to avoid overfitting. Best performer on tabular data and provides **Exact TreeSHAP**!
15. **Preprocessing Hygiene (`recipes` Inside Training Folds):**
    - Inside each CV fold, we fitted `recipes` strictly on the training slice (`prep()`) and applied it to the validation/test slice (`bake()`):
      - `step_novel()`: Safely handles unseen category levels in future years without crashing.
      - `step_other()`: Groups ultra-rare categories into `"Other_Rare"`.
      - `step_zv()`: Removes zero-variance constant columns.
      - **Cyclical `hour_sin` / `hour_cos` (Linear model):** Converts `hour (0–23)` onto a circle so the linear model knows `23:00` (11 PM) and `00:00` (midnight) are 1 hour apart, not 23 hours apart!
16. **Tempering Exponent ($\gamma$) for Class Weights:**
    - Full inverse-frequency weighting ($\gamma = 1.0$) multiplies every Fatal row's loss by `~22.6×`, which makes the model panic and predict "Fatal" way too often (destroying precision and Log-Loss). **Tempered weighting** ($w_c \propto (N/N_c)^\gamma$ with $\gamma = 0.75$) softens the penalty and finds a much better balance!
17. **Evaluation Metrics in Plain English:**
    - **Confusion Matrix:** A `3 × 3` table comparing Actual vs. Predicted severity. Dividing each row by its total gives **Per-Class Recall** (what % of real Fatal crashes did we catch?).
    - **Precision:** Out of all crashes the model *flagged* as Fatal, what % were actually Fatal?
    - **Recall (Sensitivity):** Out of all *actual* Fatal crashes, what % did the model catch?
    - **F1-Score & Macro-F1:** F1 is the harmonic mean of Precision and Recall. **Macro-F1** averages F1 equally across `Slight`, `Serious`, and `Fatal`—so a model cannot hide behind the 75% Slight majority!
    - **Balanced Accuracy:** Average of the 3 per-class recalls (a blind majority model always gets `33.3%`).
    - **ROC-AUC vs. PR-AUC:** ROC-AUC plots True Positive Rate vs. False Positive Rate (can look inflated when 98.5% of rows are negative). **PR-AUC (Precision–Recall AUC)** focuses directly on the rare positive class (`Fatal = 1.43%`), making it the gold-standard metric for severe imbalance (`0.0722` = **`5.05×`** random!).
    - **Log-Loss, Brier Score & ECE (Calibration Metrics):** Measure how accurate the *predicted probabilities* are (not just the final label). Lower is better! `Fatal ECE = 0.00078` means when unweighted XGBoost predicts a `2%` Fatal probability, roughly `2%` of those crashes are actually Fatal.
    - **TreeSHAP (SHapley Additive exPlanations):** Borrowed from game theory—it calculates the exact contribution of each feature to pushing a crash's predicted log-odds up or down. We summed dummy columns back to their **21 parent features** (using SHAP's additivity property).
    - **Paired Bootstrap Difference Test (`B = 2,000`):** Resamples the `2025` test set `2,000` times (preserving class counts) and computes `Model A − Model B` on every resample. If the 95% CI of the difference does not cross `0`, Model A's gain is statistically robust!

---

### E. R Shiny & Software Engineering Concepts (Phases 8–10)
18. **Why Modular Shiny (`global.R` + `modules/mod_*.R`):**
    - `global.R` loads data and saved models **once** when the app starts (instead of reloading for every click).
    - Each of the 7 pages is a self-contained **Shiny Module** using `NS(id)` and `moduleServer()`, preventing input/output ID clashes and making the app easy to maintain and test.
19. **Reactivity & Input Validation:**
    - `reactive()` automatically recalculates EDA charts only when a filter changes; `eventReactive()` runs live `XGBoost` prediction only when the user clicks **"Estimate Conditional Severity"**; `validate(need(...))` displays friendly messages instead of red error screens if a filter returns 0 rows or invalid vehicle counts.
20. **Automated Testing (`testthat` + `shiny::testServer()`):**
    - Instead of only clicking manually, `tests/test_pipeline.R` automatically verifies **83 assertions** (zero Python files, all 44 packages, exact MD5 checksums, leakage rules, all 7 Shiny modules, live prediction sanity, and HTML report size) in ~28 seconds!
