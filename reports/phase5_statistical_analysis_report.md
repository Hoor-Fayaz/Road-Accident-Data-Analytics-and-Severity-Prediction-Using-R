# Phase 5: Inferential Statistical Analysis Report (Methodologically Verified)
## Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System

**Dataset:** Cleaned UK Department for Transport (DfT) STATS19 Open Data (`data/processed/cleaned_accidents.rds`, $N = 306,710$ police-reported personal-injury collisions across Great Britain, 2023–2025).  
**Reproducible Script:** `R/statistical_analysis.R`  
**Generated Artifacts:** 10 statistical & governance tables (`outputs/tables/stat_*.csv`) and 5 diagnostic visualizations (`outputs/figures/16_*.png` – `20_*.png`).

---

## 1. Statistical Methodology & Governance Verification

Prior to finalizing inferential conclusions, seven methodological safeguards were verified and enforced across all code, tables, figures, and interpretations:

1. **Measurement-Scale Eligibility for Spearman Rank Correlation (`stat_spearman_variables_manifest.csv`):**  
   Spearman's $\rho$ is calculated **exclusively on quantitative numeric or genuinely ordinal variables** (`Collision Severity [Ordinal]`, `Posted Speed Limit [mph]`, `Number of Vehicles`, `Oldest Vehicle Age [Years]`, and `Collision Year`). Nominal multi-category variables, binary dichotomized nominal indicators (`0/1`), cyclical clock/calendar scales (`hour`, `month`, `day_of_week`), and post-outcome variables (`casualties`, `police_attended`) are strictly excluded from rank correlation.
2. **Conditional Severity Proportions vs. Exposure-Adjusted Risk:**  
   Because STATS19 contains only recorded personal-injury collisions without traffic-volume or Vehicle-Kilometres-Travelled (VKT) denominators, all single-group proportions and two-group differences estimate **conditional collision-severity proportions among recorded collisions**—$P(\text{Severity} \mid \text{Recorded Injury Collision, } X)$ and $\Delta P(\text{Severity} \mid \text{Recorded Collision})$—**not** unconditional or exposure-adjusted accident occurrence risks.
3. **Restrained Cramér's $V$ Interpretation:**  
   Under Cohen's (1988) contingency conventions ($\text{df}^*=1$: Small $= 0.10$, Medium $= 0.30$; $\text{df}^*=2$: Small $= 0.071$, Medium $= 0.212$), **all bivariate Cramér's $V$ values in this dataset are small or negligible in absolute magnitude ($V \le 0.1010$, $V^2 \le 1.02\%$)**. The highest values (`Urban/Rural` $V = 0.1010$, `Priority Vehicle Category` $V = 0.0875$, `Speed Zone` $V = 0.0821$) are interpreted as **relatively stronger bivariate associations within this multi-factorial dataset**, never overstated as large standalone effects.
4. **Chi-Square Expected-Cell Decision Rules (`stat_assumption_diagnostics.csv`):**  
   Every contingency table was audited against both **Cochran's (1954) classical criterion** ($0$ cells with $E_{ij} < 1$ and $\le 20\%$ of cells with $E_{ij} < 5$) and a **strict conservative all-cells rule ($\min E_{ij} \ge 5$)** appropriate for rare (`1.46%`) Fatal outcomes:
   - Administrative missing/unknown codes (`19` `"Unallocated / Unknown"` rows in `urban_rural_clean` where $E_{\text{Fatal}} = 0.28 < 1$; `22` `"Unknown / Unrecorded"` rows in `light_conditions_clean` where $E_{\text{Fatal}} = 0.32 < 1$) and self-reported `"Unknown"` rows were excluded from primary physical-factor tests and evaluated separately in an `"Unknown"`-inclusion sensitivity audit (`stat_cramers_v_ranking.csv`).
   - Whenever any substantive physical cell had $E_{ij} < 5$—specifically `"Snowing + high winds"` $\times$ `"Fatal"` in **H03a** ($n = 86, E_{\text{Fatal}} = 1.29 < 5$, $4.17\%$ of cells $< 5$)—asymptotic approximation was replaced by **exact Monte Carlo simulation ($B = 10,000$ replicates)** and cross-checked against consolidated snowing categories (**H03b_Sens**, $\min E_{ij} = 14.35 \ge 5$).
5. **Family-Wise Benjamini–Hochberg (BH) Multiple-Testing Architecture (`stat_multiple_testing_families.csv`):**  
   To prevent p-value distortion from mixing heterogeneous questions or double-counting paired sensitivity checks (`H03b_Sens`, `H12_Welch_Sens`), BH False Discovery Rate (`p.adjust(method = "BH")`) and Holm adjustments are applied within **five clearly defined hypothesis families**:
   - **Family 1 ($m = 9$):** Primary pre-outcome categorical $\chi^2$ independence tests (`H01`–`H09`).
   - **Family 2 ($m = 4$):** Primary temporal & annual comparability tests (`H10`–`H13`).
   - **Family 3 ($m = 3$):** Quantitative pre-outcome Kruskal–Wallis tests across severity (`H14`–`H16`).
   - **Family 4 ($m = 10$ each for KSI and Fatal):** Pre-specified two-group conditional severity proportion contrasts (`stat_two_group_risk_differences_ci.csv`).
   - **Family 5 ($m = \binom{5}{2} = 10$):** Unique off-diagonal Spearman rank correlations among the 5 numeric/ordinal variables (`stat_spearman_correlation_matrix.csv`).
   *(A global BH-FDR adjustment across all $16$ primary tests `H01`–`H16` is also recorded in `stat_hypothesis_tests_master.csv` and yields identical inference decisions).*
6. **Multi-Vehicle Collision Representation (`stat_vehicle_representation_audit.csv`):**  
   Across all `306,710` recorded collisions, **`70.13%` (`215,095`) involve two or more vehicles**, often spanning multiple vehicle classes. Because standard Pearson $\chi^2$ contingency tables require mutually exclusive observations, `primary_vehicle_type_clean` (**H06**) represents a **collision-level priority hierarchy** (`1: HGV > 2: Motorcycle/PTW > 3: Bus/Coach > 4: Pedal Cycle > 5: Van/LGV > 6: Other Motor > 7: Car/Taxi-only`), complemented in **Family 4** by non-mutually-exclusive binary involvement indicators (`involves_motorcycle`, `involves_hgv`, `involves_pedal_cycle`):
   - `87.56%` (`10,282 / 11,743`) of Priority-1 `HGV` collisions are multi-vehicle crashes, including `815` mixed `HGV + Motorcycle` and `761` mixed `HGV + Pedal Cycle` collisions.
   - `81.62%` (`41,552 / 50,907`) of Priority-2 `Motorcycle` collisions are multi-vehicle crashes (predominantly `Motorcycle + Car/Van`, plus `1,221` `Motorcycle + Pedal Cycle` crashes; the `815` `HGV + Motorcycle` crashes reside in Priority 1).
   - `92.39%` (`40,908 / 44,277`) of Priority-4 `Pedal Cycle` collisions are multi-vehicle crashes (predominantly `Cycle + Car/Van`), whereas Priority-7 `Car / Taxi` (`161,863` collisions; `59.60%` multi-vehicle) represents collisions involving **only** cars/taxis (and/or pedestrians).

---

## 2. Primary Hypothesis Testing Results by Defined Family

### 2.1 Family 1 ($m = 9$ Primary Tests) & Paired Weather Sensitivity Check: Categorical Independence

| ID | Family Role | Pre-Outcome Factor vs. Severity | Test & Expected-Cell Check | $\chi^2$ (df) | Raw $p$ | Within-Family BH $p$ | Cramér's $V$ (95% CI) | Restrained Magnitude Assessment |
|---|---|---|---:|---:|---:|---|---|---|
| **H01** | Family 1 | **Urban vs. Rural Setting** ($n=306,691$) | Asymptotic $\chi^2$ ($\min E_{ij}=1,487.9$) | `3,131.14` ($2$) | `< 2.2e-16` | `< 2.2e-16` | **`0.1010`** `[0.0975, 0.1046]` | Small absolute effect ($V^2=1.02\%$); relatively strongest in dataset |
| **H06** | Family 1 | **Priority Vehicle Category** ($n=305,387$) | Asymptotic $\chi^2$ ($\min E_{ij}=51.8$) | `4,680.88` ($12$) | `< 2.2e-16` | `< 2.2e-16` | **`0.0875`** `[0.0840, 0.0911]` | Small absolute effect ($V^2=0.77\%$); relatively stronger in dataset |
| **H05** | Family 1 | **Speed-Limit Category** ($n=306,710$) | Asymptotic $\chi^2$ ($\min E_{ij}=596.6$) | `4,139.50` ($6$) | `< 2.2e-16` | `< 2.2e-16` | **`0.0821`** `[0.0786, 0.0857]` | Small absolute effect ($V^2=0.67\%$); relatively stronger in dataset |
| **H02** | Family 1 | **Ambient Lighting** ($n=306,688$) | Asymptotic $\chi^2$ ($\min E_{ij}=32.5$) | `1,954.82` ($8$) | `< 2.2e-16` | `< 2.2e-16` | **`0.0565`** `[0.0529, 0.0600]` | Very weak / sub-small overall (strong localized unlit-darkness residual $z=+34.3$) |
| **H04** | Family 1 | **Physical Road Type** ($n=299,012$) | Asymptotic $\chi^2$ ($\min E_{ij}=75.6$) | `1,290.90` ($8$) | `< 2.2e-16` | `< 2.2e-16` | **`0.0465`** `[0.0429, 0.0500]` | Very weak / modest magnitude |
| **H07** | Family 1 | **Time-of-Day Regime** ($n=306,710$) | Asymptotic $\chi^2$ ($\min E_{ij}=254.1$) | `1,191.26` ($8$) | `< 2.2e-16` | `< 2.2e-16` | **`0.0441`** `[0.0405, 0.0476]` | Very weak / modest magnitude |
| **H09** | Family 1 | **Junction Control (incl. Non-Junc)** ($n=296,419$) | Asymptotic $\chi^2$ ($\min E_{ij}=19.2$) | `956.12` ($8$) | `< 2.2e-16` | `< 2.2e-16` | **`0.0402`** `[0.0366, 0.0438]` | Very weak / modest magnitude |
| **H03a** | Family 1 | **Detailed Weather (8 levels)** ($n=297,845$) | **Monte Carlo $\chi^2$ ($B=10,000$; 1 cell $E_{ij}=1.29<5$)** | `205.52` (MC) | `9.999e-05` | `9.999e-05` | **`0.0186`** `[0.0150, 0.0222]` | Negligible / trivial magnitude (large-$N$ significance) |
| **H08** | Family 1 | **Road Surface Condition** ($n=299,679$) | Asymptotic $\chi^2$ ($\min E_{ij}=7.8$) | `57.69` ($8$) | `1.322e-09` | `1.322e-09` | **`0.0098`** `[0.0062, 0.0134]` | Negligible / trivial magnitude (large-$N$ significance) |
| *H03b* | *Sensitivity* | *Weather (Snow Consolidated)* ($n=297,845$) | *Asymptotic $\chi^2$ ($\min E_{ij}=14.4$)* | *`204.51` ($12$)* | *`< 2.2e-16`* | *`< 2.2e-16`* | *`0.0185` `[0.0149, 0.0221]`* | *Confirms H03a negligible magnitude under all-$E_{ij}\ge 5$* |

*Key Sensitivity Insight (`16_cramers_v_effect_size_ranking.png`):* Including administrative `"Unknown / Unrecorded"` rows artificially inflates `road_surface_clean` Cramér's $V$ from `0.0098` to `0.0440` and `weather_consolidated` from `0.0185` to `0.0427` because public self-reported slight-injury forms disproportionately omit environmental codes.

---

### 2.2 Family 2 ($m = 4$ Primary Temporal Tests) & Family 3 ($m = 3$ Quantitative Kruskal–Wallis Tests)

| ID | Family | Research Question & Selected Test (After Shapiro–Wilk / Levene Checks) | Statistic (df) | Within-Family BH $p$ | Effect Size & 95% CI / Group Summary | Restrained Plain-Language Interpretation |
|---|---|---|---:|---:|---|---|
| **H10** | Family 2 | Recorded severity proportions across **2023, 2024, 2025** — Asymptotic $\chi^2$ ($\min E_{ij}=1,473.2$) | $\chi^2 = 159.10$ ($4$) | `< 2.2e-16` | **$V = 0.0161$ (Negligible)**; `[0.0126, 0.0196]` | Observed Serious share rose (`22.48%`→`24.81%`) while observed Fatal share stayed flat (`1.46%`→`1.43%`, trend $p=0.59$); coincides with 2024 STATS19 transition & reporting shifts (not definite safety change). |
| **H11** | Family 2 | Conditional severity across **Weekend vs. Weekday** — Asymptotic $\chi^2$ ($\min E_{ij}=1,107.8$) | $\chi^2 = 373.71$ ($2$) | `< 2.2e-16` | **$V = 0.0349$ (Very Weak)**; `[0.0314, 0.0384]` | Weekend recorded crashes have a modestly higher conditional KSI share (`27.55%` vs. `24.16%`). |
| **H12** | Family 2 | **Daily recorded collision counts: Weekday vs. Weekend** ($N=1,096$ days; Weekday Shapiro $p=1.36\times 10^{-5}$) — **Mann–Whitney–Wilcoxon** | $W = 197,337.5$ | `< 2.2e-16` | **Rank-Biserial $r = 0.6104$ (Large)**; HL median diff **`[+47.0, +58.0]`/day** | Weekdays record ~`53` more injury collisions/day than Weekends (reflecting commuter travel volume, not per-trip risk). *(Sensitivity Welch $t = 17.99, \text{df} = 636.8, d = 1.1478$, mean diff `[+46.61, +58.03]`/day).* |
| **H13** | Family 2 | **Daily recorded collision counts across 4 Seasons** ($N=1,096$ days; Levene $F=19.26, p=3.56\times 10^{-12}$) — **Kruskal–Wallis** | $H = 45.585$ ($3$) | `6.95e-10` | **$\varepsilon^2 = 0.0416$ (Small–Moderate)**; Welch $F(3, 600.9)=17.37$ | Daily recorded crash counts are lowest in Winter and highest in Summer/Autumn. |
| **H14** | Family 3 | **Posted Speed Limit (mph)** across Severity ($N=306,710$; discrete `{20..70}`, Levene $F=753.2$) — **Kruskal–Wallis** | $H = 3,497.45$ ($2$) | `< 2.2e-16` | **$\varepsilon^2 = 0.0114$ (Small)**; Mean: Slight `35.2`, Serious `37.3`, **Fatal `46.7` mph** | Fatal and Serious recorded crashes occur on higher posted-speed roads than Slight crashes. |
| **H15** | Family 3 | **Oldest Motor-Vehicle Age (yrs)** across Severity ($n=267,714$; right-skewed, Levene $F=305.1$) — **Kruskal–Wallis** | $H = 31.281$ ($2$) | `1.61e-07` | **$\varepsilon^2 = 0.0001$ (Negligible)**; Mean: Slight `10.68`, Serious `10.83`, Fatal `11.49` yrs | Trivial distributional difference (<1 year) detected solely due to huge sample size. |
| **H16** | Family 3 | **Number of Vehicles Involved** across Severity ($N=306,710$; discrete `1–26`, Levene $F=1,685.5$) — **Kruskal–Wallis** | $H = 2,411.99$ ($2$) | `< 2.2e-16` | **$\varepsilon^2 = 0.0079$ (Very Small)**; Mean: Slight `1.84`, Serious `1.74`, Fatal `1.77` | Single-vehicle collisions (pedestrian impacts & run-off-road crashes) slightly shift Serious/Fatal vehicle counts downward relative to 2-vehicle urban shunts. |

---

## 3. Conditional Severity Proportion Confidence Intervals (95% Level, Family 4)

- **Single-Group Proportions (`stat_proportion_confidence_intervals.csv`):** 95% **Wilson Score Intervals** (without continuity correction) estimate conditional severity among recorded collisions: nationally, $P(\text{KSI} \mid \text{Recorded Collision}) = 24.999\%$ (`95% CI [24.846%, 25.152%]`) and $P(\text{Fatal} \mid \text{Recorded Collision}) = 1.460\%$ (`[1.418%, 1.503%]`).
- **Two-Group Conditional Proportion Contrasts (`stat_two_group_risk_differences_ci.csv`, Figure 17):** 95% **Yates Continuity-Corrected Two-Sample Score Intervals (`stats::prop.test`)** with Family 4 BH-FDR adjustment ($m = 10$; note non-exclusive `involves_*` indicators are used for vehicle contrasts so mixed multi-vehicle crashes such as the `815` HGV+Motorcycle collisions are accurately included in both involvement contrasts):

| Recorded-Collision Contrast (Group 1 vs. Group 2) | Conditional KSI Proportion Diff $\Delta p$ (95% CI) | Conditional KSI Prop. Ratio (PR) | Conditional Fatal Proportion Diff $\Delta p$ (95% CI) | Conditional Fatal Prop. Ratio (PR) | Family 4 BH-FDR |
|---|---|---|---|---|---|
| **Any Motorcycle Involved (`51,722`) vs. No Motorcycle** | **`+11.54 pp`** `[+11.09, +11.98]` | `1.50×` | **`+0.82 pp`** `[+0.68, +0.95]` | `1.62×` | Both $p_{\text{BH}} < 0.001$ |
| **Unlit Darkness (`17,005`) vs. Daylight (`218,605`)** | **`+11.11 pp`** `[+10.37, +11.85]` | `1.46×` | **`+3.31 pp`** `[+2.99, +3.63]` | **`3.71×`** | Both $p_{\text{BH}} < 0.001$ |
| **High-Speed (`60–70 mph`) vs. Urban (`20–30 mph`)** | **`+9.28 pp`** `[+8.85, +9.72]` | `1.41×` | **`+2.86 pp`** `[+2.70, +3.02]` | **`4.75×`** | Both $p_{\text{BH}} < 0.001$ |
| **Late Night (`00–05h`) vs. Morning Rush (`06–09h`)** | **`+8.71 pp`** `[+7.93, +9.49]` | `1.39×` | **`+2.04 pp`** `[+1.76, +2.32]` | `2.81×` | Both $p_{\text{BH}} < 0.001$ |
| **Rural (`101,927`) vs. Urban (`204,764`) Roads** | **`+7.31 pp`** `[+6.98, +7.65]` | `1.32×` | **`+1.98 pp`** `[+1.87, +2.09]` | `3.47×` | Both $p_{\text{BH}} < 0.001$ |
| **Weekend vs. Weekday Recorded Collisions** | **`+3.39 pp`** `[+3.02, +3.75]` | `1.14×` | **`+0.44 pp`** `[+0.34, +0.55]` | `1.33×` | Both $p_{\text{BH}} < 0.001$ |
| **Open Road (Non-Junction) vs. At Junction** | **`+2.66 pp`** `[+2.34, +2.98]` | `1.11×` | **`+1.11 pp`** `[+1.02, +1.20]` | `2.15×` | Both $p_{\text{BH}} < 0.001$ |
| **Any HGV Involved (`11,743`) vs. No HGV** | **`+2.48 pp`** `[+1.66, +3.31]` | `1.10×` | **`+3.49 pp`** `[+3.10, +3.89]` | **`3.64×`** | Both $p_{\text{BH}} < 0.001$ |
| **Wet / Icy / Flooded vs. Dry Surface** | **`+0.77 pp`** `[+0.42, +1.13]` | `1.03×` | **`+0.25 pp`** `[+0.15, +0.36]` | `1.18×` | Both $p_{\text{BH}} < 0.001$ |
| **Year 2025 vs. Year 2023 Recorded Collisions** | **`+2.30 pp`** `[+1.93, +2.68]` | `1.10×` | **`-0.03 pp`** `[-0.13, +0.08]` | `0.98×` | KSI $p_{\text{BH}} < 0.001$; **Fatal NS ($p_{\text{BH}} = 0.60$)** |

---

## 4. Yearly Comparability Audit: Observed Changes vs. 2024 STATS19 Schema & Reporting Effects

Comparing 2023, 2024, and 2025 (`stat_yearly_temporal_comparability.csv`, Figure 19) requires strictly separating **what is directly observed in the recorded dataset** from **potential administrative/schema confounders**:

- **Directly Observed in Recorded Data:**
  1. Observed total recorded injury collisions moved from `104,258` (2023) to `100,927` (2024) and `101,525` (2025), with absolute Fatal counts of `1,522`, `1,502`, and `1,453`.
  2. Observed conditional Fatal proportions remained statistically flat (`1.460%`, `1.488%`, `1.431%`; Cochran–Armitage trend $p = 0.5926$; 2025 vs. 2023 $\Delta p = -0.029\text{ pp}$, $p_{\text{BH}} = 0.60$).
  3. Observed conditional Serious proportions increased from `22.481%` (2023) to `23.351%` (2024) and `24.813%` (2025), while observed Slight proportions decreased from `76.059%` to `73.756%` ($V = 0.0161$, negligible effect size).
- **Concurrent Schema & Reporting Changes Preventing Causal Safety Claims:**
  1. **2024 STATS19 Modernization Transition:** Coinciding with UK DfT's 2024 revision of junction and crossing fields, unrecorded/unknown `junction_detail` jumped from **`2.30%` (2023)** to **`6.94%` (2024)** and **`8.01%` (2025)** (and unknown `pedestrian_crossing` rose similarly).
  2. **Self-Reporting & Slight-Crash Denominator Compression:** Collisions submitted via non-police-attended self-completion forms increased from **`20.37%` (2023)** → **`21.32%` (2024)** → **`22.67%` (2025)** while recorded Slight counts dropped by `4,417`. If fewer minor collisions enter police records—or clinical Injury-Based Reporting Systems (CRaSH/COPA) reclassify borderline injuries—the recorded Serious/Slight ratio shifts mechanically without any true deterioration in underlying road safety. Consequently, **observed 2023–2025 Serious/Slight proportion shifts must not be interpreted as definite changes in underlying Great Britain road safety**.

---

## 5. Spearman Rank Correlation Among Strictly Numeric & Genuinely Ordinal Variables (Family 5)

Restricting Spearman's $\rho$ to the 5 eligible quantitative/ordinal variables (`stat_spearman_correlation_matrix.csv`, Figure 20; Family 5 BH-FDR across $m = 10$ unique pairs) yields clean, artifact-free monotonic findings:

| Variable Pair | Pairwise $N$ | Spearman $\rho$ | Raw $p$ | Family 5 BH $p$ | Substantive Interpretation |
|---|---:|---:|---:|---:|---|
| `Oldest Vehicle Age` vs. `Number of Vehicles` | 267,714 | **`+0.1669`** | `< 2.2e-16` | `< 2.2e-16` | Multi-vehicle crashes naturally have a higher maximum age across $\ge 2$ vehicles than single-vehicle crashes (order-statistic effect). |
| `Oldest Vehicle Age` vs. `Posted Speed Limit` | 267,714 | **`+0.1184`** | `< 2.2e-16` | `< 2.2e-16` | Rural/high-speed crashes involve slightly older maximum vehicle ages than urban low-speed crashes. |
| `Number of Vehicles` vs. `Collision Severity (Ordinal)` | 306,710 | **`-0.0887`** | `< 2.2e-16` | `< 2.2e-16` | Modest negative rank correlation because single-vehicle crashes (pedestrian & run-off-road impacts) have higher Serious/Fatal shares than 2-vehicle shunts. |
| `Posted Speed Limit` vs. `Number of Vehicles` | 306,710 | **`+0.0873`** | `< 2.2e-16` | `< 2.2e-16` | Higher-speed arterials/motorways experience slightly more multi-vehicle collisions than 20/30 mph streets. |
| `Posted Speed Limit` vs. `Collision Severity (Ordinal)` | 306,710 | **`+0.0856`** | `< 2.2e-16` | `< 2.2e-16` | Modest positive monotonic increase in conditional injury severity as posted speed limit rises. |
| `Collision Year` vs. `Oldest Vehicle Age` | 267,714 | **`+0.0305`** | `3.56e-56` | `5.93e-56` | Slight fleet aging (+0.3 yrs) across 2023–2025 recorded collisions. |
| `Collision Year` vs. `Collision Severity (Ordinal)` | 306,710 | **`+0.0213`** | `3.55e-32` | `5.08e-32` | Trivial positive rank shift reflecting the 2023–2025 recorded Serious/Slight reporting shift. |
| `Collision Year` vs. `Posted Speed Limit` | 306,710 | **`-0.0099`** | `4.71e-08` | `5.88e-08` | Slight downward shift in posted speed limits following 2023–2025 UK urban `20 mph` expansions. |
| `Collision Year` vs. `Number of Vehicles` | 306,710 | **`-0.0065`** | `3.58e-04` | `3.97e-04` | Negligible magnitude. |
| `Oldest Vehicle Age` vs. `Collision Severity (Ordinal)` | 267,714 | **`+0.0032`** | `0.0938` | **`0.0938` (NS)** | **Not monotonically significant ($p_{\text{BH}} = 0.094$):** reflects the mildly U-shaped non-monotonic vehicle-age pattern (`0–3 yr` and `21+ yr` bands both slightly exceed `8–12 yr` bands). |
