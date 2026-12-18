# Phase 4: Exploratory Data Analysis (EDA) Report
## Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System

**Dataset:** UK Department for Transport (DfT) STATS19 Open Data (2023–2025 Collisions + Vehicle Enrichment)  
**Coverage & Scope:** **Police-reported personal-injury road collisions on public highways in Great Britain** ($N = 306,710$ across $1,096$ calendar days, $44$ territorial police forces, and $353$ local authority districts).  
**Reproducible Script:** `R/exploratory_analysis.R`  
**Generated Outputs:** 15 publication-grade `ggplot2` figures (`outputs/figures/01_*.png` – `15_*.png`) and 14 summary tables (`outputs/tables/eda_*.csv`).

---

## 1. Pre-EDA Data Integrity & Leakage Verification

Prior to generating descriptive statistics or charts, `verify_pre_eda_requirements()` in `R/exploratory_analysis.R` programmatically verified all three Phase 3 governance constraints (`outputs/tables/eda_precheck_verification.csv`):

1. **Intentionally Retained vs. Unresolved Missing Values (`PASS`):**
   - Across all **51 active cleaned, derived, and target analytical columns**, unresolved missingness is **`0` `NA`s**.
   - Intentionally retained missingness is strictly isolated to untouched raw variables: **`14` un-geocoded collision records** (`0.0046%`, flagged via `has_valid_coordinates == FALSE` so coordinate maps use `306,696` valid WGS84 records while non-spatial and district tables retain all `306,710` rows) and **`38,996` raw `oldest_vehicle_age` `NA`s** (resolved without global mean fabrication via the complete 8-level `vehicle_age_band` factor).
2. **Structural `junction_control` Preservation & Conflict Flagging (`PASS`):**
   - Original `junction_control` remains verbatim (`138,521` raw `NA`s and `168,189` recorded values).
   - All **`16,476`** cross-field reporting conflicts (crashes coded `"Not at junction or within 20 metres"` that simultaneously carried a junction-control code) remain flagged `TRUE` in `flag_junction_inconsistency`.
   - All **`144,706`** non-junction collisions are explicitly labeled `"Not Applicable (Non-Junction)"` in `junction_control_clean`.
3. **Post-Outcome Leakage Isolation (`PASS`):**
   - All **4 post-outcome columns** (`number_of_casualties`, `post_outcome_casualties`, `did_police_officer_attend_scene_of_accident`, `post_outcome_police_attended`) remain partitioned as `FORBIDDEN_POST_OUTCOME_LEAKAGE` with **`0` overlap** against the `37` eligible pre-outcome predictors.
4. **Dataset Immutability (`PASS`):**
   - MD5 checksums of both `data/raw/uk_stats19_collisions_2023_2025_enriched.csv` (`c76b8e8001631355369365a41d703994`) and `data/processed/cleaned_accidents.csv` (`9e523a3f08fee5d011894862e35a2893`) were verified identical before and after EDA execution.

> **Methodological Scope & Non-Causal Interpretation Note:**  
> Throughout this report, all severity percentages represent **observational conditional proportions** $P(\text{Severity} \mid \text{Police-Reported Injury Collision, } X)$. Because STATS19 captures only police-reported personal-injury collisions (excluding property-damage-only crashes and unreported minor incidents) and lacks continuous vehicle-kilometres-travelled (VKT) exposure denominators, observed associations reflect real-world risk co-occurrence rather than isolated causal effects.

---

## 2. Dataset Overview & Statutory Severity Distribution

Across 1 January 2023 – 31 December 2025 (`1,096` days), Great Britain averaged **`279.8` police-reported injury collisions per day** ($\text{SD} = 51.3$; $\text{Median} = 281$, $\text{IQR} = 247\text{–}312$), involving a mean of **`1.82` vehicles per collision** ($\text{Median} = 2$, range $1\text{–}26$).

| Statutory Severity | Collisions ($N$) | Dataset Share (%) | Urban Count | Rural Count | Rural Share Within Severity (%) |
|---|---:|---:|---:|---:|---:|
| **Slight** | 230,037 | 75.001% | 158,552 | 71,472 | 31.07% |
| **Serious** | 72,196 | 23.539% | 44,569 | 27,621 | 38.26% |
| **Fatal** | 4,477 | 1.460% | 1,643 | 2,834 | **63.30%** |
| **Combined KSI (Fatal + Serious)** | **76,673** | **25.000%** | **46,212** | **30,455** | **39.72%** |

*Reference:* `outputs/figures/01_severity_distribution.png`, `outputs/tables/eda_severity_distribution.csv`

- **Exact 3:1 Slight-to-KSI Ratio:** Three-quarters (`75.00%`) of reported injury collisions result in slight injuries, while exactly one-quarter (`25.00%`, `76,673` crashes) result in a person being Killed or Seriously Injured (KSI), including `4,477` fatal collisions (`1.46%`).
- **Urban Volume vs. Rural Lethality Asymmetry:** Urban roads generate two-thirds (`66.76%`, `204,764`) of total collisions, yet rural roads (`33.23%` of collisions, `101,927`) account for **`63.30%` (`2,834 / 4,477`) of all fatal collisions**. Conditional on a reported injury collision occurring, the rural fatal proportion (`2.780%`) is **`3.47×`** the urban fatal proportion (`0.802%`), and the rural KSI proportion (`29.88%`) substantially exceeds the urban KSI proportion (`22.57%`).

---

## 3. Temporal Patterns: Yearly, Monthly, Daily, Weekday, Hourly & Seasonal Trends

### 3.1 Annual & Monthly Trajectories (`02_yearly_and_monthly_trends.png`)
- **Annual Totals:** Total reported injury collisions declined slightly from **`104,258` in 2023** (`1,522` Fatal) to **`100,927` in 2024** (`1,502` Fatal) and **`101,525` in 2025** (`1,453` Fatal). Over the same window, the recorded Serious share rose modestly from `22.48%` (2023) to `23.35%` (2024) and `24.81%` (2025).
- **Monthly & Seasonal Cycle (`06_seasonal_and_time_of_day_patterns.png`):** Every year exhibits a pronounced winter trough in **February** (`7,558` in 2023; `7,537` in 2024; `7,155` in 2025), expanding into sustained high-volume plateaus in **May–July** (`9,750` peak in June 2023) and **October–November** (`9,069` in October 2024; `9,188` in November 2025). Across seasons, **Autumn (`80,529`, `26.26%`)** and **Summer (`78,894`, `25.72%`)** record the highest total volumes, and **Summer exhibits the highest conditional KSI rate (`26.27%`, Fatal `1.53%`)**, coinciding with peak fair-weather motorcycling and cycling activity.

### 3.2 Daily Volume & Weekday vs. Weekend Divergence (`03_daily_accident_volume_distribution.png`)
- Single-day extremes span from **`102` collisions on Christmas Day (`2024-12-25`)** to **`428` collisions on Friday `2023-12-01`**.
- **Friday** carries the heaviest daily collision volume (**`322.90` collisions/day**, `50,373` total), building progressively from Monday (`271.64`/day) through Thursday (`298.44`/day).
- **Sunday** records the lowest daily collision volume (**`218.37` collisions/day**, `34,284` total), yet **Sunday (`27.90%` KSI, `1.88%` Fatal)** and **Saturday (`27.25%` KSI, `1.72%` Fatal)** exhibit markedly higher severity shares than weekdays (`24.16%` KSI, `1.35%` Fatal).

### 3.3 Diurnal Rhythm & The Inverse Volume-Severity Curve (`04_weekday_and_hourly_heatmap.png`, `05_hourly_weekend_vs_weekday_and_ksi.png`)
- **Bimodal Weekday Commuter Peaks vs. Weekend Midday Plateau:** On weekdays, collisions surge sharply at **`08:00–08:59`** (`23.10` crashes/weekday vs. `5.84`/weekend day) and reach the overall diurnal maximum at **`15:00–17:59`**, peaking at **`17:00–17:59`** (`26,877` total collisions, `8.76%` of all crashes; `27.51` crashes/weekday). On Saturdays and Sundays, the morning rush peak disappears and is replaced by a broad midday recreational plateau (`12:00–17:59`, ~`16.3–17.6` crashes/hour).
- **Weekend Overnight Surge & Inverse KSI Curve:** Between `00:00` and `03:59`, weekend hourly crash rates are **`2.3×` to `2.8×`** weekday rates (e.g., `7.46` vs. `3.25` at `00:00`; `5.50` vs. `2.04` at `01:00`). Moreover, conditional severity moves inversely to daytime congestion: `08:00–08:59` has the **lowest KSI rate of the entire 24-hour cycle (`19.96%` KSI, `0.80%` Fatal)**, whereas **`Late Night / Early Morning (00:00–05:59)` reaches `31.01%` KSI and `3.17%` Fatal** (peaking at `32.50%` KSI during `02:00–02:59` and `3.77%` Fatal during `04:00–04:59`).

---

## 4. Environmental, Roadway, Speed Limit & Junction Analysis

### 4.1 Weather, Road Surface & Ambient Lighting (`07_weather_and_road_surface_severity.png`, `08_lighting_conditions_severity.png`)
- **Weather & Surface Exposure vs. Conditional Severity:** Most injury crashes occur during `Fine no high winds` (`79.89%`, `245,035`) and on `Dry` surfaces (`71.82%`, `220,263`), reflecting when most travel takes place. However, conditional KSI and Fatal shares elevate noticeably under **`Fine + high winds` (`30.61%` KSI, `2.44%` Fatal)**, **`Fog or mist` (`28.63%` KSI, `2.26%` Fatal)**, **`Raining + high winds` (`27.55%` KSI, `2.51%` Fatal)**, and **`Flood (>3cm Deep)` road surfaces (`29.31%` KSI, `3.26%` Fatal)**. Conversely, `Frost or ice` (`24.14%` KSI, `1.18%` Fatal) shows slightly lower conditional KSI than dry roads—an observational pattern widely attributed in traffic safety literature to cautious low-speed driving during icy conditions alongside higher minor-skid frequency.
- **Unlit Darkness Risk Escalation:** `Daylight` accounts for `71.27%` of collisions (`24.00%` KSI, `1.22%` Fatal), and street-lit darkness (`Darkness - lights lit`, `20.85%`) rises modestly to `25.84%` KSI (`1.44%` Fatal). By contrast, **`Darkness - no lighting` (`17,005` collisions, `5.54%`) records `35.11%` KSI and `4.53%` Fatal**—nearly **`3.7×` the fatal share of daylight crashes**.
- **Self-Reporting Effect in `Unknown / Unrecorded` Categories:** Collisions with `Unknown / Unrecorded` weather (`11.44%` KSI), road surface (`7.92%` KSI), or junction control (`9.12%` KSI) exhibit unusually low KSI shares because self-reported collisions (submitted via public form without on-scene police attendance) disproportionately omit environmental details and overwhelmingly involve slight injuries.

### 4.2 Road Type, Speed Limit & Junction Geometry (`09_road_type_and_speed_limit_risk.png`, `10_junction_detail_and_control_analysis.png`)
- **Road Type & Functional Class:** `Single carriageway` roads dominate volume (`72.86%`, `223,453`) and carry the highest road-type KSI share (`26.76%`), whereas `Dual carriageway` roads (`14.57%`) carry the highest road-type fatal share (`1.98%`). `Roundabouts` (`6.18%`, `18,946`) and `One way streets` (`2.24%`) display substantially lower severity (`17.92%` and `18.90%` KSI; `0.58%` and `0.34%` Fatal), consistent with lower impact speeds and elimination of head-on conflict angles.
- **The 60 mph Rural Single-Carriageway Peak:** Half of all collisions occur in `30 mph` zones (`50.25%`, `154,110`, KSI `23.50%`, Fatal `0.85%`), while `20 mph` zones (`18.54%`, `56,868`) exhibit the lowest severity of any speed limit (**`20.63%` KSI, `0.52%` Fatal**). Severity rises across `40 mph` (`26.65%` KSI) and `50 mph` (`28.68%` KSI) and **peaks sharply at `60 mph` (`35.02%` KSI, `3.75%` Fatal)**—exceeding `70 mph` motorways and grade-separated dual carriageways (`25.12%` KSI, `3.31%` Fatal), which benefit from median barriers and absence of opposing traffic or vulnerable road users.
- **Junction Detail & Structural Junction Control:** Open-road segments (`Not at Junction (Within 20m)` / `Not Applicable (Non-Junction)`, `47.18%`, `144,706` crashes) generate **`26.93%` KSI and `2.07%` Fatal (`3,001` of all `4,477` fatal crashes = `67.0%`)**, compared to `24.26%` KSI and `0.96%` Fatal at junctions. Within junctions, `Give way or uncontrolled` sites (`117,758`, `25.07%` KSI, `1.03%` Fatal) show higher severity than `Auto traffic signal` junctions (`30,698`, `21.28%` KSI, `0.71%` Fatal).

---

## 5. Vehicle Patterns & Multivariate Pre-Outcome Relationships

### 5.1 Vehicle Vulnerability & Mass Disparity (`11_vehicle_type_frequency_and_severity.png`, `12_number_of_vehicles_and_vehicle_age.png`)
- **Vulnerable Two-Wheelers vs. Heavy Goods Mass:** `Car / Taxi` is the primary category in `52.77%` (`161,863`) of crashes (`22.15%` KSI, `1.30%` Fatal). **`Motorcycle / Powered Two-Wheeler` collisions (`16.60%`, `50,907`) exhibit the highest KSI rate among major vehicle categories at `34.36%` (`2.03%` Fatal)**, while **`Heavy Goods Vehicles (HGVs)` (`3.83%`, `11,743`) exhibit the highest conditional fatality rate at `4.82%` (`3.30×` national average)**. `Pedal Cycle` crashes (`14.44%`, `44,277`) show `26.03%` KSI (`0.50%` Fatal), with single-bicycle reported crashes reaching `42.77%` KSI due to under-reporting of minor solo bicycle falls.
- **U-Shaped Vehicle Count Severity & Fleet Age:** Two-vehicle collisions (`61.46%`) have the lowest severity (`21.19%` KSI, `0.97%` Fatal), whereas **single-vehicle collisions (`29.87%`, `91,615` — encompassing vehicle-pedestrian impacts and high-speed run-off-road crashes)** jump to **`32.37%` KSI (`2.18%` Fatal)**, and **`5+ Vehicle` pileups (`1,741`)** reach **`32.51%` KSI and `4.08%` Fatal**. Collisions involving `21+ Years` older/vintage vehicles (`12,629`) also exhibit elevated severity (`33.44%` KSI, `2.98%` Fatal).

### 5.2 Multi-Factor Pre-Outcome Interaction (`13_multivariate_severity_risk_matrix.png`)
Cross-tabulating **Speed Zone × Ambient Lighting × Urban/Rural Setting** (`outputs/tables/eda_preoutcome_severity_relationships.csv`) demonstrates strong compounding of pre-outcome risk contexts:
- Lowest risk cell: **Urban `20 mph` in `Daylight`** (`n = 38,087`) → **`19.6%` KSI, `0.41%` Fatal**.
- Highest risk cells: **Rural `40–50 mph` in `Darkness - no lighting`** (`n = 3,090` → **`36.8%` KSI, `4.37%` Fatal**) and **Rural `60–70 mph` in `Darkness - no lighting`** (`n = 10,940` → **`36.0%` KSI, `5.21%` Fatal** — a **`12.7×` higher conditional fatality share** than urban 20 mph daylight collisions).

---

## 6. Geographical Distribution & Spatial Concentration (`14_geographical_density_and_severity_map.png`, `15_top_local_authorities_and_police_forces.png`)

- **Police Force & District Concentration:** **Metropolitan Police** records **`64,266` collisions (`20.95%` of Great Britain)** but the lowest fatal proportion (`0.47%` Fatal, `16.95%` KSI), followed by **West Midlands (`14,048`)**, **Police Scotland (`12,503`, `43.77%` KSI, `3.41%` Fatal)**, **West Yorkshire (`12,202`)**, and **Kent (`10,657`)**. At the district level (`353` districts), **Birmingham (`6,802`)**, **Leeds (`4,322`)**, **Westminster (`3,469`)**, **North Yorkshire (`3,331`, `98` Fatal)**, and **Bradford (`3,042`)** lead total volume.
- **Urban Density Hotspots vs. Dispersed Rural Fatalities:** Fine-grid (`0.05° × 0.05°`) spatial aggregation (`outputs/tables/eda_geographical_grid_hotspots.csv`) confirms that the top 22 highest-density collision grid cells all lie within Greater London (led by **Westminster** at `3,324` and **Southwark** at `3,106`), followed by central **Birmingham** (`1,078`), **Nottingham** (`1,023`), **Bristol** (`998`), and **Leeds** (`953`). Conversely, mapping all `4,477` fatal collisions reveals wide geographic dispersion along rural A-road and trunk corridors outside metropolitan cores, motivating dedicated spatial clustering (K-Means & DBSCAN) in Phase 6.

---

## 7. Analytical Limitations Identified in Phase 4

1. **Police-Reported Injury Scope (Under-Reporting & Reporting Bias):** STATS19 includes only personal-injury collisions reported to police on public roads. Property-damage-only (PDO) collisions are excluded, and non-fatal slight collisions (especially solo pedal-cycle falls or minor urban shunts) experience known under-reporting, which can inflate conditional KSI percentages in categories where minor crashes go unreported (e.g., solo pedal cycles or remote jurisdictions).
2. **Absence of Traffic Exposure Denominators (VKT / AADT):** High collision counts in fine weather (`79.9%`), daylight (`71.3%`), 30 mph zones (`50.2%`), and Greater London (`21.0%`) reflect underlying traffic and population volume rather than elevated per-kilometre crash probability.
3. **Observational Confounding (Non-Causality):** Pre-outcome variables co-vary strongly (e.g., `60 mph` speed limits, `Single carriageway` geometry, `Rural` setting, and `Darkness - no lighting` frequently co-occur). Formal hypothesis testing (Phase 5) and multivariable predictive modeling (Phase 7) are required to quantify statistical significance and multivariable predictive contribution without claiming causal intervention effects.
4. **Self-Reported Missingness Correlation:** Records reported via public self-completion forms omit environmental/junction details far more often than officer-attended crashes and have much lower KSI rates (`~8%–15%`), meaning `"Unknown / Unrecorded"` levels carry administrative reporting signal that must be interpreted carefully in Phase 7 modeling.
