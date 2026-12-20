# Road Accident Data Analytics & Severity Prediction

[![R](https://img.shields.io/badge/R-4.4%2B-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/R%20Shiny-Interactive-75AADB?logo=rstudio&logoColor=white)](dashboard/)
[![Data](https://img.shields.io/badge/DfT-STATS19-0B5CAD)](https://www.data.gov.uk/dataset/cb7ae6f0-4be6-4935-9277-47e5ce24a11f/road-safety-data)
[![License](https://img.shields.io/badge/License-OGL%20v3.0-4CAF50)](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/)
[![Status](https://img.shields.io/badge/Status-Complete-success)](#-headline-results)

**A 100% R analytics platform** for 306,710 police-reported road collisions across Great Britain (2023–2025), combining exploratory analysis, statistical inference, spatial hotspot detection, machine learning, and live severity estimation.

<p>
  <a href="reports/final_analytical_report.html"><strong>Open the full analytical report</strong></a>
  &nbsp;•&nbsp;
  <a href="outputs/figures/phase6_interactive_hotspot_map.html"><strong>Explore the interactive hotspot map</strong></a>
  &nbsp;•&nbsp;
  <a href="#-launch-the-dashboard"><strong>Run the Shiny dashboard</strong></a>
</p>

---

## <span id="contents"></span>Contents

- [Project at a glance](#-project-at-a-glance)
- [Visual highlights](#-visual-highlights)
- [Headline results](#-headline-results)
- [Interactive dashboard](#-interactive-dashboard)
- [Quick start](#-quick-start)
- [Project map](#-project-map)
- [Methodology](#-methodology)
- [Data and provenance](#-data-and-provenance)
- [Validation](#-validation)

---

## 🔎 Project at a glance

| | |
|---|---|
| **Dataset** | UK DfT STATS19 Collision and Vehicle tables |
| **Coverage** | 2023–2025 · Great Britain |
| **Records** | 306,710 collisions · 79 cleaned columns |
| **Model split** | 205,185 training rows · 101,525 untouched 2025 rows |
| **Primary approach** | Leakage-controlled multiclass classification |
| **Tech stack** | R · tidyverse · XGBoost · ranger · sf · Shiny · Plotly |

```mermaid
flowchart LR
    A[Raw STATS19<br/>2023-2025] --> B[Clean & Harmonize]
    B --> C[EDA]
    B --> D[Statistics]
    B --> E[Spatial Analysis]
    C --> F[Analytical Outputs]
    D --> F
    E --> F
    B --> G[Leakage-Controlled ML]
    G --> H[2025 Holdout Evaluation]
    H --> I[Shiny Dashboard]
    F --> J[HTML Report]
```

> **What this project predicts:** collision severity (`Slight`, `Serious`, `Fatal`) **conditional on an already reported collision**. It does not estimate accident occurrence or exposure-adjusted road risk.

---

## 🖼️ Visual highlights

<details open>
<summary><strong>Model comparison on the untouched 2025 holdout</strong></summary>

<a href="outputs/figures/26_ml_model_comparison_2025.png">
  <img src="outputs/figures/26_ml_model_comparison_2025.png" alt="2025 machine learning model comparison" width="920">
</a>

</details>

<details>
<summary><strong>Confusion matrices</strong></summary>

<a href="outputs/figures/27_ml_confusion_matrices_2025.png">
  <img src="outputs/figures/27_ml_confusion_matrices_2025.png" alt="2025 model confusion matrices" width="920">
</a>

</details>

<details>
<summary><strong>Spatial hotspots</strong></summary>

<a href="outputs/figures/21_bng_hex_lisa_collision_clusters.png">
  <img src="outputs/figures/21_bng_hex_lisa_collision_clusters.png" alt="British National Grid LISA collision clusters" width="920">
</a>

</details>

<details>
<summary><strong>Explore all 31 generated figures</strong></summary>

Use the links below to jump to a complete [interactive hotspot map](outputs/figures/phase6_interactive_hotspot_map.html), [HTML analytical report](reports/final_analytical_report.html), or browse the numbered outputs:

- [01–10 · Temporal, environmental and road patterns](outputs/figures/)
- [11–15 · Vehicles and geography](outputs/figures/)
- [16–20 · Statistical analysis](outputs/figures/)
- [21–25 · Spatial econometrics](outputs/figures/)
- [26–31 · Predictive modeling](outputs/figures/)

</details>

---

## <span id="-headline-results"></span>📈 Headline results

Evaluated once on the untouched 2025 holdout (`n = 101,525`) with 2,000-stratified bootstrap 95% confidence intervals.

| Goal | Leading configuration | Result |
|---|---|---|
| Overall Macro-F1 | XGBoost, unweighted + OOF threshold | **0.432** `[0.427, 0.437]` |
| Fatal recall / balanced accuracy | XGBoost, weighted | **30.2%** fatal recall; balanced accuracy **0.473** |
| Fatal precision | XGBoost, inside-fold 6:4:1 downsampling | **13.0%** at 9.1% fatal recall |
| Probability estimation | XGBoost, unweighted | Log-loss **0.589** · Fatal PR-AUC **0.0722** |
| Ranking discrimination | XGBoost, unweighted | Macro ROC-AUC **0.712** |

<details>
<summary><strong>View the full model comparison</strong></summary>

| Model | Accuracy | Balanced accuracy | Macro-F1 |
|---|---:|---:|---:|
| Majority baseline | 0.738 | 0.333 | 0.283 |
| Multinomial logistic (weighted) | 0.655 | 0.449 | 0.397 |
| Decision tree (weighted) | 0.646 | 0.460 | 0.400 |
| Random forest (weighted) | 0.686 | 0.416 | 0.416 |
| XGBoost (weighted) | 0.657 | 0.473 | 0.420 |
| XGBoost (inside-fold downsampled) | 0.701 | 0.416 | 0.423 |
| **XGBoost (unweighted + OOF threshold)** | 0.678 | 0.443 | **0.432** |

</details>

---

## 🧭 Interactive dashboard

The Shiny app contains seven linked pages:

<details open>
<summary><strong>1 · Overview</strong></summary>

Dataset KPIs, severity mix, yearly and monthly trends, and executive findings.

</details>

<details>
<summary><strong>2 · Exploratory analysis</strong></summary>

Filter by year, month, urban/rural context, road type, weather, lighting and vehicle type.

</details>

<details>
<summary><strong>3 · Statistical analysis</strong></summary>

Cramér's V, Spearman correlations, proportion-difference confidence intervals and BH-FDR results.

</details>

<details>
<summary><strong>4 · Geographical hotspots</strong></summary>

Interactive Leaflet mapping, LISA clusters, DBSCAN hotspots and district-level summaries.

</details>

<details>
<summary><strong>5 · Machine learning</strong></summary>

Bootstrap model comparison, confusion matrices, SHAP/permutation importance and calibration curves.

</details>

<details>
<summary><strong>6 · Severity prediction</strong></summary>

Create a collision scenario from 21 pre-outcome features and compare original XGBoost probabilities with an explicitly separated triage classification.

</details>

<details>
<summary><strong>7 · Data & methodology</strong></summary>

Data dictionary, cleaning log, leakage audit, limitations and downloadable analytical summaries.

</details>

---

## 🚀 Quick start

### <span id="-launch-the-dashboard"></span>Launch the dashboard

<details open>
<summary><strong>R / RStudio</strong></summary>

```r
# Run once
source("requirements.R")

# Recommended
shiny::runApp("dashboard")

# Or use the project entry point
source("main.R")
launch_dashboard()
```

</details>

<details>
<summary><strong>Command line</strong></summary>

```bash
Rscript main.R --dashboard
Rscript main.R --report
Rscript main.R --check
Rscript tests/test_pipeline.R
```

</details>

<details>
<summary><strong>Windows PowerShell</strong></summary>

```powershell
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" main.R --dashboard
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" main.R --report
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" main.R --check
```

</details>

**Requirements:** R 4.4+ recommended (developed and verified with R 4.6.1). RStudio is optional but recommended.

<details>
<summary><strong>From a fresh clone</strong></summary>

```bash
git clone https://github.com/Hoor-Fayaz/Road-Accident-Data-Analytics-and-Severity-Prediction-Using-R.git
cd Road-Accident-Data-Analytics-and-Severity-Prediction-Using-R
Rscript -e 'source("requirements.R")'
Rscript main.R --dashboard
```

</details>

---

## 📁 Project map

<details open>
<summary><strong>Click to inspect the repository structure</strong></summary>

```text
.
├── R/                     # Import, cleaning, EDA, statistics, spatial and ML pipelines
├── dashboard/             # Modular 7-page Shiny application
├── data/
│   ├── raw/               # Immutable DfT source data and provenance manifest
│   ├── external/          # Official STATS19 data guide
│   └── processed/         # Cleaned CSV/RDS artifacts
├── models/                # Saved recipes and trained model bundles
├── outputs/
│   ├── tables/            # CSV analytical results
│   ├── figures/           # 31 PNG figures and interactive HTML map
│   └── spatial/           # Cached spatial analysis results
├── reports/               # R Markdown source, HTML report and phase reports
├── tests/test_pipeline.R  # End-to-end regression checks
├── main.R                 # Dashboard, report and integrity commands
└── requirements.R         # Package installation and verification
```

</details>

---

## 🧪 Methodology

- **Cleaning:** Harmonized collision and vehicle records, documented missingness, and blocked post-outcome features.
- **EDA:** Temporal, environmental, road-geometry and vehicle-type patterns.
- **Inference:** Benjamini–Hochberg FDR, Cramér's V, proportion-difference confidence intervals and Spearman correlations.
- **Spatial analysis:** EPSG:27700 British National Grid, Global Moran's I, LISA, Gini concentration and projected DBSCAN.
- **Machine learning:** 2023–2024 training, 5-fold cross-validation, untouched 2025 holdout and 2,000-replicate bootstrap intervals.
- **Interpretation:** Exact TreeSHAP where available, permutation importance and model calibration diagnostics.

<details>
<summary><strong>Methodological guardrails</strong></summary>

- Collision severity is conditional on a police-reported incident occurring.
- STATS19 has no traffic-volume or vehicle-kilometre denominator, so hotspot counts are not exposure-adjusted risk.
- Statistical associations, odds ratios and SHAP values do not establish causal effects.
- Holdout results are descriptive of the STATS19 2025 release, not a validated real-time safety intervention.

</details>

---

## 🗂️ Data and provenance

- **Source:** UK Department for Transport, STATS19 Collision and Vehicle tables for 2023–2025.
- **Guide:** Official 2025 Excel data guide in `data/external/`.
- **License:** Open Government Licence v3.0.
- **Raw source:** `data/raw/`
- **Provenance:** `data/raw/dataset_provenance_manifest.csv`

<details>
<summary><strong>Verified dataset checksums</strong></summary>

| Artifact | MD5 |
|---|---|
| Raw enriched collision data | `c76b8e8001631355369365a41d703994` |
| Cleaned accident data | `9e523a3f08fee5d011894862e35a2893` |

</details>

---

## ✅ Validation

Run the complete integration suite from the project root:

```bash
Rscript tests/test_pipeline.R
```

The suite checks repository structure, package availability, immutable checksums, model and spatial artifacts, Shiny modules, live prediction behavior and rendered report output.

---

## Licence

Source code in this repository is published for educational and analytical use. The underlying DfT/STATS19 data is licensed under the **Open Government Licence v3.0**.
