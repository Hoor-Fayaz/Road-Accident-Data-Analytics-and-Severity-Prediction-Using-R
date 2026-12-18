# Phase 6: Geographical and Hotspot Analysis Report (Methodologically Verified)
## Road Accident Data Analytics, Statistical Risk Assessment and Predictive Modeling System

**Dataset:** Cleaned UK Department for Transport (DfT) STATS19 Open Data (`data/processed/cleaned_accidents.rds`, $N = 306,710$ police-reported personal-injury collisions in Great Britain, 2023–2025).  
**Projected Coordinate Reference System:** **British National Grid (`EPSG:27700`, OSGB36 Transverse Mercator conformal projection, planar meters)** used exclusively for all distance, uniform metric hexagonal tessellation, spatial weight, autocorrelation, and clustering calculations. *(Cartographic note: `EPSG:27700` is a **conformal** projection—not strictly equal-area—whose area scale-factor variation across Great Britain is `< 0.1%`, making uniform metric hexagons practically consistent in cell size without mischaracterizing the CRS as equal-area.)*  
**Reproducible Script:** `R/geographical_analysis.R`  
**Generated Artifacts:** 9 spatial tables (`outputs/tables/geo_*.csv`), 5 publication-quality figures (`outputs/figures/21_*.png` – `25_*.png`), 1 interactive Leaflet map (`outputs/figures/phase6_interactive_hotspot_map.html`), and 1 cached spatial bundle (`outputs/spatial/phase6_spatial_results.rds`).

> **Core Methodological Principle (No Exposure Denominators):**  
> STATS19 records police-reported personal-injury collisions without traffic volume (AADT), vehicle-kilometres travelled (VKT), resident/daytime population, or road-network length denominators. Accordingly, this report deliberately **excludes Empirical-Bayes rate smoothing and `EBImoran.mc`**, conducts permutation-based spatial autocorrelation strictly on **recorded collision counts**, and never labels high-count spatial units as *"the most dangerous"* areas. High-count areas represent **recorded collision concentrations**; severity proportions represent **conditional severity among recorded collisions** only.

---

## 1. Coordinate Completeness, Missingness & Cross-CRS Audit (`geo_coordinate_crs_audit.csv`)

- **Valid Geocoded Records:** **`306,696` of `306,710` (`99.9954%`)** carry valid WGS84 (`longitude`, `latitude`) and Ordnance Survey National Grid (`location_easting_osgr` $\in [70,537\text{ m}, 655,160\text{ m}]$; `location_northing_osgr` $\in [10,210\text{ m}, 1,162,591\text{ m}]$) coordinates inside Great Britain's bounds.
- **Cross-CRS Verification (`EPSG:4326` → `EPSG:27700` vs. Official OSGR):** Projecting all `306,696` WGS84 coordinates to `EPSG:27700` via `sf::st_transform()` matches the official OSGR meter columns to **sub-meter integer-rounding precision**: Median discrepancy $= \mathbf{0.244\text{ m}}$, 99th percentile $= \mathbf{0.603\text{ m}}$, Maximum $= \mathbf{0.656\text{ m}}$ across all `306,696` points.
- **Missing Coordinates (`14` rows, `0.0046%`):** Retained without fabricating coordinates (`South Wales [5]`, `North Yorkshire [4]`, `North Wales [2]`, `Derbyshire [1]`, `Merseyside [1]`, `Thames Valley [1]`). Excluded strictly from coordinate-dependent point/hexagon layers (`N = 306,696`) and retained in full across all `353` Local Authority District administrative summaries (`N = 306,710`).

---

## 2. Complete Great Britain Study-Area Lattice, Global Moran's $I$ & MAUP Sensitivity (`geo_global_morans_i_sensitivity.csv`, Figure 22)

### 2.1 Study-Area Lattice Definition & Why Zero-Count Land Cells Matter
A complete Great Britain land study-area lattice was constructed in `EPSG:27700` by retaining every uniform metric hexagon intersecting the `1:50m` Natural Earth Great Britain land polygon (`England`, `Scotland`, `Wales`; `226,390.7 km²`, cleanly excluding Northern Ireland and open sea) **or** containing $\ge 1$ geocoded Great Britain collision (ensuring `100.00%` of all `306,696` geocoded collisions AND all zero-collision land hexagons are retained):
- **`5 km` Complete GB Lattice:** **`11,388`** eligible hexagons (`8,088` active + **`3,300` zero-collision land cells**; only `1` contiguity isolate).
- **`10 km` Complete GB Lattice (Primary):** **`3,040`** eligible hexagons (`2,539` active + **`501` zero-collision land cells**; only `1` contiguity isolate).
- **`20 km` Complete GB Lattice:** **`857`** eligible hexagons (`770` active + **`87` zero-collision land cells**; only `1` contiguity isolate).

**Consequences of Excluding Zero-Count Land Cells (Verified Directly via Active-Only Sensitivity):** Excluding the `501` zero-collision `10 km` land hexagons left-truncates the spatial count distribution at `1`, punches artificial topological holes into the Scottish Highlands and islands (increasing Queen Contiguity isolates from `1` to `12` at `10 km` and from `1` to `70` at `5 km`), depresses log-count Global Moran's $I$ (`0.7846` → `0.7200`), and severely under-identifies sparse Low–Low rural zones in LISA (`525` → `148` hexagons).

### 2.2 Permutation Global Moran's $I$ Results (`spdep::moran.mc`, `nsim = 999`)

| Hex Resolution & Lattice Scope | Total Cells (Zero Cells) | Spatial Weights | Isolates | Global $I$: $\log_{10}(1 + \text{Total})$ | Global $I$: Raw Total Count | Global $I$: $\log_{10}(1 + \text{KSI})$ | Perm. $p$ (`nsim=999`) |
|---|---:|---|---:|---:|---:|---:|---:|
| `5 km` (Complete GB Lattice) | `11,388` (`3,300`) | Queen Contiguity | 1 | **`0.7505`** ($z=134.6$) | `0.7606` | `0.6746` | `0.001` |
| `5 km` (Complete GB Lattice) | `11,388` (`3,300`) | $k$-NN ($k = 6$) | 0 | **`0.7470`** ($z=139.1$) | `0.7599` | `0.6711` | `0.001` |
| `5 km` (Complete GB Lattice) | `11,388` (`3,300`) | $k$-NN ($k = 8$) | 0 | **`0.7245`** ($z=158.0$) | `0.7186` | `0.6463` | `0.001` |
| **`10 km` (Complete GB - Primary)** | **`3,040` (`501`)** | **Queen Contiguity** | **1** | **`0.7846`** ($z=71.3$) | **`0.6559`** | **`0.7381`** | **`0.001`** |
| **`10 km` (Complete GB - Primary)** | **`3,040` (`501`)** | **$k$-NN ($k = 6$)** | **0** | **`0.7804`** ($z=75.5$) | **`0.6553`** | **`0.7341`** | **`0.001`** |
| **`10 km` (Complete GB - Primary)** | **`3,040` (`501`)** | **$k$-NN ($k = 8$)** | **0** | **`0.7650`** ($z=86.6$) | **`0.5816`** | **`0.7172`** | **`0.001`** |
| `20 km` (Complete GB Lattice) | `857` (`87`) | Queen Contiguity | 1 | **`0.7734`** ($z=36.4$) | `0.4762` | `0.7530` | `0.001` |
| `20 km` (Complete GB Lattice) | `857` (`87`) | $k$-NN ($k = 6$) | 0 | **`0.7672`** ($z=39.8$) | `0.4758` | `0.7468` | `0.001` |
| `20 km` (Complete GB Lattice) | `857` (`87`) | $k$-NN ($k = 8$) | 0 | **`0.7592`** ($z=46.0$) | `0.4043` | `0.7367` | `0.001` |
| *`10 km` (Active-Only Sensitivity)* | *`2,539` (`0`)* | *Queen Contiguity* | *12* | *`0.7200` ($z=56.3$)* | *`0.6515`* | *`0.6517`* | *`0.001`* |

- **Robustness Across Scales & Weights:** Across all 36 lattice $\times$ weight $\times$ count combinations, recorded collision counts exhibit strong positive spatial clustering (all permutation $p = 0.001$, rank `1000 / 1000`). On the primary `10 km` complete lattice, Queen Contiguity ($I = 0.7846$, `1` offshore isolate) and `k = 6` NN ($I = 0.7804$, `0` isolates) agree within `0.004`. Raw-count $I$ still drops at `20 km` (`0.761` → `0.656` → `0.476`) because extreme central London counts dominate linear variance.

---

## 3. Local Spatial Autocorrelation (LISA) with BH-FDR Correction (`geo_lisa_cluster_summary.csv`, Figure 21)

Conditional permutation Local Moran's $I_i$ (`spdep::localmoran_perm`, `nsim = 4,999`, two-sided) was evaluated across all **`3,040` eligible `10 km` hexagons** and adjusted via **Benjamini–Hochberg FDR ($\alpha_{\text{FDR}} = 0.05$)**:

| LISA Specification (`10 km` BNG Grid) | Units Tested | Total Sig. Units (BH-FDR $< 0.05$) | High-High Units (GB Crash Share) | Low-Low Units (GB Crash Share) | Outliers (HL + LH) | Unadj. $p < 0.05$ | Bonf. $p < 0.05$ |
|---|---:|---:|---:|---:|---:|---:|---:|
| **`log10(1 + Total)` \| Complete GB (Queen)** | **`3,040`** | **`902`** (`29.67%`) | **`374`** (`12.30%` of GB land; **`63.78%`** crashes, `195,626`) | **`525`** (`17.27%`; `0.18%` crashes) | `3` (`1` HL + `2` LH) | `1,314` | `216` |
| **`log10(1 + KSI)` \| Complete GB (Queen)** | **`3,040`** | **`841`** (`27.66%`) | **`354`** (`11.64%` of GB land; **`62.39%`** crashes; `44,228` KSI) | **`482`** (`15.86%`; `0.15%` crashes) | `5` (`2` HL + `3` LH) | `1,228` | `187` |
| **`log10(1 + Total)` \| Complete GB ($k$-NN $k=6$)** | **`3,040`** | **`1,032`** (`33.95%`) | **`406`** (`13.36%`; **`65.22%`** crashes) | **`619`** (`20.36%`; `0.22%` crashes) | `7` (`1` HL + `6` LH) | `1,382` | `277` |
| *`log10(1 + Total)` \| Active-Only Sens. (Queen)* | *`2,539`* | *`375`* (`14.77%`) | *`225`* (`8.86%`; `54.02%` crashes) | *`148`* (`5.83%`; `0.20%` crashes) | *`2`* (`0` HL + `2` LH) | *`829`* | *`100`* |

- **Substantive Interpretation:** On the complete `3,040`-hexagon lattice, **`374` High–High `10 km` hexagons (`12.30%` of Great Britain's land lattice)**—covering Greater London, the West Midlands, Greater Manchester/Merseyside, West/South Yorkshire, Tyne & Wear, Bristol, and Central Scotland—concentrate **`63.78%` (`195,626`) of all recorded collisions** while exhibiting a *lower* conditional KSI share (`22.92%`) than non-significant rural/transitional hexagons (`28.51%`). Meanwhile, **`525` Low–Low hexagons (`17.27%` of GB land)** cleanly map the sparsely trafficked Scottish Highlands, Hebrides, Orkney, Shetland, and uplands (`0.18%` of collisions).

---

## 4. Projected Point Clustering: $k$-Distance Justification, $3 \times 3$ DBSCAN Sensitivity & K-Means Comparison (`geo_knn_distance_quantiles.csv`, `geo_dbscan_sensitivity_grid.csv`, Figures 23–24)

### 4.1 Empirical Justification from `EPSG:27700` $k$-Distance Distributions
- **Urban vs. Rural Density Chasm (`k = 25`):** Urban collisions ($n = 204,764$) have a 25th-percentile spacing of **`309.1 m`** and median of **`519.4 m`** (85th pct $= 1,005.9\text{ m}$). Rural collisions ($n = 101,927$) have a 25th-percentile spacing of **`1,282.1 m`** and median of **`2,131.6 m`**—**`4.1×` sparser than urban streets**.
- **KSI Collisions ($n = 76,668$):** Median `k = 15` spacing is **`1,509.4 m`** (10th pct $= 538.2\text{ m}$).
- This justifies probing $\varepsilon \in \{250\text{ m}, 500\text{ m}, 1,000\text{ m}\} \times \text{minPts} \in \{15, 25, 50\}$.

### 4.2 $3 \times 3$ Projected DBSCAN Sensitivity Matrix (All Geocoded Collisions, $N = 306,696$)

| Search Radius $\varepsilon$ (`EPSG:27700`) | `minPts` | Clusters Detected | Clustered Share (%) | Noise Share (%) | Largest Single Cluster (% of GB) | Urban Share Inside Clusters (%) | Rural Crashes Clustered (%) | Clustered vs. Noise KSI (%) |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `250 m` | `15` | 1,496 | 31.00% | 69.00% | `33,192` (`10.82%`) | 94.56% | 5.08% | `19.14%` vs. `27.63%` |
| **`250 m`** | **`25`** | **609** | **18.84%** | **81.16%** | **`18,372` (`5.99%`)** | **97.11%** | **1.64%** | **`18.14%` vs. `26.59%`** |
| `250 m` | `50` | 155 | 7.03% | 92.97% | `1,906` (`0.62%`) | 98.98% | 0.22% | `17.73%` vs. `25.55%` |
| `500 m` | `15` | 1,453 | 58.74% | 41.26% | `60,695` (`19.79%`) | 90.84% | 16.19% | `21.15%` vs. `30.47%` |
| `500 m` | `25` | 794 | 44.79% | 55.21% | `55,300` (`18.03%`) | 94.90% | 6.87% | `20.26%` vs. `28.84%` |
| `500 m` | `50` | 242 | 26.44% | 73.56% | `40,598` (`13.24%`) | 98.28% | 1.37% | `18.89%` vs. `27.19%` |
| `1,000 m` | `15` | 987 | 79.71% | 20.29% | **`80,637` (`26.29%`)** | 81.89% | 43.43% | `22.78%` vs. `33.71%` |
| `1,000 m` | `25` | 631 | 71.86% | 28.14% | **`71,010` (`23.15%`)** | 86.99% | 28.14% | `22.12%` vs. `32.35%` |
| `1,000 m` | `50` | 343 | 57.01% | 42.99% | **`65,638` (`21.40%`)** | 92.90% | 12.19% | `21.16%` vs. `30.09%` |

- **Parameter Dependence & Percolation:** Clusters are strongly parameter-dependent and not definitive. At `eps = 1,000 m`, London percolates into one giant super-cluster (`21.4%–26.3%` of GB), while at `250 m / 25`, `97.1%` of clustered crashes are urban and `98.4%` of rural crashes remain unclustered "noise" (carrying higher conditional KSI `26.59%` vs. `18.14%` inside clusters). Projected K-Means ($K = 12$, `geo_kmeans_vs_dbscan_comparison.csv`) instead partitions Great Britain into 12 Voronoi macro-catchments without rejecting rural noise.

---

## 5. Spatial Concentration (Lorenz/Gini Denominator Audit) & `353`-District Severity Composition (`geo_spatial_concentration_gini.csv`, `geo_district_severity_composition.csv`, Figures 24–25)

### 5.1 Gini Formula, Spatial Extent & Treatment of Zero-Count Units
Gini concentration indices are computed from ascending sorted spatial unit counts $x_{(1)} \le x_{(2)} \le \dots \le x_{(n)}$ via:
$$G = \frac{2 \sum_{i=1}^{n} i \, x_{(i)}}{n \sum_{i=1}^{n} x_{(i)}} - \frac{n + 1}{n}$$
Including $z$ zero-count spatial units in the denominator ($N_{\text{complete}} = N_{\text{active}} + z$) shifts the Lorenz curve right along the horizontal axis and mathematically raises $G$ according to $G_{\text{complete}} = \frac{N_{\text{active}}}{N_{\text{complete}}} G_{\text{active}} + \frac{z}{N_{\text{complete}}}$. Both specifications are reported transparently:

| Spatial Unit & Zero-Count Treatment | Eligible Units ($n$) | Zero-Count Units ($z$) | Collision Subset | Gini Coefficient | Top 5% Units Share | Top 10% Units Share | Top 20% Units Share |
|---|---:|---:|---|---:|---:|---:|---:|
| **`10 km` Complete GB Lattice (Zeros INCLUDED)** | **`3,040`** | `501` | **All Recorded** (`306,696`) | **`0.8087`** | `55.29%` | `69.79%` | `83.69%` |
| `10 km` Complete GB Lattice (Zeros INCLUDED) | `3,040` | `646` | **Slight** (`230,028`) | **`0.8271`** | **`57.80%`** | `72.15%` | `85.61%` |
| `10 km` Complete GB Lattice (Zeros INCLUDED) | `3,040` | `653` | **Serious** (`72,191`) | **`0.7717`** | `49.43%` | `64.72%` | `79.83%` |
| `10 km` Complete GB Lattice (Zeros INCLUDED) | `3,040` | `1,548` | **Fatal** (`4,477`) | **`0.7289`** | **`35.14%`** | `51.73%` | `73.60%` |
| *`10 km` Active-Only Sensitivity (Zeros EXCLUDED)* | *`2,539`* | *`0`* | *All Recorded (`306,696`)* | *`0.7709`* | *`51.64%`* | *`65.93%`* | *`80.18%`* |
| *`10 km` Active-Only Sensitivity* | *`2,539`* | *`145`* | *Slight (`230,028`)* | *`0.7930`* | *`54.22%`* | *`68.36%`* | *`82.25%`* |
| *`10 km` Active-Only Sensitivity* | *`2,539`* | *`152`* | *Serious (`72,191`)* | *`0.7266`* | *`45.69%`* | *`60.65%`* | *`75.94%`* |
| *`10 km` Active-Only Sensitivity* | *`2,539`* | *`1,047`* | *Fatal (`4,477`)* | *`0.6754`* | *`31.67%`* | *`47.11%`* | *`67.25%`* |
| **`353` Canonical ONS Districts (All Included)** | **`353`** | `0` | All Recorded (`306,710`) | **`0.4006`** | `18.25%` | `30.00%` | `47.45%` |
| `353` Canonical ONS Districts | `353` | `0` | Slight (`230,037`) | `0.4279` | `19.37%` | `31.96%` | `49.76%` |
| `353` Canonical ONS Districts | `353` | `0` | Serious (`72,196`) | `0.3578` | `16.88%` | `26.81%` | `43.28%` |
| `353` Canonical ONS Districts | `353` | `5` | Fatal (`4,477`) | `0.3995` | `19.66%` | `30.22%` | `45.86%` |

- **Invariant Concentration-vs.-Dispersion Finding:** Under both the complete `3,040`-hexagon GB lattice (`Slight G = 0.8271` vs. `Fatal G = 0.7289`) and the active-only sensitivity check (`Slight G = 0.7930` vs. `Fatal G = 0.6754`), **Slight collisions concentrate far more tightly in urban cores than Fatal collisions**, with `1,548` of `3,040` `10 km` land hexagons (`50.9%` of Great Britain) recording zero fatal collisions over 2023–2025.
- **Volume vs. Conditional Severity Across `353` Districts (Figure 25):** High-volume urban districts (e.g., Birmingham `6,802` crashes, `19.98%` KSI; Westminster `3,469`, `21.30%` KSI, `0.32%` Fatal; Enfield `2,756`, `12.41%` KSI) exhibit below-average conditional KSI shares, whereas rural and Scottish authorities (e.g., Highland, Aberdeenshire, Powys, North Yorkshire) show higher conditional KSI shares due to high-speed rural roads and jurisdictional slight-reporting differences.

---

## 6. Spatial Limitations, Uncertainty & Immutability Verification

1. **Absence of Exposure Denominators:** Without traffic volume (AADT/VKT), population, or road-length denominators, collision counts measure concentration rather than per-kilometre road-safety risk.
2. **Projection Clarification:** `EPSG:27700` is a Transverse Mercator **conformal** projection (`< 0.1%` area distortion across GB), not strictly equal-area.
3. **Coordinate Uncertainty & Network Geometry:** Officer GPS / self-reported location uncertainty (~`10–100 m`) and planar Euclidean distances (`DBSCAN`, `k-NN`) cannot distinguish separated dual carriageways or river/rail barriers without highway network topology.
4. **Boundary & Coastline Effects:** Using the `1:50m` Natural Earth Great Britain land polygon cleanly eliminates artificial mainland holes (reducing `10 km` contiguity isolates from `12` to `1`), while slight coastal generalization is compensated by retaining any coastal hexagon containing $\ge 1$ collision.
5. **STATS19 Scope & Reporting Bias:** STATS19 includes only police-reported personal-injury collisions; slight-crash under-reporting and Police Scotland vs. England & Wales practices affect conditional severity comparisons.
6. **Dataset Checksums Verified Unchanged:** Raw (`MD5 = c76b8e8001631355369365a41d703994`) and cleaned (`MD5 = 9e523a3f08fee5d011894862e35a2893`) datasets remain `100%` unmodified.
