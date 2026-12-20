# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: dashboard/global.R
# Purpose: Efficient one-time loading of Phase 1-7 datasets, outputs & ML models
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(readr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(plotly)
  library(DT)
  library(sf)
  library(rnaturalearth)
  library(leaflet)
  library(scales)
  library(recipes)
  library(xgboost)
  library(Matrix)
})

# Resolve project root whether launched from repo root or dashboard/ directory
PROJECT_ROOT <- if (file.exists("data/processed/cleaned_accidents.rds")) {
  normalizePath(".", winslash = "/")
} else if (file.exists("../data/processed/cleaned_accidents.rds")) {
  normalizePath("..", winslash = "/")
} else {
  stop("Cannot locate project root containing data/processed/cleaned_accidents.rds")
}

p_path <- function(...) file.path(PROJECT_ROOT, ...)

# ------------------------------------------------------------------------------
# 1. Lightweight Cleaned Collision Slice for Interactive Overview & EDA
# ------------------------------------------------------------------------------
RAW_CLEAN_RDS <- readRDS(p_path("data/processed/cleaned_accidents.rds"))

ACCIDENTS_EDA <- RAW_CLEAN_RDS %>%
  select(
    year, month, month_name, day_of_week_ordered, hour,
    weekend_weekday, time_of_day, season,
    target_severity, target_ksi_binary,
    urban_rural_clean, road_type_clean, speed_limit_clean,
    weather_clean, light_conditions_clean, road_surface_clean,
    primary_vehicle_type_clean, number_of_vehicles,
    involves_motorcycle, involves_hgv, involves_pedal_cycle
  ) %>%
  mutate(
    target_severity = factor(as.character(target_severity), levels = c("Slight", "Serious", "Fatal")),
    year = as.integer(year),
    hour = as.integer(hour),
    speed_limit_clean = as.numeric(speed_limit_clean)
  )

rm(RAW_CLEAN_RDS)
gc(verbose = FALSE)

# ------------------------------------------------------------------------------
# 2. Precomputed Phase 2, 3, 4 & 5 Analytical Tables
# ------------------------------------------------------------------------------
TBL_CLEANING_SUMMARY <- read_csv(p_path("outputs/tables/data_cleaning_summary.csv"), show_col_types = FALSE)
TBL_MISSING_AFTER    <- read_csv(p_path("outputs/tables/missing_values_after_cleaning.csv"), show_col_types = FALSE)
TBL_DATA_DICT        <- read_csv(p_path("outputs/tables/phase2_data_dictionary.csv"), show_col_types = FALSE)
TBL_FEATURE_AUDIT    <- read_csv(p_path("outputs/tables/ml_feature_selection_audit.csv"), show_col_types = FALSE)

TBL_STAT_MASTER      <- read_csv(p_path("outputs/tables/stat_hypothesis_tests_master.csv"), show_col_types = FALSE)
TBL_STAT_CRAMERS     <- read_csv(p_path("outputs/tables/stat_cramers_v_ranking.csv"), show_col_types = FALSE)
TBL_STAT_DIFF_CI     <- read_csv(p_path("outputs/tables/stat_two_group_risk_differences_ci.csv"), show_col_types = FALSE)
TBL_STAT_SPEARMAN    <- read_csv(p_path("outputs/tables/stat_spearman_correlation_matrix.csv"), show_col_types = FALSE)
TBL_STAT_YEARLY      <- read_csv(p_path("outputs/tables/stat_yearly_temporal_comparability.csv"), show_col_types = FALSE)

# ------------------------------------------------------------------------------
# 3. Precomputed Phase 6 Spatial Bundle & Offline UK Vector Basemap (No API)
# ------------------------------------------------------------------------------
SPATIAL_BUNDLE <- readRDS(p_path("outputs/spatial/phase6_spatial_results.rds"))

BASEMAP_NEIGHBORS_SF <- rnaturalearth::ne_countries(
  scale = "medium",
  country = c("Ireland", "France", "Belgium", "Netherlands"),
  returnclass = "sf"
) %>% sf::st_transform(4326)

BASEMAP_UK_SF <- rnaturalearth::ne_countries(
  scale = "medium",
  country = "United Kingdom",
  returnclass = "sf"
) %>% sf::st_transform(4326)

UK_REF_CITIES <- tibble::tribble(
  ~city,        ~lng,   ~lat,
  "London",     -0.1276, 51.5072,
  "Birmingham", -1.8904, 52.4862,
  "Manchester", -2.2426, 53.4808,
  "Leeds",      -1.5491, 53.8008,
  "Glasgow",    -4.2518, 55.8642,
  "Edinburgh",  -3.1883, 55.9533,
  "Liverpool",  -2.9916, 53.4084,
  "Bristol",    -2.5879, 51.4545,
  "Sheffield",  -1.4701, 53.3811,
  "Newcastle",  -1.6178, 54.9783,
  "Cardiff",    -3.1791, 51.4816,
  "Aberdeen",   -2.0943, 57.1497
)

# ------------------------------------------------------------------------------
# 4. Precomputed Phase 7 ML Bundle & Live XGBoost Unweighted Model
# ------------------------------------------------------------------------------
ML_BUNDLE   <- readRDS(p_path("models/phase7_dashboard_bundle.rds"))
REC_BUNDLE  <- readRDS(p_path("models/ml_recipe_preproc.rds"))
XGB_BUNDLE  <- readRDS(p_path("models/model_xgboost.rds"))

XGB_MODEL_UNWEIGHTED <- xgboost::xgb.load.raw(XGB_BUNDLE$unweighted_raw)
XGB_FEAT_NAMES       <- XGB_BUNDLE$xgb_feat_names
REC_XGB              <- REC_BUNDLE$xgb
OOF_MULTS            <- XGB_BUNDLE$oof_multipliers
CLASSES              <- c("Slight", "Serious", "Fatal")

# Color palette (consistent across all modules)
SEV_COLORS <- c(
  "Slight"  = "#2563EB",
  "Serious" = "#F59E0B",
  "Fatal"   = "#EF4444"
)

LISA_COLORS <- c(
  "High-High (Concentration Core)"      = "#EF4444",
  "Low-Low (Sparse Rural Zone)"         = "#3B82F6",
  "High-Low (Isolated Local Peak)"      = "#F59E0B",
  "Low-High (Low-Count Adjoining Peak)" = "#06B6D4",
  "Not Significant (BH-FDR >= 0.05)"    = "#CBD5E1"
)

# ------------------------------------------------------------------------------
# UI & Plotly Theme Helpers (Consistent Modern Design System)
# ------------------------------------------------------------------------------
UI_FONT <- "'Plus Jakarta Sans', 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif"

# Reusable modern KPI stat card
kpi_card <- function(label, value, subtitle = NULL, badge = NULL,
                     icon_name = "chart-line", accent = "indigo", pct = NULL) {
  div(
    class = paste0("kpi-card kpi-", accent),
    div(
      class = "kpi-card-top",
      div(class = "kpi-icon-wrap", icon(icon_name)),
      if (!is.null(badge)) span(class = "kpi-badge", badge)
    ),
    div(class = "kpi-value", value),
    div(class = "kpi-label", label),
    if (!is.null(subtitle)) div(class = "kpi-subtitle", subtitle),
    if (!is.null(pct)) {
      div(
        class = "kpi-progress-track",
        div(class = "kpi-progress-fill", style = sprintf("width: %.1f%%;", min(100, max(1.5, pct))))
      )
    }
  )
}

# Reusable clean Plotly styling & toolbar config
style_plotly <- function(p, margin = NULL, legend = NULL, ...) {
  args <- list(
    p,
    font = list(family = UI_FONT, color = "#334155", size = 12),
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor  = "rgba(0,0,0,0)",
    hoverlabel = list(
      bgcolor = "#0F172A",
      bordercolor = "#1E293B",
      font = list(family = UI_FONT, color = "#F8FAFC", size = 12)
    ),
    ...
  )
  if (!is.null(margin)) args$margin <- margin
  if (!is.null(legend)) args$legend <- legend
  do.call(plotly::layout, args) %>%
    plotly::config(
      displaylogo = FALSE,
      modeBarButtonsToRemove = c(
        "select2d", "lasso2d", "zoomIn2d", "zoomOut2d",
        "autoScale2d", "hoverClosestCartesian", "hoverCompareCartesian",
        "toggleSpikelines"
      )
    )
}

# Live pre-outcome severity prediction helper (Zero retraining, strict pre-outcome inputs)
predict_collision_severity <- function(input_row_df) {
  baked <- recipes::bake(REC_XGB, new_data = input_row_df)
  missing_cols <- setdiff(XGB_FEAT_NAMES, names(baked))
  if (length(missing_cols) > 0L) {
    for (mc in missing_cols) baked[[mc]] <- 0
  }
  X_mat <- Matrix::Matrix(as.matrix(baked[, XGB_FEAT_NAMES, drop = FALSE]), sparse = TRUE)
  dmat  <- xgboost::xgb.DMatrix(data = X_mat)
  probs <- as.numeric(predict(XGB_MODEL_UNWEIGHTED, newdata = dmat))
  names(probs) <- CLASSES

  # Decision-rule adjustment strictly for hard-class triage (NOT calibrated probabilities)
  adj_scores <- c(
    Slight  = probs["Slight"]  * 1.0,
    Serious = probs["Serious"] * OOF_MULTS$a_serious,
    Fatal   = probs["Fatal"]   * OOF_MULTS$a_fatal
  )
  triage_class <- CLASSES[which.max(adj_scores)]
  default_class <- CLASSES[which.max(probs)]

  list(
    probs = probs,
    default_class = default_class,
    triage_class = triage_class,
    multipliers = c(Slight = 1.0, Serious = OOF_MULTS$a_serious, Fatal = OOF_MULTS$a_fatal)
  )
}

# Source all 7 modular page files
module_files <- list.files(p_path("dashboard/modules"), pattern = "\\.R$", full.names = TRUE)
for (mf in sort(module_files)) {
  source(mf, local = FALSE)
}
