# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: tests/test_pipeline.R
# Phase 10: End-to-End Integration & Regression Test Suite (Pure R / testthat)
#
# Run from project root:
#   Rscript tests/test_pipeline.R
# ==============================================================================

suppressPackageStartupMessages({
  library(testthat)
  library(readr)
  library(dplyr)
  library(shiny)
})

# Resolve project root cleanly
if (!file.exists("requirements.R") && file.exists("../requirements.R")) {
  setwd("..")
}
stopifnot(file.exists("requirements.R"))

RAW_MD5_EXPECTED     <- "c76b8e8001631355369365a41d703994"
CLEANED_MD5_EXPECTED <- "9e523a3f08fee5d011894862e35a2893"

test_that("1. Pure-R project structure exists and contains zero Python/CV artifacts", {
  req_dirs <- c("R", "data/raw", "data/processed", "data/external",
                "dashboard", "dashboard/modules", "models",
                "outputs/tables", "outputs/figures", "outputs/spatial", "reports", "tests")
  for (d in req_dirs) expect_true(dir.exists(d), info = paste("Missing dir:", d))

  req_scripts <- c(
    "requirements.R", "main.R", "README.md", "Road_Accident_Analytics.Rproj",
    "R/schema_config.R", "R/data_import.R", "R/data_cleaning.R",
    "R/exploratory_analysis.R", "R/statistical_analysis.R",
    "R/geographical_analysis.R", "R/predictive_modeling.R", "R/model_evaluation.R",
    "dashboard/global.R", "dashboard/ui.R", "dashboard/server.R", "dashboard/app.R",
    "reports/final_analytical_report.Rmd"
  )
  for (f in req_scripts) expect_true(file.exists(f), info = paste("Missing file:", f))

  # Zero Python or computer-vision model/media files in active project
  forbidden_files <- list.files(
    ".", pattern = "\\.(py|ipynb|pt|pth|onnx|h5|mp4|avi|mov)$",
    recursive = TRUE, ignore.case = TRUE
  )
  expect_length(forbidden_files, 0L)
})

test_that("2. All 44 required pure-R packages in requirements.R are installed & loadable", {
  env_req <- new.env()
  source("requirements.R", local = env_req)
  pkgs <- env_req$required_packages
  expect_gte(length(pkgs), 44L)
  installed_flags <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
  expect_true(all(installed_flags),
              info = paste("Missing packages:", paste(pkgs[!installed_flags], collapse = ", ")))
})

test_that("3. Raw and cleaned datasets are intact, immutable (MD5), and duplicate-free", {
  raw_path     <- "data/raw/uk_stats19_collisions_2023_2025_enriched.csv"
  cleaned_csv  <- "data/processed/cleaned_accidents.csv"
  cleaned_rds  <- "data/processed/cleaned_accidents.rds"
  expect_true(file.exists(raw_path))
  expect_true(file.exists(cleaned_csv))
  expect_true(file.exists(cleaned_rds))

  expect_equal(unname(tools::md5sum(raw_path)), RAW_MD5_EXPECTED)
  expect_equal(unname(tools::md5sum(cleaned_csv)), CLEANED_MD5_EXPECTED)

  df_clean <- readRDS(cleaned_rds)
  expect_equal(nrow(df_clean), 306710L)
  expect_equal(ncol(df_clean), 79L)
  expect_equal(length(unique(df_clean$collision_index)), 306710L)
  expect_equal(sum(is.na(df_clean$target_severity)), 0L)
})

test_that("4. Schema and 79-column ML leakage controls are strictly enforced", {
  audit <- read_csv("outputs/tables/ml_feature_selection_audit.csv", show_col_types = FALSE)
  expect_equal(nrow(audit), 79L)
  included <- audit %>% filter(phase7_status == "INCLUDED") %>% pull(column_name)
  expect_equal(length(included), 21L)

  forbidden <- c(
    "target_severity", "collision_severity", "target_ksi_binary",
    "number_of_casualties", "post_outcome_casualties",
    "did_police_officer_attend_scene_of_accident", "post_outcome_police_attended",
    "year", "collision_index", "police_force", "police_force_name",
    "local_authority_ons_district", "local_authority_district_name",
    "longitude", "latitude", "location_easting_osgr", "location_northing_osgr",
    "number_of_vehicles_zscore", "number_of_vehicles_minmax",
    "speed_limit_zscore", "speed_limit_minmax"
  )
  expect_length(intersect(included, forbidden), 0L)
  expect_equal(sum(audit$n_missing[audit$phase7_status == "INCLUDED"]), 0L)
})

test_that("5. All Phase 2-7 analytical tables, figures, spatial & model artifacts exist", {
  csvs <- list.files("outputs/tables", pattern = "\\.csv$")
  pngs <- list.files("outputs/figures", pattern = "\\.png$")
  expect_gte(length(csvs), 55L)
  expect_equal(length(pngs), 31L)
  expect_true(file.exists("outputs/figures/phase6_interactive_hotspot_map.html"))
  expect_true(file.exists("outputs/spatial/phase6_spatial_results.rds"))

  model_files <- c(
    "models/ml_recipe_preproc.rds", "models/model_multinom.rds",
    "models/model_rpart.rds", "models/model_ranger.rds",
    "models/model_xgboost.rds", "models/test_2025_predictions.rds",
    "models/phase7_dashboard_bundle.rds"
  )
  for (mf in model_files) expect_true(file.exists(mf), info = paste("Missing model:", mf))

  p7 <- readRDS("models/phase7_dashboard_bundle.rds")
  expect_equal(p7$bootstrap_B, 2000L)
  expect_equal(nrow(p7$summary_2025), 10L)
})

test_that("6. Saved models, Shiny global.R, live predictor & all 7 Shiny modules pass", {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd("dashboard")
  source("global.R", local = FALSE)
  source("ui.R", local = FALSE)
  source("server.R", local = FALSE)

  app_obj <- shinyApp(ui = ui, server = server)
  expect_s3_class(app_obj, "shiny.appobj")

  # Module 1: Overview
  testServer(mod_overview_server, {
    expect_false(is.null(output$kpi_total))
    expect_false(is.null(output$plot_severity_dist))
    expect_false(is.null(output$plot_yearly_trend))
  })

  # Module 2: EDA
  testServer(mod_eda_server, {
    session$setInputs(f_year = "2025", f_month = "All", f_urban = "Rural",
                      f_road = "All", f_weather = "All", f_light = "All",
                      f_veh = "Motorcycle / Powered Two-Wheeler",
                      factor_dim = "primary_vehicle_type_clean")
    expect_gt(nrow(filtered_df()), 1000L)
    expect_false(is.null(output$plot_monthly))
    expect_false(is.null(output$plot_factor_ksi))
  })

  # Module 3: Statistical Analysis
  testServer(mod_statistics_server, {
    session$setInputs(fam_filter = "All Families")
    expect_false(is.null(output$plot_cramers))
    expect_false(is.null(output$plot_spearman))
    expect_false(is.null(output$tbl_stat_master))
  })

  # Module 4: Geographical
  testServer(mod_geographical_server, {
    session$setInputs(map_layer = "lisa", show_dbscan = TRUE, min_hex_n = 1)
    expect_false(is.null(output$map_gb))
    expect_false(is.null(output$tbl_districts))
  })

  # Module 5: Machine Learning
  testServer(mod_ml_server, {
    session$setInputs(metric_sel = "macro_f1",
                      cm_model = "XGBoost (Unweighted + OOF Threshold)",
                      imp_type = "shap", cal_class = "Fatal")
    expect_false(is.null(output$plot_ml_comp))
    expect_false(is.null(output$plot_cm))
    expect_false(is.null(output$plot_imp))
  })

  # Module 6: Live Severity Prediction (contrasting Urban vs Rural scenarios)
  testServer(mod_prediction_server, {
    session$setInputs(
      speed_limit_clean = 30, urban_rural_clean = "Urban", number_of_vehicles = 2,
      primary_vehicle_type_clean = "Car / Taxi", vehicle_age_band = "8-12 Years",
      involves_motorcycle = FALSE, involves_hgv = FALSE, involves_pedal_cycle = FALSE,
      road_type_clean = "Single carriageway", first_road_class_clean = "A",
      light_conditions_clean = "Daylight", weather_clean = "Fine no high winds",
      road_surface_clean = "Dry", junction_detail_clean = "T or staggered junction",
      junction_control_clean = "Give way or uncontrolled",
      pedestrian_crossing_clean = "No physical crossing facility within 50m",
      special_conditions_clean = "None", carriageway_hazards_clean = "None",
      hour = 16, day_of_week_ordered = "Friday", month_name = "October",
      predict_btn = 1
    )
    res_urban <- pred_result()
    expect_lt(abs(sum(res_urban$probs) - 1), 1e-6)
    expect_true(all(res_urban$probs >= 0 & res_urban$probs <= 1))

    session$setInputs(
      speed_limit_clean = 60, urban_rural_clean = "Rural", number_of_vehicles = 1,
      primary_vehicle_type_clean = "Motorcycle / Powered Two-Wheeler",
      involves_motorcycle = TRUE, light_conditions_clean = "Darkness - no lighting",
      junction_detail_clean = "Not at Junction (Within 20m)",
      junction_control_clean = "Not Applicable (Non-Junction)",
      hour = 23, predict_btn = 2
    )
    res_rural <- pred_result()
    expect_lt(abs(sum(res_rural$probs) - 1), 1e-6)
    expect_gt(res_rural$probs["Fatal"], res_urban$probs["Fatal"])
  })

  # Module 7: Data & Methodology
  testServer(mod_methodology_server, {
    expect_false(is.null(output$tbl_clean_sum))
    expect_false(is.null(output$tbl_dict))
    expect_false(is.null(output$tbl_leakage))
  })
})

test_that("7. main.R integrity check and rendered HTML report are valid", {
  env_main <- new.env()
  source("main.R", local = env_main)
  expect_true(env_main$verify_project_integrity())
  expect_true(file.exists("reports/final_analytical_report.html"))
  expect_gt(file.info("reports/final_analytical_report.html")$size, 100000)
})

cat("\n[Phase 10] test_pipeline.R execution finished.\n")
