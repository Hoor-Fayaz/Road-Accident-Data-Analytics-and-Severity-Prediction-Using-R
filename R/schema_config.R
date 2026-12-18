# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: R/schema_config.R
# Purpose: Configurable, dataset-agnostic column mapping & leakage prevention
# ==============================================================================

#' Create a configurable dataset schema mapping
#'
#' Maps canonical analytical field roles to dataset-specific column names so the
#' pipeline works seamlessly across UK STATS19 CSVs, Kaggle road accident CSVs,
#' or municipal Excel exports without assuming every variable is present.
#'
#' @param overrides Named list of canonical_role = "custom_column_name" overrides
#' @return A structured list containing column mappings, candidate aliases, and
#'   strict post-outcome leakage exclusions.
get_schema_config <- function(overrides = list()) {
  # Canonical role -> prioritized candidate column aliases (case-insensitive after janitor::clean_names)
  canonical_candidates <- list(
    accident_id       = c("collision_index", "accident_index", "id", "accident_id", "crash_id", "record_id"),
    accident_year     = c("collision_year", "accident_year", "year"),
    accident_date     = c("date", "accident_date", "collision_date", "crash_date", "start_time"),
    accident_time     = c("time", "accident_time", "collision_time", "crash_time"),
    day_of_week       = c("day_of_week", "weekday", "day"),
    longitude         = c("longitude", "lon", "lng", "start_lng", "x_coord"),
    latitude          = c("latitude", "lat", "start_lat", "y_coord"),
    admin_district    = c("local_authority_district_name", "local_authority_ons_district", "local_authority_district", "district", "county", "city", "borough", "region"),
    police_force      = c("police_force_name", "police_force", "authority", "agency"),
    urban_rural       = c("urban_or_rural_area", "urban_rural", "area_type"),
    severity          = c("collision_severity", "accident_severity", "severity", "crash_severity"),
    num_vehicles      = c("number_of_vehicles", "num_vehicles", "vehicles_involved_count", "vehicle_count"),
    vehicle_type      = c("primary_vehicle_type", "vehicle_type", "dominant_vehicle_type", "vehicle_category"),
    weather           = c("weather_conditions", "weather_condition", "weather"),
    road_surface      = c("road_surface_conditions", "road_surface", "surface_condition"),
    light_conditions  = c("light_conditions", "lighting_conditions", "lighting", "sunrise_sunset"),
    road_type         = c("road_type", "highway_type", "road_category"),
    speed_limit       = c("speed_limit", "posted_speed_limit", "max_speed"),
    road_class        = c("first_road_class", "road_class"),
    junction_detail   = c("junction_detail", "junction_type"),
    junction_control  = c("junction_control", "traffic_control"),
    ped_crossing      = c("pedestrian_crossing", "pedestrian_crossing_physical_facilities", "pedestrian_crossing_Facility"),
    special_cond      = c("special_conditions_at_site", "special_conditions"),
    carriageway_haz   = c("carriageway_hazards", "hazards"),

    # Post-outcome / casualty fields: retained ONLY for descriptive EDA / historical auditing,
    # STRICTLY EXCLUDED from predictive machine learning features to prevent data leakage.
    num_casualties    = c("number_of_casualties", "casualties", "total_casualties", "injuries_total"),
    police_attended   = c("did_police_officer_attend_scene_of_collision", "did_police_officer_attend_scene_of_accident", "police_attended")
  )

  # Apply user overrides if supplied
  if (length(overrides) > 0) {
    for (role in names(overrides)) {
      canonical_candidates[[role]] <- unique(c(overrides[[role]], canonical_candidates[[role]]))
    }
  }

  # Pre-outcome predictor roles eligible for Severity Classification (Phase 7)
  pre_outcome_predictor_roles <- c(
    "num_vehicles",
    "vehicle_type",
    "weather",
    "road_surface",
    "light_conditions",
    "road_type",
    "speed_limit",
    "road_class",
    "junction_detail",
    "junction_control",
    "ped_crossing",
    "urban_rural",
    "special_cond",
    "carriageway_haz"
  )

  # Derived temporal / spatial pre-outcome features added in Phase 3 cleaning
  derived_pre_outcome_features <- c(
    "hour",
    "time_of_day",
    "is_weekend",
    "month_name",
    "season",
    "is_rush_hour",
    "is_adverse_weather",
    "is_wet_or_icy_road",
    "is_dark",
    "is_high_speed",
    "involves_motorcycle",
    "involves_hgv",
    "involves_pedal_cycle",
    "oldest_vehicle_age",
    "driver_age_band_mode"
  )

  # Explicit post-outcome / identifier / leakage blacklist (NEVER allowed in ML X matrix)
  leakage_blacklist <- c(
    "accident_id",
    "collision_index",
    "collision_ref_no",
    "accident_index",
    "severity",
    "severity_label",
    "severity_binary",
    "collision_severity",
    "accident_severity",
    "num_casualties",
    "number_of_casualties",
    "casualty_severity",
    "fatal_casualties",
    "serious_casualties",
    "slight_casualties",
    "police_attended",
    "did_police_officer_attend_scene_of_collision",
    "did_police_officer_attend_scene_of_accident",
    "collision_injury_based",
    "collision_adjusted_severity_serious",
    "collision_adjusted_severity_slight",
    "enhanced_severity_collision"
  )

  list(
    candidates = canonical_candidates,
    pre_outcome_roles = pre_outcome_predictor_roles,
    derived_pre_outcome_features = derived_pre_outcome_features,
    leakage_blacklist = leakage_blacklist
  )
}

#' Resolve canonical roles against an actual imported dataframe
#'
#' Inspects the columns of `df` without assuming every role is present, returning
#' a report of resolved columns and missing optional roles.
#'
#' @param df A data.frame or tibble (after janitor::clean_names)
#' @param schema Output of get_schema_config()
#' @return A list with `resolved` (named character vector of present roles),
#'   `missing_roles` (character vector), and `mapping_table` (tibble).
resolve_dataset_schema <- function(df, schema = get_schema_config()) {
  cols <- names(df)
  resolved <- list()
  missing_roles <- character(0)

  rows <- lapply(names(schema$candidates), function(role) {
    cands <- tolower(schema$candidates[[role]])
    hit <- intersect(cands, cols)
    if (length(hit) > 0) {
      resolved[[role]] <<- hit[1]
      tibble::tibble(
        canonical_role = role,
        source_column  = hit[1],
        is_present     = TRUE,
        ml_role        = dplyr::case_when(
          role == "severity" ~ "Target Outcome (Y)",
          role %in% c("num_casualties", "police_attended") ~ "Excluded (Post-Outcome Leakage Risk)",
          role == "accident_id" ~ "Identifier (Excluded from ML)",
          role %in% schema$pre_outcome_roles ~ "Eligible Pre-Outcome Predictor",
          TRUE ~ "Spatio-Temporal / Grouping Context"
        )
      )
    } else {
      missing_roles <<- c(missing_roles, role)
      tibble::tibble(
        canonical_role = role,
        source_column  = NA_character_,
        is_present     = FALSE,
        ml_role        = "Not Present in Current Dataset"
      )
    }
  })

  list(
    resolved = unlist(resolved),
    missing_roles = missing_roles,
    mapping_table = dplyr::bind_rows(rows)
  )
}
