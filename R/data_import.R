# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: R/data_import.R
# Purpose: Phase 2 - Authentic public dataset acquisition (UK DfT STATS19
#          2023-2025), CSV & Excel import engine, official codebook decoding,
#          vehicle-level enrichment, data dictionary, and Phase 2 quality audit.
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(janitor)
  library(naniar)
  library(tibble)
  library(stringr)
  library(purrr)
})

source("R/schema_config.R")

# ------------------------------------------------------------------------------
# 1. Official UK Department for Transport (DfT) Open Data Manifest (OGL v3.0)
# ------------------------------------------------------------------------------
get_dft_stats19_manifest <- function() {
  tibble::tribble(
    ~artifact_key,        ~year, ~table_type,  ~dest_dir,        ~url,
    "collision_2023",     2023L, "collision",  "data/raw",       "https://data.dft.gov.uk/road-accidents-safety-data/dft-road-casualty-statistics-collision-2023.csv",
    "collision_2024",     2024L, "collision",  "data/raw",       "https://data.dft.gov.uk/road-accidents-safety-data/dft-road-casualty-statistics-collision-2024.csv",
    "collision_2025",     2025L, "collision",  "data/raw",       "https://data.dft.gov.uk/road-accidents-safety-data/dft-road-casualty-statistics-collision-2025.csv",
    "vehicle_2023",       2023L, "vehicle",    "data/raw",       "https://data.dft.gov.uk/road-accidents-safety-data/dft-road-casualty-statistics-vehicle-2023.csv",
    "vehicle_2024",       2024L, "vehicle",    "data/raw",       "https://data.dft.gov.uk/road-accidents-safety-data/dft-road-casualty-statistics-vehicle-2024.csv",
    "vehicle_2025",       2025L, "vehicle",    "data/raw",       "https://data.dft.gov.uk/road-accidents-safety-data/dft-road-casualty-statistics-vehicle-2025.csv",
    "data_guide_2025",    2025L, "codebook",   "data/external",  "https://assets.publishing.service.gov.uk/media/6ab2a71d997a4b2950cced58/dft-road-casualty-statistics-road-safety-open-dataset-data-guide-2025.xlsx"
  )
}

#' Download genuine UK DfT STATS19 files if not already cached locally
#'
#' Preserves full data provenance (URL, local path, file size, MD5 checksum,
#' download timestamp, and Open Government Licence v3.0 citation).
download_stats19_open_data <- function(manifest = get_dft_stats19_manifest(), timeout_sec = 300) {
  old_timeout <- getOption("timeout")
  options(timeout = max(timeout_sec, old_timeout))
  on.exit(options(timeout = old_timeout), add = TRUE)

  provenance_rows <- lapply(seq_len(nrow(manifest)), function(i) {
    row <- manifest[i, ]
    dir.create(row$dest_dir, recursive = TRUE, showWarnings = FALSE)
    dest_path <- file.path(row$dest_dir, basename(row$url))

    if (!file.exists(dest_path) || file.info(dest_path)$size < 1024) {
      message(sprintf("[data_import.R] Downloading official DfT file: %s", basename(row$url)))
      utils::download.file(url = row$url, destfile = dest_path, mode = "wb", quiet = FALSE)
    } else {
      message(sprintf("[data_import.R] Using cached official DfT file: %s", dest_path))
    }

    finfo <- file.info(dest_path)
    md5_hash <- unname(tools::md5sum(dest_path))

    tibble::tibble(
      artifact_key   = row$artifact_key,
      year           = row$year,
      table_type     = row$table_type,
      file_name      = basename(dest_path),
      local_path     = dest_path,
      source_url     = row$url,
      size_mb        = round(finfo$size / (1024^2), 3),
      md5_checksum   = md5_hash,
      retrieved_at   = format(finfo$mtime, "%Y-%m-%d %H:%M:%S"),
      license        = "UK Open Government Licence (OGL v3.0) - Department for Transport"
    )
  })

  prov_df <- dplyr::bind_rows(provenance_rows)
  readr::write_csv(prov_df, "data/raw/dataset_provenance_manifest.csv")
  prov_df
}

# ------------------------------------------------------------------------------
# 2. Generic CSV / Excel Importer (Adaptable to Any Structured Dataset)
# ------------------------------------------------------------------------------
#' Import any CSV or Excel road accident dataset and resolve its schema
#'
#' Supports `.csv`, `.tsv`, `.xlsx`, and `.xls` files without hardcoding column
#' presence assumptions.
#'
#' @param file_path Path to CSV or Excel file
#' @param sheet Optional Excel sheet name or index
#' @param schema_overrides Optional named list overriding canonical column names
#' @param n_max Maximum rows to import (`Inf` for full dataset)
#' @return List containing `data` (tibble), `schema_report`, and `file_metadata`
import_accident_dataset <- function(file_path,
                                    sheet = NULL,
                                    schema_overrides = list(),
                                    n_max = Inf) {
  if (!file.exists(file_path)) {
    stop(sprintf("Dataset file not found: %s", file_path))
  }

  ext <- tolower(tools::file_ext(file_path))
  message(sprintf("[data_import.R] Importing %s (%s format)...", basename(file_path), toupper(ext)))

  raw_df <- switch(
    ext,
    "csv" = readr::read_csv(file_path, n_max = n_max, show_col_types = FALSE, guess_max = 20000),
    "tsv" = readr::read_tsv(file_path, n_max = n_max, show_col_types = FALSE, guess_max = 20000),
    "xlsx" = {
      target_sheet <- if (is.null(sheet)) readxl::excel_sheets(file_path)[1] else sheet
      readxl::read_excel(file_path, sheet = target_sheet, n_max = n_max, guess_max = 20000)
    },
    "xls" = {
      target_sheet <- if (is.null(sheet)) readxl::excel_sheets(file_path)[1] else sheet
      readxl::read_excel(file_path, sheet = target_sheet, n_max = n_max, guess_max = 20000)
    },
    stop(sprintf("Unsupported file extension '.%s'. Use CSV (.csv) or Excel (.xlsx/.xls).", ext))
  )

  cleaned_names_df <- janitor::clean_names(raw_df)
  schema_cfg <- get_schema_config(overrides = schema_overrides)
  schema_res <- resolve_dataset_schema(cleaned_names_df, schema = schema_cfg)

  list(
    data = cleaned_names_df,
    schema_report = schema_res,
    file_metadata = list(
      file_path = normalizePath(file_path, winslash = "/", mustWork = TRUE),
      format = toupper(ext),
      n_rows = nrow(cleaned_names_df),
      n_cols = ncol(cleaned_names_df)
    )
  )
}

# ------------------------------------------------------------------------------
# 3. Official STATS19 Codebook Parser (Excel via readxl) + Standard Lookup Maps
# ------------------------------------------------------------------------------
#' Read and extract lookup codes from the official DfT STATS19 Data Guide (.xlsx)
load_stats19_codebook <- function(guide_xlsx_path) {
  if (!file.exists(guide_xlsx_path)) {
    warning("Official STATS19 Data Guide .xlsx not found; falling back to built-in standard codes.")
    return(NULL)
  }

  sheets <- readxl::excel_sheets(guide_xlsx_path)
  raw_guide <- readxl::read_excel(guide_xlsx_path, sheet = sheets[1]) |>
    janitor::clean_names()

  raw_guide
}

#' Build a field-level lookup vector directly from the official DfT Excel codebook
get_codebook_lookup <- function(codebook_df, tbl_name, fld_name, treat_unknown_as_na = TRUE) {
  if (is.null(codebook_df)) return(NULL)
  sub <- codebook_df |>
    dplyr::filter(
      tolower(table) == tolower(tbl_name),
      tolower(field_name) == tolower(fld_name),
      !is.na(code_format),
      !is.na(label)
    )
  if (nrow(sub) == 0) return(NULL)
  lbls <- as.character(sub$label)
  if (treat_unknown_as_na) {
    is_miss_lbl <- grepl("data missing|out of range|unknown \\(self", lbls, ignore.case = TRUE) |
      as.character(sub$code_format) %in% c("-1")
    lbls[is_miss_lbl] <- NA_character_
  }
  stats::setNames(lbls, as.character(sub$code_format))
}

#' Decode STATS19 integer codes into authoritative human-readable labels
#'
#' Uses the official UK DfT 2025 Excel Data Guide directly (with built-in fallback
#' maps) and harmonizes the 2024 UK STATS19 Review transition between historic
#' (2023) and modernized (2024-2025) field encodings while preserving genuine
#' missing/unknown indicators (-1, 9, 99) as NA for Phase 3 auditing.
decode_stats19_codes <- function(df, codebook_df = NULL) {
  map_code <- function(vec, lookup_map, fallback_map = NULL) {
    if (is.null(vec)) return(NULL)
    combined_map <- if (!is.null(lookup_map) && !is.null(fallback_map)) {
      c(lookup_map, fallback_map[setdiff(names(fallback_map), names(lookup_map))])
    } else if (!is.null(lookup_map)) {
      lookup_map
    } else {
      fallback_map
    }
    if (is.null(combined_map)) return(as.character(vec))
    chr <- as.character(vec)
    mapped <- unname(combined_map[chr])
    already_labels <- !is.na(chr) & is.na(suppressWarnings(as.numeric(chr))) & !(chr %in% names(combined_map))
    mapped[already_labels] <- chr[already_labels]
    mapped
  }

  cb <- function(fld, miss_na = TRUE) get_codebook_lookup(codebook_df, "collision", fld, miss_na)

  out <- df

  # Decode administrative names directly from official Excel Data Guide
  pf_map <- cb("police_force", miss_na = TRUE)
  if (!is.null(pf_map) && "police_force" %in% names(out)) {
    out$police_force_name <- map_code(out$police_force, pf_map)
  }
  dist_map <- cb("local_authority_ons_district", miss_na = TRUE)
  if (!is.null(dist_map) && "local_authority_ons_district" %in% names(out)) {
    out$local_authority_district_name <- map_code(out$local_authority_ons_district, dist_map)
  }

  # Core severity, temporal, and environmental fields
  if ("collision_severity" %in% names(out)) {
    out$collision_severity <- map_code(
      out$collision_severity, cb("collision_severity"),
      c("1" = "Fatal", "2" = "Serious", "3" = "Slight")
    )
  }
  if ("day_of_week" %in% names(out)) {
    out$day_of_week <- map_code(
      out$day_of_week, cb("day_of_week"),
      c("1" = "Sunday", "2" = "Monday", "3" = "Tuesday", "4" = "Wednesday",
        "5" = "Thursday", "6" = "Friday", "7" = "Saturday")
    )
  }
  if ("weather_conditions" %in% names(out)) {
    out$weather_conditions <- map_code(
      out$weather_conditions, cb("weather_conditions"),
      c("1" = "Fine no high winds", "2" = "Raining no high winds", "3" = "Snowing no high winds",
        "4" = "Fine + high winds", "5" = "Raining + high winds", "6" = "Snowing + high winds",
        "7" = "Fog or mist", "8" = "Other", "9" = NA_character_, "-1" = NA_character_)
    )
  }
  if ("road_surface_conditions" %in% names(out)) {
    out$road_surface_conditions <- map_code(
      out$road_surface_conditions, cb("road_surface_conditions"),
      c("1" = "Dry", "2" = "Wet or damp", "3" = "Snow", "4" = "Frost or ice",
        "5" = "Flood over 3cm. deep", "9" = NA_character_, "-1" = NA_character_)
    )
  }
  if ("light_conditions" %in% names(out)) {
    out$light_conditions <- map_code(
      out$light_conditions, cb("light_conditions"),
      c("1" = "Daylight", "4" = "Darkness - lights lit", "5" = "Darkness - lights unlit",
        "6" = "Darkness - no lighting", "7" = "Darkness - lighting unknown", "-1" = NA_character_)
    )
  }
  if ("road_type" %in% names(out)) {
    out$road_type <- map_code(
      out$road_type, cb("road_type"),
      c("1" = "Roundabout", "2" = "One way street", "3" = "Dual carriageway",
        "6" = "Single carriageway", "7" = "Slip road", "9" = NA_character_, "-1" = NA_character_)
    )
  }
  if ("first_road_class" %in% names(out)) {
    out$first_road_class <- map_code(
      out$first_road_class, cb("first_road_class"),
      c("1" = "Motorway", "2" = "A(M)", "3" = "A", "4" = "B", "5" = "C", "6" = "Unclassified")
    )
  }
  if ("urban_or_rural_area" %in% names(out)) {
    out$urban_or_rural_area <- map_code(
      out$urban_or_rural_area, cb("urban_or_rural_area"),
      c("1" = "Urban", "2" = "Rural", "3" = NA_character_, "-1" = NA_character_)
    )
  }
  if ("junction_control" %in% names(out)) {
    out$junction_control <- map_code(out$junction_control, cb("junction_control"))
  }

  # Harmonize 2024 UK STATS19 Review fields across 2023 (historic) and 2024-2025 (modernized)
  jd_new <- if ("junction_detail" %in% names(out)) map_code(out$junction_detail, cb("junction_detail")) else NULL
  jd_old <- if ("junction_detail_historic" %in% names(out)) map_code(out$junction_detail_historic, cb("junction_detail_historic")) else NULL
  if (!is.null(jd_new) || !is.null(jd_old)) {
    out$junction_detail <- dplyr::coalesce(jd_new, jd_old)
  }
  out$junction_detail_historic <- NULL

  pc_new <- if ("pedestrian_crossing" %in% names(out)) map_code(out$pedestrian_crossing, cb("pedestrian_crossing")) else NULL
  pc_old <- if ("pedestrian_crossing_physical_facilities_historic" %in% names(out)) {
    map_code(out$pedestrian_crossing_physical_facilities_historic, cb("pedestrian_crossing_physical_facilities_historic"))
  } else NULL
  if (!is.null(pc_new) || !is.null(pc_old)) {
    out$pedestrian_crossing <- dplyr::coalesce(pc_new, pc_old)
  }
  out$pedestrian_crossing_physical_facilities_historic <- NULL

  ch_new <- if ("carriageway_hazards" %in% names(out)) map_code(out$carriageway_hazards, cb("carriageway_hazards")) else NULL
  ch_old <- if ("carriageway_hazards_historic" %in% names(out)) map_code(out$carriageway_hazards_historic, cb("carriageway_hazards_historic")) else NULL
  if (!is.null(ch_new) || !is.null(ch_old)) {
    out$carriageway_hazards <- dplyr::coalesce(ch_new, ch_old)
  }
  out$carriageway_hazards_historic <- NULL

  if ("special_conditions_at_site" %in% names(out)) {
    sc_mapped <- map_code(out$special_conditions_at_site, cb("special_conditions_at_site"))
    # In 2024-2025 STATS19 modernization, roadworks/signal defects merged into carriageway_hazards
    out$special_conditions_at_site <- dplyr::coalesce(sc_mapped, out$carriageway_hazards)
  }

  att_col <- intersect(c("did_police_officer_attend_scene_of_accident", "did_police_officer_attend_scene_of_collision"), names(out))
  if (length(att_col) > 0) {
    out$did_police_officer_attend_scene_of_accident <- map_code(
      out[[att_col[1]]], cb(att_col[1])
    )
  }

  if ("speed_limit" %in% names(out)) {
    out$speed_limit <- suppressWarnings(as.numeric(out$speed_limit))
    out$speed_limit[out$speed_limit < 0 | out$speed_limit == 99] <- NA_real_
  }

  out
}

#' Summarize STATS19 vehicle records to collision-level vehicle features
summarize_vehicle_records <- function(vehicle_csv_paths) {
  vehicle_group_map <- function(vcode) {
    v <- suppressWarnings(as.integer(vcode))
    dplyr::case_when(
      v == 1L ~ "Pedal Cycle",
      v %in% c(2L, 3L, 4L, 5L, 22L, 23L, 97L) ~ "Motorcycle / Powered Two-Wheeler",
      v %in% c(8L, 9L) ~ "Car / Taxi",
      v == 11L ~ "Bus or Coach",
      v == 19L ~ "Van / Light Goods (<=3.5t)",
      v %in% c(20L, 21L, 98L) ~ "Heavy Goods Vehicle (HGV)",
      v %in% c(10L, 16L, 17L, 18L, 90L) ~ "Other Motor / Agricultural / Tram",
      TRUE ~ NA_character_
    )
  }

  veh_summaries <- lapply(vehicle_csv_paths, function(vp) {
    message(sprintf("[data_import.R] Aggregating vehicle characteristics from %s...", basename(vp)))
    vdf <- readr::read_csv(
      vp,
      col_select = dplyr::any_of(c(
        "collision_index", "accident_index", "vehicle_type",
        "age_of_vehicle", "age_band_of_driver", "sex_of_driver"
      )),
      show_col_types = FALSE,
      guess_max = 20000
    ) |>
      janitor::clean_names()

    id_col <- intersect(c("collision_index", "accident_index"), names(vdf))[1]
    vdf <- vdf |>
      dplyr::rename(collision_index = dplyr::all_of(id_col)) |>
      dplyr::mutate(
        collision_index = as.character(collision_index),
        veh_cat = vehicle_group_map(vehicle_type),
        valid_veh_age = ifelse(!is.na(age_of_vehicle) & age_of_vehicle >= 0 & age_of_vehicle <= 60,
                               as.numeric(age_of_vehicle), NA_real_)
      )

    # Vectorized collision-level aggregation
    # Priority order for primary/most-vulnerable or distinctive vehicle involved
    vdf |>
      dplyr::mutate(
        cat_priority = dplyr::case_when(
          veh_cat == "Heavy Goods Vehicle (HGV)" ~ 1L,
          veh_cat == "Motorcycle / Powered Two-Wheeler" ~ 2L,
          veh_cat == "Bus or Coach" ~ 3L,
          veh_cat == "Pedal Cycle" ~ 4L,
          veh_cat == "Van / Light Goods (<=3.5t)" ~ 5L,
          veh_cat == "Other Motor / Agricultural / Tram" ~ 6L,
          veh_cat == "Car / Taxi" ~ 7L,
          TRUE ~ 99L
        )
      ) |>
      dplyr::arrange(collision_index, cat_priority) |>
      dplyr::group_by(collision_index) |>
      dplyr::summarise(
        primary_vehicle_type = dplyr::first(stats::na.omit(veh_cat)),
        involves_motorcycle  = any(veh_cat == "Motorcycle / Powered Two-Wheeler", na.rm = TRUE),
        involves_hgv         = any(veh_cat == "Heavy Goods Vehicle (HGV)", na.rm = TRUE),
        involves_pedal_cycle = any(veh_cat == "Pedal Cycle", na.rm = TRUE),
        oldest_vehicle_age   = ifelse(all(is.na(valid_veh_age)), NA_real_, max(valid_veh_age, na.rm = TRUE)),
        .groups = "drop"
      )
  })

  dplyr::bind_rows(veh_summaries) |>
    dplyr::distinct(collision_index, .keep_all = TRUE)
}

# ------------------------------------------------------------------------------
# 4. Assemble Multi-Year (2023-2025) Master Raw Analytical CSV
# ------------------------------------------------------------------------------
build_master_raw_accident_dataset <- function(force_rebuild = FALSE) {
  merged_csv_path <- "data/raw/uk_stats19_collisions_2023_2025_enriched.csv"

  prov_df <- download_stats19_open_data()

  if (file.exists(merged_csv_path) && !force_rebuild) {
    message(sprintf("[data_import.R] Loading existing enriched raw dataset: %s", merged_csv_path))
    return(import_accident_dataset(merged_csv_path))
  }

  guide_path <- prov_df$local_path[prov_df$table_type == "codebook"][1]
  codebook_df <- load_stats19_codebook(guide_path)

  col_paths <- prov_df$local_path[prov_df$table_type == "collision"]
  veh_paths <- prov_df$local_path[prov_df$table_type == "vehicle"]

  # Read and bind multi-year collision records (forcing character on IDs/LSOA codes to avoid bind type clashes)
  col_list <- lapply(col_paths, function(cp) {
    message(sprintf("[data_import.R] Reading official collision CSV: %s", basename(cp)))
    df <- readr::read_csv(
      cp,
      col_types = readr::cols(
        .default = readr::col_guess(),
        collision_index = readr::col_character(),
        collision_ref_no = readr::col_character(),
        lsoa_of_accident_location = readr::col_character(),
        local_authority_ons_district = readr::col_character(),
        local_authority_highway = readr::col_character(),
        local_authority_highway_current = readr::col_character(),
        date = readr::col_character(),
        time = readr::col_character()
      ),
      show_col_types = FALSE
    ) |>
      janitor::clean_names()

    id_col <- intersect(c("collision_index", "accident_index"), names(df))[1]
    if (id_col != "collision_index") {
      df <- dplyr::rename(df, collision_index = dplyr::all_of(id_col))
    }
    df
  })

  collisions_raw <- dplyr::bind_rows(col_list)
  veh_summary <- summarize_vehicle_records(veh_paths)

  # Select core analytical columns + join vehicle summary + decode codes
  keep_cols <- intersect(
    c(
      "collision_index", "collision_year", "date", "time", "day_of_week",
      "longitude", "latitude", "location_easting_osgr", "location_northing_osgr",
      "police_force", "local_authority_ons_district", "urban_or_rural_area",
      "collision_severity", "number_of_vehicles", "number_of_casualties",
      "first_road_class", "road_type", "speed_limit",
      "junction_detail", "junction_detail_historic", "junction_control",
      "pedestrian_crossing", "pedestrian_crossing_physical_facilities_historic",
      "light_conditions", "weather_conditions", "road_surface_conditions",
      "special_conditions_at_site", "carriageway_hazards", "carriageway_hazards_historic",
      "did_police_officer_attend_scene_of_accident",
      "did_police_officer_attend_scene_of_collision"
    ),
    names(collisions_raw)
  )

  enriched_df <- collisions_raw |>
    dplyr::select(dplyr::all_of(keep_cols)) |>
    decode_stats19_codes(codebook_df = codebook_df) |>
    dplyr::left_join(veh_summary, by = "collision_index")

  readr::write_csv(enriched_df, merged_csv_path)
  message(sprintf(
    "[data_import.R] Saved enriched 2023-2025 UK DfT STATS19 dataset (%s rows, %d cols) -> %s",
    format(nrow(enriched_df), big.mark = ","),
    ncol(enriched_df),
    merged_csv_path
  ))

  import_accident_dataset(merged_csv_path)
}

# ------------------------------------------------------------------------------
# 5. Phase 2 Data Dictionary & Initial Data Quality Audit Generator
# ------------------------------------------------------------------------------
generate_phase2_data_understanding <- function(imported_obj, output_dir = "outputs/tables") {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  df <- imported_obj$data
  mapping_tbl <- imported_obj$schema_report$mapping_table

  field_descriptions <- c(
    collision_index = "Unique national police-reported collision identifier (STATS19 key)",
    collision_year = "Calendar year in which the road collision occurred (2023-2025)",
    date = "Exact calendar date of collision (DD/MM/YYYY format in raw DfT release)",
    time = "24-hour local timestamp of collision (HH:MM)",
    day_of_week = "Day of the week on which the collision occurred",
    longitude = "WGS84 geographic longitude coordinate (decimal degrees)",
    latitude = "WGS84 geographic latitude coordinate (decimal degrees)",
    location_easting_osgr = "British National Grid OSGR Easting coordinate (meters)",
    location_northing_osgr = "British National Grid OSGR Northing coordinate (meters)",
    police_force = "Reporting territorial UK police force numeric code",
    police_force_name = "Official UK territorial police force name (from DfT Excel Data Guide)",
    local_authority_ons_district = "ONS Local Authority District geographic code",
    local_authority_district_name = "Official Local Authority District administrative name (from DfT Excel Data Guide)",
    urban_or_rural_area = "ONS settlement classification of crash site (Urban vs Rural)",
    collision_severity = "Statutory injury severity of collision: Fatal, Serious, or Slight",
    number_of_vehicles = "Total count of vehicles involved in the collision",
    number_of_casualties = "POST-OUTCOME ONLY: Total injured/fatal casualties (excluded from ML predictors)",
    first_road_class = "Functional highway classification (Motorway, A(M), A, B, C, Unclassified)",
    road_type = "Physical carriageway layout (Single/Dual Carriageway, Roundabout, One Way, Slip Road)",
    speed_limit = "Posted statutory speed limit at collision location (mph)",
    junction_detail = "Geometric configuration of junction within 20 meters of crash (harmonized 2023-2025)",
    junction_control = "Traffic control mechanism at junction (Auto Signal, Stop, Give Way, Uncontrolled)",
    pedestrian_crossing = "Pedestrian crossing infrastructure within 50 meters (harmonized 2023-2025)",
    light_conditions = "Ambient daylight and street-lighting state at time of crash",
    weather_conditions = "Prevailing meteorological condition at time of crash",
    road_surface_conditions = "Physical state of road surface (Dry, Wet/Damp, Frost/Ice, Snow, Flood)",
    special_conditions_at_site = "Temporary site anomalies (Roadworks, Defective Signals/Surface, Oil/Mud)",
    carriageway_hazards = "Physical obstruction or hazard present in carriageway (harmonized 2023-2025)",
    did_police_officer_attend_scene_of_accident = "POST-OUTCOME ONLY: Police scene attendance (excluded from ML predictors)",
    primary_vehicle_type = "Distinctive/primary vehicle category involved (aggregated from DfT Vehicle table)",
    involves_motorcycle = "Logical indicator: TRUE if >=1 motorcycle/powered two-wheeler was involved",
    involves_hgv = "Logical indicator: TRUE if >=1 Heavy Goods Vehicle (HGV) was involved",
    involves_pedal_cycle = "Logical indicator: TRUE if >=1 pedal cycle was involved",
    oldest_vehicle_age = "Age in years of the oldest involved vehicle (from DfT Vehicle table)"
  )

  # Build comprehensive Data Dictionary
  dict_df <- tibble::tibble(
    column_name = names(df),
    r_data_type = vapply(df, function(x) class(x)[1], character(1)),
    non_missing_count = vapply(df, function(x) sum(!is.na(x)), integer(1)),
    missing_count = vapply(df, function(x) sum(is.na(x)), integer(1)),
    missing_pct = round(vapply(df, function(x) mean(is.na(x)) * 100, numeric(1)), 3),
    n_unique = vapply(df, dplyr::n_distinct, integer(1)),
    example_values = vapply(df, function(x) {
      vals <- unique(stats::na.omit(x))
      if (length(vals) == 0) return("All NA")
      paste(utils::head(as.character(vals), 3), collapse = " | ")
    }, character(1)),
    description = ifelse(
      names(df) %in% names(field_descriptions),
      unname(field_descriptions[names(df)]),
      "Additional dataset attribute"
    )
  ) |>
    dplyr::left_join(
      mapping_tbl |> dplyr::select(source_column, canonical_role, ml_role),
      by = c("column_name" = "source_column")
    ) |>
    dplyr::mutate(
      canonical_role = ifelse(is.na(canonical_role), "auxiliary_feature", canonical_role),
      ml_role = ifelse(
        is.na(ml_role),
        ifelse(column_name %in% get_schema_config()$derived_pre_outcome_features,
               "Eligible Derived Pre-Outcome Predictor", "Auxiliary Context"),
        ml_role
      )
    )

  # Missingness summary via naniar
  miss_var_tbl <- naniar::miss_var_summary(df)

  # Sample preview (first 20 rows)
  sample_preview <- utils::head(df, 20)

  # High-level dataset profile
  dup_id_count <- if ("collision_index" %in% names(df)) {
    sum(duplicated(df$collision_index))
  } else {
    sum(duplicated(df))
  }

  profile_summary <- tibble::tibble(
    metric = c(
      "Dataset Title",
      "Official Source Authority",
      "License",
      "Coverage Period",
      "Total Collision Records (Rows)",
      "Total Attributes (Columns)",
      "Complete Cases (Across Core Fields)",
      "Overall Cell Missingness (%)",
      "Duplicate Collision IDs",
      "Fatal Collisions",
      "Serious Collisions",
      "Slight Collisions"
    ),
    value = c(
      "UK Road Safety Open Data (STATS19 Collisions + Vehicle Enrichment)",
      "UK Department for Transport (data.dft.gov.uk)",
      "Open Government Licence v3.0 (OGL)",
      paste(sort(unique(stats::na.omit(df$collision_year))), collapse = " - "),
      format(nrow(df), big.mark = ","),
      as.character(ncol(df)),
      format(sum(stats::complete.cases(df[, intersect(c("date", "time", "longitude", "latitude", "collision_severity", "weather_conditions", "road_surface_conditions"), names(df))])), big.mark = ","),
      sprintf("%.2f%%", mean(is.na(df)) * 100),
      format(dup_id_count, big.mark = ","),
      format(sum(df$collision_severity == "Fatal", na.rm = TRUE), big.mark = ","),
      format(sum(df$collision_severity == "Serious", na.rm = TRUE), big.mark = ","),
      format(sum(df$collision_severity == "Slight", na.rm = TRUE), big.mark = ",")
    )
  )

  readr::write_csv(dict_df, file.path(output_dir, "phase2_data_dictionary.csv"))
  readr::write_csv(miss_var_tbl, file.path(output_dir, "phase2_missing_values_summary.csv"))
  readr::write_csv(mapping_tbl, file.path(output_dir, "phase2_schema_mapping_report.csv"))
  readr::write_csv(sample_preview, file.path(output_dir, "phase2_sample_preview_20rows.csv"))
  readr::write_csv(profile_summary, file.path(output_dir, "phase2_dataset_profile_summary.csv"))

  list(
    profile_summary = profile_summary,
    data_dictionary = dict_df,
    missing_summary = miss_var_tbl,
    schema_mapping  = mapping_tbl,
    sample_preview  = sample_preview
  )
}

if (sys.nframe() == 0) {
  message("=== Executing Phase 2: Dataset Collection & Understanding ===")
  imported <- build_master_raw_accident_dataset(force_rebuild = FALSE)
  audit <- generate_phase2_data_understanding(imported)
  print(audit$profile_summary, n = Inf)
  message("\n--- Top 12 Variables by Missingness (naniar::miss_var_summary) ---")
  print(utils::head(audit$missing_summary, 12))
  message("\n--- Canonical Schema Mapping Verification ---")
  print(audit$schema_mapping, n = Inf)
}
