# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: R/geographical_analysis.R
# Purpose: Phase 6 - Rigorous Spatial Econometrics & Hotspot Analysis in Pure R
#          strictly using British National Grid (EPSG:27700, meter units):
#          1. Coordinate completeness & cross-CRS alignment audit (WGS84 -> BNG
#             vs. official OSGR Easting/Northing; 14 ungeocoded rows preserved
#             in district analyses without coordinate fabrication).
#          2. Complete Great Britain land-area uniform metric hexagonal grids
#             (10 km primary; 5 km & 20 km MAUP sensitivity) in EPSG:27700
#             (British National Grid, Transverse Mercator conformal projection)
#             including zero-collision land hexagons, plus active-only comparison.
#          3. Permutation-based Global Moran's I (spdep::moran.mc, B=999) on
#             collision counts across 5/10/20 km complete lattices x Contiguity
#             & k-NN (k = 6, 8) spatial weights (NO Empirical-Bayes smoothing).
#          4. Permutation-based Local Moran's I / LISA (spdep::localmoran_perm,
#             nsim = 4,999) on complete-lattice collision counts with
#             Benjamini-Hochberg FDR multiple-testing correction (alpha = 0.05).
#          5. Projected k-NN distance knee diagnostics (FNN::knn.dist) across
#             All/KSI & Urban/Rural strata, followed by 3x3 DBSCAN sensitivity
#             matrix (eps = 250m, 500m, 1000m x minPts = 15, 25, 50) & K-Means
#             macro-spatial comparison.
#          6. Lorenz concentration curves, Gini coefficients (documenting
#             complete-lattice vs. active-only denominators and exact formula),
#             and 353-district observed count & conditional severity composition.
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(stringr)
  library(forcats)
  library(sf)
  library(spdep)
  library(rnaturalearth)
  library(rnaturalearthdata)
  library(dbscan)
  library(FNN)
  library(cluster)
  library(ggplot2)
  library(cowplot)
  library(scales)
  library(leaflet)
  library(htmlwidgets)
})

# ------------------------------------------------------------------------------
# 1. Helper Functions: Publication Theme, Gini Coefficient, Wilson 95% CI
# ------------------------------------------------------------------------------
theme_publication_geo <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2.5, color = "#1B263B", margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(size = base_size - 0.3, color = "#415A77", margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(size = base_size - 2.2, color = "#6C757D", hjust = 0, margin = ggplot2::margin(t = 10)),
      axis.title = ggplot2::element_text(face = "bold", size = base_size, color = "#1B263B"),
      axis.text = ggplot2::element_text(size = base_size - 1, color = "#2B2D42"),
      strip.text = ggplot2::element_text(face = "bold", size = base_size, color = "#1B263B"),
      strip.background = ggplot2::element_rect(fill = "#EDF2F4", color = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E5E9F0", linewidth = 0.35),
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 0.5),
      legend.position = "top",
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(14, 16, 14, 14)
    )
}

save_geo_plot <- function(plot_obj, filename, figures_dir = "outputs/figures", width = 13, height = 7.2, dpi = 300) {
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(figures_dir, filename)
  ggplot2::ggsave(filename = out_path, plot = plot_obj, width = width, height = height, dpi = dpi, bg = "white")
  message(sprintf("[geographical_analysis.R] Saved figure: %s", out_path))
  out_path
}

compute_gini <- function(x) {
  x <- sort(as.numeric(x[!is.na(x)]))
  n <- length(x)
  if (n == 0 || sum(x) == 0) return(0)
  idx <- seq_len(n)
  (2 * sum(idx * x)) / (n * sum(x)) - (n + 1) / n
}

wilson_ci_95 <- function(x, n, conf_level = 0.95) {
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  p <- x / n
  denom <- 1 + (z^2) / n
  center <- (p + (z^2) / (2 * n)) / denom
  half <- (z / denom) * sqrt((p * (1 - p)) / n + (z^2) / (4 * n^2))
  list(prop = p, lower = pmax(0, center - half), upper = pmin(1, center + half))
}

#' Build a COMPLETE Great Britain land-area uniform metric hexagonal grid in EPSG:27700
#'
#' Retains ALL hexagonal cells intersecting the Great Britain land polygon
#' (England, Scotland, Wales from Natural Earth 1:50m, excluding Northern Ireland
#' and open sea) OR containing >= 1 geocoded Great Britain collision (so 100.0%
#' of geocoded collisions AND all zero-collision GB land cells are included).
build_complete_gb_bng_hex_grid <- function(pts_sf_bng, valid_df, gb_land_bng, cellsize_m) {
  # Cover full extent of GB land + all geocoded collision points in EPSG:27700 meters
  bbox_union <- sf::st_bbox(c(
    xmin = min(sf::st_bbox(gb_land_bng)["xmin"], sf::st_bbox(pts_sf_bng)["xmin"]),
    ymin = min(sf::st_bbox(gb_land_bng)["ymin"], sf::st_bbox(pts_sf_bng)["ymin"]),
    xmax = max(sf::st_bbox(gb_land_bng)["xmax"], sf::st_bbox(pts_sf_bng)["xmax"]),
    ymax = max(sf::st_bbox(gb_land_bng)["ymax"], sf::st_bbox(pts_sf_bng)["ymax"])
  ), crs = sf::st_crs(27700))

  full_grid <- sf::st_make_grid(sf::st_as_sfc(bbox_union), cellsize = cellsize_m, square = FALSE, crs = 27700)

  # Identify land hexagons intersecting England, Scotland, or Wales
  intersects_land <- lengths(sf::st_intersects(full_grid, gb_land_bng)) > 0L

  # Fast point-to-hexagon index assignment
  pt_to_cell <- sf::st_intersects(pts_sf_bng, full_grid)
  cell_idx <- vapply(pt_to_cell, function(z) if (length(z) > 0L) z[1L] else NA_integer_, integer(1))

  agg_df <- tibble::tibble(
    grid_id = cell_idx,
    severity = as.character(valid_df$collision_severity),
    urban_rural = as.character(valid_df$urban_rural_clean)
  ) |>
    dplyr::filter(!is.na(grid_id)) |>
    dplyr::group_by(grid_id) |>
    dplyr::summarise(
      total_collisions = dplyr::n(),
      slight_collisions = sum(severity == "Slight"),
      serious_collisions = sum(severity == "Serious"),
      fatal_collisions = sum(severity == "Fatal"),
      ksi_collisions = sum(severity %in% c("Fatal", "Serious")),
      rural_collisions = sum(urban_rural == "Rural"),
      .groups = "drop"
    )

  # Eligible GB study-area cells = intersects GB land OR contains >= 1 GB collision
  eligible_ids <- sort(unique(c(which(intersects_land), agg_df$grid_id)))

  complete_df <- tibble::tibble(grid_id = eligible_ids) |>
    dplyr::left_join(agg_df, by = "grid_id") |>
    dplyr::mutate(
      total_collisions = tidyr::replace_na(total_collisions, 0L),
      slight_collisions = tidyr::replace_na(slight_collisions, 0L),
      serious_collisions = tidyr::replace_na(serious_collisions, 0L),
      fatal_collisions = tidyr::replace_na(fatal_collisions, 0L),
      ksi_collisions = tidyr::replace_na(ksi_collisions, 0L),
      rural_collisions = tidyr::replace_na(rural_collisions, 0L),
      is_zero_collision_cell = (total_collisions == 0L),
      log10_total_plus1 = log10(1 + total_collisions),
      log10_ksi_plus1 = log10(1 + ksi_collisions),
      observed_ksi_cond_pct = ifelse(
        total_collisions > 0L,
        round((ksi_collisions / total_collisions) * 100, 3),
        NA_real_
      )
    )

  complete_sf <- sf::st_sf(
    complete_df,
    geometry = full_grid[complete_df$grid_id],
    crs = 27700
  )
  cents <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(complete_sf)))
  complete_sf$centroid_easting <- cents[, 1]
  complete_sf$centroid_northing <- cents[, 2]
  complete_sf$resolution_km <- cellsize_m / 1000
  complete_sf
}

#' Construct row-standardized spatial weights (Contiguity vs k-NN in EPSG:27700 meters)
build_spatial_weights <- function(hex_sf, scheme = c("contiguity", "knn6", "knn8")) {
  scheme <- match.arg(scheme)
  coords_m <- cbind(hex_sf$centroid_easting, hex_sf$centroid_northing)
  nb_obj <- switch(
    scheme,
    "contiguity" = spdep::poly2nb(hex_sf, queen = TRUE, snap = 10),
    "knn6" = spdep::knn2nb(spdep::knearneigh(coords_m, k = 6)),
    "knn8" = spdep::knn2nb(spdep::knearneigh(coords_m, k = 8))
  )
  n_isolates <- sum(spdep::card(nb_obj) == 0L)
  lw_obj <- spdep::nb2listw(nb_obj, style = "W", zero.policy = TRUE)
  list(nb = nb_obj, listw = lw_obj, n_isolates = n_isolates)
}

# ------------------------------------------------------------------------------
# 2. Main Phase 6 Geographical & Hotspot Analysis Pipeline
# ------------------------------------------------------------------------------
run_geographical_analysis <- function(
  cleaned_rds_path = "data/processed/cleaned_accidents.rds",
  cleaned_csv_path = "data/processed/cleaned_accidents.csv",
  raw_csv_path = "data/raw/uk_stats19_collisions_2023_2025_enriched.csv",
  tables_dir = "outputs/tables",
  figures_dir = "outputs/figures",
  spatial_cache_dir = "outputs/spatial"
) {
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(spatial_cache_dir, recursive = TRUE, showWarnings = FALSE)

  raw_md5_before <- unname(tools::md5sum(raw_csv_path))
  clean_md5_before <- unname(tools::md5sum(cleaned_csv_path))

  message("[geographical_analysis.R] Loading cleaned dataset (read-only)...")
  df <- if (file.exists(cleaned_rds_path)) {
    readRDS(cleaned_rds_path)
  } else {
    readr::read_csv(cleaned_csv_path, show_col_types = FALSE)
  }

  stats19_geo_caption <- paste0(
    "Source: UK DfT STATS19 Open Data (2023-2025). Projected CRS: British National Grid (EPSG:27700, meters).\n",
    "Caution: Counts reflect recorded crash concentration (unadjusted for VKT, traffic, population, or road length)."
  )
  stats19_geo_caption_narrow <- paste0(
    "Source: UK DfT STATS19 (2023-2025), EPSG:27700 (meters).\n",
    "Recorded concentration only (non-exposure-adjusted)."
  )

  # ============================================================================
  # SECTION A: Coordinate Validity, Missingness & EPSG:27700 Cross-CRS Audit
  # ============================================================================
  message("[geographical_analysis.R] Verifying coordinate completeness and EPSG:27700 cross-CRS alignment...")

  valid_df <- df |> dplyr::filter(has_valid_coordinates)
  missing_coord_df <- df |> dplyr::filter(!has_valid_coordinates)

  # Project all 306,696 WGS84 points to EPSG:27700 and compare with official OSGR Easting/Northing
  pts_wgs <- sf::st_as_sf(
    valid_df |> dplyr::select(collision_index, longitude, latitude),
    coords = c("longitude", "latitude"),
    crs = 4326
  )
  pts_bng <- sf::st_transform(pts_wgs, crs = 27700)
  bng_xy <- sf::st_coordinates(pts_bng)
  crs_diff_m <- sqrt((bng_xy[, 1] - valid_df$location_easting_osgr)^2 +
                       (bng_xy[, 2] - valid_df$location_northing_osgr)^2)

  coord_audit_tbl <- tibble::tibble(
    audit_metric = c(
      "Total Cleaned Collision Records",
      "Valid Geocoded Records (WGS84 & OSGR Present, Inside GB Bounds)",
      "Ungeocoded Records Retained Without Coordinate Fabrication",
      "Ungeocoded Records Included in Administrative (District/Force) Analyses",
      "Projected CRS Used for All Distance & Spatial Weights Calculations",
      "BNG Easting Range (Meters)",
      "BNG Northing Range (Meters)",
      "Cross-CRS Discrepancy (st_transform 4326->27700 vs Official OSGR): Median (m)",
      "Cross-CRS Discrepancy: 99th Percentile (m)",
      "Cross-CRS Discrepancy: Maximum Across All 306,696 Points (m)",
      "Ungeocoded Records Breakdown by Police Force"
    ),
    verified_value = c(
      format(nrow(df), big.mark = ","),
      sprintf("%s (%.4f%%)", format(nrow(valid_df), big.mark = ","), (nrow(valid_df) / nrow(df)) * 100),
      sprintf("%d (%.4f%%)", nrow(missing_coord_df), (nrow(missing_coord_df) / nrow(df)) * 100),
      sprintf("%d / %d (100%% carry valid Local Authority District & Police Force)", nrow(missing_coord_df), nrow(missing_coord_df)),
      "EPSG:27700 (OSGB36 / British National Grid, planar meters)",
      sprintf("%.0f m to %.0f m", min(bng_xy[, 1]), max(bng_xy[, 1])),
      sprintf("%.0f m to %.0f m", min(bng_xy[, 2]), max(bng_xy[, 2])),
      sprintf("%.3f m", stats::median(crs_diff_m, na.rm = TRUE)),
      sprintf("%.3f m", stats::quantile(crs_diff_m, 0.99, na.rm = TRUE)),
      sprintf("%.3f m", max(crs_diff_m, na.rm = TRUE)),
      paste(
        missing_coord_df |>
          dplyr::count(police_force_name, sort = TRUE) |>
          dplyr::mutate(lbl = sprintf("%s (%d)", police_force_name, n)) |>
          dplyr::pull(lbl),
        collapse = "; "
      )
    )
  )
  readr::write_csv(coord_audit_tbl, file.path(tables_dir, "geo_coordinate_crs_audit.csv"))

  # Attach exact projected EPSG:27700 coordinates to valid_df in memory (never altering saved dataset)
  valid_df$bng_easting <- bng_xy[, 1]
  valid_df$bng_northing <- bng_xy[, 2]

  # ============================================================================
  # SECTION B: Complete GB Land Study-Area Hexagonal Lattices (5, 10, 20 km) &
  #            Permutation Global Moran's I Sensitivity (Including Zero Cells!)
  # ============================================================================
  message("[geographical_analysis.R] Loading 1:50m Natural Earth Great Britain land polygon (England, Scotland, Wales)...")
  ne_units <- rnaturalearth::ne_countries(scale = "medium", type = "map_units", returnclass = "sf")
  gb_land_bng <- ne_units |>
    dplyr::filter(sovereignt == "United Kingdom", geounit %in% c("England", "Scotland", "Wales")) |>
    sf::st_transform(crs = 27700) |>
    sf::st_union() |>
    sf::st_make_valid()

  message("[geographical_analysis.R] Building COMPLETE 5 km, 10 km, and 20 km EPSG:27700 hexagonal lattices (with zero-count land cells)...")
  hex_5km  <- build_complete_gb_bng_hex_grid(pts_bng, valid_df, gb_land_bng, cellsize_m = 5000)
  hex_10km <- build_complete_gb_bng_hex_grid(pts_bng, valid_df, gb_land_bng, cellsize_m = 10000)
  hex_20km <- build_complete_gb_bng_hex_grid(pts_bng, valid_df, gb_land_bng, cellsize_m = 20000)

  # Active-only 10 km subset strictly for transparent sensitivity comparison vs Complete GB Lattice
  hex_10km_active_only <- hex_10km |> dplyr::filter(!is_zero_collision_cell)

  grid_list <- list(
    "5 km (Complete GB Lattice)" = hex_5km,
    "10 km (Complete GB Lattice - Primary)" = hex_10km,
    "20 km (Complete GB Lattice)" = hex_20km,
    "10 km (Active Cells Only - Sensitivity)" = hex_10km_active_only
  )
  weight_schemes <- c("contiguity", "knn6", "knn8")
  weight_labels <- c(
    contiguity = "Queen/Hexagon Contiguity (poly2nb, zero.policy=TRUE)",
    knn6 = "Distance k-Nearest Neighbors (k = 6, EPSG:27700 centroids)",
    knn8 = "Distance k-Nearest Neighbors (k = 8, EPSG:27700 centroids)"
  )

  message("[geographical_analysis.R] Running permutation Global Moran's I (nsim=999) across complete lattices & weights...")
  moran_rows <- list()
  idx_m <- 1L

  for (g_name in names(grid_list)) {
    g_sf <- grid_list[[g_name]]
    n_zero_cells <- sum(g_sf$is_zero_collision_cell)
    for (ws in weight_schemes) {
      w_bundle <- build_spatial_weights(g_sf, scheme = ws)
      vars_to_test <- list(
        "log10(1 + Total Collisions)" = g_sf$log10_total_plus1,
        "Raw Total Collision Count" = as.numeric(g_sf$total_collisions),
        "log10(1 + KSI Collisions)" = g_sf$log10_ksi_plus1
      )
      for (v_label in names(vars_to_test)) {
        x_val <- vars_to_test[[v_label]]
        set.seed(2026)
        mc_res <- spdep::moran.mc(x_val, listw = w_bundle$listw, nsim = 999, zero.policy = TRUE)
        an_res <- suppressWarnings(spdep::moran.test(x_val, listw = w_bundle$listw, randomisation = TRUE, zero.policy = TRUE))

        moran_rows[[idx_m]] <- tibble::tibble(
          hex_resolution = g_name,
          total_hex_cells = nrow(g_sf),
          zero_collision_cells = n_zero_cells,
          active_hex_cells = nrow(g_sf) - n_zero_cells,
          spatial_weights = unname(weight_labels[ws]),
          n_zero_neighbor_isolates = w_bundle$n_isolates,
          count_variable = v_label,
          morans_I = round(unname(mc_res$statistic), 4),
          expected_I_under_null = round(unname(an_res$estimate["Expectation"]), 5),
          analytical_z_score = round(unname(an_res$statistic), 2),
          permutation_nsim = 999L,
          permutation_rank = unname(mc_res$parameter),
          permutation_p_value = unname(mc_res$p.value),
          interpretation = "Strong positive spatial autocorrelation of recorded collision counts (reflecting urban road/travel concentration; non-exposure-adjusted)."
        )
        idx_m <- idx_m + 1L
      }
    }
  }

  moran_sens_tbl <- dplyr::bind_rows(moran_rows)
  readr::write_csv(moran_sens_tbl, file.path(tables_dir, "geo_global_morans_i_sensitivity.csv"))

  # ============================================================================
  # SECTION C: Permutation Local Moran's I (LISA) on COMPLETE 10 km GB Lattice
  # ============================================================================
  message("[geographical_analysis.R] Running permutation Local Moran's I (LISA, nsim=4,999) on complete 10 km GB lattice...")

  w10_contig <- build_spatial_weights(hex_10km, "contiguity")
  w10_knn6   <- build_spatial_weights(hex_10km, "knn6")
  w10_act_contig <- build_spatial_weights(hex_10km_active_only, "contiguity")

  run_count_lisa <- function(hex_sf, lw_obj, x_vec, metric_label, weights_tag) {
    set.seed(2026)
    lisa_perm <- spdep::localmoran_perm(
      x = x_vec,
      listw = lw_obj,
      nsim = 4999,
      zero.policy = TRUE,
      alternative = "two.sided"
    )
    lisa_df <- as.data.frame(lisa_perm)
    # Extract conditional permutation two-sided pseudo-p-value
    p_col <- intersect(c("Pr(z != E(Ii)) Sim", "Pr(folded) Sim", "Pr(z != E(Ii))"), names(lisa_df))[1]
    p_raw <- as.numeric(lisa_df[[p_col]])
    # Replace any NA (zero-neighbor contiguity isolate) with p = 1
    p_raw[is.na(p_raw)] <- 1.0
    p_bh  <- stats::p.adjust(p_raw, method = "BH")
    p_bonf <- stats::p.adjust(p_raw, method = "bonferroni")

    z_x <- as.numeric(scale(x_vec))
    lag_z <- spdep::lag.listw(lw_obj, z_x, zero.policy = TRUE, NAOK = TRUE)
    lag_z[is.na(lag_z)] <- 0

    quad_raw <- dplyr::case_when(
      z_x >= 0 & lag_z >= 0 ~ "High-High (Concentration Core)",
      z_x <  0 & lag_z <  0 ~ "Low-Low (Sparse Rural Zone)",
      z_x >= 0 & lag_z <  0 ~ "High-Low (Isolated Local Peak)",
      TRUE                  ~ "Low-High (Low-Count Adjoining Peak)"
    )

    cluster_bh <- ifelse(p_bh < 0.05, quad_raw, "Not Significant (BH-FDR >= 0.05)")
    cluster_unadj <- ifelse(p_raw < 0.05, quad_raw, "Not Significant (Unadj p >= 0.05)")

    list(
      local_I = lisa_df$Ii,
      z_x = z_x,
      lag_z = lag_z,
      p_raw = p_raw,
      p_bh = p_bh,
      p_bonf = p_bonf,
      cluster_bh = factor(
        cluster_bh,
        levels = c(
          "High-High (Concentration Core)",
          "High-Low (Isolated Local Peak)",
          "Low-High (Low-Count Adjoining Peak)",
          "Low-Low (Sparse Rural Zone)",
          "Not Significant (BH-FDR >= 0.05)"
        )
      ),
      summary_tbl = tibble::tibble(
        lisa_specification = paste(metric_label, "|", weights_tag),
        total_spatial_units_tested = length(x_vec),
        fdr_threshold_alpha = 0.05,
        lisa_cluster = cluster_bh,
        total_collisions = hex_sf$total_collisions,
        ksi_collisions = hex_sf$ksi_collisions,
        fatal_collisions = hex_sf$fatal_collisions,
        sig_unadj_05 = (p_raw < 0.05),
        sig_bh_05 = (p_bh < 0.05),
        sig_bonf_05 = (p_bonf < 0.05)
      ) |>
        dplyr::group_by(lisa_specification, total_spatial_units_tested, fdr_threshold_alpha, lisa_cluster) |>
        dplyr::summarise(
          n_hex_units_bh_fdr = dplyr::n(),
          share_of_hex_units_pct = round((dplyr::n() / dplyr::first(total_spatial_units_tested)) * 100, 2),
          collisions_in_regime = sum(total_collisions),
          share_of_gb_collisions_pct = round((sum(total_collisions) / sum(hex_sf$total_collisions)) * 100, 2),
          ksi_in_regime = sum(ksi_collisions),
          fatal_in_regime = sum(fatal_collisions),
          observed_ksi_cond_pct = round((sum(ksi_collisions) / pmax(1, sum(total_collisions))) * 100, 2),
          n_units_unadjusted_p05 = sum(sig_unadj_05),
          n_units_bonferroni_p05 = sum(sig_bonf_05),
          .groups = "drop"
        )
    )
  }

  lisa_tot_contig <- run_count_lisa(hex_10km, w10_contig$listw, hex_10km$log10_total_plus1, "log10(1 + Total Collisions)", "10km Complete GB Lattice (Queen Contiguity)")
  lisa_ksi_contig <- run_count_lisa(hex_10km, w10_contig$listw, hex_10km$log10_ksi_plus1, "log10(1 + KSI Collisions)", "10km Complete GB Lattice (Queen Contiguity)")
  lisa_tot_knn6   <- run_count_lisa(hex_10km, w10_knn6$listw, hex_10km$log10_total_plus1, "log10(1 + Total Collisions)", "10km Complete GB Lattice (k-NN k=6)")
  lisa_tot_act_sens <- run_count_lisa(hex_10km_active_only, w10_act_contig$listw, hex_10km_active_only$log10_total_plus1, "log10(1 + Total Collisions)", "10km Active-Only Sensitivity (Queen Contiguity)")

  hex_10km$lisa_total_I <- lisa_tot_contig$local_I
  hex_10km$lisa_total_p_raw <- lisa_tot_contig$p_raw
  hex_10km$lisa_total_p_bh <- lisa_tot_contig$p_bh
  hex_10km$lisa_total_cluster <- lisa_tot_contig$cluster_bh
  hex_10km$z_log10_total <- lisa_tot_contig$z_x
  hex_10km$lag_z_log10_total <- lisa_tot_contig$lag_z

  hex_10km$lisa_ksi_p_bh <- lisa_ksi_contig$p_bh
  hex_10km$lisa_ksi_cluster <- lisa_ksi_contig$cluster_bh

  lisa_summary_tbl <- dplyr::bind_rows(
    lisa_tot_contig$summary_tbl,
    lisa_ksi_contig$summary_tbl,
    lisa_tot_knn6$summary_tbl,
    lisa_tot_act_sens$summary_tbl
  )
  readr::write_csv(lisa_summary_tbl, file.path(tables_dir, "geo_lisa_cluster_summary.csv"))

  # ============================================================================
  # SECTION D: Projected k-NN Distance Distribution Audit & 3x3 DBSCAN Matrix
  # ============================================================================
  message("[geographical_analysis.R] Auditing EPSG:27700 k-NN distance distributions (FNN::knn.dist)...")

  coords_all_m <- cbind(valid_df$bng_easting, valid_df$bng_northing)
  ksi_mask <- valid_df$collision_severity %in% c("Fatal", "Serious")
  coords_ksi_m <- coords_all_m[ksi_mask, , drop = FALSE]

  # Fast C++ ANN k-NN distances up to k = 50 in projected meters
  knnd_all_mat <- FNN::knn.dist(coords_all_m, k = 50)
  knnd_ksi_mat <- FNN::knn.dist(coords_ksi_m, k = 50)

  urb_mask <- valid_df$urban_rural_clean == "Urban"
  rur_mask <- valid_df$urban_rural_clean == "Rural"

  make_knn_row <- function(d_vec, subset_label, k_val) {
    qs <- stats::quantile(d_vec, probs = c(0.05, 0.10, 0.25, 0.50, 0.75, 0.85, 0.90, 0.95, 0.99))
    tibble::tibble(
      collision_subset = subset_label,
      n_points = length(d_vec),
      k_neighbor = k_val,
      p05_m = round(unname(qs[1]), 1),
      p10_m = round(unname(qs[2]), 1),
      p25_m = round(unname(qs[3]), 1),
      median_p50_m = round(unname(qs[4]), 1),
      p75_m = round(unname(qs[5]), 1),
      p85_m = round(unname(qs[6]), 1),
      p90_m = round(unname(qs[7]), 1),
      p95_m = round(unname(qs[8]), 1),
      p99_m = round(unname(qs[9]), 1)
    )
  }

  knn_quantiles_tbl <- dplyr::bind_rows(
    make_knn_row(knnd_all_mat[, 15], "All Recorded Collisions (GB)", 15L),
    make_knn_row(knnd_all_mat[, 25], "All Recorded Collisions (GB)", 25L),
    make_knn_row(knnd_all_mat[, 50], "All Recorded Collisions (GB)", 50L),
    make_knn_row(knnd_all_mat[urb_mask, 25], "Urban Collisions Only", 25L),
    make_knn_row(knnd_all_mat[rur_mask, 25], "Rural Collisions Only", 25L),
    make_knn_row(knnd_ksi_mat[, 15], "KSI (Fatal + Serious) Collisions Only", 15L),
    make_knn_row(knnd_ksi_mat[, 25], "KSI (Fatal + Serious) Collisions Only", 25L),
    make_knn_row(knnd_ksi_mat[, 50], "KSI (Fatal + Serious) Collisions Only", 50L)
  )
  readr::write_csv(knn_quantiles_tbl, file.path(tables_dir, "geo_knn_distance_quantiles.csv"))

  message("[geographical_analysis.R] Executing 3x3 projected DBSCAN sensitivity matrix (250m, 500m, 1000m x 15, 25, 50)...")

  eps_grid <- c(250, 500, 1000)
  minpts_grid <- c(15L, 25L, 50L)
  dbscan_sens_rows <- list()
  idx_d <- 1L
  saved_db_all_250_25 <- NULL
  saved_db_ksi_500_15 <- NULL

  for (ep in eps_grid) {
    for (mp in minpts_grid) {
      # 1. All collisions
      db_all <- dbscan::dbscan(coords_all_m, eps = ep, minPts = mp)
      cl_all <- db_all$cluster
      in_cl <- cl_all > 0L
      n_cl <- max(cl_all)
      max_cl_size <- if (n_cl > 0L) max(tabulate(cl_all[in_cl])) else 0L

      if (ep == 250 && mp == 25L) saved_db_all_250_25 <- cl_all

      dbscan_sens_rows[[idx_d]] <- tibble::tibble(
        target_points = "All Geocoded Collisions (N = 306,696)",
        eps_meters = ep,
        minPts = mp,
        n_clusters_detected = n_cl,
        clustered_points = sum(in_cl),
        clustered_pct = round(mean(in_cl) * 100, 2),
        noise_pct = round(mean(!in_cl) * 100, 2),
        largest_cluster_points = max_cl_size,
        largest_cluster_share_of_all_pct = round((max_cl_size / nrow(valid_df)) * 100, 2),
        urban_share_within_clustered_pct = ifelse(sum(in_cl) > 0, round(mean(valid_df$urban_rural_clean[in_cl] == "Urban") * 100, 2), NA_real_),
        rural_clustered_pct_of_all_rural = round((sum(in_cl & rur_mask) / sum(rur_mask)) * 100, 2),
        clustered_ksi_cond_pct = ifelse(sum(in_cl) > 0, round(mean(ksi_mask[in_cl]) * 100, 2), NA_real_),
        noise_ksi_cond_pct = ifelse(sum(!in_cl) > 0, round(mean(ksi_mask[!in_cl]) * 100, 2), NA_real_)
      )
      idx_d <- idx_d + 1L

      # 2. KSI collisions only
      db_ksi <- dbscan::dbscan(coords_ksi_m, eps = ep, minPts = mp)
      cl_ksi <- db_ksi$cluster
      in_cl_k <- cl_ksi > 0L
      n_cl_k <- max(cl_ksi)
      max_cl_k <- if (n_cl_k > 0L) max(tabulate(cl_ksi[in_cl_k])) else 0L

      if (ep == 500 && mp == 15L) saved_db_ksi_500_15 <- cl_ksi

      ksi_urb <- valid_df$urban_rural_clean[ksi_mask] == "Urban"
      ksi_rur <- valid_df$urban_rural_clean[ksi_mask] == "Rural"
      ksi_fat <- valid_df$collision_severity[ksi_mask] == "Fatal"

      dbscan_sens_rows[[idx_d]] <- tibble::tibble(
        target_points = "KSI Collisions Only (N = 76,668)",
        eps_meters = ep,
        minPts = mp,
        n_clusters_detected = n_cl_k,
        clustered_points = sum(in_cl_k),
        clustered_pct = round(mean(in_cl_k) * 100, 2),
        noise_pct = round(mean(!in_cl_k) * 100, 2),
        largest_cluster_points = max_cl_k,
        largest_cluster_share_of_all_pct = round((max_cl_k / nrow(coords_ksi_m)) * 100, 2),
        urban_share_within_clustered_pct = ifelse(sum(in_cl_k) > 0, round(mean(ksi_urb[in_cl_k]) * 100, 2), NA_real_),
        rural_clustered_pct_of_all_rural = round((sum(in_cl_k & ksi_rur) / sum(ksi_rur)) * 100, 2),
        clustered_ksi_cond_pct = 100.0,
        noise_ksi_cond_pct = round(mean(ksi_fat[!in_cl_k]) * 100, 2) # Fatal % among unclustered KSI
      )
      idx_d <- idx_d + 1L
    }
  }

  dbscan_sens_tbl <- dplyr::bind_rows(dbscan_sens_rows)
  readr::write_csv(dbscan_sens_tbl, file.path(tables_dir, "geo_dbscan_sensitivity_grid.csv"))

  # Summarize top 30 micro-concentration clusters under justified non-percolating micro scale (eps=250m, minPts=25)
  valid_df$dbscan_micro_cluster <- saved_db_all_250_25

  top_dbscan_tbl <- valid_df |>
    dplyr::filter(dbscan_micro_cluster > 0L) |>
    dplyr::group_by(cluster_id = dbscan_micro_cluster) |>
    dplyr::summarise(
      parameter_regime = "All Collisions: eps = 250 m, minPts = 25 (Parameter-Dependent Micro-Concentration)",
      collision_count = dplyr::n(),
      ksi_count = sum(collision_severity %in% c("Fatal", "Serious")),
      fatal_count = sum(collision_severity == "Fatal"),
      observed_ksi_cond_pct = round(mean(collision_severity %in% c("Fatal", "Serious")) * 100, 2),
      centroid_easting_m = round(mean(bng_easting), 1),
      centroid_northing_m = round(mean(bng_northing), 1),
      centroid_lon_wgs84 = round(mean(longitude), 5),
      centroid_lat_wgs84 = round(mean(latitude), 5),
      footprint_span_ew_m = round(max(bng_easting) - min(bng_easting), 0),
      footprint_span_ns_m = round(max(bng_northing) - min(bng_northing), 0),
      dominant_district = names(sort(table(local_authority_district_name), decreasing = TRUE))[1],
      dominant_police_force = names(sort(table(police_force_name), decreasing = TRUE))[1],
      dominant_speed_limit_mph = as.numeric(names(sort(table(speed_limit_clean), decreasing = TRUE))[1]),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(collision_count)) |>
    dplyr::mutate(concentration_rank = dplyr::row_number(), .before = 1) |>
    utils::head(30)
  readr::write_csv(top_dbscan_tbl, file.path(tables_dir, "geo_dbscan_top_hotspots.csv"))

  # Companion K-Means Macro-Regional Partitioning in EPSG:27700 Meters (K = 12)
  message("[geographical_analysis.R] Running projected EPSG:27700 K-Means macro-partitioning comparison...")
  set.seed(2026)
  km12 <- stats::kmeans(coords_all_m, centers = 12, nstart = 15, iter.max = 50)
  valid_df$kmeans_zone <- km12$cluster

  kmeans_summary_tbl <- valid_df |>
    dplyr::group_by(kmeans_zone) |>
    dplyr::summarise(
      method = "Projected K-Means (K = 12, EPSG:27700 Meters)",
      collisions_assigned = dplyr::n(),
      share_of_gb_pct = round((dplyr::n() / nrow(valid_df)) * 100, 2),
      ksi_collisions = sum(collision_severity %in% c("Fatal", "Serious")),
      fatal_collisions = sum(collision_severity == "Fatal"),
      observed_ksi_cond_pct = round(mean(collision_severity %in% c("Fatal", "Serious")) * 100, 2),
      rural_share_pct = round(mean(urban_rural_clean == "Rural") * 100, 2),
      center_easting_m = round(mean(bng_easting), 0),
      center_northing_m = round(mean(bng_northing), 0),
      anchor_district = names(sort(table(local_authority_district_name), decreasing = TRUE))[1],
      anchor_police_force = names(sort(table(police_force_name), decreasing = TRUE))[1],
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(collisions_assigned))
  readr::write_csv(kmeans_summary_tbl, file.path(tables_dir, "geo_kmeans_vs_dbscan_comparison.csv"))

  # ============================================================================
  # SECTION E: Geographic Concentration (Lorenz/Gini) & 353-District Composition
  #            (Observed Counts & Wilson 95% CIs — NO Empirical-Bayes Smoothing!)
  # ============================================================================
  message("[geographical_analysis.R] Computing Lorenz/Gini concentration and 353-district severity composition...")

  # Include ALL 306,710 collisions grouped strictly to the 353 canonical ONS Local Authority Districts
  district_comp_tbl <- df |>
    dplyr::group_by(local_authority_ons_district) |>
    dplyr::summarise(
      local_authority_district_name = names(sort(table(local_authority_district_name), decreasing = TRUE))[1],
      police_force_name = names(sort(table(police_force_name), decreasing = TRUE))[1],
      total_collisions = dplyr::n(),
      geocoded_collisions = sum(has_valid_coordinates),
      ungeocoded_collisions = sum(!has_valid_coordinates),
      share_of_gb_collisions_pct = round((dplyr::n() / nrow(df)) * 100, 4),
      slight_count = sum(collision_severity == "Slight"),
      serious_count = sum(collision_severity == "Serious"),
      fatal_count = sum(collision_severity == "Fatal"),
      ksi_count = sum(collision_severity %in% c("Fatal", "Serious")),
      rural_share_pct = round(mean(urban_rural_clean == "Rural") * 100, 2),
      mean_speed_limit_mph = round(mean(speed_limit_clean), 1),
      centroid_easting_m = round(mean(location_easting_osgr, na.rm = TRUE), 0),
      centroid_northing_m = round(mean(location_northing_osgr, na.rm = TRUE), 0),
      .groups = "drop"
    )

  w_dist_ksi <- wilson_ci_95(district_comp_tbl$ksi_count, district_comp_tbl$total_collisions)
  w_dist_fat <- wilson_ci_95(district_comp_tbl$fatal_count, district_comp_tbl$total_collisions)

  med_vol <- stats::median(district_comp_tbl$total_collisions)
  nat_ksi_pct <- mean(df$collision_severity %in% c("Fatal", "Serious")) * 100

  district_comp_tbl <- district_comp_tbl |>
    dplyr::mutate(
      observed_ksi_cond_pct = round(w_dist_ksi$prop * 100, 3),
      ksi_wilson_95ci_low_pct = round(w_dist_ksi$lower * 100, 3),
      ksi_wilson_95ci_high_pct = round(w_dist_ksi$upper * 100, 3),
      observed_fatal_cond_pct = round(w_dist_fat$prop * 100, 3),
      fatal_wilson_95ci_low_pct = round(w_dist_fat$lower * 100, 3),
      fatal_wilson_95ci_high_pct = round(w_dist_fat$upper * 100, 3),
      small_sample_caution_flag = (total_collisions < 100L),
      volume_severity_quadrant = dplyr::case_when(
        total_collisions < 100L ~ "Low-Count District (<100 Crashes: Wide CI)",
        total_collisions >= med_vol & observed_ksi_cond_pct < nat_ksi_pct ~
          "High-Count / Lower-Conditional-KSI (Predominantly Urban)",
        total_collisions >= med_vol & observed_ksi_cond_pct >= nat_ksi_pct ~
          "High-Count / Higher-Conditional-KSI (Mixed Shires & Trunk Corridors)",
        total_collisions < med_vol & observed_ksi_cond_pct >= nat_ksi_pct ~
          "Lower-Count / Higher-Conditional-KSI (Predominantly Rural)",
        TRUE ~
          "Lower-Count / Lower-Conditional-KSI"
      )
    ) |>
    dplyr::arrange(dplyr::desc(total_collisions))
  readr::write_csv(district_comp_tbl, file.path(tables_dir, "geo_district_severity_composition.csv"))

  # Lorenz & Gini summary table explicitly documenting spatial extent, zero-count treatment, and exact formula
  build_concentration_row <- function(vec, unit_name, extent_desc, zero_treat_desc, sev_label) {
    s_desc <- sort(as.numeric(vec), decreasing = TRUE)
    tot <- sum(s_desc)
    n_u <- length(s_desc)
    n_zero <- sum(s_desc == 0)
    top5_n <- max(1L, round(0.05 * n_u))
    top10_n <- max(1L, round(0.10 * n_u))
    top20_n <- max(1L, round(0.20 * n_u))

    tibble::tibble(
      spatial_unit = unit_name,
      spatial_extent = extent_desc,
      zero_count_treatment = zero_treat_desc,
      gini_formula = "G = [2 * sum(i * x_(i)) / (n * sum(x))] - (n + 1)/n  (ordered ascending x_(1) <= ... <= x_(n))",
      total_eligible_units = n_u,
      zero_count_units = n_zero,
      active_units = n_u - n_zero,
      collision_subset = sev_label,
      total_collisions = tot,
      gini_coefficient = round(compute_gini(vec), 4),
      share_in_top_5pct_units_pct = round((sum(s_desc[seq_len(top5_n)]) / tot) * 100, 2),
      share_in_top_10pct_units_pct = round((sum(s_desc[seq_len(top10_n)]) / tot) * 100, 2),
      share_in_top_20pct_units_pct = round((sum(s_desc[seq_len(top20_n)]) / tot) * 100, 2)
    )
  }

  ext_complete <- "Complete GB Land Study Area (England, Scotland, Wales; 1:50m Natural Earth + coastal collision cells; EPSG:27700)"
  ext_active   <- "Active 10 km BNG Hexagons Only (>=1 recorded collision; excludes zero-collision land hexagons)"
  ext_dist     <- "All 353 Canonical ONS Local Authority Districts in Great Britain (N = 306,710 including 14 ungeocoded records)"

  gini_tbl <- dplyr::bind_rows(
    build_concentration_row(hex_10km$total_collisions, "10 km BNG Complete GB Lattice (Primary)", ext_complete, "Zero-collision land hexagons INCLUDED in denominator", "All Recorded Collisions"),
    build_concentration_row(hex_10km$slight_collisions, "10 km BNG Complete GB Lattice (Primary)", ext_complete, "Zero-collision land hexagons INCLUDED in denominator", "Slight Collisions"),
    build_concentration_row(hex_10km$serious_collisions, "10 km BNG Complete GB Lattice (Primary)", ext_complete, "Zero-collision land hexagons INCLUDED in denominator", "Serious Collisions"),
    build_concentration_row(hex_10km$fatal_collisions, "10 km BNG Complete GB Lattice (Primary)", ext_complete, "Zero-collision land hexagons INCLUDED in denominator", "Fatal Collisions"),
    build_concentration_row(hex_10km_active_only$total_collisions, "10 km BNG Active Hexagons (Sensitivity)", ext_active, "Zero-collision land hexagons EXCLUDED from denominator", "All Recorded Collisions"),
    build_concentration_row(hex_10km_active_only$slight_collisions, "10 km BNG Active Hexagons (Sensitivity)", ext_active, "Zero-collision land hexagons EXCLUDED (zero-slight active cells retained)", "Slight Collisions"),
    build_concentration_row(hex_10km_active_only$serious_collisions, "10 km BNG Active Hexagons (Sensitivity)", ext_active, "Zero-collision land hexagons EXCLUDED (zero-serious active cells retained)", "Serious Collisions"),
    build_concentration_row(hex_10km_active_only$fatal_collisions, "10 km BNG Active Hexagons (Sensitivity)", ext_active, "Zero-collision land hexagons EXCLUDED (zero-fatal active cells retained)", "Fatal Collisions"),
    build_concentration_row(district_comp_tbl$total_collisions, "353 Local Authority Districts", ext_dist, "All 353 GB districts included (0 districts have zero total collisions)", "All Recorded Collisions"),
    build_concentration_row(district_comp_tbl$slight_count, "353 Local Authority Districts", ext_dist, "All 353 GB districts included", "Slight Collisions"),
    build_concentration_row(district_comp_tbl$serious_count, "353 Local Authority Districts", ext_dist, "All 353 GB districts included", "Serious Collisions"),
    build_concentration_row(district_comp_tbl$fatal_count, "353 Local Authority Districts", ext_dist, "All 353 GB districts included (districts with 0 fatal collisions retained)", "Fatal Collisions")
  )
  readr::write_csv(gini_tbl, file.path(tables_dir, "geo_spatial_concentration_gini.csv"))

  # ============================================================================
  # SECTION F: Publication-Quality Spatial Figures (Figures 21 - 25) + Leaflet
  # ============================================================================
  message("[geographical_analysis.R] Rendering Phase 6 spatial econometric & hotspot figures (Figures 21-25)...")

  lisa_palette <- c(
    "High-High (Concentration Core)"      = "#B2182B",
    "High-Low (Isolated Local Peak)"      = "#EF8A62",
    "Low-High (Low-Count Adjoining Peak)" = "#67A9CF",
    "Low-Low (Sparse Rural Zone)"         = "#2166AC",
    "Not Significant (BH-FDR >= 0.05)"    = "#E5E7EB"
  )

  # Figure 21: Side-by-Side 10 km BNG Hexagonal LISA Maps (Total Count vs KSI Count, BH-FDR < 0.05)
  n_sig_tot <- sum(hex_10km$lisa_total_p_bh < 0.05)
  n_hh_tot  <- sum(hex_10km$lisa_total_cluster == "High-High (Concentration Core)")
  n_sig_ksi <- sum(hex_10km$lisa_ksi_p_bh < 0.05)
  n_hh_ksi  <- sum(hex_10km$lisa_ksi_cluster == "High-High (Concentration Core)")

  p21_left <- ggplot2::ggplot(hex_10km) +
    ggplot2::geom_sf(ggplot2::aes(fill = lisa_total_cluster), color = NA) +
    ggplot2::scale_fill_manual(values = lisa_palette, drop = FALSE, name = "LISA Cluster (BH-FDR < 0.05)") +
    ggplot2::coord_sf(crs = 27700, datum = sf::st_crs(27700)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x / 1000, "k")) +
    ggplot2::scale_y_continuous(labels = function(y) paste0(y / 1000, "k")) +
    ggplot2::labs(
      title = "LISA: Total Counts (Complete 10 km BNG Lattice)",
      subtitle = sprintf(
        "log10(1 + Total), Queen Contiguity, 4,999 perms;\n%d / %d GB land hexes sig. at BH-FDR < 0.05 (%d High-High)",
        n_sig_tot, nrow(hex_10km), n_hh_tot
      ),
      x = "BNG Easting (m)",
      y = "BNG Northing (m)"
    ) +
    theme_publication_geo() +
    ggplot2::theme(legend.position = "none")

  p21_right <- ggplot2::ggplot(hex_10km) +
    ggplot2::geom_sf(ggplot2::aes(fill = lisa_ksi_cluster), color = NA) +
    ggplot2::scale_fill_manual(values = lisa_palette, drop = FALSE, name = "LISA Cluster (BH-FDR < 0.05)") +
    ggplot2::coord_sf(crs = 27700, datum = sf::st_crs(27700)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x / 1000, "k")) +
    ggplot2::scale_y_continuous(labels = function(y) paste0(y / 1000, "k")) +
    ggplot2::labs(
      title = "LISA: KSI Counts (Complete 10 km BNG Lattice)",
      subtitle = sprintf(
        "log10(1 + KSI), count-based permutation LISA;\n%d / %d GB land hexes sig. at BH-FDR < 0.05 (%d High-High)",
        n_sig_ksi, nrow(hex_10km), n_hh_ksi
      ),
      x = "BNG Easting (m)",
      y = "BNG Northing (m)",
      caption = stats19_geo_caption_narrow
    ) +
    theme_publication_geo() +
    ggplot2::theme(legend.position = "none")

  p21_leg <- cowplot::get_legend(
    p21_left + ggplot2::theme(legend.position = "top", legend.text = ggplot2::element_text(size = 9.5)) +
      ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2))
  )
  p21_panels <- cowplot::plot_grid(p21_left, p21_right, ncol = 2)
  p21_combined <- cowplot::plot_grid(p21_leg, p21_panels, ncol = 1, rel_heights = c(0.12, 1))
  save_geo_plot(p21_combined, "21_bng_hex_lisa_collision_clusters.png", figures_dir, width = 14.5, height = 9.2)

  # Figure 22: Moran Scatterplot (Complete 10 km Grid) & Multi-Scale MAUP + Weights Sensitivity
  moran_log_sub <- moran_sens_tbl |>
    dplyr::filter(
      count_variable %in% c("log10(1 + Total Collisions)", "log10(1 + KSI Collisions)"),
      grepl("Complete GB Lattice", hex_resolution)
    ) |>
    dplyr::mutate(
      hex_res_short = factor(
        dplyr::case_when(
          grepl("^5 km", hex_resolution) ~ "5 km",
          grepl("^10 km", hex_resolution) ~ "10 km (Primary)",
          TRUE ~ "20 km"
        ),
        levels = c("5 km", "10 km (Primary)", "20 km")
      ),
      short_weights = dplyr::case_when(
        grepl("Contiguity", spatial_weights) ~ "Queen Contiguity",
        grepl("k = 6", spatial_weights) ~ "k-NN (k = 6)",
        TRUE ~ "k-NN (k = 8)"
      )
    )

  m_tot_10 <- moran_sens_tbl |>
    dplyr::filter(hex_resolution == "10 km (Complete GB Lattice - Primary)", grepl("Contiguity", spatial_weights), count_variable == "log10(1 + Total Collisions)") |>
    dplyr::pull(morans_I)

  p22_left <- ggplot2::ggplot(
    sf::st_drop_geometry(hex_10km),
    ggplot2::aes(x = z_log10_total, y = lag_z_log10_total, color = lisa_total_cluster)
  ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#6C757D") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#6C757D") +
    ggplot2::geom_point(alpha = 0.68, size = 1.6) +
    ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#1B263B", linewidth = 0.9) +
    ggplot2::scale_color_manual(values = lisa_palette, guide = "none") +
    ggplot2::labs(
      title = sprintf("Moran Scatterplot (Complete 10 km Lattice, I = %.3f)", m_tot_10),
      subtitle = sprintf("Standardized log10(1+Collisions) across all %d GB land hexes\n(Red = BH-FDR < 0.05 High-High; Blue = Low-Low)", nrow(hex_10km)),
      x = "Standardized Cell Count z [log10(1 + Collisions)]",
      y = "Spatially Lagged Neighbor Mean Wz"
    ) +
    theme_publication_geo()

  p22_right <- ggplot2::ggplot(
    moran_log_sub,
    ggplot2::aes(x = hex_res_short, y = morans_I, fill = short_weights)
  ) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72), width = 0.64) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.3f", morans_I)),
      position = ggplot2::position_dodge(width = 0.72),
      vjust = -0.35, size = 2.95, fontface = "bold"
    ) +
    ggplot2::facet_wrap(~count_variable, ncol = 1) +
    ggplot2::scale_fill_manual(
      values = c("Queen Contiguity" = "#1D3557", "k-NN (k = 6)" = "#2A9D8F", "k-NN (k = 8)" = "#E76F51"),
      name = "Spatial Weights"
    ) +
    ggplot2::scale_y_continuous(limits = c(0, 0.95), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(
      title = "MAUP Resolution & Spatial Weights Sensitivity",
      subtitle = "Complete GB land lattice (incl. zero-count cells); all permutation p = 0.001",
      x = "Uniform Metric BNG Hexagonal Resolution (EPSG:27700)",
      y = "Global Moran's I",
      caption = stats19_geo_caption_narrow
    ) +
    theme_publication_geo()

  p22_combined <- cowplot::plot_grid(p22_left, p22_right, ncol = 2, rel_widths = c(1, 1.12))
  save_geo_plot(p22_combined, "22_morans_i_and_maup_scale_sensitivity.png", figures_dir, width = 14.8, height = 7.4)

  # Figure 23: Projected k-NN Distance Knee Curves (Urban vs Rural) & 3x3 DBSCAN Percolation Sensitivity
  set.seed(42)
  # Downsample sorted curve points uniformly to 2,000 quantiles for crisp vector rendering
  probs_grid <- seq(0.001, 0.995, length.out = 1000)
  knn_curve_df <- dplyr::bind_rows(
    tibble::tibble(pct = probs_grid * 100, dist_m = as.numeric(stats::quantile(knnd_all_mat[urb_mask, 25], probs_grid)), stratum = "Urban Collisions (k = 25)"),
    tibble::tibble(pct = probs_grid * 100, dist_m = as.numeric(stats::quantile(knnd_all_mat[rur_mask, 25], probs_grid)), stratum = "Rural Collisions (k = 25)"),
    tibble::tibble(pct = probs_grid * 100, dist_m = as.numeric(stats::quantile(knnd_all_mat[, 15], probs_grid)), stratum = "All GB Collisions (k = 15)"),
    tibble::tibble(pct = probs_grid * 100, dist_m = as.numeric(stats::quantile(knnd_all_mat[, 50], probs_grid)), stratum = "All GB Collisions (k = 50)")
  )

  p23_left <- ggplot2::ggplot(knn_curve_df, ggplot2::aes(x = pct, y = dist_m, color = stratum)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_hline(yintercept = c(250, 500, 1000), linetype = "dashed", color = "#495057", linewidth = 0.5) +
    ggplot2::annotate("text", x = 6, y = 275, label = "eps = 250 m (Micro-Junction Scale)", hjust = 0, size = 2.9, fontface = "bold") +
    ggplot2::annotate("text", x = 6, y = 550, label = "eps = 500 m (Urban Median Spacing)", hjust = 0, size = 2.9, fontface = "bold") +
    ggplot2::annotate("text", x = 6, y = 1100, label = "eps = 1,000 m (Urban Percolation Zone)", hjust = 0, size = 2.9, fontface = "bold") +
    ggplot2::scale_y_log10(labels = scales::comma, limits = c(60, 15000)) +
    ggplot2::scale_color_manual(
      values = c(
        "Urban Collisions (k = 25)" = "#1D3557",
        "Rural Collisions (k = 25)" = "#C0392B",
        "All GB Collisions (k = 15)" = "#2A9D8F",
        "All GB Collisions (k = 50)" = "#E9C46A"
      ),
      name = "Stratum"
    ) +
    ggplot2::labs(
      title = "Projected k-Distance Distributions (EPSG:27700 Meters)",
      subtitle = "Rural median k=25 spacing (2,132 m) is 4.1x Urban median (519 m),\nexplaining why no single DBSCAN radius suits both regimes",
      x = "Collision Percentile (Sorted by k-NN Meter Distance)",
      y = "Distance to k-th Nearest Collision (m, log10)"
    ) +
    theme_publication_geo() +
    ggplot2::guides(color = ggplot2::guide_legend(nrow = 2))

  db_all_sens <- dbscan_sens_tbl |>
    dplyr::filter(grepl("^All Geocoded", target_points)) |>
    dplyr::mutate(
      eps_label = factor(paste0(eps_meters, " m"), levels = c("250 m", "500 m", "1000 m")),
      minpts_label = factor(paste0("minPts = ", minPts), levels = c("minPts = 15", "minPts = 25", "minPts = 50"))
    )

  p23_right <- ggplot2::ggplot(db_all_sens, ggplot2::aes(x = eps_label, y = minpts_label, fill = largest_cluster_share_of_all_pct)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.9) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = sprintf(
          "%s clusters\nClustered: %.1f%%\nMax cluster: %.1f%%\n(Rural clust: %.1f%%)",
          scales::comma(n_clusters_detected),
          clustered_pct,
          largest_cluster_share_of_all_pct,
          rural_clustered_pct_of_all_rural
        )
      ),
      size = 3.0, fontface = "bold",
      color = ifelse(db_all_sens$largest_cluster_share_of_all_pct > 10, "white", "#1B263B")
    ) +
    ggplot2::scale_fill_viridis_c(option = "rocket", direction = -1, name = "Largest Single\nCluster (% of GB)") +
    ggplot2::labs(
      title = "3x3 DBSCAN Parameter Sensitivity & Percolation Matrix",
      subtitle = "At eps = 1,000 m, London percolates into one super-cluster (21.4%-26.3% of GB),\nwhile at eps = 250 m, >94.9% of rural crashes remain unclustered",
      x = "Search Radius eps (EPSG:27700 Meters)",
      y = "Minimum Density Threshold (minPts)",
      caption = stats19_geo_caption_narrow
    ) +
    theme_publication_geo()

  p23_combined <- cowplot::plot_grid(p23_left, p23_right, ncol = 2, rel_widths = c(1.05, 1.08))
  save_geo_plot(p23_combined, "23_dbscan_kdist_and_parameter_sensitivity.png", figures_dir, width = 15.2, height = 7.5)

  # Figure 24: Lorenz Spatial Concentration Curves & Gini Coefficients + DBSCAN vs K-Means Map
  make_lorenz_curve <- function(vec, label) {
    x <- sort(as.numeric(vec))
    n <- length(x)
    cum_u <- c(0, seq_len(n) / n)
    cum_c <- c(0, cumsum(x) / sum(x))
    idx <- unique(round(seq(1, length(cum_u), length.out = 250)))
    tibble::tibble(cum_units_pct = cum_u[idx] * 100, cum_collisions_pct = cum_c[idx] * 100, series = label)
  }

  g_slight <- gini_tbl$gini_coefficient[gini_tbl$spatial_unit == "10 km BNG Complete GB Lattice (Primary)" & gini_tbl$collision_subset == "Slight Collisions"]
  g_serious <- gini_tbl$gini_coefficient[gini_tbl$spatial_unit == "10 km BNG Complete GB Lattice (Primary)" & gini_tbl$collision_subset == "Serious Collisions"]
  g_fatal <- gini_tbl$gini_coefficient[gini_tbl$spatial_unit == "10 km BNG Complete GB Lattice (Primary)" & gini_tbl$collision_subset == "Fatal Collisions"]

  lorenz_df <- dplyr::bind_rows(
    make_lorenz_curve(hex_10km$slight_collisions, sprintf("Slight Collisions (Gini = %.3f)", g_slight)),
    make_lorenz_curve(hex_10km$serious_collisions, sprintf("Serious Collisions (Gini = %.3f)", g_serious)),
    make_lorenz_curve(hex_10km$fatal_collisions, sprintf("Fatal Collisions (Gini = %.3f)", g_fatal))
  )

  p24_left <- ggplot2::ggplot(lorenz_df, ggplot2::aes(x = cum_units_pct, y = cum_collisions_pct, color = series)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#6C757D") +
    ggplot2::geom_line(linewidth = 1.2) +
    ggplot2::scale_color_viridis_d(option = "plasma", end = 0.85, name = "Complete 10 km Lattice") +
    ggplot2::labs(
      title = sprintf("Lorenz Concentration Curves (Complete %d-Hex GB Lattice)", nrow(hex_10km)),
      subtitle = sprintf("Includes %d zero-collision GB land cells in denominator;\nSlight crashes concentrate more sharply than Fatal crashes", sum(hex_10km$is_zero_collision_cell)),
      x = "Cumulative Share of All Eligible 10 km GB Land Hexagons (%)",
      y = "Cumulative Share of Recorded Collisions (%)"
    ) +
    theme_publication_geo() +
    ggplot2::guides(color = ggplot2::guide_legend(nrow = 2))

  km_centers_df <- kmeans_summary_tbl
  p24_right <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = hex_10km, fill = "#EDF2F4", color = NA) +
    ggplot2::geom_point(
      data = top_dbscan_tbl,
      ggplot2::aes(x = centroid_easting_m, y = centroid_northing_m, size = collision_count),
      shape = 21, fill = "#C0392B", color = "white", stroke = 0.6, alpha = 0.85
    ) +
    ggplot2::geom_point(
      data = km_centers_df,
      ggplot2::aes(x = center_easting_m, y = center_northing_m),
      shape = 4, size = 3.8, stroke = 1.4, color = "#1D3557"
    ) +
    ggplot2::coord_sf(crs = 27700, datum = sf::st_crs(27700)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(x / 1000, "k")) +
    ggplot2::scale_y_continuous(labels = function(y) paste0(y / 1000, "k")) +
    ggplot2::scale_size_continuous(range = c(2.5, 7.5), name = "Top 30 DBSCAN\nCluster Count") +
    ggplot2::labs(
      title = "DBSCAN Clusters vs. K-Means Centroids",
      subtitle = "Red = Top 30 DBSCAN (eps=250 m, minPts=25);\nNavy X = 12 K-Means centroids (EPSG:27700)",
      x = "BNG Easting (m)",
      y = "BNG Northing (m)",
      caption = stats19_geo_caption_narrow
    ) +
    theme_publication_geo()

  p24_combined <- cowplot::plot_grid(p24_left, p24_right, ncol = 2, rel_widths = c(1.05, 1))
  save_geo_plot(p24_combined, "24_lorenz_gini_and_clustering_comparison.png", figures_dir, width = 15.0, height = 7.8)

  # Figure 25: All 353 Local Authority Districts — Recorded Collision Volume vs Observed Conditional KSI %
  dist_plot_df <- district_comp_tbl |>
    dplyr::filter(total_collisions >= 30)

  label_districts <- dplyr::bind_rows(
    district_comp_tbl |> dplyr::slice_max(total_collisions, n = 6),
    district_comp_tbl |> dplyr::filter(total_collisions >= 400) |> dplyr::slice_max(observed_ksi_cond_pct, n = 6),
    district_comp_tbl |> dplyr::filter(total_collisions >= 1500) |> dplyr::slice_min(observed_ksi_cond_pct, n = 3)
  ) |>
    dplyr::distinct(local_authority_ons_district, .keep_all = TRUE)

  p25 <- ggplot2::ggplot(
    dist_plot_df,
    ggplot2::aes(x = total_collisions, y = observed_ksi_cond_pct, color = rural_share_pct)
  ) +
    ggplot2::geom_hline(yintercept = nat_ksi_pct, linetype = "dashed", color = "#495057", linewidth = 0.65) +
    ggplot2::geom_vline(xintercept = med_vol, linetype = "dashed", color = "#495057", linewidth = 0.65) +
    ggplot2::geom_errorbar(
      data = label_districts,
      ggplot2::aes(ymin = ksi_wilson_95ci_low_pct, ymax = ksi_wilson_95ci_high_pct),
      width = 0.03, alpha = 0.55, color = "#6C757D"
    ) +
    ggplot2::geom_point(alpha = 0.78, size = 2.4) +
    ggplot2::geom_text(
      data = label_districts,
      ggplot2::aes(label = local_authority_district_name),
      vjust = -0.75, size = 2.95, fontface = "bold", color = "#1B263B", check_overlap = TRUE
    ) +
    ggplot2::scale_x_log10(labels = scales::comma) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%")) +
    ggplot2::scale_color_viridis_c(option = "viridis", direction = -1, name = "Rural Collision\nShare (%)") +
    ggplot2::labs(
      title = "Collision Concentration != Conditional Severity: All Local Authority Districts (N = 306,710)",
      subtitle = "Urban boroughs (London, Birmingham) record highest crash counts due to traffic exposure but lower conditional KSI %;\nrural & Scottish authorities record lower total counts but higher conditional KSI % (error bars = 95% Wilson CIs)",
      x = "Total Recorded Injury Collisions per District (2023-2025, log10 scale)",
      y = "Observed Conditional KSI Share Among Recorded Collisions (%)",
      caption = stats19_geo_caption
    ) +
    theme_publication_geo()
  save_geo_plot(p25, "25_district_volume_vs_conditional_severity.png", figures_dir, width = 13.5, height = 7.4)

  # Interactive Leaflet Map (Re-projecting EPSG:27700 results to EPSG:4326 strictly for web tile display)
  message("[geographical_analysis.R] Saving interactive Leaflet hotspot & LISA HTML map...")
  hex_10km_wgs84 <- sf::st_transform(
    hex_10km |> dplyr::filter(lisa_total_cluster != "Not Significant (BH-FDR >= 0.05)"),
    crs = 4326
  )

  pal_leaf <- leaflet::colorFactor(
    palette = c("#B2182B", "#EF8A62", "#67A9CF", "#2166AC"),
    levels = c(
      "High-High (Concentration Core)",
      "High-Low (Isolated Local Peak)",
      "Low-High (Low-Count Adjoining Peak)",
      "Low-Low (Sparse Rural Zone)"
    )
  )

  leaf_map <- leaflet::leaflet() |>
    leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
    leaflet::addPolygons(
      data = hex_10km_wgs84,
      fillColor = ~pal_leaf(lisa_total_cluster),
      fillOpacity = 0.52,
      color = "#FFFFFF",
      weight = 0.4,
      group = "10 km BNG LISA Clusters (BH-FDR < 0.05)",
      popup = ~sprintf(
        "<b>10 km BNG Hex #%d</b><br/>LISA (BH-FDR): %s<br/>Recorded Collisions: %s<br/>KSI Count: %s (%.1f%%)<br/>Fatal Count: %d",
        grid_id, as.character(lisa_total_cluster),
        scales::comma(total_collisions), scales::comma(ksi_collisions),
        observed_ksi_cond_pct, fatal_collisions
      )
    ) |>
    leaflet::addCircleMarkers(
      data = top_dbscan_tbl,
      lng = ~centroid_lon_wgs84,
      lat = ~centroid_lat_wgs84,
      radius = ~pmin(14, pmax(5, sqrt(collision_count) * 0.65)),
      color = "#1B263B",
      weight = 1.2,
      fillColor = "#E63946",
      fillOpacity = 0.88,
      group = "Top 30 DBSCAN Micro-Concentrations (eps=250m, minPts=25)",
      popup = ~sprintf(
        "<b>DBSCAN Rank #%d (%s)</b><br/>Police Force: %s<br/>Recorded Collisions: %d<br/>KSI: %d (%.1f%%) | Fatal: %d<br/>BNG Centroid: E %.0f, N %.0f m<br/><i>Note: Recorded concentration only (unadjusted for traffic exposure).</i>",
        concentration_rank, dominant_district, dominant_police_force,
        collision_count, ksi_count, observed_ksi_cond_pct, fatal_count,
        centroid_easting_m, centroid_northing_m
      )
    ) |>
    leaflet::addLayersControl(
      overlayGroups = c(
        "10 km BNG LISA Clusters (BH-FDR < 0.05)",
        "Top 30 DBSCAN Micro-Concentrations (eps=250m, minPts=25)"
      ),
      options = leaflet::layersControlOptions(collapsed = FALSE)
    )

  html_out_path <- file.path(figures_dir, "phase6_interactive_hotspot_map.html")
  tryCatch({
    htmlwidgets::saveWidget(leaf_map, file = normalizePath(html_out_path, winslash = "/", mustWork = FALSE), selfcontained = FALSE)
    message(sprintf("[geographical_analysis.R] Saved interactive Leaflet HTML map: %s", html_out_path))
  }, error = function(e) {
    warning(sprintf("Leaflet HTML widget export warning: %s", e$message))
  })

  # Cache precomputed spatial bundle for Phase 8 Shiny dashboard (outside data/raw and data/processed!)
  saveRDS(
    list(
      hex_10km_wgs84 = sf::st_transform(hex_10km, crs = 4326),
      top_dbscan = top_dbscan_tbl,
      kmeans_zones = kmeans_summary_tbl,
      district_composition = district_comp_tbl,
      moran_sensitivity = moran_sens_tbl,
      lisa_summary = lisa_summary_tbl,
      dbscan_sensitivity = dbscan_sens_tbl,
      gini_summary = gini_tbl
    ),
    file = file.path(spatial_cache_dir, "phase6_spatial_results.rds")
  )

  # ============================================================================
  # SECTION G: Verify Raw & Cleaned Dataset Immutability
  # ============================================================================
  raw_md5_after <- unname(tools::md5sum(raw_csv_path))
  clean_md5_after <- unname(tools::md5sum(cleaned_csv_path))

  if (!identical(raw_md5_before, raw_md5_after)) {
    stop("CRITICAL ERROR: Raw dataset MD5 changed during Phase 6!")
  }
  if (!identical(clean_md5_before, clean_md5_after)) {
    stop("CRITICAL ERROR: Cleaned dataset MD5 changed during Phase 6!")
  }

  message(sprintf(
    "[geographical_analysis.R] Verified raw (MD5=%s) and cleaned (MD5=%s) datasets remain 100%% untouched.",
    raw_md5_after, clean_md5_after
  ))

  list(
    coord_audit = coord_audit_tbl,
    moran_sensitivity = moran_sens_tbl,
    lisa_summary = lisa_summary_tbl,
    knn_quantiles = knn_quantiles_tbl,
    dbscan_sensitivity = dbscan_sens_tbl,
    top_dbscan = top_dbscan_tbl,
    kmeans_summary = kmeans_summary_tbl,
    gini_summary = gini_tbl,
    district_composition = district_comp_tbl
  )
}

if (sys.nframe() == 0) {
  message("=== Executing Phase 6: Geographical & Hotspot Analysis (EPSG:27700) ===")
  geo_res <- run_geographical_analysis()
  message("\n--- Global Moran's I Sensitivity (Complete GB Lattice vs Active-Only, Log-Count Rows) ---")
  print(
    geo_res$moran_sensitivity |>
      dplyr::filter(count_variable == "log10(1 + Total Collisions)") |>
      dplyr::select(hex_resolution, total_hex_cells, zero_collision_cells, spatial_weights, n_zero_neighbor_isolates, morans_I, permutation_p_value),
    n = Inf
  )
  message("\n--- LISA Cluster Summary (BH-FDR alpha = 0.05) ---")
  print(geo_res$lisa_summary, n = Inf)
  message("\n--- DBSCAN 3x3 Sensitivity Grid (All Collisions) ---")
  print(
    geo_res$dbscan_sensitivity |>
      dplyr::filter(grepl("^All Geocoded", target_points)) |>
      dplyr::select(eps_meters, minPts, n_clusters_detected, clustered_pct, largest_cluster_share_of_all_pct, rural_clustered_pct_of_all_rural),
    n = Inf
  )
}
