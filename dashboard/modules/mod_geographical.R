# ==============================================================================
# Module 4: Geographical & Hotspot Analysis (Leaflet Maps, LISA & Districts)
# ==============================================================================

mod_geographical_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "callout-caution",
      tags$strong("Spatial Concentration vs. Exposure-Adjusted Risk: "),
      "All spatial analyses were computed in ", tags$strong("British National Grid (EPSG:27700, planar meters)"),
      " across a complete Great Britain land hexagonal lattice (3,040 10 km cells including 501 zero-collision cells; 306,696 geocoded collisions). ",
      "High-High hotspots and DBSCAN clusters reflect ", tags$strong("collision volume concentration"),
      " (largely tracking urban traffic density), not exposure-adjusted crash danger."
    ),
    fluidRow(
      valueBox("0.7846", "Global Moran's I (10 km Complete Lattice, p=0.001)", icon = icon("globe"), color = "navy", width = 4),
      valueBox("374 Hexes", "LISA High-High Hotspots (63.78% of GB Collisions)", icon = icon("fire"), color = "red", width = 4),
      valueBox("0.8087", "Complete-Lattice Spatial Gini Index (All Collisions)", icon = icon("chart-area"), color = "teal", width = 4)
    ),
    fluidRow(
      box(
        title = "Interactive Great Britain Collision Density & LISA Hotspot Map (10 km Complete Lattice)",
        status = "primary", width = 12,
        fluidRow(
          column(4, radioButtons(
            ns("map_layer"), "Map Layer:",
            choices = c(
              "10 km Collision Density (log10)" = "density",
              "10 km LISA Clusters (BH-FDR 5%)" = "lisa"
            ),
            selected = "lisa", inline = TRUE
          )),
          column(4, checkboxInput(ns("show_dbscan"), "Overlay Top 30 DBSCAN Clusters (500 m, minPts = 25)", value = TRUE)),
          column(4, sliderInput(ns("min_hex_n"), "Minimum Collisions per Hex Cell:", min = 0, max = 500, value = 1, step = 10))
        ),
        leafletOutput(ns("map_gb"), height = "520px")
      )
    ),
    fluidRow(
      box(
        title = "ONS Local Authority District Volume & Conditional Severity Composition (353 Districts)",
        status = "info", width = 12,
        DTOutput(ns("tbl_districts"))
      )
    )
  )
}

mod_geographical_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    hex_sf <- SPATIAL_BUNDLE$hex_10km_wgs84
    dbscan_df <- SPATIAL_BUNDLE$top_dbscan
    dist_df <- SPATIAL_BUNDLE$district_composition

    output$map_gb <- renderLeaflet({
      sub_sf <- hex_sf %>% filter(total_collisions >= input$min_hex_n)
      validate(need(nrow(sub_sf) > 0, "No hexagonal cells meet the selected minimum collision count."))

      m <- leaflet(sub_sf) %>%
        addProviderTiles(providers$CartoDB.Positron) %>%
        setView(lng = -2.2, lat = 54.0, zoom = 6)

      popup_txt <- sprintf(
        "<b>10 km Hex Cell #%s</b><br/>Total Collisions: <b>%s</b><br/>Fatal: %s | Serious: %s | Slight: %s<br/>Observed Cond. KSI: %s<br/>LISA (FDR 5%%): <b>%s</b>",
        sub_sf$grid_id,
        comma(sub_sf$total_collisions),
        comma(sub_sf$fatal_collisions),
        comma(sub_sf$serious_collisions),
        comma(sub_sf$slight_collisions),
        ifelse(is.na(sub_sf$observed_ksi_cond_pct), "N/A (0 collisions)", sprintf("%.1f%%", sub_sf$observed_ksi_cond_pct)),
        sub_sf$lisa_total_cluster
      )

      if (input$map_layer == "density") {
        pal <- colorNumeric(palette = "YlOrRd", domain = hex_sf$log10_total_plus1)
        m <- m %>%
          addPolygons(
            fillColor = ~pal(log10_total_plus1),
            fillOpacity = 0.72, color = "#64748B", weight = 0.35,
            popup = popup_txt
          ) %>%
          addLegend(position = "bottomright", pal = pal, values = hex_sf$log10_total_plus1,
                    title = "log10(1 + Collisions)")
      } else {
        pal_lisa <- colorFactor(palette = unname(LISA_COLORS), levels = names(LISA_COLORS))
        m <- m %>%
          addPolygons(
            fillColor = ~pal_lisa(lisa_total_cluster),
            fillOpacity = 0.72, color = "#475569", weight = 0.35,
            popup = popup_txt
          ) %>%
          addLegend(position = "bottomright", pal = pal_lisa, values = names(LISA_COLORS),
                    title = "LISA Cluster (BH-FDR 5%)")
      }

      if (isTRUE(input$show_dbscan)) {
        db_popup <- sprintf(
          "<b>DBSCAN Concentration Rank #%d</b><br/>District: %s (%s)<br/>Collisions: <b>%s</b> (Fatal: %d)<br/>Observed Cond. KSI: %.1f%%<br/>Dominant Speed Limit: %d mph",
          dbscan_df$concentration_rank, dbscan_df$dominant_district, dbscan_df$dominant_police_force,
          comma(dbscan_df$collision_count), dbscan_df$fatal_count,
          dbscan_df$observed_ksi_cond_pct, as.integer(dbscan_df$dominant_speed_limit_mph)
        )
        m <- m %>%
          addCircleMarkers(
            data = dbscan_df,
            lng = ~centroid_lon_wgs84, lat = ~centroid_lat_wgs84,
            radius = ~pmin(14, pmax(5, sqrt(collision_count) / 4.5)),
            color = "#0F172A", weight = 1.2, fillColor = "#FACC15", fillOpacity = 0.85,
            popup = db_popup, group = "Top 30 DBSCAN Clusters"
          )
      }
      m
    })

    output$tbl_districts <- renderDT({
      d_show <- dist_df %>%
        arrange(desc(total_collisions)) %>%
        select(
          District = local_authority_district_name,
          `Police Force` = police_force_name,
          `Total Collisions` = total_collisions,
          `GB Share (%)` = share_of_gb_collisions_pct,
          Fatal = fatal_count,
          Serious = serious_count,
          `Cond. KSI (%)` = observed_ksi_cond_pct,
          `Rural Share (%)` = rural_share_pct,
          `Volume-Severity Quadrant` = volume_severity_quadrant
        ) %>%
        mutate(
          `GB Share (%)` = round(`GB Share (%)`, 2),
          `Cond. KSI (%)` = round(`Cond. KSI (%)`, 2),
          `Rural Share (%)` = round(`Rural Share (%)`, 1)
        )
      datatable(d_show, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
  })
}
