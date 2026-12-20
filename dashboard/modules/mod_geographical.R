# ==============================================================================
# Module 4: Geographical & Hotspot Analysis (Offline Vector Map, LISA & Districts)
# ==============================================================================

mod_geographical_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "callout-banner callout-caution",
      div(class = "callout-icon", icon("map-pin")),
      div(
        tags$strong("How to read this map: "),
        "We split Great Britain into ", tags$strong("3,040 equal 10 km hexagons"),
        " (measured in meters using British National Grid). ",
        "Red hotspots show ", tags$strong("where the most crashes happen"),
        " — mostly big cities with heavy traffic, ", tags$strong("not"), " necessarily the most dangerous road per car."
      )
    ),

    fluidRow(
      column(width = 4, kpi_card(
        label = "Clustering Score (Moran's I)",
        value = "0.7846",
        subtitle = "Scale: -1 to +1 (very strong clustering)",
        badge = "Real pattern (p=0.001)",
        icon_name = "globe",
        accent = "indigo"
      )),
      column(width = 4, kpi_card(
        label = "Major Hotspot Areas",
        value = "374 Hexes",
        subtitle = "Hold 63.8% of all crashes in GB",
        badge = "LISA High-High",
        icon_name = "fire",
        accent = "red",
        pct = 63.8
      )),
      column(width = 4, kpi_card(
        label = "Unevenness Score (Gini)",
        value = "0.8087",
        subtitle = "0 = evenly spread · 1 = all in one place",
        badge = "Highly clustered",
        icon_name = "chart-area",
        accent = "teal",
        pct = 80.9
      ))
    ),

    fluidRow(
      box(
        title = tagList(icon("map-location-dot"), "Great Britain Crash Hotspot Map (10 km Grid)"),
        status = "primary", width = 12,
        div(
          class = "map-controls-bar",
          fluidRow(
            column(4, radioButtons(
              ns("map_layer"), "Map Layer:",
              choices = c(
                "Crash Volume (Heat)" = "density",
                "Hotspot Clusters (LISA)" = "lisa"
              ),
              selected = "lisa", inline = TRUE
            )),
            column(4, div(style = "margin-top: 6px;",
                          checkboxInput(ns("show_dbscan"), "Show Top 30 Dense Spots (DBSCAN)", value = TRUE),
                          checkboxInput(ns("show_cities"), "Show major UK city labels", value = TRUE))),
            column(4, sliderInput(ns("min_hex_n"), "Hide areas with fewer crashes than:", min = 0, max = 500, value = 1, step = 10))
          )
        ),
        leafletOutput(ns("map_gb"), height = "530px"),
        div(class = "map-tip", icon("circle-check"),
            "100% offline map — no API key needed. Click any hexagon or yellow dot to see exact crash counts and Serious/Fatal share.")
      )
    ),

    fluidRow(
      box(
        title = tagList(icon("city"), "Crash Totals by Local District (All 353 Districts)"),
        status = "info", width = 12,
        p(class = "section-helper", "Search any city or district to compare total crashes vs. Serious/Fatal (KSI) %."),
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

      # Purely local vector basemap from rnaturalearth (no API key / no external tiles)
      m <- leaflet(options = leafletOptions(minZoom = 5, maxZoom = 12)) %>%
        setView(lng = -2.3, lat = 54.4, zoom = 6) %>%
        setMaxBounds(lng1 = -12.5, lat1 = 48.0, lng2 = 5.5, lat2 = 62.0) %>%
        addPolygons(
          data = BASEMAP_NEIGHBORS_SF,
          fillColor = "#EDF2F7", fillOpacity = 0.95,
          color = "#CBD5E1", weight = 0.9,
          options = pathOptions(interactive = FALSE)
        ) %>%
        addPolygons(
          data = BASEMAP_UK_SF,
          fillColor = "#FFFFFF", fillOpacity = 1,
          color = "#94A3B8", weight = 1.2,
          options = pathOptions(interactive = FALSE)
        )

      popup_txt <- sprintf(
        "<div style='font-family:Inter,sans-serif;font-size:12.5px;line-height:1.45;min-width:190px;'>
          <div style='font-weight:700;color:#0F172A;font-size:13.5px;margin-bottom:4px;'>10 km Hex Cell #%s</div>
          <div><b>Total Collisions:</b> %s</div>
          <div style='color:#475569;font-size:11.5px;'>Fatal: %s · Serious: %s · Slight: %s</div>
          <div style='margin-top:4px;'><b>Observed Cond. KSI:</b> %s</div>
          <div><b>LISA (FDR 5%%):</b> %s</div>
        </div>",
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
            data = sub_sf,
            fillColor = ~pal(log10_total_plus1),
            fillOpacity = 0.78, color = "#64748B", weight = 0.35,
            popup = popup_txt,
            highlightOptions = highlightOptions(weight = 1.6, color = "#0F172A", fillOpacity = 0.92, bringToFront = FALSE)
          ) %>%
          addLegend(position = "bottomright", pal = pal, values = hex_sf$log10_total_plus1,
                    title = "log10(1 + Collisions)")
      } else {
        pal_lisa <- colorFactor(palette = unname(LISA_COLORS), levels = names(LISA_COLORS))
        m <- m %>%
          addPolygons(
            data = sub_sf,
            fillColor = ~pal_lisa(lisa_total_cluster),
            fillOpacity = 0.78, color = "#475569", weight = 0.35,
            popup = popup_txt,
            highlightOptions = highlightOptions(weight = 1.6, color = "#0F172A", fillOpacity = 0.92, bringToFront = FALSE)
          ) %>%
          addLegend(position = "bottomright", pal = pal_lisa, values = names(LISA_COLORS),
                    title = "LISA Cluster (BH-FDR 5%)")
      }

      if (isTRUE(input$show_dbscan)) {
        db_popup <- sprintf(
          "<div style='font-family:Inter,sans-serif;font-size:12.5px;line-height:1.45;min-width:195px;'>
            <div style='font-weight:700;color:#B45309;font-size:13.5px;margin-bottom:4px;'>DBSCAN Cluster Rank #%d</div>
            <div><b>District:</b> %s</div>
            <div style='color:#475569;font-size:11.5px;'>%s</div>
            <div style='margin-top:4px;'><b>Collisions:</b> %s (Fatal: %d)</div>
            <div><b>Observed Cond. KSI:</b> %.1f%%</div>
            <div><b>Dominant Speed:</b> %d mph</div>
          </div>",
          dbscan_df$concentration_rank, dbscan_df$dominant_district, dbscan_df$dominant_police_force,
          comma(dbscan_df$collision_count), dbscan_df$fatal_count,
          dbscan_df$observed_ksi_cond_pct, as.integer(dbscan_df$dominant_speed_limit_mph)
        )
        m <- m %>%
          addCircleMarkers(
            data = dbscan_df,
            lng = ~centroid_lon_wgs84, lat = ~centroid_lat_wgs84,
            radius = ~pmin(14, pmax(5.5, sqrt(collision_count) / 4.5)),
            color = "#0F172A", weight = 1.4, fillColor = "#FACC15", fillOpacity = 0.92,
            popup = db_popup, group = "Top 30 DBSCAN Clusters"
          )
      }

      if (isTRUE(input$show_cities)) {
        m <- m %>%
          addCircleMarkers(
            data = UK_REF_CITIES,
            lng = ~lng, lat = ~lat,
            radius = 2.6, color = "#0F172A", weight = 1,
            fillColor = "#FFFFFF", fillOpacity = 1,
            options = pathOptions(interactive = FALSE)
          ) %>%
          addLabelOnlyMarkers(
            data = UK_REF_CITIES,
            lng = ~lng, lat = ~lat,
            label = ~city,
            labelOptions = labelOptions(
              noHide = TRUE,
              direction = "top",
              offset = c(0, -4),
              textOnly = FALSE,
              className = "city-ref-label"
            )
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
