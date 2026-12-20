# ==============================================================================
# Module 2: Exploratory Data Analysis (Interactive Charts & 7-Dimension Filters)
# ==============================================================================

mod_eda_ui <- function(id) {
  ns <- NS(id)
  tagList(
    box(
      title = tagList(icon("filter"), "Filter the crashes"),
      status = "primary", solidHeader = FALSE, width = 12, collapsible = TRUE,
      p(class = "section-helper", "Pick any filters below — all four charts update instantly. Click Clear all filters to start over."),
      fluidRow(
        column(2, selectInput(ns("f_year"), "Year:", choices = c("All", "2023", "2024", "2025"), selected = "All")),
        column(2, selectInput(ns("f_month"), "Month:", choices = c("All", levels(ACCIDENTS_EDA$month_name)), selected = "All")),
        column(2, selectInput(ns("f_urban"), "Area (Urban/Rural):",
                              choices = c("All", sort(unique(as.character(ACCIDENTS_EDA$urban_rural_clean)))), selected = "All")),
        column(3, selectInput(ns("f_road"), "Road Type:",
                              choices = c("All", sort(unique(as.character(ACCIDENTS_EDA$road_type_clean)))), selected = "All")),
        column(3, selectInput(ns("f_weather"), "Weather:",
                              choices = c("All", sort(unique(as.character(ACCIDENTS_EDA$weather_clean)))), selected = "All"))
      ),
      fluidRow(
        column(4, selectInput(ns("f_light"), "Lighting Condition:",
                              choices = c("All", sort(unique(as.character(ACCIDENTS_EDA$light_conditions_clean)))), selected = "All")),
        column(4, selectInput(ns("f_veh"), "Primary Vehicle Type:",
                              choices = c("All", sort(unique(as.character(ACCIDENTS_EDA$primary_vehicle_type_clean)))), selected = "All")),
        column(4, div(style = "margin-top: 23px;",
                      actionButton(ns("reset_btn"), "Clear all filters", icon = icon("rotate-left"), class = "btn-default btn-block")))
      ),
      uiOutput(ns("filtered_badge"))
    ),
    fluidRow(
      box(
        title = tagList(icon("calendar-days"), "Crashes by Month & Severity"),
        status = "info", width = 6,
        p(class = "section-helper", "Shows which months have the most crashes (volume)."),
        plotlyOutput(ns("plot_monthly"), height = "345px")
      ),
      box(
        title = tagList(icon("clock"), "Time of Day: Weekday vs. Weekend"),
        status = "info", width = 6,
        p(class = "section-helper", "Weekdays spike at commute hours; weekends spread across midday."),
        plotlyOutput(ns("plot_hourly"), height = "345px")
      )
    ),
    fluidRow(
      box(
        title = tagList(icon("gauge-high"), "How Speed Limit Affects Severity (%)"),
        status = "warning", width = 6,
        p(class = "section-helper", "Higher speed limits mean a bigger share of Serious & Fatal crashes."),
        plotlyOutput(ns("plot_speed_sev"), height = "355px")
      ),
      box(
        title = tagList(icon("layer-group"), "% Serious or Fatal (KSI) by Factor"),
        status = "warning", width = 6,
        p(class = "section-helper", "Pick a factor to see which groups are more severe when a crash occurs."),
        selectInput(ns("factor_dim"), "Compare across:",
                    choices = c(
                      "Primary Vehicle Type" = "primary_vehicle_type_clean",
                      "Weather Condition"    = "weather_clean",
                      "Lighting Condition"   = "light_conditions_clean",
                      "Road Surface"         = "road_surface_clean",
                      "Road Type"            = "road_type_clean"
                    ), selected = "primary_vehicle_type_clean"),
        plotlyOutput(ns("plot_factor_ksi"), height = "270px")
      )
    )
  )
}

mod_eda_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$reset_btn, {
      updateSelectInput(session, "f_year", selected = "All")
      updateSelectInput(session, "f_month", selected = "All")
      updateSelectInput(session, "f_urban", selected = "All")
      updateSelectInput(session, "f_road", selected = "All")
      updateSelectInput(session, "f_weather", selected = "All")
      updateSelectInput(session, "f_light", selected = "All")
      updateSelectInput(session, "f_veh", selected = "All")
    })

    filtered_df <- reactive({
      d <- ACCIDENTS_EDA
      if (!is.null(input$f_year) && input$f_year != "All")       d <- d %>% filter(year == as.integer(input$f_year))
      if (!is.null(input$f_month) && input$f_month != "All")     d <- d %>% filter(as.character(month_name) == input$f_month)
      if (!is.null(input$f_urban) && input$f_urban != "All")     d <- d %>% filter(urban_rural_clean == input$f_urban)
      if (!is.null(input$f_road) && input$f_road != "All")       d <- d %>% filter(road_type_clean == input$f_road)
      if (!is.null(input$f_weather) && input$f_weather != "All") d <- d %>% filter(weather_clean == input$f_weather)
      if (!is.null(input$f_light) && input$f_light != "All")     d <- d %>% filter(light_conditions_clean == input$f_light)
      if (!is.null(input$f_veh) && input$f_veh != "All")         d <- d %>% filter(primary_vehicle_type_clean == input$f_veh)
      d
    })

    output$filtered_badge <- renderUI({
      n_f <- nrow(filtered_df())
      total_n <- nrow(ACCIDENTS_EDA)
      pct_match <- 100 * n_f / total_n
      filter_labels <- c(
        if (!is.null(input$f_year) && input$f_year != "All") paste("Year:", input$f_year) else NULL,
        if (!is.null(input$f_month) && input$f_month != "All") paste("Month:", input$f_month) else NULL,
        if (!is.null(input$f_urban) && input$f_urban != "All") paste("Area:", input$f_urban) else NULL,
        if (!is.null(input$f_road) && input$f_road != "All") paste("Road:", input$f_road) else NULL,
        if (!is.null(input$f_weather) && input$f_weather != "All") paste("Weather:", input$f_weather) else NULL,
        if (!is.null(input$f_light) && input$f_light != "All") paste("Lighting:", input$f_light) else NULL,
        if (!is.null(input$f_veh) && input$f_veh != "All") paste("Vehicle:", input$f_veh) else NULL
      )
      filter_summary <- if (length(filter_labels) > 0) {
        paste(filter_labels, collapse = "  ·  ")
      } else {
        "No filters active — showing all recorded collisions."
      }
      div(
        class = "filter-status",
        div(
          class = "filter-status-top",
          div(
            class = "filter-status-count",
            icon("database"),
            tags$strong(sprintf("%s of %s collisions", comma(n_f), comma(total_n))),
            span(class = "filter-pct-pill", sprintf("%.1f%% match", pct_match))
          ),
          div(class = "filter-status-detail", filter_summary)
        ),
        div(
          class = "filter-bar-track",
          div(class = "filter-bar-fill", style = sprintf("width: %.1f%%;", max(if (n_f > 0) 1.5 else 0, pct_match)))
        )
      )
    })

    output$plot_monthly <- renderPlotly({
      d <- filtered_df()
      validate(need(nrow(d) > 0, "No collisions match the current filter combination. Click 'Clear all filters' to widen your selection."))
      agg <- d %>% count(month_name, target_severity)
      plot_ly(
        agg, x = ~month_name, y = ~n, color = ~target_severity,
        colors = SEV_COLORS, type = "bar",
        hovertemplate = "<b>%{x} — %{fullData.name}</b><br>Collisions: %{y:,}<extra></extra>"
      ) %>%
        style_plotly(
          barmode = "stack",
          xaxis = list(title = "Month", showgrid = FALSE),
          yaxis = list(title = "Recorded Collisions", gridcolor = "#E2E8F0", zeroline = FALSE),
          legend = list(orientation = "h", x = 0.2, y = -0.22),
          margin = list(t = 12, b = 55, l = 55, r = 15)
        )
    })

    output$plot_hourly <- renderPlotly({
      d <- filtered_df()
      validate(need(nrow(d) > 0, "No collisions match the current filter combination."))
      agg <- d %>%
        count(hour, weekend_weekday) %>%
        group_by(weekend_weekday) %>%
        mutate(share_pct = 100 * n / sum(n)) %>%
        ungroup()
      plot_ly(
        agg, x = ~hour, y = ~share_pct, color = ~weekend_weekday,
        colors = c("Weekday" = "#2563EB", "Weekend" = "#EF4444"),
        type = "scatter", mode = "lines+markers",
        line = list(width = 2.8, shape = "spline"),
        marker = list(size = 6.5),
        hovertemplate = "<b>%{fullData.name} (Hour %{x}:00)</b><br>Share of group: %{y:.2f}%<br>Count: %{customdata:,}<extra></extra>",
        customdata = ~n
      ) %>%
        style_plotly(
          xaxis = list(title = "Hour of Day (0–23)", dtick = 3, showgrid = FALSE),
          yaxis = list(title = "Within-Group Share (%)", gridcolor = "#E2E8F0", zeroline = FALSE),
          legend = list(orientation = "h", x = 0.26, y = -0.22),
          margin = list(t = 12, b = 55, l = 55, r = 15)
        )
    })

    output$plot_speed_sev <- renderPlotly({
      d <- filtered_df()
      validate(need(nrow(d) > 0, "No collisions match the current filter combination."))
      agg <- d %>%
        count(speed_limit_clean, target_severity) %>%
        group_by(speed_limit_clean) %>%
        mutate(pct = 100 * n / sum(n), tot = sum(n)) %>%
        ungroup() %>%
        mutate(speed_lbl = paste0(speed_limit_clean, " mph"))
      plot_ly(
        agg, x = ~speed_lbl, y = ~pct, color = ~target_severity,
        colors = SEV_COLORS, type = "bar",
        customdata = ~n,
        hovertemplate = "<b>%{x} — %{fullData.name}</b><br>Conditional Share: %{y:.2f}%<br>Collisions: %{customdata:,}<extra></extra>"
      ) %>%
        style_plotly(
          barmode = "stack",
          xaxis = list(title = "Posted Speed Limit", showgrid = FALSE),
          yaxis = list(title = "Conditional Severity Share (%)", range = c(0, 100), gridcolor = "#E2E8F0", zeroline = FALSE),
          legend = list(orientation = "h", x = 0.2, y = -0.22),
          margin = list(t = 12, b = 55, l = 55, r = 15)
        )
    })

    output$plot_factor_ksi <- renderPlotly({
      d <- filtered_df()
      validate(need(nrow(d) > 0, "No collisions match the current filter combination."))
      col_sym <- sym(input$factor_dim)
      agg <- d %>%
        group_by(grp = !!col_sym) %>%
        summarise(
          n = n(),
          ksi_pct = 100 * mean(target_severity %in% c("Fatal", "Serious")),
          fatal_pct = 100 * mean(target_severity == "Fatal"),
          .groups = "drop"
        ) %>%
        filter(n >= 10) %>%
        arrange(ksi_pct)
      validate(need(nrow(agg) > 0, "Not enough records per category (minimum 10) under current filters."))
      agg$grp <- factor(agg$grp, levels = agg$grp)
      plot_ly(
        agg, y = ~grp, x = ~ksi_pct, type = "bar", orientation = "h",
        marker = list(color = "#0D9488"),
        text = ~sprintf("%.1f%%", ksi_pct),
        textposition = "outside",
        textfont = list(size = 11, color = "#0F172A"),
        customdata = ~paste0(comma(n), " collisions | Fatal: ", sprintf("%.2f%%", fatal_pct)),
        hovertemplate = "<b>%{y}</b><br>Conditional KSI: %{x:.2f}%<br>%{customdata}<extra></extra>"
      ) %>%
        style_plotly(
          xaxis = list(title = "Conditional KSI Share (%)", gridcolor = "#E2E8F0", zeroline = FALSE,
                       range = c(0, max(agg$ksi_pct, na.rm = TRUE) * 1.18)),
          yaxis = list(title = "", showgrid = FALSE),
          margin = list(l = 175, r = 30, t = 8, b = 42)
        )
    })
  })
}
