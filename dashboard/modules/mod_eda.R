# ==============================================================================
# Module 2: Exploratory Data Analysis (Interactive Charts & 7-Dimension Filters)
# ==============================================================================

mod_eda_ui <- function(id) {
  ns <- NS(id)
  tagList(
    box(
      title = "Interactive Collision Filters (All Charts Update Dynamically)",
      status = "primary", solidHeader = FALSE, width = 12, collapsible = TRUE,
      fluidRow(
        column(2, selectInput(ns("f_year"), "Year:", choices = c("All", "2023", "2024", "2025"), selected = "All")),
        column(2, selectInput(ns("f_month"), "Month:", choices = c("All", levels(ACCIDENTS_EDA$month_name)), selected = "All")),
        column(2, selectInput(ns("f_urban"), "Location (Urban/Rural):",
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
        column(2, br(), actionButton(ns("reset_btn"), "Reset Filters", icon = icon("rotate-left"), class = "btn-default btn-block")),
        column(2, br(), uiOutput(ns("filtered_badge")))
      )
    ),
    fluidRow(
      box(
        title = "Monthly Recorded Collisions by Severity",
        status = "info", width = 6,
        plotlyOutput(ns("plot_monthly"), height = "340px")
      ),
      box(
        title = "Hourly Collision Profile: Weekday vs. Weekend",
        status = "info", width = 6,
        plotlyOutput(ns("plot_hourly"), height = "340px")
      )
    ),
    fluidRow(
      box(
        title = "Conditional Severity Composition (%) by Posted Speed Limit",
        status = "warning", width = 6,
        plotlyOutput(ns("plot_speed_sev"), height = "350px")
      ),
      box(
        title = "Conditional KSI Share (%) by Pre-Outcome Factor",
        status = "warning", width = 6,
        selectInput(ns("factor_dim"), "Select Factor to Compare:",
                    choices = c(
                      "Primary Vehicle Type" = "primary_vehicle_type_clean",
                      "Weather Condition"    = "weather_clean",
                      "Lighting Condition"   = "light_conditions_clean",
                      "Road Surface"         = "road_surface_clean",
                      "Road Type"            = "road_type_clean"
                    ), selected = "primary_vehicle_type_clean"),
        plotlyOutput(ns("plot_factor_ksi"), height = "290px")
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
      div(
        style = "padding: 7px 10px; background: #EFF6FF; border-radius: 5px; text-align: center; font-weight: 600; color: #1E3A8A; border: 1px solid #BFDBFE;",
        sprintf("Matched: %s", comma(n_f))
      )
    })

    output$plot_monthly <- renderPlotly({
      d <- filtered_df()
      validate(need(nrow(d) > 0, "No collisions match the current filter combination. Click 'Reset Filters' to widen your selection."))
      agg <- d %>% count(month_name, target_severity)
      plot_ly(
        agg, x = ~month_name, y = ~n, color = ~target_severity,
        colors = SEV_COLORS, type = "bar",
        hovertemplate = "<b>%{x} — %{fullData.name}</b><br>Collisions: %{y:,}<extra></extra>"
      ) %>%
        layout(
          barmode = "stack",
          xaxis = list(title = "Month"),
          yaxis = list(title = "Recorded Collisions"),
          legend = list(orientation = "h", x = 0.2, y = -0.22)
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
        colors = c("Weekday" = "#1D4ED8", "Weekend" = "#DC2626"),
        type = "scatter", mode = "lines+markers",
        hovertemplate = "<b>%{fullData.name} (Hour %{x}:00)</b><br>Share of group: %{y:.2f}%<br>Count: %{customdata:,}<extra></extra>",
        customdata = ~n
      ) %>%
        layout(
          xaxis = list(title = "Hour of Day (0–23)", dtick = 3),
          yaxis = list(title = "Within-Group Share (%)"),
          legend = list(orientation = "h", x = 0.25, y = -0.22)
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
        layout(
          barmode = "stack",
          xaxis = list(title = "Posted Speed Limit"),
          yaxis = list(title = "Conditional Severity Share (%)", range = c(0, 100)),
          legend = list(orientation = "h", x = 0.2, y = -0.22)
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
        marker = list(color = "#0F766E"),
        customdata = ~paste0(comma(n), " collisions | Fatal: ", sprintf("%.2f%%", fatal_pct)),
        hovertemplate = "<b>%{y}</b><br>Conditional KSI: %{x:.2f}%<br>%{customdata}<extra></extra>"
      ) %>%
        layout(
          xaxis = list(title = "Conditional KSI Share (%) Among Recorded Collisions"),
          yaxis = list(title = ""),
          margin = list(l = 170, t = 10, b = 40)
        )
    })
  })
}
