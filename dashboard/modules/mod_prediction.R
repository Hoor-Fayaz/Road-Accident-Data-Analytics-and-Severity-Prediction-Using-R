# ==============================================================================
# Module 6: Interactive Conditional Severity Prediction (Pre-Outcome Only)
# ==============================================================================

mod_prediction_ui <- function(id) {
  ns <- NS(id)
  pl <- ML_BUNDLE$predictor_levels

  tagList(
    div(
      class = "callout-banner callout-triage",
      div(class = "callout-icon", icon("triangle-exclamation")),
      div(
        tags$strong("Important Note: "),
        "This tool answers: ", tags$strong("\"IF a road crash happens here, how serious is it likely to be?\""),
        " It uses only information known ", tags$strong("before"), " the crash outcome (never casualty counts or police attendance). ",
        "It does ", tags$strong("NOT"), " predict whether a crash will happen."
      )
    ),
    fluidRow(
      box(
        title = tagList(icon("sliders"), "Scenario Builder (21 Pre-Outcome Inputs)"),
        status = "primary", width = 6,
        p(class = "section-helper", "Pick a quick preset or tailor each group below, then click Estimate Conditional Severity."),
        div(
          class = "preset-row",
          actionButton(
            ns("preset_urban"),
            tagList(
              span(class = "preset-btn-title", icon("city"), " Urban Daylight Car"),
              span(class = "preset-btn-sub", "30 mph · Dry · 16:00 weekday")
            ),
            class = "btn-default preset-btn"
          ),
          actionButton(
            ns("preset_rural"),
            tagList(
              span(class = "preset-btn-title", icon("moon"), " Rural Night Motorcycle"),
              span(class = "preset-btn-sub", "60 mph · Unlit · Single bike · 23:00")
            ),
            class = "btn-warning preset-btn"
          )
        ),

        div(class = "form-section-title", icon("road"), "Road & Speed"),
        fluidRow(
          column(4, selectInput(ns("speed_limit_clean"), "Speed Limit (mph):", choices = c(20, 30, 40, 50, 60, 70), selected = 30)),
          column(4, selectInput(ns("urban_rural_clean"), "Area Type:", choices = pl$urban_rural_clean, selected = "Urban")),
          column(4, selectInput(ns("first_road_class_clean"), "Road Class:", choices = pl$first_road_class_clean, selected = "A"))
        ),
        fluidRow(
          column(6, selectInput(ns("road_type_clean"), "Road Type:", choices = pl$road_type_clean, selected = "Single carriageway")),
          column(6, selectInput(ns("junction_detail_clean"), "Junction Detail:", choices = pl$junction_detail_clean, selected = "T or staggered junction"))
        ),

        div(class = "form-section-title", icon("car"), "Vehicle Profile"),
        fluidRow(
          column(6, selectInput(ns("primary_vehicle_type_clean"), "Primary Vehicle Type:",
                                choices = pl$primary_vehicle_type_clean, selected = "Car / Taxi")),
          column(3, numericInput(ns("number_of_vehicles"), "Vehicles:", value = 2, min = 1, max = 17, step = 1)),
          column(3, selectInput(ns("vehicle_age_band"), "Oldest Age:", choices = pl$vehicle_age_band, selected = "8-12 Years"))
        ),
        fluidRow(
          column(4, checkboxInput(ns("involves_motorcycle"), "Motorcycle", value = FALSE)),
          column(4, checkboxInput(ns("involves_hgv"), "HGV", value = FALSE)),
          column(4, checkboxInput(ns("involves_pedal_cycle"), "Pedal Cycle", value = FALSE))
        ),

        div(class = "form-section-title", icon("cloud-sun"), "Environment & Weather"),
        fluidRow(
          column(4, selectInput(ns("light_conditions_clean"), "Lighting:", choices = pl$light_conditions_clean, selected = "Daylight")),
          column(4, selectInput(ns("weather_clean"), "Weather:", choices = pl$weather_clean, selected = "Fine no high winds")),
          column(4, selectInput(ns("road_surface_clean"), "Road Surface:", choices = pl$road_surface_clean, selected = "Dry"))
        ),

        div(class = "form-section-title", icon("clock"), "Timing"),
        fluidRow(
          column(4, sliderInput(ns("hour"), "Hour of Day:", min = 0, max = 23, value = 16, step = 1)),
          column(4, selectInput(ns("day_of_week_ordered"), "Day of Week:",
                                choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                                selected = "Friday")),
          column(4, selectInput(ns("month_name"), "Month:", choices = month.name, selected = "October"))
        ),

        tags$details(
          class = "advanced-drawer",
          tags$summary(tagList(icon("gear"), " Advanced Site & Junction Controls (Optional)")),
          fluidRow(
            column(6, selectInput(ns("junction_control_clean"), "Junction Control:",
                                  choices = pl$junction_control_clean, selected = "Give way or uncontrolled")),
            column(6, selectInput(ns("pedestrian_crossing_clean"), "Pedestrian Crossing:",
                                  choices = pl$pedestrian_crossing_clean,
                                  selected = "No physical crossing facility within 50m"))
          ),
          fluidRow(
            column(6, selectInput(ns("special_conditions_clean"), "Special Site Conditions:",
                                  choices = pl$special_conditions_clean, selected = "None")),
            column(6, selectInput(ns("carriageway_hazards_clean"), "Carriageway Hazards:",
                                  choices = pl$carriageway_hazards_clean, selected = "None"))
          )
        ),

        tags$br(),
        actionButton(ns("predict_btn"), "Estimate Conditional Severity", icon = icon("calculator"),
                     class = "btn-primary btn-lg btn-block")
      ),

      column(
        width = 6,
        box(
          title = tagList(icon("chart-simple"), "1. Predicted Chances (If a Crash Happens)"),
          status = "info", width = 12,
          uiOutput(ns("scenario_tags")),
          p(class = "section-helper",
            "Predicted chances from our best-calibrated XGBoost model. The dark tick mark shows the 2025 UK average for comparison."),
          plotlyOutput(ns("plot_pred_probs"), height = "225px"),
          uiOutput(ns("prob_summary_text"))
        ),
        box(
          title = tagList(icon("flag"), "2. Recommended Severity Alert (Adjusted Threshold)"),
          status = "danger", width = 12,
          uiOutput(ns("triage_output_box")),
          div(
            class = "callout-banner callout-caution", style = "margin-top: 14px; margin-bottom: 0;",
            div(class = "callout-icon", icon("lightbulb")),
            div(
              tags$strong("Why might this label differ from Box 1? "),
              sprintf("Fatal crashes are very rare (1.4%%), so a normal model almost never predicts Fatal. We boost Serious (×%.1f) and Fatal (×%.1f) only for the final alert label — ",
                      OOF_MULTS$a_serious, OOF_MULTS$a_fatal),
              tags$strong("always look at Box 1"), " for the real predicted chances."
            )
          )
        )
      )
    )
  )
}

mod_prediction_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$preset_urban, {
      updateSelectInput(session, "speed_limit_clean", selected = 30)
      updateSelectInput(session, "urban_rural_clean", selected = "Urban")
      updateNumericInput(session, "number_of_vehicles", value = 2)
      updateSelectInput(session, "primary_vehicle_type_clean", selected = "Car / Taxi")
      updateCheckboxInput(session, "involves_motorcycle", value = FALSE)
      updateCheckboxInput(session, "involves_hgv", value = FALSE)
      updateCheckboxInput(session, "involves_pedal_cycle", value = FALSE)
      updateSelectInput(session, "road_type_clean", selected = "Single carriageway")
      updateSelectInput(session, "light_conditions_clean", selected = "Daylight")
      updateSelectInput(session, "weather_clean", selected = "Fine no high winds")
      updateSelectInput(session, "road_surface_clean", selected = "Dry")
      updateSliderInput(session, "hour", value = 16)
    })

    observeEvent(input$preset_rural, {
      updateSelectInput(session, "speed_limit_clean", selected = 60)
      updateSelectInput(session, "urban_rural_clean", selected = "Rural")
      updateNumericInput(session, "number_of_vehicles", value = 1)
      updateSelectInput(session, "primary_vehicle_type_clean", selected = "Motorcycle / Powered Two-Wheeler")
      updateCheckboxInput(session, "involves_motorcycle", value = TRUE)
      updateCheckboxInput(session, "involves_hgv", value = FALSE)
      updateCheckboxInput(session, "involves_pedal_cycle", value = FALSE)
      updateSelectInput(session, "road_type_clean", selected = "Single carriageway")
      updateSelectInput(session, "light_conditions_clean", selected = "Darkness - no lighting")
      updateSelectInput(session, "weather_clean", selected = "Fine no high winds")
      updateSelectInput(session, "road_surface_clean", selected = "Dry")
      updateSelectInput(session, "junction_detail_clean", selected = "Not at Junction (Within 20m)")
      updateSelectInput(session, "junction_control_clean", selected = "Not Applicable (Non-Junction)")
      updateSliderInput(session, "hour", value = 23)
    })

    pred_result <- eventReactive(input$predict_btn, {
      n_veh <- suppressWarnings(as.numeric(input$number_of_vehicles))
      validate(
        need(!is.na(n_veh) && n_veh >= 1 && n_veh <= 17, "Number of vehicles must be an integer between 1 and 17.")
      )
      new_obs <- tibble(
        speed_limit_clean          = as.numeric(input$speed_limit_clean),
        urban_rural_clean          = factor(input$urban_rural_clean),
        first_road_class_clean     = factor(input$first_road_class_clean),
        road_type_clean            = factor(input$road_type_clean),
        junction_detail_clean      = factor(input$junction_detail_clean),
        junction_control_clean     = factor(input$junction_control_clean),
        pedestrian_crossing_clean  = factor(input$pedestrian_crossing_clean),
        special_conditions_clean   = factor(input$special_conditions_clean),
        carriageway_hazards_clean  = factor(input$carriageway_hazards_clean),
        light_conditions_clean     = factor(input$light_conditions_clean),
        weather_clean              = factor(input$weather_clean),
        road_surface_clean         = factor(input$road_surface_clean),
        number_of_vehicles         = round(n_veh),
        primary_vehicle_type_clean = factor(input$primary_vehicle_type_clean),
        involves_motorcycle        = as.integer(isTRUE(input$involves_motorcycle)),
        involves_hgv               = as.integer(isTRUE(input$involves_hgv)),
        involves_pedal_cycle       = as.integer(isTRUE(input$involves_pedal_cycle)),
        vehicle_age_band           = factor(input$vehicle_age_band),
        hour                       = as.numeric(input$hour),
        day_of_week_ordered        = factor(input$day_of_week_ordered),
        month_name                 = factor(input$month_name)
      )
      res <- predict_collision_severity(new_obs)
      res$scenario <- list(
        area = input$urban_rural_clean,
        speed = paste0(input$speed_limit_clean, " mph"),
        veh = input$primary_vehicle_type_clean,
        light = input$light_conditions_clean,
        time = sprintf("%02d:00", as.integer(input$hour))
      )
      res
    }, ignoreNULL = FALSE)

    output$scenario_tags <- renderUI({
      sc <- pred_result()$scenario
      if (is.null(sc)) return(NULL)
      div(
        class = "scenario-summary-strip",
        span(class = "scenario-tag", icon("location-dot"), sc$area),
        span(class = "scenario-tag", icon("gauge-high"), sc$speed),
        span(class = "scenario-tag", icon("car"), sc$veh),
        span(class = "scenario-tag", icon("sun"), sc$light),
        span(class = "scenario-tag", icon("clock"), sc$time)
      )
    })

    output$plot_pred_probs <- renderPlotly({
      res <- pred_result()
      df_pr <- tibble(
        severity = factor(CLASSES, levels = rev(CLASSES)),
        prob_pct = 100 * as.numeric(res$probs[rev(CLASSES)]),
        base_pct = c(1.43, 24.81, 73.76)
      )
      plot_ly(df_pr) %>%
        add_bars(
          y = ~severity, x = ~prob_pct, orientation = "h",
          name = "Predicted Probability",
          marker = list(color = unname(SEV_COLORS[as.character(df_pr$severity)])),
          text = ~sprintf("%.2f%%", prob_pct), textposition = "outside",
          textfont = list(size = 12, color = "#0F172A"),
          hovertemplate = "<b>%{y}</b><br>Predicted Probability: %{x:.2f}%<extra></extra>"
        ) %>%
        add_markers(
          y = ~severity, x = ~base_pct,
          name = "2025 UK Base Rate",
          marker = list(color = "#0F172A", size = 10, symbol = "line-ns-open", line = list(width = 2.5, color = "#0F172A")),
          hovertemplate = "<b>%{y}</b><br>2025 UK Base Rate: %{x:.2f}%<extra></extra>"
        ) %>%
        style_plotly(
          xaxis = list(title = "Original Conditional Probability (%)", range = c(0, 112), gridcolor = "#E2E8F0", zeroline = FALSE),
          yaxis = list(title = "", showgrid = FALSE),
          legend = list(orientation = "h", x = 0.14, y = -0.28),
          margin = list(l = 65, r = 35, t = 8, b = 55)
        )
    })

    output$prob_summary_text <- renderUI({
      res <- pred_result()
      p <- res$probs
      fatal_lift <- p["Fatal"] / 0.01431
      lift_cls <- if (fatal_lift >= 2) "lift-pill" else if (fatal_lift >= 1.1) "lift-pill lift-med" else "lift-pill lift-low"
      tagList(
        div(
          class = "prob-summary-grid",
          div(class = "prob-mini-card",
              div(class = "prob-mini-label", "Slight"),
              div(class = "prob-mini-val", style = "color:#2563EB;", sprintf("%.1f%%", 100 * p["Slight"])),
              div(class = "prob-mini-base", "Base: 73.8%")),
          div(class = "prob-mini-card",
              div(class = "prob-mini-label", "Serious"),
              div(class = "prob-mini-val", style = "color:#D97706;", sprintf("%.1f%%", 100 * p["Serious"])),
              div(class = "prob-mini-base", "Base: 24.8%")),
          div(class = "prob-mini-card",
              div(class = "prob-mini-label", "Fatal"),
              div(class = "prob-mini-val", style = "color:#DC2626;", sprintf("%.2f%%", 100 * p["Fatal"])),
              div(class = "prob-mini-base", "Base: 1.43%"))
        ),
        div(
          class = "prob-lift-bar",
          span(tags$strong("Highest raw chance: "), res$default_class),
          span(class = lift_cls, sprintf("Fatal chance: %.2fx UK average", fatal_lift))
        )
      )
    })

    output$triage_output_box <- renderUI({
      res <- pred_result()
      cls <- res$triage_class
      ic <- if (cls == "Fatal") "triangle-exclamation" else if (cls == "Serious") "kit-medical" else "shield-halved"
      note <- if (cls == "Fatal") {
        "Higher-than-usual chance of a Fatal outcome compared with the average crash."
      } else if (cls == "Serious") {
        "Higher-than-usual chance of a Serious injury for this scenario."
      } else {
        "Below the Serious/Fatal alert bar — most likely a minor injury crash."
      }
      div(
        class = paste0("triage-result-card triage-card-", cls),
        div(class = "triage-eyebrow", "Adjusted Severity Alert (For Triage)"),
        span(class = paste0("pred-badge pred-", cls), icon(ic), toupper(cls)),
        div(class = "triage-caption", note)
      )
    })
  })
}
