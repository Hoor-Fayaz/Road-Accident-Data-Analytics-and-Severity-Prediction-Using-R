# ==============================================================================
# Module 6: Interactive Conditional Severity Prediction (Pre-Outcome Only)
# ==============================================================================

mod_prediction_ui <- function(id) {
  ns <- NS(id)
  pl <- ML_BUNDLE$predictor_levels

  tagList(
    div(
      class = "callout-triage",
      tags$strong("Critical Scope Disclaimer: "),
      "This tool predicts ", tags$strong("collision severity (Slight, Serious, Fatal) conditional on a police-reported UK STATS19 collision having occurred"),
      ", using strictly pre-outcome road, environmental, temporal, and vehicle characteristics. ",
      "It does ", tags$strong("NOT"), " predict the probability that an accident will occur, nor does it use post-outcome variables (such as casualty counts or police attendance)."
    ),
    fluidRow(
      box(
        title = "Pre-Outcome Collision Characteristics (21 Model Inputs)",
        status = "primary", width = 6,
        fluidRow(
          column(6, actionButton(ns("preset_urban"), "Preset: Urban 30 mph Car Daylight", class = "btn-default btn-sm btn-block")),
          column(6, actionButton(ns("preset_rural"), "Preset: Rural 60 mph Motorcycle Night", class = "btn-warning btn-sm btn-block"))
        ),
        tags$hr(style = "margin: 10px 0;"),
        fluidRow(
          column(4, selectInput(ns("speed_limit_clean"), "Speed Limit (mph):", choices = c(20, 30, 40, 50, 60, 70), selected = 30)),
          column(4, selectInput(ns("urban_rural_clean"), "Area Type:", choices = pl$urban_rural_clean, selected = "Urban")),
          column(4, numericInput(ns("number_of_vehicles"), "Vehicles Involved:", value = 2, min = 1, max = 17, step = 1))
        ),
        fluidRow(
          column(6, selectInput(ns("primary_vehicle_type_clean"), "Primary Vehicle Type:",
                                choices = pl$primary_vehicle_type_clean, selected = "Car / Taxi")),
          column(6, selectInput(ns("vehicle_age_band"), "Oldest Vehicle Age Band:",
                                choices = pl$vehicle_age_band, selected = "8-12 Years"))
        ),
        fluidRow(
          column(4, checkboxInput(ns("involves_motorcycle"), "Involves Motorcycle", value = FALSE)),
          column(4, checkboxInput(ns("involves_hgv"), "Involves HGV", value = FALSE)),
          column(4, checkboxInput(ns("involves_pedal_cycle"), "Involves Pedal Cycle", value = FALSE))
        ),
        fluidRow(
          column(6, selectInput(ns("road_type_clean"), "Road Type:",
                                choices = pl$road_type_clean, selected = "Single carriageway")),
          column(6, selectInput(ns("first_road_class_clean"), "Road Class:",
                                choices = pl$first_road_class_clean, selected = "A"))
        ),
        fluidRow(
          column(6, selectInput(ns("light_conditions_clean"), "Lighting Conditions:",
                                choices = pl$light_conditions_clean, selected = "Daylight")),
          column(6, selectInput(ns("weather_clean"), "Weather Conditions:",
                                choices = pl$weather_clean, selected = "Fine no high winds"))
        ),
        fluidRow(
          column(6, selectInput(ns("road_surface_clean"), "Road Surface:",
                                choices = pl$road_surface_clean, selected = "Dry")),
          column(6, selectInput(ns("junction_detail_clean"), "Junction Detail:",
                                choices = pl$junction_detail_clean, selected = "T or staggered junction"))
        ),
        fluidRow(
          column(4, sliderInput(ns("hour"), "Hour of Day:", min = 0, max = 23, value = 16, step = 1)),
          column(4, selectInput(ns("day_of_week_ordered"), "Day of Week:",
                                choices = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
                                selected = "Friday")),
          column(4, selectInput(ns("month_name"), "Month:",
                                choices = month.name, selected = "October"))
        ),
        tags$details(
          tags$summary(tags$strong("Advanced Site & Junction Controls (Optional)")),
          tags$br(),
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
          title = "1. Original XGBoost Predicted Probabilities (Unweighted)",
          status = "info", width = 12,
          p(class = "text-muted", style = "font-size: 12.5px;",
            "Original predicted probabilities from the unweighted XGBoost model trained on 2023–2024 (no post-hoc calibration model fitted; 2025 holdout empirical Fatal ECE = 0.00078, Log-Loss = 0.589). ",
            "Compare against 2025 UK base rates: Slight 73.8% | Serious 24.8% | Fatal 1.43%."),
          plotlyOutput(ns("plot_pred_probs"), height = "240px"),
          uiOutput(ns("prob_summary_text"))
        ),
        box(
          title = "2. OOF-Threshold-Adjusted Triage Classification (Decision Boundary)",
          status = "danger", width = 12,
          uiOutput(ns("triage_output_box")),
          div(
            class = "callout-caution", style = "margin-top: 12px; margin-bottom: 0;",
            tags$strong("Decision-Rule Distinction: "),
            sprintf("This triage label applies decision multipliers (Slight = 1.0, Serious = %.1f, Fatal = %.1f) tuned strictly on 2023–2024 out-of-fold predictions to maximize Macro-F1. ",
                    OOF_MULTS$a_serious, OOF_MULTS$a_fatal),
            "These multipliers alter only the hard-class decision boundary and do ", tags$strong("not"),
            " represent probability estimates. Refer to Box 1 above for the original XGBoost predicted probabilities."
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

    # Compute initial prediction on load and update whenever button is clicked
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
      predict_collision_severity(new_obs)
    }, ignoreNULL = FALSE)

    output$plot_pred_probs <- renderPlotly({
      res <- pred_result()
      df_pr <- tibble(
        severity = factor(CLASSES, levels = rev(CLASSES)),
        prob_pct = 100 * as.numeric(res$probs[rev(CLASSES)])
      )
      plot_ly(
        df_pr, y = ~severity, x = ~prob_pct, type = "bar", orientation = "h",
        marker = list(color = unname(SEV_COLORS[as.character(df_pr$severity)])),
        text = ~sprintf("%.2f%%", prob_pct), textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Original XGBoost Predicted Probability: %{x:.2f}%<extra></extra>"
      ) %>%
        layout(
          xaxis = list(title = "Original Conditional Probability (%)", range = c(0, 108)),
          yaxis = list(title = ""),
          margin = list(l = 70, r = 35, t = 10, b = 40)
        )
    })

    output$prob_summary_text <- renderUI({
      res <- pred_result()
      p <- res$probs
      fatal_lift <- p["Fatal"] / 0.01431
      div(
        style = "margin-top: 8px; padding: 10px 14px; background: #F8FAFC; border-radius: 6px; border: 1px solid #E2E8F0;",
        tags$p(style = "margin-bottom: 4px;",
               tags$strong("Unadjusted Argmax Class: "), res$default_class,
               " | ", tags$strong("Fatal Relative Lift vs. 2025 Base Rate (1.43%): "),
               sprintf("%.2fx", fatal_lift)),
        tags$p(style = "margin-bottom: 0; font-size: 12.5px; color: #475569;",
               sprintf("Exact original probabilities: Slight = %.2f%% | Serious = %.2f%% | Fatal = %.2f%%",
                       100 * p["Slight"], 100 * p["Serious"], 100 * p["Fatal"]))
      )
    })

    output$triage_output_box <- renderUI({
      res <- pred_result()
      cls <- res$triage_class
      div(
        style = "text-align: center; padding: 10px 0;",
        tags$p(style = "margin-bottom: 8px; font-size: 13.5px; color: #475569;",
               "OOF-Threshold-Adjusted Hard-Class Triage Decision:"),
        span(class = paste0("pred-badge pred-", cls), toupper(cls))
      )
    })
  })
}
