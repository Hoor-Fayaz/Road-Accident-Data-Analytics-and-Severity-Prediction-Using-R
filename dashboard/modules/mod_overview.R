# ==============================================================================
# Module 1: Overview (Dataset Statistics, Severity Distribution & Key Findings)
# ==============================================================================

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "callout-scope",
      tags$strong("Dataset Scope & Interpretation: "),
      "This platform analyzes ", tags$strong("306,710 police-reported personal-injury road collisions"),
      " across Great Britain from the official UK Department for Transport (DfT) STATS19 Open Dataset (2023–2025). ",
      "All counts reflect recorded collisions without traffic-volume, vehicle-kilometre, or population exposure denominators; ",
      "high counts indicate collision concentration, not exposure-adjusted road-safety risk."
    ),
    fluidRow(
      valueBoxOutput(ns("kpi_total"), width = 3),
      valueBoxOutput(ns("kpi_fatal"), width = 3),
      valueBoxOutput(ns("kpi_serious"), width = 3),
      valueBoxOutput(ns("kpi_slight"), width = 3)
    ),
    fluidRow(
      box(
        title = "Collision Severity Distribution (2023–2025)",
        status = "primary", solidHeader = FALSE, width = 5,
        plotlyOutput(ns("plot_severity_dist"), height = "340px")
      ),
      box(
        title = "Annual Recorded Collisions & Conditional KSI Share (2023–2025)",
        status = "info", solidHeader = FALSE, width = 7,
        plotlyOutput(ns("plot_yearly_trend"), height = "340px")
      )
    ),
    fluidRow(
      box(
        title = "Key Analytical Findings Across Phases 3–7",
        status = "success", solidHeader = FALSE, width = 12,
        fluidRow(
          column(
            width = 4,
            tags$h4(tags$strong("Temporal & Environmental Patterns")),
            tags$ul(
              tags$li("Peak collision volume occurs during afternoon weekday commutes (15:00–18:00), whereas conditional Fatal/Serious shares peak during late-night/early-morning darkness (00:00–05:00)."),
              tags$li("Rural and 60–70 mph speed zones exhibit substantially higher conditional Fatal and KSI proportions than urban 20–30 mph zones."),
              tags$li("The 2024 STATS19 modernization increased 'Unknown' junction-detail codes (2.30% -> 8.01%) alongside a +1.90 pp rise in Serious share (2023–2024 vs. 2025); Fatal share stayed flat (1.46% -> 1.49% -> 1.43%).")
            )
          ),
          column(
            width = 4,
            tags$h4(tags$strong("Statistical & Spatial Concentration")),
            tags$ul(
              tags$li("All primary pre-outcome categorical associations with severity are statistically significant under family-wise BH-FDR (p < 0.001), though individual Cramér's V effect sizes are modest (V <= 0.101)."),
              tags$li("Complete Great Britain 10 km hexagonal lattice (3,040 land cells, EPSG:27700) shows strong spatial autocorrelation (Global Moran's I = 0.7846, p = 0.001)."),
              tags$li("374 LISA High-High hotspot hexagons hold 63.78% of all recorded collisions (complete-lattice Gini = 0.8087), reflecting urban traffic concentration.")
            )
          ),
          column(
            width = 4,
            tags$h4(tags$strong("Predictive Modeling (Untouched 2025 Holdout)")),
            tags$ul(
              tags$li("Trained strictly on 2023–2024 (205,185 rows) with 21 pre-outcome predictors (0 leakage) and tested once on 2025 (101,525 rows) with B = 2,000 bootstrap CIs."),
              tags$li("XGBoost (Unweighted) delivers the best probability calibration (Log-Loss = 0.589, Fatal ECE = 0.00078) and ranking (Fatal PR-AUC = 0.0722, 5.05x prevalence; Macro ROC-AUC = 0.712)."),
              tags$li("Pairing unweighted XGBoost with 2023–2024 OOF decision multipliers (1.0 / 2.4 / 12.0) achieves the highest Macro-F1 (0.432), while XGBoost (Weighted, gamma = 0.75) achieves the highest Balanced Accuracy (0.473, 30.2% Fatal recall).")
            )
          )
        )
      )
    )
  )
}

mod_overview_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    sev_counts <- ACCIDENTS_EDA %>%
      count(target_severity) %>%
      mutate(pct = 100 * n / sum(n))

    n_tot <- sum(sev_counts$n)
    n_fat <- sev_counts$n[sev_counts$target_severity == "Fatal"]
    n_ser <- sev_counts$n[sev_counts$target_severity == "Serious"]
    n_sli <- sev_counts$n[sev_counts$target_severity == "Slight"]

    output$kpi_total <- renderValueBox({
      valueBox(comma(n_tot), "Total Recorded Collisions (2023–2025)", icon = icon("car-burst"), color = "navy")
    })
    output$kpi_fatal <- renderValueBox({
      valueBox(sprintf("%s (%.2f%%)", comma(n_fat), 100 * n_fat / n_tot),
               "Fatal Collisions", icon = icon("triangle-exclamation"), color = "red")
    })
    output$kpi_serious <- renderValueBox({
      valueBox(sprintf("%s (%.2f%%)", comma(n_ser), 100 * n_ser / n_tot),
               "Serious Collisions", icon = icon("kit-medical"), color = "yellow")
    })
    output$kpi_slight <- renderValueBox({
      valueBox(sprintf("%s (%.2f%%)", comma(n_sli), 100 * n_sli / n_tot),
               "Slight Collisions", icon = icon("shield-halved"), color = "blue")
    })

    output$plot_severity_dist <- renderPlotly({
      plot_ly(
        sev_counts,
        labels = ~target_severity,
        values = ~n,
        type = "pie",
        hole = 0.52,
        textinfo = "label+percent",
        hovertemplate = "<b>%{label}</b><br>Collisions: %{value:,}<br>Share: %{percent}<extra></extra>",
        marker = list(colors = unname(SEV_COLORS[as.character(sev_counts$target_severity)]))
      ) %>%
        layout(
          showlegend = TRUE,
          legend = list(orientation = "h", x = 0.15, y = -0.05),
          margin = list(t = 15, b = 35, l = 10, r = 10)
        )
    })

    output$plot_yearly_trend <- renderPlotly({
      yr_df <- ACCIDENTS_EDA %>%
        group_by(year) %>%
        summarise(
          total = n(),
          ksi_pct = 100 * mean(target_severity %in% c("Fatal", "Serious")),
          fatal_pct = 100 * mean(target_severity == "Fatal"),
          .groups = "drop"
        )
      plot_ly(yr_df) %>%
        add_bars(
          x = ~factor(year), y = ~total, name = "Total Recorded Collisions",
          marker = list(color = "#1E3A8A"),
          hovertemplate = "<b>Year %{x}</b><br>Collisions: %{y:,}<extra></extra>"
        ) %>%
        add_trace(
          x = ~factor(year), y = ~ksi_pct, name = "Conditional KSI Share (%)",
          type = "scatter", mode = "lines+markers",
          yaxis = "y2", line = list(color = "#DC2626", width = 3),
          marker = list(color = "#DC2626", size = 9),
          hovertemplate = "<b>Year %{x}</b><br>Conditional KSI: %{y:.2f}%<extra></extra>"
        ) %>%
        layout(
          xaxis = list(title = "Collision Year"),
          yaxis = list(title = "Recorded Collisions", range = c(0, 120000)),
          yaxis2 = list(title = "Conditional KSI Share (%)", overlaying = "y", side = "right", range = c(0, 32)),
          legend = list(orientation = "h", x = 0.1, y = -0.18),
          margin = list(t = 15, b = 55, l = 60, r = 60)
        )
    })
  })
}
