# ==============================================================================
# Module 1: Overview (Dataset Statistics, Severity Distribution & Key Findings)
# ==============================================================================

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # Quick-Jump Navigation Strip
    div(
      class = "quick-jump-strip",
      span(class = "quick-jump-label", "Quick jump"),
      actionButton(ns("jump_eda"), tagList(icon("chart-column"), "Explore Patterns"), class = "quick-jump-btn"),
      actionButton(ns("jump_map"), tagList(icon("map-location-dot"), "Hotspot Map"), class = "quick-jump-btn"),
      actionButton(ns("jump_ml"), tagList(icon("brain"), "Compare Models"), class = "quick-jump-btn"),
      actionButton(ns("jump_pred"), tagList(icon("bolt"), "Try Estimator"), class = "quick-jump-btn primary-jump")
    ),

    div(
      class = "callout-banner callout-scope",
      div(class = "callout-icon", icon("circle-info")),
      div(
        tags$strong("What this project studies: "),
        tags$strong("306,710 real police-reported road crashes"),
        " in Great Britain from the UK Government (DfT STATS19, 2023–2025). ",
        tags$strong("Important note: "),
        "These are crash counts only (we don't have traffic volume), so busy cities have more crashes simply because more cars drive there."
      )
    ),

    fluidRow(
      column(width = 3, uiOutput(ns("kpi_total"))),
      column(width = 3, uiOutput(ns("kpi_fatal"))),
      column(width = 3, uiOutput(ns("kpi_serious"))),
      column(width = 3, uiOutput(ns("kpi_slight")))
    ),

    fluidRow(
      box(
        title = tagList(icon("chart-pie"), "Crash Severity Breakdown (2023–2025)"),
        status = "primary", solidHeader = FALSE, width = 5,
        p(class = "section-helper", "3 in 4 crashes are Slight; Fatal crashes are rare (about 1.5% of all crashes)."),
        plotlyOutput(ns("plot_severity_dist"), height = "340px")
      ),
      box(
        title = tagList(icon("chart-line"), "Yearly Crashes & Serious/Fatal Share (2023–2025)"),
        status = "info", solidHeader = FALSE, width = 7,
        p(class = "section-helper", "Bars = total crashes per year. Red line = % of crashes that were Serious or Fatal (KSI)."),
        plotlyOutput(ns("plot_yearly_trend"), height = "340px")
      )
    ),

    fluidRow(
      box(
        title = tagList(icon("lightbulb"), "Main Takeaways"),
        status = "success", solidHeader = FALSE, width = 12,
        fluidRow(
          column(
            width = 4,
            div(
              class = "finding-card",
              div(
                class = "finding-head",
                div(class = "finding-icon fi-blue", icon("clock")),
                tags$h4(class = "finding-title", "When & Where It's Worse")
              ),
              tags$ul(
                class = "finding-list",
                tags$li("Most crashes happen at afternoon rush hour ", span(class = "metric-chip", "3–6 PM"), ", but the deadliest crashes happen late at night ", span(class = "metric-chip", "12–5 AM"), "."),
                tags$li("Fast rural roads (", span(class = "metric-chip", "60–70 mph"), ") have a much higher share of Fatal/Serious crashes than slow city roads (20–30 mph)."),
                tags$li("Fatal share stayed nearly flat (", span(class = "metric-chip", "1.46% → 1.43%"), "); Serious rose slightly after the 2024 UK reporting update.")
              )
            )
          ),
          column(
            width = 4,
            div(
              class = "finding-card",
              div(
                class = "finding-head",
                div(class = "finding-icon fi-teal", icon("location-crosshairs")),
                tags$h4(class = "finding-title", "Stats & Hotspots")
              ),
              tags$ul(
                class = "finding-list",
                tags$li("All tested factors are statistically real (", span(class = "metric-chip", "p < 0.001"), "), but no single factor alone explains severity (", span(class = "metric-chip", "V ≤ 0.10"), ")."),
                tags$li("Crashes strongly cluster together in cities (Moran's I = ", span(class = "metric-chip", "0.78"), ", close to 1 = strong clustering)."),
                tags$li("Just ", span(class = "metric-chip", "374"), " hotspot zones hold ", span(class = "metric-chip", "63.8%"), " of all crashes in Great Britain (mostly big cities).")
              )
            )
          ),
          column(
            width = 4,
            div(
              class = "finding-card",
              div(
                class = "finding-head",
                div(class = "finding-icon fi-indigo", icon("microchip")),
                tags$h4(class = "finding-title", "Machine Learning (2025 Test)")
              ),
              tags$ul(
                class = "finding-list",
                tags$li("Trained on 2023–2024 using ", span(class = "metric-chip", "21"), " before-crash inputs (no cheating/leakage), then tested once on unseen 2025 data."),
                tags$li("XGBoost gives the most accurate probability estimates (error < ", span(class = "metric-chip", "0.1%"), " for Fatal; Log-Loss = ", span(class = "metric-chip", "0.589"), ")."),
                tags$li("Because Fatal crashes are rare, lowering the warning bar boosts overall balance (Macro-F1 = ", span(class = "metric-chip", "0.432"), ") and catches more severe cases.")
              )
            )
          )
        )
      )
    )
  )
}

mod_overview_server <- function(id, parent_session = NULL) {
  moduleServer(id, function(input, output, session) {
    if (!is.null(parent_session)) {
      observeEvent(input$jump_eda,  updateTabItems(parent_session, "sidebar_tabs", selected = "eda"))
      observeEvent(input$jump_map,  updateTabItems(parent_session, "sidebar_tabs", selected = "geographical"))
      observeEvent(input$jump_ml,   updateTabItems(parent_session, "sidebar_tabs", selected = "ml"))
      observeEvent(input$jump_pred, updateTabItems(parent_session, "sidebar_tabs", selected = "prediction"))
    }

    sev_counts <- ACCIDENTS_EDA %>%
      count(target_severity) %>%
      mutate(pct = 100 * n / sum(n))

    n_tot <- sum(sev_counts$n)
    n_fat <- sev_counts$n[sev_counts$target_severity == "Fatal"]
    n_ser <- sev_counts$n[sev_counts$target_severity == "Serious"]
    n_sli <- sev_counts$n[sev_counts$target_severity == "Slight"]

    pct_fat <- 100 * n_fat / n_tot
    pct_ser <- 100 * n_ser / n_tot
    pct_sli <- 100 * n_sli / n_tot

    output$kpi_total <- renderUI({
      kpi_card(
        label = "Total Road Crashes",
        value = comma(n_tot),
        subtitle = "Great Britain · 2023–2025",
        badge = "All records",
        icon_name = "car-burst",
        accent = "indigo",
        pct = 100
      )
    })
    output$kpi_fatal <- renderUI({
      kpi_card(
        label = "Fatal Crashes",
        value = comma(n_fat),
        subtitle = "Rare, but most critical",
        badge = sprintf("%.2f%% share", pct_fat),
        icon_name = "triangle-exclamation",
        accent = "red",
        pct = pct_fat
      )
    })
    output$kpi_serious <- renderUI({
      kpi_card(
        label = "Serious Crashes",
        value = comma(n_ser),
        subtitle = "Serious injury reported",
        badge = sprintf("%.2f%% share", pct_ser),
        icon_name = "kit-medical",
        accent = "amber",
        pct = pct_ser
      )
    })
    output$kpi_slight <- renderUI({
      kpi_card(
        label = "Slight Crashes",
        value = comma(n_sli),
        subtitle = "Minor injury (most common)",
        badge = sprintf("%.2f%% share", pct_sli),
        icon_name = "shield-halved",
        accent = "blue",
        pct = pct_sli
      )
    })

    output$plot_severity_dist <- renderPlotly({
      plot_ly(
        sev_counts,
        labels = ~target_severity,
        values = ~n,
        type = "pie",
        hole = 0.62,
        textinfo = "label+percent",
        textposition = "outside",
        hovertemplate = "<b>%{label}</b><br>Crashes: %{value:,}<br>Share: %{percent}<extra></extra>",
        marker = list(
          colors = unname(SEV_COLORS[as.character(sev_counts$target_severity)]),
          line = list(color = "#FFFFFF", width = 2.5)
        )
      ) %>%
        style_plotly(
          showlegend = TRUE,
          legend = list(orientation = "h", x = 0.14, y = -0.06),
          margin = list(t = 22, b = 38, l = 18, r = 18),
          annotations = list(
            list(
              text = sprintf("<b>%.1fK</b><br><span style='font-size:11px;color:#64748B;'>Crashes</span>", n_tot / 1000),
              x = 0.5, y = 0.5, font = list(size = 20, color = "#0F172A"),
              showarrow = FALSE
            )
          )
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
          x = ~factor(year), y = ~total, name = "Total Crashes",
          width = 0.52,
          marker = list(color = "#1E3A8A"),
          hovertemplate = "<b>Year %{x}</b><br>Crashes: %{y:,}<extra></extra>"
        ) %>%
        add_trace(
          x = ~factor(year), y = ~ksi_pct, name = "Serious + Fatal (%)",
          type = "scatter", mode = "lines+markers+text",
          text = ~sprintf("%.1f%%", ksi_pct),
          textposition = "top center",
          textfont = list(size = 11.5, color = "#DC2626"),
          yaxis = "y2",
          line = list(color = "#EF4444", width = 3),
          marker = list(color = "#FFFFFF", size = 10, line = list(color = "#EF4444", width = 3)),
          hovertemplate = "<b>Year %{x}</b><br>Serious + Fatal: %{y:.2f}%<extra></extra>"
        ) %>%
        style_plotly(
          xaxis = list(title = "Year", showgrid = FALSE),
          yaxis = list(title = "Total Crashes", range = c(0, 125000), gridcolor = "#E2E8F0", zeroline = FALSE),
          yaxis2 = list(title = "Serious + Fatal Share (%)", overlaying = "y", side = "right", range = c(0, 34), showgrid = FALSE),
          legend = list(orientation = "h", x = 0.16, y = -0.18),
          margin = list(t = 20, b = 55, l = 65, r = 60)
        )
    })
  })
}
