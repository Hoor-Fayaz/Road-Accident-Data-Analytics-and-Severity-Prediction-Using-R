# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: dashboard/server.R
# ==============================================================================

server <- function(input, output, session) {
  # Top-right navbar CTA shortcut to Severity Estimator
  observeEvent(input$nav_go_predict, {
    updateTabItems(session, "sidebar_tabs", selected = "prediction")
  })

  page_contexts <- list(
    overview = list(
      eyebrow = "START HERE  ·  UK ROAD CRASHES (2023–2025)",
      title = "Road safety at a glance",
      description = "A quick summary of 306,710 real UK road crashes, yearly trends, and the main takeaways from our whole project.",
      icon = "gauge-high",
      theme = ""
    ),
    eda = list(
      eyebrow = "EXPLORE PATTERNS  ·  7 LIVE FILTERS",
      title = "When and why crashes happen",
      description = "Filter by year, area, road, weather, lighting, or vehicle type to see how crash counts and severity change.",
      icon = "chart-column",
      theme = ""
    ),
    statistics = list(
      eyebrow = "STATISTICAL TESTS  ·  REAL VS. CHANCE",
      title = "Which patterns are real?",
      description = "Simple checks showing whether differences in crash severity are real, how strong each factor is, and what the gaps look like.",
      icon = "square-root-variable",
      theme = "hero-indigo"
    ),
    geographical = list(
      eyebrow = "MAP & HOTSPOTS  ·  NO API NEEDED",
      title = "Where crashes cluster most",
      description = "Explore Great Britain's crash hotspots on an offline map, plus a searchable table of all 353 local districts.",
      icon = "map-location-dot",
      theme = "hero-teal"
    ),
    ml = list(
      eyebrow = "MACHINE LEARNING  ·  TESTED ON 2025",
      title = "How well do our models work?",
      description = "Compare 10 models on unseen 2025 crashes to see which one predicts best, which factors matter most, and how reliable the odds are.",
      icon = "brain",
      theme = "hero-indigo"
    ),
    prediction = list(
      eyebrow = "TRY IT LIVE  ·  BEFORE-CRASH INPUTS ONLY",
      title = "Crash severity estimator",
      description = "Pick a road scenario to see how likely a crash is to be Slight, Serious, or Fatal — plus a separate alert label.",
      icon = "sliders",
      theme = "hero-crimson"
    ),
    methodology = list(
      eyebrow = "PROJECT DETAILS  ·  DOWNLOADS & AUDITS",
      title = "Data, rules & downloads",
      description = "See where the UK government data came from, our project limits, quality checks, and downloadable CSV reports.",
      icon = "book-open",
      theme = "hero-amber"
    )
  )

  output$page_context <- renderUI({
    active_tab <- input$sidebar_tabs
    if (is.null(active_tab) || !active_tab %in% names(page_contexts)) {
      active_tab <- "overview"
    }
    page <- page_contexts[[active_tab]]

    div(
      class = paste("page-hero", page$theme),
      div(
        class = "page-hero-left",
        div(class = "hero-icon-badge", icon(page$icon)),
        div(
          p(class = "page-eyebrow", page$eyebrow),
          tags$h1(class = "hero-title", page$title),
          p(class = "page-description", page$description)
        )
      ),
      div(
        class = "page-hero-right",
        div(
          class = "hero-chips",
          span(class = "context-chip", icon("database"), "306,710 collisions"),
          span(class = "context-chip", icon("location-dot"), "Great Britain")
        )
      )
    )
  })

  mod_overview_server("overview", parent_session = session)
  mod_eda_server("eda")
  mod_statistics_server("statistics")
  mod_geographical_server("geographical")
  mod_ml_server("ml")
  mod_prediction_server("prediction")
  mod_methodology_server("methodology")
}
