# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: dashboard/ui.R
# ==============================================================================

ui <- dashboardPage(
  skin = "blue",
  title = "UK Road Accident Analytics (Pure R)",

  dashboardHeader(
    title = span(icon("road"), " Road Accident Analytics"),
    titleWidth = 260
  ),

  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "sidebar_tabs",
      menuItem("1. Overview", tabName = "overview", icon = icon("gauge-high")),
      menuItem("2. Exploratory Data Analysis", tabName = "eda", icon = icon("chart-column")),
      menuItem("3. Statistical Analysis", tabName = "statistics", icon = icon("square-root-variable")),
      menuItem("4. Geographical & Hotspots", tabName = "geographical", icon = icon("map-location-dot")),
      menuItem("5. Machine Learning", tabName = "ml", icon = icon("brain")),
      menuItem("6. Severity Prediction", tabName = "prediction", icon = icon("sliders")),
      menuItem("7. Data & Methodology", tabName = "methodology", icon = icon("book-open"))
    ),
    div(
      class = "sidebar-disclaimer",
      tags$strong("UK DfT STATS19 (2023–2025)"),
      tags$br(),
      "306,710 police-reported personal-injury collisions in Great Britain.",
      tags$br(), tags$br(),
      "Pure R Analytics Platform.",
      tags$br(),
      "Counts ≠ exposure-adjusted risk. Predictions are conditional on a recorded collision."
    )
  ),

  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    tabItems(
      tabItem(tabName = "overview",     mod_overview_ui("overview")),
      tabItem(tabName = "eda",          mod_eda_ui("eda")),
      tabItem(tabName = "statistics",   mod_statistics_ui("statistics")),
      tabItem(tabName = "geographical", mod_geographical_ui("geographical")),
      tabItem(tabName = "ml",           mod_ml_ui("ml")),
      tabItem(tabName = "prediction",   mod_prediction_ui("prediction")),
      tabItem(tabName = "methodology",  mod_methodology_ui("methodology"))
    )
  )
)
