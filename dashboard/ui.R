# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: dashboard/ui.R
# ==============================================================================

ui <- dashboardPage(
  skin = "blue",
  title = "UK Road Accident Analytics (Pure R)",

  dashboardHeader(
    titleWidth = 264,
    title = div(
      class = "brand-wrap",
      span(class = "brand-logo-mark", icon("road")),
      div(
        class = "brand-text",
        span(class = "brand-title", "RoadLens UK"),
        span(class = "brand-sub", "STATS19 Analytics")
      )
    ),
    tags$li(
      class = "dropdown",
      div(
        class = "navbar-custom-right",
        span(
          class = "nav-status-pill",
          span(class = "nav-status-dot"),
          "DfT 2023–2025  ·  306,710 collisions"
        ),
        actionLink(
          "nav_go_predict",
          tagList(icon("bolt"), "Severity Estimator"),
          class = "nav-cta-btn"
        )
      )
    )
  ),

  dashboardSidebar(
    width = 264,
    sidebarMenu(
      id = "sidebar_tabs",
      tags$li(class = "sidebar-section-label", "Explore & Discover"),
      menuItem("Overview", tabName = "overview", icon = icon("gauge-high")),
      menuItem("Explore Data", tabName = "eda", icon = icon("chart-column")),
      menuItem("Statistics", tabName = "statistics", icon = icon("square-root-variable")),
      menuItem("Map & Hotspots", tabName = "geographical", icon = icon("map-location-dot")),
      tags$li(class = "sidebar-section-label", "Model & Predict"),
      menuItem("Model Performance", tabName = "ml", icon = icon("brain")),
      menuItem("Severity Estimator", tabName = "prediction", icon = icon("sliders")),
      tags$li(class = "sidebar-section-label", "Reference"),
      menuItem("Data & Methods", tabName = "methodology", icon = icon("book-open"))
    ),
    div(
      class = "sidebar-disclaimer",
      div(class = "sidebar-footer-title", icon("shield-halved"), "UK DfT STATS19"),
      div(
        class = "sidebar-footer-stats",
        div(class = "sf-stat", tags$strong("306.7K"), span("Crashes")),
        div(class = "sf-stat", tags$strong("21"), span("Inputs"))
      ),
      "100% Pure R Project.",
      tags$br(),
      "Shows crash counts (not traffic volume). Predictions assume a crash already happened."
    )
  ),

  dashboardBody(
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Plus+Jakarta+Sans:wght@600;700;800&display=swap"
      ),
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    uiOutput("page_context"),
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
