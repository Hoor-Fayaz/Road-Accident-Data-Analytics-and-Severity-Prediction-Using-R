# ==============================================================================
# Module 7: Data, Methodology, Quality Audit, Attribution & Downloads
# ==============================================================================

mod_methodology_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = tagList(icon("landmark"), "Where Our Data Comes From"),
        status = "primary", width = 7,
        div(
          class = "fact-chip-row",
          span(class = "fact-chip", icon("certificate"), "Free UK Open Data"),
          span(class = "fact-chip", icon("code"), "100% Pure R"),
          span(class = "fact-chip", icon("database"), "306,710 Crashes"),
          span(class = "fact-chip", icon("circle-check"), "0 Rows Deleted")
        ),
        tags$p(
          tags$strong("Data Source: "),
          "Official ", tags$strong("UK Department for Transport (DfT) STATS19"),
          " Road Safety dataset (2023, 2024, and 2025), combining Collision and Vehicle tables under the ",
          tags$strong("Open Government Licence v3.0"), "."
        ),
        tags$p(
          tags$strong("Data Safety & Checks: "),
          "Every original row is kept safe (never overwritten or blindly deleted). File fingerprints (MD5) confirm raw and cleaned data stay intact:",
          tags$br(),
          tags$code("Raw MD5: c76b8e8001631355369365a41d703994"), " ",
          tags$code("Cleaned MD5: 9e523a3f08fee5d011894862e35a2893")
        ),
        tags$p(
          tags$strong("Pure-R Project: "),
          "Built entirely in R — zero Python or computer-vision code."
        ),
        tags$hr(style = "margin: 14px 0;"),
        tags$h4(style = "font-size: 13.5px; font-weight: 700; margin-bottom: 10px;",
                icon("download"), " Download Summary Tables (CSV)"),
        fluidRow(
          column(4, downloadButton(ns("dl_clean"), "Data Cleaning Summary", class = "dl-card-btn btn-block")),
          column(4, downloadButton(ns("dl_stats"), "Statistical Tests", class = "dl-card-btn btn-block")),
          column(4, downloadButton(ns("dl_ml"), "2025 Model Scores", class = "dl-card-btn btn-block"))
        )
      ),
      box(
        title = tagList(icon("triangle-exclamation"), "Key Project Limits"),
        status = "warning", width = 5,
        div(class = "limit-item", icon("chart-simple"),
            div(tags$strong("No traffic volume data: "), "Busy roads have more crashes simply because more cars drive there — counts alone don't measure danger per car.")),
        div(class = "limit-item", icon("file-pen"),
            div(tags$strong("Under-reporting: "), "Minor bumps aren't always reported to police, and online self-reports often leave some weather/road fields 'Unknown'.")),
        div(class = "limit-item", icon("code-branch"),
            div(tags$strong("2024 UK form update: "), "Government updated some junction codes in 2024, which raised 'Unknown' junction entries (2.3% → 8.0%).")),
        div(class = "limit-item", icon("scale-unbalanced"),
            div(tags$strong("Fatal crashes are rare (1.5%): "), "Catching more Fatal cases always causes some false alarms, so predictions are meant as triage alerts, not certainty.")),
        div(class = "limit-item", icon("car-burst"),
            div(tags$strong("Missing crash details: "), "We don't know actual impact speed, seatbelt use, driver fatigue, or ambulance arrival time."))
      )
    ),
    fluidRow(
      tabBox(
        title = tagList(icon("magnifying-glass-chart"), "Data Quality, Missingness, Dictionary & Leakage Audit"),
        width = 12,
        tabPanel("Before vs. After Cleaning", DTOutput(ns("tbl_clean_sum"))),
        tabPanel("Missing Values Audit", DTOutput(ns("tbl_missing"))),
        tabPanel("Data Dictionary (34 Raw Columns)", DTOutput(ns("tbl_dict"))),
        tabPanel("79-Column ML Leakage Audit", DTOutput(ns("tbl_leakage")))
      )
    )
  )
}

mod_methodology_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$tbl_clean_sum <- renderDT({
      datatable(TBL_CLEANING_SUMMARY, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE))
    })
    output$tbl_missing <- renderDT({
      datatable(TBL_MISSING_AFTER, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
    output$tbl_dict <- renderDT({
      datatable(TBL_DATA_DICT, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
    output$tbl_leakage <- renderDT({
      datatable(TBL_FEATURE_AUDIT, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })

    output$dl_clean <- downloadHandler(
      filename = function() "uk_stats19_data_cleaning_summary.csv",
      content  = function(file) write_csv(TBL_CLEANING_SUMMARY, file)
    )
    output$dl_stats <- downloadHandler(
      filename = function() "uk_stats19_statistical_hypothesis_tests.csv",
      content  = function(file) write_csv(TBL_STAT_MASTER, file)
    )
    output$dl_ml <- downloadHandler(
      filename = function() "uk_stats19_ml_model_comparison_2025.csv",
      content  = function(file) write_csv(ML_BUNDLE$summary_2025, file)
    )
  })
}
