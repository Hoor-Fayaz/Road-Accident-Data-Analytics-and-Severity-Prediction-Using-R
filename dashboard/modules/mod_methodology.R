# ==============================================================================
# Module 7: Data, Methodology, Quality Audit, Attribution & Downloads
# ==============================================================================

mod_methodology_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Data Source Attribution & Governance (UK DfT STATS19)",
        status = "primary", width = 7,
        tags$p(
          tags$strong("Official Source: "),
          "UK Department for Transport (DfT) Road Safety Open Data — STATS19 Personal-Injury Collision and Vehicle Records (2023, 2024, 2025) & Official 2025 Excel Data Guide, published under the ",
          tags$strong("Open Government Licence v3.0 (OGL v3.0)"), "."
        ),
        tags$p(
          tags$strong("Dataset Integrity & Reproducibility: "),
          "All 306,710 original collisions are preserved with zero row deletion and zero modification to raw or cleaned CSV files. ",
          tags$code("Raw MD5: c76b8e8001631355369365a41d703994"), " | ",
          tags$code("Cleaned MD5: 9e523a3f08fee5d011894862e35a2893"), "."
        ),
        tags$p(
          tags$strong("Strict Pure-R Stack: "),
          "Implemented exclusively in R (4.6.1) with zero Python, computer vision, or deep-learning image dependencies."
        ),
        tags$hr(),
        tags$h4(tags$strong("Download Analytical Summary Reports (CSV)")),
        fluidRow(
          column(4, downloadButton(ns("dl_clean"), "Data Cleaning Summary", class = "btn-default btn-block")),
          column(4, downloadButton(ns("dl_stats"), "Statistical Tests (BH-FDR)", class = "btn-default btn-block")),
          column(4, downloadButton(ns("dl_ml"), "2025 ML Evaluation (B=2,000)", class = "btn-default btn-block"))
        )
      ),
      box(
        title = "Key Methodological Limitations",
        status = "warning", width = 5,
        tags$ul(
          tags$li(tags$strong("No Exposure Denominators:"), " STATS19 lacks traffic volume, vehicle-kilometres travelled, or population-at-risk data; counts reflect collision concentration, not exposure-adjusted road risk."),
          tags$li(tags$strong("Reporting Bias & Self-Reporting:"), " Minor collisions are under-reported, and online self-reported Slight forms contribute disproportionately to 'Unknown' environmental codes."),
          tags$li(tags$strong("2024 STATS19 Schema Transition:"), " Modernization altered junction-detail coding ('Unknown' rose 2.30% -> 8.01%) alongside a +1.90 pp shift in Serious share across 2023–2025."),
          tags$li(tags$strong("Extreme Fatal Imbalance (1.46%):"), " High Fatal recall inevitably entails modest precision (~7–10%), suitable for risk triage rather than deterministic fatality classification."),
          tags$li(tags$strong("Unobserved Crash Physics:"), " Actual impact speed, seatbelt/helmet compliance, driver impairment, and emergency response times are absent from pre-outcome collision metadata.")
        )
      )
    ),
    fluidRow(
      tabBox(
        title = "Data Quality, Missingness, Dictionary & Leakage Audit",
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
