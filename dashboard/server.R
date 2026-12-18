# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: dashboard/server.R
# ==============================================================================

server <- function(input, output, session) {
  mod_overview_server("overview")
  mod_eda_server("eda")
  mod_statistics_server("statistics")
  mod_geographical_server("geographical")
  mod_ml_server("ml")
  mod_prediction_server("prediction")
  mod_methodology_server("methodology")
}
