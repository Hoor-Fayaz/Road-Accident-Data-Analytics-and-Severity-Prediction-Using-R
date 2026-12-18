# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: dashboard/app.R
# Launch from project root: shiny::runApp("dashboard")
# ==============================================================================

source("global.R", local = FALSE)
source("ui.R", local = FALSE)
source("server.R", local = FALSE)

shinyApp(ui = ui, server = server)
