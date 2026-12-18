# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: main.R
# Purpose: Project entry point for launching the Shiny dashboard, rendering the
#          final R Markdown analytical report, or verifying project integrity.
#
# Usage (R / RStudio):
#   source("main.R")
#   launch_dashboard()
#   render_final_report()
#   verify_project_integrity()
#
# Usage (Command Line / PowerShell):
#   Rscript main.R --dashboard
#   Rscript main.R --report
#   Rscript main.R --check
# ==============================================================================

RAW_MD5_EXPECTED     <- "c76b8e8001631355369365a41d703994"
CLEANED_MD5_EXPECTED <- "9e523a3f08fee5d011894862e35a2893"

launch_dashboard <- function(host = "127.0.0.1", port = 3838L, launch.browser = TRUE) {
  if (!dir.exists("dashboard")) {
    stop("Run main.R from the project root directory containing 'dashboard/'.")
  }
  message("[main.R] Launching Interactive R Shiny Dashboard...")
  shiny::runApp("dashboard", host = host, port = port, launch.browser = launch.browser)
}

render_final_report <- function(output_format = "html_document") {
  rmd_path <- "reports/final_analytical_report.Rmd"
  if (!file.exists(rmd_path)) {
    stop("Cannot find ", rmd_path, ". Run main.R from the project root directory.")
  }
  # Auto-locate RStudio/Quarto bundled pandoc when invoked from standalone Rscript
  if (!rmarkdown::pandoc_available("2.8")) {
    candidate_dirs <- c(
      "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
      "C:/Program Files/RStudio/bin/quarto/bin/tools",
      "C:/Program Files/Quarto/bin/tools"
    )
    for (d in candidate_dirs) {
      if (file.exists(file.path(d, "pandoc.exe")) || file.exists(file.path(d, "pandoc"))) {
        Sys.setenv(RSTUDIO_PANDOC = d)
        break
      }
    }
  }
  message("[main.R] Rendering ", rmd_path, " -> HTML...")
  out_file <- rmarkdown::render(
    input = rmd_path,
    output_format = output_format,
    quiet = FALSE
  )
  message("[main.R] Successfully rendered: ", out_file)
  invisible(out_file)
}

verify_project_integrity <- function() {
  required_files <- c(
    "requirements.R",
    "data/raw/uk_stats19_collisions_2023_2025_enriched.csv",
    "data/processed/cleaned_accidents.csv",
    "data/processed/cleaned_accidents.rds",
    "outputs/spatial/phase6_spatial_results.rds",
    "models/phase7_dashboard_bundle.rds",
    "models/model_xgboost.rds",
    "dashboard/app.R",
    "reports/final_analytical_report.Rmd"
  )
  missing <- required_files[!file.exists(required_files)]
  if (length(missing) > 0L) {
    stop("Missing required project files: ", paste(missing, collapse = ", "))
  }

  raw_md5     <- unname(tools::md5sum("data/raw/uk_stats19_collisions_2023_2025_enriched.csv"))
  cleaned_md5 <- unname(tools::md5sum("data/processed/cleaned_accidents.csv"))
  stopifnot(raw_md5 == RAW_MD5_EXPECTED, cleaned_md5 == CLEANED_MD5_EXPECTED)

  message("[main.R] Project integrity check PASSED:")
  message("  - All core files, models, spatial bundles & dashboard verified.")
  message("  - Raw CSV MD5:     ", raw_md5, " (MATCH)")
  message("  - Cleaned CSV MD5: ", cleaned_md5, " (MATCH)")
  invisible(TRUE)
}

# Non-interactive CLI dispatcher
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if ("--dashboard" %in% args) {
    launch_dashboard()
  } else if ("--report" %in% args) {
    render_final_report()
  } else if ("--check" %in% args) {
    verify_project_integrity()
  } else {
    cat(
      "Road Accident Data Analytics (Pure R) — main.R\n",
      "Available options:\n",
      "  Rscript main.R --dashboard   Launch the 7-page interactive R Shiny dashboard\n",
      "  Rscript main.R --report      Render reports/final_analytical_report.Rmd to HTML\n",
      "  Rscript main.R --check       Verify project files and dataset MD5 checksums\n",
      sep = ""
    )
  }
}
