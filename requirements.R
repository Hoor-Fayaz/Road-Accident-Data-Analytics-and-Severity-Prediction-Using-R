# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: requirements.R
# Purpose: Install and verify all required pure-R packages for the system
# ==============================================================================

options(
  repos = c(CRAN = "https://cloud.r-project.org"),
  timeout = 600
)

required_packages <- c(
  # Data import & manipulation
  "readr",
  "readxl",
  "dplyr",
  "tidyr",
  "lubridate",
  "hms",
  "tibble",
  "stringr",
  "forcats",
  "purrr",

  # Data cleaning & quality diagnostics
  "janitor",
  "naniar",

  # Static & interactive data visualization
  "ggplot2",
  "ggthemes",
  "cowplot",
  "scales",
  "plotly",

  # Statistical analysis
  "car",
  "corrplot",

  # Machine learning & model evaluation
  "caret",
  "rpart",
  "rpart.plot",
  "randomForest",
  "ranger",
  "xgboost",
  "pROC",
  "nnet",

  # Spatial econometrics & hotspot clustering
  "cluster",
  "dbscan",
  "FNN",
  "sf",
  "spdep",
  "rnaturalearth",
  "rnaturalearthdata",
  "leaflet",
  "leaflet.extras",
  "htmlwidgets",

  # Interactive dashboard & tables
  "shiny",
  "shinydashboard",
  "bslib",
  "DT",

  # Automated reporting & testing
  "rmarkdown",
  "knitr",
  "testthat"
)

install_and_verify_packages <- function(pkgs = required_packages, quiet = FALSE) {
  installed <- rownames(installed.packages())
  missing_pkgs <- setdiff(pkgs, installed)

  if (length(missing_pkgs) > 0) {
    message(sprintf(
      "[requirements.R] Installing %d missing R package(s): %s",
      length(missing_pkgs),
      paste(missing_pkgs, collapse = ", ")
    ))
    install.packages(missing_pkgs, dependencies = c("Depends", "Imports", "LinkingTo"))
  } else if (!quiet) {
    message("[requirements.R] All required R packages are already installed.")
  }

  # Verify both installation AND actual namespace loading (catches missing transitive deps)
  installed_after <- rownames(installed.packages())
  still_missing <- setdiff(pkgs, installed_after)

  if (length(still_missing) > 0) {
    stop(sprintf(
      "Failed to install the following required R packages: %s",
      paste(still_missing, collapse = ", ")
    ))
  }

  failed_load <- character(0)
  for (p in pkgs) {
    ok <- tryCatch(
      suppressPackageStartupMessages(require(p, character.only = TRUE, quietly = TRUE)),
      error = function(e) FALSE
    )
    if (!isTRUE(ok)) {
      failed_load <- c(failed_load, p)
    }
  }

  if (length(failed_load) > 0) {
    message(sprintf(
      "[requirements.R] Reinstalling packages with missing transitive dependencies: %s",
      paste(failed_load, collapse = ", ")
    ))
    install.packages(failed_load, dependencies = TRUE)
    recheck_failed <- character(0)
    for (p in failed_load) {
      ok <- tryCatch(
        suppressPackageStartupMessages(require(p, character.only = TRUE, quietly = TRUE)),
        error = function(e) FALSE
      )
      if (!isTRUE(ok)) recheck_failed <- c(recheck_failed, p)
    }
    if (length(recheck_failed) > 0) {
      stop(sprintf("Packages installed but failed to load: %s", paste(recheck_failed, collapse = ", ")))
    }
  }

  if (!quiet) {
    message(sprintf(
      "[requirements.R] Verified & loaded %d/%d required R packages successfully.",
      length(pkgs), length(pkgs)
    ))
  }

  invisible(TRUE)
}

if (sys.nframe() == 0) {
  install_and_verify_packages(required_packages)
}
