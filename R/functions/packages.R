# R/functions/packages.R
# Package loading and options configuration
# Legacy utilities use this list. The launcher checks pipeline_packages in runtime.R.

# Core packages (loaded once, before pipeline)
`%>%` <- magrittr::`%>%`

packages_core <- c(
  # Data manipulation & IO
  "tidyverse", # dplyr, tidyr, ggplot2, readr, etc.
  "arrow", # Parquet I/O
  "readr", # CSV reading/writing
  "patchwork", # Plotting

  # Logging & monitoring
  "logger", # Structured logging
  "autometric", # Targets task monitoring

  # Pipeline orchestration
  "targets", # Pipeline framework
  "tarchetypes",
  "crew", # Local parallelization
  "crew.cluster", # HPC cluster integration
  "callr", # R subprocess execution

  # Model fitting
  "lme4", # Linear mixed models
  "afex", # ANOVA/LMM tools
  "lmerTest", # LMM p-values
  "car", # Statistical tests (leveneTest, etc)

  # Model utilities
  "broom", # Model tidying
  "broom.mixed", # Mixed model tidying

  # Data storage
  "qs2", # Fast serialization

  # Metaprogramming
  "rlang", # Quoting, errors
  "glue" # String interpolation
)

#' Load all required packages
#'
#' @return Invisibly TRUE if successful
#'
load_all_packages <- function() {
  missing <- setdiff(packages_core, rownames(installed.packages()))

  if (length(missing) > 0) {
    stop("Missing R packages ", paste(missing, collapse = ", "))
  }

  options(tidyverse.quiet = TRUE)
  for (pkg in packages_core) {
    tryCatch(
      suppressWarnings(suppressPackageStartupMessages(library(pkg, character.only = TRUE, quietly = TRUE))),
      error = function(e) {
        log_pipeline(logger::ERROR, "Failed to load package {pkg}: {e$message}")
        stop(e)
      }
    )
  }

  log_pipeline(logger::DEBUG, "Loaded {length(packages_core)} packages")

  invisible(TRUE)
}

#' Ensure required packages in worker environment (targets crew)
#'
#' Called on each worker to load packages without installing
#'
#' @return Invisible list of loaded packages
#'
ensure_worker_packages <- function() {
  options(tidyverse.quiet = TRUE)
  for (pkg in packages_core) {
    ok <- suppressWarnings(suppressPackageStartupMessages(
      require(pkg, character.only = TRUE, quietly = TRUE)
    ))
    if (!ok) {
      stop(glue::glue("Package {pkg} not available on worker"))
    }
  }
  invisible(packages_core)
}
