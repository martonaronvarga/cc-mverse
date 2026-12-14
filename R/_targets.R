library(targets)
source("functions/runtime.R")

# The store is scoped by processed design or simulation. Execution settings
# and the destination run directory must not invalidate scientific work.
active_state <- function() readRDS(file.path(Sys.getenv("CSE_RUN"), "state.rds"))
active_branches <- local({
  design <- NULL
  function() {
    if (is.null(design)) design <<- readRDS(file.path(Sys.getenv("CSE_RUN"), "branches.rds"))
    design
  }
})
settings <- active_state()
load_pipeline(tables_only = settings$config$tables_only)
analysis_key <- settings$keys[["analysis"]]
report_key <- settings$keys[["rendered"]]
tar_option_set(seed = settings$config$random_seed, error = "stop")
preflight <- tar_target(dependency_preflight, verify_cache(active_state()), cue = tar_cue(mode = "always"))
graphics_target <- tar_target(rendered, {
  state <- active_state()
  stopifnot(identical(report_key, state$keys[["rendered"]]))
  cache_artifacts(state$paths$rendered, tables, render_figures(state, tables))
}, format = "file")

# Track small checksum receipts. Preflight checks the underlying bytes,
# including partially completed stages, under the controller's lock.
if (settings$config$mode == "calibration") {
  list(preflight,
       tar_target(simulations, {
         stopifnot(dependency_preflight)
         paste0(run_calibration(active_state(), active_branches(), preverified = TRUE), ".complete")
       }, format = "file"),
       tar_target(tables, {
         state <- active_state()
         stopifnot(identical(analysis_key, state$keys[["analysis"]]))
         cache_artifacts(state$paths$analysis, simulations,
                         analyze_calibration(state, sub("[.]complete$", "", simulations)))
       }, format = "file"),
       graphics_target)
} else {
  model_key <- settings$keys[["models"]]
  diagnostic_key <- settings$keys[["diagnostics"]]
  list(preflight,
       tar_target(cohort_receipt, {
         stopifnot(dependency_preflight)
         prepare_cohort(active_state())
       }, format = if (is.null(settings$paths$cohort)) "rds" else "file"),
       tar_target(raw_data_path, {
         state <- active_state()
         csv <- if (is.null(cohort_receipt)) state$config$raw_csv else file.path(dirname(cohort_receipt), "all_indexed.csv")
         receipt <- file.path(state$paths$input, "complete.rds")
         if (!file.exists(receipt)) prepare_input(state, csv)
         receipt
       }, format = "file"),
       tar_target(processed, {
         state <- active_state()
         receipt <- file.path(state$paths$processed, "complete.rds")
         if (!file.exists(receipt)) {
           expected <- process_inputs(state, active_branches(), file.path(dirname(raw_data_path), "trials.csv"))
           missing <- expected[!file.exists(expected)]
           if (length(missing)) stop(length(missing), " processed files missing")
         }
         receipt
       }, format = "file"),
       tar_target(model_chunks, {
         state <- active_state()
         stopifnot(identical(model_key, state$keys[["models"]]))
         chunks <- fit_chunks(state, active_branches(), processed_files(processed), preverified = TRUE)
         paste0(chunks, ".complete")
       }, format = "file"),
       tar_target(diagnostics, {
         state <- active_state()
         stopifnot(identical(diagnostic_key, state$keys[["diagnostics"]]))
         paste0(diagnose_files(state, active_branches(), processed_files(processed)), ".complete")
       }, format = "file"),
       tar_target(descriptives, {
         study_inputs(active_state(), raw_data_path, cohort_receipt, diagnostics)
       }),
       tar_target(tables, {
         state <- active_state()
         stopifnot(identical(analysis_key, state$keys[["analysis"]]))
         inputs <- c(cohort_receipt, raw_data_path, processed, model_chunks, diagnostics)
         cache_artifacts(state$paths$analysis, inputs, analyze_empirical(
           state, active_branches(), sub("[.]complete$", "", model_chunks),
           sub("[.]complete$", "", diagnostics), descriptives
         ))
       }, format = "file"),
       graphics_target)
}
