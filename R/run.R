#!/usr/bin/env Rscript
source("functions/runtime.R")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) && args[1] %in% c("-h", "--help")) {
  cat("Usage  ./multiverse.sh MODE [--config FILE] [--workers N] [--model-chunk-size N]\n",
      "  [--alpha P] [--null-scale raw|log] [--output DIR] [--overwrite] [--dry-run]\n",
      "  [--raw-csv FILE] [--exclude-disagreements] [--replicates N] [--log-level LEVEL]\n",
      "  [--preflight [--estimate-from RUN]] [--canary] [--prepare-only] [--tables-only] [--verify]\n",
      "Modes  test pilot focused resampling_pilot local calibration hpc\n")
  quit()
}
opts <- parse_cli(args)
load_pipeline(tables_only = opts$tables_only)
config <- load_config(opts$mode, opts$config_path, opts$overrides)
if (opts$tables_only) config$tables_only <- TRUE
if (opts$canary) config <- canary_config(config)
if (opts$prepare_only) config$prepare_only <- TRUE
if (config$is_hpc) validate_slurm(config)
branches <- generate_all_branches(config)
invisible(validate_branch_table(branches, config))
plan <- NULL
if (config$mode == "calibration") {
  plan <- calibration_design(config)
  message(nrow(plan), " independent datasets and ", nrow(plan) * nrow(branches) / length(config$transformations), " fits")
} else {
  message(nrow(branches), " model branches on ", n_distinct(branches$data_id), " processed datasets")
}
if (opts$dry) {
  if (config$is_hpc) show_submission_plan(config, nrow(branches))
  quit()
}
dir.create(opts$output, recursive = TRUE, showWarnings = FALSE)
if (opts$preflight) {
  source("functions/pipeline_readiness.R")
  report <- check_launch(config, branches, normalizePath(opts$output, mustWork = TRUE), opts$estimate_from)
  quit(status = as.integer(any(report$status == "fail")))
}
if (config$is_hpc && !nzchar(Sys.which("sbatch"))) stop("Missing sbatch. Run hpc --preflight on the submission host.")
state <- make_state(config, normalizePath(opts$output), branches, processor(config), plan)
run <- state$paths$run
message("Run directory ", run)
readr::write_csv(branches, file.path(run, "branches.csv"), num_threads = 1)
saveRDS(branches, file.path(run, "branches.rds"))
if (config$is_hpc) {
  submit_job(state, "controller")
} else {
  invisible(run_targets(run))
}
if (opts$prepare_only) {
  stopifnot(file.exists(file.path(run, "prepared.csv")))
  message("Processed datasets ready ", file.path(run, "prepared.csv"))
  quit()
}
stopifnot(file.exists(file.path(run, "manifest.csv")))
if (opts$verify || opts$canary)
  run_checked(file.path(R.home("bin"), "Rscript"), c("--vanilla", "bin/verify_run.R", run))
if (opts$canary) {
  health <- data.table::fread(file.path(run, "report", "fit_health.csv"))
  if (any(health$errors > 0)) stop("Canary fit errors. Inspect report/model_results.csv before scaling up.")
  if (any(health$usable < health$planned)) warning("Some canary fits were unusable. Inspect report/fit_health.csv.")
}
if (opts$tables_only) message("Analysis tables ", file.path(run, "report")) else
  message("Validated report ", file.path(run, "report", "index.html"))
message("Target timings ", file.path(run, "execution.csv"))
message("Manifest ", file.path(run, "manifest.csv"))
