#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()
cfg <- load_config("calibration")
cfg$n_trials <- 40L
cfg$n_participants <- 12L
cfg$models <- cfg$models["rmanova"]
cfg$calibration$effects <- c(0, -10)
cfg$calibration$serial_correlation <- .4
cfg$calibration$slope_sd <- 20
cfg$replicates <- 2L
cfg$effect_conditions <- c("present", "null_interaction")
cfg$strip_methods <- "local_mean_residual"
cfg$outlier_methods <- c("none", "sd_2.5")
cfg$n_workers <- 1
cfg$rust_release <- FALSE
branches <- generate_all_branches(cfg)
work <- tempfile("sim-test-")
dir.create(work)
state <- make_state(cfg, work, branches, processor(cfg))
invisible(csv_table(branches, state$paths$run, "branches"))
saveRDS(branches, file.path(state$paths$run, "branches.rds"))
manifest <- run_targets(state$paths$run)
run_checked(file.path(R.home("bin"), "Rscript"), c("--vanilla", "bin/verify_run.R", state$paths$run))
rates <- read.csv(file.path(state$paths$report, "calibration.csv"))
stopifnot(file.exists(manifest), nrow(rates) == 16L, all(rates$planned == 2),
          all(is.na(rates$bias[!rates$reference])), all(rates$paired_difference[rates$reference] == 0),
          all(rates$rate[!rates$reference] == "diagnostic_detection"),
          all(c("type_I_error", "power") %in% rates$rate),
          all(is.finite(rates$mcse_planned)))
cat("PASS shared simulation replicates and trimmed diagnostic arms\n")
