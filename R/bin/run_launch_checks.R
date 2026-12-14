#!/usr/bin/env Rscript
# Small reproducible designs derived from the production YAML. All go
# through the usual controller, checkpoints, publication and verification.
if (dir.exists("R/functions")) setwd("R")
args <- commandArgs(trailingOnly = TRUE)
profiles <- c("null", "joint", "confirm", "variation")
if (!length(args) || !args[1] %in% profiles)
  stop("Usage  Rscript R/bin/run_launch_checks.R null|joint|confirm|variation [--workers N] [--output DIR]")
profile <- args[1]
extra <- args[-1]
if (length(extra) %% 2L || !all(extra[seq_along(extra) %% 2L == 1L] %in% c("--output", "--workers")))
  stop("Only --output and --workers can override a launch check")
cfg <- yaml::read_yaml("pipeline.yaml")
mode <- if (profile == "variation") "focused" else "calibration"
cfg$calibration$effects <- 0
if (profile != "joint") {
  for (m in setdiff(names(cfg$models), c("rmanova", "lmm_optimizer"))) cfg$models[[m]]$enabled <- FALSE
  cfg$modes$focused$strip_methods <- cfg$analysis$strip_methods
}
settings <- switch(profile,
  null = c("--replicates", "250", "--workers", "2"),
  joint = {
    cfg$data$random_seed <- 1000042L
    c("--replicates", "8", "--model-chunk-size", "4", "--workers", "2")
  },
  confirm = {
    # Fresh seeds for the raw, zero-heterogeneity, zero-AR scenario flagged
    # by the initial screen. Keep this follow-up separate from that screen.
    cfg$data$random_seed <- 2000042L
    cfg$calibration$scales <- "raw"
    cfg$calibration$slope_sd <- 0
    cfg$calibration$serial_correlation <- 0
    cfg$modes$calibration$transformations <- "no_log_rt"
    c("--replicates", "2000", "--workers", "1")
  },
  variation = c("--workers", "1")
)
path <- tempfile(fileext = ".yaml")
yaml::write_yaml(cfg, path)
quit(status = system2("./multiverse.sh", shQuote(c(mode, "--config", path, settings, extra, "--verify"))))
