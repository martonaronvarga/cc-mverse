#!/usr/bin/env Rscript
# Preserve the positional MODE CONFIG CSV interface for existing scripts.
args <- commandArgs(trailingOnly = TRUE)
legacy <- "--no-deps" %in% args || (length(args) >= 2L && !startsWith(args[2], "-"))
if (legacy) {
  check <- !"--no-deps" %in% args
  args <- setdiff(args, "--no-deps")
  if (length(args) > 3L) stop("Expected MODE CONFIG CSV [--no-deps]")
  mode <- if (length(args)) args[1] else "focused"
  path <- if (length(args) > 1L) normalizePath(args[2], mustWork = TRUE) else "pipeline.yaml"
  out <- if (length(args) > 2L) {
    if (startsWith(args[3], "/")) args[3] else file.path(getwd(), args[3])
  }
}
if (dir.exists("R/functions")) setwd("R")
if (legacy) {
  source("functions/runtime.R")
  load_pipeline()
  source("functions/pipeline_readiness.R")
  cfg <- load_config(mode, path)
  if (cfg$is_hpc) validate_slurm(cfg)
  branches <- generate_all_branches(cfg)
  invisible(validate_branch_table(branches, cfg))
  dir.create("outputs/v2", recursive = TRUE, showWarnings = FALSE)
  report <- check_launch(cfg, branches, normalizePath("outputs/v2"),
                         report_path = out, check_dependencies = check)
  quit(status = as.integer(any(report$status == "fail")))
}
if (!length(args) || startsWith(args[1], "-")) args <- c("focused", args)
quit(status = system2("./multiverse.sh", shQuote(c(args, "--preflight"))))
