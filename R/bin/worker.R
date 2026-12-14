#!/usr/bin/env Rscript
source("functions/runtime.R")
args <- commandArgs(trailingOnly = TRUE)
run <- args[1]
stage <- args[2]
state <- readRDS(file.path(run, "state.rds"))
load_pipeline(tables_only = state$config$tables_only)
stopifnot(identical(checksums(names(state$sources)), state$sources))
if (!identical(runtime_versions(state$config$tables_only), state$versions)) stop("R or package versions differ from the submission host")
switch(stage,
  controller = invisible(run_targets(run)),
  rust = {
    stopifnot(identical(checksums(state$binary), state$bin_hash))
    process_rust(state, readRDS(file.path(run, "branches.rds")))
  },
  worker = {
    task <- as.integer(Sys.getenv("SLURM_ARRAY_TASK_ID"))
    offset <- as.integer(args[3])
    todo <- readRDS(file.path(run, "pending.rds"))
    waves <- array_waves(state$config, length(todo))
    stopifnot(offset %in% waves$offset, task >= 1L, task <= waves$tasks[match(offset, waves$offset)])
    index <- offset + task
    job <- readRDS(file.path(run, "chunks", paste0(index, ".rds")))
    stopifnot(identical(as.integer(unique(job$chunk_id)), todo[[index]]))
    start <- proc.time()
    for (chunk in split(job, job$chunk_id)) fit_chunk(state, chunk)
    elapsed <- (proc.time() - start)[["elapsed"]]
    peak <- if (file.exists("/proc/self/status"))
      grep("^VmHWM", readLines("/proc/self/status"), value = TRUE)
    message("Worker ", index, " completed ", nrow(job), " fits in ", round(elapsed, 2),
            " seconds. Process peak memory ", if (length(peak)) peak else "unavailable")
  },
  stop("Unknown worker stage"))
