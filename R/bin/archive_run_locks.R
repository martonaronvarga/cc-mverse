#!/usr/bin/env Rscript
# Use only after the controller and all its child jobs have stopped.
# Move this run's markers to its own directory. Do not remove checkpoints.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage  Rscript R/bin/archive_run_locks.R RUN_DIRECTORY")
run <- normalizePath(args[1], mustWork = TRUE)
state <- readRDS(file.path(run, "state.rds"))
stopifnot(identical(run, state$paths$run))
root <- dirname(dirname(run))
stages <- names(state$keys)
locks <- file.path(root, "cache", stages, state$keys, ".active")
owned <- function(lock) {
  path <- file.path(lock, "run")
  file.exists(path) && identical(readLines(path, warn = FALSE), run)
}
selected <- which(vapply(locks, owned, TRUE))
if (!length(selected)) stop("No active markers owned by this run")
destination <- file.path(run, "archived-locks")
dir.create(destination, showWarnings = FALSE)
for (i in selected) {
  target <- file.path(destination, stages[i])
  stopifnot(!file.exists(target), owned(locks[i]), file.rename(locks[i], target))
}
message("Archived ", length(selected), " markers under ", destination)
