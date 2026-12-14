validate_slurm <- function(cfg) {
  positive <- function(value, name) {
    if (length(value) != 1L || !is.numeric(value) || !is.finite(value) ||
        value < 1 || value > .Machine$integer.max || value != floor(value))
      stop("Expected a positive integer for slurm.", name)
  }
  positive(cfg$slurm$array_limit %||% 999L, "array_limit")
  for (stage in c("controller", "rust", "worker"))
    for (field in c("cpus", "mem_gb", "time_min"))
      positive(cfg$slurm[[stage]][[field]], paste(stage, field, sep = "."))
  invisible(TRUE)
}

# Each array restarts at 1. Its offset points into the run's pending jobs,
# which may be sparse after a restart.
array_waves <- function(cfg, jobs) {
  limit <- cfg$slurm$array_limit %||% 999L
  offset <- seq.int(0L, jobs - 1L, by = limit)
  data.frame(offset, tasks = pmin(limit, jobs - offset))
}

slurm_args <- function(cfg, stage, n = NULL) {
  resources <- cfg$slurm[[stage]]
  partition <- cfg$slurm$partition
  c("--wait", "--parsable", paste0("--job-name=cse-", stage),
    if (nzchar(partition)) paste0("--partition=", partition),
    paste0("--cpus-per-task=", resources$cpus), paste0("--mem=", resources$mem_gb, "G"),
    paste0("--time=", resources$time_min),
    if (!is.null(n)) paste0("--array=1-", n, "%", min(n, cfg$n_workers)))
}

# Group by dataset first. Small runs checkpoint every dataset. Large runs
# bundle up to five to limit filesystem metadata and controller overhead.
checkpoint_width <- function(n) min(5L, ceiling(n / 1000))

model_chunk_ids <- function(branches) {
  ids <- unique(branches$data_id)
  ceiling(match(branches$data_id, ids) / checkpoint_width(length(ids)))
}

# Worker batch size is independent of the persistent checkpoint layout.
worker_batches <- function(indices, size, width, models, workers = 1L) {
  per_job <- max(1L, floor(size / (width * models)))
  per_job <- min(per_job, max(1L, ceiling(length(indices) / workers)))
  unname(split(unname(indices), ceiling(seq_along(indices) / per_job)))
}

show_submission_plan <- function(cfg, n) {
  datasets <- n / length(cfg$models)
  width <- checkpoint_width(datasets)
  jobs <- worker_batches(seq_len(ceiling(datasets / width)), cfg$model_chunk_size, width, length(cfg$models))
  for (stage in c("controller", "rust")) {
    cat("sbatch", slurm_args(cfg, stage), "slurm_fit_model_chunk_array.sh RUN", stage, "\n")
  }
  if (isTRUE(cfg$prepare_only)) return(invisible(NULL))
  waves <- array_waves(cfg, length(jobs))
  cat(length(jobs), "worker tasks in", nrow(waves),
      if (nrow(waves) == 1L) "array" else "successive arrays", "on an empty cache\n")
  for (i in seq_len(nrow(waves)))
    cat("sbatch", slurm_args(cfg, "worker", waves$tasks[i]),
        "slurm_fit_model_chunk_array.sh RUN worker", waves$offset[i], "\n")
}

submit_job <- function(state, stage, tasks = NULL, offset = NULL) {
  args <- c(slurm_args(state$config, stage, tasks),
            paste0("--output=", state$paths$run, "/", stage, "-%A-%a.log"),
            "slurm_fit_model_chunk_array.sh", state$paths$run, stage, offset)
  run_checked("sbatch", args)
}

chunk_file <- function(state, index) file.path(state$paths$models, sprintf("chunk-%06d.parquet", index))

validate_chunk <- function(path, expected) {
  ids <- arrow::read_parquet(path, col_select = "branch_id")$branch_id
  if (anyDuplicated(ids) || !setequal(ids, expected)) stop("Wrong membership in ", path)
  invisible(TRUE)
}

fit_chunk <- function(state, chunk) {
  path <- chunk_file(state, unique(chunk$chunk_id))
  rows <- lapply(split(chunk, chunk$data_id), function(group) {
    data <- arrow::read_parquet(file.path(state$paths$processed, paste0("processed__", group$data_id[1], ".parquet")))
    fit_data_group(data, group, state$config)
  })
  write_results_parquet_atomic(bind_rows(rows), path)
  validate_chunk(path, chunk$branch_id)
  write_record(path, paste0(path, ".complete"))
}

parallel_jobs <- function(jobs, worker, n) {
  if (!length(jobs)) return(list())
  # Load shared libraries once before forking.
  arrow::set_cpu_count(1L)
  if (n <= 1L || length(jobs) == 1L) return(lapply(jobs, worker))
  results <- parallel::mclapply(jobs, worker, mc.cores = min(n, length(jobs)))
  if (any(vapply(results, function(x) is.null(x) || inherits(x, "try-error"), logical(1)))) {
    stop("Worker failed ", paste(head(Filter(function(x) inherits(x, "try-error"), results), 1)))
  }
  results
}

fit_chunks <- function(state, branches, processed, preverified = FALSE) {
  stopifnot(length(processed) == n_distinct(branches$data_id))
  cfg <- state$config
  branches$chunk_id <- model_chunk_ids(branches)
  files <- chunk_file(state, seq_len(max(branches$chunk_id)))
  # Only the locked controller can rely on preflight's verified receipts.
  receipts <- paste0(files, ".complete")
  complete <- if (preverified) file.exists(receipts) else
    vapply(files, function(path) verified(path, paste0(path, ".complete")), logical(1))
  pending <- which(!complete)
  message(length(pending), " of ", length(files), " chunks pending")
  if (length(pending)) {
    rows <- split(seq_len(nrow(branches)), branches$chunk_id)
    jobs <- worker_batches(pending, cfg$model_chunk_size, checkpoint_width(length(processed)),
                           length(cfg$models), if (cfg$is_hpc) 1L else cfg$n_workers)
    if (cfg$is_hpc) {
      dir.create(file.path(state$paths$run, "chunks"), showWarnings = FALSE)
      for (j in seq_along(jobs)) {
        indices <- unlist(rows[jobs[[j]]], use.names = FALSE)
        saveRDS(branches[indices, ], file.path(state$paths$run, "chunks", paste0(j, ".rds")))
      }
      saveRDS(jobs, file.path(state$paths$run, "pending.rds"))
      waves <- array_waves(cfg, length(jobs))
      for (i in seq_len(nrow(waves))) {
        message("Submitting worker array ", i, " of ", nrow(waves))
        submit_job(state, "worker", waves$tasks[i], waves$offset[i])
        ids <- unlist(jobs[waves$offset[i] + seq_len(waves$tasks[i])], use.names = FALSE)
        if (!all(file.exists(receipts[ids]))) stop("Worker array did not finish its checkpoints")
      }
    } else {
      parallel_jobs(jobs, function(job) {
        for (i in job) fit_chunk(state, branches[rows[[i]], ])
        TRUE
      }, cfg$n_workers)
    }
    for (path in files[pending]) stopifnot(verified(path, paste0(path, ".complete")))
  }
  stopifnot(setequal(files, list.files(state$paths$models, "[.]parquet$", full.names = TRUE)))
  files
}
