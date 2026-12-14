# Run without submitting jobs, creating a targets store or taking a cache lock.
# Use df's available blocks on the output filesystem. Project quotas may be lower.
available_bytes <- function(path) {
  lines <- tryCatch(system2("df", c("-Pk", shQuote(path)), stdout = TRUE, stderr = TRUE),
                    error = function(e) character())
  if (length(lines) < 2L || !is.null(attr(lines, "status"))) return(NA_real_)
  fields <- strsplit(trimws(tail(lines, 1)), "[[:space:]]+")[[1]]
  suppressWarnings(as.numeric(fields[4]) * 1024)
}

# Extrapolate untrimmed full-cohort Parquets by draw fraction. Match effect
# and response where possible. Compression and participant sizes can vary.
project_parquets <- function(design, reference) {
  stopifnot(!anyDuplicated(design$data_id), nrow(reference) > 0L,
            all(is.finite(reference$bytes) & reference$bytes > 0),
            all(reference$sample_size == 1 & reference$outlier == "none"))
  key <- function(d) paste(d$transformation, d$effect_condition, d$strip_method)
  stopifnot(!anyDuplicated(key(reference)))
  at <- match(key(design), key(reference))
  bytes <- reference$bytes[at]
  bytes[is.na(at)] <- mean(reference$bytes)
  list(bytes = sum(bytes * design$sample_size),
       largest = max(reference$bytes) * sum(design$sample_size),
       approximate = sum(is.na(at)))
}

storage_reference <- function(run, state) {
  run <- normalizePath(run, mustWork = TRUE)
  ref <- readRDS(file.path(run, "state.rds"))
  if (!identical(ref$keys[["input"]], state$keys[["input"]]) ||
      !identical(ref$config$null_scale, state$config$null_scale))
    stop("Reference must use the same cohort, input preparation and generation scale")
  receipt <- file.path(ref$paths$processed, "complete.rds")
  files <- c(file.path(run, "branches.csv"), receipt)
  manifest <- data.table::fread(file.path(run, "manifest.csv"), data.table = FALSE)
  stopifnot(all(checksums(files) == manifest$sha256[match(files, manifest$file)]))
  branches <- data.table::fread(files[1], data.table = FALSE)
  parents <- branches |> filter(sample_size == 1, outlier == "none") |> distinct(data_id, .keep_all = TRUE)
  if (!nrow(parents)) stop("Reference run has no full, untrimmed datasets")
  paths <- file.path(dirname(receipt), paste0("processed__", parents$data_id, ".parquet"))
  stopifnot(all(checksums(paths) == readRDS(receipt)[paths]))
  parents$bytes <- file.size(paths)
  parents
}

check_launch <- function(cfg, branches, root, estimate_from = NULL,
                         report_path = NULL, check_dependencies = TRUE) {
  rows <- list()
  add <- function(check, status, detail) {
    rows[[length(rows) + 1L]] <<- tibble(check, status, detail)
    message("[", status, "] ", check, "  ", detail)
  }
  attempt <- function(check, expr) {
    tryCatch(force(expr), error = function(e) {
      add(check, "fail", conditionMessage(e))
      NULL
    })
  }
  design <- distinct(branches, data_id, .keep_all = TRUE)
  add("grid", "pass", sprintf("%d fits on %d datasets", nrow(branches), nrow(design)))
  if (check_dependencies) attempt("runtime", {
    parse("_targets.R")
    if (!isTRUE(cfg$tables_only) && !capabilities("cairo")) stop("No Cairo support. Use --tables-only and render locally.")
    packages <- required_packages(cfg$tables_only)
    missing <- packages[!vapply(packages, requireNamespace, TRUE, quietly = TRUE)]
    if (length(missing)) stop("Cannot load ", paste(missing, collapse = ", "))
    add("runtime", "pass", paste(R.version.string, if (isTRUE(cfg$tables_only)) "tables only," else "with Cairo,",
                                 length(packages), "packages"))
  }) else add("runtime", "warn", "Dependency, processor and cache checks skipped")
  sources <- input_sources(cfg)
  bad <- sources[file.access(sources, 4) != 0L | !file.size(sources)]
  if (length(bad)) add("input", "fail", paste("Missing, empty or unreadable", paste(bad, collapse = ", "))) else
    add("input", "pass", if (length(sources)) paste(length(sources), "readable sources") else "Synthetic")
  if (cfg$is_hpc) {
    scheduler <- unname(Sys.which("sbatch"))
    if (nzchar(scheduler)) add("scheduler", "pass", scheduler) else add("scheduler", "fail", "sbatch unavailable")
    if (!isTRUE(cfg$prepare_only)) {
      width <- checkpoint_width(nrow(design))
      tasks <- worker_batches(seq_len(ceiling(nrow(design) / width)), cfg$model_chunk_size, width, length(cfg$models))
      waves <- array_waves(cfg, length(tasks))
      add("arrays", "pass", sprintf("%d tasks across %d arrays, largest index %d, concurrency up to %d",
                                     length(tasks), nrow(waves), max(waves$tasks), min(max(waves$tasks), cfg$n_workers)))
    }
    add("allocation", "warn", paste("Confirm nested submissions, shared paths, site limits and controller time.",
                                    "Worker allocation", cfg$slurm$worker$mem_gb, "GiB. Measure with --canary."))
  }
  free <- available_bytes(root)
  gib <- function(bytes) sprintf("%.1f GiB", bytes / 1024^3)
  add("filesystem", if (is.finite(free)) "pass" else "warn",
      if (is.finite(free)) paste(gib(free), "available before quotas") else "Free space unavailable")
  binary <- if (check_dependencies) attempt("processor", {
    path <- processor(cfg)
    usage <- system2(path, "--help", stdout = TRUE, stderr = TRUE)
    flags <- c("--design-manifest", "--null-scale", "--subsamples-per-size", "--strip-methods")
    if (!is.null(attr(usage, "status")) || !all(vapply(flags, function(f) any(grepl(f, usage, fixed = TRUE)), TRUE)))
      stop("Processor CLI does not support this pipeline")
    add("processor", "pass", path)
    path
  })
  if (!length(bad) && !is.null(binary)) {
    state <- make_state(cfg, root, branches, binary, persist = FALSE)
    ready <- file.exists(file.path(state$paths$processed, "complete.rds"))
    attempt("cache", {
      if (any(dir.exists(file.path(unlist(state$paths[names(state$keys)]), ".active"))))
        stop("Active cache lock. Inspect its run and scheduler status before starting.")
      verify_cache(state)
      add("cache", "pass", if (ready) "Processed files verified" else "No complete processed stage. New work required.")
    })
    if (!ready && !is.null(estimate_from)) attempt("storage", {
      estimate <- project_parquets(design, storage_reference(estimate_from, state))
      status <- if (!is.finite(free)) "warn" else if (free < estimate$bytes) "fail" else
        if (free < estimate$largest || estimate$approximate > 0) "warn" else "pass"
      add("storage", status, sprintf(paste("Estimated Parquets %s. Using the largest measured file gives %s.",
                                            "%d datasets lack a matched reference. Allow extra space for metadata, fits and reports."),
                                      gib(estimate$bytes), gib(estimate$largest), estimate$approximate))
    }) else if (!ready) {
      add("storage", "warn", "No size estimate. Supply --estimate-from with an untrimmed full-cohort run.")
    }
  }
  report <- bind_rows(rows)
  path <- report_path %||% tempfile(paste0("preflight-", cfg$mode, "-"), tmpdir = root, fileext = ".csv")
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(report, path)
  message("Preflight report ", path)
  report
}
