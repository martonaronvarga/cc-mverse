diagnose_files <- function(state, branches, processed) {
  paths <- state$paths
  out <- file.path(paths$diagnostics, "diagnostics.rds")
  record <- paste0(out, ".complete")
  if (verified(out, record)) return(out)
  workers <- controller_workers(state$config)
  manifest <- distinct(branches, data_id, .keep_all = TRUE)
  stopifnot(identical(basename(processed), paste0("processed__", manifest$data_id, ".parquet")))
  # Check shuffle invariants before trimming. Filtering can change group membership.
  references <- which(manifest$effect_condition == "present")
  lookup <- match(row_reference_key(manifest), row_reference_key(manifest[references, ]))
  worker <- function(i) {
    path <- processed[i]
    data <- read_processed_diagnostic_file(path)
    diagnostic <- compute_nullification_diagnostic_for_path(path, data)
    if (manifest$strip_method[i] == "shuffle" && manifest$outlier[i] == "none" && !is.na(lookup[i])) {
      j <- references[lookup[i]]
      check <- build_shuffle_adversarial_diagnostic(arrow::read_parquet(processed[j]), data,
                                                    manifest$data_id[i], manifest$data_id[j])
      if (!isTRUE(check$multiset_preserved)) stop("Shuffle changed participant-by-condition multisets")
      diagnostic <- left_join(diagnostic, check, by = "data_id")
    }
    diagnostic
  }
  # Fixed boundaries allow retries with a different number of workers.
  block_size <- min(100L, ceiling(length(processed) / 8))
  blocks <- split(seq_along(processed), ceiling(seq_along(processed) / block_size))
  chunk <- function(idx) {
    file <- file.path(paths$diagnostics, paste0("diagnostics-", min(idx), ".rds"))
    if (!verified(file, paste0(file, ".complete"))) {
      write_rds_atomic(bind_rows(lapply(idx, worker)), file)
      write_record(file, paste0(file, ".complete"))
    }
    file
  }
  pieces <- parallel_jobs(blocks, chunk, workers)
  d <- bind_rows(lapply(pieces, readRDS))
  stopifnot(identical(d$data_id, manifest$data_id))
  d$subsample_id <- manifest$subsample_id
  d <- attach_nullification_reference_metrics(d, state$config$null_scale)
  stopifnot(!anyDuplicated(d$data_id), setequal(d$data_id, manifest$data_id))
  write_rds_atomic(d, out)
  write_record(out, record)
}

# Some analyses request fractional draws only. Evaluate an untrimmed parent
# without adding any model branches or using the realized fit to select draws.
parent_diagnostics <- function(state, diagnostics) {
  cfg <- state$config
  if (!"null_interaction" %in% cfg$effect_conditions) return(NULL)
  target <- if (cfg$null_scale == "log") "log_rt" else "no_log_rt"
  parent <- filter(diagnostics, sample_size == 1, outlier == "none", transformation == target)
  if (nrow(parent) == length(cfg$strip_methods) + 1L) return(parent)
  cfg$is_hpc <- FALSE
  cfg$n_workers <- 1L
  cfg$sample_sizes <- 1
  cfg$n_subsamples <- 1L
  cfg$outlier_methods <- "none"
  cfg$transformations <- target
  cfg$effect_conditions <- c("present", "null_interaction")
  state$config <- cfg
  state$paths$processed <- file.path(state$paths$diagnostics, "parents")
  dir.create(state$paths$processed, showWarnings = FALSE)
  specs <- generate_all_branches(cfg)
  files <- process_inputs(state, specs, file.path(state$paths$input, "trials.csv"))
  attach_nullification_reference_metrics(bind_rows(lapply(files, compute_nullification_diagnostic_for_path)), cfg$null_scale)
}

cache_artifacts <- function(directory, dependencies, render) {
  receipt <- file.path(directory, "complete.rds")
  # 'render' is lazy. Reuse an earlier alpha only if the underlying
  # checkpoints still have the same content after any interrupted work.
  signature <- fingerprint(checksums(dependencies))
  if (!file.exists(receipt) || !identical(readRDS(receipt)$signature, signature)) {
    files <- render
    stopifnot(length(files) > 0L, all(dirname(files) == directory), !anyDuplicated(files),
              all(file.size(files) > 0))
    record <- list(signature = signature, files = checksums(files))
    write_rds_atomic(record, receipt)
  }
  receipt
}

publish_report <- function(state, tables, figures, progress) {
  paths <- state$paths
  run <- paths$run
  artifacts <- function(receipt, directory) {
    files <- readRDS(receipt)$files
    stopifnot(length(files) > 0L, all(dirname(names(files)) == directory))
    files
  }
  stopifnot(identical(is.null(figures), isTRUE(state$config$tables_only)))
  record <- c(artifacts(tables, paths$analysis), if (!is.null(figures)) artifacts(figures, paths$rendered))
  reports <- names(record)
  stopifnot(!anyDuplicated(basename(reports)), is.null(figures) || "index.html" %in% basename(reports))
  plan <- basename(reports) %in% c("chunks.csv", "simulation_plan.csv")
  copies <- file.path(ifelse(plan, run, paths$report), basename(reports))
  stopifnot(sum(plan) == 1L, all(file.copy(reports, copies, overwrite = TRUE)))
  hashes <- checksums(copies)
  if (!identical(unname(hashes), unname(record))) stop("Corrupted cache entry in published tables or figures. Use --overwrite for a fresh run.")
  hashes <- c(checksums(file.path(run, c("resolved.yaml", "branches.csv"))), hashes)
  if (state$config$mode != "calibration") {
    # These hashes were checked by preflight or written during this build.
    input <- readRDS(file.path(paths$input, "complete.rds"))
    if (!is.null(paths$cohort)) input <- c(input, readRDS(file.path(paths$cohort, "complete.rds")))
    processed <- file.path(paths$processed, "complete.rds")
    metadata <- readRDS(processed)[file.path(paths$processed, c("samples.csv", "membership.csv", "metadata.json"))]
    stopifnot(!anyNA(metadata))
    hashes <- c(hashes, input, metadata, checksums(processed))
  }
  hashes <- c(hashes, checksums(csv_table(progress, run, "execution")))
  assert_current(state)
  manifest <- tibble(file = names(hashes), bytes = file.size(file), sha256 = unname(hashes))
  stopifnot(!anyNA(manifest$bytes), !anyDuplicated(manifest$file))
  tmp <- tempfile(tmpdir = run)
  readr::write_csv(manifest, tmp, num_threads = 1L)
  path <- file.path(run, "manifest.csv")
  stopifnot(file.rename(tmp, path))
  path
}
