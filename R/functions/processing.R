# A cache entry becomes readable only after the checksum record is published.
write_record <- function(files, path, workers = 1L) {
  stopifnot(!anyDuplicated(files))
  record <- checksums(files, workers)
  tmp <- tempfile(tmpdir = dirname(path))
  saveRDS(record, tmp)
  stopifnot(file.rename(tmp, path))
  files
}

verified <- function(files, path, workers = 1L) {
  if (!file.exists(path)) return(FALSE)
  stored <- readRDS(path)
  if (anyDuplicated(files) || !all(file.exists(files)) || !identical(stored, checksums(files, workers)))
    stop("Corrupted cache entry ", path, ". Use --overwrite for a fresh run.")
  TRUE
}

controller_workers <- function(cfg) if (cfg$is_hpc) cfg$slurm$controller$cpus else cfg$n_workers

prepare_cohort <- function(state) {
  root <- state$paths$cohort
  if (is.null(root)) return(NULL)
  receipt <- file.path(root, "complete.rds")
  if (!file.exists(receipt)) {
    construct_trials(state$config$raw_dir, root, state$config$exclude_disagreements)
    write_record(list.files(root, "[.]csv$", full.names = TRUE), receipt)
  }
  receipt
}

prepare_input <- function(state, csv_path) {
  cfg <- state$config
  root <- state$paths$input
  path <- file.path(root, "trials.csv")
  receipt <- file.path(root, "complete.rds")
  if (file.exists(receipt)) {
    stopifnot(verified(names(readRDS(receipt)), receipt))
    return(path)
  }
  if (cfg$use_simulated_data) {
    x <- simulate_trials(cfg, cfg$random_seed, "raw", -20, 20, .2)
  } else {
    if (cfg$exclude_disagreements && !cfg$rebuild) stop("Disagreement sensitivity requires raw studies")
    fields <- c("study", "participant_id", "source_row", "source_row_within_study",
                "block_index", "trial_index", "cong", "prev_cong", "rt")
    x <- data.table::fread(csv_path, data.table = FALSE, select = if (cfg$rebuild) fields,
                          colClasses = c(participant_id = "character"))
  }
  if (!"source_row" %in% names(x)) x$source_row <- seq_len(nrow(x))
  if (!"study" %in% names(x)) x$study <- infer_study_from_participant(x$participant_id)
  if (!"block_index" %in% names(x)) x$block_index <- 1L
  validate_required_columns(x, c("participant_id", "trial_index", "source_row", "study", "block_index"))
  stopifnot(!anyNA(x$source_row), !anyDuplicated(x$source_row), !anyNA(x$study),
            !is.unsorted(x$source_row), !anyNA(x$block_index))
  stopifnot(nrow(distinct(x, study, participant_id)) == n_distinct(x$participant_id))
  if (!is.null(cfg$pilot_per_study)) {
    set.seed(cfg$random_seed)
    ids <- x |> distinct(study, participant_id) |> group_by(study) |>
      slice_sample(n = cfg$pilot_per_study) |> pull(participant_id)
    x <- filter(x, participant_id %in% ids)
  }
  validate_cse_branch_data(x, "input")
  x <- x |> select(study, participant_id, source_row, any_of("source_row_within_study"),
                    block_index, trial_index, cong, prev_cong, rt) |>
    assign_trial_bins()
  readr::write_csv(x, path, num_threads = 1L)
  write_record(list.files(root, pattern = "[.]csv$", full.names = TRUE), receipt)
  path
}

process_rust <- function(state, branches) {
  cfg <- state$config
  root <- state$paths$processed
  design <- file.path(root, "design.txt")
  writeLines(unique(branches$data_id), design)
  collapse <- function(x) paste(x, collapse = ",")
  sizes <- trimws(format_sample_size_for_rust(cfg$sample_sizes))
  counts <- ifelse(cfg$sample_sizes == 1, 1, cfg$n_subsamples)
  threads <- if (cfg$is_hpc) cfg$slurm$rust$cpus else cfg$n_workers
  if (cfg$rust_threads > 0) threads <- min(threads, cfg$rust_threads)
  args <- c("--input", file.path(state$paths$input, "trials.csv"), "--output-dir", root,
            "--sample-sizes", collapse(sizes), "--subsamples-per-size", collapse(paste(sizes, counts, sep = ":")),
            "--transformations", collapse(cfg$transformations), "--outliers", collapse(cfg$outlier_methods),
            "--effect-conditions", collapse(cfg$effect_conditions), "--null-scale", cfg$null_scale,
            "--seed", cfg$random_seed, "--threads", threads, "--log-level", cfg$log_level,
            "--design-manifest", design, "--overwrite", "--save-metadata")
  if ("null_interaction" %in% cfg$effect_conditions) args <- c(args, "--strip-methods", collapse(cfg$strip_methods))
  run_checked(state$binary, args, stdout = file.path(root, "process.log"),
              env = c(paste0("POLARS_MAX_THREADS=", threads), paste0("RAYON_NUM_THREADS=", threads)))
}

# Check participant identity and source rows, including order. Trimming may
# remove rows but can never add rows, move them or change their predictors.
check_membership <- function(input, root, design, files, workers = 1L) {
  roster <- data.table::fread(file.path(root, "samples.csv"), data.table = FALSE,
                             colClasses = c(participant_id = "character"))
  draw_key <- function(d) paste(d$sample_size, d$subsample_id)
  draws <- split(roster$participant_id, draw_key(roster))
  by_draw <- split(seq_len(nrow(design)), draw_key(design))
  stopifnot(setequal(names(draws), names(by_draw)))
  x <- data.table::fread(input, data.table = FALSE, colClasses = c(participant_id = "character"),
                         select = c("participant_id", "source_row", "cong", "prev_cong", "trial_bin"))
  people <- unique(x$participant_id)
  person <- match(x$participant_id, people)
  n <- length(people)
  check_draw <- function(key) {
    ids <- draws[[key]]
    indices <- by_draw[[key]]
    selected <- match(ids, people)
    stopifnot(!anyDuplicated(ids), !anyNA(selected),
              length(ids) == ceiling(n * design$sample_size[indices[1]]))
    rows <- which((seq_len(n) %in% selected)[person])
    sources <- x$source_row[rows]
    id_hash <- fingerprint(sort(ids, method = "radix"))
    row_hash <- fingerprint(sources)
    bind_rows(lapply(indices, function(i) {
      y <- arrow::read_parquet(files[i], col_select = c(participant_id, source_row, cong, prev_cong, trial_bin, rt))
      if (nrow(y) == length(rows)) {
        stopifnot(all(y$source_row == sources))
        original <- rows
      } else {
        pos <- match(y$source_row, sources)
        stopifnot(design$outlier[i] != "none", !anyNA(pos), !is.unsorted(pos, strictly = TRUE))
        original <- rows[pos]
      }
      stopifnot(all(y$participant_id == x$participant_id[original]),
                all(y$cong == x$cong[original]), all(y$prev_cong == x$prev_cong[original]),
                all(y$trial_bin == x$trial_bin[original]), all(is.finite(y$rt)))
      if (design$transformation[i] == "no_log_rt") stopifnot(all(y$rt > 0))
      tibble(data_id = design$data_id[i], id_hash, row_hash, n_sampled = length(ids),
             n_before = length(rows), n_after = nrow(y), n_retained = n_distinct(y$participant_id))
    }))
  }
  bind_rows(parallel_jobs(names(draws), check_draw, workers))
}

process_inputs <- function(state, branches, input) {
  root <- state$paths$processed
  design <- distinct(branches, data_id, .keep_all = TRUE)
  files <- file.path(root, paste0("processed__", design$data_id, ".parquet"))
  membership <- file.path(root, "membership.csv")
  receipt <- file.path(root, "complete.rds")
  outputs <- c(files, membership, file.path(root, c("metadata.json", "samples.csv", "design.txt")))
  stopifnot(all(list.files(root, pattern = "[.]parquet$", full.names = TRUE) %in% files))
  if (!verified(outputs, receipt, controller_workers(state$config))) {
    if (state$config$is_hpc) submit_job(state, "rust") else process_rust(state, branches)
    checked <- check_membership(input, root, design, files, controller_workers(state$config))
    readr::write_csv(checked, membership, num_threads = 1)
    write_record(outputs, receipt, controller_workers(state$config))
  }
  stopifnot(setequal(files, list.files(root, pattern = "[.]parquet$", full.names = TRUE)))
  files
}

processed_files <- function(receipt) {
  paths <- names(readRDS(receipt))
  paths[endsWith(paths, ".parquet")]
}

verify_cache <- function(state) {
  assert_current(state)
  paths <- state$paths
  if (state$config$mode != "calibration") {
    for (root in c(paths$cohort, paths$input, paths$processed)) {
      receipt <- file.path(root, "complete.rds")
      if (!file.exists(receipt)) next
      if (root == paths$processed) {
        parquets <- processed_files(receipt)
        stopifnot(length(parquets) == state$groups,
                  setequal(parquets, list.files(root, "[.]parquet$", full.names = TRUE)))
        files <- c(parquets, file.path(root, c("membership.csv", "metadata.json", "samples.csv", "design.txt")))
      } else {
        files <- list.files(root, "[.]csv$", full.names = TRUE)
      }
      stopifnot(verified(files, receipt, controller_workers(state$config)))
    }
    out <- file.path(paths$diagnostics, "diagnostics.rds")
    verified(out, paste0(out, ".complete"))
  }
  width <- checkpoint_width(state$groups)
  ids <- if (state$config$mode == "calibration") seq(1, state$groups, by = width) else seq_len(ceiling(state$groups / width))
  expected <- chunk_file(state, ids)
  files <- list.files(paths$models, "[.]parquet$", full.names = TRUE)
  records <- list.files(paths$models, "[.]parquet[.]complete$", full.names = TRUE)
  stopifnot(all(files %in% expected), all(records %in% paste0(expected, ".complete")))
  for (record in records) stopifnot(verified(sub("[.]complete$", "", record), record))
  TRUE
}
