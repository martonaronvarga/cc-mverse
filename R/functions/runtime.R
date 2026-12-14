pipeline_packages <- c("targets", "dplyr", "readr", "tidyr", "purrr", "tibble", "ggplot2",
                       "arrow", "lme4", "lmerTest", "logger", "glue", "yaml", "digest", "openssl", "data.table", "htmltools", "ragg")
pipeline_sources <- c("runtime", "config", "paths", "logging", "branch_validation", "data_construction",
                      "design_integrity", "data_validation", "models", "random_effect_extraction",
                      "results", "nullification_diagnostics", "cse_definition_comparison",
                      "shuffle_adversarial_diagnostics", "processing", "model_chunk_array",
                      "calibration", "analysis_tables", "participant_variation", "reporting", "figures", "report_index")
source_files <- file.path("functions", paste0(pipeline_sources, ".R"))
required_packages <- function(tables_only = FALSE) {
  if (isTRUE(tables_only)) setdiff(pipeline_packages, c("ggplot2", "htmltools", "ragg")) else pipeline_packages
}
load_pipeline <- function(envir = parent.frame(), tables_only = FALSE) {
  packages <- required_packages(tables_only)
  missing <- setdiff(packages, basename(find.package(packages, quiet = TRUE)))
  if (length(missing)) stop("Missing R packages ", paste(missing, collapse = ", "))
  suppressPackageStartupMessages(library(dplyr))
  data.table::setDTthreads(1L)
  Sys.setenv(OMP_NUM_THREADS = "1")
  for (file in source_files[-1]) sys.source(file, envir)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
fingerprint <- function(...) digest::digest(list(...), algo = "sha256")
checksums <- function(paths, workers = 1L) {
  stopifnot(length(paths) > 0L, all(file.exists(paths)))
  hash <- function(path) {
    con <- file(path, "rb")
    on.exit(close(con))
    as.character(openssl::sha256(con))
  }
  if (workers <= 1L || length(paths) < 100L) return(setNames(vapply(paths, hash, ""), paths))
  workers <- min(workers, length(paths))
  blocks <- split(seq_along(paths), rep_len(seq_len(workers), length(paths)))
  results <- parallel::mclapply(blocks, function(i) vapply(paths[i], hash, ""), mc.cores = workers)
  stopifnot(all(vapply(results, is.character, logical(1))), identical(lengths(results), lengths(blocks)))
  values <- character(length(paths))
  values[unlist(blocks, use.names = FALSE)] <- unlist(results, use.names = FALSE)
  setNames(values, paths)
}

parse_cli <- function(args) {
  opts <- list(mode = "test", config_path = "pipeline.yaml", dry = FALSE, preflight = FALSE,
               canary = FALSE, prepare_only = FALSE, tables_only = FALSE, verify = FALSE,
               output = "outputs/v2", overrides = list())
  if (length(args) && !startsWith(args[1], "-")) {
    opts$mode <- args[1]
    args <- args[-1]
  }
  positive_integer <- function(x) {
    value <- suppressWarnings(as.numeric(x))
    if (!is.finite(value) || value < 1 || value > .Machine$integer.max || value != floor(value))
      stop("Expected a positive integer for ", flag)
    as.integer(value)
  }
  while (length(args)) {
    flag <- args[1]
    args <- args[-1]
    if (flag == "--dry-run") {
      opts$dry <- TRUE
    } else if (flag == "--preflight") {
      opts$preflight <- TRUE
    } else if (flag == "--canary") {
      opts$canary <- TRUE
    } else if (flag == "--prepare-only") {
      opts$prepare_only <- TRUE
    } else if (flag == "--tables-only") {
      opts$tables_only <- TRUE
    } else if (flag == "--verify") {
      opts$verify <- TRUE
    } else if (flag %in% c("--overwrite", "--overwrite-results")) {
      opts$overrides$overwrite_results <- TRUE
    } else if (flag == "--exclude-disagreements") {
      opts$overrides$exclude_disagreements <- TRUE
    } else {
      if (!length(args)) stop("Missing value for ", flag)
      value <- args[1]
      args <- args[-1]
      switch(flag,
        "--mode" = opts$mode <- value,
        "--config" = opts$config_path <- value,
        "--output" = opts$output <- value,
        "--estimate-from" = opts$estimate_from <- value,
        "--workers" = opts$overrides$n_workers <- positive_integer(value),
        "--model-chunk-size" = opts$overrides$model_chunk_size <- positive_integer(value),
        "--log-level" = opts$overrides$log_level <- value,
        "--alpha" = opts$overrides$alpha <- as.numeric(value),
        "--null-scale" = opts$overrides$null_scale <- value,
        "--replicates" = opts$overrides$replicates <- positive_integer(value),
        "--raw-csv" = {
          opts$overrides$raw_csv <- value
          opts$overrides$rebuild <- FALSE
          opts$overrides$use_simulated_data <- FALSE
        },
        stop("Unknown option ", flag))
    }
  }
  if (opts$dry && opts$preflight) stop("Choose --dry-run or --preflight")
  if (opts$verify && (opts$dry || opts$preflight || opts$prepare_only))
    stop("--verify requires a completed report")
  if (!is.null(opts$estimate_from) && !opts$preflight) stop("--estimate-from requires --preflight")
  if (opts$mode == "calibration" && (opts$canary || opts$prepare_only || opts$preflight))
    stop("Use calibration --dry-run to check the simulation plan. Launch checks require an empirical design.")
  opts
}

# The largest and smallest planned fractions exercise both ends of the
# production design. Keep all models and use the same cohort and seed.
canary_config <- function(cfg) {
  if (!"present" %in% cfg$effect_conditions || !"none" %in% cfg$outlier_methods)
    stop("The canary requires the observed, untrimmed reference")
  cfg$sample_sizes <- unique(range(cfg$sample_sizes))
  cfg$n_subsamples <- 1L
  cfg$effect_conditions <- "present"
  cfg$outlier_methods <- "none"
  cfg$transformations <- if ("no_log_rt" %in% cfg$transformations) "no_log_rt" else cfg$transformations[1]
  cfg$model_chunk_size <- length(cfg$models)
  cfg$canary <- TRUE
  cfg
}

run_checked <- function(command, args, ...) {
  status <- system2(command, shQuote(args), ...)
  if (!identical(status, 0L)) stop(command, " exited with status ", status)
}

processor <- function(config) {
  if (config$mode == "calibration" && all(config$effect_conditions == "present") &&
      all(config$outlier_methods == "none")) return(NULL)
  path <- Sys.getenv("PROCESS_BIN")
  if (!nzchar(path)) {
    run_checked("cargo", c("build", "--locked", "--manifest-path", "rust/Cargo.toml",
                            "--bin", "process", if (config$rust_release) "--release"))
    path <- file.path(Sys.getenv("CARGO_TARGET_DIR", "rust/target"),
                      if (config$rust_release) "release" else "debug", "process")
  }
  if (file.access(path, 1) != 0L) stop("Cannot execute ", path)
  normalizePath(path)
}

input_sources <- function(config) {
  if (config$use_simulated_data || config$mode == "calibration") return(character())
  if (config$rebuild) file.path(config$raw_dir, raw_sources) else config$raw_csv
}

# Only execution-independent inputs enter a cache key. The complete source
# and version inventory is still saved in every run for provenance.
stage_keys <- function(cfg, branches, versions, sources, data_hash, bin_hash, generation,
                       plan = if (cfg$mode == "calibration") calibration_design(cfg)) {
  key <- function(...) fingerprint("cse-cache-v3", generation, versions[c("R", "dplyr", "tibble")], ...)
  code <- function(...) sources[file.path("functions", paste0(c(...), ".R"))]
  processing <- list(versions[c("arrow", "readr", "data.table")], code("processing"),
                     body(format_sample_size_for_rust), unname(bin_hash))
  simulation <- list(body(simulate_trials), cfg$n_participants, cfg$n_trials,
                     cfg$calibration$study_offsets, cfg$random_seed)
  bins <- list(trial_bin_count, body(assign_trial_bins))
  calibration <- cfg$mode == "calibration"
  if (calibration) {
    upstream <- key(simulation, plan, body(calibration_replicate),
                    body(run_calibration), versions["tidyr"], if (length(bin_hash)) list(processing, bins))
  } else {
    cohort <- if (cfg$rebuild && !cfg$use_simulated_data) {
      key(data_hash, cfg$exclude_disagreements, code("data_construction", "design_integrity"),
          versions[c("readr", "data.table", "purrr", "tidyr")])
    }
    input <- key(cohort %||% data_hash, cfg$use_simulated_data, cfg$exclude_disagreements,
                 cfg$pilot_per_study, if (!is.null(cfg$pilot_per_study)) cfg$random_seed,
                 if (cfg$use_simulated_data) simulation, bins, body(prepare_input),
                 code("data_validation"), body(infer_study_from_participant),
                 versions[c("readr", "data.table")])
    upstream <- key(input, processing, cfg$random_seed, unique(branches$data_id), cfg$null_scale)
  }
  models <- key(upstream, cfg$models, branches$branch_id, versions[c("arrow", "lme4", "lmerTest")],
                code("models", "results", "random_effect_extraction", "data_validation"),
                body(fit_chunk), body(checkpoint_width), body(model_chunk_ids), body(get_model_spec))
  keys <- if (calibration) c(models = models) else {
    diagnostics <- key(upstream, code("nullification_diagnostics", "cse_definition_comparison",
                                      "shuffle_adversarial_diagnostics", "paths"), body(diagnose_files))
    c(cohort = cohort, input = input, processed = upstream, models = models, diagnostics = diagnostics)
  }
  analysis <- key(keys, cfg$alpha, code("analysis_tables"), if (calibration) code("calibration"),
                  if (!calibration) list(body(parent_diagnostics), code("participant_variation")),
                  versions[c("readr", "purrr", "tidyr", "data.table")])
  c(keys, analysis = analysis, rendered = key(analysis, code("figures", "report_index"),
                                              versions[c("ggplot2", "htmltools", "ragg")]))
}

runtime_versions <- function(tables_only = FALSE) {
  c(R = R.version.string, vapply(required_packages(tables_only), function(p) as.character(packageVersion(p)), ""))
}

make_state <- function(config, root, branches, binary,
                       plan = if (config$mode == "calibration") calibration_design(config), persist = TRUE) {
  inputs <- input_sources(config)
  versions <- runtime_versions(config$tables_only)
  sources <- checksums(c("run.R", "_targets.R", "bin/worker.R", "slurm_fit_model_chunk_array.sh", source_files,
                         "rust/Cargo.lock", "rust/Cargo.toml", list.files("rust/src", recursive = TRUE, full.names = TRUE)))
  data_hash <- if (length(inputs)) checksums(inputs) else character()
  generation <- if (config$overwrite_results) basename(tempfile("new-")) else "default"
  bin_hash <- if (is.null(binary)) character() else checksums(binary)
  keys <- stage_keys(config, branches, versions, sources, data_hash, bin_hash, generation, plan)
  label <- paste0(config$mode, if (isTRUE(config$canary)) "-canary",
                  if (isTRUE(config$prepare_only)) "-prepare")
  run <- tempfile(paste0(label, "-"), tmpdir = file.path(root, "runs"))
  paths <- as.list(setNames(file.path(root, "cache", names(keys), keys), names(keys)))
  store_key <- if (config$mode == "calibration") keys[["models"]] else keys[["processed"]]
  paths$targets <- file.path(root, "cache", "targets", store_key)
  paths$run <- run
  paths$report <- file.path(run, "report")
  groups <- if (!is.null(plan)) nrow(plan) else nrow(branches) / length(config$models)
  state <- list(config = config, binary = binary, paths = paths, keys = keys, groups = groups,
                versions = versions, sources = sources, inputs = data_hash, bin_hash = bin_hash)
  if (!persist) return(state)
  for (path in paths) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(plan)) saveRDS(plan, file.path(run, "plan.rds"))
  saveRDS(state, file.path(run, "state.rds"))
  yaml::write_yaml(c(state, list(code_hashes = as.list(sources), input_hashes = as.list(data_hash),
                                package_versions = as.list(versions), stage_keys = as.list(keys))),
                   file.path(run, "resolved.yaml"))
  state
}

assert_current <- function(state) {
  stopifnot(identical(checksums(names(state$sources)), state$sources))
  if (length(state$bin_hash)) stopifnot(identical(checksums(state$binary), state$bin_hash))
  if (length(state$inputs)) stopifnot(identical(checksums(names(state$inputs)), state$inputs))
  TRUE
}

run_targets <- function(run) {
  state <- readRDS(file.path(run, "state.rds"))
  # Protect shared stages while a controller and its workers publish them.
  locks <- character()
  on.exit(for (lock in locks) {
    owner <- file.path(lock, "run")
    if (file.exists(owner) && identical(readLines(owner, warn = FALSE), run)) unlink(lock, recursive = TRUE)
  })
  for (stage in names(state$keys)) {
    lock <- file.path(state$paths[[stage]], ".active")
    if (!dir.create(lock, showWarnings = FALSE)) {
      stop("Another controller owns ", lock, ". Use --overwrite for a separate generation.")
    }
    locks <- c(locks, lock)
    writeLines(run, file.path(lock, "run"))
  }
  Sys.setenv(CSE_RUN = run)
  prepare <- isTRUE(state$config$prepare_only)
  build <- list(script = "_targets.R", store = state$paths$targets, callr_function = NULL, reporter = "balanced")
  if (prepare) build$names <- "processed"
  else if (isTRUE(state$config$tables_only)) build$names <- "tables"
  do.call(targets::tar_make, build)
  # Capture this invocation's status before another controller can use the
  # store. tar_meta retains earlier build durations for skipped targets.
  progress <- targets::tar_progress(store = state$paths$targets)
  timing <- targets::tar_meta(store = state$paths$targets, fields = c(name, seconds))
  progress$seconds <- timing$seconds[match(progress$name, timing$name)]
  progress$seconds[progress$progress == "skipped"] <- NA_real_
  stopifnot(all(progress$progress %in% c("completed", "skipped")))
  if (prepare) {
    assert_current(state)
    receipt <- targets::tar_read_raw("processed", store = state$paths$targets)
    stopifnot(file.exists(receipt), length(processed_files(receipt)) == state$groups)
    csv_table(progress, run, "execution")
    return(csv_table(tibble(receipt, sha256 = unname(checksums(receipt)),
                            datasets = state$groups), run, "prepared"))
  }
  figures <- if (!isTRUE(state$config$tables_only))
    targets::tar_read_raw("rendered", store = state$paths$targets)
  publish_report(state, targets::tar_read_raw("tables", store = state$paths$targets), figures, progress)
}
