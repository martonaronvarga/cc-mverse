# R/functions/config.R - Configuration Management
# Centralized configuration with validation

load_config <- function(mode = "local",
                        config_path = find_config_yaml(),
                        overrides = list()) {
  if (!file.exists(config_path)) {
    stop("Config not found: ", config_path)
  }

  raw <- yaml::read_yaml(config_path)

  if (!mode %in% names(raw$modes)) stop("Unknown mode ", mode)
  # Start with defaults from top-level sections
  config <- list(
    mode = mode,
    is_hpc = (mode == "hpc"),
    is_test = (mode == "test"),

    # Data
    raw_csv = raw$data$raw_csv,
    rebuild = isTRUE(raw$data$rebuild),
    raw_dir = raw$data$raw_dir,
    exclude_disagreements = isTRUE(raw$data$exclude_disagreements),
    null_scale = raw$analysis$null_scale %||% "raw",
    calibration = raw$calibration,
    n_participants = raw$data$n_participants,
    n_trials = raw$data$n_trials,
    random_seed = raw$data$random_seed,
    use_simulated_data = raw$data$use_simulated %||% FALSE,

    # Analysis axes
    sample_sizes = as.numeric(raw$analysis$sample_sizes),
    n_subsamples = raw$analysis$n_subsamples,
    transformations = as.character(raw$analysis$transformations),
    outlier_methods = as.character(raw$analysis$outlier_methods),
    effect_conditions = as.character(raw$analysis$effect_conditions),
    strip_methods = as.character(raw$analysis$strip_methods),
    alpha = raw$analysis$alpha %||% 0.05,

    # Models
    models = build_model_specs(raw$models),

    # SLURM
    slurm = raw$slurm,

    # Rust
    rust_release = raw$rust$release %||% TRUE,
    rust_threads = raw$rust$threads %||% 0L,
    writer_threads = raw$rust$writer_threads %||% 0L,
    save_metadata = raw$rust$save_metadata %||% FALSE,

    # Logging
    log_level = raw$logging$level %||% "info",

    # Execution/cache policy
    model_chunk_size = raw$execution$model_chunk_size %||% 50L,
    overwrite_results = isTRUE(raw$execution$overwrite_results %||% FALSE),

    # Workers (will be overridden by mode)
    n_workers = 4L
  )

  # Apply mode-specific overrides
  mode_cfg <- raw$modes[[mode]]
  if (!is.null(mode_cfg)) {
    for (key in names(mode_cfg)) {
      config[[key]] <- mode_cfg[[key]]
    }
  }

  # Apply CLI overrides (highest priority)
  for (key in names(overrides)) {
    if (!is.null(overrides[[key]])) {
      config[[key]] <- overrides[[key]]
    }
  }

  for (axis in c("effects", "slope_sd", "serial_correlation", "study_offsets")) {
    config$calibration[[axis]] <- as.numeric(config$calibration[[axis]])
  }
  # Ensure numeric types
  for (name in c("n_subsamples", "n_workers", "model_chunk_size", "n_participants", "n_trials", "random_seed")) {
    value <- config[[name]]
    if (length(value) != 1L || !is.finite(value) || value != floor(value)) stop("Expected integer ", name)
  }
  config$sample_sizes <- as.numeric(config$sample_sizes)
  config$n_subsamples <- as.integer(config$n_subsamples)
  config$n_workers <- as.integer(config$n_workers)
  config$model_chunk_size <- as.integer(config$model_chunk_size %||% 50L)
  config$n_participants <- as.integer(config$n_participants)
  config$n_trials <- as.integer(config$n_trials)

  # Include the stopping policy in the model key, independent of scheduling.
  budget <- config$singular_maxfun
  if (!is.null(budget)) {
    if (!is.numeric(budget) || length(budget) != 1L || !is.finite(budget) ||
        budget < 30 || budget > .Machine$integer.max || budget != floor(budget))
      stop("singular_maxfun must be an integer of at least 30")
    for (name in names(config$models)) {
      spec <- config$models[[name]]
      if (spec$type != "lmm") next
      if (!identical(spec$control$optimizer, "bobyqa") || budget > spec$control$optCtrl$maxfun)
        stop("singular_maxfun requires bobyqa and cannot exceed its maxfun")
      config$models[[name]]$singular_maxfun <- as.integer(budget)
    }
  }

  if (!is.null(config$replicates) && mode != "calibration") stop("--replicates requires calibration mode")
  if (mode == "calibration" && !is.null(overrides$raw_csv)) stop("--raw-csv cannot be used with calibration")
  if (config$exclude_disagreements && (!config$rebuild || config$use_simulated_data || mode == "calibration"))
    stop("Disagreement sensitivity requires raw studies")
  if (!is.null(config$pilot_per_study)) {
    n <- config$pilot_per_study
    stopifnot(length(n) == 1L, is.finite(n), n > 0, n == floor(n))
  }
  validate_config(config)
  config
}

#' Find pipeline.yaml by walking up from the working directory
find_config_yaml <- function() {
  candidates <- c(
    "pipeline.yaml",
    file.path("..", "pipeline.yaml"),
    file.path(Sys.getenv("TAR_PROJECT", unset = "."), "pipeline.yaml")
  )
  for (p in candidates) {
    if (file.exists(p)) {
      return(normalizePath(p))
    }
  }
  stop("Cannot find pipeline.yaml. Looked in: ", paste(candidates, collapse = ", "))
}

#' Build model specifications from YAML
build_model_specs <- function(models_yaml) {
  optimizer <- models_yaml$lmm_optimizer %||% list()
  make_lmer_check <- function(action, tol) list(action = action, tol = tol)
  control <- list(
    optimizer = optimizer$name %||% "bobyqa",
    check.conv.grad = make_lmer_check("warning", tol = optimizer$check_conv_grad_tol %||% 1e-5),
    check.conv.hess = make_lmer_check("warning", tol = optimizer$check_conv_hess_tol %||% 1e-6),
    calc.derivs = TRUE,
    optCtrl = list(maxfun = optimizer$maxfun %||% 300000L)
  )

  specs <- list()
  for (name in setdiff(names(models_yaml), "lmm_optimizer")) {
    m <- models_yaml[[name]]
    if (identical(m$enabled, FALSE)) next
    spec <- list(
      type = m$type,
      formula_full = m$formula_full
    )
    if (!is.null(m$formula_null)) {
      spec$formula_null <- m$formula_null
    }
    if (m$type == "lmm") {
      spec$control <- control
    }
    specs[[name]] <- spec
  }
  specs
}

#' Validate configuration
validate_config <- function(config) {
  stopifnot(
    config$null_scale %in% c("raw", "log"),
    length(config$alpha) == 1L, is.finite(config$alpha), config$alpha > 0, config$alpha < 1,
    config$n_subsamples >= 1L, all(config$sample_sizes > 0 & config$sample_sizes <= 1),
    config$random_seed >= 0, config$random_seed <= .Machine$integer.max,
    length(normalize_effect_condition(config$effect_conditions)) > 0L,
    length(normalize_transformation(config$transformations)) > 0L,
    length(normalize_outlier(config$outlier_methods)) > 0L,
    "n_participants >= 1" = config$n_participants >= 1,
    "n_trials >= 1" = config$n_trials >= 1,
    "n_workers >= 1" = config$n_workers >= 1,
    "model_chunk_size >= 1" = config$model_chunk_size >= 1,
    "sample_sizes non-empty" = length(config$sample_sizes) > 0,
    "models non-empty" = length(config$models) > 0,
    all(vapply(config$models, function(m) m$type %in% c("lmm", "lm", "rmanova"), TRUE)),
    config$log_level %in% c("error", "warn", "info", "debug", "trace"),
    config$rust_threads >= 0
  )
  for (axis in c("sample_sizes", "transformations", "outlier_methods", "effect_conditions", "strip_methods")) {
    if (anyDuplicated(config[[axis]])) stop("Duplicated values in ", axis)
  }
  if ("null_interaction" %in% config$effect_conditions) {
    stopifnot(length(config$strip_methods) > 0L)
    normalize_strip_method(config$strip_methods, rep("null_interaction", length(config$strip_methods)))
  }
  invisible(config)
}

#' Generate all branch combinations
#'
#' Branch design:
#'   - Data branches (processed by Rust): unique by
#'     (sample_size, subsample_id, transformation, outlier, effect_condition, strip_method)
#'   - Model branches (fitted by R): each data branch × each model
#'
#' At sample_size = 1.0, only subsample_id = 1 (deterministic, no sampling).
#' At all other fractions, n_subsamples independent draws.
#'
#' @param config Configuration list
#' @return Tibble with one row per branch combination
generate_all_branches <- function(config) {
  log_pipeline(logger::INFO, "Generating branch specifications")

  # Format each fraction once. Keep the original model-major ordering within
  # each draw so a branch index still identifies the same analysis.
  sizes <- config$sample_sizes
  counts <- ifelse(sizes == 1, 1L, config$n_subsamples)
  draws <- tibble::tibble(sample_size = rep(sizes, counts), subsample_id = sequence(counts))
  effects <- config$effect_conditions
  if (is.null(effects)) effects <- c("present", "null_interaction")
  models <- names(config$models)
  if (any(grepl("__", models, fixed = TRUE))) stop("Model names cannot contain '__'")
  expand <- function(effect, methods) {
    tidyr::expand_grid(draws, transformation = normalize_transformation(config$transformations),
                       outlier = normalize_outlier(config$outlier_methods), model = models,
                       effect_condition = effect, strip_method = methods)
  }
  methods <- as.character(config$strip_methods)
  branches <- dplyr::bind_rows(
    if ("present" %in% effects) expand("present", "none"),
    if ("null_interaction" %in% effects)
      expand("null_interaction", normalize_strip_method(methods, rep("null_interaction", length(methods))))
  )
  labels <- trimws(format_sample_size_for_rust(sizes))
  prefix <- with(branches, paste(labels[match(sample_size, sizes)], subsample_id, transformation, outlier, sep = "__"))
  suffix <- with(branches, paste(effect_condition, strip_method, sep = "__"))
  branches$branch_id <- paste(prefix, trimws(branches$model), suffix, sep = "__")
  branches$data_id <- paste(prefix, suffix, sep = "__")
  branches$n_total_branches <- nrow(branches)
  branches <- tibble::rowid_to_column(branches, "idx")

  # Validate constraints
  stopifnot(
    "present with non-none strip_method" =
      !any(branches$effect_condition == "present" & branches$strip_method != "none"),
    "null_both is absent" =
      !any(branches$effect_condition == "null_both"),
    "null_interaction with none strip_method" =
      !any(branches$effect_condition == "null_interaction" & branches$strip_method == "none"),
    "duplicate branch_id" =
      length(unique(branches$branch_id)) == nrow(branches)
  )

  log_pipeline(logger::INFO, "Generated {nrow(branches)} branch combinations")
  log_pipeline(
    logger::INFO,
    "  Unique data branches (Rust): {length(unique(branches$data_id))}"
  )
  log_pipeline(
    logger::INFO,
    "  Subsample levels: {paste(config$sample_sizes, collapse=', ')} x {config$n_subsamples} draws"
  )

  branches
}

format_sample_size_for_rust <- function(x) {
  # Use formatC with "fg" and then strip trailing .0
  s <- formatC(x, digits = 15, format = "fg")
  sub("\\.0$", "", s)
}

normalize_transformation <- function(x) {
  x <- as.character(x)
  unknown <- x[!x %in% c("log_rt", "no_log_rt")]
  if (length(unknown) > 0) stop("Unknown transformation(s): ", paste(unknown, collapse = ", "))
  x
}

normalize_outlier <- function(x) {
  x <- as.character(x)
  allowed <- c(
    "sd_2", "sd_2.5", "sd_3",
    "mad_2", "mad_2.5", "mad_3",
    "range_1000", "range_1250", "range_1500",
    "none"
  )
  unknown <- x[!x %in% allowed]
  if (length(unknown) > 0) stop("Unknown outlier method(s): ", paste(unknown, collapse = ", "))
  x
}

normalize_effect_condition <- function(x) {
  x <- as.character(x)
  unknown <- x[!x %in% c("present", "null_interaction")]
  if (length(unknown) > 0) stop("Unknown effect condition(s): ", paste(unknown, collapse = ", "))
  x
}

normalize_strip_method <- function(x, effect_condition) {
  effect_condition <- normalize_effect_condition(effect_condition)
  x <- as.character(x)
  x <- dplyr::recode(x, qmap_5 = "additive_qmap", qmap_5_trial_bin = "additive_qmap_trial_bin")
  bad_interaction <- effect_condition == "null_interaction" & !x %in% c("shuffle", "additive_qmap", "additive_qmap_trial_bin", "local_mean_residual", "local_median_residual")
  if (any(bad_interaction)) {
    stop(
      "Unknown strip method(s) for null_interaction: ",
      paste(unique(x[bad_interaction]), collapse = ", ")
    )
  }
  dplyr::if_else(effect_condition == "null_interaction", x, "none")
}

# Compose the Rust-consistent branch_id
compose_branch_id <- function(sample_size, subsample_id, transformation, outlier, model, effect_condition, strip_method) {
  model <- as.character(model)
  if (any(grepl("__", model, fixed = TRUE))) {
    stop("Model names cannot contain '__' because branch_id uses it as a field separator: ", paste(model[grepl("__", model, fixed = TRUE)], collapse = ", "))
  }
  paste0(
    trimws(format_sample_size_for_rust(sample_size)), "__",
    trimws(as.integer(subsample_id)), "__",
    trimws(normalize_transformation(transformation)), "__",
    trimws(normalize_outlier(outlier)), "__",
    trimws(as.character(model)), "__",
    trimws(normalize_effect_condition(effect_condition)), "__",
    trimws(normalize_strip_method(strip_method, effect_condition))
  )
}

#' Get model specification by name
#'
#' @param config Configuration
#' @param model_name Name of model
#'
#' @return Model specification list
#'
get_model_spec <- function(config, model_name) {
  spec <- config$models[[model_name]]

  if (is.null(spec)) {
    stop(glue::glue("Unknown model: {model_name}"))
  }

  spec
}
