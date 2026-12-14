# R/functions/nullification_diagnostics.R - lightweight residual CSE diagnostics

required_nullification_columns <- c("participant_id", "cong", "prev_cong", "rt")

participant_mean_cse <- function(df) {
  # Group once for the whole file. Missing cells must remain missing.
  if (!nrow(df)) return(numeric())
  levels <- c("-1", "1")
  cells <- tapply(df$rt, list(df$participant_id, factor(df$cong, levels),
                              factor(df$prev_cong, levels)), mean, na.rm = TRUE)
  unname((cells[, 2, 2] - cells[, 2, 1]) - (cells[, 1, 2] - cells[, 1, 1]))
}

pooled_quantile_cse <- function(df, probs = c(0.1, 0.25, 0.5, 0.75, 0.9)) {
  # Calculate all requested quantiles from one partition of the four cells.
  out <- rep(NA_real_, length(probs))
  if (nrow(df)) {
    levels <- c("-1", "1")
    q <- tapply(df$rt, list(factor(df$cong, levels), factor(df$prev_cong, levels)),
                stats::quantile, probs = probs, na.rm = TRUE, names = FALSE, simplify = FALSE)
    if (all(lengths(q) == length(probs)))
      out <- (q[[2, 2]] - q[[2, 1]]) - (q[[1, 2]] - q[[1, 1]])
  }
  names(out) <- paste0("q", gsub("\\.", "", sprintf("%.2f", probs)), "_cse")
  out
}

cell_count_minimum <- function(df) {
  tab <- table(df$cong, df$prev_cong)
  if (!all(c("-1", "1") %in% rownames(tab)) || !all(c("-1", "1") %in% colnames(tab))) {
    return(0L)
  }
  as.integer(min(tab[c("-1", "1"), c("-1", "1")]))
}

marginal_effect <- function(df, predictor) {
  if (!predictor %in% names(df)) return(NA_real_)
  x <- as.numeric(as.character(df[[predictor]]))
  pos <- df$rt[x == 1]
  neg <- df$rt[x == -1]
  if (length(pos) == 0L || length(neg) == 0L) return(NA_real_)
  mean(pos, na.rm = TRUE) - mean(neg, na.rm = TRUE)
}

participant_rows <- function(df) split(seq_len(nrow(df)), df$participant_id)

mean_lag1_autocorr <- function(df, groups = participant_rows(df)) {
  if (!all(c("participant_id", "rt") %in% names(df))) return(NA_real_)
  trial <- if ("trial_index" %in% names(df)) as.numeric(df$trial_index)
  vals <- vapply(groups, function(i) {
    if (length(i) < 3L) return(NA_real_)
    if (!is.null(trial)) i <- i[order(trial[i])]
    rt <- df$rt[i]
    suppressWarnings(stats::cor(head(rt, -1), tail(rt, -1), use = "complete.obs"))
  }, numeric(1))
  mean(vals[is.finite(vals)], na.rm = TRUE)
}

mean_trial_slope <- function(df, groups = participant_rows(df)) {
  if (!all(c("participant_id", "trial_index", "rt") %in% names(df))) return(NA_real_)
  trial <- suppressWarnings(as.numeric(df$trial_index))
  valid <- is.finite(trial) & is.finite(df$rt)
  # OLS with an intercept. Avoid constructing a model frame per participant.
  vals <- vapply(groups, function(i) {
    i <- i[valid[i]]
    if (length(i) < 2L) return(NA_real_)
    x <- trial[i] - mean(trial[i])
    y <- df$rt[i] - mean(df$rt[i])
    sum(x * y) / sum(x^2)
  }, numeric(1))
  mean(vals[is.finite(vals)], na.rm = TRUE)
}

post_error_slowing <- function(df) {
  if (!all(c("prev_correct", "rt") %in% names(df))) return(NA_real_)
  prev <- as.character(df$prev_correct)
  post_error <- df$rt[prev %in% c("FALSE", "False", "false", "0")]
  post_correct <- df$rt[prev %in% c("TRUE", "True", "true", "1")]
  if (length(post_error) == 0L || length(post_correct) == 0L) return(NA_real_)
  mean(post_error, na.rm = TRUE) - mean(post_correct, na.rm = TRUE)
}

source_row_monotonic <- function(df) {
  if (!"source_row" %in% names(df)) return(NA)
  row <- suppressWarnings(as.numeric(df$source_row))
  all(is.finite(row)) && !is.unsorted(row, strictly = TRUE)
}

block_mean_sd <- function(df) {
  if (!all(c("participant_id", "block_index", "rt") %in% names(df))) return(NA_real_)
  block_id <- paste(df$participant_id, df$block_index, sep = "__")
  means <- tapply(df$rt, block_id, mean, na.rm = TRUE)
  stats::sd(means[is.finite(means)], na.rm = TRUE)
}

transition_imbalance <- function(df) {
  if (!all(c("cong", "prev_cong") %in% names(df))) return(NA_real_)
  tab <- table(df$cong, df$prev_cong)
  if (sum(tab) == 0L) return(NA_real_)
  props <- as.numeric(tab) / sum(tab)
  max(props, na.rm = TRUE) - min(props, na.rm = TRUE)
}

# The local Rust generators use four bins, with five observations required per cell.
trial_bin_count <- 4L

assign_trial_bins <- function(x) {
  x |> dplyr::group_by(participant_id) |>
    dplyr::mutate(trial_bin = 1L + floor(trial_bin_count * (dplyr::row_number() - 1L) / dplyr::n())) |>
    dplyr::ungroup()
}

time_bin_quantile_cse <- function(df, n_bins = trial_bin_count) {
  if (!all(c("trial_index", "rt", "cong", "prev_cong") %in% names(df))) return(c(max_abs_timebin_q050_cse = NA_real_))
  trial <- suppressWarnings(as.numeric(df$trial_index))
  ok <- is.finite(trial)
  if (sum(ok) < 4L || length(unique(trial[ok])) < n_bins) return(c(max_abs_timebin_q050_cse = NA_real_))
  bins <- df[["trial_bin"]]
  if (!is.null(bins) && any(!bins %in% seq_len(n_bins))) stop("Invalid trial bins")
  if (is.null(bins)) bins <- ave(trial, df$participant_id, FUN = function(t)
    1L + floor((rank(t, ties.method = "first") - 1L) * n_bins / length(t)))
  vals <- vapply(sort(unique(bins[is.finite(bins)])), function(b) {
    x <- df[bins == b & !is.na(bins), , drop = FALSE]
    pooled_quantile_cse(x, probs = 0.5)[[1]]
  }, numeric(1))
  finite_vals <- vals[is.finite(vals)]
  c(max_abs_timebin_q050_cse = if (length(finite_vals) == n_bins) max(abs(finite_vals)) else NA_real_)
}

build_nullification_diagnostic <- function(
  df,
  data_id = NA_character_,
  effect_condition = NA_character_,
  strip_method = NA_character_,
  sample_size = NA_real_,
  outlier = NA_character_,
  transformation = NA_character_,
  reference_df = NULL,
  null_scale = "raw"
) {
  missing <- setdiff(required_nullification_columns, names(df))
  if (length(missing) > 0) {
    stop("Diagnostic data missing columns: ", paste(missing, collapse = ", "))
  }

  df$rt <- suppressWarnings(as.numeric(df$rt))
  df$cong <- as.character(df$cong)
  df$prev_cong <- as.character(df$prev_cong)
  valid <- is.finite(df$rt) & (identical(transformation, "log_rt") | df$rt > 0) &
    df$cong %in% c("-1", "1") & df$prev_cong %in% c("-1", "1") & !is.na(df$participant_id)
  d <- df[valid, , drop = FALSE]

  participant_cse <- participant_mean_cse(d)
  finite_participant_cse <- participant_cse[is.finite(participant_cse)]
  quantile_cse <- pooled_quantile_cse(d)
  current_cong_effect <- marginal_effect(d, "cong")
  previous_cong_effect <- marginal_effect(d, "prev_cong")
  groups <- participant_rows(d)
  lag1_autocorr <- mean_lag1_autocorr(d, groups)
  trial_slope <- mean_trial_slope(d, groups)
  post_error <- post_error_slowing(d)
  block_sd <- block_mean_sd(d)
  trans_imbalance <- transition_imbalance(d)
  timebin_qcse <- time_bin_quantile_cse(d)
  row_order_ok <- source_row_monotonic(df)
  reference_metrics <- NULL
  if (!is.null(reference_df)) {
    reference_metrics <- build_nullification_diagnostic(
      reference_df,
      data_id = NA_character_,
      effect_condition = "present",
      strip_method = "none",
      sample_size = sample_size,
      outlier = outlier,
      transformation = transformation,
      reference_df = NULL
    )
  }

  warnings <- character()
  if (sum(!valid) > 0) warnings <- c(warnings, paste0("dropped_invalid_rows=", sum(!valid)))
  if (length(participant_cse) == 0L || any(!is.finite(participant_cse))) {
    warnings <- c(warnings, "incomplete_participant_cells")
  }
  if (length(finite_participant_cse) == 0L) warnings <- c(warnings, "no_finite_participant_cse")
  min_n <- cell_count_minimum(d)
  if (min_n == 0L) warnings <- c(warnings, "missing_pooled_cell")

  mean_cse <- if (length(finite_participant_cse) == 0L) NA_real_ else mean(finite_participant_cse)
  median_cse <- if (length(finite_participant_cse) == 0L) NA_real_ else stats::median(finite_participant_cse)
  max_abs_participant_cse <- if (length(finite_participant_cse) == 0L) {
    NA_real_
  } else {
    max(abs(finite_participant_cse))
  }

  out <- data.frame(
    data_id = data_id,
    effect_condition = effect_condition,
    strip_method = strip_method,
    sample_size = sample_size,
    outlier = outlier,
    transformation = transformation,
    n_rows = nrow(df),
    n_rows_valid = nrow(d),
    n_participants = length(unique(d$participant_id)),
    n_studies = if ("study" %in% names(d)) length(unique(d$study)) else NA_integer_,
    studies = if ("study" %in% names(d)) paste(sort(unique(d$study)), collapse = ";") else NA_character_,
    cell_min_n = min_n,
    source_row_monotonic = row_order_ok,
    current_cong_effect = current_cong_effect,
    previous_cong_effect = previous_cong_effect,
    lag1_autocorr_mean = lag1_autocorr,
    trial_rt_slope_mean = trial_slope,
    block_mean_sd = block_sd,
    transition_imbalance = trans_imbalance,
    post_error_slowing = post_error,
    max_abs_timebin_q050_cse = timebin_qcse[[1]],
    mean_cse = mean_cse,
    participant_cse_sd = sd(finite_participant_cse),
    n_complete = length(finite_participant_cse),
    median_cse = median_cse,
    max_abs_participant_cse = max_abs_participant_cse,
    t(quantile_cse),
    warnings = paste(warnings, collapse = ";"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  out$preservation_pass <- NA
  out$preservation_warnings <- ""
  out$nullification_verdict <- if (identical(effect_condition, "present")) "reference_present" else "unpaired"
  if (!is.null(reference_metrics)) {
    out$effect_condition <- "null_interaction"
    out$subsample_id <- reference_metrics$subsample_id <- 1L
    out <- attach_nullification_reference_metrics(rbind(out, reference_metrics), null_scale)[1, ]
  }
  out
}

parse_processed_data_id <- function(path) {
  stem <- basename(path)
  stem <- sub("\\.(parquet|csv)$", "", stem, ignore.case = TRUE)
  stem <- sub("^processed__", "", stem)
  parts <- strsplit(stem, "__", fixed = TRUE)[[1]]
  out <- list(
    data_id = stem,
    sample_size = NA_real_,
    subsample_id = NA_integer_,
    transformation = NA_character_,
    outlier = NA_character_,
    effect_condition = NA_character_,
    strip_method = NA_character_
  )
  if (length(parts) == 6L) {
    out$sample_size <- suppressWarnings(as.numeric(parts[[1]]))
    out$subsample_id <- suppressWarnings(as.integer(parts[[2]]))
    out$transformation <- parts[[3]]
    out$outlier <- parts[[4]]
    out$effect_condition <- parts[[5]]
    out$strip_method <- parts[[6]]
  }
  out
}

metadata_only_nullification_diagnostics <- function(paths) {
  rows <- lapply(paths, function(path) {
    meta <- parse_processed_data_id(path)
    data.frame(
      data_id = meta$data_id,
      effect_condition = meta$effect_condition,
      strip_method = meta$strip_method,
      sample_size = meta$sample_size,
      subsample_id = meta$subsample_id,
      outlier = meta$outlier,
      transformation = meta$transformation,
      n_rows = NA_integer_,
      n_rows_valid = NA_integer_,
      n_participants = NA_integer_,
      n_studies = NA_integer_,
      studies = NA_character_,
      cell_min_n = NA_integer_,
      source_row_monotonic = NA,
      current_cong_effect = NA_real_,
      previous_cong_effect = NA_real_,
      lag1_autocorr_mean = NA_real_,
      trial_rt_slope_mean = NA_real_,
      block_mean_sd = NA_real_,
      transition_imbalance = NA_real_,
      post_error_slowing = NA_real_,
      max_abs_timebin_q050_cse = NA_real_,
      mean_cse = NA_real_,
      median_cse = NA_real_,
      max_abs_participant_cse = NA_real_,
      q010_cse = NA_real_,
      q025_cse = NA_real_,
      q050_cse = NA_real_,
      q075_cse = NA_real_,
      q090_cse = NA_real_,
      warnings = "metadata_only_fast_diagnostics",
      preservation_pass = NA,
      preservation_warnings = "metadata_only_fast_diagnostics",
      nullification_verdict = dplyr::case_when(
        meta$effect_condition == "present" ~ "reference_present_metadata_only",
        TRUE ~ "metadata_only_fast_diagnostics"
      ),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  dplyr::bind_rows(rows)
}

diagnostics_mode <- function() {
  fast <- tolower(Sys.getenv("FAST_DIAGNOSTICS", unset = ""))
  if (fast %in% c("1", "true", "yes")) return("metadata")
  mode <- tolower(Sys.getenv("DIAGNOSTICS_MODE", unset = "cached"))
  if (mode %in% c("fast", "metadata", "metadata_only")) return("metadata")
  if (mode %in% c("full", "uncached")) return("full")
  "cached"
}

use_fast_nullification_diagnostics <- function(n_paths = NULL) {
  identical(diagnostics_mode(), "metadata")
}

diagnostics_overwrite <- function() {
  tolower(Sys.getenv("DIAGNOSTICS_OVERWRITE", unset = "false")) %in% c("1", "true", "yes")
}

diagnostics_workers <- function() {
  workers <- suppressWarnings(as.integer(Sys.getenv("DIAGNOSTIC_WORKERS", unset = "1")))
  if (is.na(workers) || workers < 1L) workers <- 1L
  workers
}

diagnostics_progress_every <- function(total, workers = diagnostics_workers()) {
  every <- suppressWarnings(as.integer(Sys.getenv("DIAGNOSTIC_PROGRESS_EVERY", unset = NA_character_)))
  if (is.na(every) || every < 1L) every <- max(100L, workers * 25L)
  min(every, max(1L, total))
}

format_diagnostic_duration <- function(seconds) {
  seconds <- max(0, as.numeric(seconds))
  if (!is.finite(seconds)) return("unknown")
  if (seconds < 60) return(sprintf("%.0fs", seconds))
  if (seconds < 3600) return(sprintf("%.1fmin", seconds / 60))
  sprintf("%.1fh", seconds / 3600)
}

diagnostics_map_with_progress <- function(items, worker, label, workers = diagnostics_workers()) {
  total <- length(items)
  if (!total) return(list())
  every <- diagnostics_progress_every(total, workers)
  groups <- split(seq_len(total), ceiling(seq_len(total) / every))
  started <- Sys.time()
  out <- vector("list", total)
  completed <- 0L

  for (idx in groups) {
    batch <- items[idx]
    batch_out <- if (workers > 1L && .Platform$OS.type != "windows") {
      parallel::mclapply(batch, worker, mc.cores = workers)
    } else {
      lapply(batch, worker)
    }
    out[idx] <- batch_out
    completed <- completed + length(idx)
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    rate <- if (elapsed > 0) completed / elapsed else NA_real_
    remaining <- total - completed
    eta <- if (is.finite(rate) && rate > 0) remaining / rate else NA_real_
    log_pipeline(
      logger::INFO,
      sprintf(
        "%s: %d/%d (%.1f%%) complete; elapsed=%s; rate=%.2f/s; eta=%s",
        label,
        completed,
        total,
        100 * completed / total,
        format_diagnostic_duration(elapsed),
        rate,
        format_diagnostic_duration(eta)
      )
    )
  }
  out
}

read_processed_diagnostic_file <- function(path, columns = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") {
    df <- read.csv(path, stringsAsFactors = FALSE)
    if (!is.null(columns)) df <- df[intersect(columns, names(df))]
    return(df)
  }
  if (ext == "parquet") {
    if (!requireNamespace("arrow", quietly = TRUE)) {
      stop("Package 'arrow' is required to read parquet diagnostics input: ", path)
    }
    if (!is.null(columns)) {
      selected <- try(
        arrow::read_parquet(path, col_select = tidyselect::any_of(columns)),
        silent = TRUE
      )
      if (!inherits(selected, "try-error")) return(as.data.frame(selected))
    }
    return(as.data.frame(arrow::read_parquet(path)))
  }
  stop("Unsupported diagnostic input extension: ", ext)
}

reference_key <- function(meta) {
  paste(meta$sample_size, meta$subsample_id, meta$transformation, meta$outlier, sep = "__")
}

diagnostic_cache_path <- function(cache_dir, data_id) {
  safe <- gsub("[^A-Za-z0-9_.-]+", "_", data_id)
  file.path(cache_dir, paste0(safe, ".rds"))
}

write_rds_atomic <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(basename(path), ".tmp_"), tmpdir = dirname(path), fileext = ".rds")
  saveRDS(object, tmp)
  if (!file.rename(tmp, path)) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  path
}

compute_nullification_diagnostic_for_path <- function(path, df = read_processed_diagnostic_file(path)) {
  meta <- parse_processed_data_id(path)
  build_nullification_diagnostic(
    df,
    data_id = meta$data_id,
    effect_condition = meta$effect_condition,
    strip_method = meta$strip_method,
    sample_size = meta$sample_size,
    outlier = meta$outlier,
    transformation = meta$transformation,
    reference_df = NULL
  )
}

compute_nullification_diagnostic_cached <- function(path, cache_dir, overwrite = FALSE) {
  meta <- parse_processed_data_id(path)
  cache_path <- diagnostic_cache_path(cache_dir, meta$data_id)
  if (file.exists(cache_path) && !isTRUE(overwrite)) {
    return(readRDS(cache_path))
  }
  diagnostic <- compute_nullification_diagnostic_for_path(path)
  write_rds_atomic(diagnostic, cache_path)
  diagnostic
}

compute_nullification_diagnostic_cache_path <- function(path, cache_dir, overwrite = FALSE) {
  meta <- parse_processed_data_id(path)
  cache_path <- diagnostic_cache_path(cache_dir, meta$data_id)
  if (file.exists(cache_path) && !isTRUE(overwrite)) return(cache_path)
  diagnostic <- compute_nullification_diagnostic_for_path(path)
  write_rds_atomic(diagnostic, cache_path)
}

diagnostic_chunk_size <- function(default = 500L) {
  size <- suppressWarnings(as.integer(Sys.getenv("DIAGNOSTIC_CHUNK_SIZE", unset = as.character(default))))
  if (is.na(size) || size < 1L) size <- default
  size
}

shuffle_diagnostic_chunk_size <- function(default = 25L) {
  size <- suppressWarnings(as.integer(Sys.getenv("SHUFFLE_DIAGNOSTIC_CHUNK_SIZE", unset = as.character(default))))
  if (is.na(size) || size < 1L) size <- default
  size
}

list_processed_diagnostic_paths <- function(input_dir, pattern = "^processed__.*\\.(parquet|csv)$") {
  paths <- list.files(input_dir, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  if (!length(paths)) stop("No processed diagnostic files found in ", input_dir)
  sort(paths)
}

split_diagnostic_paths <- function(paths, chunk_size = diagnostic_chunk_size()) {
  paths <- sort(paths)
  if (!length(paths)) return(list())
  split(paths, ceiling(seq_along(paths) / max(1L, as.integer(chunk_size))))
}

compute_nullification_diagnostic_cache_paths <- function(paths, cache_dir, overwrite = FALSE) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  worker <- function(path) compute_nullification_diagnostic_cache_path(path, cache_dir, overwrite = overwrite)
  diagnostics_map_with_progress(
    paths,
    worker,
    label = "Nullification diagnostics cache",
    workers = diagnostics_workers()
  ) |>
    unlist(use.names = FALSE)
}

bind_diagnostic_rows <- function(rows) {
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(data.frame())
  if (requireNamespace("data.table", quietly = TRUE)) {
    return(as.data.frame(data.table::rbindlist(rows, fill = TRUE, use.names = TRUE)))
  }
  dplyr::bind_rows(rows)
}

nullification_diagnostic_chunk_path <- function(chunk_dir, cache_paths) {
  cache_paths <- sort(unique(unlist(cache_paths, use.names = FALSE)))
  if (!length(cache_paths)) stop("No nullification diagnostic cache files in chunk")
  first <- tools::file_path_sans_ext(basename(cache_paths[[1]]))
  last <- tools::file_path_sans_ext(basename(cache_paths[[length(cache_paths)]]))
  safe <- gsub("[^A-Za-z0-9_.-]+", "_", paste(length(cache_paths), first, last, sep = "__"))
  file.path(chunk_dir, paste0(substr(safe, 1L, 220L), ".rds"))
}

write_nullification_diagnostic_cache_chunk <- function(cache_paths, chunk_dir) {
  cache_paths <- sort(unique(unlist(cache_paths, use.names = FALSE)))
  if (!length(cache_paths)) stop("No nullification diagnostic cache files in chunk")
  output_path <- nullification_diagnostic_chunk_path(chunk_dir, cache_paths)
  diagnostics <- bind_diagnostic_rows(lapply(cache_paths, readRDS))
  write_rds_atomic(diagnostics, output_path)
}

aggregate_nullification_diagnostic_cache <- function(cache_paths, output_path) {
  cache_paths <- sort(unique(unlist(cache_paths, use.names = FALSE)))
  if (!length(cache_paths)) stop("No nullification diagnostic cache files to aggregate")
  rows <- lapply(cache_paths, readRDS)
  diagnostics <- attach_nullification_reference_metrics(bind_diagnostic_rows(rows))
  write_nullification_diagnostics(diagnostics, output_path)
}

aggregate_nullification_diagnostic_chunks <- function(chunk_paths, output_path) {
  chunk_paths <- sort(unique(unlist(chunk_paths, use.names = FALSE)))
  if (!length(chunk_paths)) stop("No nullification diagnostic chunk files to aggregate")
  rows <- lapply(chunk_paths, readRDS)
  diagnostics <- attach_nullification_reference_metrics(bind_diagnostic_rows(rows))
  write_nullification_diagnostics(diagnostics, output_path)
}

row_reference_key <- function(df) {
  paste(df$sample_size, df$subsample_id, df$transformation, df$outlier, sep = "__")
}

append_preservation_warning <- function(current, flag, label) {
  idx <- which(flag %in% TRUE)
  if (!length(idx)) return(current)
  current[idx] <- ifelse(nzchar(current[idx]), paste(current[idx], label, sep = ";"), label)
  current
}

attach_nullification_reference_metrics <- function(diagnostics, null_scale = "raw") {
  if (!nrow(diagnostics)) return(diagnostics)
  if (!"subsample_id" %in% names(diagnostics)) {
    diagnostics$subsample_id <- vapply(strsplit(diagnostics$data_id, "__", fixed = TRUE), function(x) {
      if (length(x) >= 2L) suppressWarnings(as.integer(x[[2]])) else NA_integer_
    }, integer(1))
  }
  references <- diagnostics[
    diagnostics$effect_condition == "present" & diagnostics$strip_method == "none",
    , drop = FALSE
  ]
  if (anyDuplicated(row_reference_key(references))) stop("Duplicate reference data")
  diagnostics$preservation_pass <- NA
  diagnostics$nullification_verdict <- ifelse(diagnostics$effect_condition == "present", "reference_present", "unpaired")
  if (!nrow(references)) return(diagnostics)

  delta_cols <- c(
    "current_cong_effect", "previous_cong_effect", "lag1_autocorr_mean",
    "trial_rt_slope_mean", "block_mean_sd", "transition_imbalance",
    "post_error_slowing", "max_abs_timebin_q050_cse", "mean_cse",
    "q010_cse", "q025_cse", "q050_cse", "q075_cse", "q090_cse"
  )
  delta_cols <- intersect(delta_cols, names(diagnostics))
  for (col in delta_cols) diagnostics[[paste0(col, "_delta_from_present")]] <- NA_real_

  ref_match <- match(row_reference_key(diagnostics), row_reference_key(references))
  matched_null <- diagnostics$effect_condition != "present" & !is.na(ref_match)
  if (!any(matched_null)) return(diagnostics)
  for (col in delta_cols) {
    delta <- rep(NA_real_, nrow(diagnostics))
    delta[matched_null] <- diagnostics[[col]][matched_null] - references[[col]][ref_match[matched_null]]
    diagnostics[[paste0(col, "_delta_from_present")]] <- delta
  }

  # Only the untrimmed parent on the generator's own scale can be assessed.
  target <- if (null_scale == "log") "log_rt" else "no_log_rt"
  parent <- matched_null & diagnostics$sample_size %in% 1 & diagnostics$outlier %in% "none" &
    diagnostics$transformation %in% target
  diagnostics$nullification_verdict[matched_null & !parent] <- "descriptive_only"
  small <- if (null_scale == "log") log1p(.01) else 5
  large <- if (null_scale == "log") log1p(.02) else 10
  limits <- c(mean_cse = small, q050_cse = small, q010_cse = large, q025_cse = large,
              q075_cse = large, q090_cse = large, max_abs_timebin_q050_cse = large,
              current_cong_effect_delta_from_present = small, previous_cong_effect_delta_from_present = small,
              lag1_autocorr_mean_delta_from_present = .05, transition_imbalance_delta_from_present = .01,
              trial_rt_slope_mean_delta_from_present = small / 100, block_mean_sd_delta_from_present = large)
  warnings <- rep("", nrow(diagnostics))
  for (metric in names(limits)) {
    value <- diagnostics[[metric]]
    if (is.null(value)) value <- rep(NA_real_, nrow(diagnostics))
    warnings <- append_preservation_warning(warnings, !is.finite(value), paste0("missing_", metric))
    warnings <- append_preservation_warning(warnings, abs(value) > limits[[metric]], paste0("excess_", metric))
  }
  invalid <- nzchar(diagnostics$warnings) | nzchar(references$warnings[ref_match]) |
    !diagnostics$source_row_monotonic %in% TRUE | diagnostics$n_rows != references$n_rows[ref_match]
  warnings <- append_preservation_warning(warnings, invalid, "invalid_or_incomplete_design")
  diagnostics$preservation_warnings[parent] <- warnings[parent]
  diagnostics$preservation_pass[parent] <- !nzchar(warnings[parent])
  diagnostics$nullification_verdict[parent] <- ifelse(nzchar(warnings[parent]), "fails_preservation_gates", "passes_preservation_gates")
  diagnostics
}

build_nullification_diagnostics_for_files <- function(paths) {
  rows <- lapply(paths, compute_nullification_diagnostic_for_path)
  attach_nullification_reference_metrics(dplyr::bind_rows(rows))
}

build_nullification_diagnostics_for_files_cached <- function(paths, cache_dir, overwrite = FALSE) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  worker <- function(path) compute_nullification_diagnostic_cached(path, cache_dir, overwrite = overwrite)
  workers <- diagnostics_workers()
  rows <- diagnostics_map_with_progress(
    paths,
    worker,
    label = "Nullification diagnostics",
    workers = workers
  )
  attach_nullification_reference_metrics(dplyr::bind_rows(rows))
}

write_nullification_diagnostics <- function(diagnostics, output_path = file.path("outputs", "analysis", "nullification_diagnostics.csv")) {
  dir <- dirname(output_path)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  write.csv(diagnostics, output_path, row.names = FALSE)
  invisible(output_path)
}

write_nullification_diagnostics_for_dir <- function(
  input_dir = file.path("data", "processed"),
  output_path = file.path("outputs", "analysis", "nullification_diagnostics.csv"),
  pattern = "^processed__.*\\.(parquet|csv)$"
) {
  paths <- list.files(input_dir, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  if (length(paths) == 0L) {
    stop("No processed diagnostic files found in ", input_dir)
  }
  mode <- diagnostics_mode()
  if (identical(mode, "metadata")) {
    log_pipeline(
      logger::WARN,
      "Using metadata-only nullification diagnostics for {length(paths)} processed files; set DIAGNOSTICS_MODE=cached or full to read parquet data"
    )
    diagnostics <- metadata_only_nullification_diagnostics(paths)
  } else if (identical(mode, "cached")) {
    cache_dir <- file.path(dirname(output_path), "diagnostics_cache", "nullification")
    log_pipeline(
      logger::INFO,
      "Using cached per-file nullification diagnostics for {length(paths)} processed files in {cache_dir}; workers={diagnostics_workers()}"
    )
    diagnostics <- build_nullification_diagnostics_for_files_cached(
      paths,
      cache_dir = cache_dir,
      overwrite = diagnostics_overwrite()
    )
  } else {
    diagnostics <- build_nullification_diagnostics_for_files(paths)
  }
  write_nullification_diagnostics(diagnostics, output_path)
}
