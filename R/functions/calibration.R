simulate_trials <- function(cfg, seed, scale, effect, slope_sd, rho) {
  set.seed(seed)
  n <- cfg$n_participants
  m <- cfg$n_trials
  stopifnot(m %% 4L == 0L, abs(rho) < 1)
  id <- rep(seq_len(n), each = m)
  trial <- rep(seq_len(m), n)
  # A randomized balanced cyclic sequence has all four ordered transitions.
  phase <- sample.int(4L, n, replace = TRUE)
  cong <- c(-1, -1, 1, 1)[1 + (trial + phase[id]) %% 4L]
  prev <- c(-1, -1, 1, 1)[1 + (trial + phase[id] - 1L) %% 4L]
  offsets <- cfg$calibration$study_offsets
  study <- 1 + (id - 1) %% length(offsets)
  uniform <- function(size, sd) runif(size, -sqrt(3) * sd, sqrt(3) * sd)
  intercept <- uniform(n, 30)
  current <- uniform(n, 12)
  prior <- uniform(n, 10)
  slope <- uniform(n, slope_sd)
  noise <- matrix(uniform(n * m, 65), nrow = n)
  for (j in 2:m) noise[, j] <- rho * noise[, j - 1L] + sqrt(1 - rho^2) * noise[, j]
  y <- offsets[study] + intercept[id] + 20 * (trial / m - .5) +
    (-40 + current[id]) * cong / 2 + (5 + prior[id]) * prev / 2 +
    (effect + slope[id]) * cong * prev / 4 + as.vector(t(noise))
  rt <- if (scale == "log") exp(log(500) + y / 500) else 500 + y
  stopifnot(all(rt > 0))
  tibble(study = paste0("study", study), participant_id = paste0("p", id), source_row = seq_along(id),
         trial_index = trial, block_index = 1L, cong = cong, prev_cong = prev, rt = rt)
}

calibration_design <- function(cfg) {
  grid <- cfg$calibration
  reps <- cfg$replicates %||% grid$replicates
  stopifnot("rmanova" %in% names(cfg$models), length(reps) == 1L, is.finite(reps),
            reps >= 1L, reps == floor(reps), length(grid$study_offsets) > 0L,
            all(is.finite(c(grid$effects, grid$slope_sd, grid$study_offsets, grid$serial_correlation))),
            all(grid$scales %in% c("raw", "log")), 0 %in% grid$effects,
            all(grid$slope_sd >= 0), all(abs(grid$serial_correlation) < 1),
            identical(cfg$sample_sizes, 1), "present" %in% cfg$effect_conditions,
            "none" %in% cfg$outlier_methods, cfg$n_trials %% 4L == 0L)
  n <- prod(lengths(grid[c("scales", "effects", "slope_sd", "serial_correlation")])) * reps
  if (n < 1 || n > .Machine$integer.max - cfg$random_seed) stop("Invalid simulation count or seed overflow")
  plan <- tidyr::expand_grid(scale = grid$scales, effect = grid$effects, slope_sd = grid$slope_sd,
                             rho = grid$serial_correlation, replicate = seq_len(reps)) |>
    mutate(simulation_id = row_number(), seed = cfg$random_seed + simulation_id,
           truth = ifelse(scale == "raw", effect, effect / 500),
           transformation = ifelse(scale == "raw", "no_log_rt", "log_rt"))
  stopifnot(nrow(plan) > 0L, all(plan$transformation %in% cfg$transformations),
            !anyDuplicated(plan$seed), !anyNA(plan$seed),
            !anyDuplicated(plan[c("scale", "effect", "slope_sd", "rho", "replicate")]))
  plan
}

calibration_replicate <- function(state, scenario, branches) {
  cfg <- state$config
  x <- with(scenario, simulate_trials(cfg, seed, scale, effect, slope_sd, rho))
  specs <- branches[branches$transformation == scenario$transformation, ]
  direct <- all(specs$effect_condition == "present" & specs$outlier == "none")
  if (!direct) {
    work <- tempfile("calibration-")
    dir.create(work)
    on.exit(unlink(work, recursive = TRUE))
    state$paths$processed <- state$paths$input <- work
    state$config$transformations <- scenario$transformation
    state$config$null_scale <- scenario$scale
    state$config$random_seed <- scenario$seed
    state$config$n_workers <- 1L
    x <- assign_trial_bins(x)
    input <- csv_table(x, work, "trials")
    process_inputs(state, specs, input)
  } else if (scenario$scale == "log") x$rt <- log(x$rt)
  bind_rows(lapply(split(specs, specs$data_id), function(group) {
    y <- if (direct) x else arrow::read_parquet(file.path(work, paste0("processed__", group$data_id[1], ".parquet")))
    rows <- fit_data_group(y, group, cfg)
    rows$observed_contrast <- if (nrow(y)) mean(participant_contrasts(y), na.rm = TRUE) else NA_real_
    bind_cols(select(scenario, -transformation), rows)
  }))
}

run_calibration <- function(state, branches, preverified = FALSE) {
  cfg <- state$config
  plan <- readRDS(file.path(state$paths$run, "plan.rds"))
  size <- checkpoint_width(nrow(plan))
  groups <- split(seq_len(nrow(plan)), ceiling(seq_len(nrow(plan)) / size))
  work <- function(idx) {
    path <- chunk_file(state, min(idx))
    receipt <- paste0(path, ".complete")
    complete <- if (preverified) file.exists(receipt) else verified(path, receipt)
    if (!complete) {
      rows <- bind_rows(lapply(idx, function(i) calibration_replicate(state, plan[i, ], branches)))
      expected <- unlist(lapply(idx, function(i)
        paste(i, branches$branch_id[branches$transformation == plan$transformation[i]])))
      actual <- paste(rows$simulation_id, rows$branch_id)
      stopifnot(!anyDuplicated(actual), setequal(expected, actual))
      write_results_parquet_atomic(rows, path)
      write_record(path, paste0(path, ".complete"))
    }
    path
  }
  jobs <- worker_batches(seq_along(groups), cfg$model_chunk_size, size,
                         nrow(branches) / length(cfg$transformations), cfg$n_workers)
  files <- unname(unlist(parallel_jobs(jobs, function(job) vapply(groups[job], work, ""), cfg$n_workers)))
  stopifnot(setequal(files, list.files(state$paths$models, "[.]parquet$", full.names = TRUE)))
  files
}

mcse <- function(x) if (length(x) > 1L) sd(x) / sqrt(length(x)) else NA_real_
average <- function(x) if (length(x)) mean(x) else NA_real_

# Pointwise 95% Wilson intervals describe Monte Carlo uncertainty in
# rejection and coverage. They are separate from the fitted effect intervals.
wilson_limits <- function(successes, n) {
  stopifnot(all(is.na(successes) | (successes >= 0 & successes <= n)))
  z <- qnorm(.975)
  denom <- ifelse(n > 0, n, NA_real_)
  p <- successes / denom
  center <- (successes + z^2 / 2) / (denom + z^2)
  half <- z * sqrt(successes * (1 - p) + z^2 / 4) / (denom + z^2)
  tibble(lower = pmax(0, center - half), upper = pmin(1, center + half))
}

analyze_calibration <- function(state, simulations) {
  dir <- state$paths$analysis
  plan <- readRDS(file.path(state$paths$run, "plan.rds"))
  x <- bind_rows(lapply(simulations, arrow::read_parquet)) |>
    apply_alpha(state$config$alpha) |>
    mutate(usable = outcome %in% c("significant", "nonsignificant"),
           detected = outcome == "significant",
           reference = effect_condition == "present" & outlier == "none",
           covered = ifelse(usable & reference, effect_ci_lower <= truth & effect_ci_upper >= truth, NA))
  at <- match(x$simulation_id, plan$simulation_id)
  expected <- length(state$config$models) * length(state$config$outlier_methods) *
    (1L + ("null_interaction" %in% state$config$effect_conditions) * length(state$config$strip_methods))
  stopifnot(any(x$usable), !anyNA(at), all(tabulate(at, nbins = nrow(plan)) == expected),
            !anyDuplicated(x[c("simulation_id", "branch_id")]))
  for (field in names(plan)) stopifnot(all(x[[field]] == plan[[field]][at]))
  baseline <- x |> filter(reference, model == "rmanova") |>
    select(simulation_id, baseline = detected, baseline_usable = usable)
  stopifnot(nrow(baseline) == nrow(plan))
  x <- left_join(x, baseline, by = "simulation_id", relationship = "many-to-one")
  rates <- x |> group_by(scale, truth, slope_sd, rho, model, outlier, strip_method, reference) |>
    summarise(planned = n(), n_usable = sum(usable), failed = planned - n_usable,
              n_detected = sum(detected), usable_fraction = mean(usable), rejection_planned = mean(detected),
              mcse_planned = mcse(detected), rejection_usable = average(detected[usable]),
              mcse_usable = mcse(detected[usable]),
              paired_difference = average(as.numeric(detected) - baseline),
              paired_usable = sum(usable & baseline_usable),
              paired_difference_usable = average((as.numeric(detected) - baseline)[usable & baseline_usable]),
              mcse_difference = mcse(as.numeric(detected) - baseline),
              observed_mean = average(observed_contrast[is.finite(observed_contrast)]),
              bias = if (first(reference)) average(main_estimate[usable] - truth[usable]) else NA_real_,
              mcse_bias = if (first(reference)) mcse(main_estimate[usable]) else NA_real_,
              rmse = if (first(reference) && any(usable))
                sqrt(mean((main_estimate[usable] - truth[usable])^2)) else NA_real_,
              n_covered = if (first(reference)) sum(covered[usable]) else NA_integer_,
              coverage = if (first(reference)) average(covered[usable]) else NA_real_,
              mcse_coverage = if (first(reference)) mcse(covered[usable]) else NA_real_,
              .groups = "drop") |>
    mutate(rate = case_when(!reference ~ "diagnostic_detection", truth == 0 ~ "type_I_error", TRUE ~ "power"))
  rejection <- wilson_limits(rates$n_detected, rates$planned)
  coverage_ci <- wilson_limits(rates$n_covered, rates$n_usable)
  rates <- mutate(rates, rejection_lower = rejection$lower, rejection_upper = rejection$upper,
                  coverage_lower = coverage_ci$lower, coverage_upper = coverage_ci$upper)
  c(csv_table(plan, dir, "simulation_plan"), csv_table(x, dir, "replicates"),
    csv_table(rates, dir, "calibration"))
}
