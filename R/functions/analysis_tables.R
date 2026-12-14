outcome_levels <- c("significant", "nonsignificant", "singular", "nonconvergence",
                    "extraction_failure", "preprocessing_failure", "other_error")

detection_summary <- function(x) {
  stopifnot(all(x$outcome %in% outcome_levels))
  x |> group_by(model, transformation, effect_condition, strip_method, sample_size, outlier) |>
    summarise(planned = n(), significant = sum(outcome == "significant"),
              nonsignificant = sum(outcome == "nonsignificant"), singular = sum(outcome == "singular"),
              nonconvergence = sum(outcome == "nonconvergence"),
              extraction_failure = sum(outcome == "extraction_failure"),
              preprocessing_failure = sum(outcome == "preprocessing_failure"),
              other_error = sum(outcome == "other_error"),
              usable = significant + nonsignificant, usable_fraction = usable / planned,
              detection_per_planned = significant / planned,
              detection_per_usable = ifelse(usable > 0, significant / usable, NA_real_),
              .groups = "drop")
}

study_people <- function(path) {
  x <- data.table::fread(path, select = c("study", "participant_id", "cong", "prev_cong", "rt"),
                         data.table = FALSE, colClasses = c(participant_id = "character"))
  stopifnot(nrow(distinct(x, study, participant_id)) == n_distinct(x$participant_id))
  people <- x |> distinct(study, participant_id)
  people$contrast <- unname(participant_contrasts(x)[people$participant_id])
  stopifnot(all(is.finite(people$contrast)))
  people
}

study_results <- function(people, alpha) {
  interval <- function(d, label, type) {
    n <- length(d)
    half <- if (n > 1) qt(1 - alpha / 2, n - 1) * sd(d) / sqrt(n) else NA_real_
    tibble(type, study = label, n, estimate = mean(d), sd = sd(d), lower = mean(d) - half,
           upper = mean(d) + half, negative_fraction = mean(d < 0))
  }
  groups <- split(people$contrast, people$study)
  studies <- purrr::imap_dfr(groups, function(d, s) interval(d, s, "study"))
  summary <- bind_rows(studies, interval(people$contrast, "Pooled", "participant_weighted"))
  if (length(groups) > 1L) {
    omissions <- purrr::map_dfr(names(groups), function(s)
      interval(people$contrast[people$study != s], s, "omitted"))
    summary <- bind_rows(summary, omissions, interval(studies$estimate, "All studies", "equal_study"))
  }
  list(people = people, estimates = summary)
}

csv_table <- function(x, dir, name) {
  path <- file.path(dir, paste0(name, ".csv"))
  readr::write_csv(x, path, num_threads = 1L)
  path
}


# Only the confidence limits depend on alpha. Keep the participant contrasts
# and any fractional-only parent check upstream of the decision threshold.
study_inputs <- function(state, input, cohort, diagnostics) {
  cfg <- state$config
  people <- study_people(file.path(dirname(input), "trials.csv"))
  full <- if (!is.null(cohort) && !is.null(cfg$pilot_per_study))
    study_people(file.path(dirname(cohort), "all_indexed.csv"))
  target <- if (cfg$null_scale == "log") "log_rt" else "no_log_rt"
  in_grid <- 1 %in% cfg$sample_sizes && "none" %in% cfg$outlier_methods &&
    target %in% cfg$transformations && "present" %in% cfg$effect_conditions
  extra <- if (!in_grid && "null_interaction" %in% cfg$effect_conditions)
    parent_diagnostics(state, readRDS(sub("[.]complete$", "", diagnostics)))
  list(people = people, cohort = full, extra_parent = extra,
       variation = study_variation(state, people, diagnostics))
}

analyze_empirical <- function(state, branches, chunks, diagnostics, descriptives) {
  paths <- state$paths
  dir <- paths$analysis
  results <- bind_rows(lapply(chunks, arrow::read_parquet)) |> arrange(branch_idx) |> apply_alpha(state$config$alpha)
  stopifnot(identical(results$branch_id, branches$branch_id), !anyDuplicated(results$branch_id))
  for (field in intersect(names(branches), names(results))) stopifnot(all(results[[field]] == branches[[field]]))
  if (all(results$outcome %in% c("other_error", "extraction_failure", "preprocessing_failure"))) stop("Every fit failed")
  d <- readRDS(diagnostics)
  membership <- readr::read_csv(file.path(paths$processed, "membership.csv"), show_col_types = FALSE)
  stopifnot(setequal(d$data_id, membership$data_id), !anyDuplicated(membership$data_id))
  d <- left_join(d, membership, by = "data_id", relationship = "one-to-one")
  at <- match(results$data_id, d$data_id)
  stopifnot(!anyNA(at), all(results$n_input == d$n_after[at]),
            all(d$n_before >= d$n_after), all(d$n_complete <= d$n_retained), all(d$n_retained <= d$n_sampled))
  parents <- descriptives$extra_parent %||% parent_diagnostics(state, d)
  rates <- detection_summary(results)
  alpha <- state$config$alpha
  study <- study_results(descriptives$people, alpha)
  tables <- c(csv_table(results, dir, "model_results"), csv_table(rates, dir, "detection_rates"),
              csv_table(d, dir, "diagnostics"), csv_table(study$estimates, dir, "study_estimates"),
              csv_table(study$people, dir, "participant_contrasts"),
              csv_table(summarise_cse_definition_comparison(d), dir, "cse_definitions"))
  if (!is.null(parents)) tables <- c(tables, csv_table(parents, dir, "parent_diagnostics"))
  if (!is.null(descriptives$variation))
    tables <- c(tables, csv_table(descriptives$variation, dir, "study_variation"))
  attrition <- d |> select(data_id, n_before, n_after, n_sampled, n_retained, n_complete) |>
    mutate(trials_removed = n_before - n_after, incomplete = n_sampled - n_complete)
  tables <- c(tables, csv_table(attrition, dir, "attrition"))
  if (!is.null(descriptives$cohort)) {
    cohort <- study_results(descriptives$cohort, alpha)
    tables <- c(tables, csv_table(cohort$estimates, dir, "full_cohort_estimates"))
  }
  comparisons <- compare_models(results)
  if (nrow(comparisons)) tables <- c(tables, csv_table(comparisons, dir, "paired_models"))
  changes <- compare_generators(d)
  if (nrow(changes)) tables <- c(tables, csv_table(changes, dir, "generator_changes"))
  c(csv_table(select(results, branch_id, chunk_id), dir, "chunks"), tables,
    csv_table(summarize_effects(results), dir, "effect_estimates"),
    csv_table(summarize_health(results), dir, "fit_health"),
    csv_table(summarize_residuals(d), dir, "residual_summary"))
}

# Empirical draws overlap. Describe their distribution without treating
# the rows as independent trials or pooling RT scales.
draw_quantile <- function(x, probability) {
  values <- x[is.finite(x)]
  if (!length(values)) return(NA_real_)
  as.numeric(quantile(values, probability, names = FALSE))
}

usable_fit <- function(x) x %in% c("significant", "nonsignificant")

summarize_effects <- function(x) {
  x |> mutate(ok = usable_fit(outcome)) |>
    group_by(model, transformation, effect_condition, strip_method, sample_size, outlier) |>
    summarise(planned = n(), usable = sum(ok),
              median_estimate = draw_quantile(main_estimate[ok], .5),
              p10 = draw_quantile(main_estimate[ok], .1),
              p90 = draw_quantile(main_estimate[ok], .9),
              median_se = draw_quantile(main_std_error[ok], .5),
              negative_fraction = if (any(ok)) mean(main_estimate[ok] < 0) else NA_real_,
              .groups = "drop")
}

summarize_health <- function(x) {
  x |> group_by(model, transformation) |>
    summarise(planned = n(), usable = sum(usable_fit(outcome)), singular = sum(outcome == "singular"),
              nonconvergence = sum(outcome == "nonconvergence"),
              errors = planned - usable - singular - nonconvergence,
              optimizer_limits = sum(optimizer_limit), boundary_limits = sum(boundary_at_limit),
              optimizer_retries = sum(optimizer_retried),
              followups_skipped = sum(comparator_status %in% c("skipped_singular", "skipped_limit")),
              comparator_usable = sum(comparator_status == "usable"),
              comparator_error = sum(comparator_status == "error"),
              fallback_available = sum(is.finite(fallback_p_value)),
              .groups = "drop")
}

# The paired denominator requires both primary fits to be usable on the
# same processed dataset. A failed fit never counts as a negative decision.
compare_models <- function(x) {
  if (!"rmanova" %in% x$model || all(x$model == "rmanova")) return(tibble())
  baseline <- x |> filter(model == "rmanova") |>
    select(data_id, paired_outcome = outcome, paired_estimate = main_estimate)
  other <- x |> filter(model != "rmanova") |>
    select(data_id, model, transformation, effect_condition, strip_method, sample_size,
           outlier, outcome, main_estimate)
  stopifnot(!anyDuplicated(baseline$data_id), !anyDuplicated(other[c("data_id", "model")]),
            setequal(other$data_id, baseline$data_id))
  other |> left_join(baseline, by = "data_id", relationship = "many-to-one") |>
    mutate(ok = usable_fit(outcome) & usable_fit(paired_outcome),
           a = outcome == "significant", b = paired_outcome == "significant") |>
    group_by(model, transformation, effect_condition, strip_method, sample_size, outlier) |>
    summarise(reference_model = "rmanova", planned_pairs = n(), usable_pairs = sum(ok),
              unusable_pairs = sum(!ok), both_significant = sum(ok & a & b),
              model_only = sum(ok & a & !b), reference_only = sum(ok & !a & b),
              neither_significant = sum(ok & !a & !b),
              detection_difference = if (any(ok)) (model_only - reference_only) / usable_pairs else NA_real_,
              mean_estimate_difference = if (any(ok)) mean((main_estimate - paired_estimate)[ok]) else NA_real_,
              sign_agreement = if (any(ok)) mean(sign(main_estimate[ok]) == sign(paired_estimate[ok])) else NA_real_,
              .groups = "drop")
}

compare_generators <- function(d) {
  if (!all(c("present", "null_interaction") %in% d$effect_condition)) return(tibble())
  keys <- c("sample_size", "subsample_id", "transformation", "outlier")
  observed <- d |> filter(effect_condition == "present") |>
    select(all_of(keys), observed_id = data_id, observed_mean = mean_cse,
           observed_sd = participant_cse_sd, observed_complete = n_complete,
           observed_roster = id_hash, observed_rows = row_hash)
  matched <- d |> filter(effect_condition == "null_interaction") |>
    left_join(observed, by = keys, relationship = "many-to-one")
  stopifnot(!anyNA(matched$observed_id), all(matched$observed_roster == matched$id_hash),
            all(matched$observed_rows == matched$row_hash))
  matched |> transmute(data_id, observed_id, across(all_of(keys)), strip_method,
                       observed_mean, mean_cse, mean_change = mean_cse - observed_mean,
                       observed_sd, participant_cse_sd,
                       sd_ratio = ifelse(is.finite(observed_sd) & observed_sd > 0,
                                         participant_cse_sd / observed_sd, NA_real_),
                       observed_complete, n_complete, complete_change = n_complete - observed_complete,
                       preservation_pass, nullification_verdict)
}

summarize_residuals <- function(d) {
  d |> group_by(transformation, effect_condition, strip_method, sample_size, outlier) |>
    summarise(draws = n(), finite_draws = sum(is.finite(mean_cse)),
              median_mean = draw_quantile(mean_cse, .5),
              p10 = draw_quantile(mean_cse, .1), p90 = draw_quantile(mean_cse, .9),
              median_participant_sd = draw_quantile(participant_cse_sd, .5), .groups = "drop")
}
