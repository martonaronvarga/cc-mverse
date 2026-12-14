# Differences in spread can reflect which participants survived trimming.
# Match complete cases first, then compare their contrasts within each study.
paired_variation <- function(study, observed, generated) {
  stopifnot(length(study) == length(observed), length(observed) == length(generated), !anyNA(study))
  summarize_group <- function(i, scope, label) {
    keep <- i[is.finite(observed[i]) & is.finite(generated[i])]
    x <- observed[keep]
    y <- generated[keep]
    sx <- sd(x)
    sy <- sd(y)
    tibble(scope, study = label, participants = length(i), paired_complete = length(x),
           observed_mean = if (length(x)) mean(x) else NA_real_,
           generated_mean = if (length(y)) mean(y) else NA_real_,
           observed_sd = sx, generated_sd = sy,
           sd_ratio = if (isTRUE(sx > 0)) sy / sx else NA_real_,
           rank_correlation = if (isTRUE(sx > 0 & sy > 0)) cor(x, y, method = "spearman") else NA_real_)
  }
  rows <- seq_along(study)
  groups <- split(rows, study)
  bind_rows(summarize_group(rows, "pooled", "Pooled"),
            purrr::imap_dfr(groups, function(idx, name) summarize_group(idx, "study", name)))
}

# Only inspect the whole selected population. Never count the same person
# multiple times by combining overlapping subsamples.
study_variation <- function(state, people, diagnostics) {
  cfg <- state$config
  if (!1 %in% cfg$sample_sizes || !all(c("present", "null_interaction") %in% cfg$effect_conditions))
    return(NULL)
  d <- readRDS(sub("[.]complete$", "", diagnostics)) |> filter(sample_size == 1)
  stopifnot(!anyDuplicated(people$participant_id), all(d$subsample_id == 1))
  contrasts <- function(row) {
    path <- file.path(state$paths$processed, paste0("processed__", row$data_id, ".parquet"))
    y <- arrow::read_parquet(path, col_select = c(participant_id, cong, prev_cong, rt))
    if (!nrow(y)) return(rep(NA_real_, nrow(people)))
    values <- participant_contrasts(y)
    stopifnot(all(names(values) %in% people$participant_id))
    aligned <- unname(values[people$participant_id])
    stopifnot(sum(is.finite(aligned)) == row$n_complete)
    if (row$n_complete) stopifnot(abs(mean(aligned, na.rm = TRUE) - row$mean_cse) < 1e-7)
    aligned
  }
  by_condition <- split(d, list(d$transformation, d$outlier), drop = TRUE)
  bind_rows(lapply(by_condition, function(cell) {
    ref <- filter(cell, effect_condition == "present")
    stopifnot(nrow(ref) == 1L)
    observed <- contrasts(ref)
    generated <- filter(cell, effect_condition == "null_interaction")
    bind_rows(lapply(seq_len(nrow(generated)), function(i) {
      row <- generated[i, ]
      paired_variation(people$study, observed, contrasts(row)) |>
        mutate(data_id = row$data_id, observed_id = ref$data_id, transformation = row$transformation,
               outlier = row$outlier, strip_method = row$strip_method, .before = 1)
    }))
  }))
}
