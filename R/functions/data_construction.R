# The source row is assigned before selecting response events or sorting.
raw_sources <- c(zeng = "zeng_replication_data.csv", zhang = "zhang_replication_data.csv",
                 yang = "yang_replication_data.csv", primeprobe = "bognar_primeprobe_data.csv",
                 flanker = "bognar_flanker_data.csv")

read_study <- function(study, raw_dir, output_dir = NULL) {
  columns <- c("participant_id", "subj_code", "rt", "trial_index", "correct",
               "first_trial", "task", "block", "name", "congruency", "condition",
               "is_congruent", "prev_congruent", "flagged")
  file <- file.path(raw_dir, raw_sources[[study]])
  # Specify only selected fields. Free-text stimuli span physical CSV lines.
  fields <- intersect(columns, names(read.csv(file, nrows = 0)))
  types <- do.call(readr::cols_only, setNames(as.list(rep("c", length(fields))), fields))
  # Validate the parser's entire problem table before accepting any record.
  x <- suppressWarnings(readr::read_csv(file, na = c("null", "NA", ""), col_types = types,
                                        num_threads = 1, progress = FALSE))
  issues <- readr::problems(x)
  x$source_row_within_study <- seq_len(nrow(x))
  if (nrow(issues)) {
    # Some Yang exports stop after the nine setup fields. They have no task
    # or probe measurements. readr numbers CSV records including the header.
    short <- issues$row - 1L
    if (study != "yang" || !all(issues$expected == "17 columns" & issues$actual == "9 columns") ||
        any(short < 1L | short > nrow(x)) || !all(is.na(x$task[short]))) {
      stop("Malformed ", study, " data at CSV record ", issues$row[1])
    }
    message("Excluding ", nrow(issues), " short Yang records without task fields")
    if (!is.null(output_dir)) {
      readr::write_csv(select(issues, row, expected, actual), file.path(output_dir, "yang_short_records.csv"))
    }
    x <- x[-short, ]
  }
  message("Indexing ", study, " from ", nrow(x), " records")
  if (study == "yang") x <- filter(x, !(trial_index %in% "trial_index" & task %in% "task"))
  if (study == "yang") x$participant_id <- x$subj_code
  stopifnot(!anyNA(x$participant_id))
  x$participant_id <- paste0(x$participant_id, "_", study)
  if (study %in% c("primeprobe", "flanker")) {
    stopifnot(all(na.omit(x$is_congruent) %in% 0:1), all(na.omit(x$prev_congruent) %in% 0:1))
    x <- x |> group_by(participant_id) |>
      mutate(trial_index = row_number(), block_index = 1L,
             cong = 2 * as.integer(is_congruent) - 1,
             supplied_prev = 2 * as.integer(prev_congruent) - 1) |> ungroup()
  } else {
    x <- x |> mutate(trial_index = as.integer(trial_index)) |>
      arrange(participant_id, trial_index, source_row_within_study) |> group_by(participant_id)
    if (study == "yang") {
      # Probe events are five source records apart within uninterrupted blocks.
      x <- x |> filter(task == "probe") |>
        mutate(block_index = cumsum(row_number() == 1L | trial_index - lag(trial_index) != 5L |
                                      (name %in% "practice") != lag(name %in% "practice")), is_practice = name %in% "practice")
    } else if (study == "zhang") {
      x <- x |> mutate(block_index = 1L + cumsum(task %in% c("pause", "pause_practice"))) |>
        filter(task == "response") |> mutate(is_practice = block %in% "practice")
    } else {
      x <- x |> mutate(block_index = cumsum(row_number() == 1L | coerce_logicalish(first_trial)))
    }
    x <- x |> ungroup() |> mutate(
      cong = case_when(congruency %in% c("congruent", "no_conflict") ~ 1,
                       congruency %in% c("incongruent", "low_conflict", "high_conflict") ~ -1),
      supplied_prev = NA_real_)
    stopifnot(!anyNA(x$cong))
  }
  if (!"is_practice" %in% names(x)) x$is_practice <- FALSE
  if (!"flagged" %in% names(x)) x$flagged <- NA_character_
  stopifnot(!anyNA(x$block_index), !anyNA(x$trial_index))
  x |> group_by(participant_id, block_index) |>
    transmute(study = .env$study, source_row_within_study, trial_index, rt = as.numeric(rt),
              correct = coerce_logicalish(correct), prev_correct = lag(correct),
              cong, supplied_prev, reconstructed_prev = lag(cong),
              prev_cong = if (.env$study %in% c("primeprobe", "flanker")) supplied_prev else reconstructed_prev,
              prev_disagreement = supplied_prev != reconstructed_prev,
              is_first_trial_block = row_number() == 1L, is_practice, flagged,
              across(any_of(c("congruency", "condition", "name", "block", "first_trial")))) |>
    ungroup()
}

construct_trials <- function(raw_dir, output_dir, exclude_disagreements = FALSE) {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  all_indexed_unfiltered <- bind_rows(lapply(names(raw_sources), read_study, raw_dir = raw_dir, output_dir = output_dir)) |>
    mutate(source_row = row_number(), correct_bool = correct, prev_correct_bool = prev_correct,
           is_practice_bool = is_practice, is_first_trial = is_first_trial_block)
  accuracy_min_overall <- 0.70
  accuracy_min_block <- 0.70
  condition_cell_min_ratio_threshold <- 0.50
  accuracy_base <- all_indexed_unfiltered %>%
    filter(!is_practice_bool, !is.na(correct_bool))

  participant_accuracy <- accuracy_base %>%
    group_by(study, participant_id) %>%
    summarise(
      overall_accuracy = mean(correct_bool),
      n_accuracy_trials = n(),
      .groups = "drop"
    )

  block_accuracy <- accuracy_base %>%
    group_by(study, participant_id, block_index) %>%
    summarise(
      block_accuracy = mean(correct_bool),
      n_block_accuracy_trials = n(),
      .groups = "drop"
    )

  block_instability <- block_accuracy %>%
    group_by(study, participant_id) %>%
    summarise(
      min_block_accuracy = min(block_accuracy, na.rm = TRUE),
      any_block_below_accuracy_threshold = any(block_accuracy < accuracy_min_block, na.rm = TRUE),
      .groups = "drop"
    )

  participant_filters_pre_cell <- all_indexed_unfiltered %>%
    distinct(study, participant_id) %>%
    left_join(participant_accuracy, by = c("study", "participant_id")) %>%
    left_join(block_instability, by = c("study", "participant_id")) %>%
    mutate(
      exclude_low_overall_accuracy = coalesce(overall_accuracy < accuracy_min_overall, TRUE),
      exclude_unstable_block_accuracy = coalesce(any_block_below_accuracy_threshold, TRUE),
      exclude_pre_cell = exclude_low_overall_accuracy | exclude_unstable_block_accuracy,
      pre_cell_exclusion_reason = case_when(
        exclude_low_overall_accuracy & exclude_unstable_block_accuracy ~ "low_overall_accuracy;unstable_block_accuracy",
        exclude_low_overall_accuracy ~ "low_overall_accuracy",
        exclude_unstable_block_accuracy ~ "unstable_block_accuracy",
        TRUE ~ ""
      )
    )

  trial_filtered_pre_cell <- all_indexed_unfiltered %>%
    left_join(
      participant_filters_pre_cell %>% select(study, participant_id, exclude_pre_cell),
      by = c("study", "participant_id")
    ) %>%
    mutate(exclude_pre_cell = coalesce(exclude_pre_cell, TRUE)) %>%
    filter(
      !exclude_pre_cell,
      !is_practice_bool,
      correct_bool,
      prev_correct_bool,
      !is_first_trial_block,
      !exclude_disagreements | !coalesce(prev_disagreement, FALSE),
      is.finite(rt),
      rt > 0,
      !is.na(cong),
      !is.na(prev_cong)
    )

  condition_cell_grid <- tidyr::expand_grid(
    trial_filtered_pre_cell %>% distinct(study, participant_id),
    cong = c(-1, 1),
    prev_cong = c(-1, 1)
  )

  condition_cell_counts <- trial_filtered_pre_cell %>%
    count(study, participant_id, cong, prev_cong, name = "cell_n") %>%
    right_join(
      condition_cell_grid,
      by = c("study", "participant_id", "cong", "prev_cong")
    ) %>%
    mutate(cell_n = coalesce(cell_n, 0L))

  condition_cell_balance <- condition_cell_counts %>%
    group_by(study, participant_id) %>%
    summarise(
      min_condition_cell_n = min(cell_n),
      max_condition_cell_n = max(cell_n),
      condition_cell_min_ratio = if_else(max_condition_cell_n > 0, min_condition_cell_n / max_condition_cell_n, 0),
      has_complete_condition_matrix = min_condition_cell_n > 0,
      condition_cells_balanced = has_complete_condition_matrix & condition_cell_min_ratio >= condition_cell_min_ratio_threshold,
      .groups = "drop"
    )

  participant_filter_summary <- participant_filters_pre_cell %>%
    left_join(condition_cell_balance, by = c("study", "participant_id")) %>%
    mutate(
      exclude_imbalanced_condition_cells = !exclude_pre_cell & !coalesce(condition_cells_balanced, FALSE),
      excluded = exclude_pre_cell | exclude_imbalanced_condition_cells,
      exclusion_reason = case_when(
        pre_cell_exclusion_reason != "" & exclude_imbalanced_condition_cells ~ paste(pre_cell_exclusion_reason, "imbalanced_condition_cells", sep = ";"),
        pre_cell_exclusion_reason != "" ~ pre_cell_exclusion_reason,
        exclude_imbalanced_condition_cells ~ "imbalanced_condition_cells",
        TRUE ~ ""
      )
    )

  all_indexed <- trial_filtered_pre_cell %>%
    left_join(
      participant_filter_summary %>% select(study, participant_id, exclude_imbalanced_condition_cells),
      by = c("study", "participant_id")
    ) %>%
    filter(!coalesce(exclude_imbalanced_condition_cells, TRUE)) %>%
    select(-exclude_pre_cell, -exclude_imbalanced_condition_cells)

  history_summary <- all_indexed_unfiltered |> group_by(study) |>
    summarise(block_starts = sum(is_first_trial_block), comparable = sum(!is.na(prev_disagreement)),
              disagreements = sum(prev_disagreement, na.rm = TRUE))
  trial_filter_summary <- purrr::imap_dfr(list(
    unfiltered_indexed = all_indexed_unfiltered,
    non_practice = filter(all_indexed_unfiltered, !is_practice_bool),
    trial_filtered_pre_cell = trial_filtered_pre_cell,
    final_cse_eligible = all_indexed
  ), function(x, stage) x |> group_by(study) |>
    summarise(filter_stage = stage, n_rows = n(), n_participants = n_distinct(participant_id)))
  stopifnot(n_distinct(all_indexed$study) == length(raw_sources))
  for (name in c("history_summary", "trial_filter_summary", "participant_filter_summary",
                 "block_accuracy", "condition_cell_counts", "all_indexed_unfiltered", "all_indexed")) {
    readr::write_csv(get(name), file.path(output_dir, paste0(name, ".csv")), num_threads = 1)
  }
  invisible(file.path(output_dir, "all_indexed.csv"))
}
