#!/usr/bin/env Rscript
# Independent checks on the rebuilt cohort. Only aggregate outputs leave the private run.
suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
run <- args[1]
state <- readRDS(file.path(run, "state.rds"))
stopifnot(state$config$mode == "pilot", !state$config$exclude_disagreements)
cohort <- if (is.null(state$paths$cohort)) state$paths$input else state$paths$cohort
read_input <- function(file, ...) fread(file.path(cohort, paste0(file, ".csv")), ...)
x <- read_input("all_indexed_unfiltered", select = c("study", "participant_id", "block_index", "source_row",
   "correct", "prev_correct", "prev_disagreement", "is_practice", "rt", "is_first_trial_block", "cong", "prev_cong"))
stopifnot(!anyDuplicated(x$source_row), nrow(x) == 952441L)
# Verify block starts and lag resets directly before dropping errors and first trials.
x[, first := seq_len(.N) == 1L, by = .(study, participant_id, block_index)]
stopifnot(all(x$first == x$is_first_trial_block), all(is.na(x[first == TRUE, prev_correct])))
reconstructed <- x[!study %in% c("primeprobe", "flanker")]
stopifnot(all(reconstructed[first == TRUE, is.na(prev_cong)]))
observed <- x[is_practice == FALSE & !is.na(correct)]
block <- observed[, .(accuracy = mean(correct)), by = .(participant_id, block_index)]
eligible_ids <- block[, .(minimum = min(accuracy)), by = participant_id][minimum >= .70, participant_id]
pre <- x[participant_id %in% eligible_ids & is_practice == FALSE & first == FALSE &
           correct == TRUE & prev_correct == TRUE & is.finite(rt) & rt > 0 & !is.na(cong) & !is.na(prev_cong)]
estimate <- function(d, analysis) {
  cells <- d[, .(count = .N, m = mean(rt)), by = .(study, participant_id, cong, prev_cong)]
  people <- cells[, .(keep = .N == 4L && min(count) / max(count) >= .5,
                      D = sum(cong * prev_cong * m), trials = sum(count)), by = .(study, participant_id)][keep == TRUE]
  if (analysis == "primary") {
    rows <- read_input("all_indexed", select = "source_row")$source_row
    stopifnot(identical(d[participant_id %in% people$participant_id, source_row], rows))
  }
  people <- rbind(people, copy(people)[, study := "Pooled"])
  people[, .(analysis, participants = .N, trials = sum(trials), estimate_ms = mean(D),
             lower = mean(D) - qt(.975, .N - 1) * sd(D) / sqrt(.N),
             upper = mean(D) + qt(.975, .N - 1) * sd(D) / sqrt(.N)), by = study]
}
summary <- rbind(estimate(pre, "primary"),
                 estimate(pre[!prev_disagreement %in% TRUE], "exclude_disagreements"))
setorder(summary, analysis, study)
stopifnot(summary[analysis == "primary" & study == "Pooled", participants] == 1694L)
reference <- file.path(run, "report/full_cohort_estimates.csv")
if (file.exists(reference)) {
  reported <- fread(reference)[type %in% c("study", "participant_weighted")]
  primary <- summary[analysis == "primary"]
  stopifnot(all(abs(primary$estimate_ms - reported$estimate[match(primary$study, reported$study)]) < 1e-8))
}
print(summary)
fwrite(summary, "review/tables/rebuilt_cohort.csv")

# Render the complete cohort separately from the bounded model-fitting pilot.
suppressPackageStartupMessages(library(ggplot2))
chart <- copy(summary[analysis == "primary"])
chart[, label := factor(study, levels = c("Pooled", "zeng", "zhang", "yang", "flanker", "primeprobe"),
                         labels = c("Pooled", "Zeng", "Zhang", "Yang", "Flanker", "Prime-probe"))]
figure <- ggplot(chart, aes(estimate_ms, label, colour = study == "Pooled")) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#828999") +
  geom_errorbar(aes(xmin = lower, xmax = upper), width = .12, linewidth = .75) +
  geom_point(size = 3.2) +
  geom_text(aes(x = 2, label = sprintf("%5.2f ms     n = %s", estimate_ms, participants)),
            hjust = 0, size = 3.7) +
  scale_color_manual(values = c("FALSE" = "#18586D", "TRUE" = "#AB422B"), guide = "none") +
  scale_x_continuous(limits = c(-30, 17), breaks = seq(-30, 0, 5)) +
  labs(title = "The interaction is negative in all five studies",
       subtitle = "724,640 eligible trials from 1,694 participants",
       x = "Mean participant difference of differences (ms)", y = NULL,
       caption = "Intervals are 95% t intervals across participants. The pooled result conditions on these studies.") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold", size = 16), plot.title.position = "plot",
        plot.caption.position = "plot", plot.caption = element_text(hjust = 0),
        plot.margin = margin(18, 18, 18, 18))
ggsave("review/rebuilt_cohort.pdf", figure, width = 9, height = 4.8)
