#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
suppressPackageStartupMessages(library(dplyr))
source("functions/design_integrity.R")
source("functions/data_construction.R")
source("functions/nullification_diagnostics.R")
tmp <- tempfile("histories-")
dir.create(tmp)
zeng <- data.frame(participant_id = "p", trial_index = c(2, 1, 3, 4), condition = "positive",
                   first_trial = c(FALSE, TRUE, TRUE, FALSE), correct = c(TRUE, TRUE, FALSE, TRUE),
                   congruency = c("incongruent", "congruent", "incongruent", "congruent"), rt = 500)
write.csv(zeng, file.path(tmp, raw_sources["zeng"]), row.names = FALSE)
indexed <- read_study("zeng", tmp)
stopifnot(identical(indexed$block_index, c(1L, 1L, 2L, 2L)), identical(indexed$source_row_within_study, c(2L, 1L, 3L, 4L)),
          is.na(indexed$prev_correct[3]), !indexed$prev_correct[4], is.na(indexed$prev_cong[3]),
          indexed$prev_cong[4] == -1)
x <- data.frame(participant_id = c("a", "a", "b", "b"), is_congruent = c(1, 0, 0, 1),
                prev_congruent = c(1, 0, 1, 0), correct = 1, rt = 350)
write.csv(x, file.path(tmp, raw_sources["primeprobe"]), row.names = FALSE)
indexed <- read_study("primeprobe", tmp)
stopifnot(indexed$prev_disagreement[2], indexed$prev_cong[2] == -1, indexed$reconstructed_prev[2] == 1,
          is.na(indexed$prev_correct[3]), !indexed$prev_disagreement[4])
yang <- data.frame(subj_code = "y", trial_index = c(1,6,11,30), task = "probe",
                   name = c("practice", "a", "b", "b"), correct = TRUE,
                   congruency = "congruent", rt = 500)
write.csv(yang, file.path(tmp, raw_sources["yang"]), row.names = FALSE)
indexed <- read_study("yang", tmp)
stopifnot(identical(indexed$block_index, c(1L, 2L, 2L, 3L)), is.na(indexed$prev_cong[4]))
bins <- assign_trial_bins(data.frame(participant_id = rep(c("a", "b"), each = 8L),
                                     trial_index = c(1:8, 201:208)))
stopifnot(all(bins$trial_bin == rep(rep(1:4, each = 2L), 2)))
cat("PASS source rows, block starts, practice transitions and relative trial bins\n")
