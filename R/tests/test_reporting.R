#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# Deliberately reverse the order in one model. Pairing is by processed data,
# and the significant fit paired with a singular reference must be excluded.
ref <- tibble(data_id = letters[1:4], sample_size = .5, outlier = "none", strip_method = "none",
              transformation = "no_log_rt", effect_condition = "present", model = "rmanova",
              main_estimate = c(-4, 2, 1, 7), main_std_error = 1,
              outcome = c("significant", "nonsignificant", "nonsignificant", "singular"))
other <- mutate(ref, model = "lmm_intercept", main_estimate = c(-3, -1, 0, 9),
                outcome = c("significant", "significant", "nonsignificant", "significant"))
broken <- mutate(ref, model = "lmm_full_slope", outcome = "nonconvergence")
x <- bind_rows(ref, other[4:1, ], broken)
pairs <- compare_models(x)
ok <- filter(pairs, model == "lmm_intercept")
bad <- filter(pairs, model == "lmm_full_slope")
stopifnot(ok$usable_pairs == 3, ok$unusable_pairs == 1, ok$model_only == 1,
          ok$neither_significant == 1, ok$both_significant == 1, ok$reference_only == 0,
          ok$mean_estimate_difference == -1, ok$sign_agreement == 1 / 3,
          ok$detection_difference == 1 / 3, bad$usable_pairs == 0,
          is.na(bad$sign_agreement), is.na(bad$detection_difference),
          !nrow(compare_models(ref)), fails(compare_models(bind_rows(x, ref[1, ]))))
effects <- summarize_effects(x)
stopifnot(is.na(effects$median_estimate[effects$model == "lmm_full_slope"]),
          effects$median_estimate[effects$model == "rmanova"] == 1)

# Average changes and SD ratios require the same pre-trimming draw.
d <- tibble(sample_size = .5, subsample_id = c(1, 2, 2, 1), outlier = "none",
            transformation = "no_log_rt", data_id = LETTERS[1:4],
            id_hash = c("x", "y", "y", "x"), row_hash = c("a", "b", "b", "a"),
            effect_condition = rep(c("present", "null_interaction"), each = 2L),
            strip_method = rep(c("none", "shuffle"), each = 2L), participant_cse_sd = c(0, 5, 2, 1),
            n_complete = c(10, 10, 9, 10), mean_cse = c(-1, -3, 1, 0),
            preservation_pass = NA, nullification_verdict = "descriptive_only")
changes <- compare_generators(d)
stopifnot(identical(changes$observed_id, c("B", "A")), identical(changes$mean_change, c(4, 1)),
          changes$sd_ratio[1] == .4, is.na(changes$sd_ratio[2]), changes$complete_change[1] == -1)
d$row_hash[3] <- "other"
stopifnot(fails(compare_generators(d)))

# Changing the complete-case roster must change both sides of the comparison.
v <- paired_variation(c("a", "a", "a", "b", "b"), c(1, 3, 100, 8, 8), c(5, 1, NA, 3, 3))
stopifnot(identical(v$paired_complete, c(4L, 2L, 2L)), v$observed_mean[2] == 2,
          v$sd_ratio[2] == 2, abs(v$rank_correlation[2] + 1) < 1e-12,
          is.na(v$sd_ratio[3]), is.na(v$rank_correlation[3]))

# Small Monte Carlo samples need nondegenerate limits even at the boundaries.
ci <- wilson_limits(c(0, 1, 5, 0, NA), c(1, 1, 10, 0, 10))
stopifnot(ci$upper[1] > .79, ci$lower[2] < .21, abs(ci$lower[3] - .2365931) < 1e-6,
          is.na(ci$lower[4]), is.na(ci$upper[5]), fails(wilson_limits(3, 2)))
stopifnot(fails(parse_cli(c("test", "--workers", "2.5"))),
          fails(parse_cli(c("calibration", "--replicates", "0"))),
          fails(load_config("test", overrides = list(replicates = 3))))
cfg <- load_config("calibration")
cfg$replicates <- 2.5
stopifnot(fails(calibration_design(cfg)))
cfg$replicates <- 1
cfg$random_seed <- .Machine$integer.max
stopifnot(fails(calibration_design(cfg)))

# A previous report is reusable only with identical upstream receipts.
tmp <- tempfile("report-check-")
dir.create(tmp)
source_file <- file.path(tmp, "input")
output <- file.path(tmp, "output")
writeLines("a", source_file)
first <- cache_artifacts(tmp, source_file, { writeLines("a", output); output })
stopifnot(identical(first, cache_artifacts(tmp, source_file, stop("redrew a cached artifact"))))
writeLines("b", source_file)
second <- cache_artifacts(tmp, source_file, { writeLines("b", output); output })
stopifnot(identical(first, second), readLines(output) == "b")
cat("PASS report pairing, draw integrity, uncertainty, invalid options and cache dependencies\n")
