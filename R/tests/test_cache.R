#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()

cfg <- load_config("pilot")
branches <- generate_all_branches(cfg)
ids <- with(branches, compose_branch_id(sample_size, subsample_id, transformation, outlier,
                                         model, effect_condition, strip_method))
stopifnot(identical(ids, branches$branch_id), identical(data_id_from_branch_id(ids), branches$data_id))
checkpoints <- model_chunk_ids(branches)
stopifnot(all(vapply(split(checkpoints, branches$data_id), function(ids) length(unique(ids)) == 1L, TRUE)))
jobs <- worker_batches(c(file2 = 2L, file7 = 7L, file8 = 8L), 8L, 1L, 4L)
stopifnot(identical(jobs, list(c(2L, 7L), 8L)))

sources <- checksums(source_files)
versions <- setNames(rep("1", length(pipeline_packages)), pipeline_packages)
keys <- function(config = cfg, source = sources, raw = "test-data", bin = "test-bin", generation = "default") {
  stage_keys(config, branches, versions, source, raw, bin, generation)
}
base <- keys()
changed <- function(...) names(base)[base != keys(...)]
schedule <- cfg
schedule$mode <- "hpc"
schedule$n_workers <- 8L
schedule$model_chunk_size <- 1L
schedule$calibration$effects <- 999
stopifnot(identical(base, keys(schedule)))
schedule$alpha <- .01
stopifnot(identical(changed(schedule), c("analysis", "rendered")))
models <- cfg
models$models$lmm_intercept$control$optCtrl$maxfun <- 5L
stopifnot(identical(changed(models), c("models", "analysis", "rendered")))
guarded <- load_config("pilot", overrides = list(singular_maxfun = 3000L))
stopifnot(identical(changed(guarded), c("models", "analysis", "rendered")))
new_pilot <- cfg
new_pilot$pilot_per_study <- 2L
stopifnot(identical(changed(new_pilot), setdiff(names(base), "cohort")),
          identical(changed(bin = "new"), c("processed", "models", "diagnostics", "analysis", "rendered")),
          identical(changed(raw = "new"), names(base)), identical(changed(generation = "new"), names(base)))
edit <- sources
# Publication alone is outside the graph. The diagnostic functions in
# reporting.R have their own body fingerprints.
edit["functions/reporting.R"] <- "new"
stopifnot(!length(changed(source = edit)))
edit <- sources
edit["functions/report_index.R"] <- "new"
stopifnot(identical(changed(source = edit), "rendered"))
edit <- sources
edit["functions/figures.R"] <- "new"
stopifnot(identical(changed(source = edit), "rendered"))
edit <- sources
edit["functions/analysis_tables.R"] <- "new"
stopifnot(identical(changed(source = edit), c("analysis", "rendered")))
edit <- sources
edit["functions/participant_variation.R"] <- "new"
stopifnot(identical(changed(source = edit), c("analysis", "rendered")))
edit <- sources
edit["functions/shuffle_adversarial_diagnostics.R"] <- "new"
stopifnot(identical(changed(source = edit), c("diagnostics", "analysis", "rendered")))

# Re-thresholding must not rescue a singular or failed fit.
rows <- tibble(outcome = c("usable", "singular", "other_error"), main_p_value = c(.01, .001, NA),
               main_df = c(9, 9, NA), main_estimate = c(2, 1, NA), main_std_error = c(.5, .2, NA),
               effect_ci_lower = NA_real_, effect_ci_upper = NA_real_)
strict <- apply_alpha(rows, .01)
usual <- apply_alpha(rows, .05)
stopifnot(identical(strict$outcome, c("nonsignificant", "singular", "other_error")),
          identical(usual$outcome, c("significant", "singular", "other_error")),
          all(strict$effect_ci_lower[1:2] < usual$effect_ci_lower[1:2]), is.na(strict$effect_ci_lower[3]))
cal <- load_config("calibration", overrides = list(replicates = 1L))
stopifnot(is.null(processor(cal)))
paths <- rep(source_files, 6L)
stopifnot(identical(checksums(paths), checksums(paths, 2L)),
          unname(checksums(paths[1])) == digest::digest(file = paths[1], algo = "sha256"))
cat("PASS stage dependencies, dataset scheduling, thresholding and SHA-256 parity\n")
