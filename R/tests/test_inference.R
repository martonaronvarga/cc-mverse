#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()
cfg <- load_config("test", overrides = list(alpha = .01))
b <- generate_all_branches(cfg)
stopifnot(nrow(b) == 4L, all(b$effect_condition == "present"))
invisible(validate_branch_table(b, cfg))
null <- cfg
null$effect_conditions <- "null_interaction"
bn <- generate_all_branches(null)
stopifnot(nrow(bn) == 4L, all(bn$strip_method == "shuffle"))
invisible(validate_branch_table(bn, null))
spec <- as.list(b[1, ])
spec$transformation <- "no_log_rt"
x <- expand.grid(cong = c(-1, 1), prev_cong = c(-1, 1), participant_id = letters[1:5], trial = 1:3)
d <- c(-20, -8, 3, 10, 41)
x$rt <- 500 + d[match(x$participant_id, letters)] * x$cong * x$prev_cong / 4
# Exclude the incomplete fifth participant only from the repeated-measures contrast.
x <- subset(x, !(participant_id == "e" & cong == 1 & prev_cong == 1))
result <- fit_branch_result_from_data(x, spec, cfg)
ref <- t.test(d[1:4], conf.level = .99)
stopifnot(result$n_obs == 48L, result$n_participants == 4L, result$n_input_participants == 5L,
          result$main_estimate == mean(d[1:4]), result$F_df2 == 3,
          abs(result$F_stat - ref$statistic^2) < 1e-10,
          abs(result$main_p_value - ref$p.value) < 1e-10,
          abs(result$effect_ci_lower - ref$conf.int[1]) < 1e-10)
result$main_p_value <- .03
stopifnot(classify_fit(result, .01) == "nonsignificant", classify_fit(result, .05) == "significant")
result$main_p_value <- NA_real_
stopifnot(classify_fit(result, .01) == "extraction_failure")
bad <- x
bad$prev_cong[1] <- NA
stopifnot(fit_branch_result_from_data(bad, spec, cfg)$outcome == "preprocessing_failure",
          fit_branch_result_from_data(x[FALSE, ], spec, cfg)$outcome == "preprocessing_failure")
log_x <- transform(x, rt = log(rt / 500))
stopifnot(all(is.finite(prepare_model_data(log_x, "log_rt")$rt)))
cfg$models$participant_fe <- list(type = "lm", formula_full = "rt ~ participant_id + cong * prev_cong")
spec$model <- "participant_fe"
stopifnot(fit_branch_result_from_data(x, spec, cfg)$inference_source == "participant_fixed_effects")
s <- simulate_trials(cfg, 510L, "raw", 0, 20, .4)
spec$model <- "lmm_intercept"
lmm <- fit_branch_result_from_data(s, spec, cfg)
stopifnot(lmm$LR_df == 1L, lmm$comparator_status == "usable", is.finite(lmm$main_df),
          lmm$inference_source == "REML_Satterthwaite")
cfg$models$lmm_intercept$formula_null <- "rt ~ missing_column + (1|participant_id)"
broken <- fit_branch_result_from_data(s, spec, cfg)
stopifnot(broken$comparator_status == "error", broken$outcome == lmm$outcome,
          identical(broken$main_p_value, lmm$main_p_value))
missing <- filter(s, cong == 1)
diag <- build_nullification_diagnostic(missing, sample_size = 1, outlier = "none",
                                      transformation = "no_log_rt", reference_df = s)
stopifnot(identical(diag$preservation_pass, FALSE))
z <- build_nullification_diagnostic(s, "1__1__log_rt__none__present__none", "present", "none", 1, "none", "log_rt")
z2 <- z
z2$data_id <- "1__1__log_rt__none__null_interaction__shuffle"
z2$effect_condition <- "null_interaction"
z2$strip_method <- "shuffle"
z2$mean_cse <- .03
batch <- bind_rows(z, z2)
stopifnot(is.na(attach_nullification_reference_metrics(batch, "raw")$preservation_pass[2]),
          !attach_nullification_reference_metrics(batch, "log")$preservation_pass[2])
batch$data_id[2] <- "1__2__log_rt__none__present__none"
batch$effect_condition <- "present"
batch$strip_method <- "none"
batch$mean_cse <- c(-.035, .005)
comparison <- summarise_cse_definition_comparison(batch)
stopifnot(comparison$max_abs_location_cse == .035, abs(comparison$location_mean_cse + .015) < 1e-10,
          comparison$distributional_flag == "location_cse_present")

# Every replicate has a new seed, but all model methods see the same trials.
cfg$replicates <- 2L
cfg$sample_sizes <- 1
cfg$transformations <- c("no_log_rt", "log_rt")
plan <- calibration_design(cfg)
stopifnot(!anyDuplicated(plan$seed), all(plan$truth[plan$scale == "log"] == plan$effect[plan$scale == "log"] / 500))
stopifnot(identical(s, simulate_trials(cfg, 510L, "raw", 0, 20, .4)),
          !identical(s, simulate_trials(cfg, 511L, "raw", 0, 20, .4)))
for (scale in c("raw", "log")) {
  x <- simulate_trials(cfg, 510L, scale, 10, 20, .4)
  zero <- simulate_trials(cfg, 510L, scale, 0, 20, .4)
  delta <- if (scale == "log") log(x$rt) - log(zero$rt) else x$rt - zero$rt
  expected <- if (scale == "log") .02 else 10
  stopifnot(all(abs(participant_contrasts(transform(x, rt = delta)) - expected) < 1e-10))
}
cat("PASS interaction tests, diagnostics and known simulation targets\n")
