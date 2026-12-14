#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()
cfg <- load_config("test")
fast <- load_config("test", overrides = list(singular_maxfun = 3000L))
stopifnot(is.null(cfg$models$lmm_full_slope$singular_maxfun),
          load_config("hpc")$models$lmm_full_slope$singular_maxfun == 3000L)
for (bad in list(0, 100.5, 20001, "no")) {
  invalid <- try(load_config("test", overrides = list(singular_maxfun = bad)), silent = TRUE)
  stopifnot(inherits(invalid, "try-error"))
}
s <- simulate_trials(cfg, 510L, "raw", 0, 20, .4)
spec <- as.list(generate_all_branches(cfg)[1, ])
spec$transformation <- "no_log_rt"
spec$model <- "lmm_intercept"
baseline <- fit_branch_result_from_data(s, spec, cfg)
ordinary <- fit_branch_result_from_data(s, spec, fast)
stopifnot(is.finite(ordinary$main_p_value), ordinary$comparator_status == "usable",
          identical(ordinary$main_p_value, baseline$main_p_value), identical(ordinary$LR_p, baseline$LR_p))

spec$model <- "lmm_full_slope"
singular <- fit_branch_result_from_data(s, spec, fast)
stopifnot(singular$outcome == "singular", singular$full_is_singular, !singular$optimizer_limit,
          is.finite(singular$main_estimate), is.na(singular$main_p_value),
          singular$comparator_status == "skipped_singular", singular$fallback_level == "skipped_singular")
# Force a short first pass before the boundary. The fresh optimization
# must give the same coefficient and final diagnosis as the ordinary budget.
fast$models$lmm_full_slope$singular_maxfun <- 30L
retried <- fit_branch_result_from_data(s, spec, fast)
stopifnot(retried$optimizer_retried, !retried$optimizer_limit, retried$outcome == singular$outcome,
          identical(retried$main_estimate, singular$main_estimate))
# A boundary at budget exhaustion is a provisional estimate.
fast$models$lmm_full_slope$singular_maxfun <- 200L
limited <- fit_branch_result_from_data(s, spec, fast)
stopifnot(limited$optimizer_limit, limited$boundary_at_limit, !limited$optimizer_retried,
          limited$outcome == "nonconvergence", is.na(limited$full_is_singular),
          is.na(limited$main_p_value), is.na(limited$LR_p), is.na(limited$fallback_p_value),
          limited$comparator_status == "skipped_limit", limited$fallback_level == "skipped_limit")
h <- summarize_health(bind_rows(singular, retried, limited))
stopifnot(h$planned == 3, h$singular == 2, h$nonconvergence == 1, h$followups_skipped == 3,
          h$optimizer_limits == 1, h$boundary_limits == 1, h$optimizer_retries == 1, h$usable == 0)
cat("PASS boundary budget, interior retry, skipped follow-ups and unchanged usable inference\n")
