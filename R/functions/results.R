# Use a typed row even for failed fits, so Arrow chunks have a common schema.
result_defaults <- function() {
  list(n_obs = 0L, n_participants = 0L, n_input = 0L, n_input_participants = 0L,
       full_converged = NA, full_is_singular = NA, full_repca_min_sd = NA_real_,
       full_rank = NA_integer_, optimizer_code = NA_integer_, gradient_ok = NA, hessian_ok = NA,
       optimizer_evaluations = NA_integer_, optimizer_retried = FALSE,
       optimizer_limit = FALSE, boundary_at_limit = FALSE,
       max_gradient = NA_real_, min_hessian_eigenvalue = NA_real_, warnings = "",
       main_estimate = NA_real_, main_std_error = NA_real_, main_t_stat = NA_real_,
       main_p_value = NA_real_, main_df = NA_real_, effect_ci_lower = NA_real_, effect_ci_upper = NA_real_,
       F_stat = NA_real_, F_df1 = NA_real_, F_df2 = NA_real_,
       random_intercept_var = NA_real_, random_cong_slope_var = NA_real_,
       random_prev_cong_slope_var = NA_real_, random_cse_slope_var = NA_real_, residual_var = NA_real_,
       ml_full_converged = NA, ml_full_singular = NA, null_converged = NA, null_is_singular = NA,
       LR_stat = NA_real_, LR_df = NA_integer_, LR_p = NA_real_, AIC_diff = NA_real_, BIC_diff = NA_real_,
       loglik_full = NA_real_, loglik_null = NA_real_, comparator_status = "not_applicable",
       comparator_message = "", fallback_level = "not_attempted", fallback_formula = NA_character_,
       fallback_p_value = NA_real_, inference_source = NA_character_,
       error = FALSE, error_message = "", outcome = "other_error")
}

classify_fit <- function(row, alpha = NULL) {
  if (row$error) return(row$outcome)
  if (isTRUE(row$full_is_singular)) return("singular")
  if (!isTRUE(row$full_converged)) return("nonconvergence")
  p <- row$main_p_value
  if (!is.finite(p) || p < 0 || p > 1 || !is.finite(row$main_estimate) ||
      !is.finite(row$main_std_error) || row$main_std_error <= 0 ||
      !is.finite(row$main_df) || row$main_df <= 0) return("extraction_failure")
  if (is.null(alpha)) return("usable")
  if (p < alpha) "significant" else "nonsignificant"
}

# Fit checkpoints contain health outcomes and sufficient statistics only.
# Recompute both decisions and intervals for every requested confidence level.
apply_alpha <- function(rows, alpha) {
  usable <- rows$outcome == "usable"
  rows$outcome[usable] <- ifelse(rows$main_p_value[usable] < alpha, "significant", "nonsignificant")
  ok <- is.finite(rows$main_df) & rows$main_df > 0
  half <- qt(1 - alpha / 2, rows$main_df[ok]) * rows$main_std_error[ok]
  rows$effect_ci_lower[ok] <- rows$main_estimate[ok] - half
  rows$effect_ci_upper[ok] <- rows$main_estimate[ok] + half
  rows
}

fit_branch_result_from_data <- function(data, branch_spec, config) {
  x <- tryCatch(prepare_model_data(data, branch_spec$transformation), error = identity)
  apply_alpha(fit_statistics(data, x, branch_spec, config), config$alpha)
}

fit_data_group <- function(data, group, config) {
  x <- tryCatch(prepare_model_data(data, group$transformation[1]), error = identity)
  bind_rows(lapply(seq_len(nrow(group)), function(i) {
    fit_statistics(data, x, as.list(group[i, ]), config)
  }))
}

fit_statistics <- function(data, x, branch_spec, config) {
  row <- result_defaults()
  row$n_input <- nrow(data)
  row$n_input_participants <- length(unique(data$participant_id))
  stage <- "preprocessing_failure"
  spec <- get_model_spec(config, branch_spec$model)
  skip <- FALSE
  tryCatch({
    if (inherits(x, "error")) stop(x)
    row$n_obs <- nrow(x)
    row$n_participants <- nlevels(x$participant_id)
    row$full_is_singular <- FALSE
    row$full_converged <- TRUE
    if (spec$type == "rmanova") {
      stats <- rm_interaction(x)
    } else {
      stage <- "other_error"
      if (spec$type == "lmm") {
        fit <- fit_lmm(x, spec$formula_full, spec$control, singular_maxfun = spec$singular_maxfun)
        model <- fit$model
        skip <- fit$skip
        row[names(fit$diagnostics)] <- fit$diagnostics
        row$inference_source <- if (skip) "REML_only" else "REML_Satterthwaite"
        vc <- lme4::VarCorr(model)
        row$random_intercept_var <- extract_varcorr_variance(vc)
        row$random_cong_slope_var <- extract_varcorr_variance(vc, term = "cong")
        row$random_prev_cong_slope_var <- extract_varcorr_variance(vc, term = "prev_cong")
        row$random_cse_slope_var <- extract_varcorr_variance(vc, term = "cong:prev_cong")
        row$residual_var <- sigma(model)^2
        if (skip) {
          reason <- if (row$optimizer_limit) "skipped_limit" else "skipped_singular"
          row$comparator_status <- row$fallback_level <- reason
        } else {
          comparison <- tryCatch(ml_comparison(x, spec), error = function(e)
            list(comparator_status = "error", comparator_message = conditionMessage(e)))
          row[names(comparison)] <- comparison
        }
      } else {
        stopifnot(spec$type == "lm")
        model <- lm(as.formula(spec$formula_full), data = x)
        row$inference_source <- "participant_fixed_effects"
      }
      stage <- "extraction_failure"
      stats <- if (skip) list(main_estimate = unname(lme4::fixef(model)[["cong:prev_cong"]])) else
        coefficient_stats(model)
    }
    row[names(stats)] <- stats
    row$outcome <- classify_fit(row)
  }, error = function(e) {
    row$error <<- TRUE
    row$error_message <<- conditionMessage(e)
    row$outcome <<- stage
    if (stage != "extraction_failure") row$full_converged <<- NA
  })
  if (row$outcome == "extraction_failure") {
    row$error <- TRUE
    if (!nzchar(row$error_message)) row$error_message <- "Invalid interaction statistic or standard error"
  }
  if (spec$type == "lmm" && !skip && !row$outcome %in% c("preprocessing_failure", "usable")) {
    fallback <- tryCatch(fallback_diagnostic(x, spec), error = function(e) list(fallback_level = "error"))
    row[names(fallback)] <- fallback
  }
  branch_spec$branch_idx <- branch_spec$idx
  branch_spec$idx <- NULL
  tibble::as_tibble(c(branch_spec, row))
}

write_results_parquet_atomic <- function(results_tbl, path) {
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp))
  arrow::write_parquet(results_tbl, tmp)
  stopifnot(file.rename(tmp, path))
  path
}
