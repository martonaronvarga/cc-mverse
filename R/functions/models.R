# The interaction coefficient with +/- 0.5 predictors is the signed
# difference of differences, in the same units as the response.
prepare_model_data <- function(data, transformation = "no_log_rt") {
  validate_cse_branch_data(data, transformation = transformation,
                           min_cell_n = 0L, already_transformed = TRUE)
  x <- data.frame(rt = as.numeric(data$rt), participant_id = factor(data$participant_id),
                  cong = as.numeric(as.character(data$cong)) / 2,
                  prev_cong = as.numeric(as.character(data$prev_cong)) / 2)
  if (nlevels(x$participant_id) < 2L || any(table(x$cong, x$prev_cong) == 0) ||
      length(unique(x$cong * 2 + x$prev_cong)) != 4L) stop("Insufficient participants or cells")
  x
}

participant_contrasts <- function(x) {
  means <- tapply(x$rt, list(x$participant_id, x$cong, x$prev_cong), mean)
  if (any(dim(means)[2:3] != 2L)) return(setNames(rep(NA_real_, dim(means)[1]), dimnames(means)[[1]]))
  means[, 2, 2] - means[, 2, 1] - means[, 1, 2] + means[, 1, 1]
}

# For a two-by-two within-subject design the exact interaction F is t^2
# from the one-sample test on complete participants' cell contrasts.
rm_interaction <- function(x) {
  d <- participant_contrasts(x)
  d <- d[is.finite(d)]
  n <- length(d)
  if (n < 2L) stop("Fewer than two complete participants")
  se <- sd(d) / sqrt(n)
  t <- mean(d) / se
  list(main_estimate = mean(d), main_std_error = se, main_t_stat = t,
       main_df = n - 1, main_p_value = 2 * pt(-abs(t), n - 1),
       F_stat = t^2, F_df1 = 1, F_df2 = n - 1, n_participants = n,
       n_obs = sum(x$participant_id %in% names(d)), inference_source = "paired_contrast")
}

coefficient_stats <- function(model) {
  tab <- coef(summary(model))
  i <- match("cong:prev_cong", rownames(tab))
  if (is.na(i) || !"Pr(>|t|)" %in% colnames(tab)) stop("Missing interaction test")
  list(main_estimate = unname(tab[i, "Estimate"]), main_std_error = unname(tab[i, "Std. Error"]),
       main_t_stat = unname(tab[i, "t value"]), main_p_value = unname(tab[i, "Pr(>|t|)"]),
       main_df = if ("df" %in% colnames(tab)) unname(tab[i, "df"]) else df.residual(model))
}

fit_lmm <- function(x, formula, control, reml = TRUE, singular_maxfun = NULL) {
  warnings <- character()
  capture <- function(expr) withCallingHandlers(expr,
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      warnings <<- c(warnings, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  # Defer the Satterthwaite derivatives until the REML fit is eligible.
  # This is the same lme4 fit underlying lmerTest::lmer.
  fit <- function() capture(lme4::lmer(as.formula(formula), data = x, REML = reml,
                                      control = do.call(lme4::lmerControl, control)))
  maxfun <- control$optCtrl$maxfun
  limited <- function(mod) identical(control$optimizer, "bobyqa") &&
    isTRUE(mod@optinfo$conv$opt == 1L)
  if (!is.null(singular_maxfun)) control$optCtrl$maxfun <- singular_maxfun
  mod <- fit()
  first_evaluations <- 0L
  if (limited(mod) && !is.null(singular_maxfun) && singular_maxfun < maxfun &&
      !lme4::isSingular(mod)) {
    # Repeat from the original start so the ordinary optimization path and
    # convergence diagnostics are preserved for an interior solution.
    first_evaluations <- as.integer(mod@optinfo$feval)
    warnings <- character()
    control$optCtrl$maxfun <- maxfun
    mod <- fit()
  }
  exhausted <- limited(mod)
  boundary <- lme4::isSingular(mod)
  skip <- !is.null(singular_maxfun) && (boundary || exhausted)
  if (reml && !skip) mod <- capture(lmerTest::as_lmerModLmerTest(mod))
  opt <- mod@optinfo
  messages <- opt$conv$lme4$messages
  h <- opt$derivs$Hessian
  g <- opt$derivs$gradient
  eig <- if (!is.null(h) && all(is.finite(h))) min(eigen(h, symmetric = TRUE, only.values = TRUE)$values) else NA_real_
  grad <- if (isTRUE(eig > 0) && length(g)) max(pmin(abs(g), abs(solve(chol(h), g)))) else NA_real_
  sd_pc <- unlist(lapply(lme4::rePCA(mod), function(z) z$sdev))
  diagnostics <- list(
    full_is_singular = if (exhausted) NA else boundary, full_repca_min_sd = min(sd_pc),
    optimizer_evaluations = first_evaluations + as.integer(opt$feval),
    optimizer_retried = first_evaluations > 0L, optimizer_limit = exhausted,
    boundary_at_limit = exhausted && boundary,
    full_rank = sum(sd_pc > 1e-4), optimizer_code = as.integer(opt$conv$opt),
    max_gradient = grad, min_hessian_eigenvalue = eig,
    gradient_ok = is.finite(grad) && grad <= control$check.conv.grad$tol,
    hessian_ok = is.finite(eig) && eig > control$check.conv.hess$tol,
    warnings = paste(unique(c(warnings, messages, opt$warnings)), collapse = " | "))
  diagnostics$full_converged <- with(diagnostics, isTRUE(optimizer_code == 0L) && gradient_ok &&
    hessian_ok && !any(!grepl("boundary .*singular", messages)))
  list(model = mod, diagnostics = diagnostics, skip = skip)
}

ml_comparison <- function(x, spec) {
  a <- fit_lmm(x, spec$formula_full, spec$control, FALSE, spec$singular_maxfun)
  if (a$skip) return(list(comparator_status = "unusable",
    ml_full_converged = a$diagnostics$full_converged, ml_full_singular = a$diagnostics$full_is_singular,
    comparator_message = paste("Reduced ML fit skipped after unusable full ML fit.", a$diagnostics$warnings)))
  b <- fit_lmm(x, spec$formula_null, spec$control, FALSE, spec$singular_maxfun)
  full <- a$model
  reduced <- b$model
  stopifnot(identical(lme4::findbars(formula(full)), lme4::findbars(formula(reduced))),
            identical(names(lme4::fixef(reduced)), c("(Intercept)", "cong", "prev_cong")),
            nobs(full) == nobs(reduced))
  lr <- 2 * as.numeric(logLik(full) - logLik(reduced))
  df <- attr(logLik(full), "df") - attr(logLik(reduced), "df")
  stopifnot(df == 1, lr >= -1e-5)
  ok <- a$diagnostics$full_converged && b$diagnostics$full_converged &&
    !a$diagnostics$full_is_singular && !b$diagnostics$full_is_singular
  list(LR_stat = max(0, lr), LR_df = df, LR_p = if (ok) pchisq(max(0, lr), df, lower.tail = FALSE) else NA_real_,
       AIC_diff = AIC(full) - AIC(reduced), BIC_diff = BIC(full) - BIC(reduced),
       loglik_full = as.numeric(logLik(full)), loglik_null = as.numeric(logLik(reduced)),
       ml_full_converged = a$diagnostics$full_converged, ml_full_singular = a$diagnostics$full_is_singular,
       null_converged = b$diagnostics$full_converged, null_is_singular = b$diagnostics$full_is_singular,
       comparator_status = if (ok) "usable" else "unusable",
       comparator_message = paste(a$diagnostics$warnings, b$diagnostics$warnings))
}

fallback_diagnostic <- function(x, spec) {
  reductions <- c(main_slopes = "1 + cong + prev_cong", intercept = "1")
  # Compare the dimensions of the random-effects design, including the interaction.
  random_dimension <- function(formula) {
    bar <- lme4::findbars(as.formula(formula))[[1]]
    ncol(model.matrix(as.formula(call("~", bar[[2]])), x))
  }
  for (level in names(reductions)) {
    f <- sprintf("rt ~ cong * prev_cong + (%s | participant_id)", reductions[[level]])
    if (random_dimension(f) >= random_dimension(spec$formula_full)) next
    p <- tryCatch({
      fit <- fit_lmm(x, f, spec$control, singular_maxfun = spec$singular_maxfun)
      if (fit$diagnostics$full_converged && !fit$diagnostics$full_is_singular)
        coefficient_stats(fit$model)$main_p_value else NA_real_
    }, error = function(e) NA_real_)
    if (is.finite(p)) return(list(fallback_level = level, fallback_formula = f, fallback_p_value = p))
  }
  list(fallback_level = "unavailable")
}
