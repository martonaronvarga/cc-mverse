#!/usr/bin/env Rscript
# Verify a published run using the written artifacts in a fresh R process.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage  Rscript R/bin/verify_run.R RUN_DIRECTORY")
run <- normalizePath(args[1], mustWork = TRUE)
read_table <- function(path) {
  data.table::fread(path, data.table = FALSE, na.strings = c("", "NA"), nThread = 1L)
}
report <- function(name) read_table(file.path(run, "report", paste0(name, ".csv")))
manifest <- read_table(file.path(run, "manifest.csv"))
stopifnot(nrow(manifest) > 0L, !anyDuplicated(manifest$file), all(file.exists(manifest$file)),
          all(file.size(manifest$file) == manifest$bytes))
hash_file <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  as.character(openssl::sha256(con))
}
for (i in seq_len(nrow(manifest))) {
  if (hash_file(manifest$file[i]) != manifest$sha256[i]) stop("Checksum mismatch for ", manifest$file[i])
}
# Validate the set as well as each row. A truncated manifest can otherwise
# appear valid even when it omits a required artifact.
published <- list.files(file.path(run, "report"), full.names = TRUE)
stopifnot(all(file.path(run, c("resolved.yaml", "branches.csv")) %in% manifest$file),
          setequal(published, manifest$file[dirname(manifest$file) == file.path(run, "report")]))
resolved <- yaml::read_yaml(file.path(run, "resolved.yaml"))
modern <- "analysis" %in% names(resolved$stage_keys)
tables_only <- isTRUE(resolved$config$tables_only)
rendered_locally <- file.path(run, "local_render.csv") %in% manifest$file
if (modern && (!tables_only || rendered_locally)) {
  index <- file.path(run, "report", "index.html")
  stopifnot(index %in% published)
  html <- paste(readLines(index, warn = FALSE), collapse = " ")
  stopifnot(grepl("<head>", html, fixed = TRUE), grepl("<style>", html, fixed = TRUE))
  links <- regmatches(html, gregexpr('(?:src|href)="[^"]+"', html, perl = TRUE))[[1]]
  links <- sub('"$', "", sub('^[a-z]+="', "", links))
  links <- links[!startsWith(links, "#")]
  targets <- normalizePath(file.path(run, "report", links), mustWork = TRUE)
  stopifnot(all(targets %in% manifest$file), all(setdiff(published, index) %in% targets))
}
if (modern) {
  if (tables_only && !rendered_locally) stopifnot(all(endsWith(published, ".csv")))
  trace <- read_table(file.path(run, "execution.csv"))
  expected <- c("dependency_preflight", "tables", if (!tables_only) "rendered", if (resolved$config$mode == "calibration")
    "simulations" else c("cohort_receipt", "raw_data_path", "processed", "model_chunks", "diagnostics", "descriptives"))
  done <- trace$progress == "completed"
  stopifnot(file.path(run, "execution.csv") %in% manifest$file,
            !anyDuplicated(trace$name), setequal(expected, trace$name),
            all(trace$progress %in% c("completed", "skipped")),
            "dependency_preflight" %in% trace$name[done],
            all(is.na(trace$seconds[!done])), all(is.finite(trace$seconds[done]) & trace$seconds[done] >= 0))
}

# Independently re-count the published denominator for every design cell.
reconcile <- function(x, rates, keys, counts) {
  key <- function(d) do.call(paste, c(d[keys], sep = "\r"))
  groups <- key(rates)
  at <- match(key(x), groups)
  stopifnot(!anyDuplicated(groups), !anyNA(at), all(tabulate(at, nrow(rates)) == rates$planned))
  for (field in names(counts))
    stopifnot(all(tabulate(at[counts[[field]]], nrow(rates)) == rates[[field]]))
}
branches <- read_table(file.path(run, "branches.csv"))
stopifnot(!anyDuplicated(branches$branch_id))
config <- resolved$config
if (config$mode == "calibration") {
  x <- report("replicates")
  plan <- read_table(file.path(run, "simulation_plan.csv"))
  stopifnot(!anyDuplicated(plan$seed), !anyDuplicated(x[c("simulation_id", "branch_id")]),
            setequal(x$simulation_id, plan$simulation_id), all(x$branch_id %in% branches$branch_id),
            all(x$seed == plan$seed[match(x$simulation_id, plan$simulation_id)]))
  expected <- table(branches$transformation)
  stopifnot(all(table(x$simulation_id) == as.numeric(expected[plan$transformation])),
            all(x$transformation == plan$transformation[match(x$simulation_id, plan$simulation_id)]))
  rates <- report("calibration")
  if (modern) {
    reconcile(x, rates, c("scale", "truth", "slope_sd", "rho", "model", "outlier", "strip_method"),
              list(n_usable = x$usable, n_detected = x$detected))
    eligible <- rates$reference & rates$n_usable > 0
    stopifnot(all(x$usable == (x$outcome %in% c("significant", "nonsignificant"))),
              all(x$detected == (x$outcome == "significant")),
              all(is.na(x$covered[!x$reference | !x$usable])),
              all(rates$rejection_lower >= 0 & rates$rejection_upper <= 1),
              all(rates$rejection_lower <= rates$rejection_planned + 1e-12),
              all(rates$rejection_upper >= rates$rejection_planned - 1e-12),
              all(is.na(rates$rmse[!eligible])), all(rates$rmse[eligible] >= abs(rates$bias[eligible]) - 1e-12),
              all(is.na(rates$coverage_lower[!eligible])),
              all(rates$coverage_lower[eligible] <= rates$coverage[eligible] + 1e-12),
              all(rates$coverage_upper[eligible] >= rates$coverage[eligible] - 1e-12))
  }
  stopifnot(sum(rates$planned) == nrow(x), all(rates$n_usable + rates$failed == rates$planned),
            all(is.na(rates$coverage[!rates$reference])))
} else {
  x <- report("model_results")
  chunks <- read_table(file.path(run, "chunks.csv"))
  stopifnot(identical(chunks$branch_id, x$branch_id), identical(chunks$chunk_id, x$chunk_id))
  d <- report("diagnostics")
  rates <- report("detection_rates")
  stopifnot(identical(branches$branch_id, x$branch_id), !anyDuplicated(d$data_id),
            setequal(d$data_id, x$data_id), sum(rates$planned) == nrow(x),
            sum(rates$significant) == sum(x$outcome == "significant"),
            all(with(rates, planned == usable + singular + nonconvergence + extraction_failure +
                       preprocessing_failure + other_error)),
            all(x$n_input == d$n_after[match(x$data_id, d$data_id)]),
            all(is.na(d$preservation_pass[d$sample_size != 1 | d$outlier != "none"])))
  if (modern) {
    keys <- c("model", "transformation", "effect_condition", "strip_method", "sample_size", "outlier")
    usable <- x$outcome %in% c("significant", "nonsignificant")
    reconcile(x, rates, keys, list(usable = usable, significant = x$outcome == "significant"))
    effects <- report("effect_estimates")
    reconcile(x, effects, keys, list(usable = usable))
    reconcile(x, report("fit_health"), c("model", "transformation"),
              list(usable = usable, singular = x$outcome == "singular"))
    if ("optimizer_limit" %in% names(x)) {
      skipped <- x$comparator_status %in% c("skipped_singular", "skipped_limit")
      reconcile(x, report("fit_health"), c("model", "transformation"),
                list(optimizer_limits = x$optimizer_limit, boundary_limits = x$boundary_at_limit,
                     optimizer_retries = x$optimizer_retried, followups_skipped = skipped))
      stopifnot(all(x$optimizer_limit[x$boundary_at_limit]),
                all(x$outcome[x$optimizer_limit & !x$error] == "nonconvergence"),
                all(is.na(x$full_is_singular[x$optimizer_limit])),
                all(x$comparator_status[skipped] == x$fallback_level[skipped]),
                all(is.na(x$main_p_value[skipped])), all(is.na(x$LR_p[skipped])),
                all(is.na(x$fallback_p_value[skipped])))
      if (!is.null(config$singular_maxfun)) {
        stopifnot(all(skipped[x$outcome == "singular" | (x$optimizer_limit & !x$error)]),
                  all(x$outcome[x$comparator_status == "skipped_singular"] == "singular"),
                  all(x$optimizer_limit[x$comparator_status == "skipped_limit"]))
      }
    }
    stopifnot(all(is.na(effects$median_estimate) == (effects$usable == 0L)),
              all(is.na(rates$detection_per_usable) == (rates$usable == 0L)))
    if ("rmanova" %in% x$model && any(x$model != "rmanova")) {
      pairs <- report("paired_models")
      base <- x$model == "rmanova"
      ref <- match(x$data_id[!base], x$data_id[base])
      paired <- usable[!base] & usable[base][ref]
      a <- x$outcome[!base] == "significant"
      b <- x$outcome[base][ref] == "significant"
      pairs$planned <- pairs$planned_pairs
      reconcile(x[!base, ], pairs, keys, list(usable_pairs = paired, both_significant = paired & a & b,
                neither_significant = paired & !a & !b, model_only = paired & a & !b,
                reference_only = paired & !a & b))
    }
    if (all(c("present", "null_interaction") %in% d$effect_condition)) {
      changes <- report("generator_changes")
      obs <- d[match(changes$observed_id, d$data_id), ]
      gen <- d[match(changes$data_id, d$data_id), ]
      stopifnot(!anyDuplicated(changes$data_id), setequal(changes$data_id, d$data_id[d$effect_condition == "null_interaction"]),
                all(obs$effect_condition == "present"), all(obs$id_hash == gen$id_hash),
                all(obs$row_hash == gen$row_hash), all(obs$outlier == gen$outlier),
                all(obs$transformation == gen$transformation),
                all(obs$subsample_id == gen$subsample_id), all(obs$sample_size == gen$sample_size),
                all(changes$complete_change == gen$n_complete - obs$n_complete),
                isTRUE(all.equal(as.numeric(changes$mean_change), gen$mean_cse - obs$mean_cse)))
      if ("functions/participant_variation.R" %in% names(resolved$code_hashes) && any(changes$sample_size == 1)) {
        by_study <- report("study_variation")
        pooled <- by_study[by_study$scope == "pooled", ]
        studies <- by_study[by_study$scope == "study", ]
        at <- match(pooled$data_id, changes$data_id)
        stopifnot(!anyDuplicated(by_study[c("data_id", "scope", "study")]),
                  setequal(pooled$data_id, changes$data_id[changes$sample_size == 1]),
                  all(pooled$observed_id == changes$observed_id[at]),
                  all(pooled$paired_complete <= pmin(changes$observed_complete[at], changes$n_complete[at])),
                  all(by_study$paired_complete <= by_study$participants),
                  all(abs(na.omit(by_study$rank_correlation)) <= 1 + 1e-12),
                  all(tapply(studies$paired_complete, studies$data_id, sum)[pooled$data_id] == pooled$paired_complete))
        full <- pooled$outlier == "none"
        stopifnot(all(pooled$paired_complete[full] == pooled$participants[full]),
                  isTRUE(all.equal(as.numeric(pooled$sd_ratio[full]), as.numeric(changes$sd_ratio[at[full]]))))
      }
    }
  }
  for (draw in split(d, list(d$sample_size, d$subsample_id), drop = TRUE)) {
    stopifnot(length(unique(draw$id_hash)) == 1L, length(unique(draw$row_hash)) == 1L)
  }
  if ("multiset_preserved" %in% names(d)) stopifnot(all(na.omit(d$multiset_preserved)))
  rm_rows <- x$model == "rmanova" & !x$error
  stopifnot(all(abs(x$main_estimate[rm_rows] - d$mean_cse[match(x$data_id[rm_rows], d$data_id)]) < 1e-7))
}
good <- x$outcome %in% c("significant", "nonsignificant")
stopifnot(all(is.finite(x$main_p_value[good])), all(x$full_converged[good]),
          all(!x$full_is_singular[good]),
          all((x$main_p_value[good] < config$alpha) == (x$outcome[good] == "significant")),
          all(x$LR_df[x$comparator_status == "usable"] == 1L))
if (any(good)) {
  half <- qt(1 - config$alpha / 2, x$main_df[good]) * x$main_std_error[good]
  stopifnot(isTRUE(all.equal(x$effect_ci_lower[good], x$main_estimate[good] - half)),
            isTRUE(all.equal(x$effect_ci_upper[good], x$main_estimate[good] + half)))
}
contrasts_tested <- x[good & x$model == "rmanova", ]
stopifnot(all(contrasts_tested$F_df2 == contrasts_tested$n_participants - 1), all(abs(contrasts_tested$F_stat - contrasts_tested$main_t_stat^2) < 1e-7),
          all(abs(contrasts_tested$main_p_value - pf(contrasts_tested$F_stat, 1, contrasts_tested$F_df2, lower.tail = FALSE)) < 1e-8))
cat("Verified", nrow(manifest), "files and", nrow(x), "model rows\n")
print(table(x$model, x$outcome))
