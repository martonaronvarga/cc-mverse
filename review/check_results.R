#!/usr/bin/env Rscript
# Run from the repository root with Rscript --vanilla review/check_results.R
# Read local CSVs only. No pipeline functions or model refits are needed.
suppressPackageStartupMessages(library(data.table))
setDTthreads(2L)
options(width = 140)
root <- "R/outputs/analysis"
latest <- file.path(root, "latest")
out <- "review/tables"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
save_table <- function(x, name) fwrite(x, file.path(out, paste0(name, ".csv")), na = "NA")
read_csv <- function(path, ...) fread(path, na.strings = "NA", ...)
manifest <- read_csv(file.path(latest, "analysis_manifest.csv"))
hashes <- tools::md5sum(file.path(latest, manifest$file))
stopifnot(all(unname(hashes) == manifest$md5))
cat("Verified", nrow(manifest), "manifest entries for", unique(manifest$run_id), "\n")

# The lag audit uses the unfiltered stream. After filtering, lag would bridge exclusions.
fields <- c("study","participant_id","trial_index","block_index","cong","prev_cong",
            "source_row","rt","correct_bool","prev_correct_bool","is_first_trial_block")
raw <- read_csv("R/data/processed/all_indexed_unfiltered.csv", select = fields)
x <- read_csv("R/all_indexed.csv", select = fields)
stopifnot(!anyDuplicated(raw$source_row), !anyDuplicated(x$source_row),
          all(x$source_row %in% raw$source_row), all(x$rt > 0),
          all(x$correct_bool & x$prev_correct_bool), !any(x$is_first_trial_block))
raw[, kept := source_row %in% x$source_row]
setorder(raw, study, participant_id, block_index, trial_index, source_row)
raw[, previous_row_cong := shift(cong), by = .(study, participant_id, block_index)]
flow <- raw[, .(indexed = .N, people_indexed = uniqueN(participant_id),
                eligible = sum(kept), people_eligible = uniqueN(participant_id[kept]),
                previous_disagreements = sum(kept & prev_cong != previous_row_cong, na.rm = TRUE),
                no_previous_row = sum(kept & is.na(previous_row_cong)),
                below_150ms = sum(kept & rt < 150, na.rm = TRUE),
                min_ms = min(rt[kept]), max_ms = max(rt[kept])), by = study]
save_table(flow, "cohort")
print(flow)
conflicts <- raw[kept & prev_cong != previous_row_cong, source_row]
print(raw[kept & prev_cong != previous_row_cong, .N, by = .(study, trial_index)][order(-N)][1:10])
# Source flags are available for Zeng. The two other boundary patterns
# below are diagnostic guesses and should be checked against event logs.
z <- read_csv("R/data/raw/zeng_replication_data.csv",
              select = c("participant_id","trial_index","condition","first_trial"))
z[, participant_id := paste0(participant_id, "_zeng")]
setorder(z, participant_id, trial_index)
z[, position := seq_len(.N), by = participant_id]
stopifnot(!anyDuplicated(z, by = c("participant_id","trial_index")))
z <- merge(z, raw[study == "zeng", .(participant_id, trial_index, is_first_trial_block, kept, source_row)],
           by = c("participant_id","trial_index"), all = TRUE)
stopifnot(!anyNA(z$kept), !anyNA(z$first_trial))
print(z[first_trial == TRUE, .(flagged = .N, recognized = sum(is_first_trial_block),
                               included = sum(kept)), keyby = position])
z_starts <- z[first_trial == TRUE & kept == TRUE, source_row]
possible_starts <- x[(study == "primeprobe" & trial_index %in% c(97,193,289)) |
                       (study == "flanker" & trial_index %in% c(81,161,241)), source_row]
drop_starts <- union(z_starts, possible_starts)
cat("Flagged Zeng starts and candidate boundaries in other studies:", length(z_starts),
    length(possible_starts), "\n")
rm(raw)
# Equal participant weighting. Cell order is fixed by the signed product.
contrast <- function(data) {
  cells <- data[, .(raw = mean(rt), ln = mean(log(rt)), n = .N),
                by = .(study, participant_id, cong, prev_cong)]
  cells[, .(raw = sum(cong * prev_cong * raw), ln = sum(cong * prev_cong * ln),
            min_n = min(n), complete = .N == 4), by = .(study, participant_id)][complete == TRUE]
}
people <- contrast(x)
stopifnot(nrow(people) == uniqueN(x$participant_id))
summarize <- function(z, group) {
  rbindlist(lapply(c("raw","ln"), function(scale) {
    y <- z[[scale]]
    se <- sd(y) / sqrt(length(y))
    margin <- qt(.975, length(y) - 1) * se
    data.table(group, scale, people = length(y), contrast = mean(y), se,
               low = mean(y) - margin, high = mean(y) + margin,
               F_stat = (mean(y) / se)^2, negative_share = mean(y < 0))
  }))
}
effects <- rbindlist(c(list(summarize(people, "pooled")),
  lapply(sort(unique(people$study)), function(s) summarize(people[study == s], s)),
  lapply(sort(unique(people$study)), function(s) summarize(people[study != s], paste0("omit_", s)))))
print(effects)
save_table(effects, "participant_contrasts")
checks <- rbind(summarize(contrast(x[!source_row %in% conflicts]), "without_disagreements"),
                summarize(contrast(x[!source_row %in% z_starts]), "remove_zeng_starts"),
                summarize(contrast(x[!source_row %in% drop_starts]), "remove_candidate_starts"),
                summarize(contrast(x[!source_row %in% union(drop_starts, conflicts) & rt >= 150]),
                          "remove_candidate_starts_disagreements_and_under_150"),
                summarize(contrast(x[rt >= 150]), "at_least_150_ms"))
print(checks)
save_table(checks, "cohort_sensitivity")
mad2 <- x[abs(rt - median(rt)) <= 2 * mad(rt, constant = 1)]
mad_people <- contrast(mad2)
mad_F <- mean(mad_people$raw)^2 * nrow(mad_people) / var(mad_people$raw)
cat("MAD 2 rows, participants before and after complete cells, F:",
    nrow(mad2), uniqueN(mad2$participant_id), nrow(mad_people), mad_F, "\n")
rm(mad2, mad_people)
rm(x)
invisible(gc())

d <- read_csv(file.path(root, "nullification_diagnostics.csv"))
stopifnot(!anyDuplicated(d$data_id))
base <- d[transformation == "no_log_rt" & outlier == "none" & sample_size < 1]
pairs <- merge(base[strip_method != "none"],
               base[strip_method == "none", .(sample_size, subsample_id, present_rows = n_rows)],
               by = c("sample_size","subsample_id"))
stopifnot(nrow(pairs) == nrow(base[strip_method != "none"]))
pair_summary <- pairs[, .(pairs = .N, unequal_rows = sum(n_rows != present_rows),
                           median_abs_difference = median(abs(n_rows - present_rows)),
                           max_abs_difference = max(abs(n_rows - present_rows))),
                      keyby = strip_method]
print(pair_summary)
save_table(pair_summary, "pairing")
gate <- d[, .(branches = .N, passed = sum(preservation_pass == TRUE, na.rm = TRUE),
              row_order_failed = sum(source_row_monotonic == FALSE, na.rm = TRUE),
              missing_post_error = sum(!is.finite(post_error_slowing)),
              incomplete = sum(grepl("incomplete_participant_cells", warnings)),
              invalid = sum(n_rows_valid != n_rows),
              max_abs_mean = max(abs(mean_cse))),
          keyby = .(strip_method, transformation)]
print(gate)
save_table(gate, "diagnostics")
print(d[, .(incomplete = sum(grepl("incomplete",warnings)), invalid = sum(n_rows_valid != n_rows),
            passed = sum(preservation_pass, na.rm = TRUE),
            passed_incomplete = sum(grepl("incomplete",warnings) & preservation_pass, na.rm = TRUE))])
sh <- read_csv(file.path(root, "shuffle_adversarial_diagnostics.csv"))
print(sh[, .(rows = .N, preserved = sum(multiset_preserved, na.rm = TRUE),
             slope_missing = sum(is.na(shuffle_prev_cong_rt_slope)),
             mismatch_counts_contradict = sum(multiset_preserved & n_multiset_mismatch_groups != 0, na.rm = TRUE),
             passed = sum(shuffle_adversarial_pass)), by = .(full_sample = startsWith(data_id,"1__"))])
groups <- c("strip_method","transformation","outlier","sample_size","nullification_verdict")
defs <- read_csv(file.path(root, "cse_definition_comparison.csv"))
chk <- merge(defs, d[, .(actual_max = max(abs(mean_cse))), by = groups], by = groups)
cat("Incorrect grouped maxima", sum(abs(chk$max_abs_location_cse - chk$actual_max) > 1e-10),
    "of", nrow(chk), "\n")
print(defs[strip_method == "none", .N, by = .(transformation, distributional_flag)])

# Validate each recorded row against the configured grid and a single diagnostics row.
cols <- c("branch_id","data_id","sample_size","subsample_id","transformation","outlier",
          "model","strip_method","effect_condition","full_converged","null_converged",
          "full_is_singular","null_is_singular","error","numerically_usable","main_p_value",
          "main_t_stat","mean_cse","nullification_verdict","n_obs","n_participants","LR_df","LR_p")
r <- read_csv(file.path(latest, "results_with_diag.csv"), select = cols)
cfg <- yaml::read_yaml("R/pipeline.yaml")
a <- cfg$analysis
models <- setdiff(names(cfg$models), "lmm_optimizer")
stopifnot(!anyDuplicated(r$branch_id), !anyDuplicated(r, by = c("data_id","model")),
          all(r$model %in% models), nrow(r) == length(models) * nrow(d),
          nrow(d) == sum(ifelse(a$sample_sizes == 1, 1, a$n_subsamples)) *
            length(a$outlier_methods) * length(a$transformations) * (1 + length(a$strip_methods)),
          all(d$sample_size %in% a$sample_sizes), all(d$outlier %in% a$outlier_methods),
          all(d$transformation %in% a$transformations),
          all(d$subsample_id >= 1 & d$subsample_id <= ifelse(d$sample_size == 1, 1, a$n_subsamples)),
          all((d$effect_condition == "present" & d$strip_method == "none") |
              (d$effect_condition == "null_interaction" & d$strip_method %in% a$strip_methods)),
          !anyDuplicated(d, by = c("sample_size","subsample_id","transformation","outlier","strip_method")))
m <- match(r$data_id, d$data_id)
stopifnot(!anyNA(m), all(abs(r$mean_cse - d$mean_cse[m]) < 1e-10),
          all(r$nullification_verdict == d$nullification_verdict[m]))
for (col in c("sample_size","subsample_id","transformation","outlier","strip_method","effect_condition")) {
  stopifnot(all(r[[col]] == d[[col]][m]))
}
cat("Model rows", nrow(r), "data IDs", nrow(d), "n_obs vs diagnostic valid row differences",
    sum(r$n_obs != d$n_rows_valid[m]), "\n")
stopifnot(abs(r[model == "rmanova" & sample_size == 1 & strip_method == "none" &
                  outlier == "mad_2" & transformation == "no_log_rt", main_t_stat] - mad_F) < 1e-6)
r[, usable_p := numerically_usable & is.finite(main_p_value) & between(main_p_value, 0, 1)]
r[, reject := usable_p & main_p_value < a$alpha]
print(r[, .(rows = .N, usable = sum(usable_p), significant = sum(reject),
            missing_p_usable = sum(numerically_usable & !usable_p)), by = effect_condition])
health <- r[, .(total = .N, usable = sum(usable_p), significant = sum(reject),
                errors = sum(error), singular_full = sum(full_is_singular, na.rm = TRUE),
                singular_null = sum(null_is_singular, na.rm = TRUE),
                full_ok = sum(!error & full_converged & !full_is_singular & is.finite(main_p_value)),
                lost_to_comparator = sum(!error & full_converged & !full_is_singular &
                                           is.finite(main_p_value) & !null_converged)),
            keyby = .(model, strip_method, transformation)]
# For this export only, give singularity priority for a disjoint display.
# The remaining flags are message-based and cannot identify optimizer failures.
stopifnot(!any(r$error), !anyNA(r$full_is_singular), !anyNA(r$full_converged),
          !anyNA(r$null_converged), !any(r$numerically_usable & !r$usable_p),
          !any(r$usable_p & r$full_is_singular))
health[, other_full_flag := total - errors - singular_full - usable - lost_to_comparator]
stopifnot(all(health$other_full_flag >= 0),
          all(health$full_ok == health$usable + health$lost_to_comparator))
print(health[model == "lmm_full_slope"])
print(health[, .(singular_full = sum(singular_full), lost_to_comparator = sum(lost_to_comparator)),
             by = .(observed = strip_method == "none")])
save_table(health, "model_health")
print(r[model != "rmanova", .(rows = .N, significant_LR = sum(LR_p < a$alpha, na.rm = TRUE)),
        by = .(LR_df, effect_condition)])
print(read_csv(file.path(latest,"nullification_failure_aware_rates.csv"))[,
      .(planned = sum(n_planned), singular = sum(singular), non_converged = sum(non_converged))])
rates <- r[model == "rmanova", .(total = .N, usable = sum(usable_p),
             significant = sum(reject), rate = sum(reject) / sum(usable_p), average_CSE = mean(mean_cse)),
           keyby = .(strip_method, transformation, nullification_verdict, outlier)]
save_table(rates, "rmanova_by_filter")
print(rates[strip_method == "additive_qmap" & transformation == "log_rt"])
coarse <- rates[, .(significant = sum(significant), usable = sum(usable),
                     rate = sum(significant) / sum(usable)),
                keyby = .(strip_method, transformation, nullification_verdict)]
save_table(coarse, "rmanova_by_verdict")
export <- read_csv(file.path(latest, "fpr_coarse.csv"))[model_type == "rmANOVA"]
export[, nullification_verdict := ifelse(interpretable_fpr_source, "interpretable_nullifier", "fails_preservation_gates")]
comparison <- merge(coarse[strip_method != "none"], export,
                    by = c("strip_method","transformation","nullification_verdict"))
stopifnot(nrow(comparison) == nrow(export), nrow(comparison) == nrow(coarse[strip_method != "none"]),
          all(comparison$significant == comparison$false_positives),
          all(comparison$usable == comparison$n), all(abs(comparison$rate - comparison$FPR) < 1e-10))
anchor <- r[model == "rmanova" & sample_size == 1 & outlier == "none",
            .(strip_method, transformation, n_obs, n_participants, mean_cse, main_t_stat,
              main_p_value, nullification_verdict)][order(strip_method, transformation)]
print(anchor)
save_table(anchor, "full_sample_rmanova")
for (scale_name in c("raw","ln")) {
  label <- if (scale_name == "raw") "no_log_rt" else "log_rt"
  stopifnot(abs(anchor[strip_method == "none" & transformation == label, main_t_stat] -
                  effects[group == "pooled" & scale == scale_name, F_stat]) < 1e-6)
}
