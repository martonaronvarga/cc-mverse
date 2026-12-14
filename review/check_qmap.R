#!/usr/bin/env Rscript
# Independent implementation for the eligible data, stationary additive map,
# no outlier filtering. Run check_results.R first. No pipeline files are modified.
suppressPackageStartupMessages(library(data.table))
setDTthreads(2L)
options(width = 145)
out <- "review/tables"
x <- fread("R/all_indexed.csv", select = c("study","participant_id","cong","prev_cong","rt"))
x[, rt := as.numeric(rt)]
stopifnot(x[, min(.N), by = .(participant_id, cong, prev_cong)][, min(V1)] >= 2L)
# Rust lib.rs uses the right-continuous ECDF when a cell has at least two rows.
x[, tau := frank(rt, ties.method = "max") / .N, by = .(participant_id, cong, prev_cong)]
grid <- seq(0, 1, length.out = 200)
q <- function(z) quantile(z, probs = grid, type = 8, names = FALSE)
map_one <- function(rt, cong, prev, tau) {
  grand <- q(rt)
  adj <- numeric(length(rt))
  falling <- logical(length(rt))
  for (c1 in c(-1,1)) for (c2 in c(-1,1)) {
    idx <- which(cong == c1 & prev == c2)
    values <- q(rt[cong == c1]) + q(rt[prev == c2]) - grand
    adj[idx] <- approx(grid, values, xout = tau[idx], ties = "ordered")$y
    falling[idx] <- any(diff(values) < -1e-8)
  }
  list(adj, falling)
}
x[, c("mapped","falling") := map_one(rt, cong, prev_cong, tau), by = participant_id]
cat("Decreasing steps below -1e-8 in",
    uniqueN(x[falling == TRUE], by = c("participant_id","cong","prev_cong")), "of",
    4 * uniqueN(x$participant_id), "curves. Nonpositive mapped rows", sum(x$mapped <= 0), "\n")
setorder(x, participant_id, cong, prev_cong, rt)
flips <- x[, .(reverse = sum(diff(mapped) < -1e-8), biggest_drop = max(0, -diff(mapped))),
           by = .(participant_id, cong, prev_cong)]
reversals <- flips[, .(cells = .N, with_reversals = sum(reverse > 0),
                      adjacent_reversals = sum(reverse), largest_drop_ms = max(biggest_drop),
                      median_largest_drop_ms = median(biggest_drop))]
print(reversals)
fwrite(reversals, file.path(out, "qmap_reversals.csv"))
contrast <- function(data, column) {
  cells <- data[get(column) > 0, .(mu = mean(get(column)), ln = mean(log(get(column)))),
                by = .(participant_id, cong, prev_cong)]
  cells[, .(raw = sum(mu * cong * prev_cong), log = sum(ln * cong * prev_cong),
            complete = .N == 4), keyby = participant_id][complete == TRUE]
}
obs <- contrast(x,"rt")
mapped <- contrast(x,"mapped")
stopifnot(identical(obs$participant_id, mapped$participant_id))
anchor <- fread(file.path(out,"full_sample_rmanova.csv"))
summ <- function(data, method, scale) {
  y <- data[[scale]]
  lab <- if (scale == "raw") "no_log_rt" else "log_rt"
  reference <- anchor[strip_method == method & transformation == lab]
  stat <- mean(y)^2 * length(y) / var(y)
  stopifnot(nrow(reference) == 1, abs(stat - reference$main_t_stat) < 1e-6,
            abs(mean(y) - reference$mean_cse) < 1e-10)
  data.table(method, scale, n = length(y), average = mean(y), sd_between = sd(y),
             se = sd(y) / sqrt(length(y)), F_stat = stat, p = pf(stat,1,length(y)-1,lower.tail = FALSE))
}
summary_table <- rbindlist(lapply(c("raw","log"), function(s) {
  rbind(summ(obs, "none", s), summ(mapped,"additive_qmap", s))
}))
print(summary_table)
fwrite(summary_table, file.path(out, "qmap_check.csv"))

# Diagnostic experiment. Test the mean of scalar participant contrasts.
# Centering is exact for this empirical population. This is not a trial-level
# model or a calibration of the original mixed models. Each paired column
# uses the same IDs. The reference with replacement draws independently.
set.seed(20261214)
B <- 5000L
n <- nrow(obs)
yc <- obs$raw - mean(obs$raw)
experiment <- rbindlist(lapply(c(.1,.25,.5,.75,.9,1), function(fraction) {
  k <- ceiling(fraction*n)
  crit <- qt(.975, k-1)
  reject <- function(y) abs(mean(y)) * sqrt(k) > crit * sd(y)
  draws <- if (k == n) 1L else B
  counts <- rowSums(replicate(draws, {
    i <- sample.int(n, k, replace = FALSE)
    c(reject(yc[i]), reject(mapped$raw[i]), reject(mapped$log[i]))
  }, simplify = "matrix"))
  independent <- sum(replicate(B, reject(yc[sample.int(n, k, replace = TRUE)])))
  data.table(fraction, k, draws_without_replacement = draws,
             centered_raw = counts[1] / draws, mapped_raw = counts[2] / draws,
             mapped_log = counts[3] / draws, draws_with_replacement = B,
             centered_raw_with_replacement = independent / B)
}))
print(experiment)
fwrite(experiment, file.path(out, "sampling_experiment.csv"))
