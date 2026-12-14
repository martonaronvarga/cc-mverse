#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()
source("functions/pipeline_readiness.R")
fails <- function(x) inherits(try(x, silent = TRUE), "try-error")

cfg <- load_config("hpc")
validate_slurm(cfg)
waves <- array_waves(cfg, 5285L)
stopifnot(nrow(waves) == 6L, max(waves$tasks) == 999, tail(waves$tasks, 1) == 290,
          all(unlist(Map(function(start, n) start + seq_len(n), waves$offset, waves$tasks)) == 1:5285))
canary <- canary_config(cfg)
branches <- generate_all_branches(canary)
stopifnot(nrow(branches) == 8L, identical(unique(branches$sample_size), c(.1, 1)),
          all(branches$subsample_id == 1L), identical(cfg$models, canary$models),
          all(branches$effect_condition == "present"), all(branches$outlier == "none"))
cfg$slurm$array_limit <- 0L
stopifnot(fails(validate_slurm(cfg)), fails(parse_cli(c("calibration", "--canary"))),
          fails(parse_cli(c("hpc", "--estimate-from", "some-run"))),
          fails(parse_cli(c("local", "--dry-run", "--preflight"))))

design <- distinct(branches, data_id, .keep_all = TRUE)
reference <- filter(design, sample_size == 1)
reference$bytes <- 100
estimate <- project_parquets(design, reference)
stopifnot(abs(estimate$bytes - 110) < 1e-8, estimate$approximate == 0L,
          fails(project_parquets(design, bind_rows(reference, reference))))
design$transformation[1] <- "log_rt"
stopifnot(project_parquets(design, reference)$approximate == 1L)
cfg <- load_config("test")
path <- tempfile("preflight-")
dir.create(path)
report <- check_launch(cfg, generate_all_branches(cfg), path)
stopifnot(!any(report$status == "fail"), !dir.exists(file.path(path, "cache")),
          !dir.exists(file.path(path, "runs")), length(list.files(path, "[.]csv$")) == 1L)
cfg$use_simulated_data <- FALSE
cfg$rebuild <- FALSE
cfg$raw_csv <- file.path(path, "missing.csv")
bad <- check_launch(cfg, generate_all_branches(cfg), path)
stopifnot(bad$status[bad$check == "input"] == "fail")

# A stale run may share upstream paths with a different controller.
run <- file.path(path, "runs", "lost")
dir.create(run, recursive = TRUE)
keys <- c(input = "a", processed = "b")
saveRDS(list(paths = list(run = run), keys = keys), file.path(run, "state.rds"))
locks <- file.path(path, "cache", names(keys), keys, ".active")
for (lock in locks) dir.create(lock, recursive = TRUE)
writeLines(run, file.path(locks[1], "run"))
writeLines("other", file.path(locks[2], "run"))
run_checked(file.path(R.home("bin"), "Rscript"), c("--vanilla", "bin/archive_run_locks.R", run))
stopifnot(file.exists(file.path(run, "archived-locks/input/run")), !dir.exists(locks[1]),
          readLines(file.path(locks[2], "run")) == "other")
cat("PASS launch preflight, canary, SLURM arrays and storage estimation\n")
