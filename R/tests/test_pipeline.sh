#!/usr/bin/env bash
# End-to-end tests from an empty output root, including the SLURM job protocol.
set -euo pipefail
cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export TZ=UTC
./multiverse.sh test --output "$work/out" --alpha .01
./multiverse.sh test --output "$work/out" --alpha .01 --workers 2 --model-chunk-size 1
./multiverse.sh test --output "$work/out" --alpha .05
for run in "$work"/out/runs/*; do Rscript --vanilla bin/verify_run.R "$run"; done
Rscript --vanilla - "$work" <<'RS'
work <- commandArgs(TRUE)[1]
dirs <- list.dirs(file.path(work, "out/runs"), recursive = FALSE)
stopifnot(length(dirs) == 3, all(file.exists(file.path(dirs, "manifest.csv"))))
states <- lapply(file.path(dirs, "state.rds"), readRDS)
strict <- which(vapply(states, function(s) s$config$alpha == .01, TRUE))
warm <- which(vapply(states, function(s) s$config$n_workers == 2, TRUE))
executed <- function(i) {
  log <- read.csv(file.path(dirs[i], "execution.csv"))
  log$name[log$progress == "completed"]
}
stopifnot(identical(executed(warm), "dependency_preflight"),
          setequal(executed(setdiff(seq_along(dirs), strict)), c("dependency_preflight", "tables", "rendered")))
stopifnot(length(strict) == 2L, identical(states[[strict[1]]]$keys, states[[strict[2]]]$keys),
          length(unique(vapply(states, function(s) s$paths$targets, ""))) == 1L,
          length(unique(vapply(states, function(s) s$paths$models, ""))) == 1L,
          length(unique(vapply(states, function(s) s$paths$rendered, ""))) == 2L)
models <- file.path(dirs, "report/model_results.csv")
stopifnot(length(unique(tools::md5sum(models[strict]))) == 1L, nrow(read.csv(models[1])) == 4L)
x <- read.csv(models[strict[1]])
y <- read.csv(models[-strict])
stopifnot(identical(x$main_p_value, y$main_p_value), all(x$effect_ci_lower < y$effect_ci_lower))
# Simulate a broken cached chunk and check the launcher refuses it.
chunk <- list.files(states[[1]]$paths$models, "[.]parquet$", full.names = TRUE)[1]
cat("tampered", file = chunk, append = TRUE)
cfg <- yaml::read_yaml("pipeline.yaml")
cfg$modes$hpc <- cfg$modes$test
cfg$modes$hpc$sample_sizes <- 1
cfg$modes$hpc$effect_conditions <- c("present", "null_interaction")
cfg$modes$hpc$transformations <- c("log_rt", "no_log_rt")
cfg$modes$hpc$strip_methods <- "local_mean_residual"
cfg$modes$hpc$outlier_methods <- c("none", "sd_2.5")
cfg$modes$hpc$model_chunk_size <- 4L
cfg$slurm$array_limit <- 1L
for (m in c("lmm_intercept", "lmm_cong_slope", "lmm_full_slope")) cfg$models[[m]]$enabled <- FALSE
yaml::write_yaml(cfg, file.path(work, "test.yaml"))
RS
if ./multiverse.sh test --output "$work/out" --alpha .01 >"$work/log" 2>&1; then
  echo "Accepted a damaged cache" >&2
  exit 1
fi
grep -q 'Corrupted cache entry' "$work/log"
cat > "$work/sbatch" <<'MOCK'
#!/usr/bin/env bash
set -euo pipefail
count=1
wait_for_exit=false
while [[ "$1" == --* ]]; do
  case "$1" in
    --array=1-*) count=${1#--array=1-}; count=${count%%%*} ;;
    --wait) wait_for_exit=true ;;
  esac
  shift
done
"$wait_for_exit" || exit 2
for ((i=1; i<=count; i++)); do
  SLURM_ARRAY_TASK_ID=$i bash "$@"
done
MOCK
chmod +x "$work/sbatch"
PATH="$work:$PATH" ./multiverse.sh hpc --config "$work/test.yaml" --output "$work/canary" --canary --tables-only
for run in "$work"/canary/runs/*; do
  test ! -e "$run/report/index.html"
  Rscript --vanilla bin/render_run.R "$run" "$work/local"
  test -s "$work/local/report/index.html"
  cmp "$run/report/model_results.csv" "$work/local/report/model_results.csv"
done
PATH="$work:$PATH" ./multiverse.sh hpc --config "$work/test.yaml" --output "$work/mock" --null-scale log --prepare-only
Rscript --vanilla - "$work" <<'RS'
run <- list.dirs(file.path(commandArgs(TRUE)[1], "mock/runs"), recursive = FALSE)
trace <- read.csv(file.path(run, "execution.csv"))
stopifnot(length(run) == 1L, file.exists(file.path(run, "prepared.csv")),
          !file.exists(file.path(run, "manifest.csv")), !file.exists(file.path(run, "pending.rds")),
          setequal(trace$name[trace$progress == "completed"],
                   c("dependency_preflight", "cohort_receipt", "raw_data_path", "processed")))
RS
PATH="$work:$PATH" ./multiverse.sh hpc --config "$work/test.yaml" --output "$work/mock" --null-scale log
Rscript --vanilla - "$work" <<'RS'
run <- Sys.glob(file.path(commandArgs(TRUE)[1], "mock/runs/hpc-[[:xdigit:]]*"))
trace <- read.csv(file.path(run, "execution.csv"))
stopifnot(trace$progress[trace$name == "processed"] == "skipped")
jobs <- readRDS(file.path(run, "pending.rds"))
stopifnot(length(jobs) == 2L, all(lengths(jobs) == 4L))
r <- read.csv(file.path(run,"report/model_results.csv"))
stopifnot(nrow(r) == 8L, !anyDuplicated(r$branch_id), !any(r$error))
d <- read.csv(file.path(run,"report/diagnostics.csv"))
stopifnot(length(unique(d$id_hash)) == 1L, length(unique(d$row_hash)) == 1L)
RS
# Verify all generated pages, including multiple trimming rules.
for run in "$work"/mock/runs/hpc-[[:xdigit:]]*; do Rscript --vanilla bin/verify_run.R "$run"; done
# A lost completion record should schedule exactly that checkpoint. The
# controller must still publish the same report when the batch size changes.
Rscript --vanilla - "$work" <<'RS'
run <- Sys.glob(file.path(commandArgs(TRUE)[1], "mock/runs/hpc-[[:xdigit:]]*"))
state <- readRDS(file.path(run,"state.rds"))
receipt <- file.path(state$paths$models, "chunk-000003.parquet.complete")
stopifnot(file.rename(receipt, file.path(run, "interrupted.complete")))
RS
PATH="$work:$PATH" ./multiverse.sh hpc --config "$work/test.yaml" --output "$work/mock" --null-scale log --model-chunk-size 2
Rscript --vanilla - "$work" <<'RS'
runs <- Sys.glob(file.path(commandArgs(TRUE)[1], "mock/runs/hpc-[[:xdigit:]]*"))
jobs <- lapply(file.path(runs, "pending.rds"), readRDS)
stopifnot(any(vapply(jobs, identical, TRUE, list(3L))),
          length(unique(tools::md5sum(file.path(runs, "report/model_results.csv")))) == 1L)
RS

# Direct calibration can run without the executable.
PROCESS_BIN="$work/no-processor" ./multiverse.sh calibration --config "$work/test.yaml" --replicates 1 --output "$work/sim"
PROCESS_BIN="$work/no-processor" ./multiverse.sh calibration --config "$work/test.yaml" --replicates 1 --output "$work/sim" --alpha .01 --model-chunk-size 4
for run in "$work"/sim/runs/*; do Rscript --vanilla bin/verify_run.R "$run"; done
Rscript --vanilla - "$work" <<'RS'
runs <- list.dirs(file.path(commandArgs(TRUE)[1], "sim/runs"), recursive = FALSE)
states <- lapply(file.path(runs, "state.rds"), readRDS)
stopifnot(identical(states[[1]]$keys[["models"]], states[[2]]$keys[["models"]]),
          !identical(states[[1]]$keys[["rendered"]], states[[2]]$keys[["rendered"]]))
RS
