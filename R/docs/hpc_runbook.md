# Starting the empirical multiverse

Use one shared project checkout, a shared output root and a single processor binary visible at the same paths on submission and compute hosts. The default design has 1,101 draws, 132,120 processed datasets and 528,480 primary fits. Mixed models also run ML comparators and can trigger fallback fits. The [launch review](../../review/LAUNCH.md) records the current local evidence.

For the December submission see the [Atlasz launch record](../../review/ATLASZ.md) before starting another job. The cluster profile uses a [boundary check at 3,000 optimizer evaluations](model_convergence_policy.md#cluster-stopping-rule).

## Rendering on a workstation

Add `--tables-only` to each cluster invocation below, including preflight, when the compute hosts lack graphics support. This skips the graphics target and its package checks. The cluster saves estimates in Parquet checkpoints and publishes verified CSVs, including model results, diagnostics and the plot inputs. It does not retain one fitted R model per branch.

Once verification succeeds, run the following from the local repository root in the project R environment. Substitute the absolute path printed after `Run directory` and choose a new destination.

```sh
R/bin/fetch_report.sh atlasz:/absolute/path/to/finished/run R/outputs/atlasz/report-01
```

The script uses SSH and rsync to fetch the manifest, run metadata, branch plan and published tables. Participant contrasts and source paths can be identifying. Keep the report private. Trial data, caches and R objects stay on the cluster. The local renderer checks table sizes and SHA-256 digests, builds PDF, PNG and HTML files, records rendering versions in `local_render.csv` and verifies the new manifest. Open `report/index.html` in the destination. For a transfer already on disk use `Rscript --vanilla R/bin/render_run.R TABLES_DIRECTORY NEW_OUTPUT_DIRECTORY`.

## 1. Check the submission host

From the repository root, enter the R and Rust environment and set an absolute path for the processor built from the current source and lockfile. With `PROCESS_BIN` unset the launcher builds it with Cargo. The optional deployment helper excludes data and outputs. Provision the private data separately.

```sh
export PROCESS_BIN=/shared/bin/process
export OUT=/shared/cse/v2
./R/multiverse.sh hpc --dry-run
./R/multiverse.sh hpc --preflight --output "$OUT"
```

A dry run prints the plan without building the processor or submitting jobs. Preflight checks input availability, runtime, processor CLI, scheduler client, stage locks, cache checksums and the output filesystem. It writes a small CSV in the selected output root and exits nonzero on failures. It does not submit jobs. On an existing grid the integrity check can read hundreds of GiB.

Confirm the project quota, inodes, partition, nested job submission and array limits with the site. Free space reported by `df` may exceed the quota. The current planning estimate is about **552 GiB for processed Parquets alone**. Allow additional room for variation in compression, provenance, checkpoint files, reports, scratch space and other users. A practical starting allocation is 750 GiB or more with at least 250,000 free file entries. These are planning allowances. Verify them on the target filesystem.

If you have a completed full-cohort run on the same host, supply its directory to measure storage. A run with all generators on both scales gives better estimates than a canary. The five-study variation check below uses the full cohort with a participant contrast only. It runs locally on the host that invokes it, so use an allocated compute session.

```sh
Rscript --vanilla R/bin/run_launch_checks.R variation --output "$OUT"
./R/multiverse.sh hpc --preflight --output "$OUT" --estimate-from "$REFERENCE_RUN"
```

Set `REFERENCE_RUN` to the printed run directory. The estimate uses the verified, untrimmed Parquet bytes by method and scale, weighted by planned sample fractions. It uses the reference average when a method or response is missing and reports the count. It rejects a different input cohort or generation scale. The full grid keeps the same seed across arms. Preserve the executable, configuration and source tree during every run.

## 2. Measure the smallest and largest samples on the cluster

```sh
./R/multiverse.sh hpc --canary --dry-run
./R/multiverse.sh hpc --canary --output "$OUT"
```

The second command submits work. The default canary tests the observed, untrimmed raw response at 10% and 100% of the eligible cohort. One worker per dataset fits all four models and the launcher independently verifies the report. Check `report/fit_health.csv` and `report/model_results.csv`. A fit exception fails the canary. Singularity and nonconvergence remain visible and trigger a warning. A completed canary establishes that these branches can execute. It cannot certify the other generators, trimming rules or batch sizes.

Read the worker logs for elapsed fit time and Linux process peak memory. Also use the site's accounting for peak memory and wall time, including the controller and Rust jobs. The default 2 GiB worker request is unvalidated for maximal full-cohort models. Increase it as needed with room for multiple checkpoints per task. The first canary must actually fit the models to provide resource measurements. A warm run can skip that work. A canary has a separate processed design and shares cohort and input stages with the full grid.

## 3. Prepare the full grid and then fit it

Only start this step after checking capacity and the canary. Both commands submit jobs.

```sh
./R/multiverse.sh hpc --prepare-only --output "$OUT"
./R/multiverse.sh hpc --output "$OUT" --verify
```

Preparation stops after processing, membership validation and checksumming. It produces `prepared.csv` and `execution.csv` with no model array or final report. The regular invocation verifies and reuses the same processed stage, then runs the remaining graph and independently verifies the published run. To run both stages in one invocation, use the regular command alone.

The launcher waits for a controller job. The controller waits for any Rust job and worker arrays. Its allocation must cover queue waits, diagnostics, all arrays and publication, even when individual worker limits are shorter. The site default partition applies unless configured. Jobs inherit the launcher environment. Workers check source hashes and R package versions before work.

## Scheduling and recovery

Set `slurm.array_limit` to the largest one-based task index allowed by the site. The default limits each array to 999 tasks. An empty production cache needs 26,424 checkpoints in 5,285 worker tasks across six successive arrays. Each array restarts numbering at one. An offset maps its local task ID into the pending job list. `--workers` caps simultaneous tasks and `--model-chunk-size` sets the target number of fits per task, rounded down to whole checkpoints with a minimum of one checkpoint. A large-grid checkpoint contains five datasets and all their models.

On failure, inspect `controller-*.log`, `rust-*.log`, `worker-*.log` and the scheduler. After all jobs have stopped, repeat the same command with the same root. Completed model checkpoints survive a change in batching, concurrency or array limits. Processing requires a complete stage receipt. An interrupted Rust stage without one is rebuilt.

A hard kill can leave `.active` markers. Verify that the named controller and **all** its child jobs have stopped before archiving markers. Releasing a live lock risks concurrent cache writes.

```sh
Rscript --vanilla R/bin/archive_run_locks.R "$INTERRUPTED_RUN"
```

This moves only that run's markers to `archived-locks/` inside the interrupted run. It preserves the receipts and results. Recheck preflight. If checksum validation detects corruption, investigate the storage problem and use `--overwrite` for a separate generation if space permits. A new generation can require another full allocation.
