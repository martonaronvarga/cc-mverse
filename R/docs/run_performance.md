# Measuring pipeline reuse

Use a fresh output root for the first command and the same root for subsequent commands. Set `PROCESS_BIN` to an absolute path to exclude Cargo startup and compilation. These commands exercise local synthetic data and print the full scheduling plan without submitting any jobs.

```sh
root=$(mktemp -d)
time ./R/multiverse.sh test --output "$root"
time ./R/multiverse.sh test --output "$root" --workers 2 --model-chunk-size 1
time ./R/multiverse.sh test --output "$root" --alpha .01
time ./R/multiverse.sh hpc --dry-run
```

Read `execution.csv` in each printed run directory. Publication happens after the graph on every successful run. These are the expected completed targets for a verified cache.

| Change | Completed targets | Empirical targets skipped |
| --- | --- | ---: |
| Repeat, including a new worker count or batch size | `dependency_preflight` | 8 |
| New alpha | `dependency_preflight`, `tables`, `rendered` | 6 |
| Plot or HTML edit | `dependency_preflight`, `rendered` | 7 |

Calibration has four targets. A change to alpha reuses `simulations`. See [execution order and timings](pipeline_reproducibility.md) for what the timing fields include.

## Current verification

On the five-study pilot, a graphics change reran only preflight and rendering. Changing to one worker and a batch size of forty then skipped all eight reusable targets. Both reports retained byte-identical model CSVs across 96 planned fits. In a separate mock array, removing the completion record for one of eight checkpoints dispatched that checkpoint alone.

## Earlier local measurements

These measurements predate the separate numerical and graphics targets and the offline HTML report. The skip counts above describe the current graph.

A paired smoke check during development used the same prebuilt debug processor for both versions. The repeat changed the worker count. The full dry run built and validated the entire branch table. These are individual wall times on a shared host.

| Operation | Previous pipeline | During optimization |
| --- | ---: | ---: |
| Four synthetic fits, empty root | 12.3 s | 10.7 s |
| Repeat with two workers | 11.3 s | 4.6 s |
| Change alpha to 0.01 | 14.1 s | 6.6 s |
| Plan 528,480 fits on 132,120 datasets | 61.7 s | 4.2 s |

The branch table matched the previous generator in all columns and in row order. Both significance thresholds produced byte-identical model CSVs to their respective baselines.

The five-study pilot took 350.7 seconds from an empty root. The model stage took 271.6 seconds. Changing from two workers to one and from four to forty fits per task took 20.2 seconds with the populated cache. Six targets were skipped. All 96 model rows matched the previous pilot on every field except checkpoint assignment. All eight other report tables agreed. The later processor comparison found identical Parquet bytes for all 24 pilot datasets and for 80 outputs spanning all ten trimming choices, two scales, two draws and two effect conditions.

## Choosing the next run

- Keep the same output root and executable when evaluating another significance threshold. Use the report CSVs for inference.
- Use the dry run for array sizing. The full design groups up to five checkpoints of twenty fits per task and caps each array at the configured one-based index. See the [cluster runbook](hpc_runbook.md) for staged execution.
- Before a full submission, measure a representative subset that includes the largest participant fractions and the maximal random-effects model. Check peak worker memory, bytes per dataset and time per checkpoint. The pilot has only 30 participants and cannot predict full-cohort fit times.
- On a complete cache, the controller still verifies the contents of the Parquet files. Shared storage throughput can dominate this pass. Keep the output root on a filesystem accessible to every job.
