# Pipeline state and reproducibility

Run `./R/multiverse.sh MODE` again with the same output root to resume. Each invocation gets a fresh run directory and publication manifest. The targets store persists in `cache/targets` under the output root. Empirical runs share a store for a processed design. Calibration runs share a store for a simulation and model specification. Earlier v2 fits with matching stage keys remain reusable when the reporting code changes.

## What changes trigger work

| Change | Stages that need new results |
| --- | --- |
| Workers, log level or worker batch size | Only verification and publication on a complete cache |
| Figure styling, labels or HTML | Figures and HTML |
| Numerical reporting code | Analysis tables, figures and HTML |
| Alpha | Confidence intervals, decisions, summaries and plots for that alpha |
| Formula, optimizer or enabled models | Model checkpoints and report |
| Diagnostic calculations | Diagnostics and report |
| Processor binary, null scale or sampled data grid | Processing, model checkpoints, diagnostics and report |
| Pilot size or seed | Participant selection and downstream work. The indexed empirical cohort is reusable |
| Raw study bytes or disagreement policy | Cohort reconstruction and downstream work |

The full inventory of source and executable hashes, runtime versions and resolved configuration lives in each run. Stage keys include the applicable inputs. Direct, untrimmed calibration uses R alone and skips the processor build. Calibration checkpoints include the simulation design and seeds. Empirical checkpoints exclude unrelated calibration settings.

The model checkpoint contains estimates, standard errors, degrees of freedom, p-values and fit health. A valid primary fit has status `usable` until the report applies the requested alpha. Read the published model CSV for decisions and confidence intervals.

## Execution order

1. The launcher resolves the grid. A dry run ends here. A real run saves the branch specifications and, for calibration, one simulation plan with the seeds.
2. The controller locks the shared stages. The `dependency_preflight` target always checks the cache. Subsequent tasks under this lock can reuse the verified checkpoint receipts.
3. For empirical data, cohort construction and input selection feed processing. A `--prepare-only` run stops here and writes a preparation receipt. Model fitting and diagnostics both depend on processed data. The `descriptives` target keeps participant contrasts, matched study comparisons and any additional full-population generator checks independent of alpha. Calibration uses `simulations` instead of these empirical stages.
4. The `tables` target applies alpha and computes numerical summaries. The `rendered` target reads only the resulting tables to generate figures and HTML. Each stage has its own receipt.
5. After a successful graph build the controller publishes a fresh copy under the same lock. It checks the SHA-256 hashes against the receipts, saves `execution.csv` and writes the manifest last. Publication runs even when every reusable target was skipped.

## Integrity and recovery

Targets tracks small receipt files. Preflight checks signed stage contents even on a warm run. Verification still reads the processed Parquet bytes and can be I/O intensive on a large grid. The controller splits large checksum lists across its CPU allocation. Interrupted work without a completion receipt can be retried. A damaged signed cache raises an error. Use `--overwrite` for a separate generation without touching the old cache.

For this invocation, use `execution.csv`. It gives the name, status and elapsed seconds of each target. Skipped targets have missing durations. A completed target may have found matching receipts without refitting anything. The controller log reports how many empirical chunks were pending. Timing the launcher also captures startup, graph scheduling and publication.

To inspect the shared store across invocations, run the following in R from the project root with the actual run directory.

```r
state <- readRDS(file.path(run_directory, "state.rds"))
timings <- targets::tar_meta(store = state$paths$targets, fields = c(name, seconds, time))
subset(timings, !is.na(seconds))
```

The store describes its most recent builds. The manifest in each run describes that publication.

## Sampling and outputs

The Rust processor constructs a sorted roster before the seeded shuffle, writes one list of IDs per draw, and reuses it across every effect. Sampling uses the ceiling of the requested fraction times the eligible participant count. A full sample contributes one draw. R checks expected data IDs, participant identities, source-row ordering and predictor labels. Rows can only disappear under trimming. The membership table and published diagnostics include pre-trimming hashes and before/after counts. Participants may appear in multiple dependent draws.

The run's resolved.yaml records build, source, input, configuration and package information. The branch and chunk CSVs specify exact membership. Model results include outcomes for failed fits. A publication manifest with file sizes and SHA-256 checksums appears only after report creation and validation. Paths in it point into the private workspace. Keep cache directories with the run if you need the underlying intermediate files.

The previous shared _config and outputs/analysis layout is historical. The compatibility utilities for June CSVs and files in attic describe that version. Use the v2 launcher and reports for new analyses.
