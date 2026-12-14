# Reproduce an analysis

Run these commands from the repository root. Start in the development shell with `nix develop ./flake` or activate a compatible R and Rust environment. The first Cargo build needs access to the locked crates or a populated cache. Use `CARGO_BUILD_JOBS=2 CARGO_PROFILE_DEV_DEBUG=0` on memory-limited machines. Set `PROCESS_BIN` to an absolute path for an already built processor and `RSCRIPT` for a custom R executable.

| Command after `./R/multiverse.sh` | Purpose |
| --- | --- |
| `test` | Generate 32 participants with 80 trials each. Analyze a half sample with all four models on log RT. |
| `pilot` | Rebuild all studies, select up to six eligible participants per study, then run all five stripping methods and the observed control at two fractions on both scales. |
| `focused` | Analyze the entire eligible cohort with two trimming rules and two stripping methods. |
| `resampling_pilot` | Run 50 draws per fractional sample size. Draws share the same finite pool. |
| `calibration --replicates 2` | Check independent replicates on the configured simulation grid. Use the full 2,000 replicates per scenario for production. |
| `local --workers 4` | Run the full empirical grid locally. Plan storage for 132,120 Parquets and time for 528,480 fits. |
| `hpc --dry-run` | Check the grid and print submissions without scheduling jobs. |
| `hpc --preflight` | Check the submission host and cache without submitting. Use `--estimate-from RUN_DIRECTORY` to project storage. |
| `hpc --canary` | Submit a cluster check with the smallest and largest planned fractions, all models and one observed untrimmed response. |
| `hpc --prepare-only` | Submit the data stages of the entire grid. Allow space for all processed files. |

Before full production, read the [launch results](../../review/LAUNCH.md) and follow the [cluster runbook](hpc_runbook.md). Use `--verify` to verify a completed report automatically. The canary includes this check.

The five filenames are in [data_construction.R](../functions/data_construction.R). The constructor records original source rows, block starts and lag disagreements before eligibility filters. Zeng uses the supplied first-trial marker. Zhang uses pauses and combines low and high conflict for the primary contrast. Yang uses the five-event spacing between probes and practice transitions. The parser records nine-field Yang setup rows without task fields separately. Prime–probe and flanker retain source previous congruency and use previous correctness from the recorded sequence. Boundaries within these two exports are uncertain. Use `--exclude-disagreements` to repeat eligibility after excluding mismatches between supplied labels and recorded predecessors.

To analyze an existing eligible indexed CSV, use `--raw-csv /absolute/path.csv`. Required columns are participant_id, trial_index, cong, prev_cong and rt. Supply study, source_row and block_index when available. Rows must be ordered within participants, codes must be ±1, RT must be finite and positive in ms, and each participant must have four cells. Trimming later may remove entire cells. The four main analyses stay separate.

The default mode without arguments is a synthetic test. YAML supplies all axes, mode settings override the general sections, and CLI settings take precedence. Change `--alpha`, `--null-scale raw|log`, `--workers`, `--model-chunk-size`, `--config`, `--output` or `--log-level` as needed. Set `models.participant_fe.enabled` to true for the optional participant fixed-effect regression.

Repeat the command with the same output root for [incremental reuse](pipeline_reproducibility.md). Changing alpha recalculates decisions and intervals from cached fits. Worker count and batch size can change between attempts. For a separate fresh generation, use `--overwrite`. The R dependencies include `openssl` for streaming SHA-256 checksums, `htmltools` for the offline report and `ragg` for PNG output. For vector PDFs use an R build with Cairo and the Liberation Sans font. The development shell specifies these packages and fonts.

## Checks

```sh
Rscript --vanilla R/bin/run_local_smoke_checks.R
python3 R/tests/test_pipeline_static.py
cargo fmt --manifest-path R/rust/Cargo.toml --check
cargo test --locked --manifest-path R/rust/Cargo.toml
bash R/tests/test_pipeline.sh
```

The last script runs the actual controller and workers against a temporary mock of sbatch. It checks warm reuse, alpha changes, cache tamper rejection and an eight-branch array. The Rust suite includes a base R cross-check when Rscript is available.

## Read and verify a report

Open the printed `report/index.html` locally. The [report guide](report_guide.md) describes the comparisons, units and denominators. Use `execution.csv` in the run directory to check reuse. The verifier needs the original run and the cache files referenced by its manifest.

Run `Rscript R/bin/verify_run.R RUN_DIRECTORY` with the printed directory path. This reopens the manifest, verifies file checksums and report links, reconciles the planned and realized fits by design cell, and cross-checks the repeated-measures statistics. For a primary five-study pilot, `Rscript review/check_v2.R RUN_DIRECTORY` independently reconstructs eligibility and the previous-label sensitivity. It writes aggregate study summaries in review/.

See [run timings and benchmarking commands](run_performance.md) for a repeatable comparison.
