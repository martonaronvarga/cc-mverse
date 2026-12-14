# Congruency sequence effects across five studies

This ELTE PPK TDK project compares participant contrasts and mixed models across reaction-time preprocessing choices. It separates detection on empirical data from calibration on independent simulated datasets.

## Start here

Use the repository root and the development shell in `flake/`. A recent Rust toolchain with the 2024 edition and the packages listed in [runtime.R](R/functions/runtime.R) also work on PATH. The launcher builds the locked processor with Cargo unless `PROCESS_BIN` specifies an executable.

```sh
nix develop ./flake
./R/multiverse.sh test
./R/multiverse.sh pilot
./R/multiverse.sh calibration --dry-run
./R/multiverse.sh hpc --dry-run
```

The test generates data locally. The pilot requires five private CSVs in `R/data/raw`. Paths passed to the launcher are relative to `R/` or absolute. Run `./R/multiverse.sh --help` for options.

Each successful analysis writes a separate directory in `R/outputs/v2/runs`. Open **`report/index.html`** for the figures and linked tables. Check `execution.csv` to see which targets ran or were skipped and `manifest.csv` for file checksums. Raw files, caches, participant identifiers and individual estimates are private. The June exports and manuscript drafts remain historical records.

* [Usage and verification](R/docs/quick_start.md)
* [Reading the reports](R/docs/report_guide.md)
* [Measuring reuse and run times](R/docs/run_performance.md)
* [Full-cohort variation, null calibration and launch assessment](review/LAUNCH.md)
* [Reproducibility and cache design](R/docs/pipeline_reproducibility.md)
* [Cluster execution](R/docs/hpc_runbook.md)
* [Atlasz submission and local rendering](review/ATLASZ.md)
* [Inference and failure accounting](R/docs/model_convergence_policy.md)
* [Nullification checks](R/docs/nullification_pass_fail_thresholds.md)
* [Calibration design](R/docs/statistical_operating_characteristics_plan.md)
* [Rebuilt cohort and pilot results](review/IMPLEMENTATION.md)
* [Audit of the historical export](review/README.md)

## Contributors

- Marton A. Varga
- Boglarka Ludmany
- Dr. Miklos Bognar
