# Atlasz empirical submission

The production launcher started on **15 December 2026 at 00:24 CET**. It submitted Slurm controller **2803325** for the eight-fit empirical canary. The submission was pending for priority at 00:25. Later stages depend on successful checks. Use the live status command below for current progress. Running the launcher again could duplicate work.

## Status and reports

Run these commands from the local repository root with Atlasz SSH access. The status command reads the end of the launch log, any exit status and up to 15 scheduler entries. The final column is a provisional start time.

```sh
review/atlasz.sh status
```

In the project R environment, use either command after its corresponding run has verified. Both commands keep the remote files in place. The scripts reject an incomplete publication or an existing local output directory.

```sh
review/atlasz.sh canary
review/atlasz.sh empirical
```

Open `R/outputs/atlasz/<run-id>/report/index.html`. The printed path includes the actual run ID. A second argument specifies a fresh destination for another rendering. The [transfer procedure](../R/docs/hpc_runbook.md#rendering-on-a-workstation) brings back the report data and metadata. Participant contrasts remain private. The processed trial cache and model checkpoints stay on Atlasz.

## Production settings

The detached session `cse-production` runs `launch.sh` under `~/cc-mverse/R/launch-20261214/production` on Atlasz. It uses a private, checksummed source tree under `work` with the release processor built in job 2803287. Keep this tree unchanged during the run. The eligible input snapshot has 1,694 participants and 724,640 trials from five studies. Its SHA-256 matches the eligible file in the local focused run `focused-d2d9bf391`. The full raw study files were unnecessary for this run.

1. The canary tests the observed untrimmed raw response at 10% and 100% with all four models. It uses the same [optimizer policy](../R/docs/model_convergence_policy.md#cluster-stopping-rule) as production. The controller requests 12 hours, preprocessing 30 minutes and each worker six hours. Fit errors or no usable mixed models stop the launch.
2. The second preflight uses canary file sizes to estimate the full storage requirement. The broader [local estimate](LAUNCH.md) was about 552 GiB for processed Parquets. The filesystem check measures free space across users. A per-user quota could not be established.
3. Full preparation writes and verifies the 132,120 processed datasets. The empirical controller reuses these files and schedules 528,480 primary fits in 5,285 worker tasks across six successive arrays. The partition is `hpc2019`. Each worker requests 16 GiB. At most 300 worker tasks run at once. The 120-hour production controller limit includes the queue waits of child jobs.
4. The cluster verifies the analysis tables. Rendering uses the local graphics environment. A successful launcher writes `complete 0` to `exit-status`. For failures, inspect `launch.log`, `canary.log`, `measured-preflight.log`, `preparation.log`, `empirical.log` and the individual logs under `out/runs`. Follow the [recovery instructions](../R/docs/hpc_runbook.md#scheduling-and-recovery) before resuming.

## Validation and cleanup

Cleanup job 2803289 completed successfully. The retired paths are listed in `~/cc-mverse/R/launch-20261214/retired-paths.txt`. They include old processed files, generated output, logs, caches and build products. Source files, inputs and other projects were preserved. Job 2803313 was the initial canary. It was cancelled while pending so the tested optimizer policy could apply from the first empirical fit.

Synthetic controller 2803321 completed a real Slurm preprocessing job and two worker tasks. Seven of eight primary fits were usable and the remaining fit was singular. It skipped follow-ups. The downloaded tables produced a verified local report with 29 files under `R/outputs/atlasz/hpc-canary-758d2d7e917b`. This was a scheduler and rendering test with synthetic data.

Across the [24 full-slope pilot branches](tables/optimizer_pilot.csv), both versions returned singular fits with matching coefficients at the recorded precision. Skipping secondary models reduced total fits from 100 to 24 and reported optimizer evaluations from 38,247 to 10,137. The primary models needed at most 610 evaluations. None reached the 3,000-evaluation check. Forced-budget tests exercised that case separately. Elapsed times include competing local work. This selected subset cannot predict the speedup or the frequency of early stops across the whole grid.
