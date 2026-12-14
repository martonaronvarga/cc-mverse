# Empirical launch assessment

**14 December 2026** · [Cluster runbook](../R/docs/hpc_runbook.md) · [Earlier pilot](IMPLEMENTATION.md) · [Reading the reports](../R/docs/report_guide.md)

## Launch decision

**15 December update.** The [Atlasz launch record](ATLASZ.md) supersedes the local readiness recommendation below and provides the status and local rendering commands.

Proceed to the two-dataset cluster canary once the submission host passes preflight. The full empirical design needs more storage than the development machine has available. The cluster's full-cohort peak memory and runtime remain unmeasured. Use the same binary and output root for the full preparation and fitting commands.

The production design is unchanged. Keep all four primary models, all five stripping methods and the observed control. Designate the participant contrast as the reference when presenting paired comparisons. Show singularity and failures with the detection rates. Use independent simulations for statements about Type I error or power.

## Independent null calibration

The screen varied the response scale, the generating interaction SD and the AR(1) noise parameter. Each dataset contained 40 participants with 80 trials each. The configured interaction SD of 20 corresponds to 20 ms or 0.04 log units. Each cell below is the number of significant participant contrasts out of 250 independent datasets at alpha 0.05. All 2,000 primary fits were usable.

| Interaction SD setting | AR parameter | Raw RT | Log RT |
| ---: | ---: | ---: | ---: |
| 0 | 0 | 24 (9.6%) | 11 (4.4%) |
| 0 | 0.4 | 9 (3.6%) | 9 (3.6%) |
| 20 | 0 | 9 (3.6%) | 13 (5.2%) |
| 20 | 0.4 | 15 (6.0%) | 12 (4.8%) |

The raw RT cell with zero interaction SD and zero serial correlation stood out. Its pointwise 95% Wilson interval was 6.54% to 13.89%. We selected that cell after inspecting the eight results and repeated it with 2,000 fresh seeds. The repeat yielded **87/2,000 (4.35%)**, with a 95% Wilson interval of **3.54% to 5.33%** and 95.65% fitted-interval coverage. The high initial rate did not persist. Keep the two estimates separate because the follow-up was selected from the screen.

A separate check used eight fresh datasets per scenario with all four models fitted to each dataset. The participant contrast and random-intercept model were usable in all 64 datasets, the congruency-slope model in 61 and the full-slope model in 10. The full-slope model was singular in 30 of 32 datasets with zero interaction SD and 24 of 32 with the larger SD. This is a fit-reliability warning for small samples. Eight observations per scenario give little precision for model-specific error rates. The full production calibration, including nonzero effects, remains a separate analysis.

## Full-cohort variation

The focused check used all 1,694 eligible participants and 724,640 trials from five studies. It crossed six constructions, both response scales and two trimming rules, with a participant contrast on each dataset. These are repeated analyses of the same cohort.

On raw RT before trimming the observed mean was −17.12 ms and the SD of participant contrasts was 47.97 ms. The SD ratio compares measured contrasts in the same participants. Rank correlation is Spearman's correlation with their observed contrasts. The [study plot](study_variation.pdf) and [paired table](tables/study_variation.csv) show the breakdown by study.

| Construction | Mean in ms | SD in ms | SD ratio | Rank correlation | Existing checks |
| --- | ---: | ---: | ---: | ---: | --- |
| Shuffle | −0.269 | 51.55 | 1.075 | 0.016 | Failed |
| Stationary quantile mapping | 0.016 | 1.09 | 0.023 | −0.032 | Passed |
| Local quantile mapping | −0.069 | 7.55 | 0.157 | 0.146 | Passed |
| Local mean residual | −0.096 | 7.13 | 0.149 | 0.077 | Passed |
| Local median residual | 0.547 | 36.61 | 0.763 | 0.380 | Passed |

Four constructions passed the [existing exploratory checks](../R/docs/nullification_pass_fail_thresholds.md). Those checks omit participant spread and rank order. Stationary mapping retained only 0.9% to 2.9% of the observed SD within individual studies. Of the four passing methods, local median residuals retained the most spread and the strongest rank association. Even that association was modest. Shuffle preserved roughly the pooled SD but changed lag-one autocorrelation and the average trial slope beyond the specified tolerances. The SD includes measurement error and cannot isolate latent heterogeneity.

With 2.5 SD trimming, 1,692 participants had complete cells in both arms of each comparison. The raw local mean residual SD ratio rose from 0.149 to 0.804. This makes the trimming interaction a priority for the full analysis. The processor shifted nonpositive minima to 1 ms for two participants under each local residual method. Such shifts preserve raw within-person contrasts before trimming and can affect log contrasts or threshold-based filtering.

All 24 contrast fits were usable. All four observed analyses detected the interaction. The only three detections among the 20 modified analyses were on log RT after raw-scale quantile mapping, twice without trimming and once after trimming. These results illustrate the sensitivity to analysis scale. They cannot establish Type I error. Keep generation and analysis scales explicit and examine the raw and log estimates separately.

## Resources and verification

The storage projection scales the 12 full, untrimmed files by the planned sample fractions and ten trimming rules. That gives about **552 GiB** before metadata, checkpoints, logs and reports. Compression, trimming and actual participant counts vary. The development environment has no SLURM client. The scheduler check used a mock with real workers and the Rust processor. It covered a canary, separate preparation, reuse of the prepared stage, two successive one-task arrays, recovery of one missing checkpoint and rejection of a damaged cache.

The local variation run used a prebuilt debug processor. An interruption after preprocessing left the processed stage intact. After confirming that the run had stopped, we archived its markers and verified the files. The retry reused all 24 Parquets. The updated diagnostic calculation matched the 15 complete comparisons available from the interrupted run to a numerical tolerance of 1e-10.

## Reproduce the checks

Use the repository root in the project environment. Each command runs the controller, writes a new run directory and verifies its published report. The three simulation designs use disjoint seed ranges. Only the variation check needs the five private studies and Rust.

```sh
Rscript --vanilla R/bin/run_launch_checks.R null
Rscript --vanilla R/bin/run_launch_checks.R confirm
Rscript --vanilla R/bin/run_launch_checks.R joint
Rscript --vanilla R/bin/run_launch_checks.R variation
```

The check profiles derive from `R/pipeline.yaml` and leave it unchanged. The preserved scientific settings are in each run's `resolved.yaml`. See the [runbook](../R/docs/hpc_runbook.md) for staging the production run.
