# Reading a run

Open `report/index.html` in the run directory printed by the launcher. Each figure links to its vector PDF. The page uses local PNGs and links to the CSVs, including the plan one directory up. Keep the run private. Participant files and paths may identify people or data sources.

For a `--tables-only` run, [render the report locally](hpc_runbook.md#rendering-on-a-workstation). Review the [cluster stopping rule](model_convergence_policy.md#cluster-stopping-rule) when interpreting missing tests and skipped diagnostics.

## Empirical results

Start with the study estimates and fit outcomes. Then expand a trimming rule and compare choices on the same response scale and sample fraction. Raw effects are in milliseconds. Log effects are differences of natural logs. A fraction of 100% in a pilot means the entire selected pilot.

| Question | File under `report/` | How to read it |
| --- | --- | --- |
| How large is the interaction before optional trimming? | `study_estimates.csv` | Study means, participant-weighted mean, equal-study mean and leave-one-study-out means. In an `omitted` row the named study was left out. |
| How representative is the pilot? | `full_cohort_estimates.csv` | When available, compare the full eligible cohort with the sampled pilot. Their participants overlap and the plotted axes can differ. |
| How often did the primary analysis work? | `fit_health.csv`, `model_results.csv` | Inspect singularity, nonconvergence and errors first. ML comparators and fallback fits are separate diagnostics. |
| How often was the interaction detected? | `detection_rates.csv` | The heatmap divides significant primary fits by all planned fits. An x marks zero usable fits. The conditional rate divides by usable fits and is missing when that count is zero. |
| How stable are effect estimates? | `effect_estimates.csv` | Medians and 10th to 90th percentiles across usable draws. Overlapping draws make these descriptive ranges. A single draw has no whisker. |
| Do models disagree on the same data? | `paired_models.csv` | Compare each model with the participant contrast on the same `data_id`. Only pairs with two usable fits enter sign agreement and decision differences. Subtract the reference from the other model. |
| What did stripping change? | `generator_changes.csv` | Each row matches the observed fraction, draw, scale and trimming rule. The roster and ordered pre-trimming rows must agree. Check the change in mean and complete participants alongside the ratio of participant SDs. A zero reference SD leaves the ratio undefined. |
| Did individual differences survive? | `study_variation.csv` | For each whole-population comparison, match participants who have all four cells in both arms. The ratio divides the generated SD by the observed SD on that intersection. Spearman correlation measures preservation of the participants' rank order. Read the study rows alongside the pooled row. |
| What remains after stripping? | `parent_diagnostics.csv`, `residual_summary.csv` | Check the mean and variation on the untrimmed parent first. Then examine residual interactions across processed draws. A near-zero mean can coexist with a large loss of participant variation. |
| Which data were available? | `attrition.csv`, `diagnostics.csv` | Compare trial and participant counts before and after trimming. A retained participant can still lack a cell needed for the contrast. |

Optional comparisons appear when the design contains the required reference. For each participant, sum the two cell means where current and previous congruency match, then subtract the two cell means where they differ. Participants with all four cells contribute equally. See the [inference rules](model_convergence_policy.md) and [preservation checks](nullification_pass_fail_thresholds.md).

The study variation plot shows untrimmed data on the generation scale. The table also includes other scales and trimming rules when available. Constant contrasts leave correlation undefined. The SD of measured contrasts includes trial noise. The exploratory preservation checks do not include either participant SD or rank correlation.

## Independent simulations

Use `simulation_plan.csv` for the seeds and known effects, `report/replicates.csv` for individual results and `report/calibration.csv` for scenario summaries. Only the unmodified, untrimmed reference on the generating scale supports claims about Type I error, power, bias, RMSE and coverage. The rejection plot includes all planned replicates. The coverage plot conditions on usable fits. Both display pointwise 95% Wilson intervals. A small run can check the workflow but gives little precision for rates. See the [calibration design](statistical_operating_characteristics_plan.md).

## Reuse and verification

Read `execution.csv` to see which targets ran. Check `resolved.yaml` for the settings and `manifest.csv` for the file inventory. From the repository root, replace `RUN_DIRECTORY` with the printed path.

```sh
Rscript --vanilla R/bin/verify_run.R RUN_DIRECTORY
```

See the [quick start](quick_start.md) for run modes and [execution order](pipeline_reproducibility.md) for cache behavior.
