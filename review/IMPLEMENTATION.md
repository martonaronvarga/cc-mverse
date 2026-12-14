# Rebuilt cohort and pipeline verification

**14 December 2026** · [Rebuilt cohort estimates](tables/rebuilt_cohort.csv) · [Study intervals](rebuilt_cohort.pdf) · [Reproduction guide](../R/docs/quick_start.md)

## Empirical finding

The mean participant interaction across the five included studies was **−17.12 ms** with a 95% t interval of **−19.41 to −14.84 ms**. All study means were negative. Equal weighting of the five study means gave −16.36 ms. Leaving one study out at a time gave −18.66 to −14.27 ms. These are descriptive estimates before optional trimming. Generalization beyond the included studies remains uncertain.

| Study | Eligible participants | Trials | Mean contrast in ms | 95% interval in ms |
| --- | ---: | ---: | ---: | ---: |
| Prime–probe | 509 | 179,998 | −23.77 | −26.51 to −21.03 |
| Flanker | 418 | 124,264 | −16.71 | −24.17 to −9.24 |
| Yang | 102 | 107,244 | −16.28 | −20.71 to −11.85 |
| Zhang | 287 | 148,011 | −13.29 | −16.71 to −9.87 |
| Zeng | 378 | 165,123 | −11.77 | −15.60 to −7.94 |
| **Pooled** | **1,694** | **724,640** | **−17.12** | **−19.41 to −14.84** |

The source exports yielded 952,441 indexed response or probe trials. The constructor retained 1,694 of 1,817 participant IDs. Using Zeng's recorded block starts changed the accuracy exclusions and removed seven more IDs and 3,669 trials relative to the historical export. The Yang export contained 17 short records with nine fields and no task information. These are recorded separately and excluded before probe selection.

The [independent reconstruction](check_v2.R) matched the primary eligible source rows. Dropping prior-label disagreements in prime–probe and flanker and rechecking cell balance removed 1,304 otherwise eligible trials. The pooled mean changed from −17.124 to −17.116 ms with the same participant count. Remaining uncertainty about missing events, block structure and stimulus history limits mechanistic conclusions.

## What the pilot tested

A seeded sample of six participants per study provided the pilot population. The full and half-population draws crossed both analysis scales, the observed condition, all five stripping methods and four models. The pilot estimates describe this small subset. The estimates in the table above use the entire eligible cohort.

One signed roster per draw now fixes participant identity across methods. Rust shuffles RT values in place. R checks identity, row order and coding before accepting any processed cache. Empirical generator checks use the whole untrimmed parent on its declared scale and four within-participant time bins. Missing required evidence prevents a pass. These checks never remove fitted branches.

The primary mixed-model test uses REML with Satterthwaite degrees of freedom. A separate ML comparison tests only the interaction. Each repeated-measures result uses complete participants and reports the signed estimate, uncertainty and F statistic. Both planned and usable denominators are exported. No sensitivity fit substitutes for the primary test.

All 96 planned fits produced primary outcome records. Of these, 72 were usable, including 12 significant and 60 nonsignificant results. The other 24 were singular maximal mixed models. All smaller primary models were usable. For the singular fits, 20 main-slope reductions and four random-intercept reductions were available as diagnostics. These never replaced a primary fit. The observed condition contributed 11 detections in 16 planned fits and the stripped conditions contributed one in 80. These counts describe the checked grid only.

Pairing each mixed model with the participant contrast on the same processed data gave 72 comparisons, of which 48 had two usable results. The four disagreements at alpha 0.05 came from two datasets. In the observed half sample on raw RT, the random-intercept and congruency-slope models detected the interaction while the participant contrast did not. In the full pilot after stationary quantile mapping on the log analysis scale, only the participant contrast detected it. Pooling totals would hide these reversals. The [report guide](../R/docs/report_guide.md) describes the paired table.

All 12 datasets per draw shared the same ordered source rows, with 7,970 trials for the 15-person draw and 16,388 for the 30-person draw. The full pilot population produced the following raw-scale diagnostics.

| Construction | Mean interaction in ms | Participant SD in ms | Example failed check |
| --- | ---: | ---: | --- |
| Observed | −24.52 | 34.71 | Reference |
| Shuffle | −6.93 | 47.92 | Residual mean |
| Stationary quantile mapping | 0.02 | 0.69 | 90th percentile |
| Local quantile mapping | −1.80 | 7.42 | Median quantile |
| Local mean residual | −2.07 | 8.13 | 90th percentile |
| Local median residual | 0.69 | 32.55 | 90th percentile |

None of the five constructions cleared every exploratory threshold in this small pilot. Stationary mapping reduced the mean almost to zero while also sharply reducing participant variation. A priority for the larger study is to distinguish mean removal from variance changes. A pilot threshold failure does not establish that the same check would fail in the full cohort.

## Independent simulations

A bounded calibration run used two replicates each for zero and −10 ms on the raw scale and zero and −0.02 on the log scale. Each replicate had 16 participants with 40 trials each, a participant interaction SD of 20 ms or 0.04 log units, and lag-one correlation parameter 0.4. The 32 fits yielded 20 usable and 12 singular primary results. A separate regression test included stripping and trimming on shared datasets.

The short calibration exercise verifies execution and arithmetic. Estimating error rates with useful precision requires the production replicates. The default [calibration design](../R/docs/statistical_operating_characteristics_plan.md) specifies 2,000 replicates in each of 24 scenarios.

## Reproduction and limits

The checks include 20 R scripts, 43 Rust tests, four Python checks, a working Nix development shell, a temporary clean synthetic run, a repeat with changed worker count, intentional cache corruption, and a simulated SLURM controller and two array workers. An additional fractional-only run exercised log-scale analysis after raw-scale generation and the optional participant fixed-effect model. The real scheduler was unavailable. The full empirical dry run resolved 528,480 fits over 132,120 processed datasets. Neither the full cluster run nor the 192,000-fit production simulation was executed.

For the empirical pilot, run the commands below from the repository root, replacing RUN_DIRECTORY with the directory printed by the launcher.

```sh
./R/multiverse.sh pilot
Rscript --vanilla R/bin/verify_run.R RUN_DIRECTORY
Rscript --vanilla review/check_v2.R RUN_DIRECTORY
```

To reproduce the bounded calibration run, use this R snippet at the repository root. It derives a temporary YAML configuration and leaves the production grid unchanged.

```r
cfg <- yaml::read_yaml("R/pipeline.yaml")
cfg$modes$calibration$n_participants <- 16L
cfg$modes$calibration$n_trials <- 40L
cfg$modes$calibration$model_chunk_size <- 4L
cfg$calibration$effects <- c(0, -10)
cfg$calibration$slope_sd <- 20
cfg$calibration$serial_correlation <- 0.4
path <- tempfile(fileext = ".yaml")
yaml::write_yaml(cfg, path)
stopifnot(system2("./R/multiverse.sh", c("calibration", "--config", shQuote(path), "--replicates", "2")) == 0)
```

The [historical review](README.md) and its CSV summaries remain separate from this rebuild. The next scientific priority is to run the independent null scenarios at different interaction variances and compare their results with the empirical changes in participant variation, time structure and trimming sensitivity. Study-specific estimates and omission analyses provide a second line of work.
