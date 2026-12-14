# What survives the CSE multiverse audit?

**Update** · The [implementation and verification report](IMPLEMENTATION.md) covers the rebuilt cohort and corrected pipeline. This audit describes the historical June export.

**Project review · 14 December 2026 · working tree based on `8ebe55a` · results run `20260615_225736`**

The strongest result is a reproducible **−17.18 ms congruency sequence effect (CSE)** in the five pooled studies. Each study has the same sign. The estimates vary enough to make study differences worth investigating. The main obstacle to a methods paper is the interpretation of rejection rates. The current experiment changes the participants, the outcome scale and the variability of the interaction across participants. It cannot establish that one model controls the Type I error rate better than another.

**Recommendation.** Keep the observed-data analysis and the evidence about how the null constructions behave. Pause claims about calibrated false-positive rates, power and the relative superiority of model families. Fix sampling and failure accounting before another cluster run. For publication, lead with why a small residual interaction can produce a high rejection rate.

[![Study contrasts, filter-specific rejection rates and finite-pool sampling experiment](evidence.png)](evidence.pdf)

The left panel is an independent calculation from the trials. The right panel uses the exported model results. The bottom panel is a separate experiment conducted for this review. [Download the figure as a PDF](evidence.pdf).

## 1. What the observations support

The current [cohort](tables/cohort.csv) contains **952,441 indexed rows from 1,817 participant IDs**, then **728,309 eligible rows from 1,701 IDs**. The report's 979,841 rows refer to an earlier inventory. The eligibility rules include accuracy, current and previous correct responses, practice and first-trial exclusions, positive RT, and cell balance. The largest proportional participant loss is Yang, from 173 to 102. The analyzed population consists of selected participants and correct-after-correct trials.

I calculated four means for each participant and used the project's signed contrast

```text
D = (mean[+,+] − mean[+,−]) − (mean[−,+] − mean[−,−])
```

The first index is current congruency. With +1 denoting congruent, a negative D means a smaller incongruency cost following an incongruent trial. The ±0.5 coding in the fitted mixed models puts an interaction coefficient on the difference-in-differences scale. The ±1 coding in Rust requires the division by four in its local adjustment. Both scaling choices are sound. Trial weighting, missing cells and model assumptions can still produce different estimates.

| Study | Eligible IDs | Trials | Mean D in ms | 95% interval in ms |
|---|---:|---:|---:|---:|
| Prime–probe | 509 | 179,998 | −23.77 | −26.51 to −21.03 |
| Flanker | 418 | 124,264 | −16.71 | −24.17 to −9.24 |
| Yang | 102 | 107,244 | −16.28 | −20.71 to −11.85 |
| Zhang | 287 | 148,011 | −13.29 | −16.71 to −9.87 |
| Zeng | 385 | 168,792 | −12.12 | −15.92 to −8.32 |
| **Pooled** | **1,701** | **728,309** | **−17.18** | **−19.46 to −14.90** |

These are equal-participant averages before optional outlier filtering. The t intervals treat participant IDs as independent and condition on the included studies. Generalization to new tasks requires separate evidence. The sign was negative for 68.7% of participants. Omitting one study at a time gave −18.66 to −14.37 ms. The pooled raw and log tests independently reproduced the saved repeated-measures ANOVA (rmANOVA) F statistics, 218.449 and 398.562, using the identity F = t² for the one-degree-of-freedom contrast. [Full study and omission results](tables/participant_contrasts.csv)

All **76,258 usable observed fits** had p < .05. Among **88,080 planned fits**, 86.58% both passed the software's usability rule and detected the interaction. The smallest fraction still includes 171 people before filtering. The 100% conditional result says little about prospective power in small studies. No general cognitive-control mechanism follows from this behavioral contrast. Zhang also combines two conflict levels, and the pooled file lacks the stimulus and response histories needed to isolate alternative explanations.

## 2. Issues that change the scientific conclusions

### Critical · The matched samples differ

[Rust sampling](../R/rust/src/lib.rs#L241) takes the output of `unique()` directly into a seeded shuffle. The [driver](../R/rust/src/bin/process.rs#L254) samples anew for each effect variant. A fixed seed only fixes the permutation of positions. The participant order is unconstrained, and the shuffle method also rebuilds the frame in group order. The [R diagnostics](../R/functions/nullification_diagnostics.R#L539) assume that the fraction, draw number, transformation and outlier rule identify a common sample.

I joined the observed and stripped **raw, no-outlier** rows using those keys and compared the pre-validity-filter `n_rows`. **All 1,100 fractional draws for each of five methods differ, 5,500 of 5,500 comparisons.** Median absolute differences were 2,807–2,937 trials, with a maximum of 22,964. The first 10% draw has 71,979 observed and 69,574 shuffled rows. Outlier removal cannot explain that case. The saved files establish broken pairing. The precise historical selection of IDs cannot be recovered from aggregate counts. [Pairing results](tables/pairing.csv)

**Impact and repair.** Differences from the reference confound participant composition with modification of RT. This compromises the preservation verdicts and paired comparisons. Within-method descriptions still have value. Create one sorted roster and one participant manifest per seed, fraction and draw. Reuse it for every condition. Persist a hash of the IDs and of the source rows before filtering. Check equality across methods, threads, shards and repeat runs. Restore source order after shuffling. All 22,020 shuffle branches failed the row-order check. Separately, all 20 full-sample shuffles report preserved multisets, one mismatched group and missing slopes simultaneously. This is inconsistent with the [current checker](../R/functions/shuffle_adversarial_diagnostics.R#L31). Recompute those diagnostics from the same files before attributing failures to shuffling.

### Critical · The preservation checks mix units and can accept missing evidence

The [policy](../R/docs/nullification_pass_fail_thresholds.md) defines a raw, pre-analysis check. Both [the single-file path](../R/functions/nullification_diagnostics.R#L216) and [the batch path](../R/functions/nullification_diagnostics.R#L580) apply the same 5 and 10 ms limits to processed raw and log values. The [definition comparison](../R/functions/cse_definition_comparison.R#L73) repeats this error.

* All **44,040** non-shuffle stripped log datasets passed, compared with **36,071 of 44,040** raw datasets. Even the **120 observed log groups** are labeled near zero for location and distribution, despite complete observed detection.
* Every one of 132,120 post-error slowing measurements is missing because the earlier filter requires previous correctness. Missing values skip checks. A synthetic frame with an entire congruency level absent returned `mean_cse = NA`, a missing-cell warning and `preservation_pass = TRUE`. Of the 80,111 passing rows, 34,892 flag incomplete participant cells. [Diagnostics counts](tables/diagnostics.csv)
* `location_mean_cse` overwrites the original vector inside [summarise](../R/functions/cse_definition_comparison.R#L68) before `max_abs_location_cse` uses it. **1,580 of 1,728 maxima** differ from a fresh group maximum. For observed raw RT at 10% and SD 2.5 the file says 16.12 ms, while the maximum is 25.46 ms. This affects the reported maxima and differences. The classification itself uses the mean.
* Rust's [local mean bins](../R/rust/src/lib.rs#L956) use within-participant rank. The [R check](../R/functions/nullification_diagnostics.R#L95) pools absolute trial indices. The studies span indices up to 320 and 14,656. These bins can change study composition. Pooled quantiles also answer a different question from participant-specific quantile contrasts.

**Repair.** Assess generator validity once on the parent population in the declared units, then describe changes from trimming and transformation separately. Carry participant bin IDs through the pipeline. Define required, unavailable and failed checks explicitly. Evaluate post-error behavior upstream or declare it outside the estimand. Use separate, scientifically justified equivalence margins for log and raw contrasts. Keep the primary denominator independent of the realized test sample. Selecting draws using a residual contrast related to the tested effect risks selecting the result itself.

### Critical · Additive quantile mapping changes the target and its variance

I independently reconstructed [stationary additive quantile mapping](../R/rust/src/lib.rs#L716) using the project's 200-point type-8 grid and within-cell empirical ranks. The reconstruction matches both exported full-sample F statistics and both mean contrasts. [Reconstruction](check_qmap.R) · [Estimates](tables/qmap_check.csv)

| Full sample, no optional trimming | Mean D | SD of participant D | F | p |
|---|---:|---:|---:|---:|
| Observed raw | −17.180 ms | 47.940 ms | 218.45 | 1.35 × 10⁻⁴⁶ |
| Mapped raw | −0.0186 ms | 1.415 ms | 0.294 | .588 |
| Observed log | −0.02571 | 0.05312 | 398.56 | 7.84 × 10⁻⁸⁰ |
| Mapped log | −0.000563 | 0.00410 | 32.15 | 1.68 × 10⁻⁸ |

Three things matter here.

1. The curve `Q(current) + Q(previous) − Q(grand)` can decrease even when each constituent curve increases. **Every one of 6,804 participant-by-cell curves** reversed at least one ordering at observed ranks. I counted 65,415 adjacent decreases exceeding 10⁻⁸ ms after sorting by original RT. Ten mapped values were nonpositive. Before optional trimming, trial-bin mapping loses 67 valid observations and the two local residual methods each lose two. Validate rank preservation and positive support before using the output. A constrained monotone fit would still need a new interaction check. [Reversals](tables/qmap_reversals.csv) · [Full-sample fits](tables/full_sample_rmanova.csv)
2. A raw additive contrast need not vanish after logging. Even deterministic cells 400, 500, 500 and 600 have raw contrast zero and log contrast log(400 × 600 / 500²) ≈ −0.0408. A median adjustment also need not remove a mean interaction. See [Lo and Andrews on RT transformations](https://www.frontiersin.org/journals/psychology/articles/10.3389/fpsyg.2015.01171/full).
3. Mapping shrinks the SD of observed raw participant contrasts by about **34-fold**. This SD contains sampling noise as well as real heterogeneity. Removing nearly every participant's fitted effect is a much stronger intervention than setting the population mean effect to zero. A residual that looks small can be large relative to its new standard error. The collapse in variation is consistent with the high singularity rate. It does not by itself identify the cause of each fit failure.

The 33.47% log rmANOVA result pools **1,079/1,101** rejections under MAD 2, **934/1,101** with no trimming and **28/1,101** under 200–1,000 ms. This is a striking filter-by-generator result. Attributing it to rmANOVA alone would overstate the evidence. [All filter combinations](tables/rmanova_by_filter.csv)

### Critical · The resampling design can produce low rates under an exact null

The processor strips one fixed population, samples participants without replacement, and reuses their original trials. For a fixed population of N contrasts with finite-population variance S² (denominator N−1), the variance of a simple random sample mean is **(1 − n/N) S²/n**. The ordinary one-sample t test uses s²/n. When the population is centered at zero, increasing the sampling fraction can suppress rejection. A fixed nonzero residual can produce the opposite pattern. See [Penn State's sampling derivation](https://online.stat.psu.edu/stat506/Lesson01).

I subtracted the exact pooled mean from the 1,701 observed participant contrasts and ran 5,000 draws per fractional size using a two-sided t test at .05. This separate experiment isolates the sampling mechanism. It makes no claim about the calibration of the trial-level mixed models.

| Fraction | Centered pool, without replacement | Centered pool, with replacement | Mapped log, without replacement |
|---|---:|---:|---:|
| 10% | 3.90% | 5.72% | 45.36% |
| 25% | 2.56% | 5.34% | 85.20% |
| 50% | 0.34% | 4.48% | 99.76% |
| 75% | 0.02% | 4.88% | 100% |
| 90% | 0% | 5.16% | 100% |

At 5%, Monte Carlo standard error for 5,000 independent draws is about 0.31 percentage points. The full sample has one possible subset. The 1,101 draws per filter give each fractional size 100 times the weight of the full sample. Conditional drawing uncertainty and uncertainty about generalizing to new participants or tasks are distinct. [Experiment results](tables/sampling_experiment.csv)

Keep these curves as empirical detection proportions conditional on these data and choices. For population Type I error and power, generate independent datasets with known truth, fresh trial noise and participant heterogeneity. Adding a finite-population correction to all the existing fits would change the inferential target.

## 3. Model fitting and reporting defects

### High · Singularity is double-counted in one output and disappears from another

[Model fitting](../R/functions/models.R#L205) treats every lme4 message as non-convergence. [Branch health](../R/functions/analysis.R#L124) counts singularity independently. The [plot](../R/functions/analysis_plots.R#L1028) stacks both counts. In a full-model additive mapping cell, all 11,010 fits are singular and zero pass the convergence rule. The bar reaches **22,020**. Both the manuscript and latest plots exhibit this error.

The [failure-aware table](../R/functions/analysis.R#L348) requires convergence before counting singularity. Across 440,400 stripped fits it reports **zero singular** and 110,145 non-converged. The underlying data contain **109,147 singular full fits**. Only **389 of 110,100** maximal-model fits on stripped data met the current usability rule. This is strong evidence about this model and these modified datasets together. A singular covariance estimate can be a boundary solution with a successful optimizer. See the [lme4 singularity documentation](https://lme4.github.io/lme4/reference/isSingular.html).

Store optimizer exit, gradients, Hessian, warning text, rank and extraction validity separately. For a stacked plot choose mutually exclusive outcomes and assert that they sum to the plan. The [review table](tables/model_health.csv) uses errors, full singularity, other full-fit flags, comparator-only exclusions and usable fits in this export. The original warning text would be needed to identify genuine optimizer failures. The separate `singular_null` and `full_ok` columns overlap those categories.

### High · The likelihood comparison asks a different question

All three [configured reduced models](../R/pipeline.yaml#L46) remove both main effects as well as the interaction. The [likelihood-ratio test](../R/functions/models.R#L216) has three degrees of freedom. **All 330,300 stripped LMM comparisons** have LR p < .05. The rate tables use the named full-model coefficient, which is the intended interaction. That distinction prevents a much larger reporting error.

However, [usability](../R/functions/analysis.R#L58) requires both fits to pass. In the observed maximal model 14,883 of 22,020 fits had a finite p-value and passed the full-fit checks. Another **4,583** were discarded solely because of the comparison fit, leaving 10,300. Report full-model coefficient usability separately. For a one-degree-of-freedom likelihood comparison, retain both main effects and identical random effects, fit both by ML and check the ML fits themselves. The [proposed strategy table](../R/functions/analysis_strategy_table.R#L32) also needs alignment because its maximal comparator changes the random structure.

### High · Trial history, exclusions and effective sample sizes

* [Zeng preprocessing](../R/mverse_indexed.Rmd#L61) discards the source `first_trial` and uses condition changes. The raw flag marks six starts per participant, at positions 1, 81, 161, 241, 321 and 401. Only three are recognized. **1,029 flagged starts remain eligible.** Preserve source blocks separately from condition and reconstruct lags before accuracy filtering.
* [Prime–probe and flanker](../R/mverse_indexed.Rmd#L209) each use one block per participant. Source previous congruency differs from the preceding unfiltered within-participant row on 563 and 741 included trials, respectively. All 563 prime–probe differences occur at 97, 193 or 289. Flanker differences concentrate around 81, 161 and 241, with variable row counts. Confirm event boundaries with original logs. Automatic relagging could replace a correct source value with the wrong predecessor.
* The [audit helper](../R/functions/design_integrity.R#L23) replaces source row IDs, copies the supplied lags for three studies and reconstructs the other two by participant across blocks. On filtered data this can bridge excluded trials. Its output cannot verify all source histories. The smoke simulator uses this helper.
* [Filtering](../R/rust/src/lib.rs#L295) computes SD and unscaled MAD globally across the sampled studies. A change in the study mix changes the cutoff. Compare global, within-study and within-participant cutoffs as different strategies. Fifty eligible RTs are below 150 ms, including one at 2 ms. Treat that threshold as a sensitivity check pending protocol review.
* The [rmANOVA count](../R/functions/models.R#L34) is taken before complete-cell exclusion. For observed full-sample raw MAD 2, the export says 1,699 people. Only 1,698 have four cells, and those 1,698 reproduce F = 244.704. Export the actual included IDs or their hashes, dropped counts, denominator degrees of freedom and signed contrast.

**Sensitivity.** Removing Zeng's included starts gives −17.15 ms. Removing those plus the candidate prime–probe and flanker starts gives −17.22 ms. Also excluding previous-congruency discrepancies and RTs below 150 ms gives −17.23 ms. These are exploratory deletions holding the original cohort fixed. Reconstructing block accuracy could change eligibility. [Sensitivity estimates](tables/cohort_sensitivity.csv)

### High · Manuscript and export provenance

The [manuscript table](../manuscript/ekop_zaro_beszamolo/tables/results_summary.tex) and both included PDFs reflect the June 13 export under `R/outputs/analysis/analysis`. Both PDFs match that directory byte for byte. The latest manifest identifies a June 15 analysis. The old coarse file labels the relevant rows as diagnostic. The latest file separates them by preservation verdict.

| rmANOVA result | All usable | Current pass subset | Current fail subset |
|---|---:|---:|---:|
| Raw additive mapping | 2,198/11,010 = 19.96% | 1,940/9,183 = 21.13% | 258/1,827 = 14.12% |
| Log additive mapping | 3,685/11,010 = 33.47% | All | Empty |
| Log trial-bin mapping | 2,602/11,010 = 23.63% | All | Empty |
| Raw local mean | 254/11,010 = 2.31% | 125/8,898 = 1.40% | 129/2,112 = 6.11% |

[Recalculated rates](tables/rmanova_by_verdict.csv). The pass labels reproduce the code, with the limitations above. The reported 240 passing groups per non-shuffle method count specifications containing at least one passing draw. The same specification can have failing draws. Report the fractions of draws and retain the denominator. The [threshold policy](../R/docs/nullification_pass_fail_thresholds.md) nominates local median, while the [reporting script](../R/bin/plot_reporting_figures.R#L30) calls local mean the location null. Document when and why the primary choice changed. Select it from the estimand and calibration evidence.

Remove broad power and ROC-curve claims from the abstracts. The [ROC summaries](../R/functions/analysis.R#L399) combine verdicts and use one threshold. With all usable observed tests significant, Youden's J reduces to 1 minus the rejection proportion, and the adjustment for d′ depends on group size. The [inconsistency indicator](../R/functions/analysis.R#L792) also mixes changes of participants with changes of outlier rule. Compare choices within the same draw first. Generate manuscript tables and captions from one immutable run and include its denominator policy.

## 4. Engineering findings in repair order

1. **High · Stale or mixed runs can look complete.** The [processed directory target](../R/_targets.R#L64) returns a path as a value. The next step lists all matching files. [Diagnostic caches](../R/functions/nullification_diagnostics.R#L442) reuse data IDs, [model jobs](../R/functions/model_chunk_array.R#L26) reuse chunk numbers, and [aggregation](../R/functions/results.R#L617) reads all matching chunks. A changed input, model, diagnostic rule or chunk layout can leave unrelated output at a valid path. The current export passes the grid checks, so this is a rerun risk. Key each stage by its dependencies, including the participant manifest. Read only expected files. Reject missing, extra and duplicate IDs, and verify exact chunk membership. Publish a manifest only after validation. The [argument writer](../R/functions/rust_interop.R#L67) can currently sign a cache before processing.
2. **High · Overwrite can return before workers finish.** The [SLURM polling loop](../R/functions/model_chunk_array.R#L99) accepts existing paths even in overwrite mode. A previous run's files satisfy that condition immediately. Write to a new run directory and verify job status plus fresh completion records before aggregation. Avoid sharing mutable `_config` state across submissions. The [shell signature check](../R/multiverse.sh#L274) also looks for `R/bin` after changing into `R`, so a valid cache can appear stale.
3. **High · The advertised test run cannot start cleanly here.** [The shell](../R/multiverse.sh#L121) and [YAML reader](../R/read_yaml.sh#L8) hardcode home-directory interpreters. A copied test run failed at those paths with R and Python on PATH. The [local processing call](../R/_targets.R#L74) is commented out. In test mode YAML asks for observed data only. I ran [the R generator](../R/functions/config.R#L200) and got four observed plus four stripped fits. [Rust](../R/rust/src/bin/process.rs#L555) honors the requested conditions. The [validator](../R/functions/branch_validation.R#L40) repeats R's wrong assumption. Generate one shared manifest, use PATH or configured executables and test from an empty directory. Shell dispatch also omits `focused` and `resampling_pilot`.
4. **High · Input and inference checks need to run in production.** [Rust validation](../R/rust/src/bin/process.rs#L617) warns for missing RT or previous labels, while the mapping code compacts columns separately. [R encoding](../R/functions/models.R#L64) converted a synthetic missing prior label into −0.5. Reject missing labels before conversion. Require positive RT before logging and finite values after. The [validation helpers](../R/functions/data_validation.R) are absent from the model path. [Extraction](../R/functions/cse_term_extraction.R#L109) can return a missing p-value, which [failure accounting](../R/functions/analysis.R#L352) can count as a usable nonsignificant outcome. I found zero such usable rows in this export. Create explicit invalid-data and missing-p outcomes.
5. **Medium · Configuration and audit utilities have diverged.** Hardcoded .05 remains in [preparation](../R/functions/analysis.R#L93), [factor summaries](../R/functions/analysis.R#L833) and plots. Test a nondefault alpha. Two incompatible functions called `prepare_model_data` exist in [analysis](../R/functions/analysis.R#L498) and [models](../R/functions/models.R#L64). Sourcing all files overwrites one. The affected multiverse regression is currently disabled. [The extraction checker](../R/functions/check_result_extraction.R#L14) accepts `model_rds` but reads `model_rds_path`. The [fallback](../R/functions/models.R#L150) attempts one reduction, omits its own usability checks and can mark a failed fallback as available. Align it with the documented policy or drop the unused stage.
6. **Medium · Smoke tests and environment need isolation.** Both standalone diagnostic runners omit the logging dependency. [One test](../R/bin/test_nullification_diagnostics_runner.R#L36) writes fixtures beside real outputs and shares cache keys with full-sample branches. Give tests a temporary root. The local ignored `R/bin/process` advertises legacy `qmap_5` and `null_both` and lacks the current overwrite option. The saved resolved YAML also predates the current config. Publish build and input hashes with each run. Replace the stale quick start with a single working fixture and explicit local/HPC instructions. Keep the private data outside the repository.

The older `test2.R`, `cse_stripped_outputs` and `perp/fdr_validate` are exploratory work. The latter's shuffle permutes across rows, and its five-row results file gives individual tests of different constructions. It does not estimate a false discovery rate. Keep these records separate from the current participant-conditioned pipeline. The June inspection note also predates the complete local CSV export.

## 5. Project directions

### First choice · A methods paper on what empirical nulls preserve

The most informative question is **how much apparent miscalibration comes from the generator, how much from the analysis scale and how much from the test?** The extreme filter sensitivity, rank reversals and collapse of participant variation give concrete hypotheses. A focused experiment could proceed as follows.

1. Define one population target at a time. Use the mean participant contrast on raw RT for an additive target, then repeat for mean log RT. Specify whether the null applies before or after trimming. If a method changes the target, report the induced effect alongside rejection.
2. Build independent trial-level datasets matched to study-specific cell sizes and RT distributions. Vary participant interaction variance from zero to a plausible positive value while keeping the population mean at zero. Include smaller prespecified alternatives of both signs, time trends and serial dependence. Use independently generated outcomes and check the theoretical target. The [existing smoke simulator](../R/functions/location_operating_characteristics.R#L70) sets a conditional log coefficient. Exponentiation and omitted trial trends can change the raw or marginal interaction. A single truth label for all its models is insufficient.
3. Analyze each generated dataset directly, then apply one stripping method at a time to the same dataset. Preselect no trimming, one fixed range and one adaptive rule. Compare participant contrasts, random-intercept LMM and an interaction-slope LMM. Keep the original maximal fit as a diagnostic. Check bias, interval coverage, rejection, rank, within-cell spread, time dependence, attrition and usable-fit probability.
4. Start with a small end-to-end pilot. For a primary null cell, 2,000 independent replicates give a Monte Carlo SE of about 0.49 percentage points at 5%. Report paired differences across methods on shared replicates. Include a missing-fit category and both planned and usable denominators. See [Morris, White and Crowther on simulation design](https://onlinelibrary.wiley.com/doi/10.1002/sim.8086).

### Second choice · A five-study empirical robustness paper

Use study-specific signs and magnitudes as the headline. Reconstruct valid histories, report cohort flow and vary plausible block, exclusion and weighting decisions. Compare participant-weighted, study-weighted and trial-model estimates. Show omission analyses and distributions within studies. Where stimuli and responses survive, add a restricted analysis of repetitions and contingencies. Keep mechanistic conclusions restricted to datasets that identify those distinctions.

### Third choice · A reusable benchmark and a prospective design study

Ship a synthetic fixture with expected contrasts, membership hashes, positive-support checks, known failures and a reference report. Once calibration works, estimate sample-size requirements over realistic participant and trial counts and smaller effects. Conventional power curves become useful where detection is below ceiling. Millions of additional specifications on the present fixed pool would add little evidence on this question.

## 6. Verification and limits

I treated `R/pipeline.yaml` as the intended full grid and `R/outputs/analysis/latest/analysis_manifest.csv` as the primary export. All 22 listed CSV checksums matched. I checked 528,480 unique model branches against 132,120 distinct data IDs and their diagnostic rows, including the grid, labels, mean contrast, recorded observation counts and rmANOVA summary numerators and denominators. This establishes internal consistency. The local data directory lacks the original processed branch Parquets and the result directory contains a schema anchor only. I did not rerun the cluster jobs, rebuild the Rust processor, run its compiled test suite or refit the complete mixed-model grid. I cannot verify the historical binary or participant identities from the CSVs.

Of 15 standalone R test scripts, 13 passed directly. `test_nullification_diagnostics_runner.R` and `test_shuffle_adversarial_diagnostics.R` failed with missing `log_pipeline`. Both passed in an isolated copy with `functions/logging.R` sourced first. All four Python static checks passed, 81 R source and entry files parsed, and shell syntax, Cargo manifest inspection and Rust formatting checks passed.

Run the following from the repository root with the local input and output CSVs available. The first script needs data.table and yaml, the second needs data.table, and the figure uses ggplot2, patchwork and scales. The plot script also writes PNG when pdftoppm is on PATH. The checks write only under `review/` and retain aggregate results. The fixed seed for the separate experiment is 20261214.

```sh
Rscript --vanilla review/check_results.R
Rscript --vanilla review/check_qmap.R
Rscript --vanilla review/plot_review.R
```

[Audit script](check_results.R) · [Quantile and sampling checks](check_qmap.R) · [Plot script](plot_review.R) · [Aggregate tables](tables/)
