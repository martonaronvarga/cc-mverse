# Inference and failure accounting

Code both predictors as ±0.5 in trial models. The interaction estimates the signed difference of differences in response units. The repeated-measures analysis averages each complete participant's four cells with equal participant weight. For this two-by-two design the interaction has F = t² with 1 and n − 1 degrees of freedom. Report the signed coefficient, standard error, t interval, p value and actual complete participant and trial counts. The optional fixed-effects regression controls for participant intercepts.

Mixed models use REML and Satterthwaite inference for the primary interaction. Report optimizer status, scaled gradient criterion, minimum Hessian eigenvalue, convergence messages, singularity, principal component rank, variance components and warnings separately. ML fits compare the full fixed interaction to a main-effects-only model with identical random effects. This secondary likelihood-ratio comparison requires one degree of freedom. Comparator failure leaves primary inference unchanged.

For an unusable mixed fit, the default diagnostic tries smaller random structures in descending order where applicable. These are main slopes without an interaction and then an intercept. Only converged, nonsingular alternatives with finite p values are recorded as available. Fallback estimates never replace the primary result. The cluster policy below limits this work.

## Cluster stopping rule

The `hpc` mode sets `singular_maxfun` to 3,000 objective evaluations per BOBYQA optimization. The same rule applies in the canary, the full grid and secondary fits. This is an evaluation budget. Elapsed time depends on sample size and the compute node.

* If BOBYQA exhausts that budget with a boundary candidate under `lme4::isSingular()`, stop. Count the branch as nonconverged, set `boundary_at_limit` and leave final singularity unknown. An unfinished optimization cannot establish singularity.
* If the candidate is in the interior at that limit, retry from the original starting point with the regular 20,000-evaluation budget. The retry can add up to 20,000 evaluations. A final limit also counts as nonconvergence.
* For a singular primary fit or an exhausted primary budget, keep the point estimate and fit diagnostics. Skip Satterthwaite inference, ML comparisons and fallback models. The two status fields record `skipped_singular` or `skipped_limit`. If only the full secondary ML fit is singular or exhausted, skip the reduced ML fit.

Inspect `optimizer_limits`, `boundary_limits`, `optimizer_retries` and `followups_skipped` in `fit_health.csv`. These counts overlap the outcome totals. Use `model_results.csv` to locate affected branches. If early stops concentrate in particular arms, repeat a sample without `singular_maxfun` to assess the sensitivity of conditional detection rates. Removing that key restores the regular optimization and follow-up policy. Changing it invalidates model results and reports while retaining compatible processed data.

Each planned branch contributes exactly once. Invalid input and fit or extraction exceptions receive explicit error outcomes. Completed fits are classified in order of singularity, nonconvergence, invalid inference and then significance at the configured alpha. Report both significant divided by planned and significant divided by usable. Empty usable sets give an unavailable conditional rate. Empirical detection on observed or modified data cannot identify power or a Type I error probability.
