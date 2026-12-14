# Generator checks

A preservation verdict applies only to the whole selected parent population, before trimming, on the declared generation scale. Fractional draws and transformed or trimmed children are descriptive. A missing reference leaves a branch unpaired. Missing required measurements, incomplete cells, invalid rows and order violations preclude passing. The thresholds are exploratory tolerances. They do not prove a generator has exactly zero interaction. No fitted branches are selected by their verdict.

| Required absolute quantity | Raw RT | Natural log RT |
| --- | ---: | ---: |
| Mean participant contrast and pooled median quantile contrast | 5 ms | log(1.01) |
| Change in either marginal effect | 5 ms | log(1.01) |
| Pooled 10th, 25th, 75th and 90th percentile contrasts | 10 ms | log(1.02) |
| Maximum absolute median contrast across four trial bins | 10 ms | log(1.02) |
| Change in SD of block means | 10 ms | log(1.02) |
| Change in mean trial slope | 0.05 ms per index | log(1.01) / 100 per index |
| Change in lag-one autocorrelation | 0.05 | 0.05 |
| Change in transition imbalance | 0.01 | 0.01 |

The log margins correspond to 1% and 2% ratios, using 500 ms as a reference for comparison with the raw tolerances. Trial bins use within-participant rank before trimming. Pooled quantiles describe the mixture of trials. The table excludes participant contrast SD and rank correlations. Inspect those separately in `study_variation.csv` even for methods that pass. Post-error slowing is outside the correct-after-correct cohort.

Generators operate before participant sampling. Quantile targets use a type-8 grid and an equal-weight isotonic projection before interpolation to prevent within-cell rank reversals. The trial-bin variant applies mapping in local bins with a stationary fallback. For raw adjustments that create nonpositive times, a participant-specific constant moves the minimum to 1 ms while preserving raw within-participant contrasts. The processor logs the number of such participants. Log-scale generation returns to ms before trimming. Shuffle preserves values within participant and current congruency while leaving source rows in place. Its multiset check uses untrimmed data.
