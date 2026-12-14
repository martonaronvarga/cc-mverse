# Time-local stripping

The trial-bin quantile, local mean and local median methods use four ordered bins within each participant. For zero-based rank r and participant count n, the bin label is 1 + floor(4r / n). Ties retain input order. The labels are fixed before sampling and trimming and are carried into diagnostics.

Each bin needs at least five observations per cell. Sparse bins use participant estimates. Local mean and median methods subtract one quarter of their signed four-cell contrast times the product of the ±1 predictors. The quantile method uses a [monotone projected target](qmap_5_policy.md). The [checks](nullification_pass_fail_thresholds.md) report residual pooled median contrasts across these same bins. They cannot establish that every participant's time-local interaction is exactly zero.
