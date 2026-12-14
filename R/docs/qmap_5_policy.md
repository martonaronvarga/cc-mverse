# Additive quantile mapping

The stationary method builds participant-specific marginal row, column and grand quantiles on a 200-point type-8 grid. Each target is the row plus the column minus the grand quantile. That difference can decrease. Pooling adjacent violations gives the closest nondecreasing grid in equal-weight squared error. Linear interpolation at the within-cell empirical CDF assigns tied RTs the same mapped value. For sparse cells, the inverse uses a participant cell curve shrunk toward the global cell curve with target weight five.

Monotonicity alone gives no guarantee of exact additivity after projection, preserved variance or zero location interaction. Inspect the resulting [parent diagnostics](nullification_pass_fail_thresholds.md). The historical unconstrained calculation remains available in [the audit reconstruction](../../review/check_qmap.R). The Rust suite compares the new projected values with an independent implementation using R isoreg.
