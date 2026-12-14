# Analysis strategies

Run `Rscript R/bin/write_analysis_strategy_table.R /tmp/strategies.csv pilot` at the repository root to list the enabled models and transformations. A third argument accepts an alternative YAML file. For a completed run, branches.csv is authoritative.

The default models are a within-participant interaction contrast and three mixed models with random intercepts, current-congruency slopes, or all main and interaction slopes. A participant fixed-effect regression can be enabled in YAML. All use the signed difference of differences. Report [primary outcomes](model_convergence_policy.md) separately from the ML and fallback diagnostics.
