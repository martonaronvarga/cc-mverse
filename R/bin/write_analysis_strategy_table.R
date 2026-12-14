#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly = TRUE)
root <- if (dir.exists("R/functions")) "R" else "."
source(file.path(root, "functions/runtime.R"))
source(file.path(root, "functions/config.R"))
source(file.path(root, "functions/analysis_strategy_table.R"))
out <- if (length(args)) args[1] else file.path(root, "outputs", "analysis", "analysis_strategy_table.csv")
mode <- if (length(args) >= 2L) args[2] else "local"
path <- if (length(args) >= 3L) args[3] else file.path(root, "pipeline.yaml")
write_analysis_strategy_table(out, load_config(mode, path))
message("Wrote ", out)
