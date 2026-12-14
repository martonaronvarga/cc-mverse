#!/usr/bin/env Rscript
if (dir.exists("R/functions")) setwd("R")
args <- c("hpc", "--dry-run", commandArgs(trailingOnly = TRUE))
quit(status = system2("./multiverse.sh", shQuote(args)))
