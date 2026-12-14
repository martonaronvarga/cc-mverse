#!/usr/bin/env Rscript
# A portable copy contains the run-level CSVs, resolved YAML and report CSVs.
# Never deserialize cluster R objects or require a shared cache on this host.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage  Rscript R/bin/render_run.R TABLES_DIRECTORY NEW_OUTPUT_DIRECTORY")
input <- normalizePath(args[1], mustWork = TRUE)
if (file.exists(args[2])) stop("Choose a new local report directory")
dir.create(dirname(args[2]), recursive = TRUE, showWarnings = FALSE)
out <- file.path(normalizePath(dirname(args[2]), mustWork = TRUE), basename(args[2]))
if (dir.exists("R/functions")) setwd("R")
source("functions/runtime.R")
load_pipeline()
stopifnot(capabilities("cairo"))
source_manifest <- file.path(input, "manifest.csv")
m <- data.table::fread(source_manifest, data.table = FALSE)
original <- dirname(m$file[basename(m$file) == "resolved.yaml"])
stopifnot(length(original) == 1L, !anyDuplicated(m$file))
# Cache entries belong to the remote verifier. Only copy published files.
m <- m[dirname(m$file) %in% c(original, file.path(original, "report")), ]
in_report <- dirname(m$file) == file.path(original, "report")
names <- basename(m$file)
plan <- intersect(names, c("chunks.csv", "simulation_plan.csv"))
stopifnot(length(plan) == 1L, !anyDuplicated(names), any(in_report),
          all(grepl("^[a-zA-Z0-9_]+[.]csv$", names[in_report])),
          setequal(names[!in_report], c("branches.csv", "resolved.yaml", "execution.csv", plan)))
relative <- ifelse(in_report, file.path("report", names), names)
paths <- file.path(input, relative)
stopifnot(all(file.exists(paths)), all(file.size(paths) == m$bytes))
if (!all(checksums(paths) == m$sha256)) stop("Transferred tables failed checksum verification")
resolved <- yaml::read_yaml(file.path(input, "resolved.yaml"), eval.expr = FALSE)
stopifnot(isTRUE(resolved$config$tables_only))
stage <- tempfile(".render-", tmpdir = dirname(out))
dir.create(stage, mode = "0700")
dir.create(file.path(stage, "report"))
copies <- file.path(stage, relative)
stopifnot(all(file.copy(paths, copies)), all(checksums(copies) == m$sha256))
# Recreate the input receipt from verified copies, never the remote cache.
receipt <- tempfile()
saveRDS(list(files = setNames(m$sha256, copies)[in_report | names == plan]), receipt)
state <- list(paths = list(rendered = file.path(stage, "report")), config = resolved$config)
plots <- render_figures(state, receipt)
rendering <- checksums(file.path("functions", c("figures.R", "report_index.R")))
meta <- csv_table(tibble(source_run = original, source_manifest_sha256 = unname(checksums(source_manifest)),
                         figures_sha256 = unname(rendering[1]), index_sha256 = unname(rendering[2]),
                         R = R.version.string, ggplot2 = as.character(packageVersion("ggplot2")),
                         ragg = as.character(packageVersion("ragg")),
                         htmltools = as.character(packageVersion("htmltools"))), stage, "local_render")
files <- c(copies, plots, meta)
manifest <- tibble(file = file.path(out, substring(files, nchar(stage) + 2L)),
                   bytes = file.size(files), sha256 = unname(checksums(files)))
invisible(csv_table(manifest, stage, "manifest"))
stopifnot(!file.exists(out), file.rename(stage, out))
run_checked(file.path(R.home("bin"), "Rscript"), c("--vanilla", "bin/verify_run.R", out))
message("Local report ", file.path(out, "report", "index.html"))
