#!/usr/bin/env Rscript
if (!dir.exists("R/functions") && dir.exists("functions")) setwd("..")
scripts <- list.files(c("R/bin", "R/tests"), "^test_.*[.]R$", full.names = TRUE)
stopifnot(length(scripts) > 0L)
for (script in scripts) {
  message("Running ", script)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)))
  if (!identical(status, 0L)) stop("Smoke check failed ", script)
}
message(length(scripts), " R checks passed")
