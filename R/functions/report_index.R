# Static HTML with local assets only. htmltools escapes labels supplied by
# configurations and study files. No participant-level rows are embedded.
report_index <- function(state, read, files, plots) {
  h <- htmltools::tags
  cfg <- state$config
  calibration <- cfg$mode == "calibration"
  number <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  stat <- function(label, n) h$div(h$strong(number(n)), h$span(label))
  figure <- function(name, description) {
    if (!paste0(name, ".pdf") %in% basename(plots)) return(NULL)
    h$figure(h$a(href = paste0(name, ".pdf"),
                 h$img(src = paste0(name, ".png"), alt = description, loading = "lazy")),
             h$figcaption(h$span(description), h$a(href = paste0(name, ".pdf"), "Open PDF")))
  }
  if (calibration) {
    d <- read("calibration")
    title <- "Calibration on independent simulations"
    scope <- sprintf("Each scenario uses %s independent %s. All models see the same trials within a replicate.",
                     number(d$planned[1]), if (d$planned[1] == 1) "dataset" else "datasets")
    metrics <- list(stat("Datasets", nrow(read("simulation_plan"))), stat("Planned fits", sum(d$planned)),
                    stat("Usable fits", sum(d$n_usable)), stat("Failed fits", sum(d$failed)))
    note <- paste("Only the unmodified, untrimmed reference has known truth. At zero, rejection estimates Type I error.",
                  "At nonzero effects it estimates power. The intervals show Monte Carlo uncertainty.",
                  "The coverage denominator includes only usable fits.")
    body <- list(figure("calibration", "Rejection by effect, participant interaction SD and serial correlation"),
                 figure("coverage", "Coverage of the true interaction by fitted intervals"))
  } else {
    d <- read("detection_rates")
    studies <- read("study_estimates")
    pooled <- filter(studies, type == "participant_weighted")
    title <- if (cfg$use_simulated_data) "Synthetic check of congruency sequence effects" else
      if (!is.null(cfg$pilot_per_study)) "Congruency sequence effects in the pilot" else "Congruency sequence effects"
    n_studies <- sum(studies$type == "study")
    scope <- sprintf("Before subsampling, %s participants from %s %s had a mean signed contrast of %.2f ms.",
                     number(pooled$n), number(n_studies), if (n_studies == 1L) "study" else "studies", pooled$estimate)
    metrics <- list(stat("Planned fits", sum(d$planned)), stat("Usable fits", sum(d$usable)),
                    stat("Singular fits", sum(d$singular)), stat("Other unusable fits", sum(d$planned - d$usable - d$singular)))
    note <- paste("Models and preprocessing choices can share participants. Counts describe the planned grid.",
                  "Compare detection within each scale, fraction and trimming rule. Failed fits are excluded from conditional rates.",
                  "Only the independent simulations estimate Type I error and power.")
    trims <- c(intersect("none", unique(d$outlier)), setdiff(unique(d$outlier), "none"))
    by_trim <- lapply(seq_along(trims), function(i) {
      suffix <- if (i == 1L) "" else paste0("-", trims[i])
      h$details(open = if (i == 1L) "open",
        h$summary(if (trims[i] == "none") "No trimming" else paste("Trimming with", gsub("_", " ", trims[i]))),
        figure(paste0("observed_effects", suffix), "Observed effects among usable primary fits"),
        figure(paste0("residuals", suffix), "Interaction across sample fractions and constructions"),
        figure(paste0("detection", suffix), "Significant fits relative to the planned count"))
    })
    paired <- read("paired_models")
    comparison <- if (!is.null(paired)) {
      ok <- sum(paired$usable_pairs)
      h$p(sprintf("Of %s model comparisons on identical datasets, %s had two usable fits. Among those, %s disagreed on significance. ",
                  number(sum(paired$planned_pairs)), number(ok), number(sum(paired$model_only + paired$reference_only))),
          h$a(href = "paired_models.csv", "Inspect comparisons against the participant contrast"))
    }
    parents <- read("parent_diagnostics")
    gates <- if (!is.null(parents)) {
      checks <- parents$preservation_pass[parents$effect_condition == "null_interaction"]
      h$p(sprintf(paste("%d of %d constructions passed the exploratory preservation checks.",
                        "These checks do not test participant spread or rank order. All planned fits remain in the report. "),
                  sum(checks %in% TRUE), length(checks)), h$a(href = "parent_diagnostics.csv", "Inspect individual checks"))
    }
    body <- list(h$h2("Study estimates"), figure("study_intervals", "Signed interaction with participant counts"),
                 figure("participant_variation", "Distribution of participant contrasts"),
                 h$h2("Fit reliability"), comparison, figure("health", "Primary outcomes across planned choices"),
                 if (!is.null(parents)) h$h2("Checks before trimming"), gates,
                 figure("parent_profile", "Mean interaction and participant standard deviation"),
                 figure("study_variation", "Participant SD ratios and rank correlations within studies"),
                 h$h2("Sensitivity to analysis choices"), by_trim)
  }
  downloads <- lapply(sort(basename(files)), function(file) {
    href <- if (file %in% c("chunks.csv", "simulation_plan.csv")) paste0("../", file) else file
    h$li(h$a(href = href, file))
  })
  css <- "
  *{box-sizing:border-box}body{margin:0;background:#f3f6f7;color:#143657;font:16px/1.55 system-ui,sans-serif}
  main{margin:auto;max-width:1100px;padding:32px 4% 65px}header{border-top:5px solid #007873}
  nav,figcaption{display:flex;justify-content:space-between;align-items:center;gap:12px;flex-wrap:wrap}
  nav{padding:18px 0;color:#006964;font-size:.86rem;letter-spacing:.07em;font-weight:650}
  a{color:#006964;text-underline-offset:3px}h1{font-size:clamp(2rem,4vw,3rem);line-height:1.12;margin:24px 0 15px;letter-spacing:-.03em}
  h2{margin:2.1rem 0 .7rem;letter-spacing:-.02em}p{max-width:82ch}header p{font-size:1.14rem}
  .metrics{display:grid;grid-template-columns:repeat(4,1fr);margin:26px 0;padding:20px 0;border-block:1px solid #bdcdd5;gap:14px}
  .metrics strong{display:block;font-variant-numeric:tabular-nums;font-size:1.9rem}.metrics span,figcaption,footer{font-size:.9rem;color:#415c71}
  figure{margin:20px 0;background:white;border:1px solid #dfe7ea;border-radius:8px;overflow:hidden;break-inside:avoid}
  img{display:block;width:100%;height:auto}figcaption{padding:12px 20px;border-top:1px solid #e6edef}
  summary{cursor:pointer;font-weight:650;color:#006964;padding:12px 0;border-top:1px solid #d4dfe3}
  ul{columns:2;list-style:none;padding:0;line-height:2}li{break-inside:avoid;overflow-wrap:anywhere}
  @media(max-width:600px){.metrics{grid-template-columns:1fr 1fr}ul{columns:1}main{padding-top:16px}}
  @media print{body{background:white}nav a{display:none}}"
  page <- h$html(lang = "en", h$head(h$meta(charset = "utf-8"),
       h$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
       h$title(title), h$style(htmltools::HTML(css))),
    h$body(h$main(h$header(h$nav(h$span(sprintf("CSE   /   ALPHA %g", cfg$alpha)),
                                  h$a(href = "#tables", "Data tables")),
                           h$h1(title), h$p(scope)),
                  h$div(class = "metrics", metrics), h$p(note), body,
                  h$h2(id = "tables", "Data tables"), h$ul(downloads),
                  h$footer("Private research output. Participant-level files and run metadata may contain identifiers."))))
  path <- file.path(state$paths$rendered, "index.html")
  writeLines(c("<!doctype html>", htmltools::doRenderTags(page)), path, useBytes = TRUE)
  path
}
