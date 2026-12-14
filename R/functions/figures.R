# Figures use the published summaries. Expensive fits and trial data never
# need to be reopened to change a label, layout or colour.
model_names <- c(rmanova = "Paired contrast", lmm_intercept = "Random intercept",
                 lmm_cong_slope = "Congruency slope", lmm_full_slope = "Full slopes",
                 participant_fe = "Participant fixed effects")
method_names <- c(none = "Observed", shuffle = "Shuffle", additive_qmap = "Quantile map",
                  additive_qmap_trial_bin = "Local quantile map", local_mean_residual = "Local mean",
                  local_median_residual = "Local median")
scale_names <- c(no_log_rt = "Raw RT (ms)", log_rt = "Log RT (ln units)")
chart_colours <- c("#143657", "#007C77", "#B65224", "#7954A3", "#3974AC", "#936409")

display_factor <- function(x, lookup) {
  keys <- c(intersect(names(lookup), unique(x)), setdiff(unique(x), names(lookup)))
  labels <- unname(lookup[keys])
  labels[is.na(labels)] <- keys[is.na(labels)]
  factor(x, levels = keys, labels = make.unique(labels))
}

plot_labels <- function(x) {
  if ("model" %in% names(x)) x$model <- display_factor(x$model, model_names)
  if ("strip_method" %in% names(x)) x$method <- display_factor(x$strip_method, method_names)
  if ("transformation" %in% names(x)) x$response <- display_factor(x$transformation, scale_names)
  if ("sample_size" %in% names(x)) {
    sizes <- sort(unique(x$sample_size))
    x$fraction <- factor(x$sample_size, levels = sizes, labels = paste0(100 * sizes, "%"))
  }
  x
}

percent_labels <- function(x) paste0(round(100 * x), "%")

report_theme <- function() {
  theme_minimal(base_size = 12, base_family = "") +
    theme(plot.title.position = "plot", plot.caption.position = "plot",
          plot.title = element_text(size = 18, face = "bold", colour = "#143657"),
          plot.subtitle = element_text(size = 11, colour = "#40586D", margin = margin(b = 14)),
          plot.caption = element_text(hjust = 0, size = 10, colour = "#40586D", margin = margin(t = 12)),
          plot.margin = margin(18, 22, 16, 20), panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#E4EBEF", linewidth = .4),
          strip.background = element_rect(fill = "#EDF3F5", colour = NA),
          strip.text = element_text(face = "bold", colour = "#143657"),
          axis.text = element_text(colour = "#273F50"), legend.position = "bottom",
          legend.title = element_blank(), plot.background = element_rect(fill = "white", colour = NA))
}

save_figure <- function(plot, dir, name, width = 11, height = 5.5) {
  # Build the statistical layers and the layout just once for both devices.
  paths <- file.path(dir, paste0(name, c(".pdf", ".png")))
  graphic <- ggplotGrob(plot)
  ggsave(paths[1], graphic, device = grDevices::cairo_pdf, family = "Liberation Sans", width = width, height = height)
  ggsave(paths[2], graphic, device = ragg::agg_png, width = width, height = height, dpi = 135)
  paths
}

health_plot <- function(x) {
  long <- plot_labels(x) |> tidyr::pivot_longer(c(usable, singular, nonconvergence, errors),
                                                names_to = "status", values_to = "count")
  long$status <- factor(long$status, levels = c("usable", "singular", "nonconvergence", "errors"),
                        labels = c("Usable", "Singular", "Nonconverged", "Errors"))
  ggplot(long, aes(count / planned, model, fill = status)) +
    geom_col(width = .69, position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(count / planned >= .09, count, "")),
              position = position_stack(vjust = .5, reverse = TRUE), colour = "white", fontface = "bold") +
    facet_wrap(vars(response), nrow = 1) +
    scale_fill_manual(values = c("#007873", "#AF5025", "#684A8E", "#A82D4B"), drop = FALSE) +
    scale_x_continuous(labels = percent_labels, expand = expansion(mult = c(0, .01))) +
    labs(x = NULL, y = NULL, title = "Which primary fits were usable?",
         subtitle = "Bar widths show shares within a model and scale. Numbers count fits across all planned choices.",
         caption = "Singular and nonconverged fits stay in the planned denominator. Fallback fits do not replace them.")
}

study_plots <- function(estimates, people, full, alpha, dir) {
  estimates$scope <- if (is.null(full)) "Analysis population" else "Pilot population"
  if (!is.null(full)) {
    full$scope <- "Full eligible cohort"
    estimates <- bind_rows(estimates, full)
  }
  d <- estimates |> filter(type %in% c("study", "participant_weighted")) |>
    mutate(label = ifelse(study == "primeprobe", "Prime-probe", tools::toTitleCase(study)),
           label = paste0(label, "  (", n, ")"), pooled = type == "participant_weighted")
  d$label <- factor(d$label, levels = unique(d$label[order(!d$pooled, d$study)]))
  forest <- ggplot(d, aes(estimate, label, colour = pooled)) +
    geom_vline(xintercept = 0, colour = "#8093A4", linetype = "dashed") +
    geom_errorbar(aes(xmin = lower, xmax = upper), width = .18, linewidth = .8, na.rm = TRUE) +
    geom_point(size = 3) + facet_wrap(vars(scope), scales = "free", nrow = 1) +
    scale_colour_manual(values = c("FALSE" = "#143657", "TRUE" = "#007873"), guide = "none") +
    labs(title = "Interaction estimates by study", x = "Signed participant contrast (ms)", y = NULL,
         subtitle = sprintf("Means and %g%% t intervals across participants. Parentheses give participant counts.", 100 * (1 - alpha)),
         caption = "Before optional trimming or subsampling. The pooled mean weights each participant equally.")
  people$label <- ifelse(people$study == "primeprobe", "Prime-probe", tools::toTitleCase(as.character(people$study)))
  spread <- ggplot(people, aes(contrast, label)) +
    geom_vline(xintercept = 0, colour = "#8093A4", linetype = "dashed") +
    geom_boxplot(width = .44, colour = "#143657", fill = "#DDEEEE", outlier.shape = NA) +
    geom_point(position = position_jitter(width = 0, height = .16, seed = 41),
               alpha = if (nrow(people) > 200) .24 else .85, colour = "#007873", size = 1.8) +
    labs(title = "Variation within studies", x = "Signed participant contrast (ms)", y = NULL,
         subtitle = sprintf("Each point represents one of %d analysis participants before drawing samples.", nrow(people)),
         caption = "The box spans the middle 50% of participants. The vertical line in the box marks the median.")
  c(save_figure(forest, dir, "study_intervals", if (is.null(full)) 10 else 13),
    save_figure(spread, dir, "participant_variation", 10))
}

detection_plot <- function(d, alpha, trim) {
  x <- plot_labels(d)
  show_counts <- nlevels(x$fraction) <= 6
  x$cell <- if (show_counts) paste0(x$significant, "/", x$planned) else ""
  x$cell[x$usable == 0] <- "x"
  ggplot(x, aes(fraction, model, fill = detection_per_planned)) +
    geom_tile(colour = "white", linewidth = .5) +
    geom_text(aes(label = cell, colour = detection_per_planned > .48), size = 3.2) +
    scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "#143657"), guide = "none") +
    scale_fill_gradient(low = "#E8F3F4", high = "#00565C", limits = c(0, 1), labels = percent_labels,
                        guide = guide_colourbar(theme = theme(legend.key.width = grid::unit(7, "cm")))) +
    facet_grid(method ~ response, switch = "y") +
    labs(x = "Fraction of the analysis population", y = NULL, title = "Empirical detection across choices",
         subtitle = sprintf("Significant / planned at alpha = %g. %s. An x marks zero usable fits.", alpha, trim),
         caption = "These are descriptive frequencies. Overlapping draws do not provide independent replications.") +
    theme(strip.text.y.left = element_text(angle = 0), strip.placement = "outside")
}

# A single draw has no between-draw spread. Suppress its whisker.
draw_plot <- function(data, effect, trim) {
  d <- plot_labels(data)
  if (effect) {
    d <- filter(d, effect_condition == "present")
    d$group <- d$model
    d$value <- d$median_estimate
    d$ok <- d$usable
  } else {
    d$group <- d$method
    d$value <- d$median_mean
    d$ok <- d$finite_draws
  }
  d$p10[d$ok < 2] <- d$p90[d$ok < 2] <- NA_real_
  dodge <- position_dodge(width = .65)
  ggplot(d, aes(fraction, value, colour = group, group = group)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "#8093A4") +
    geom_errorbar(aes(ymin = p10, ymax = p90), position = dodge, width = .2, na.rm = TRUE) +
    geom_point(aes(shape = group), position = dodge, size = 3, na.rm = TRUE) +
    facet_wrap(vars(response), scales = "free_y", nrow = 1) +
    scale_colour_manual(values = rep_len(chart_colours, nlevels(d$group)), drop = FALSE) +
    scale_shape_manual(values = rep_len(c(16, 17, 15, 18, 8, 4), nlevels(d$group)), drop = FALSE) +
    guides(colour = guide_legend(nrow = 2, byrow = TRUE), shape = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(x = "Fraction of the analysis population", y = "Signed interaction",
         title = if (effect) "Observed interaction by model" else "Residual interaction by construction",
         subtitle = paste(if (effect) "Median usable estimate." else "Median of the participant means.",
                          trim, "|  Missing points have no eligible estimate."),
         caption = "Whiskers show the 10th to 90th percentiles across draws when at least two estimates are available.")
}

parent_plot <- function(d) {
  unit <- if (d$transformation[1] == "log_rt") "ln units" else "ms"
  profile <- plot_labels(d) |>
    select(method, mean_cse, participant_cse_sd, effect_condition) |>
    tidyr::pivot_longer(c(mean_cse, participant_cse_sd), names_to = "metric", values_to = "value") |>
    mutate(metric = ifelse(metric == "mean_cse", "Mean interaction", "Participant SD"),
           label = formatC(value, digits = if (unit == "ms") 2 else 4, format = "f"))
  ggplot(profile, aes(value, method, colour = effect_condition)) +
    geom_vline(xintercept = 0, linewidth = .45, colour = "#8093A4") +
    geom_point(size = 3.2, na.rm = TRUE) +
    geom_label(aes(label = label), hjust = -.16, label.size = 0, label.padding = grid::unit(.08, "lines"), size = 3.5, na.rm = TRUE) +
    scale_colour_manual(values = c(present = "#143657", null_interaction = "#007873"), guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(.04, .28))) +
    facet_wrap(vars(metric), scales = "free_x", nrow = 1) +
    labs(x = unit, y = NULL, title = "Mean removal and participant variation",
         subtitle = "All participants in the analysis population, before trimming, on the generation scale.",
         caption = "The dark point is the observed benchmark. A mean near zero can coincide with a large change in spread.")
}

variation_plot <- function(d, scale) {
  x <- d |> filter(outlier == "none", transformation == if (scale == "raw") "no_log_rt" else "log_rt") |>
    plot_labels()
  if (!nrow(x)) return(NULL)
  x$label <- ifelse(x$scope == "pooled", "Pooled", tools::toTitleCase(as.character(x$study)))
  x$label[x$study == "primeprobe"] <- "Prime-probe"
  x$label <- factor(x$label, levels = unique(x$label[order(x$scope, x$study)]))
  long <- tidyr::pivot_longer(x, c(sd_ratio, rank_correlation), names_to = "measure", values_to = "value") |>
    mutate(measure = ifelse(measure == "sd_ratio", "SD ratio to observed", "Rank correlation with observed"))
  # Give each study a fixed vertical position even if a point is missing.
  long$position <- as.numeric(long$method) + .75 * (.5 - (as.numeric(long$label) - .5) / nlevels(long$label))
  ggplot(long, aes(value, position, colour = label, shape = label)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "#8093A4") +
    geom_vline(xintercept = 0, linewidth = .4, colour = "#B3C5CE") +
    geom_point(size = 2.8, na.rm = TRUE) +
    scale_y_continuous(breaks = seq_along(levels(x$method)), labels = levels(x$method),
                       limits = c(.5, nlevels(x$method) + .5), expand = expansion()) +
    facet_wrap(vars(measure), scales = "free_x", nrow = 1) +
    scale_colour_manual(values = rep_len(chart_colours, nlevels(x$label))) +
    scale_shape_manual(values = rep_len(c(18, 16, 17, 15, 8, 4), nlevels(x$label))) +
    labs(x = NULL, y = NULL, title = "Do individual differences survive stripping?",
         subtitle = paste("Same participants before trimming on", if (scale == "raw") "raw RT." else "log RT.",
                          "The dashed line marks one on both scales."),
         caption = "An SD ratio of one preserves spread. A Spearman correlation of one preserves rank order. Missing points are undefined.")
}

calibration_plot <- function(rates, alpha, coverage) {
  d <- filter(rates, reference)
  d$model <- display_factor(d$model, model_names)
  d$response <- display_factor(d$scale, c(raw = "Raw RT (ms)", log = "Log RT (ln units)"))
  d$scenario <- paste0("SD ", d$slope_sd, "  /  AR ", d$rho)
  if (coverage) {
    d$value <- d$coverage
    d$lo <- d$coverage_lower
    d$hi <- d$coverage_upper
  } else {
    d$value <- d$rejection_planned
    d$lo <- d$rejection_lower
    d$hi <- d$rejection_upper
  }
  dodge <- position_dodge(width = .7)
  ggplot(d, aes(factor(truth), value, group = model, colour = model)) +
    geom_hline(yintercept = if (coverage) 1 - alpha else alpha, linetype = "dashed", colour = "#8093A4") +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = .2, position = dodge, na.rm = TRUE) +
    geom_point(aes(shape = model), size = 2.4, position = dodge, na.rm = TRUE) +
    facet_grid(scenario ~ response, scales = "free_x") +
    scale_y_continuous(labels = percent_labels, limits = c(0, 1)) +
    scale_colour_manual(values = rep_len(chart_colours, nlevels(d$model))) +
    scale_shape_manual(values = rep_len(c(16, 17, 15, 18, 8), nlevels(d$model))) +
    theme(strip.text.y = element_text(angle = 0)) +
    labs(x = "True interaction on the generating scale", y = if (coverage) "Covered / usable" else "Significant / planned",
         title = if (coverage) "Interval coverage among usable fits" else "Rejection under known effects",
         subtitle = sprintf("%d independent %s per scenario. The dashed line marks %s of %g%%.",
                            d$planned[1], if (d$planned[1] == 1) "dataset" else "datasets",
                            if (coverage) "nominal coverage" else "an alpha",
                            100 * if (coverage) 1 - alpha else alpha),
         caption = if (coverage) "95% Wilson intervals. A missing point means there were no usable fits. Only untrimmed reference data are shown."
                   else "95% Wilson intervals for rejection. Only unmodified, untrimmed fits are shown.")
}

render_figures <- function(state, receipt) {
  suppressPackageStartupMessages(library(ggplot2))
  old <- theme_set(report_theme())
  on.exit(theme_set(old))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  dir <- state$paths$rendered
  alpha <- state$config$alpha
  files <- names(readRDS(receipt)$files)
  read <- function(name) {
    path <- files[basename(files) == paste0(name, ".csv")]
    if (!length(path)) return(NULL)
    tibble::as_tibble(data.table::fread(path, na.strings = "NA", data.table = FALSE))
  }
  if (state$config$mode == "calibration") {
    rates <- read("calibration")
    height <- max(5, 2.8 + 1.8 * nrow(distinct(rates, slope_sd, rho)))
    plots <- c(save_figure(calibration_plot(rates, alpha, FALSE), dir, "calibration", 12, height),
               save_figure(calibration_plot(rates, alpha, TRUE), dir, "coverage", 12, height))
  } else {
    rates <- read("detection_rates")
    health <- read("fit_health")
    residuals <- read("residual_summary")
    effects <- read("effect_estimates")
    parents <- read("parent_diagnostics")
    plots <- c(save_figure(health_plot(health), dir, "health", 12, 4 + .32 * n_distinct(health$model)),
               study_plots(read("study_estimates"), read("participant_contrasts"),
                           read("full_cohort_estimates"), alpha, dir))
    if (!is.null(parents)) plots <- c(plots, save_figure(parent_plot(parents), dir, "parent_profile", 12))
    variation <- read("study_variation")
    if (!is.null(variation)) {
      chart <- variation_plot(variation, state$config$null_scale)
      if (!is.null(chart)) plots <- c(plots, save_figure(chart, dir, "study_variation", 13, 7))
    }
    # Split the full grid by trimming rule to keep the labels legible.
    trims <- c(intersect("none", unique(rates$outlier)), setdiff(unique(rates$outlier), "none"))
    for (trim in trims) {
      suffix <- if (trim == trims[1]) "" else paste0("-", trim)
      x <- filter(rates, outlier == trim)
      label <- if (trim == "none") "No trimming" else paste("Trimming with", gsub("_", " ", trim))
      plots <- c(plots,
        save_figure(detection_plot(x, alpha, label), dir, paste0("detection", suffix),
                    12, max(4.5, 2.6 + .39 * nrow(distinct(x, strip_method, model)))),
        save_figure(draw_plot(filter(residuals, outlier == trim), FALSE, label),
                    dir, paste0("residuals", suffix), 12))
      if ("present" %in% x$effect_condition)
        plots <- c(plots, save_figure(draw_plot(filter(effects, outlier == trim), TRUE, label),
                                      dir, paste0("observed_effects", suffix), 12))
    }
  }
  c(plots, report_index(state, read, files, plots))
}
