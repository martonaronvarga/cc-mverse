# Derive the strategy inventory from the same resolved model specifications as fitting.
build_analysis_strategy_table <- function(config) {
  grid <- tidyr::expand_grid(model = names(config$models), transformation = config$transformations)
  rows <- lapply(seq_len(nrow(grid)), function(i) {
    model <- grid$model[i]
    transformation <- grid$transformation[i]
    spec <- config$models[[model]]
    data.frame(strategy_id = paste(model, transformation, sep = "__"), model = model,
               model_family = spec$type, outcome_scale = transformation, alpha = config$alpha,
               formula_full = spec$formula_full, formula_null = spec$formula_null %||% NA_character_,
               primary_test = switch(spec$type, rmanova = "Complete participant contrast",
                                     lmm = "REML with Satterthwaite df", lm = "Participant fixed effects"),
               comparator = if (spec$type == "lmm") "One-df interaction ML likelihood ratio" else NA_character_,
               denominator_rule = "All planned fits and usable primary fits reported separately")
  })
  dplyr::bind_rows(rows)
}

write_analysis_strategy_table <- function(output_path, config) {
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  write.csv(build_analysis_strategy_table(config), output_path, row.names = FALSE)
  invisible(output_path)
}
