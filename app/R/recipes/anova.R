# .response, .treatment, and .block map to the selected column names below.
# Missing rows are excluded separately for each outcome.
for (outcome in settings$outcomes) {
  columns <- c(outcome, settings$treatment, settings$block)
  keep <- stats::complete.cases(data[columns])
  model_data <- data[keep, columns, drop = FALSE]
  model_frame <- data.frame(
    .response = model_data[[outcome]],
    .treatment = analysis_factor(model_data[[settings$treatment]], settings$treatment)
  )
  if (is.null(settings$block)) {
    model <- stats::aov(.response ~ .treatment, data = model_frame)
  } else {
    model_frame$.block <- analysis_factor(model_data[[settings$block]], settings$block)
    # RCBD: block first, then treatment; sequential (Type I) sums of squares.
    model <- stats::aov(.response ~ .block + .treatment, data = model_frame)
  }
  anova_table <- summary(model)
  treatment_p <- anova_table[[1]][".treatment", "Pr(>F)"]
  posthoc <- NULL
  # Match WijaiKrub: post hoc is optional; when chosen it runs only when treatment p <= alpha.
  if (!is.null(settings$posthoc) && nzchar(settings$posthoc) && settings$posthoc != "none" &&
      is.finite(treatment_p) && treatment_p <= alpha) {
    posthoc <- switch(settings$posthoc,
      DMRT = agricolae::duncan.test(model, ".treatment", alpha = alpha, group = TRUE, console = FALSE),
      LSD = agricolae::LSD.test(model, ".treatment", alpha = alpha, group = TRUE, console = FALSE),
      HSD = agricolae::HSD.test(model, ".treatment", alpha = alpha, group = TRUE,
        unbalanced = TRUE, console = FALSE)
    )
  }
  analyses[[outcome]] <- list(anova = anova_table, posthoc = posthoc)
  summaries[[outcome]] <- describe(split(model_frame$.response, model_frame$.treatment))
  usage[[outcome]] <- c(used = sum(keep), excluded = sum(!keep))
}
