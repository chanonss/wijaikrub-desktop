# Assumption checks. Shapiro-Wilk: the values (one sample), the differences (paired) or the model residuals.
# Levene's test is centred on the median. NA with a "problem" means the test was not run.
checks <- assumption_compute(data, settings)
for (label in names(checks)) {
  analyses[[paste("Assumption checks:", label)]] <- Filter(Negate(is.null), checks[[label]][c("shapiro", "levene")])
  values <- checks[[label]]$values
  if (isTRUE(settings$qq_plot) && length(values) >= 3 && stats::sd(values) > 0) {
    plot_regression_qq(values, if (is.null(settings$group) && is.null(settings$treatment)) "z" else "Standardized residual")
    graphics::title(label)
  }
}
