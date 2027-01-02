# Factor levels preserve the group order used for one-sided hypotheses: group 1 is the first level.
rows_before <- nrow(data)
if (identical(settings$missing, "listwise")) data <- data[stats::complete.cases(data[c(settings$outcomes, settings$group)]), , drop = FALSE]
group_values <- droplevels(analysis_factor(data[[settings$group]], settings$group))
for (outcome in settings$outcomes) {
  keep <- stats::complete.cases(data[[outcome]], group_values)
  series <- split(data[[outcome]][keep], group_values[keep])
  # One row per test: statistic, p, difference, effect size (size), their intervals, and the Bayes factor (bf).
  analyses[[outcome]] <- independent_compute(series, settings)
  summaries[[outcome]] <- describe(series)
  usage[[outcome]] <- c(used = sum(keep), excluded = rows_before - sum(keep))
  if (isTRUE(settings$mean_plot)) plot_group_means(series, settings$group, outcome)
}
