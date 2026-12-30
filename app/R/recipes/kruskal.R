# Kruskal-Wallis test with optional pairwise comparison. Missing rows are excluded separately for each outcome.
group_values <- analysis_factor(data[[settings$group]], settings$group)
for (outcome in settings$outcomes) {
  keep <- stats::complete.cases(data[[outcome]], group_values)
  y <- data[[outcome]][keep]
  g <- droplevels(group_values[keep])
  series <- split(y, g)
  analyses[[outcome]] <- list(groups = np_summary(series, split(rank(y), g)), kruskal_wallis = np_kruskal(y, g),
    pairs = switch(settings$posthoc, dunn = np_dunn(y, g), dscf = np_dscf(y, g)))
  summaries[[outcome]] <- describe(series)
  usage[[outcome]] <- c(used = sum(keep), excluded = sum(!keep))
  if (isTRUE(settings$boxplot)) plot_np_boxplot(series, settings$group, outcome)
}
