# Factor levels preserve the group order used for one-sided hypotheses.
group_values <- droplevels(analysis_factor(data[[settings$group]], settings$group))
for (outcome in settings$outcomes) {
  keep <- stats::complete.cases(data[[outcome]], group_values)
  y <- data[[outcome]][keep]
  g <- droplevels(group_values[keep])
  # var.equal = FALSE gives Welch's test; TRUE gives Student's test.
  analyses[[outcome]] <- stats::t.test(y ~ g, var.equal = settings$var_equal,
    alternative = settings$alternative, conf.level = 0.95)
  summaries[[outcome]] <- describe(split(y, g))
  usage[[outcome]] <- c(used = sum(keep), excluded = sum(!keep))
}
