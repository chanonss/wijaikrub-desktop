# Exclude missing values separately for each selected outcome.
for (outcome in settings$outcomes) {
  x <- data[[outcome]]
  x <- x[!is.na(x)]
  analyses[[outcome]] <- stats::t.test(x, mu = settings$mu,
    alternative = settings$alternative, conf.level = 0.95)
  summaries[[outcome]] <- describe(stats::setNames(list(x), outcome))
  usage[[outcome]] <- c(used = length(x), excluded = nrow(data) - length(x))
}
