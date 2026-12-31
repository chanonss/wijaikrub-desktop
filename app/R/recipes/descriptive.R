# Build the same finite-valued series as WijaiKrub.
if (settings$layout == "wide") {
  series <- lapply(data[settings$variables], function(x) x[is.finite(x)])
} else {
  categories <- as.character(data[[settings$category]])
  valid <- !is.na(categories) & nzchar(trimws(categories))
  category_levels <- unique(categories[valid])
  series <- stats::setNames(lapply(category_levels, function(level) {
    x <- data[[settings$observed_value]][valid & categories == level]
    x[is.finite(x)]
  }), category_levels)
}
for (label in names(series)) {
  x <- series[[label]]
  n <- length(x)
  spread <- if (n > 1) stats::sd(x) else NA_real_
  # Adjusted sample skewness and excess kurtosis, matching WijaiKrub.
  skewness <- kurtosis <- NA_real_
  if (is.finite(spread) && spread > 0) {
    z <- (x - mean(x)) / spread
    if (n >= 3) skewness <- n / ((n - 1) * (n - 2)) * sum(z^3)
    if (n >= 4) kurtosis <- n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4) -
      3 * (n - 1)^2 / ((n - 2) * (n - 3))
  }
  available <- c(n = n, mean = if (n) mean(x) else NA_real_,
    median = if (n) stats::median(x) else NA_real_, sd = spread,
    iqr = if (n) stats::IQR(x) else NA_real_, min = if (n) min(x) else NA_real_,
    max = if (n) max(x) else NA_real_, skewness = skewness, kurtosis = kurtosis)
  selected <- setdiff(settings$statistics, c("frequency", "shapiro"))
  selected_statistics <- data.frame(Statistic = selected, Value = available[selected])
  outputs <- list(statistics = selected_statistics)
  if ("shapiro" %in% settings$statistics) outputs$shapiro <- assumption_shapiro(x)
  if ("frequency" %in% settings$statistics) {
    values <- sort(unique(x))
    counts <- vapply(values, function(value) sum(x == value), integer(1))
    outputs$frequency <- data.frame(Value = values, Frequency = counts, Percent = 100 * counts / n)
  }
  analyses[[label]] <- outputs
  summaries[[label]] <- describe(stats::setNames(list(x), label))
  usage[[label]] <- c(used = n)
}
# Only the plots selected in WijaiKrub are drawn.
plot_series <- series[lengths(series) > 0]
if ("histogram" %in% settings$visualizations && length(plot_series)) {
  for (label in names(plot_series)) graphics::hist(plot_series[[label]], main = label, xlab = "Value")
}
if ("boxplot" %in% settings$visualizations && length(plot_series)) {
  graphics::boxplot(plot_series, horizontal = TRUE, las = 1, xlab = "Value")
}
if ("qq" %in% settings$visualizations) {
  for (label in names(plot_series)) if (length(plot_series[[label]]) >= 3 && stats::sd(plot_series[[label]]) > 0) {
    plot_regression_qq(plot_series[[label]], "z")
    graphics::title(label)
  }
}
