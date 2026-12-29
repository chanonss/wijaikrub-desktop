# Pairwise Correlation Matrix using base R stats::cor.test()
vars <- settings$variables
alternative <- switch(settings$hypothesis, pos = "greater", neg = "less", "two.sided")
conf_level <- as.numeric(settings$ci_width) / 100
methods <- c(
  if (isTRUE(settings$pearson)) "pearson",
  if (isTRUE(settings$spearman)) "spearman",
  if (isTRUE(settings$kendall)) "kendall"
)

for (i in seq_along(vars)) {
  for (j in seq_along(vars)) {
    if (i <= j) next
    x <- data[[vars[i]]]
    y <- data[[vars[j]]]
    ok <- is.finite(x) & is.finite(y)
    for (m in methods) {
      label <- paste0(vars[i], " x ", vars[j], " (", m, ")")
      analyses[[label]] <- stats::cor.test(x[ok], y[ok],
        method = m, alternative = alternative, conf.level = conf_level)
      usage[[label]] <- c(used = sum(ok), excluded = nrow(data) - sum(ok))
    }
  }
}
