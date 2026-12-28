# Use the same complete pairs for both the test and descriptive summaries.
keep <- stats::complete.cases(data[[settings$first]], data[[settings$second]])
x <- data[[settings$first]][keep]
y <- data[[settings$second]][keep]
label <- paste(settings$first, "vs", settings$second)
analyses[[label]] <- stats::t.test(x, y, paired = TRUE,
  alternative = settings$alternative, conf.level = 0.95)
summaries[[label]] <- describe(stats::setNames(list(x, y, x - y),
  c(settings$first, settings$second,
    paste0("Difference (", settings$first, " - ", settings$second, ")"))))
usage[[label]] <- c(used = sum(keep), excluded = sum(!keep))
