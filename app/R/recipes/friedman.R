# Friedman test on the rows that are complete for every variable.
keep <- stats::complete.cases(data[settings$variables])
values <- as.matrix(data[keep, settings$variables, drop = FALSE])
ranks <- t(apply(values, 1, rank))
series <- lapply(stats::setNames(settings$variables, settings$variables), function(name) values[, name])
analyses[["Friedman"]] <- list(variables = np_summary(series, lapply(seq_along(series), function(j) ranks[, j])),
  friedman = np_friedman(values), pairs = if (identical(settings$posthoc, "durbin")) np_durbin(values))
summaries[["Friedman"]] <- describe(series)
usage[["Friedman"]] <- c(used = sum(keep), excluded = sum(!keep))
if (isTRUE(settings$boxplot)) plot_np_boxplot(series, "", "ค่า")
