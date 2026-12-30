# Wilcoxon signed-rank test on complete pairs; pairs without a difference are not ranked.
keep <- stats::complete.cases(data[c(settings$first, settings$second)])
series <- list(data[[settings$first]][keep], data[[settings$second]][keep])
names(series) <- c(settings$first, settings$second)
label <- paste(settings$first, "vs", settings$second)
analyses[[label]] <- np_wilcoxon(series[[1]], series[[2]])
summaries[[label]] <- describe(series)
usage[[label]] <- c(used = sum(keep), excluded = sum(!keep))
if (isTRUE(settings$boxplot)) plot_np_boxplot(series, "", "ค่า")
