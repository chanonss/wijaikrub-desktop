# Cohen's d: first minus second measurement, or mean minus mu.
for (label in names(analyses)) {
  analyses[[label]] <- list(t_test = analyses[[label]], cohens_d = if (!is.null(settings$first)) cohens_d(x - y) else
    cohens_d(data[[label]][!is.na(data[[label]])], mu = settings$mu))
}
