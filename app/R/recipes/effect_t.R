# Cohen's d: first group minus second group, first minus second measurement, or mean minus mu.
for (label in names(analyses)) {
  analyses[[label]] <- list(t_test = analyses[[label]], cohens_d = if (!is.null(settings$group)) {
    parts <- split(data[[label]], group_values)
    cohens_d(parts[[1]][!is.na(parts[[1]])], parts[[2]][!is.na(parts[[2]])], pooled = settings$var_equal)
  } else if (!is.null(settings$first)) cohens_d(x - y) else
    cohens_d(data[[label]][!is.na(data[[label]])], mu = settings$mu))
}
