# A small, transparent summary helper; SD is the sample standard deviation.
describe <- function(series) {
  do.call(rbind, lapply(names(series), function(label) {
    x <- series[[label]]
    data.frame(Variable = label, n = length(x),
      Mean = if (length(x)) mean(x) else NA_real_,
      SD = if (length(x) > 1) stats::sd(x) else NA_real_,
      check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
analyses <- summaries <- usage <- list()
