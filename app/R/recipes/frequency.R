for (variable in settings$variables) {
  x <- data[[variable]]
  native <- epiDisplay::tab1(x, decimal = 2, cum.percent = FALSE,
    graph = FALSE, missing = TRUE)
  counts <- table(x, useNA = "ifany")
  # Percentages include missing observations in their denominator.
  frequency <- data.frame(Value = names(counts), Frequency = as.integer(counts),
    Percent = 100 * as.numeric(counts) / sum(counts))
  analyses[[variable]] <- list(native = native, frequency = frequency)
  # Summarize only variables explicitly marked as quantitative.
  if (variable %in% settings$quantitative) {
    summaries[[variable]] <- describe(stats::setNames(list(x[is.finite(x)]), variable))
  }
  usage[[variable]] <- c(used = length(x), missing = sum(is.na(x)))
}
