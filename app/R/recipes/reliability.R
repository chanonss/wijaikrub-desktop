# Reliability of a scale: Cronbach's alpha, McDonald's omega (one factor) and item statistics.
computed <- reliability_compute(data, settings$variables, reverse = settings$reverse,
  scale_min = settings$scale_min, scale_max = settings$scale_max)
analyses[["Scale reliability"]] <- computed$scale
analyses[["Item reliability"]] <- computed$item_statistics
analyses[["Inter-item correlations"]] <- computed$correlations
for (label in names(analyses)) usage[[label]] <- c(used = computed$used, excluded = computed$excluded)
if (isTRUE(settings$heatmap)) {
  plot_reliability_heatmap(computed$correlations,
    paste0(settings$variables, ifelse(settings$variables %in% settings$reverse, " (R)", "")))
}
