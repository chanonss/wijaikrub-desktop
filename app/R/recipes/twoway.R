# Two-way (full factorial) ANOVA with interaction; Type III sums of squares (sum-to-zero contrasts).
# Post-hoc letters use the full model's error term: cell means when the interaction is significant,
# otherwise the significant main effects. Missing rows are excluded separately for each outcome.
for (column in c(settings$factor_a, settings$factor_b, settings$block)) {
  data[[column]] <- analysis_factor(data[[column]], column)
}
computed <- twoway_compute(data, settings$outcomes, settings$factor_a, settings$factor_b,
  settings$block, settings$posthoc, alpha)
for (outcome in settings$outcomes) {
  r <- computed[[outcome]]
  analyses[[outcome]] <- list(anova = r$anova, cells = r$cells, main_a = r$main_a, main_b = r$main_b,
    assumptions = r$assumptions, posthoc = r$posthoc)
  summaries[[outcome]] <- describe(r$series)
  usage[[outcome]] <- c(used = r$n_used, excluded = r$excluded)
}
# Interaction plot of the A x B cell means for each outcome.
for (outcome in settings$outcomes) {
  plot_twoway_interaction(computed[[outcome]]$cells, outcome, settings$factor_a, settings$factor_b)
}
