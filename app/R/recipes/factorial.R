# Factorial ANOVA; Type III sums of squares (sum-to-zero contrasts), base R only.
# Pairwise comparisons use the model's error term and adjusted means (equal to the ordinary means when
# every combination has the same number of rows). Missing rows are excluded separately for each outcome.
for (column in c(settings$factors, settings$block)) data[[column]] <- analysis_factor(data[[column]], column)
computed <- factorial_compute(data, settings$outcomes, settings$factors, settings$interactions,
  settings$block, settings$posthoc, settings$require_sig, alpha,
  simple = settings$simple, simple_sig = settings$simple_sig)
for (outcome in settings$outcomes) {
  r <- computed[[outcome]]
  analyses[[outcome]] <- list(anova = r$anova, means = lapply(r$means, `[[`, "table"),
    pairwise_p = Filter(Negate(is.null), lapply(r$means, `[[`, "pairs")), simple_effects = r$simple,
    assumptions = r$assumptions)
  summaries[[outcome]] <- describe(r$series)
  usage[[outcome]] <- c(used = r$n_used, excluded = r$excluded)
  # Interaction plots: significant interactions, or the first one in the model.
  effects <- Filter(function(m) length(m$term) > 1L, r$means)
  chosen <- Filter(function(m) m$significant && !m$covered, effects)
  if (!length(chosen)) chosen <- utils::head(effects, 1L)
  for (effect in chosen) plot_factorial_interaction(effect, outcome)
}
