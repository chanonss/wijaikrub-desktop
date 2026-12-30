# Linear regression, all predictors entered together. Categories are compared with their first level.
for (column in settings$factors) data[[column]] <- analysis_factor(data[[column]], column)
computed <- regression_compute(data, settings$outcome, settings$covariates, settings$factors)
analyses[[settings$outcome]] <- computed[c("fit", "coefficients", "shapiro", "durbin_watson")]
usage[[settings$outcome]] <- c(used = computed$used, excluded = computed$excluded)
if (isTRUE(settings$residual_plot)) plot_regression_residuals(computed$fitted, computed$residuals)
if (isTRUE(settings$qq_plot)) plot_regression_qq(computed$residuals)
