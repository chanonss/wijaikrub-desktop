# Standalone ggplot2 plot reproduction
library(ggplot2)
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a
if (!exists("format_fixed")) format_fixed <- function(x, digits = 3L) formatC(x, format = "f", digits = digits)
if (!exists("format_stat")) format_stat <- function(x, kind = "other") format_fixed(x, 2L)

built <- do.call(plot_analysis, c(list(data = data, plot_kind = settings$plot_kind), settings))
analyses[["Plot summary"]] <- built$table
print(built$gg_plot)
