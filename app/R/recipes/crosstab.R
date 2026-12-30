# Contingency table, chi-square and Fisher's exact test. Rows with a missing value are left out.
for (column in c(settings$row, settings$column)) data[[column]] <- analysis_factor(data[[column]], column)
computed <- crosstab_compute(data[[settings$row]], data[[settings$column]], settings$fisher)
label <- paste(settings$row, "x", settings$column)
analyses[[label]] <- computed[setdiff(names(computed), c("used", "excluded"))]
usage[[label]] <- c(used = computed$used, excluded = computed$excluded)
if (isTRUE(settings$bar)) plot_crosstab(computed$counts, settings$row, settings$column)
