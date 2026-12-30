# Principal component analysis of the correlation matrix.
computed <- pca_compute(data, settings$variables, rotation = settings$rotation, number = settings$number,
  min_eigen = settings$min_eigen, components = settings$components)
analyses[["Component loadings"]] <- computed$loadings
analyses[["Uniqueness"]] <- computed$uniqueness
analyses[["SS loadings"]] <- computed$explained
analyses[["Component correlations"]] <- computed$component_correlations
analyses[["Eigenvalues"]] <- computed$eigenvalues
if (!is.null(computed$random_eigenvalues)) analyses[["Mean eigenvalues of random data"]] <- computed$random_eigenvalues
if (!is.null(computed$kmo)) analyses[["KMO"]] <- c(overall = computed$kmo$overall, computed$kmo$each)
if (!is.null(computed$bartlett)) analyses[["Bartlett's test"]] <- computed$bartlett
for (label in names(analyses)) usage[[label]] <- c(used = computed$used, excluded = computed$excluded)
scores <- computed$scores  # component scores of the rows used
if (isTRUE(settings$scree)) plot_pca_scree(computed$eigenvalues, computed$random_eigenvalues,
  if (identical(settings$number, "eigen")) settings$min_eigen)
if (isTRUE(settings$biplot) && computed$components > 1) plot_pca_biplot(computed$scores, computed$structure,
  computed$explained / length(settings$variables) * 100,
  if (length(settings$biplot_label) == 1) data[[settings$biplot_label]][computed$complete])
