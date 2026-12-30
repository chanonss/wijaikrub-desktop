# Effect sizes (eta squared, partial eta squared, omega squared) from each ANOVA table.
for (label in names(analyses)) {
  source_table <- analyses[[label]]$anova
  if (is.data.frame(source_table)) {
    rows <- seq_len(nrow(source_table) - 1)  # the last row is the total
    analyses[[label]]$effect_sizes <- data.frame(term = utils::head(source_table$label[rows], -1),
      anova_effect_sizes(source_table$ss[rows], source_table$df[rows]))
  } else {
    source_table <- source_table[[1]]
    analyses[[label]]$effect_sizes <- data.frame(term = utils::head(trimws(rownames(source_table)), -1),
      anova_effect_sizes(source_table[["Sum Sq"]], source_table[["Df"]]))
  }
}
