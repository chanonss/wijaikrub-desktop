# Effect sizes for the t-tests and ANOVA tables, plus helpers shared by the newer analyses.
# cohens_d() and anova_effect_sizes() use base R only: the exported script embeds them unchanged.

EFFECT_RECIPE_FUNCTIONS <- c("cohens_d", "anova_effect_sizes")

# One sample / paired differences: (mean - mu) / S.D. Two groups: difference (first - second) over the
# pooled S.D. (Student) or over the root of the average variance (Welch).
cohens_d <- function(x, y = NULL, mu = 0, pooled = FALSE) {
  if (is.null(y)) return((mean(x) - mu) / stats::sd(x))
  weights <- if (pooled) c(length(x), length(y)) - 1 else c(1, 1)
  (mean(x) - mean(y)) / sqrt(sum(weights * c(stats::var(x), stats::var(y))) / sum(weights))
}
# `ss` and `df`: the terms of the ANOVA table followed by the error row.
anova_effect_sizes <- function(ss, df) {
  terms <- seq_len(length(ss) - 1L)
  error <- length(ss)
  mse <- ss[error] / df[error]
  data.frame(eta = ss[terms] / sum(ss), partial_eta = ss[terms] / (ss[terms] + ss[error]),
    omega = (ss[terms] - df[terms] * mse) / (sum(ss) + mse))
}

# Three decimals unless the user chose another number under "decimal places".
format_effect <- function(value) vapply(value, function(v) {
  digits <- display_digits("other")
  if (is.na(v)) "" else format_fixed(v, if (is.na(digits)) 3L else digits)
}, "", USE.NAMES = FALSE)
# The marker belongs to the test statistic, never to the p-value.
starred_stat <- function(value, p) paste0(vapply(value, format_stat, "", USE.NAMES = FALSE),
  ifelse(!is.na(p) & p <= HET_ANALYTICS_ALPHA, "*", ""))
format_df <- function(value) if (abs(value - round(value)) < 1e-9) as.character(round(value)) else format_fixed(value, 1L)
SIGNIFICANCE_NOTE <- paste0("* หมายถึง มีนัยสำคัญทางสถิติที่ระดับ ", format(HET_ANALYTICS_ALPHA), " (p ≤ ", format(HET_ANALYTICS_ALPHA), ")")

COHENS_D_NOTE <- "เกณฑ์ของ Cohen: 0.2 เล็ก · 0.5 ปานกลาง · 0.8 ใหญ่"
cohens_d_meaning <- function(d) c("น้อยมาก", "เล็ก", "ปานกลาง", "ใหญ่")[findInterval(abs(d), c(0.2, 0.5, 0.8)) + 1L]
add_cohens_d <- function(table, d, label = FALSE) {
  table[["Cohen's d"]] <- format_effect(d)
  if (isTRUE(label)) table[["ความหมาย"]] <- cohens_d_meaning(d)
  table
}
t_statistics_table <- function(name, test, d = NULL, label = FALSE) {
  table <- data.frame(`ตัวแปรตาม` = name, t = starred_stat(unname(test$statistic), test$p.value),
    df = format_df(unname(test$parameter)), `p-value` = format_p(test$p.value), check.names = FALSE, stringsAsFactors = FALSE)
  if (is.null(d)) table else add_cohens_d(table, d, label)
}

# The Levene part of the line under the two-way and factorial tables. `series`: the values of each combination.
levene_text <- function(p, series) if (min(lengths(series)) < 3L) "ไม่ได้ทดสอบ Levene เพราะมีชุดที่ไม่ถึง 3 ซ้ำ" else paste0("Levene p = ", p)

# Adds the chosen columns to an ANOVA table whose last two rows are the error and the total.
add_anova_effects <- function(table, ss, df, eta = FALSE, partial_eta = FALSE, omega = FALSE) {
  rows <- seq_len(nrow(table) - 1L)
  sizes <- anova_effect_sizes(ss[rows], df[rows])
  if (isTRUE(eta)) table[["η²"]] <- c(format_effect(sizes$eta), "", "")
  if (isTRUE(partial_eta)) table[["η²p"]] <- c(format_effect(sizes$partial_eta), "", "")
  if (isTRUE(omega)) table[["ω²"]] <- c(format_effect(sizes$omega), "", "")
  table
}
anova_effect_note <- function(eta = FALSE, partial_eta = FALSE, omega = FALSE) {
  shown <- c("η²", "η²p", "ω²")[c(isTRUE(eta), isTRUE(partial_eta), isTRUE(omega))]
  if (length(shown)) paste0("เกณฑ์ของ ", paste(shown, collapse = ", "), ": 0.01 เล็ก · 0.06 ปานกลาง · 0.14 ใหญ่")
}

# ---- Plots attached to a result as list(kind, title, file, width, height, <data>) ----
REPORT_MAX_PLOTS <- 8L
draw_report_plot <- function(plot) switch(plot$kind,
  crosstab = plot_crosstab(plot$counts, plot$row, plot$column),
  boxplot = plot_np_boxplot(plot$series, plot$xlab, plot$ylab),
  means = plot_group_means(plot$series, plot$xlab, plot$ylab),
  residual = plot_regression_residuals(plot$fitted, plot$residuals),
  qq = plot_regression_qq(plot$residuals, plot$ylab %||% "Standardized residual"),
  stop("Unknown plot"))
report_plot_png <- function(plot, file, res = 200) penalty_png(file, plot$width, plot$height, function() draw_report_plot(plot), res = res)
report_plot_word_size <- function(plot) { width <- min(6, plot$width); c(width, width * plot$height / plot$width) }
# Category names under an axis: written flat when they fit, slanted otherwise.
plot_axis_labels <- function(at, labels) {
  labels <- ifelse(nchar(labels) > 28L, paste0(substr(labels, 1L, 27L), "\u2026"), labels)
  room <- min(diff(c(at, at[length(at)] + if (length(at) > 1L) diff(at)[1L] else 1)))
  if (all(graphics::strwidth(labels, cex = 0.9) < room * 0.95)) {
    graphics::axis(1, at = at, labels = labels, tick = FALSE, cex.axis = 0.9, col.axis = "#1F2937")
  } else {
    base <- graphics::par("usr")[3L] - 0.03 * diff(graphics::par("usr")[3:4])
    graphics::text(at, base, labels, srt = 30, adj = c(1, 1), xpd = NA, cex = 0.8, col = "#1F2937")
  }
}
