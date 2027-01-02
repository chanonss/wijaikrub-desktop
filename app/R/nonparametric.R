# Rank-based tests: Mann-Whitney U, Wilcoxon signed-rank, Kruskal-Wallis and Friedman.
# The functions in NONPARAMETRIC_RECIPE_FUNCTIONS use base R only and are embedded in the exported script.
#
#   * Mann-Whitney / Wilcoxon: exact p-value below 50 observations, otherwise the normal approximation with
#     continuity correction. Like jamovi, tied differences in the Wilcoxon test also use the approximation.
#     R before 4.6 has no exact Mann-Whitney p-value for tied data and approximates it;
#   * effect size of both = rank-biserial correlation;
#   * Dunn (1964): z from the mean ranks with tie correction, Bonferroni-adjusted p-values;
#   * DSCF: pairwise two-sample rank tests referred to the studentized range (Critchlow & Fligner, 1991);
#   * Durbin-Conover (Conover, 1999): t-test on the rank sums after a Friedman test, unadjusted.

KRUSKAL_POSTHOC <- c(none = "ไม่เปรียบเทียบ", dunn = "Dunn (Bonferroni)", dscf = "Dwass-Steel-Critchlow-Fligner (DSCF)")
FRIEDMAN_POSTHOC <- c(none = "ไม่เปรียบเทียบ", durbin = "Durbin-Conover")
NONPARAMETRIC_RECIPE_FUNCTIONS <- c("np_summary", "np_mann_whitney", "np_wilcoxon", "np_kruskal", "np_dunn", "np_dscf",
  "np_friedman", "np_durbin", "plot_axis_labels", "plot_np_boxplot")

np_summary <- function(series, ranks) {
  quartile <- function(probability) vapply(series, stats::quantile, 0, probs = probability, names = FALSE)
  data.frame(level = names(series), n = lengths(series), median = vapply(series, stats::median, 0),
    iqr = quartile(0.75) - quartile(0.25), mean_rank = vapply(ranks, mean, 0), row.names = NULL, stringsAsFactors = FALSE)
}
np_mann_whitney <- function(x, y, alternative = "two.sided") {
  exact <- length(x) < 50 && length(y) < 50
  test <- suppressWarnings(stats::wilcox.test(x, y, alternative = alternative, exact = exact, correct = TRUE))
  first <- unname(test$statistic)
  pairs <- as.numeric(length(x)) * length(y)
  # r > 0: values of the first group tend to be larger.
  c(statistic = min(first, pairs - first), p = test$p.value, r = 2 * first / pairs - 1)
}
np_wilcoxon <- function(x, y) {
  difference <- (x - y)[x != y]
  exact <- length(difference) < 50 && !anyDuplicated(abs(difference))
  test <- suppressWarnings(stats::wilcox.test(difference, exact = exact, correct = TRUE))
  total <- sum(rank(abs(difference)))
  c(statistic = unname(test$statistic), p = test$p.value, r = 2 * unname(test$statistic) / total - 1)
}
np_kruskal <- function(y, group) {
  test <- stats::kruskal.test(y, group)
  c(statistic = unname(test$statistic), df = unname(test$parameter), p = test$p.value,
    epsilon = unname(test$statistic) / (length(y) - 1))
}
np_dunn <- function(y, group) {
  pairs <- utils::combn(levels(group), 2)
  ranks <- tapply(rank(y), group, mean)
  size <- table(group)
  n <- length(y)
  ties <- as.numeric(table(y))
  spread <- n * (n + 1) / 12 - sum(ties^3 - ties) / (12 * (n - 1))
  z <- as.vector((ranks[pairs[1, ]] - ranks[pairs[2, ]]) / sqrt(spread * (1 / size[pairs[1, ]] + 1 / size[pairs[2, ]])))
  data.frame(first = pairs[1, ], second = pairs[2, ], statistic = z,
    p = pmin(1, 2 * stats::pnorm(-abs(z)) * ncol(pairs)), stringsAsFactors = FALSE)
}
np_dscf <- function(y, group) {
  pairs <- utils::combn(levels(group), 2)
  w <- apply(pairs, 2, function(pair) {
    a <- y[group == pair[1]]; b <- y[group == pair[2]]
    n <- length(a) + length(b)
    ties <- as.numeric(table(c(a, b)))
    variance <- length(a) * length(b) / 12 * (n + 1 - sum(ties^3 - ties) / (n * (n - 1)))
    if (variance <= 0) return(0)
    sqrt(2) * (sum(rank(c(a, b))[seq_along(a)]) - length(a) * (n + 1) / 2) / sqrt(variance)
  })
  data.frame(first = pairs[1, ], second = pairs[2, ], statistic = w,
    p = stats::ptukey(abs(w), nlevels(group), Inf, lower.tail = FALSE), stringsAsFactors = FALSE)
}
np_friedman <- function(values) {
  test <- stats::friedman.test(values)
  c(statistic = unname(test$statistic), df = unname(test$parameter), p = test$p.value,
    kendall_w = unname(test$statistic) / (nrow(values) * (ncol(values) - 1)))
}
np_durbin <- function(values) {
  ranks <- t(apply(values, 1, rank))
  n <- nrow(ranks); k <- ncol(ranks)
  sums <- colSums(ranks)
  df <- (n - 1) * (k - 1)
  spread <- sqrt(2 * (n * sum(ranks^2) - sum(sums^2)) / df)
  pairs <- utils::combn(k, 2)
  statistic <- (sums[pairs[1, ]] - sums[pairs[2, ]]) / spread
  data.frame(first = colnames(values)[pairs[1, ]], second = colnames(values)[pairs[2, ]], statistic = unname(statistic),
    p = unname(2 * stats::pt(-abs(statistic), df)), stringsAsFactors = FALSE)
}

plot_np_boxplot <- function(series, xlab, ylab) {
  old <- graphics::par(mar = c(4.6, 4.6, 1, 1), mgp = c(2.9, 0.7, 0))
  on.exit(graphics::par(old), add = TRUE)
  graphics::boxplot(unname(series), col = "#DDD6FE", border = "#5B21B6", las = 1, xaxt = "n", outpch = 19, outcex = 0.6, boxwex = 0.55,
    ylab = ylab, col.axis = "#1F2937", col.lab = "#1F2937", frame.plot = FALSE)
  plot_axis_labels(seq_along(series), names(series))
  graphics::title(xlab = xlab, line = 3.4, col.lab = "#1F2937")
  invisible(NULL)
}

np_summary_table <- function(summary, name, median = TRUE, mean_rank = TRUE) {
  show <- function(values) vapply(values, function(v) format_fixed(v, if (is.na(display_digits("mean"))) 2L else display_digits("mean")), "")
  out <- stats::setNames(data.frame(summary$level, summary$n, stringsAsFactors = FALSE), c(name, "n"))
  if (isTRUE(median)) { out[["มัธยฐาน"]] <- show(summary$median); out[["IQR"]] <- show(summary$iqr) }
  if (isTRUE(mean_rank)) out[["อันดับเฉลี่ย"]] <- show(summary$mean_rank)
  out
}
np_pair_table <- function(pairs, statistic, p_name) stats::setNames(data.frame(paste(pairs$first, "กับ", pairs$second),
  starred_stat(pairs$statistic, pairs$p), vapply(pairs$p, format_p, ""), stringsAsFactors = FALSE), c("คู่ที่เปรียบเทียบ", statistic, p_name))
np_letter_table <- function(summary, pairs, name) {
  p <- matrix(1, nrow(summary), nrow(summary), dimnames = list(summary$level, summary$level))
  p[cbind(pairs$first, pairs$second)] <- p[cbind(pairs$second, pairs$first)] <- pairs$p
  out <- np_summary_table(summary, name)
  out[["กลุ่ม"]] <- factorial_letters(summary$mean_rank, unname(p), HET_ANALYTICS_ALPHA)
  out[order(summary$mean_rank, decreasing = TRUE), , drop = FALSE]
}
NP_LETTER_NOTE <- "ในตารางกลุ่มอักษร กลุ่มที่มีตัวอักษรเหมือนกันอย่างน้อยหนึ่งตัว ไม่แตกต่างกันอย่างมีนัยสำคัญ"

# Complete rows of one outcome and its groups.
np_grouped <- function(data, outcome, group) {
  keep <- stats::complete.cases(data[c(outcome, group)])
  y <- data[[outcome]][keep]
  g <- droplevels(as.factor(data[[group]][keep]))
  assert_finite(y, paste0("ตัวแปร ", outcome))
  if (nlevels(g) && length(unique(y)) < 2L) stop("ตัวแปร ", outcome, " มีค่าเท่ากันทุกแถว จึงทดสอบไม่ได้ กรุณาตรวจสอบข้อมูล", call. = FALSE)
  list(y = y, group = g, series = split(y, g), ranks = split(rank(y), g), used = sum(keep), excluded = sum(!keep))
}
np_usage <- function(name, used, excluded, unit = "แถว") paste0(name, ": ใช้ข้อมูล ", used, " ", unit,
  if (excluded) paste0(" (ตัด", unit, "ที่มีค่าสูญหาย ", excluded, " ", unit, ")"))
np_result <- function(method, tables, note, diagnostics, raw_sections, plots) list(table = tables[[1L]]$data, tables = tables,
  note = paste(note, collapse = "\n"), diagnostics = paste(diagnostics, collapse = "; "), raw_sections = raw_sections,
  methodology = unname(METHODOLOGY[[method]]), visualizations = character(), report_plots = utils::head(plots, REPORT_MAX_PLOTS))
np_box <- function(series, xlab, ylab, index = 1L) list(kind = "boxplot", title = if (nzchar(xlab)) paste0("แผนภาพกล่อง: ", ylab) else "แผนภาพกล่อง", file = paste0("box-", index),
  width = 7, height = 4.6, series = series, xlab = xlab, ylab = ylab)

mann_whitney_analysis <- function(data, outcomes, group, median = TRUE, mean_rank = TRUE, effect = TRUE, boxplot = FALSE) {
  assert_columns(data, group)
  assert_numeric(data, outcomes)
  if (group %in% outcomes) stop("ตัวแปรตามและตัวแปรกลุ่มต้องแตกต่างกัน", call. = FALSE)
  tables <- raw <- plots <- rows <- list(); usage <- character()
  for (outcome in outcomes) {
    d <- np_grouped(data, outcome, group)
    if (nlevels(d$group) != 2L) stop("ตัวแปรกลุ่มต้องมี 2 กลุ่มพอดี แต่ ", group, " มี ", nlevels(d$group), " กลุ่ม",
      if (nlevels(d$group) > 2L) " หากต้องการเปรียบเทียบ 3 กลุ่มขึ้นไป ให้ใช้ Kruskal-Wallis", call. = FALSE)
    test <- np_mann_whitney(d$series[[1L]], d$series[[2L]])
    summary <- np_summary(d$series, d$ranks)
    tables[[length(tables) + 1L]] <- list(title = paste0("สรุปแต่ละกลุ่ม: ", outcome), data = np_summary_table(summary, group, median, mean_rank))
    row <- data.frame(`ตัวแปรตาม` = outcome, U = starred_stat(test[["statistic"]], test[["p"]]), `p-value` = format_p(test[["p"]]),
      check.names = FALSE, stringsAsFactors = FALSE)
    if (isTRUE(effect)) row[["r (rank-biserial)"]] <- format_effect(test[["r"]])
    rows[[outcome]] <- row
    usage <- c(usage, np_usage(outcome, d$used, d$excluded))
    raw[[length(raw) + 1L]] <- raw_section(outcome, c(paste0("Groups: ", group), paste0("Used: ", d$used, "; excluded missing rows: ", d$excluded)),
      raw_descriptive_summary(d$series), list("Medians and mean ranks" = summary, "Mann-Whitney U" = test))
    if (isTRUE(boxplot)) plots[[length(plots) + 1L]] <- np_box(d$series, group, outcome, length(plots) + 1L)
  }
  tables[[length(tables) + 1L]] <- list(title = "ผลการทดสอบ Mann-Whitney U", data = do.call(rbind, unname(rows)))
  np_result("mann_whitney", tables, c(SIGNIFICANCE_NOTE, if (isTRUE(effect)) paste0("r เป็นบวกเมื่อกลุ่ม ", levels(d$group)[1L],
    " มีแนวโน้มสูงกว่ากลุ่ม ", levels(d$group)[2L], " และเป็นลบเมื่อต่ำกว่า")), usage, raw, plots)
}

wilcoxon_analysis <- function(data, first, second, median = TRUE, mean_rank = TRUE, effect = TRUE, boxplot = FALSE) {
  if (identical(first, second)) stop("กรุณาเลือกตัวแปรคู่ที่แตกต่างกัน", call. = FALSE)
  assert_numeric(data, c(first, second))
  keep <- stats::complete.cases(data[c(first, second)])
  x <- data[[first]][keep]; y <- data[[second]][keep]
  assert_finite(c(x, y), paste0("ตัวแปร ", first, " หรือ ", second))
  if (length(x) < 2L) stop("ต้องมีข้อมูลคู่สมบูรณ์อย่างน้อย 2 คู่", call. = FALSE)
  if (all(x == y)) stop("ตัวแปร ", first, " และ ", second, " มีค่าเท่ากันทุกคู่ จึงทดสอบไม่ได้ กรุณาตรวจสอบว่าเลือกตัวแปรถูกต้อง", call. = FALSE)
  test <- np_wilcoxon(x, y)
  series <- stats::setNames(list(x, y), c(first, second))
  difference <- (x - y)[x != y]
  signed <- rank(abs(difference))
  tables <- list()
  if (isTRUE(median)) tables[[1L]] <- list(title = "สรุปแต่ละครั้ง",
    data = np_summary_table(np_summary(series, series), "ตัวแปร", TRUE, FALSE))
  if (isTRUE(mean_rank)) {
    part <- function(chosen) c(sum(chosen), if (any(chosen)) mean(signed[chosen]) else NA, sum(signed[chosen]))
    parts <- rbind(part(difference > 0), part(difference < 0))
    tables[[length(tables) + 1L]] <- list(title = "อันดับของผลต่าง", data = data.frame(
      `ผลต่าง` = c(paste(first, ">", second), paste(first, "<", second), "เท่ากัน"), n = c(as.integer(parts[, 1]), sum(x == y)),
      `อันดับเฉลี่ย` = c(vapply(parts[, 2], function(v) if (is.na(v)) "–" else format_fixed(v, 2L), ""), "–"),
      `ผลรวมอันดับ` = c(format_fixed(parts[, 3], 2L), "–"), check.names = FALSE, stringsAsFactors = FALSE))
  }
  row <- data.frame(`คู่ที่เปรียบเทียบ` = paste(first, "กับ", second), W = starred_stat(test[["statistic"]], test[["p"]]),
    `p-value` = format_p(test[["p"]]), check.names = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(effect)) row[["r (rank-biserial)"]] <- format_effect(test[["r"]])
  tables[[length(tables) + 1L]] <- list(title = "ผลการทดสอบ Wilcoxon signed-rank", data = row)
  np_result("wilcoxon", tables, c(SIGNIFICANCE_NOTE, paste0("W คือผลรวมอันดับของคู่ที่ ", first, " สูงกว่า ", second),
      if (any(x == y)) paste0("คู่ที่มีค่าเท่ากัน ", sum(x == y), " คู่ไม่ถูกนำมาจัดอันดับ"),
      if (isTRUE(effect)) paste0("r เป็นบวกเมื่อ ", first, " มีแนวโน้มสูงกว่า ", second, " และเป็นลบเมื่อต่ำกว่า")),
    np_usage(paste(first, "กับ", second), length(x), sum(!keep), "คู่"),
    list(raw_section(paste(first, "vs", second), c(paste0("Complete pairs: ", length(x), "; excluded pairs: ", sum(!keep)),
        paste0("Pairs without a difference (not ranked): ", sum(x == y))),
      raw_descriptive_summary(series), list("Wilcoxon signed-rank" = test))),
    if (isTRUE(boxplot)) list(np_box(series, "", "ค่า")))
}

kruskal_analysis <- function(data, outcomes, group, posthoc = "none", pairs = TRUE, letters = FALSE, median = TRUE,
                             mean_rank = TRUE, effect = TRUE, boxplot = FALSE) {
  assert_columns(data, group)
  assert_numeric(data, outcomes)
  if (group %in% outcomes) stop("ตัวแปรตามและตัวแปรกลุ่มต้องแตกต่างกัน", call. = FALSE)
  if (!posthoc %in% names(KRUSKAL_POSTHOC)) stop("ไม่รู้จักวิธีเปรียบเทียบรายคู่ที่เลือก", call. = FALSE)
  compare <- posthoc != "none"
  tables <- raw <- plots <- list(); usage <- character()
  add <- function(title, data) tables[[length(tables) + 1L]] <<- list(title = title, data = data)
  for (outcome in outcomes) {
    d <- np_grouped(data, outcome, group)
    if (nlevels(d$group) < 3L) stop("ตัวแปรกลุ่มต้องมีอย่างน้อย 3 กลุ่ม แต่ ", group, " มี ", nlevels(d$group), " กลุ่ม",
      if (nlevels(d$group) == 2L) " หากมี 2 กลุ่ม ให้ใช้ Mann-Whitney U", call. = FALSE)
    if (nlevels(d$group) > CROSSTAB_MAX_LEVELS) stop("ตัวแปรกลุ่ม ", group, " มี ", nlevels(d$group), " กลุ่ม ซึ่งมากเกินไป กรุณาตรวจสอบว่าเลือกตัวแปรถูกต้อง", call. = FALSE)
    test <- np_kruskal(d$y, d$group)
    summary <- np_summary(d$series, d$ranks)
    prefix <- if (length(outcomes) > 1L) paste0(outcome, " — ") else ""
    add(paste0("สรุปแต่ละกลุ่ม: ", outcome), np_summary_table(summary, group, median, mean_rank))
    row <- data.frame(`ตัวแปรตาม` = outcome, H = starred_stat(test[["statistic"]], test[["p"]]), df = format_df(test[["df"]]),
      `p-value` = format_p(test[["p"]]), check.names = FALSE, stringsAsFactors = FALSE)
    if (isTRUE(effect)) row[["ε²"]] <- format_effect(test[["epsilon"]])
    add(paste0(prefix, "ผลการทดสอบ Kruskal-Wallis"), row)
    compared <- if (compare) (if (posthoc == "dunn") np_dunn else np_dscf)(d$y, d$group)
    label <- if (posthoc == "dunn") "Dunn" else "DSCF"
    if (compare && isTRUE(pairs)) add(paste0(prefix, "การเปรียบเทียบรายคู่ (", label, ")"),
      np_pair_table(compared, if (posthoc == "dunn") "z" else "W", "p-value (ปรับแล้ว)"))
    if (compare && isTRUE(letters)) add(paste0(prefix, "กลุ่มอักษร (", label, ")"), np_letter_table(summary, compared, group))
    usage <- c(usage, np_usage(outcome, d$used, d$excluded))
    raw[[length(raw) + 1L]] <- raw_section(outcome, c(paste0("Groups: ", group), paste0("Used: ", d$used, "; excluded missing rows: ", d$excluded)),
      raw_descriptive_summary(d$series), c(list("Medians and mean ranks" = summary, "Kruskal-Wallis" = test),
        if (compare) stats::setNames(list(compared), KRUSKAL_POSTHOC[[posthoc]])))
    if (isTRUE(boxplot)) plots[[length(plots) + 1L]] <- np_box(d$series, group, outcome, length(plots) + 1L)
  }
  np_result("kruskal", tables, c(SIGNIFICANCE_NOTE,
    if (compare && isTRUE(pairs)) paste0("p-value ในตารางเปรียบเทียบรายคู่", if (posthoc == "dunn") "ปรับด้วยวิธี Bonferroni แล้ว" else "ปรับตามจำนวนกลุ่มด้วยวิธี DSCF แล้ว"),
    if (compare && isTRUE(letters)) NP_LETTER_NOTE), usage, raw, plots)
}

friedman_analysis <- function(data, variables, posthoc = "none", pairs = TRUE, letters = FALSE, median = TRUE,
                              mean_rank = TRUE, effect = TRUE, boxplot = FALSE) {
  variables <- unique(as.character(variables))
  if (length(variables) < 3L) stop("กรุณาเลือกตัวแปรที่วัดซ้ำอย่างน้อย 3 ตัว หากมี 2 ตัว ให้ใช้ Wilcoxon signed-rank", call. = FALSE)
  assert_numeric(data, variables)
  if (!posthoc %in% names(FRIEDMAN_POSTHOC)) stop("ไม่รู้จักวิธีเปรียบเทียบรายคู่ที่เลือก", call. = FALSE)
  keep <- stats::complete.cases(data[variables])
  values <- as.matrix(data[keep, variables, drop = FALSE])
  if (nrow(values) < 2L) stop("ต้องมีแถวที่ข้อมูลครบทุกตัวแปรอย่างน้อย 2 แถว", call. = FALSE)
  assert_finite(values, "ตัวแปรที่เลือก")
  if (all(values == values[, 1L])) stop("ทุกแถวมีค่าเท่ากันในทุกตัวแปร จึงทดสอบไม่ได้ กรุณาตรวจสอบข้อมูล", call. = FALSE)
  compare <- posthoc != "none"
  series <- stats::setNames(lapply(variables, function(name) values[, name]), variables)
  ranks <- t(apply(values, 1L, rank))
  summary <- np_summary(series, stats::setNames(lapply(seq_along(variables), function(j) ranks[, j]), variables))
  test <- np_friedman(values)
  compared <- if (compare) np_durbin(values)
  row <- data.frame(`χ²` = starred_stat(test[["statistic"]], test[["p"]]), df = format_df(test[["df"]]), `p-value` = format_p(test[["p"]]),
    check.names = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(effect)) row[["Kendall's W"]] <- format_effect(test[["kendall_w"]])
  tables <- c(list(list(title = "สรุปแต่ละตัวแปร", data = np_summary_table(summary, "ตัวแปร", median, mean_rank)),
      list(title = "ผลการทดสอบ Friedman", data = row)),
    if (compare && isTRUE(pairs)) list(list(title = "การเปรียบเทียบรายคู่ (Durbin-Conover)", data = np_pair_table(compared, "t", "p-value"))),
    if (compare && isTRUE(letters)) list(list(title = "กลุ่มอักษร (Durbin-Conover)", data = np_letter_table(summary, compared, "ตัวแปร"))))
  np_result("friedman", tables, c(SIGNIFICANCE_NOTE,
      if (compare) "p-value ของ Durbin-Conover ไม่ได้ปรับตามจำนวนคู่ที่เปรียบเทียบ", if (compare && isTRUE(letters)) NP_LETTER_NOTE),
    np_usage("ข้อมูล", nrow(values), sum(!keep)),
    list(raw_section("Friedman", c(paste0("Repeated measures: ", paste(variables, collapse = ", ")),
        paste0("Used rows: ", nrow(values), "; excluded missing rows: ", sum(!keep))),
      raw_descriptive_summary(series), c(list("Medians and mean ranks" = summary, "Friedman" = test),
        if (compare) list("Durbin-Conover" = compared)))),
    if (isTRUE(boxplot)) list(np_box(series, "", "ค่า")))
}
