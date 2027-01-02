# Checks of the normality and equal-variance assumptions for the t-tests, one-way ANOVA and RCBD,
# and the Shapiro-Wilk columns of the descriptive statistics.
# The functions named in ASSUMPTION_RECIPE_FUNCTIONS use base R only: the exported script embeds them unchanged.
#   * One sample: the values themselves. Paired: the differences. Others: the residuals of the model.
#   * Levene's test is centred on the median. Two values are always equally far from their median, so a
#     group of two has no spread of deviations and every group needs at least three values.

ASSUMPTION_RECIPE_FUNCTIONS <- c("assumption_shapiro", "assumption_levene", "assumption_compute")
ASSUMPTION_SMALL <- 20L    # below this a non-significant Shapiro-Wilk says little
ASSUMPTION_LARGE <- 300L   # from here a trivial departure can be significant

# `scale`: size of the original values, so that rounding noise is not mistaken for spread.
assumption_shapiro <- function(x, scale = max(abs(x), 0)) {
  n <- length(x)
  if (n < 3L) return(list(n = n, statistic = NA_real_, p = NA_real_, problem = "few"))
  if (n > 5000L) return(list(n = n, statistic = NA_real_, p = NA_real_, problem = "many"))
  if (stats::sd(x) <= scale * 1e-10) return(list(n = n, statistic = NA_real_, p = NA_real_, problem = "constant"))
  test <- stats::shapiro.test(x)
  list(n = n, statistic = unname(test$statistic), p = test$p.value, problem = NA_character_)
}
assumption_levene <- function(y, group) {
  group <- droplevels(as.factor(group))
  if (any(table(group) < 3L)) return(list(n = length(y), statistic = NA_real_, p = NA_real_, problem = "small_group"))
  deviation <- abs(y - stats::ave(y, group, FUN = stats::median))
  within <- deviation - stats::ave(deviation, group)
  if (stats::sd(within) <= max(abs(y)) * 1e-10) return(list(n = length(y), statistic = NA_real_, p = NA_real_, problem = "constant"))
  table <- stats::anova(stats::lm(deviation ~ group))
  list(n = length(y), statistic = table[["F value"]][1L], p = table[["Pr(>F)"]][1L], problem = NA_character_)
}
# One entry per variable: the checked values and the chosen tests.
assumption_compute <- function(data, settings) {
  check <- function(values, y, group = NULL) list(values = unname(values),
    shapiro = if (isTRUE(settings$shapiro)) assumption_shapiro(unname(values), max(abs(y))),
    levene = if (isTRUE(settings$levene) && !is.null(group)) assumption_levene(y, group))
  if (!is.null(settings$first)) {
    keep <- stats::complete.cases(data[c(settings$first, settings$second)])
    x <- data[[settings$first]][keep]
    y <- data[[settings$second]][keep]
    return(stats::setNames(list(check(x - y, c(x, y))), paste0(settings$first, " - ", settings$second)))
  }
  group <- c(settings$group, settings$treatment)
  sapply(settings$outcomes, function(outcome) {
    keep <- stats::complete.cases(data[c(outcome, group, settings$block)])
    y <- data[[outcome]][keep]
    if (is.null(group)) return(check(y, y))
    g <- droplevels(as.factor(data[[group]][keep]))
    fit <- if (is.null(settings$block)) stats::lm(y ~ g) else {
      block <- droplevels(as.factor(data[[settings$block]][keep]))
      stats::lm(y ~ block + g)
    }
    check(stats::residuals(fit), y, if (is.null(settings$block)) g)
  }, simplify = FALSE)
}

assumption_problem <- function(problem) switch(problem, few = "ข้อมูลไม่ถึง 3 ค่า", many = "เกิน 5,000 ค่า",
  small_group = "มีกลุ่มที่ข้อมูลไม่ถึง 3 ค่า", constant = "ค่าไม่มีความแปรปรวน")
# Drawn only where there is something to draw: at least 3 values that differ.
assumption_qq_plots <- function(series, ylab) {
  usable <- Filter(function(name) length(series[[name]]) >= 3L && stats::sd(series[[name]]) > 0, names(series))
  lapply(seq_along(utils::head(usable, REPORT_MAX_PLOTS)), function(i) list(kind = "qq", title = paste0("Q-Q plot: ", usable[i]),
    file = paste0("qq-", i), width = 5.6, height = 4.2, residuals = series[[usable[i]]], ylab = ylab))
}
assumption_qq_note <- function(series) if (length(series) > REPORT_MAX_PLOTS)
  paste0("แสดง Q-Q plot เฉพาะ ", REPORT_MAX_PLOTS, " ตัวแรก")

# Adds the chosen checks to a finished result. `settings` holds the variables of the method and the three switches.
add_assumptions <- function(result, data, method, settings, shapiro = FALSE, levene = FALSE, qq_plot = FALSE) {
  shapiro <- isTRUE(shapiro); levene <- isTRUE(levene) && method %in% c("independent", "anova"); qq_plot <- isTRUE(qq_plot)
  if (!shapiro && !levene && !qq_plot) return(result)
  checks <- assumption_compute(data, c(settings, list(shapiro = shapiro, levene = levene)))
  if (method == "paired") names(checks) <- paste0("ผลต่าง (", settings$first, " \u2212 ", settings$second, ")")

  row <- function(name, label, r, passed, failed) data.frame(`ตัวแปร` = name, `การตรวจ` = label, n = format(r$n, big.mark = ","),
    `ค่าสถิติ` = if (is.na(r$p)) "\u2013" else format_effect(r$statistic), `p-value` = if (is.na(r$p)) "\u2013" else format_p(r$p),
    `ผล` = if (is.na(r$p)) paste0("ไม่ได้ทดสอบ: ", assumption_problem(r$problem)) else if (r$p <= HET_ANALYTICS_ALPHA) failed else passed,
    check.names = FALSE, stringsAsFactors = FALSE)
  rows <- do.call(rbind, unlist(lapply(names(checks), function(name) list(
    if (shapiro) row(name, "การแจกแจงปกติ (Shapiro-Wilk)", checks[[name]]$shapiro, "ไม่พบว่าผิดจากปกติ", "ผิดจากปกติ"),
    if (levene) row(name, "ความแปรปรวนเท่ากัน (Levene)", checks[[name]]$levene, "ไม่พบว่าต่างกัน", "ไม่เท่ากัน"))), recursive = FALSE))
  if (!is.null(rows)) result$tables <- c(result$tables %||% list(list(title = "ผลการทดสอบ", data = result$table)),
    list(list(title = "ผลตรวจข้อตกลงเบื้องต้น", data = rows)))

  which_names <- function(test, rule) {
    hit <- vapply(checks, function(check) isTRUE(rule(check[[test]])), NA)
    if (any(hit)) paste(names(checks)[hit], collapse = ", ")
  }
  about <- function(who, text) if (!is.null(who)) paste0(who, ": ", text)
  notes <- if (shapiro) c(
    paste0("Shapiro-Wilk ตรวจ", switch(method, one_sample = "ค่าของตัวแปรโดยตรง", paired = "ผลต่างของแต่ละคู่ ไม่ใช่ค่าของแต่ละครั้ง",
      rcbd = "ค่าคลาดเคลื่อนหลังหักผลของบล็อกและสิ่งทดลอง",
      paste0("ค่าคลาดเคลื่อน (ค่าแต่ละตัวลบค่าเฉลี่ยของกลุ่มตัวเอง) ", if (method == "independent") "รวมทั้งสองกลุ่ม" else "รวมทุกกลุ่ม"))),
    about(which_names("shapiro", function(r) r$p <= HET_ANALYTICS_ALPHA && r$n < ASSUMPTION_LARGE), switch(method,
      one_sample = "ผิดจากการแจกแจงปกติ ควรดู Q-Q plot และแปลผลด้วยความระมัดระวัง",
      if (isTRUE(settings$mann_whitney)) "ผิดจากการแจกแจงปกติ ควรอ่านผลของ Mann-Whitney U" else
      paste0("ผิดจากการแจกแจงปกติ พิจารณาใช้ ", switch(method, independent = "Mann-Whitney U test", paired = "Wilcoxon signed-rank test",
        anova = "Kruskal-Wallis test", rcbd = "Friedman test"), " แทน"))),
    about(which_names("shapiro", function(r) r$p <= HET_ANALYTICS_ALPHA && r$n >= ASSUMPTION_LARGE),
      paste0("ข้อมูลมาก (ตั้งแต่ ", ASSUMPTION_LARGE, " ค่า) ความต่างเพียงเล็กน้อยก็มีนัยสำคัญได้ ควรตัดสินจาก Q-Q plot")),
    about(which_names("shapiro", function(r) r$p > HET_ANALYTICS_ALPHA && r$n < ASSUMPTION_SMALL),
      paste0("ข้อมูลน้อย (ไม่ถึง ", ASSUMPTION_SMALL, " ค่า) การทดสอบจับความผิดปกติได้ยาก p > 0.05 จึงไม่ได้ยืนยันว่าปกติ ควรดู Q-Q plot ประกอบ")),
    about(which_names("shapiro", function(r) identical(r$problem, "many")), "Shapiro-Wilk ใช้ได้กับข้อมูลไม่เกิน 5,000 ค่า ให้ตัดสินจาก Q-Q plot"))
  notes <- c(notes, if (levene) about(which_names("levene", function(r) r$p <= HET_ANALYTICS_ALPHA),
    if (method == "anova") "ความแปรปรวนไม่เท่ากัน ควรแปลผล F และการเทียบรายคู่ด้วยความระมัดระวัง" else
    if (isTRUE(settings$student) && isTRUE(settings$welch)) "ความแปรปรวนไม่เท่ากัน ควรอ่านผลของ Welch's t-test" else
    if (isTRUE(settings$student)) "ความแปรปรวนไม่เท่ากัน ควรใช้ Welch's t-test แทน Student's t-test" else
    if (isTRUE(settings$welch)) "ความแปรปรวนไม่เท่ากัน แต่ผลที่แสดงใช้ Welch's t-test ซึ่งรองรับกรณีนี้อยู่แล้ว" else "ความแปรปรวนไม่เท่ากัน"))
  if (qq_plot) {
    series <- lapply(checks, `[[`, "values")
    result$report_plots <- c(result$report_plots, assumption_qq_plots(series, if (method %in% c("one_sample", "paired")) "ค่ามาตรฐาน (z)" else "Standardized residual"))
    notes <- c(notes, assumption_qq_note(series))
  }
  result$note <- paste(c(result$note[nzchar(result$note)], notes), collapse = "\n")
  used <- c(if (shapiro) "Shapiro-Wilk", if (levene) "Levene (ใช้มัธยฐาน)", if (qq_plot) "Q-Q plot")
  result$methodology <- paste0(result$methodology, " ตรวจสอบข้อตกลงเบื้องต้นด้วย ", paste(used, collapse = ", "))
  for (i in seq_along(checks)) {
    tests <- Filter(Negate(is.null), checks[[i]][c("shapiro", "levene")])
    if (length(tests)) result$raw_sections[[i]]$outputs[["Assumption checks"]] <- data.frame(
      test = c(shapiro = "Shapiro-Wilk", levene = "Levene (median-centred)")[names(tests)], n = vapply(tests, `[[`, 0L, "n"),
      statistic = vapply(tests, `[[`, 0, "statistic"), p_value = vapply(tests, `[[`, 0, "p"), row.names = NULL, stringsAsFactors = FALSE)
  }
  result
}
