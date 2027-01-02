# Independent samples t-test: Student, Welch and Mann-Whitney U side by side, with the optional Bayes factor,
# mean difference, effect size and their confidence intervals.
# The functions named in INDEPENDENT_RECIPE_FUNCTIONS use base R only: the exported script embeds them unchanged.
#   * Group 1 is the first level of the grouping variable. Every difference is group 1 minus group 2.
#   * A one-sided hypothesis gives a one-sided interval of the difference. Effect size intervals are always two-sided.

INDEPENDENT_RECIPE_FUNCTIONS <- c("cohens_d", "np_mann_whitney", "ttest_bayes_factor", "cohens_d_interval",
  "rank_biserial_interval", "independent_compute", "plot_group_means")

# JZS Bayes factor (H1 over H0): a Cauchy prior of scale `prior` on the standardized difference; a one-sided
# hypothesis keeps the half of the prior on its side. The likelihood is integrated over the unknown S.D.
ttest_bayes_factor <- function(t, n1, n2, prior = 0.707, alternative = "two.sided") {
  df <- n1 + n2 - 2
  root <- sqrt(n1 * n2 / (n1 + n2))
  # Log likelihood of t at a given effect, up to a constant; s is the ratio of the sample to the true S.D.
  log_likelihood <- function(delta) vapply(delta * root, function(shift) {
    peak <- (t * shift + sqrt((t * shift)^2 + 4 * df * (df + t^2))) / (2 * (df + t^2))
    width <- 1 / sqrt(df / peak^2 + df + t^2)
    s <- seq(max(peak - 12 * width, peak * 1e-6), peak + 12 * width, length.out = 801L)
    value <- df * log(s) - df * s^2 / 2 - (t * s - shift)^2 / 2
    max(value) + log(sum(exp(value - max(value))) * (s[2L] - s[1L]))
  }, 0)
  centre <- t / root
  top <- log_likelihood(centre)
  scaled <- function(delta) exp(log_likelihood(delta) - top) * stats::dcauchy(delta, 0, prior)
  limits <- switch(alternative, greater = c(0, Inf), less = c(-Inf, 0), c(-Inf, Inf))
  spread <- max(1, abs(centre)) / root
  cuts <- centre + c(-40, -12, -4, 0, 4, 12, 40) * spread
  # On the side away from the data the likelihood is highest at zero.
  cuts <- sort(unique(c(limits, 0, c(-4, -1, 1, 4) / root, cuts)))
  cuts <- cuts[cuts >= limits[1L] & cuts <= limits[2L]]
  area <- sum(vapply(seq_len(length(cuts) - 1L), function(i)
    stats::integrate(scaled, cuts[i], cuts[i + 1L], rel.tol = 1e-7, abs.tol = 0, subdivisions = 400L, stop.on.error = FALSE)$value, 0))
  exp(top - log_likelihood(0) + log(area) + if (alternative == "two.sided") 0 else log(2))
}
# Interval of Cohen's d from the noncentral t distribution. `scale` turns t into d.
cohens_d_interval <- function(t, df, scale, level = 0.95) {
  s <- sqrt(stats::qchisq((seq_len(20000L) - 0.5) / 20000, df) / df)
  reach <- 12 + abs(t) * 12 / sqrt(2 * df)
  bound <- function(p) stats::uniroot(function(shift) mean(stats::pnorm(t * s - shift)) - p,
    t + c(-1, 1) * reach, extendInt = "downX", tol = 1e-9)$root
  c(lower = bound((1 + level) / 2), upper = bound((1 - level) / 2)) * scale
}
# Interval of the rank biserial correlation (Fisher's z). Undefined when the groups do not overlap at all.
rank_biserial_interval <- function(r, n1, n2, level = 0.95) {
  if (abs(r) >= 1) return(c(lower = NA_real_, upper = NA_real_))
  half <- stats::qnorm((1 + level) / 2) * sqrt((n1 + n2 + 1) / (3 * n1 * n2))
  c(lower = tanh(atanh(r) - half), upper = tanh(atanh(r) + half))
}
# One row per chosen test. `series`: the values of the two groups, without missing values.
independent_compute <- function(series, settings) {
  settings <- utils::modifyList(list(alternative = "two.sided", prior = 0.707, diff_level = 95, es_level = 95), settings)
  x <- series[[1L]]; y <- series[[2L]]
  n1 <- length(x); n2 <- length(y)
  on <- function(name) isTRUE(settings[[name]])
  level <- settings$diff_level / 100
  es_level <- settings$es_level / 100
  none <- c(lower = NA_real_, upper = NA_real_)
  row <- function(test, statistic, df, p, difference, se, interval, effect, size, es_interval, bf) data.frame(test = test,
    statistic = unname(statistic), df = unname(df), p = p, difference = unname(difference), se = se,
    lower = interval[[1L]], upper = interval[[2L]], effect = effect, size = size, es_lower = es_interval[[1L]],
    es_upper = es_interval[[2L]], bf = bf, stringsAsFactors = FALSE)
  t_row <- function(name, pooled) {
    test <- stats::t.test(x, y, var.equal = pooled, alternative = settings$alternative, conf.level = level)
    d <- cohens_d(x, y, pooled = pooled)
    weights <- if (pooled) c(n1, n2) - 1 else c(1, 1)
    scale <- unname(test$stderr) / sqrt(sum(weights * c(stats::var(x), stats::var(y))) / sum(weights))
    row(name, test$statistic, test$parameter, test$p.value, mean(x) - mean(y), unname(test$stderr), test$conf.int, "Cohen's d", d,
      if (on("cohen_d") && on("es_ci")) cohens_d_interval(unname(test$statistic), unname(test$parameter), scale, es_level) else none,
      if (pooled && on("bayes")) ttest_bayes_factor(unname(test$statistic), n1, n2, settings$prior, settings$alternative) else NA_real_)
  }
  u_row <- function() {
    test <- np_mann_whitney(x, y, settings$alternative)
    shift <- if (on("mean_diff")) tryCatch(suppressWarnings(stats::wilcox.test(x, y, alternative = settings$alternative,
      exact = n1 < 50 && n2 < 50, correct = TRUE, conf.int = TRUE, conf.level = level)), error = function(e) NULL)
    row("Mann-Whitney U", test[["statistic"]], NA_real_, test[["p"]], if (is.null(shift)) NA_real_ else shift$estimate, NA_real_,
      if (is.null(shift)) none else shift$conf.int, "Rank biserial r", test[["r"]],
      if (on("cohen_d") && on("es_ci")) rank_biserial_interval(test[["r"]], n1, n2, es_level) else none, NA_real_)
  }
  do.call(rbind, c(if (on("student")) list(t_row("Student's t", TRUE)), if (on("welch")) list(t_row("Welch's t", FALSE)),
    if (on("mann_whitney")) list(u_row())))
}
# Mean with its 95% confidence interval, and the median, of each group.
plot_group_means <- function(series, xlab, ylab) {
  old <- graphics::par(mar = c(4.6, 4.6, 2.4, 1), mgp = c(2.9, 0.7, 0))
  on.exit(graphics::par(old), add = TRUE)
  centre <- vapply(series, mean, 0)
  middle <- vapply(series, stats::median, 0)
  half <- vapply(series, function(x) stats::qt(0.975, length(x) - 1) * stats::sd(x) / sqrt(length(x)), 0)
  at <- seq_along(series)
  graphics::plot(NA, xlim = c(0.5, length(series) + 0.5), ylim = range(centre - half, centre + half, middle), xaxt = "n", bty = "l",
    las = 1, xlab = "", ylab = ylab, col.axis = "#1F2937", col.lab = "#1F2937")
  graphics::segments(at, centre - half, at, centre + half, col = "#5B21B6", lwd = 2)
  graphics::segments(rep(at - 0.05, 2L), c(centre - half, centre + half), rep(at + 0.05, 2L), col = "#5B21B6", lwd = 2)
  graphics::points(at, centre, pch = 19, cex = 1.4, col = "#5B21B6")
  graphics::points(at + 0.1, middle, pch = 22, cex = 1.2, lwd = 2, col = "#C2410C", bg = "white")
  plot_axis_labels(at, names(series))
  graphics::title(xlab = xlab, line = 3.4, col.lab = "#1F2937")
  graphics::legend("top", c("ค่าเฉลี่ยและช่วงความเชื่อมั่น 95%", "มัธยฐาน"), pch = c(19, 22), col = c("#5B21B6", "#C2410C"), pt.bg = "white",
    horiz = TRUE, bty = "n", inset = c(0, -0.13), xpd = NA, cex = 0.85, text.col = "#1F2937")
  invisible(NULL)
}

format_bayes <- function(value) vapply(value, function(v) if (is.na(v)) "\u2013" else if (v >= 1e5 || v < 0.001)
  formatC(v, format = "e", digits = 2) else format_effect(v), "", USE.NAMES = FALSE)
format_interval <- function(lower, upper) ifelse(is.na(lower) | is.na(upper), "\u2013", paste0(
  ifelse(lower == -Inf, "-\u221e", format_effect(lower)), " ถึง ", ifelse(upper == Inf, "\u221e", format_effect(upper))))
RANK_BISERIAL_NOTE <- "เกณฑ์ของ rank biserial r: 0.1 เล็ก · 0.3 ปานกลาง · 0.5 ใหญ่"
effect_size_meaning <- function(effect, size) ifelse(effect == "Cohen's d", cohens_d_meaning(size),
  c("น้อยมาก", "เล็ก", "ปานกลาง", "ใหญ่")[findInterval(abs(size), c(0.1, 0.3, 0.5)) + 1L])

independent_analysis <- function(data, group, outcomes, student = FALSE, welch = TRUE, mann_whitney = FALSE, bayes = FALSE, prior = 0.707,
                                 alternative = "two.sided", missing = "analysis", mean_diff = FALSE, diff_ci = FALSE, diff_level = 95,
                                 cohen_d = FALSE, es_ci = FALSE, es_level = 95, d_label = TRUE, descriptives = FALSE, mean_plot = FALSE,
                                 shapiro = FALSE, levene = FALSE, qq_plot = FALSE) {
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  assert_columns(data, group)
  assert_numeric(data, outcomes)
  levels_group <- levels(droplevels(as.factor(data[[group]])))
  if (length(levels_group) < 2) {
    stop(
      "ตัวแปรกลุ่มต้องมีข้อมูล 2 กลุ่มพอดี แต่คอลัมน์ ", group, " มีเพียง ",
      length(levels_group), " กลุ่ม (", quote_levels(levels_group), ")",
      call. = FALSE
    )
  }
  if (length(levels_group) > 2) {
    stop(
      "ตัวแปรกลุ่มต้องมีข้อมูล 2 กลุ่มพอดี แต่คอลัมน์ ", group, " มี ",
      length(levels_group), " กลุ่ม: ", quote_levels(levels_group),
      " หากบางกลุ่มเกิดจากการพิมพ์ต่างกัน (เช่น เว้นวรรคหรือตัวพิมพ์เล็ก-ใหญ่ไม่ตรงกัน) ",
      "กรุณาแก้ไขไฟล์ให้สะกดเหมือนกันทุกแถว",
      call. = FALSE
    )
  }
  student <- isTRUE(student); welch <- isTRUE(welch); mann_whitney <- isTRUE(mann_whitney)
  settings <- list(student = student, welch = welch, mann_whitney = mann_whitney, bayes = isTRUE(bayes), prior = prior,
    alternative = alternative, mean_diff = isTRUE(mean_diff), diff_level = diff_level, cohen_d = isTRUE(cohen_d),
    es_ci = isTRUE(es_ci), es_level = es_level)
  total_rows <- nrow(data)
  listwise <- identical(missing, "listwise")
  if (listwise) data <- data[stats::complete.cases(data[c(outcomes, group)]), , drop = FALSE]
  group_values <- factor(data[[group]], levels = levels_group)

  tests <- all_series <- raw_sections <- vector("list", length(outcomes))
  usage_notes <- character(length(outcomes))
  for (i in seq_along(outcomes)) {
    outcome <- outcomes[[i]]
    label <- paste0("ตัวแปร ", outcome)
    complete <- stats::complete.cases(data[[outcome]], group_values)
    y <- data[[outcome]][complete]
    series <- all_series[[i]] <- split(y, group_values[complete])
    if (any(lengths(series) < 2)) {
      stop("ตัวแปร ", outcome, " ต้องมีข้อมูลอย่างน้อย 2 ค่าในแต่ละกลุ่ม (หลังตัดแถวที่มีค่าสูญหาย)", call. = FALSE)
    }
    assert_finite(y, label)
    if ((student || welch) && all(vapply(series, near_zero_variance, logical(1)))) {
      stop(
        "ตัวแปร ", outcome, " มีค่าคงที่หรือแทบคงที่ในทั้งสองกลุ่ม (ไม่มีความแปรปรวน) ",
        "จึงไม่สามารถทดสอบ t ได้ กรุณาตรวจสอบข้อมูล",
        call. = FALSE
      )
    }
    if (mann_whitney && length(unique(y)) < 2L)
      stop("ตัวแปร ", outcome, " มีค่าเท่ากันทุกแถว จึงทดสอบไม่ได้ กรุณาตรวจสอบข้อมูล", call. = FALSE)
    dropped_rows <- total_rows - length(y)
    usage_notes[[i]] <- paste0(
      outcome, ": ", paste0(names(series), " = ", lengths(series), collapse = ", "),
      if (dropped_rows > 0) paste0(" (ตัดแถวที่มีค่าสูญหาย ", dropped_rows, " แถว)")
    )
    result <- if (student || welch || mann_whitney) tryCatch(independent_compute(series, settings), error = function(error) {
      # t.test() itself reports data with almost no variance; give that its Thai message.
      if (student || welch) for (pooled in c(if (student) TRUE, if (welch) FALSE)) run_t_test(label, series[[1L]], series[[2L]], var.equal = pooled)
      stop("ไม่สามารถคำนวณผลทดสอบของ", label, " ได้ กรุณาตรวจสอบข้อมูล", call. = FALSE)
    })
    if (!is.null(result)) tests[[i]] <- cbind(outcome = outcome, result, stringsAsFactors = FALSE)
    native <- function(pooled) run_t_test(label, series[[1L]], series[[2L]], var.equal = pooled, alternative = alternative, conf.level = diff_level / 100)
    raw_sections[[i]] <- raw_section(outcome,
      c(paste0("y = ", outcome, "; g = ", group, "; group 1 = ", levels_group[[1L]], "; group 2 = ", levels_group[[2L]],
        "; alternative = ", alternative, "; missing values: ", if (listwise) "listwise" else "analysis by analysis"),
        paste0("Used: ", length(y), "; excluded missing rows: ", dropped_rows)),
      raw_descriptive_summary(series), c(if (student) list("stats::t.test(): Student" = native(TRUE)),
        if (welch) list("stats::t.test(): Welch" = native(FALSE)),
        if (!is.null(result)) list("All tests (full precision)" = result)))
  }
  tests <- do.call(rbind, tests)

  # The letters follow one test: Welch's when chosen, otherwise Student's, otherwise Mann-Whitney U.
  lead <- if (welch) "Welch's t" else if (student) "Student's t" else if (mann_whitney) "Mann-Whitney U"
  lead_p <- if (!is.null(lead)) tests$p[tests$test == lead]
  significant <- is.finite(lead_p) & lead_p <= HET_ANALYTICS_ALPHA
  report <- data.frame(levels_group, stringsAsFactors = FALSE)
  for (i in seq_along(outcomes)) {
    series <- all_series[[i]]
    markers <- if (is.null(lead)) c("", "") else rep(superscript_marker("ns"), 2)
    if (isTRUE(significant[i])) {
      # Mean ranks decide for Mann-Whitney U: the group with the larger mean can have the smaller ranks.
      high <- if (lead == "Mann-Whitney U") vapply(split(rank(unlist(series)), rep(1:2, lengths(series))), mean, 0) else vapply(series, mean, 0)
      markers[order(high, decreasing = TRUE)] <- superscript_marker(c("a", "b"))
    }
    report[[i + 1L]] <- paste0(vapply(series, mean_sd, ""), markers)
  }
  names(report) <- c("ตัวแปร", if (length(outcomes) == 1) "ค่าเฉลี่ย (x̄)" else outcomes)

  tables <- list(list(title = "ค่าเฉลี่ยแต่ละกลุ่ม", data = report))
  add <- function(title, data) tables[[length(tables) + 1L]] <<- list(title = title, data = data)
  frame <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
  first_only <- function(x) ifelse(duplicated(x), "", x)
  if (isTRUE(descriptives)) add("สถิติเชิงพรรณนา", do.call(rbind, lapply(seq_along(outcomes), function(i) {
    series <- all_series[[i]]
    shown <- function(f, kind) vapply(series, function(x) format_stat(f(x), kind), "", USE.NAMES = FALSE)
    frame(`ตัวแปรตาม` = c(outcomes[[i]], ""), `ชื่อกลุ่ม` = names(series), n = unname(lengths(series)), `ค่าเฉลี่ย` = shown(mean, "mean"),
      `มัธยฐาน` = shown(stats::median, "mean"), `S.D.` = shown(stats::sd, "sd"),
      `S.E.` = format_effect(vapply(series, function(x) stats::sd(x) / sqrt(length(x)), 0)))
  })))
  if (!is.null(tests)) {
    names_shown <- first_only(tests$outcome)
    table <- frame(`ตัวแปรตาม` = names_shown, `วิธีทดสอบ` = tests$test, `ค่าสถิติ` = starred_stat(tests$statistic, tests$p),
      df = vapply(tests$df, function(v) if (is.na(v)) "\u2013" else format_df(v), ""), `p-value` = vapply(tests$p, format_p, ""))
    if (student && isTRUE(bayes)) table[["BF\u2081\u2080"]] <- format_bayes(tests$bf)
    add("ผลการทดสอบ", table)
    blank <- function(value) ifelse(is.na(value), "\u2013", format_effect(value))
    interval_name <- function(level) paste0("ช่วงความเชื่อมั่น ", format(level), "%")
    if (isTRUE(mean_diff)) {
      table <- frame(`ตัวแปรตาม` = names_shown, `วิธีทดสอบ` = tests$test, `ผลต่าง` = blank(tests$difference), `S.E.` = blank(tests$se))
      if (isTRUE(diff_ci)) table[[interval_name(diff_level)]] <- format_interval(tests$lower, tests$upper)
      add(paste0("ผลต่างค่าเฉลี่ย (", levels_group[[1L]], " ลบ ", levels_group[[2L]], ")"), table)
    }
    if (isTRUE(cohen_d)) {
      table <- frame(`ตัวแปรตาม` = names_shown, `วิธีทดสอบ` = tests$test, `ค่าที่ใช้` = tests$effect, `ค่า` = format_effect(tests$size))
      if (isTRUE(es_ci)) table[[interval_name(es_level)]] <- format_interval(tests$es_lower, tests$es_upper)
      if (isTRUE(d_label)) table[["ความหมาย"]] <- effect_size_meaning(tests$effect, tests$size)
      add("ขนาดอิทธิพล", table)
    }
  }

  several <- student + welch + mann_whitney > 1L
  notes <- if (is.null(tests)) "ค่าในตารางคือ ค่าเฉลี่ย ± S.D. · ยังไม่ได้เลือกวิธีทดสอบ" else c(
    note_group_comparison(significant),
    if (several) paste0("ตัวอักษรในตารางค่าเฉลี่ยมาจาก ", lead),
    SIGNIFICANCE_NOTE,
    if (listwise) "ค่าที่ขาดหาย: ตัดทั้งแถวหากขาดค่าของตัวแปรใดตัวแปรหนึ่ง (Listwise)",
    if (alternative != "two.sided") paste0("สมมติฐานทางเลือก: ", levels_group[[1L]], if (alternative == "greater") " มากกว่า " else " น้อยกว่า ", levels_group[[2L]]),
    if (student && isTRUE(bayes)) paste0("BF\u2081\u2080", " มากกว่า 1 แปลว่าข้อมูลสนับสนุนสมมติฐานทางเลือกมากกว่าสมมติฐานว่าไม่ต่างกัน (prior = ", format(prior), ")"),
    if (isTRUE(mean_diff) && mann_whitney) "ผลต่างของ Mann-Whitney U คือค่าประมาณมัธยฐานของผลต่างทุกคู่ (Hodges-Lehmann)",
    if (isTRUE(cohen_d) && isTRUE(d_label)) c(if (student || welch) COHENS_D_NOTE, if (mann_whitney) RANK_BISERIAL_NOTE),
    if (isTRUE(cohen_d) && isTRUE(es_ci) && alternative != "two.sided") "ช่วงความเชื่อมั่นของขนาดอิทธิพลเป็นแบบสองทาง")
  shown <- utils::head(seq_along(outcomes), REPORT_MAX_PLOTS)
  plots <- if (isTRUE(mean_plot)) lapply(shown, function(i) list(kind = "means", title = paste0("กราฟค่าเฉลี่ย: ", outcomes[[i]]),
    file = paste0("means-", i), width = 5.6, height = 4.2, series = all_series[[i]], xlab = group, ylab = outcomes[[i]]))
  if (length(plots) && length(outcomes) > REPORT_MAX_PLOTS) notes <- c(notes, paste0("แสดงกราฟค่าเฉลี่ยเฉพาะ ", REPORT_MAX_PLOTS, " ตัวแรก"))
  used <- c(if (student) "Student's t-test", if (welch) "Welch's t-test", if (mann_whitney) "Mann-Whitney U test")
  add_assumptions(list(
    table = report,
    tables = tables,
    note = paste(notes[nzchar(notes)], collapse = "\n"),
    raw_sections = raw_sections,
    report_plots = plots,
    methodology = paste0("การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ", if (length(used)) paste0(
      "ทดสอบความแตกต่างระหว่างสองกลุ่มด้วย ", paste(used, collapse = ", "), " (ฟังก์ชัน ",
      paste(c(if (student || welch) "t.test()", if (mann_whitney) "wilcox.test()"), collapse = " และ "), ")") else "สรุปค่าเฉลี่ยของแต่ละกลุ่ม",
      if (student && isTRUE(bayes)) paste0(" และ Bayes factor แบบ JZS (Cauchy prior = ", format(prior), ")")),
    diagnostics = paste0("จำนวนข้อมูลที่ใช้ — ", paste(usage_notes, collapse = "; "))
  ), data, "independent", list(group = group, outcomes = outcomes, student = student, welch = welch, mann_whitney = mann_whitney),
  shapiro = shapiro, levene = levene, qq_plot = qq_plot)
}

# Settings that depend on another stay visible and greyed out until that one is ticked (data-enabled-by, workspace.js).
independent_control <- function() {
  within <- function(by, ...) div(class = "krub-dependent", `data-enabled-by` = by, ...)
  percent <- function(id, label) div(class = "krub-inline-number", numericInput(id, label, value = 95, min = 50, max = 99.9, step = 1, width = "76px"), span("%"))
  tagList(
    option_box("การทดสอบและสมมติฐาน (Tests & Hypothesis)", div(class = "krub-subgrid",
      option_group("วิธีทดสอบ (Tests)",
        checkboxInput("tt_student", "Student's t-test", FALSE),
        within("tt_student", checkboxInput("tt_bayes", "Bayes factor", FALSE),
          within("tt_student tt_bayes", div(class = "krub-inline-number", span("Prior"),
            numericInput("tt_prior", "Prior ของ Bayes factor", value = 0.707, min = 0.1, max = 2, step = 0.1, width = "84px")))),
        checkboxInput("tt_welch", "Welch's t-test", TRUE),
        checkboxInput("tt_mann_whitney", "Mann-Whitney U", FALSE)),
      div(class = "krub-subgroup", div(class = "krub-subgroup-title", "สมมติฐาน (Hypothesis)"),
        radioButtons("alternative", NULL,
          c("กลุ่ม 1 ≠ กลุ่ม 2" = "two.sided", "กลุ่ม 1 > กลุ่ม 2" = "greater", "กลุ่ม 1 < กลุ่ม 2" = "less")),
        uiOutput("tt_group_names")))),
    option_box("สถิติเพิ่มเติม (Additional statistics)", div(class = "krub-subgrid",
      option_group("ค่าประมาณ",
        checkboxInput("tt_diff", "ผลต่างค่าเฉลี่ย (Mean difference)", FALSE),
        within("tt_diff", div(class = "krub-inline-option", checkboxInput("tt_diff_ci", "ช่วงความเชื่อมั่น", FALSE),
          within("tt_diff tt_diff_ci", percent("tt_diff_level", "ระดับความเชื่อมั่นของผลต่างค่าเฉลี่ย")))),
        checkboxInput("es_d", "ขนาดอิทธิพล (Effect size)", FALSE),
        within("es_d", div(class = "krub-inline-option", checkboxInput("tt_es_ci", "ช่วงความเชื่อมั่น", FALSE),
          within("es_d tt_es_ci", percent("tt_es_level", "ระดับความเชื่อมั่นของขนาดอิทธิพล"))),
          checkboxInput("es_d_label", "แสดงความหมาย (เล็ก / ปานกลาง / ใหญ่)", TRUE))),
      option_group("ค่าเชิงพรรณนา",
        checkboxInput("tt_descriptives", "สถิติเชิงพรรณนา (Descriptives)", FALSE),
        checkboxInput("tt_mean_plot", "กราฟค่าเฉลี่ย (Descriptives plots)", FALSE)))),
    option_box("ตรวจข้อตกลงเบื้องต้น (Assumption checks)", div(class = "krub-circle-group",
      checkboxInput("as_levene", "ความแปรปรวนเท่ากัน (Homogeneity test: Levene)", FALSE),
      checkboxInput("as_shapiro", "การแจกแจงปกติ (Normality test: Shapiro-Wilk)", FALSE),
      checkboxInput("as_qq", "Q-Q plot", FALSE))),
    option_box("ค่าที่ขาดหาย (Missing values)", radioButtons("tt_missing", NULL,
      c("ตัดเฉพาะการวิเคราะห์ที่ขาดข้อมูล (Analysis by analysis)" = "analysis", "ตัดทั้งแถวหากขาดค่าใดค่าหนึ่ง (Listwise)" = "listwise"))))
}
# Which group is 1 and which is 2, once the grouping variable has exactly two.
independent_group_names <- function(data, group) {
  if (length(group) != 1L || !group %in% names(data)) return(NULL)
  levels <- levels(droplevels(as.factor(data[[group]])))
  if (length(levels) != 2L) return(NULL)
  p(class = "file-hint", style = "margin:4px 0 0;", paste("กลุ่ม 1 =", levels[1L]), tags$br(), paste("กลุ่ม 2 =", levels[2L]))
}
