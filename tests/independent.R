# Independent t-test options: compares them with plain R, checks the edge cases, old project files, and the exported
# R script and files.
#   cd app; Rscript ../tests/independent.R
if (dir.exists(".local/R-library")) .libPaths(c(normalizePath(".local/R-library"), .libPaths()))
suppressPackageStartupMessages(library(shiny)); grDevices::pdf(NULL)
app <- new.env(parent = globalenv()); invisible(suppressWarnings(shiny:::sourceUTF8("app.R", app))); suppressMessages(attach(app))
same <- function(a, b, tolerance = 1e-8) stopifnot(isTRUE(all.equal(unname(a), unname(b), tolerance = tolerance)))
run <- function(d, ...) { p <- utils::modifyList(analysis_parameters("independent", list(group = "g", outcomes = "y", alternative = "two.sided")), list(...))
  r <- do.call(analysis_function("independent"), c(list(data = d), p))
  r$parameters <- p; r$method <- "independent"; r$caption <- "ทดสอบ"; r$input_data <- d; r$code <- analysis_recipe("independent", p, r$caption, d); r }
full <- function(r, i = 1) r$raw_sections[[i]]$outputs[["All tests (full precision)"]]
titles <- function(r) vapply(r$tables, `[[`, "", "title")
table_of <- function(r, start) r$tables[[which(startsWith(titles(r), start))[1]]]$data
fails <- function(expr) { m <- tryCatch({ expr; "" }, error = conditionMessage); stopifnot(nzchar(m)); m }

set.seed(7)
d <- data.frame(g = rep(c("ก", "ข"), c(17, 24)), y = round(c(rnorm(17, 11, 2), rnorm(24, 9.6, 3)), 2), z = round(rlnorm(41, 1, .6), 1))
d$z[c(2, 20, 30)] <- NA; d$g[41] <- NA
everything <- list(outcomes = c("y", "z"), student = TRUE, welch = TRUE, mann_whitney = TRUE, bayes = TRUE, mean_diff = TRUE, diff_ci = TRUE,
  diff_level = 90, cohen_d = TRUE, es_ci = TRUE, es_level = 99, descriptives = TRUE, mean_plot = TRUE, shapiro = TRUE, levene = TRUE, qq_plot = TRUE)
# The Bayes factor as in Rouder et al. (2009): an integral over g instead of over the effect.
rouder <- function(t, n1, n2, r) { v <- n1 + n2 - 2; N <- n1 * n2 / (n1 + n2)
  stats::integrate(function(g) (1 + N * g * r^2)^-.5 * (1 + t^2 / ((1 + N * g * r^2) * v))^(-(v + 1) / 2) * (2 * pi)^-.5 * g^-1.5 * exp(-1 / (2 * g)),
    0, Inf, rel.tol = 1e-10)$value / (1 + t^2 / v)^(-(v + 1) / 2) }
for (side in c("two.sided", "greater", "less")) for (missing in c("analysis", "listwise")) {
  r <- do.call(run, c(list(d, alternative = side, missing = missing), everything))
  for (i in 1:2) {
    v <- c("y", "z")[i]; k <- !is.na(d$g) & !is.na(d[[v]]) & (missing == "analysis" | !is.na(d$z))
    x <- d[[v]][k & d$g == "ก"]; y <- d[[v]][k & d$g == "ข"]; f <- full(r, i)
    for (j in 1:2) { t <- t.test(x, y, var.equal = j == 1, alternative = side, conf.level = .9)
      same(c(f$statistic[j], f$df[j], f$p[j], f$lower[j], f$upper[j], f$se[j]), c(t$statistic, t$parameter, t$p.value, t$conf.int, t$stderr))
      spread <- if (j == 1) sqrt((sum((x - mean(x))^2) + sum((y - mean(y))^2)) / (length(x) + length(y) - 2)) else sqrt((var(x) + var(y)) / 2)
      same(f$size[j], (mean(x) - mean(y)) / spread)
      # Each limit, turned back into a noncentral t, leaves 0.5% beyond the observed t.
      ncp <- c(f$es_lower[j], f$es_upper[j]) / (f$size[j] / f$statistic[j])
      same(suppressWarnings(stats::pt(f$statistic[j], f$df[j], ncp)), c(.995, .005), 1e-3) }
    same(t.test(x, y, var.equal = TRUE, alternative = side)$p.value, f$p[1])
    if (side == "two.sided") same(f$bf[1], rouder(f$statistic[1], length(x), length(y), .707), 1e-5)
    w <- suppressWarnings(wilcox.test(x, y, alternative = side, conf.int = TRUE, conf.level = .9))
    u <- unname(w$statistic); same(c(f$statistic[3], f$p[3], f$difference[3], f$lower[3], f$upper[3]), c(min(u, length(x) * length(y) - u), w$p.value, w$estimate, w$conf.int), 1e-6)
    same(f$size[3], 2 * u / (length(x) * length(y)) - 1)
  }
  # The exported script gives the same numbers and the files can be written.
  own <- new.env(parent = globalenv()); utils::capture.output(eval(parse(text = r$code, encoding = "UTF-8"), own))
  for (i in 1:2) same(as.matrix(own$analyses[[c("y", "z")[i]]][-c(1, 9)]), as.matrix(full(r, i)[names(own$analyses$y)][-c(1, 9)]))
  same(own$usage$z[["used"]] + own$usage$z[["excluded"]], 41); same(own$usage$y[["used"]], if (missing == "listwise") 37 else 40)
}
# The two one-sided Bayes factors average to the two-sided one; extreme results stay finite.
for (t in c(-7, -1.2, 0, 2.5, 30)) same(mean(c(ttest_bayes_factor(t, 20, 25, .5, "greater"), ttest_bayes_factor(t, 20, 25, .5, "less"))), ttest_bayes_factor(t, 20, 25, .5), 1e-5)
for (n in c(2, 2000)) for (t in c(0, 1, 12)) same(ttest_bayes_factor(t, n, n), rouder(t, n, n, .707), 1e-4)

stopifnot(identical(titles(r), c("ค่าเฉลี่ยแต่ละกลุ่ม", "สถิติเชิงพรรณนา", "ผลการทดสอบ", "ผลต่างค่าเฉลี่ย (ก ลบ ข)", "ขนาดอิทธิพล", titles(r)[6])),
  nrow(table_of(r, "ผลการทดสอบ")) == 6L, "ช่วงความเชื่อมั่น 90%" %in% names(table_of(r, "ผลต่าง")), "ช่วงความเชื่อมั่น 99%" %in% names(table_of(r, "ขนาด")),
  grepl("-\u221e", table_of(r, "ผลต่าง")[1, 5]), length(r$report_plots) == 4L, length(feed_capture_plots(r)) == 4L,
  grepl("Hodges-Lehmann", r$note), grepl("prior = 0.707", r$note), grepl("น้อยกว่า", r$note), grepl("Mann-Whitney U test", r$methodology))
file <- tempfile(fileext = ".docx"); write_docx_feed(list(r, r), file); write_docx_report(r, "x", file)
write_pdf_report(r, r$caption, if (nzchar(Sys.getenv("PDF_DIR"))) file.path(Sys.getenv("PDF_DIR"), "independent.pdf") else tempfile(), settings = project_describe_parameters(r$parameters))

# As it opens: Welch's test only, and only the two tables it had before.
r <- run(d); stopifnot(identical(titles(r), c("ค่าเฉลี่ยแต่ละกลุ่ม", "ผลการทดสอบ")), identical(table_of(r, "ผล")[["วิธีทดสอบ"]], "Welch's t"), is.null(r$report_plots))
stopifnot(!any(grepl("Bayes|ระดับความเชื่อมั่น", project_describe_parameters(r$parameters)[-(1:6)])))
r <- run(d, welch = FALSE); stopifnot(length(r$tables) == 1L, grepl("ยังไม่ได้เลือก", r$note))

# Letters follow the leading test.
skew <- data.frame(g = rep(c("a", "b"), each = 12), y = c(1:11, 500, 12:23)); r <- run(skew, welch = FALSE, mann_whitney = TRUE)
stopifnot(grepl("ᵇ", r$table[1, 2]), grepl("ᵃ", r$table[2, 2])); r <- run(skew, mann_whitney = TRUE); stopifnot(grepl("มาจาก Welch", r$note))

# Constant groups stop the t-tests but not Mann-Whitney U; complete separation has no interval of r.
flat <- data.frame(g = rep(c("a", "b"), each = 6), y = rep(1:2, each = 6))
fails(run(flat)); r <- run(flat, welch = FALSE, mann_whitney = TRUE, mean_diff = TRUE, diff_ci = TRUE, cohen_d = TRUE, es_ci = TRUE, mean_plot = TRUE, descriptives = TRUE)
stopifnot(abs(full(r)$size) == 1, table_of(r, "ขนาด")[1, 5] == "\u2013", length(feed_capture_plots(r)) == 1L)
flat$y <- 1; fails(run(flat, welch = FALSE, mann_whitney = TRUE)); fails(run(data.frame(g = letters[1:6], y = 1:6)))
tiny <- data.frame(g = c("a", "a", "b", "b"), y = c(1, 2, 4, 7)); r <- do.call(run, c(list(tiny), utils::modifyList(everything, list(outcomes = "y"))))
stopifnot(all(is.finite(unlist(full(r)[1:2, c("es_lower", "es_upper")]))))

# Many outcomes: eight plots of each kind.
wide <- data.frame(g = rep(c("a", "b"), 10), matrix(rnorm(200), 20)); r <- run(wide, outcomes = names(wide)[-1], mean_plot = TRUE, qq_plot = TRUE)
stopifnot(length(r$report_plots) == 2L * REPORT_MAX_PLOTS, length(feed_capture_plots(r)) == 16L)

# Project files: the page gets every setting back; files of earlier versions keep their one test.
back <- project_inputs("independent", r$parameters); stopifnot(setequal(names(back), project_input_ids("independent")), isTRUE(back$tt_mean_plot))
for (pooled in c(TRUE, FALSE)) { old <- project_validate(list(format = PROJECT_LEGACY_FORMATS[1], format_version = 1, method = "independent",
    parameters = list(group = "g", outcomes = "y", var_equal = pooled, alternative = "less")))
  back <- project_inputs("independent", old$parameters); stopifnot(back$tt_student == pooled, back$tt_welch != pooled, !back$tt_mann_whitney, !back$tt_diff) }
# Empty or impossible numbers on the page fall back to the defaults.
p <- analysis_parameters("independent", list(tt_diff_level = NA, tt_es_level = 100, tt_prior = 0)); stopifnot(p$diff_level == 95, p$es_level == 95, p$prior == .707, p$welch)
cat("Independent t-test option tests passed\n")
