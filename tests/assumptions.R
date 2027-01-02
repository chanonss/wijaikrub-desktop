# Assumption checks: compares them with plain R, checks the edge cases, and the exported R script and files.
#   cd app; Rscript ../tests/assumptions.R
if (dir.exists(".local/R-library")) .libPaths(c(normalizePath(".local/R-library"), .libPaths()))
suppressPackageStartupMessages(library(shiny)); grDevices::pdf(NULL)
app <- new.env(parent = globalenv()); invisible(suppressWarnings(shiny:::sourceUTF8("app.R", app))); suppressMessages(attach(app))
same <- function(a, b) stopifnot(isTRUE(all.equal(unname(a), unname(b), tolerance = 1e-9)))
run <- function(method, d, ...) { p <- list(...); r <- do.call(analysis_function(method), c(list(data = d), p))
  r$parameters <- p; r$method <- method; r$caption <- "ทดสอบ"; r$input_data <- d; r$code <- analysis_recipe(method, p, r$caption, d); r }
last <- function(r) r$tables[[length(r$tables)]]$data
plain_levene <- function(y, g) { z <- abs(y - ave(y, g, FUN = median)); a <- anova(lm(z ~ factor(g))); c(a[["F value"]][1], a[["Pr(>F)"]][1]) }

set.seed(4)
d <- data.frame(g2 = rep(c("ก", "ข"), 30), g3 = rep(c("x", "y", "z"), 20), b = rep(1:20, each = 3), y = round(rnorm(60, 10), 2),
  s = round(rlnorm(60, 2, 1), 2)); d$w <- d$y + round(rexp(60), 2); d$y[5] <- NA; d$g3[8] <- NA
numbers <- function(r, i) r$raw_sections[[i]]$outputs[["Assumption checks"]]
check <- function(r, i, x, levene = NULL) { n <- numbers(r, i); t <- shapiro.test(x); same(n$statistic[1], t$statistic); same(n$p_value[1], t$p.value)
  if (!is.null(levene)) same(c(n$statistic[2], n$p_value[2]), levene) }
v <- c("y", "s")
one <- run("one_sample", d, outcomes = v, mu = 9, alternative = "two.sided", shapiro = TRUE, qq_plot = TRUE)
ind <- run("independent", d, group = "g2", outcomes = v, welch = TRUE, alternative = "two.sided", cohen_d = TRUE, shapiro = TRUE, levene = TRUE, qq_plot = TRUE)
pai <- run("paired", d, first = "y", second = "w", alternative = "two.sided", shapiro = TRUE, qq_plot = TRUE)
ano <- run("anova", d, treatment = "g3", outcomes = v, posthoc = "DMRT", posthoc_cld = TRUE, eta = TRUE, shapiro = TRUE, levene = TRUE, qq_plot = TRUE)
blo <- run("rcbd", d, treatment = "g3", block = "b", outcomes = v, posthoc = "none", shapiro = TRUE, qq_plot = TRUE)
check(pai, 1, na.omit(d$y - d$w))
for (i in 1:2) { d$.y <- d[[v[i]]]
  check(one, i, na.omit(d$.y))
  k <- !is.na(d$.y); check(ind, i, residuals(lm(.y ~ g2, d)), plain_levene(d$.y[k], d$g2[k]))
  k <- k & !is.na(d$g3); check(ano, i, residuals(aov(.y ~ g3, d)), plain_levene(d$.y[k], d$g3[k]))
  check(blo, i, residuals(aov(.y ~ factor(b) + g3, d)))
}
stopifnot(grepl("Mann-Whitney", ind$note), grepl("Kruskal", ano$note), grepl("Friedman", blo$note) || all(numbers(blo, 2)$p_value > .05), grepl("Wilcoxon", pai$note),
  length(ind$report_plots) == 2L, nrow(last(ind)) == 4L, nrow(last(blo)) == 2L)

# The exported script gives the same numbers; every report file can be written.
for (r in list(one, ind, pai, ano, blo)) {
  own <- new.env(parent = globalenv()); utils::capture.output(eval(parse(text = r$code, encoding = "UTF-8"), own))
  a <- own$analyses[startsWith(names(own$analyses), "Assumption checks")]; stopifnot(length(a) == length(r$raw_sections))
  for (i in seq_along(a)) { same(vapply(a[[i]], `[[`, 0, "p"), numbers(r, i)$p_value); same(vapply(a[[i]], `[[`, 0, "statistic"), numbers(r, i)$statistic) }
  stopifnot(grepl("Assumption checks", format_raw_report(r, r$method, "x")), length(feed_capture_plots(r)) == length(r$report_plots))
  f <- tempfile(fileext = ".docx"); write_docx_feed(list(r, r), f); write_docx_report(r, "x", f)
  write_pdf_report(r, r$caption, if (nzchar(Sys.getenv("PDF_DIR"))) file.path(Sys.getenv("PDF_DIR"), paste0(r$method, ".pdf")) else tempfile(),
    settings = project_describe_parameters(r$parameters))
  back <- project_inputs(r$method, r$parameters); stopifnot(isTRUE(back$as_shapiro), isTRUE(back$as_qq))
  old <- project_inputs(r$method, r$parameters[setdiff(names(r$parameters), c("shapiro", "levene", "qq_plot"))])
  stopifnot(identical(old$as_shapiro, FALSE), identical(old$as_qq, FALSE), is.null(old$as_levene) == !(r$method %in% c("independent", "anova")))
}

# Off by default: nothing about the checks appears.
off <- run("anova", d, treatment = "g3", outcomes = v, posthoc = "none")
stopifnot(length(off$tables) == 2L, is.null(off$report_plots), !grepl("Shapiro", paste(off$note, off$methodology)))

# Few, many, constant, small groups.
small <- data.frame(g = rep(c("a", "b"), each = 2), y = c(1, 2, 4, 7))
r <- run("independent", small, group = "g", outcomes = "y", welch = TRUE, alternative = "two.sided", shapiro = TRUE, levene = TRUE)
stopifnot(grepl("ไม่ถึง 3 ค่า", last(r)[2, "ผล"]), grepl("ไม่ถึง 20", r$note))
stopifnot(grepl("ไม่ถึง 3 ค่า", last(run("one_sample", small[1:2, ], outcomes = "y", mu = 0, alternative = "two.sided", shapiro = TRUE))[1, "ผล"]))
flat <- data.frame(g = rep(c("a", "b", "c"), each = 4), y = rep(c(.1, .2, .3), each = 4) + 0); flat$y <- flat$y * 3
stopifnot(all(vapply(assumption_compute(flat, list(treatment = "g", outcomes = "y", shapiro = TRUE, levene = TRUE))[[1]][-1], `[[`, "", "problem") == "constant"))
many <- data.frame(g = rep(c("a", "b"), 3000), y = rnorm(6000), s = rexp(6000), h = NA_real_); many$h[1:400] <- rexp(400)
r <- run("independent", many, group = "g", outcomes = c("y", "h"), student = TRUE, welch = FALSE, alternative = "two.sided", shapiro = TRUE, levene = TRUE, qq_plot = TRUE)
stopifnot(grepl("เกิน 5,000", last(r)[1, "ผล"]), !is.na(numbers(r, 1)$p_value[2]), grepl("h: ข้อมูลมาก", r$note), !grepl("Mann-Whitney", r$note))
wide <- as.data.frame(matrix(rnorm(300), 30)); r <- run("one_sample", wide, outcomes = names(wide), mu = 0, alternative = "two.sided", qq_plot = TRUE)
stopifnot(length(r$report_plots) == REPORT_MAX_PLOTS, grepl("เฉพาะ 8", r$note), is.null(r$tables))

# Descriptive statistics.
many$e <- NA_real_; many$e[1:2] <- 1:2
r <- run("descriptive", many, layout = "wide", statistics = c("n", "mean", "shapiro"), variables = c("y", "h", "e"), visualizations = c("histogram", "qq"))
same(r$raw_sections[[2]]$outputs[["Shapiro-Wilk"]]$p_value, shapiro.test(many$h)$p.value)
stopifnot(r$table[["p-value (ปกติ)"]][c(1, 3)] == "\u2013", grepl("เกิน 5,000", r$note), length(r$report_plots) == 2L, length(feed_capture_plots(r)) == 3L)
own <- new.env(parent = globalenv()); utils::capture.output(eval(parse(text = r$code, encoding = "UTF-8"), own)); same(own$analyses$h$shapiro$p, shapiro.test(many$h)$p.value)
back <- project_inputs("descriptive", r$parameters)
stopifnot(identical(back$desc_stat_dist, "shapiro"), identical(back$desc_stat_disp, ""), identical(back$desc_stat_sample, "n"), identical(back$descriptive_visualizations, c("histogram", "qq")))

# Two-way and factorial ANOVA: Levene is not run with two replicates, and is right with three.
for (k in 2:3) {
  x <- expand.grid(r = seq_len(k), A = c("a1", "a2", "a3"), B = c("b1", "b2")); set.seed(3); x$y <- rnorm(nrow(x), 10)
  two <- run("twoway", x, outcomes = "y", factor_a = "A", factor_b = "B", posthoc = "none")
  fac <- run("factorial", x, outcomes = "y", factors = c("A", "B"), interactions = "A × B", posthoc = "none", simple = FALSE, simple_sig = TRUE)
  for (r in list(two, fac)) {
    p <- r$raw_sections[[1]]$outputs[["Residual assumption checks"]]$p_value[2]
    if (k == 2) stopifnot(is.na(p), grepl("ไม่ได้ทดสอบ Levene", paste(r$diagnostics, collapse = "")), !grepl("อาจไม่เป็นไปตาม", paste(r$diagnostics, collapse = ""))) else {
      same(p, plain_levene(x$y, paste(x$A, x$B))[2]); stopifnot(grepl("Levene p = 0", paste(r$diagnostics, collapse = ""))) }
    own <- new.env(parent = globalenv()); utils::capture.output(eval(parse(text = r$code, encoding = "UTF-8"), own))
    same(own$analyses[[1]]$assumptions$p_value[2], p)
  }
}
cat("Assumption tests passed\n")
