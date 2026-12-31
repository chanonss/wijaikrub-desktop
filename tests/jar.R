# JAR analysis: checks the extra tests against independent R functions, and the exported R script and
# files against the app.   cd app; Rscript ../tests/jar.R
if (dir.exists(".local/R-library")) .libPaths(c(normalizePath(".local/R-library"), .libPaths()))
suppressPackageStartupMessages(library(shiny)); grDevices::pdf(NULL)
app <- new.env(parent = globalenv()); invisible(suppressWarnings(shiny:::sourceUTF8("app.R", app))); suppressMessages(attach(app))
same <- function(a, b, tolerance = 1e-9) stopifnot(isTRUE(all.equal(unname(a), unname(b), tolerance = tolerance)))
stopifnot(identical(jar_collapse5(c(1:5, NA)), c(1, 1, 2, 3, 3, NA)))

# Cochran's Q equals the Cochran-Mantel-Haenszel test with consumers as strata; two products equal exact McNemar.
set.seed(1); n <- 40; long <- function(x) list(consumer = c(row(x)), product = LETTERS[c(col(x))], overall = rep(5, length(x)),
  jar = list(j = ifelse(c(x) == 1, 2, 1)))
for (i in 1:5) {
  x <- matrix(rbinom(3 * n, 1, rep(c(.3, .5, .7), each = n)), n); d <- long(x)
  r <- jar_between(d$consumer, d$product, d$overall, d$jar, alpha = 1)
  u <- x[rowSums(x) %in% 1:2, ]; m <- mantelhaen.test(table(c(col(u)), c(u), c(row(u))))
  same(r$tests$q, m$statistic); same(r$tests$p, m$p.value); same(c(r$tests$pct), 100 * colMeans(x))
  raw <- combn(3, 2, function(p) { b <- sum(x[, p[1]] > x[, p[2]]); c <- sum(x[, p[1]] < x[, p[2]]); binom.test(b, b + c)$p.value })
  same(r$pairs$p_holm, p.adjust(raw, "holm"))
  two <- long(x[, 1:2]); same(jar_between(two$consumer, two$product, two$overall, two$jar)$tests$p, raw[1])
  s <- u[1:7, ]; spread <- function(m) sum((colSums(m) - mean(colSums(m)))^2)
  all <- as.matrix(expand.grid(rep(list(1:3), 7)))
  hits <- mean(apply(all, 1, function(a) { t <- matrix(ifelse(rowSums(s) == 1, 0, 1), 7, 3); t[cbind(1:7, a)] <- 1 - t[cbind(1:7, a)]
    spread(t) >= spread(s) - 1e-9 }))
  same(jar_q_exact(s), hits)
}
# Missing products, repeated rows, one product, nobody complete, everyone alike.
d <- long(x); keep <- -c(1, 45); r <- jar_between(d$consumer[keep], d$product[keep], d$overall[keep], list(j = d$jar$j[keep]))
stopifnot(r$tests$n == n - 2, r$tests$dropped == 2)

p <- c("สูตร A", "สูตร B", "สูตร C"); set.seed(7)
data <- data.frame(`ผู้ชิม` = rep(sprintf("P%02d", 1:50), 3), `สูตร` = rep(p, each = 50),
  `ความชอบ` = sample(4:9, 150, TRUE), `หวาน` = c(sample(1:5, 50, TRUE, c(.05, .1, .3, .35, .2)), sample(1:5, 50, TRUE, c(.03, .07, .8, .07, .03)),
    sample(1:5, 50, TRUE, c(.2, .3, .3, .1, .1))), `เปรี้ยว` = sample(1:5, 150, TRUE), check.names = FALSE)[-c(3, 77), ]
base <- list(panelist = "ผู้ชิม", product = "สูตร", overall = "ความชอบ", jar = c("หวาน", "เปรี้ยว"), low = NULL, high = NULL,
  pct = 20, drop = 1, alpha = 0.05, model = "1", scale = "5", basis = "pooled", direction = TRUE, between = TRUE, pairwise = TRUE)
run <- function(d = data, ...) { a <- modifyList(base, list(...)); r <- do.call(penalty_analysis, c(list(data = d), a))
  r$parameters <- a; r$method <- "penalty"; r$caption <- "ทดสอบ"; r$input_data <- d; r$code <- analysis_recipe("penalty", a, r$caption, d); r }
refused <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
three <- data; three[4:5] <- lapply(three[4:5], jar_collapse5)
stopifnot(identical(run()$table, run(three, scale = "3")$table), refused(run(scale = "3")), refused(run(scale = "7")),
  refused(run(model = "2", basis = "product")), length(run(model = "2")$tables) == 5L,
  grepl("4 หรือ 5", run(three)$diagnostics), length(run(direction = FALSE, between = FALSE)$tables) == 2L)
repeated <- run(rbind(data, data[1, ])); stopifnot(grepl("Cochran's Q ไม่ได้", repeated$diagnostics), length(repeated$tables) == 3L)
one <- run(data[data[["สูตร"]] == p[1], ]); stopifnot(grepl("อย่างน้อย 2", one$diagnostics))
apart <- data; apart[["ผู้ชิม"]] <- seq_len(nrow(apart)); stopifnot(run(apart)$tables[[4]]$data$Q == "–")
alike <- data; alike[["หวาน"]] <- 3; stopifnot(any(run(alike)$tables[[3]]$data[["ผล"]] == "ประเมินไม่ได้"))

# Mean drop per product equals a separate regression for each product.
r <- run(basis = "product")
for (one in p) { k <- data[["สูตร"]] == one; g <- relevel(factor(jar_collapse5(data[["หวาน"]][k])), "2")
  s <- summary(lm(data[["ความชอบ"]][k] ~ g))$coefficients; got <- subset(r$penalty_numeric, product == one & attribute == "หวาน")
  same(got$drop, -s[2:3, 1]); same(got$p, s[2:3, 4]) }

# Standalone script, Word, PDF, ZIP, settings.
for (r in list(run(), r)) {
  own <- new.env(parent = globalenv()); utils::capture.output(eval(parse(text = r$code, encoding = "UTF-8"), own))
  same(own$analyses[[1]]$drop, r$penalty_numeric$drop)
  same(own$analyses[["Too little vs too much (sign test)"]]$p, jar_direction(data[["สูตร"]], data[["ความชอบ"]], lapply(data[4:5], jar_collapse5))$p)
  stopifnot(!is.null(own$analyses[["JAR between products (Cochran's Q)"]]), !is.null(own$analyses[["Pairwise McNemar tests (Holm)"]]))
  invisible(format_raw_report(r, "penalty", "x"))
  f <- tempfile(fileext = ".docx"); write_docx_feed(list(r), f); write_docx_feed(list(r, r), f)
  x <- tempfile(); unzip(f, files = "word/document.xml", exdir = x); xml <- paste(readLines(file.path(x, "word/document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")
  for (t in r$tables) stopifnot(grepl(htmltools::htmlEscape(t$title), xml, fixed = TRUE) || grepl(t$title, xml, fixed = TRUE))
  write_pdf_report(r, r$caption, Sys.getenv("JAR_PDF", tempfile()), settings = project_describe_parameters(r$parameters))
  write_analysis_bundle(r, tempfile(fileext = ".zip"))
}
old <- project_inputs("penalty", base[1:10]); stopifnot(old$penalty_scale == "3", identical(old$penalty_between, FALSE))
kept <- project_inputs("penalty", base); stopifnot(kept$penalty_scale == "5", isTRUE(kept$penalty_between))
cat("JAR tests passed\n")
