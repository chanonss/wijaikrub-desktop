set.seed(1)
n <- 48
d <- list(rep(c("สูตร ก", "สูตร ข", "สูตร ค≥3"), 16), rep(c("เช้า", "เย็น"), each = 24), rep(paste("ผู้ชิม", 1:16), each = 3),
  round(rnorm(n, 6) + rep(c(0, 1, 2), 16), 2), round(rnorm(n, 5), 2), sample(1:5, n, TRUE), sample(1:5, n, TRUE), sample(1:5, n, TRUE),
  as.numeric(sample(1:3, n, TRUE)))
names(d) <- c("สูตร", "ช่วงเวลา", "ผู้ชิม", "คะแนนรวม", "ความชอบ α", "ข้อ 1", "ข้อ 2", "ข้อ ③", "ความหวาน")
d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
d[["ข้อ 2"]] <- pmin(5, pmax(1, d[["ข้อ 1"]] + sample(-1:1, n, TRUE))); d[["ข้อ ③"]] <- pmin(5, pmax(1, d[["ข้อ 1"]] + sample(-1:1, n, TRUE)))

# --- files in and out
csv <- file.path(OUT, "data.csv"); write_csv_utf8(d, csv, row.names = FALSE, na = "")
bytes <- readBin(csv, "raw", file.size(csv))
bare <- function(x) stats::setNames(lapply(x, as.vector), enc2utf8(names(x)))
same <- function(x) isTRUE(all.equal(bare(x), bare(d))) && identical(enc2utf8(names(x)), enc2utf8(names(d)))
files <- list(utf8 = bytes, bom = c(as.raw(c(0xEF, 0xBB, 0xBF)), bytes),
  utf16 = c(as.raw(c(0xFF, 0xFE)), iconv(list(bytes), "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]))
status <- character()
for (kind in names(files)) {
  path <- file.path(tempdir(), paste0(kind, ".csv")); writeBin(files[[kind]], path)
  got <- tryCatch(read_uploaded_data(list(name = "data.csv", datapath = path)), error = function(e) paste(conditionMessage(e), paste(deparse(conditionCall(e)), collapse = "")))
  status <- c(status, paste(kind, if (is.data.frame(got)) paste(dim(got), collapse = "x") else got, is.data.frame(got) && same(got)))
}
thai <- d[c("สูตร", "ช่วงเวลา", "คะแนนรวม")]; thai[[1]] <- sub("≥", "–", thai[[1]])
lines <- c(paste(names(thai), collapse = ","), paste(thai[[1]], thai[[2]], thai[[3]], sep = ","))
path <- file.path(tempdir(), "874.csv"); con <- file(path, "wb"); for (l in lines) writeBin(c(iconv(l, "UTF-8", "CP874", toRaw = TRUE)[[1]], as.raw(10)), con); close(con)
got <- read_uploaded_data(list(name = "x.csv", datapath = path)); status <- c(status, paste("cp874", paste(all.equal(bare(got), bare(thai)), collapse = "; ")))
project <- file.path(tempdir(), "p.wijai")
project_write(project, project_snapshot("frequency", list(variables = names(d)[1:2]), "ตาราง α", list(), NULL, d, "ข้อมูล.csv"), d)
opened <- project_read(project)
status <- c(status, paste("project", same(project_read_data(opened$data_path, opened$meta$columns)), opened$meta$caption, opened$meta$data_name, paste(unlist(opened$meta$parameters), collapse = "|")))
for (f in c("คะแนนรวม + `ความชอบ α`", "MEAN(`ข้อ 1`, `ข้อ 2`)", "IF(สูตร == 'สูตร ค≥3', 1, 0)"))
  status <- c(status, paste(f, tryCatch(paste(head(eval_compute_formula(d, f), 6), collapse = " "), error = function(e) conditionMessage(e))))
prep <- empty_data_prep(); prep$filters <- list(list(active = TRUE, expr = "สูตร == 'สูตร ค≥3' & `ความชอบ α` > 5"))
status <- c(status, paste("filter", tryCatch(paste(unlist(lapply(apply_data_prep(d, prep), function(x) if (is.data.frame(x)) dim(x) else if (is.character(x)) x)), collapse = " "), error = function(e) conditionMessage(e))))
status <- c(status, tryCatch(assert_numeric(d, "สูตร"), error = function(e) conditionMessage(e)), tryCatch(assert_columns(d, "ไม่มี α"), error = function(e) conditionMessage(e)))
put("files", status)

# --- interface
put("ui", c(as.character(htmltools::renderTags(workspace_ui())$html), as.character(about_page_ui()), as.character(alternative_control()), as.character(posthoc_control()),
  as.character(plot_shared_controls(TRUE))))
put("labels", c(names(METHOD_LABELS), METHOD_LABELS, METHODOLOGY, PENALTY_MODELS, names(PENALTY_MODELS), names(project_parameter_labels()), project_parameter_labels()))
put("server_code", {
  found <- character()
  walk <- function(e) { if (is.name(e) && identical(e, quote(expr = ))) return()
    if (is.call(e) || is.pairlist(e)) { found <<- c(found, names(e)); for (i in seq_along(e)) if (!is.null(e[[i]])) walk(e[[i]]) } }
  walk(body(analysis_server)); found <- unique(found[grepl("[^ -~]|<U", found)])
  vapply(found, function(name) restore_utf8(name), "")
})
put("choices", local({
  # every c("label" = "value") inside the server functions, evaluated
  found <- character()
  walk <- function(e) { if (is.name(e) && identical(e, quote(expr = ))) return()
    if (is.call(e)) { if (identical(e[[1]], quote(c)) || identical(e[[1]], quote(restore_names))) {
        v <- tryCatch(eval(e, app_env), error = function(x) NULL); if (is.character(v) && !is.null(names(v))) found <<- c(found, names(v)); if (identical(e[[1]], quote(restore_names))) return() }
      for (i in seq_along(e)) if (!is.null(e[[i]])) walk(e[[i]]) } }
  app_env <- environment(analysis_server); walk(body(analysis_server)); found
}))

# --- every analysis
q <- c("ข้อ 1", "ข้อ 2", "ข้อ ③")
plot_kinds <- list(
  plot_bar = list(bar_mode = "continuous", bar_convar = "ความชอบ α", bar_congroup1 = "สูตร", bar_congroup2 = "ช่วงเวลา", error_bars = "se"),
  plot_box = list(box_var = "ความชอบ α", box_group1 = "สูตร"), plot_hist = list(hist_var = "ความชอบ α", hist_group = "สูตร", hist_density = TRUE),
  plot_scatter = list(scat_x = "คะแนนรวม", scat_y = "ความชอบ α", scat_group = "สูตร", scat_reg_line = TRUE),
  plot_line = list(line_mode = "aggregated", line_x = "สูตร", line_y = "ความชอบ α", line_group = "ช่วงเวลา"))
cases <- c(list(
  frequency = list(variables = c("สูตร", "ข้อ ③"), quantitative = "ข้อ ③"),
  one_sample = list(outcomes = c("คะแนนรวม", "ความชอบ α"), mu = 5, cohen_d = TRUE, shapiro = TRUE, qq_plot = TRUE),
  independent = list(group = "ช่วงเวลา", outcomes = c("คะแนนรวม", "ความชอบ α"), student = TRUE, mann_whitney = TRUE, bayes = TRUE, mean_diff = TRUE, diff_ci = TRUE, es_ci = TRUE, descriptives = TRUE, mean_plot = TRUE, cohen_d = TRUE, shapiro = TRUE, levene = TRUE, qq_plot = TRUE),
  paired = list(first = "คะแนนรวม", second = "ความชอบ α", cohen_d = TRUE, shapiro = TRUE, qq_plot = TRUE),
  descriptive = list(layout = "wide", statistics = names(DESCRIPTIVE_STAT_LABELS), variables = c("คะแนนรวม", "ความชอบ α"), visualizations = c("histogram", "qq")),
  anova = list(treatment = "สูตร", outcomes = c("คะแนนรวม", "ความชอบ α"), posthoc = "DMRT", posthoc_cld = TRUE, posthoc_matrix = TRUE, report_table = TRUE, eta = TRUE, omega = TRUE, shapiro = TRUE, levene = TRUE, qq_plot = TRUE),
  rcbd = list(treatment = "สูตร", block = "ผู้ชิม", outcomes = c("คะแนนรวม", "ความชอบ α"), posthoc = "LSD", posthoc_cld = TRUE, posthoc_matrix = TRUE, shapiro = TRUE, qq_plot = TRUE),
  twoway = list(outcomes = "ความชอบ α", factor_a = "สูตร", factor_b = "ช่วงเวลา", posthoc = "DMRT", report_table = TRUE, partial_eta = TRUE),
  factorial = list(outcomes = "ความชอบ α", factors = c("สูตร", "ช่วงเวลา"), interactions = "สูตร × ช่วงเวลา", posthoc = "DMRT", require_sig = FALSE, posthoc_cld = TRUE, posthoc_desc = TRUE, posthoc_matrix = TRUE, report_table = TRUE, simple = TRUE, simple_sig = FALSE),
  correlation = list(variables = c("คะแนนรวม", "ความชอบ α", q), spearman = TRUE, kendall = TRUE, ci = TRUE, show_n = TRUE, flag = TRUE, plots = TRUE),
  reliability = list(variables = q, reverse = character(), scale_omega = TRUE, scale_mean = TRUE, scale_sd = TRUE, item_alpha = TRUE, item_omega = TRUE, item_mean = TRUE, item_sd = TRUE, item_rest = TRUE, heatmap = TRUE),
  pca = list(variables = c("คะแนนรวม", "ความชอบ α", q), correlations = TRUE, eigenvalues = TRUE, scree = TRUE, biplot = TRUE),
  crosstab = list(row = "สูตร", column = "ช่วงเวลา", corrected = TRUE, expected = TRUE, bar = TRUE),
  mann_whitney = list(outcomes = c("คะแนนรวม", "ข้อ ③"), group = "ช่วงเวลา", boxplot = TRUE),
  wilcoxon = list(first = "คะแนนรวม", second = "ความชอบ α", boxplot = TRUE),
  kruskal = list(outcomes = c("คะแนนรวม", "ความชอบ α"), group = "สูตร", posthoc = "dunn", letters = TRUE, boxplot = TRUE),
  friedman = list(variables = q, posthoc = "durbin", letters = TRUE, boxplot = TRUE),
  regression = list(outcome = "คะแนนรวม", covariates = c("ความชอบ α", "ข้อ 1"), factors = "สูตร", ci = TRUE, durbin = TRUE, residual_plot = TRUE, qq_plot = TRUE),
  penalty = list(panelist = "ผู้ชิม", product = "สูตร", overall = "คะแนนรวม", jar = "ความหวาน", low = stats::setNames("หวานน้อย α", "ความหวาน"), high = stats::setNames("หวานมาก", "ความหวาน"),
    pct = 20, drop = 1, alpha = 0.05, model = "1", scale = "3", basis = "product", direction = TRUE, between = TRUE, pairwise = TRUE)),
  lapply(plot_kinds, function(p) c(p, list(title = "กราฟ ≥ α", x_label = "", y_label = "ค่า ± S.D."))))
only <- Sys.getenv("CASES"); if (nzchar(only)) cases <- cases[strsplit(only, ",")[[1]]]
for (method in names(cases)) {
  failed <- tryCatch({
    p <- cases[[method]]; set.seed(1)
    r <- restore_result(do.call(analysis_function(method), c(list(data = d), p)))
    r$parameters <- p; r$method <- method; r$caption <- "ตาราง α – ทดสอบ"; r$input_data <- d
    r$code <- analysis_recipe(method, p, r$caption, d)
    show <- function(t) c(paste(names(t), collapse = " | "), do.call(paste, c(lapply(t, as.character), sep = " | ")))
    put(paste0(method, "-result"), c(if (is.data.frame(r$table)) show(r$table), r$note, unlist(lapply(r$tables, function(t) c(t$title, show(t$data)))),
      project_describe_parameters(p), if (is.data.frame(r$table)) as.character(report_html_table(r$table))))
    put(paste0(method, "-raw"), format_raw_report(r, method, r$caption))
    put(paste0(method, "-code"), r$code)
    if (nzchar(Sys.getenv("RUN_CODE"))) writeLines(enc2utf8(r$code), file.path(OUT, paste0(method, ".R")), useBytes = TRUE)
    f <- tempfile(fileext = ".docx"); write_docx_feed(list(r, r), f); x <- tempfile(); utils::unzip(f, files = "word/document.xml", exdir = x)
    xml <- readLines(file.path(x, "word/document.xml"), encoding = "UTF-8", warn = FALSE)
    put(paste0(method, "-docx"), regmatches(xml, gregexpr("<w:t[ >][^<]*", xml)) |> unlist())
    write_pdf_report(r, r$caption, file.path(OUT, paste0(method, ".pdf")), settings = project_describe_parameters(p), generated = as.POSIXct("2026-12-30", tz = "UTC"))
    b <- tempfile(fileext = ".zip"); write_analysis_bundle(r, b); x <- tempfile(); utils::unzip(b, exdir = x)
    put(paste0(method, "-bundlecsv"), readLines(file.path(x, "WijaiKrub-report.csv"), encoding = "UTF-8"))
    NULL
  }, error = function(e) paste(conditionMessage(e), paste(deparse(conditionCall(e)), collapse = "")))
  cat(method, if (is.null(failed)) "ok" else paste("FAILED", restore_utf8(failed)), "\n")
  if (!is.null(failed)) put(paste0(method, "-FAILED"), failed)
}
