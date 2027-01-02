# The examples (ตัวอย่าง): every method has one, it runs with its own settings, and every number in its
# interpretation is one the app computes.
#   cd app; Rscript ../tests/examples.R
if (dir.exists(".local/R-library")) .libPaths(c(normalizePath(".local/R-library"), .libPaths()))
suppressPackageStartupMessages(library(shiny)); grDevices::pdf(NULL)
app <- new.env(parent = globalenv()); invisible(suppressWarnings(shiny:::sourceUTF8("app.R", app))); suppressMessages(attach(app))

methods <- names(METHOD_LABELS)
stopifnot(setequal(names(EXAMPLE_SETTINGS), methods), setequal(names(EXAMPLE_TEXTS), methods),
  setequal(unlist(lapply(EXAMPLE_GROUPS, `[[`, 2)), methods), !anyDuplicated(unlist(lapply(EXAMPLE_GROUPS, `[[`, 2))),
  sum(file.size(list.files(EXAMPLE_DIR, full.names = TRUE))) < 50 * 1024,
  setequal(sub("\\.csv$", "", list.files(EXAMPLE_DIR)), names(EXAMPLE_DATA)), !anyDuplicated(EXAMPLE_DATA))

results <- lapply(stats::setNames(methods, methods), function(method) {
  example <- EXAMPLE_SETTINGS[[method]]; p <- example$parameters
  d <- read_uploaded_data(list(name = example_file_name(method), datapath = example_path(method)))
  stopifnot(!length(attr(d, "import_warnings")), example_matches(method, p, names(d)))
  # Every setting can be put back on the page.
  stopifnot(all(names(p) %in% names(project_input_ids(method))))
  if (startsWith(method, "plot_")) p$plot_kind <- method
  r <- restore_result(do.call(analysis_function(method), c(list(data = d), p))); r$data <- d; r
})

# Numbers that are not printed in the report itself: computed here from the data.
data <- lapply(results, `[[`, "data")
m <- function(method, column, by = NULL, level = NULL, f = mean) { d <- data[[method]]; f(d[[column]][if (is.null(by)) TRUE else d[[by]] == level]) }
fixed <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")
derived <- list(
  one_sample = c(fixed(7 - m("one_sample", "ชั่วโมงนอน")), nrow(data$one_sample) - 1),
  paired = fixed(m("paired", "คะแนนหลังเรียน") - m("paired", "คะแนนก่อนเรียน")),
  anova = fixed(100 * 0.893, 1),
  rcbd = fixed(m("rcbd", "ผลผลิต (กก./ไร่)", "ปุ๋ย", "เคมีครึ่งหนึ่ง + หมัก") - m("rcbd", "ผลผลิต (กก./ไร่)", "ปุ๋ย", "ปุ๋ยเคมี")),
  kruskal = fixed(100 * 0.290, 1),
  regression = c(fixed(100 * 0.529, 1), range(data$regression[["ชั่วโมงอ่านหนังสือ"]])),
  reliability = range(data$reliability), pca = ncol(data$pca),
  plot_bar = table(data$plot_bar[["ที่พัก"]]),
  plot_box = max(data$plot_box[["ความแข็ง (N)"]][data$plot_box[["แป้งกล้วย"]] == "กล้วย 0%"]),
  frequency = nrow(data$frequency))
# Conventions and plain wording: thresholds, scale limits, "1 hour more", advice.
wording <- list(
  descriptive = c("0", "40"), frequency = "100", independent = "0.8", paired = "1",
  one_sample = "0.5", rcbd = "5", twoway = c("0.14"),
  factorial = "3", mann_whitney = c("-1", "1"), wilcoxon = c("0", "10", "1"), friedman = c("0", "1"),
  crosstab = c("0", "1"), correlation = "0", regression = c("1", "0", "5"),
  reliability = c("1", "0.70", "0.95"), pca = c("0.60"), penalty = c("1", "2", "3", "20"), plot_bar = "0", plot_hist = "10",
  plot_scatter = c("40", "95"), plot_line = "0")
numbers <- function(x) unlist(regmatches(x, gregexpr("(?<![0-9A-Za-z.])-?[0-9][0-9,]*(?:\\.[0-9]+)?", gsub(",(?![0-9]{3}(?![0-9]))", " ", x, perl = TRUE), perl = TRUE)))
missing <- character()
for (method in methods) {
  r <- results[[method]]; text <- EXAMPLE_TEXTS[[method]]
  tables <- c(if (is.null(r$tables)) list(r$table) else lapply(r$tables, `[[`, "data"), list(r$frequency_table, if (is.null(r$tables)) NULL else r$table))
  shown <- c(unlist(lapply(tables, function(t) c(names(t), unlist(lapply(t, as.character))))), r$note, r$diagnostics,
    unlist(EXAMPLE_SETTINGS[[method]]$parameters), METHOD_LABELS[[method]])
  known <- c(numbers(shown), as.character(derived[[method]]), wording[[method]], "0.05")
  used <- unique(numbers(unlist(text)))
  bad <- setdiff(used, known); if (length(bad)) missing <- c(missing, paste0(method, ": ", paste(bad, collapse = ", ")))
  # The middle column of "อ่านทีละค่า" is copied from the report, character for character.
  for (row in text$values) for (value in strsplit(row[2], ", | และ | ถึง ")[[1]]) {
    cells <- c(unlist(lapply(tables, function(t) unlist(lapply(t, as.character)))), unlist(lapply(tables, function(t) if (all(c("Mean", "กลุ่ม") %in% names(t))) paste(t$Mean, t[["กลุ่ม"]]))),
      as.character(unlist(derived[[method]])))
    if (grepl("[0-9]", value) && !value %in% cells) missing <- c(missing, paste0(method, ", ", row[1], ": ", value))
  }
}
if (length(missing)) stop("Numbers the app does not show:\n", paste(missing, collapse = "\n"))

# Statements about the data that the tables do not show.
pre <- independent_analysis(data$independent, "วิธีสอน", "คะแนนก่อนเรียน")
stopifnot(!any(grepl("*", unlist(lapply(pre$tables, function(t) t$data[["ค่าสถิติ"]])), fixed = TRUE)))
# Options changed by the user are noticed; numbers typed as text and a different order are not a change.
p <- EXAMPLE_SETTINGS$anova$parameters; columns <- names(data$anova)
stopifnot(!example_matches("anova", utils::modifyList(p, list(posthoc = "HSD")), columns),
  !example_matches("twoway", c(EXAMPLE_SETTINGS$twoway$parameters, block = "ซ้ำ"), names(data$twoway)),
  example_matches("twoway", c(EXAMPLE_SETTINGS$twoway$parameters, block = ""), names(data$twoway)),
  example_matches("one_sample", utils::modifyList(EXAMPLE_SETTINGS$one_sample$parameters, list(mu = "7")), names(data$one_sample)),
  is_example_name(example_file_name("anova")), !is_example_name(NULL), !is_example_name("คุกกี้.csv"))
invisible(lapply(methods, function(method) for (state in c("match", "changed", "other", "opening")) as.character(example_guide(method, state))))
stopifnot(grepl("data-open-example=\"plot_line\"", as.character(example_gallery("anova")), fixed = TRUE))
cat("Example tests passed\n")
