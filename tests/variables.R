# Variable settings: taken names, renames used by formulas, ordinal variables in rank tests, and project files.
#   cd app; Rscript ../tests/variables.R
if (dir.exists(".local/R-library")) .libPaths(c(normalizePath(".local/R-library"), .libPaths()))
suppressPackageStartupMessages(library(shiny)); grDevices::pdf(NULL)
app <- new.env(parent = globalenv()); invisible(suppressWarnings(shiny:::sourceUTF8("app.R", app))); suppressMessages(attach(app))
fails <- function(expr) { m <- tryCatch({ expr; "" }, error = conditionMessage); stopifnot(nzchar(m)); m }
raw <- data.frame(`อายุ` = c(20, 30, 40, 50, 25, 35), `เพศ` = c("ช", "ญ", "ช", "ญ", "ช", "ญ"), Q1 = c(1, 2, 10, 5, 4, 3), Q2 = c(2, 2, 9, 6, 3, 1),
  `ระดับ` = c("น้อย", "มาก", "กลาง", "มาก", "น้อย", "กลาง"), check.names = FALSE)
cfg <- function(rename = "", measure = "nominal", ...) utils::modifyList(list(rename = rename, measure = measure, dtype = "auto", missing = "",
  description = "", labels = "", level_order = ""), list(...))
state <- empty_data_prep()
bundle <- function(p = state) apply_data_prep(raw, p)
problem <- function(name, except = NULL, p = state) variable_name_problem(name, p, bundle(p), except)
compute <- function(p, name, formula) { p$computed[[length(p$computed) + 1L]] <- list(name = name, formula = formula, description = ""); p }

# Names that are taken, and names that are not.
stopifnot(nzchar(problem("เพศ", "อายุ")), nzchar(problem("เพศ")), problem("อายุ", "อายุ") == "", problem("ใหม่") == "",
  free_variable_name("เพศ", names(raw)) == "เพศ_1")
# A rename is followed by formulas, transforms and filters, also twice, and its old name stays reserved while in use.
state <- compute(state, "รวม", "Q1 + Q2")
state$transforms <- list(list(name = "กลับ", source = "Q1", mode = "reverse_5", spec = "", description = ""))
state$filters <- list(list(expr = "Q1 >= 2", active = TRUE))
before <- bundle()
state <- set_variable(state, bundle(), "Q1", cfg("ข้อ1", "continuous")); state <- set_variable(state, bundle(), "ข้อ1", cfg("ข้อหนึ่ง", "continuous"))
after <- bundle()
stopifnot(identical(after$full_data[["รวม"]], before$full_data[["รวม"]]), identical(after$full_data[["กลับ"]], before$full_data[["กลับ"]]),
  identical(after$row_mask, before$row_mask), !length(after$filter_errors), "ข้อหนึ่ง" %in% names(after$data), !"Q1" %in% names(after$data),
  nzchar(problem("Q1")), problem("Q1", "ข้อหนึ่ง") == "", problem("ข้อ1") == "")
# Computed variables take settings and a new name; deleting one frees the name, unless another formula needs it.
state <- set_variable(state, bundle(), "รวม", cfg("คะแนน", "ordinal")); state <- compute(state, "สองเท่า", "รวม * 2")
stopifnot(bundle()$meta[["คะแนน"]]$measure == "ordinal", identical(levels(bundle()$full_data[["คะแนน"]]), c("3", "4", "7", "11", "19")),
  identical(bundle()$full_data[["สองเท่า"]], 2 * (raw$Q1 + raw$Q2)), variable_settings(state, bundle(), "คะแนน")$measure == "ordinal")
kept <- delete_variable(state, bundle(), "คะแนน")
stopifnot("คะแนน" %in% kept$deleted, "สองเท่า" %in% names(bundle(kept)$data), !"คะแนน" %in% names(bundle(kept)$data), nzchar(problem("คะแนน", p = kept)))
gone <- delete_variable(state, bundle(), "สองเท่า"); gone <- delete_variable(gone, bundle(gone), "คะแนน")
stopifnot(!length(gone$deleted), !length(gone$computed), problem("คะแนน", p = gone) == "")
# A column deleted from the file keeps its name reserved; two columns can swap names.
dropped <- delete_variable(empty_data_prep(), bundle(empty_data_prep()), "เพศ"); stopifnot(nzchar(problem("เพศ", p = dropped)))
swap <- bundle(list(setup = list(Q1 = cfg("Q2", "continuous"), Q2 = cfg("Q1", "continuous")), computed = list(), transforms = list(), filters = list(), deleted = character()))
stopifnot(identical(swap$full_data$Q2, raw$Q1), identical(swap$full_data$Q1, raw$Q2), !anyDuplicated(names(swap$full_data)))

# Level order: numbers by size, labels in the order of their codes.
ordinal <- empty_data_prep(); ordinal$setup <- list(Q1 = cfg("", "ordinal"), Q2 = cfg("", "ordinal", labels = "1 = ต่ำ\n2 = พอใช้\n10 = สูง"),
  `ระดับ` = cfg("", "ordinal", level_order = "น้อย\nกลาง\nมาก"))
b <- bundle(ordinal)
stopifnot(identical(levels(b$data$Q1), c("1", "2", "3", "4", "5", "10")), identical(levels(b$data$Q2)[1:2], c("ต่ำ", "พอใช้")),
  identical(eval_compute_formula(b$data, "Q1 * 2"), raw$Q1 * 2))
# Rank tests: ordinal numbers give the same result as plain numbers, worded levels the same as their positions.
run <- function(data, method, parameters) { r <- rank_method_data(data, method, parameters); list(note = r$note, table = do.call(analysis_function(method), c(list(data = r$data), parameters))$tables) }
p <- list(outcomes = "Q1", group = "เพศ")
stopifnot(identical(run(b$data, "mann_whitney", p), run(raw, "mann_whitney", p)))
coded <- raw; coded[["ระดับ"]] <- match(raw[["ระดับ"]], c("น้อย", "กลาง", "มาก")); p$outcomes <- "ระดับ"
worded <- run(b$data, "mann_whitney", p); stopifnot(identical(worded$table, run(coded, "mann_whitney", p)$table), grepl("1 = น้อย, 2 = กลาง, 3 = มาก", worded$note, fixed = TRUE))
fails(rank_method_data(b$data, "wilcoxon", list(first = "Q1", second = "ระดับ")))
pair <- list(first = "Q1", second = "Q2"); both <- ordinal; both$setup$Q2 <- cfg("", "ordinal")
stopifnot(identical(run(bundle(both)$data, "wilcoxon", pair), run(raw, "wilcoxon", pair)))

# The settings panel: one change at a time, the rest of the settings stays.
edit <- function(prep, name, field, value, item = NULL) edit_variable(prep, bundle(prep), raw, name, field, value, item)
rows <- function(prep, name) { b <- bundle(prep); variable_levels(variable_source(prep, b, raw, name), variable_settings(prep, b, name)) }
e <- edit(empty_data_prep(), "Q2", "measure", "ordinal")
e <- edit(e, "Q2", "label", "  ต่ำ ", "1"); e <- edit(e, "Q2", "label", "สูง", "10")
stopifnot(identical(rows(e, "Q2")$value, as.character(sort(unique(raw$Q2)))), identical(levels(bundle(e)$data$Q2)[1], "ต่ำ"))
first <- rows(e, "Q2")$value
e <- edit(e, "Q2", "move", "down", "1")
stopifnot(identical(rows(e, "Q2")$value, first[c(2, 1, seq_along(first)[-(1:2)])]), identical(levels(bundle(e)$data$Q2)[2], "ต่ำ"))
stopifnot(identical(edit(e, "Q2", "move", "up", first[2]), e))  # already first
e <- edit(e, "Q2", "name", "คะแนนใหม่"); e <- edit(e, "คะแนนใหม่", "label", "", "1")
stopifnot("คะแนนใหม่" %in% names(bundle(e)$data), levels(bundle(e)$data[["คะแนนใหม่"]])[2] == "1", rows(e, "คะแนนใหม่")$label[2] == "")
# Worded labels wait while the variable is a number, and are back when it is a group again.
numbers <- edit(edit(empty_data_prep(), "Q1", "label", "น้อยมาก", "1"), "Q1", "measure", "continuous")
stopifnot(identical(as.numeric(bundle(numbers)$data$Q1), as.numeric(raw$Q1)))
groups <- edit(numbers, "Q1", "measure", "nominal"); stopifnot(levels(bundle(groups)$data$Q1)[1] == "น้อยมาก")
# A value marked as "no answer" leaves the levels, also when it was in the order.
e <- edit(e, "คะแนนใหม่", "missing", "1"); stopifnot(!"1" %in% rows(e, "คะแนนใหม่")$value, !"1" %in% levels(bundle(e)$data[["คะแนนใหม่"]]))
# Calculated variables have the same panel; an order written with labels is understood.
made <- empty_data_prep(); made$computed <- list(list(name = "สองเท่า", formula = "Q1 * 2"))
made <- edit(made, "สองเท่า", "measure", "ordinal"); made <- edit(made, "สองเท่า", "label", "ต่ำสุด", "2")
stopifnot(rows(made, "สองเท่า")$value[1] == "2", levels(bundle(made)$data[["สองเท่า"]])[1] == "ต่ำสุด")
stopifnot(identical(variable_levels(c("1", "2"), list(labels = "1 = ก\n2 = ข", level_order = "ข\nก"))$value, c("2", "1")))
stopifnot(not_numbers(c("1", "x", NA, "")) == 1L)

# Only calculations are allowed in formulas.
for (bad in c("system('ls')", "base::system('ls')", "get('system')('ls')", "(function(x) x)(1)", "x <- 1", "eval(parse(text='1'))", "{1}", "Q1$a", "`if`(TRUE, 1)"))
  fails(formula_expression(bad))
for (good in c("MEAN(Q1, Q2)", "เพศ == 'ช' & Q1 >= 2", "`อายุ` %in% c(20, 30)", "(6 - Q1) / 2", "IF(is.na(Q1), 0, -Q1)")) formula_expression(good)
# The functions the app writes itself, for reliability and component scores.
formula_expression("((6 - `ข้อ 1`) + Q2) / 2"); formula_expression("(-1.5) + (0.25) * Q1 + (1.5) * `ข้อ 2`")

# A project gives back every setting; deleted columns stay out of the file unless a formula needs them.
everything <- state; everything$setup <- c(everything$setup, ordinal$setup["ระดับ"])
everything <- delete_variable(everything, bundle(everything), "เพศ"); everything <- delete_variable(everything, bundle(everything), "Q2")
save <- function(prep, method = "", parameters = list(), edit = identity) {
  file <- tempfile(fileext = ".wijai"); kept <- project_data_to_save(raw, prep)
  project_write(file, edit(project_snapshot(method, parameters, "", digits_to_text_test, NULL, data = kept$data, data_name = "a.csv", prep = kept$prep)), kept$data)
  file
}
digits_to_text_test <- list(mean = "auto")
opened <- project_read(save(everything)); data <- project_read_data(opened$data_path, opened$meta$columns)
again <- apply_data_prep(data, opened$meta$prep); wanted <- bundle(everything)
stopifnot(opened$meta$method == "", !"เพศ" %in% names(data), "Q2" %in% names(data), !"Q2" %in% names(again$data),
  isTRUE(all.equal(again$data, wanted$data)), identical(again$meta[names(again$data)], wanted$meta[names(wanted$data)]), identical(again$row_mask, wanted$row_mask))
version <- function(file) { d <- tempfile(); utils::unzip(file, exdir = d); jsonlite::fromJSON(file.path(d, "project.json"))$format_version }
stopifnot(version(save(everything)) == 2, version(save(empty_data_prep(), "frequency", list(variables = "เพศ"))) == 1)
fails(project_read(save(state, edit = function(s) { s$variables$computed[[1]]$formula <- "system('ls')"; s })))
fails(project_read(save(state, edit = function(s) { s$variables$setup[[1]]$column <- "ไม่มี"; s })))

stopifnot(csv_loses_settings(b), csv_loses_settings(bundle(list(setup = list(`อายุ` = cfg()), computed = list(), transforms = list(), filters = list(), deleted = character()))),
  !csv_loses_settings(bundle(empty_data_prep())))
cat("variables: all checks passed\n")
