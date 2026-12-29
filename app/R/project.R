# Project files (.wijai) and settings templates, saved to and opened from the user's own computer.
#
# A project is a ZIP holding project.json + data.csv (plain text only: no R serialization is ever
# read back, so opening a file cannot run code). A template is a JSON file with the same settings
# and no data. Opening re-runs the analysis, so results always match the settings.

PROJECT_FORMAT <- "wijaikrub-project"
PROJECT_LEGACY_FORMATS <- c("wijaikrub-project", "hetsap-project")
PROJECT_FORMAT_VERSION <- 1L
PROJECT_MAX_BYTES <- 60 * 1024^2

# Input ids of each method, in the same order as analysis_parameters(). Used to restore settings.
project_input_ids <- function(method) {
  switch(method,
    frequency = c(variables = "frequency_vars", quantitative = "frequency_quantitative"),
    one_sample = c(outcomes = "outcomes", mu = "mu", alternative = "alternative"),
    independent = c(group = "group", outcomes = "outcomes", var_equal = "var_equal", alternative = "alternative"),
    paired = c(first = "paired_first", second = "paired_second", alternative = "alternative"),
    descriptive = c(layout = "descriptive_layout", statistics = "descriptive_statistics",
      variables = "descriptive_variables", category = "descriptive_category",
      observed_value = "descriptive_value", visualizations = "descriptive_visualizations"),
    anova = c(treatment = "treatment", outcomes = "outcomes", posthoc = "posthoc",
      require_sig = "anova_require_sig", posthoc_cld = "anova_posthoc_cld",
      posthoc_desc = "anova_posthoc_desc", posthoc_matrix = "anova_posthoc_matrix",
      posthoc_pval = "anova_posthoc_pval", report_table = "anova_report_table"),
    rcbd = c(treatment = "treatment", block = "block", outcomes = "outcomes", posthoc = "posthoc",
      require_sig = "anova_require_sig", posthoc_cld = "anova_posthoc_cld",
      posthoc_desc = "anova_posthoc_desc", posthoc_matrix = "anova_posthoc_matrix",
      posthoc_pval = "anova_posthoc_pval", report_table = "anova_report_table"),
    twoway = c(outcomes = "outcomes", factor_a = "twoway_a", factor_b = "twoway_b", block = "twoway_block",
      posthoc = "posthoc", report_table = "anova_report_table"),
    penalty = c(panelist = "penalty_panelist", product = "penalty_product", overall = "penalty_overall",
      jar = "penalty_jar", pct = "penalty_pct", drop = "penalty_drop", alpha = "penalty_alpha",
      model = "penalty_model"),
    correlation = c(variables = "corr_variables", pearson = "corr_pearson", spearman = "corr_spearman",
      kendall = "corr_kendall", sig = "corr_sig", flag = "corr_flag", show_n = "corr_n",
      ci = "corr_ci", ci_width = "corr_ci_width", hypothesis = "corr_hypothesis",
      plots = "corr_plots", plot_dens = "corr_plot_dens", plot_stats = "corr_plot_stats"),
    plot_bar = c(bar_mode = "plot_bar_mode", bar_catvar = "plot_bar_catvar", bar_catgroup = "plot_bar_catgroup",
      bar_convar = "plot_bar_convar", bar_congroup1 = "plot_bar_congroup1", bar_congroup2 = "plot_bar_congroup2",
      bar_counts = "plot_bar_counts", bar_counts_labels = "plot_bar_counts_labels", bar_counts_group = "plot_bar_counts_group",
      bar_width = "plot_bar_width", bar_type = "plot_bar_type", value_labels = "plot_bar_value_labels",
      error_bars = "plot_error_bars", ci_width = "plot_ci_width", palette = "plot_palette", flip_axes = "plot_flip_axes"),
    plot_box = c(box_var = "plot_box_var", box_group1 = "plot_box_group1", box_group2 = "plot_box_group2",
      box_width = "plot_box_width", box_outliers = "plot_box_outliers", box_notch = "plot_box_notch",
      palette = "plot_palette", flip_axes = "plot_flip_axes"),
    plot_hist = c(hist_var = "plot_hist_var", hist_group = "plot_hist_group", hist_bins = "plot_hist_bins",
      hist_line = "plot_hist_line", hist_density = "plot_hist_density", hist_bw_type = "plot_hist_bw_type",
      hist_bw = "plot_hist_bw", palette = "plot_palette", flip_axes = "plot_flip_axes"),
    plot_scatter = c(scat_x = "plot_scat_x", scat_y = "plot_scat_y", scat_group = "plot_scat_group",
      scat_point_size = "plot_scat_point_size", scat_reg_line = "plot_scat_reg_line",
      scat_line_method = "plot_scat_line_method", scat_line_se = "plot_scat_line_se",
      palette = "plot_palette", flip_axes = "plot_flip_axes"),
    plot_line = c(line_mode = "plot_line_mode", line_x = "plot_line_x", line_y = "plot_line_y",
      line_group = "plot_line_group", line_show_line = "plot_line_show_line", line_show_point = "plot_line_show_point",
      line_agg = "plot_line_agg", error_bars = "plot_error_bars", ci_width = "plot_ci_width",
      palette = "plot_palette", flip_axes = "plot_flip_axes"),
    stop("Unknown analysis method"))
}

# Thai names of the settings, for the PDF report and for messages.
project_parameter_labels <- function() c(
  variables = "ตัวแปร", quantitative = "ตัวแปรเชิงปริมาณ", outcomes = "ตัวแปรตาม", mu = "ค่ามาตรฐาน (μ₀)",
  alternative = "สมมติฐานทางเลือก", group = "ตัวแปรกลุ่ม", var_equal = "สมมติความแปรปรวนเท่ากัน",
  first = "ตัวแปรครั้งที่ 1", second = "ตัวแปรครั้งที่ 2", layout = "รูปแบบข้อมูล", statistics = "สถิติ",
  category = "ตัวแปรหมวดหมู่", observed_value = "คอลัมน์ค่าสังเกต", visualizations = "แผนภาพ",
  factor_a = "ปัจจัย A", factor_b = "ปัจจัย B",
  treatment = "ตัวแปรต้น", block = "ตัวแปรบล็อก", posthoc = "วิธีเปรียบเทียบค่าเฉลี่ย",
  require_sig = "แสดงอักษรเฉพาะเมื่อ F มีนัยสำคัญ", posthoc_cld = "ตารางกลุ่มอักษร",
  posthoc_desc = "แสดง N และ S.D. ในตาราง Post Hoc", posthoc_matrix = "ตารางเมทริกซ์เปรียบเทียบรายคู่",
  posthoc_pval = "แสดงค่า p-value ในเมทริกซ์", report_table = "ตารางสถิติเชิงพรรณนา (Mean ± S.D.)",
  panelist = "คอลัมน์ผู้บริโภค", product = "คอลัมน์ผลิตภัณฑ์", overall = "คอลัมน์ความชอบโดยรวม",
  jar = "คอลัมน์ JAR", pct = "เกณฑ์สัดส่วนผู้บริโภค (%)", drop = "เกณฑ์ Mean drop",
  alpha = "ระดับนัยสำคัญ (α)", model = "แบบจำลอง", low = "ป้ายระดับต่ำ", high = "ป้ายระดับสูง",
  pearson = "Pearson's r", spearman = "Spearman's rho", kendall = "Kendall's tau-b",
  sig = "แสดงค่า p-value", flag = "ทำเครื่องหมายนัยสำคัญ", show_n = "แสดงจำนวนข้อมูล (N)",
  ci = "ช่วงความเชื่อมั่น (CI)", ci_width = "ระดับความเชื่อมั่น (%)", hypothesis = "สมมติฐาน",
  plots = "แผนภาพเมทริกซ์สหสัมพันธ์", plot_dens = "เส้นความหนาแน่นแนวทแยง", plot_stats = "แสดงค่าสถิติบนแผนภาพ")

project_describe_parameters <- function(parameters) {
  labels <- project_parameter_labels()
  lines <- character()
  for (name in names(parameters)) {
    value <- parameters[[name]]
    if (is.null(value) || !length(value)) next
    if (name %in% c("low", "high")) {
      value <- value[nzchar(value)]
      if (!length(value)) next
      value <- paste0(names(value), " = ", value)
    }
    label <- if (name %in% names(labels)) labels[[name]] else name
    lines <- c(lines, paste0(label, ": ", paste(as.character(value), collapse = ", ")))
  }
  lines
}

# Flat id -> value list the browser applies to the visible inputs.
project_inputs <- function(method, parameters, plot_size = NULL) {
  ids <- project_input_ids(method)
  inputs <- list()
  for (name in names(ids)) {
    value <- parameters[[name]]
    if (!is.null(value) && length(value)) inputs[[ids[[name]]]] <- unname(value)
  }
  if (identical(method, "penalty")) {
    for (column in parameters$jar) {
      for (kind in c("low", "high")) {
        label <- parameters[[kind]][[column]]
        if (!is.null(label) && !is.na(label) && nzchar(label)) inputs[[penalty_input_id(kind, column)]] <- unname(label)
      }
    }
    if (!is.null(plot_size)) {
      inputs$penalty_plot_width <- plot_size$width
      inputs$penalty_plot_height <- plot_size$height
      inputs$penalty_plot_dpi <- plot_size$dpi
    }
  }
  inputs
}

project_snapshot <- function(method, parameters, caption, digits, plot_size, data = NULL, data_name = NULL) {
  list(
    format = PROJECT_FORMAT, format_version = PROJECT_FORMAT_VERSION,
    app_version = HET_ANALYTICS_VERSION, saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    method = method, method_label = unname(METHOD_LABELS[[method]]),
    parameters = lapply(parameters, function(x) if (is.null(x)) NULL else if (is.list(x)) x else as.list(x)),
    caption = caption %||% "", digits = digits, plot_size = plot_size,
    data_name = data_name,
    columns = if (!is.null(data)) lapply(data, function(x) if (is.numeric(x)) "numeric" else "character") else NULL)
}

project_write <- function(file, snapshot, data = NULL) {
  json <- jsonlite::toJSON(snapshot, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE)
  if (is.null(data)) {
    writeLines(enc2utf8(as.character(json)), file, useBytes = TRUE)
    return(invisible(file))
  }
  directory <- tempfile("wijaikrub-project-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  writeLines(enc2utf8(as.character(json)), file.path(directory, "project.json"), useBytes = TRUE)
  utils::write.csv(data, file.path(directory, "data.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  writeLines(c("WijaiKrub project", "", "project.json: analysis settings",
    "data.csv: the dataset used (contains respondents' data; share with care)"), file.path(directory, "README.txt"))
  zip::zipr(file, list.files(directory, full.names = TRUE), root = directory)
  invisible(file)
}

# Whitelist-based validation: only known keys, simple types, bounded sizes.
project_clean_value <- function(value) {
  if (is.null(value)) return(NULL)
  if (is.list(value)) value <- unlist(value, use.names = TRUE)
  if (is.null(value)) return(NULL)
  if (length(value) > 200L) stop("ไฟล์โครงการไม่ถูกต้อง: ค่าการตั้งค่ามีขนาดผิดปกติ", call. = FALSE)
  if (is.character(value)) value <- substr(value, 1L, 500L)
  if (!is.character(value) && !is.numeric(value) && !is.logical(value)) stop("ไฟล์โครงการไม่ถูกต้อง", call. = FALSE)
  value
}
project_validate <- function(meta) {
  if (!is.list(meta) || !(meta$format %in% PROJECT_LEGACY_FORMATS))
    stop("ไม่ใช่ไฟล์โครงการหรือแม่แบบของ WijaiKrub", call. = FALSE)
  if (!is.numeric(meta$format_version) || meta$format_version > PROJECT_FORMAT_VERSION)
    stop("ไฟล์นี้สร้างจาก WijaiKrub เวอร์ชันที่ใหม่กว่า กรุณาอัปเดตแอปก่อนเปิด", call. = FALSE)
  method <- meta$method
  if (!is.character(method) || length(method) != 1L || !method %in% names(METHOD_LABELS))
    stop("ไฟล์โครงการระบุวิธีวิเคราะห์ที่ไม่รู้จัก", call. = FALSE)
  allowed <- c(names(project_input_ids(method)), if (identical(method, "penalty")) c("low", "high"))
  parameters <- list()
  for (name in intersect(names(meta$parameters), allowed)) {
    cleaned <- project_clean_value(meta$parameters[[name]])
    if (!is.null(cleaned)) parameters[[name]] <- cleaned
  }
  digits <- list()
  for (name in c("mean", "sd", "other", "p", "percent")) {
    value <- meta$digits[[name]]
    if (is.character(value) && length(value) == 1L) digits[[name]] <- value
  }
  size <- list()
  for (name in c("width", "height", "dpi")) {
    value <- suppressWarnings(as.numeric(meta$plot_size[[name]]))
    if (length(value) == 1L && is.finite(value)) size[[name]] <- value
  }
  classes <- vapply(meta$columns %||% list(), function(x) if (identical(x, "numeric")) "numeric" else "character", "")
  list(method = method, parameters = parameters,
    caption = substr(as.character(meta$caption %||% ""), 1L, 300L),
    digits = digits, plot_size = size, columns = classes,
    data_name = substr(as.character(meta$data_name %||% "project-data.csv"), 1L, 200L),
    app_version = as.character(meta$app_version %||% ""))
}

# Returns list(meta, data_path or NULL, directory). A project is a ZIP; a template is plain JSON.
project_read <- function(path) {
  if (!file.exists(path) || file.size(path) > PROJECT_MAX_BYTES)
    stop("ไฟล์โครงการมีขนาดใหญ่เกินไปหรือเปิดไม่ได้", call. = FALSE)
  header <- readBin(path, "raw", 4L)
  if (identical(header[1:2], as.raw(c(0x50, 0x4b)))) {
    entries <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL)
    if (is.null(entries) || !all(c("project.json", "data.csv") %in% entries$Name))
      stop("ไฟล์โครงการไม่สมบูรณ์ (ต้องมี project.json และ data.csv)", call. = FALSE)
    if (sum(entries$Length) > 3 * PROJECT_MAX_BYTES) stop("ไฟล์โครงการมีขนาดใหญ่เกินไป", call. = FALSE)
    directory <- tempfile("wijaikrub-open-")
    dir.create(directory)
    # Extract only the two expected names, flat: never trust paths stored in the archive.
    utils::unzip(path, files = c("project.json", "data.csv"), exdir = directory, junkpaths = TRUE)
    json_path <- file.path(directory, "project.json"); data_path <- file.path(directory, "data.csv")
    if (!file.exists(json_path) || !file.exists(data_path)) stop("ไฟล์โครงการไม่สมบูรณ์", call. = FALSE)
  } else {
    directory <- NULL; json_path <- path; data_path <- NULL
  }
  meta <- tryCatch(jsonlite::fromJSON(json_path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(meta)) stop("อ่านการตั้งค่าในไฟล์โครงการไม่ได้", call. = FALSE)
  list(meta = project_validate(meta), data_path = data_path, directory = directory)
}

# Reads data.csv back with the column types recorded when the project was saved.
project_read_data <- function(path, classes) {
  header <- names(utils::read.csv(path, nrows = 1L, check.names = FALSE, encoding = "UTF-8", fileEncoding = "UTF-8"))
  col_classes <- vapply(header, function(name) if (identical(unname(classes[name]), "numeric")) "numeric" else "character", "")
  data <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = "",
    colClasses = unname(col_classes), encoding = "UTF-8", fileEncoding = "UTF-8")
  names(data) <- header
  data
}

# Columns named by the settings that the loaded data does not have (for templates).
project_missing_columns <- function(method, parameters, data_names) {
  roles <- setdiff(names(project_input_ids(method)),
    c("mu", "alternative", "var_equal", "layout", "statistics", "visualizations", "posthoc", "pct", "drop", "alpha", "model"))
  wanted <- unique(unlist(parameters[intersect(roles, names(parameters))], use.names = FALSE))
  setdiff(wanted[nzchar(wanted)], data_names)
}
