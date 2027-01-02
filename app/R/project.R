# Project files (.wijai) and settings templates, saved to and opened from the user's own computer.
#
# A project is a ZIP holding project.json + data.csv (plain text only: no R serialization is ever
# read back, so opening a file cannot run code). A template is a JSON file with the same settings
# and no data. Opening re-runs the analysis, so results always match the settings.

PROJECT_FORMAT <- "wijaikrub-project"
PROJECT_LEGACY_FORMATS <- c("wijaikrub-project", "hetsap-project")
# Version 2 adds the settings of the variables and projects without a method. Files that need neither are
# still written as version 1, which earlier versions of the app can open.
PROJECT_FORMAT_VERSION <- 2L
PROJECT_MAX_BYTES <- 60 * 1024^2

# Input ids of each method, in the same order as analysis_parameters(). Used to restore settings.
project_input_ids <- function(method) {
  switch(method,
    frequency = c(variables = "frequency_vars", quantitative = "frequency_quantitative"),
    one_sample = c(outcomes = "outcomes", mu = "mu", alternative = "alternative",
      cohen_d = "es_d", d_label = "es_d_label", shapiro = "as_shapiro", qq_plot = "as_qq"),
    independent = c(group = "group", outcomes = "outcomes", student = "tt_student", welch = "tt_welch", mann_whitney = "tt_mann_whitney",
      bayes = "tt_bayes", prior = "tt_prior", alternative = "alternative", missing = "tt_missing", mean_diff = "tt_diff", diff_ci = "tt_diff_ci",
      diff_level = "tt_diff_level", cohen_d = "es_d", es_ci = "tt_es_ci", es_level = "tt_es_level", d_label = "es_d_label",
      descriptives = "tt_descriptives", mean_plot = "tt_mean_plot", shapiro = "as_shapiro", levene = "as_levene", qq_plot = "as_qq"),
    paired = c(first = "paired_first", second = "paired_second", alternative = "alternative",
      cohen_d = "es_d", d_label = "es_d_label", shapiro = "as_shapiro", qq_plot = "as_qq"),
    descriptive = c(layout = "descriptive_layout", statistics = "descriptive_statistics",
      variables = "descriptive_variables", category = "descriptive_category",
      observed_value = "descriptive_value", visualizations = "descriptive_visualizations"),
    anova = c(treatment = "treatment", outcomes = "outcomes", posthoc = "posthoc",
      require_sig = "anova_require_sig", posthoc_cld = "anova_posthoc_cld",
      posthoc_desc = "anova_posthoc_desc", posthoc_matrix = "anova_posthoc_matrix",
      posthoc_pval = "anova_posthoc_pval", report_table = "anova_report_table",
      eta = "es_eta", partial_eta = "es_partial_eta", omega = "es_omega",
      shapiro = "as_shapiro", levene = "as_levene", qq_plot = "as_qq"),
    rcbd = c(treatment = "treatment", block = "block", outcomes = "outcomes", posthoc = "posthoc",
      require_sig = "anova_require_sig", posthoc_cld = "anova_posthoc_cld",
      posthoc_desc = "anova_posthoc_desc", posthoc_matrix = "anova_posthoc_matrix",
      posthoc_pval = "anova_posthoc_pval", report_table = "anova_report_table",
      eta = "es_eta", partial_eta = "es_partial_eta", omega = "es_omega",
      shapiro = "as_shapiro", qq_plot = "as_qq"),
    twoway = c(outcomes = "outcomes", factor_a = "twoway_a", factor_b = "twoway_b", block = "twoway_block",
      posthoc = "posthoc", report_table = "anova_report_table",
      eta = "es_eta", partial_eta = "es_partial_eta", omega = "es_omega"),
    factorial = c(outcomes = "outcomes", factors = "factorial_factors", interactions = "factorial_interactions",
      block = "factorial_block", posthoc = "posthoc", require_sig = "anova_require_sig",
      posthoc_cld = "anova_posthoc_cld", posthoc_desc = "anova_posthoc_desc",
      posthoc_matrix = "anova_posthoc_matrix", report_table = "anova_report_table",
      simple = "factorial_simple", simple_sig = "factorial_simple_sig",
      eta = "es_eta", partial_eta = "es_partial_eta", omega = "es_omega"),
    penalty = c(panelist = "penalty_panelist", product = "penalty_product", overall = "penalty_overall",
      jar = "penalty_jar", pct = "penalty_pct", drop = "penalty_drop", alpha = "penalty_alpha",
      model = "penalty_model", scale = "penalty_scale", basis = "penalty_basis",
      direction = "penalty_direction", between = "penalty_between", pairwise = "penalty_pairwise"),
    correlation = c(variables = "corr_variables", pearson = "corr_pearson", spearman = "corr_spearman",
      kendall = "corr_kendall", sig = "corr_sig", flag = "corr_flag", show_n = "corr_n",
      ci = "corr_ci", ci_width = "corr_ci_width", hypothesis = "corr_hypothesis",
      plots = "corr_plots", plot_dens = "corr_plot_dens", plot_stats = "corr_plot_stats"),
    reliability = c(variables = "rel_items", reverse = "rel_reverse", scale_min = "rel_min", scale_max = "rel_max",
      scale_alpha = "rel_alpha", scale_omega = "rel_omega", scale_mean = "rel_mean", scale_sd = "rel_sd",
      item_alpha = "rel_item_alpha", item_omega = "rel_item_omega", item_mean = "rel_item_mean",
      item_sd = "rel_item_sd", item_rest = "rel_item_rest", heatmap = "rel_heatmap"),
    pca = c(variables = "pca_variables", rotation = "pca_rotation", number = "pca_number", min_eigen = "pca_min_eigen",
      components = "pca_components", hide = "pca_hide", sort = "pca_sort", kmo = "pca_kmo", bartlett = "pca_bartlett",
      summary = "pca_summary", correlations = "pca_correlations", eigenvalues = "pca_eigenvalues", scree = "pca_scree",
      biplot = "pca_biplot", biplot_label = "pca_biplot_label"),
    crosstab = c(row = "crosstab_row", column = "crosstab_column", chisq = "crosstab_chisq", corrected = "crosstab_corrected",
      fisher = "crosstab_fisher", association = "crosstab_association", observed = "crosstab_observed",
      expected = "crosstab_expected", percent_row = "crosstab_percent_row", percent_column = "crosstab_percent_column",
      percent_total = "crosstab_percent_total", bar = "crosstab_bar"),
    mann_whitney = c(outcomes = "outcomes", group = "group", median = "np_median", mean_rank = "np_mean_rank", effect = "np_effect", boxplot = "np_boxplot"),
    wilcoxon = c(first = "paired_first", second = "paired_second", median = "np_median", mean_rank = "np_mean_rank", effect = "np_effect", boxplot = "np_boxplot"),
    kruskal = c(outcomes = "outcomes", group = "group", posthoc = "kruskal_posthoc", pairs = "np_pairs", letters = "np_letters",
      median = "np_median", mean_rank = "np_mean_rank", effect = "np_effect", boxplot = "np_boxplot"),
    friedman = c(variables = "friedman_variables", posthoc = "friedman_posthoc", pairs = "np_pairs", letters = "np_letters",
      median = "np_median", mean_rank = "np_mean_rank", effect = "np_effect", boxplot = "np_boxplot"),
    regression = c(outcome = "regression_outcome", covariates = "regression_covariates", factors = "regression_factors",
      fit = "regression_fit", f_test = "regression_f_test", beta = "regression_beta", ci = "regression_ci",
      equation = "regression_equation", vif = "regression_vif", shapiro = "regression_shapiro", durbin = "regression_durbin",
      residual_plot = "regression_residual_plot", qq_plot = "regression_qq_plot"),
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
  alternative = "สมมติฐานทางเลือก", group = "ตัวแปรกลุ่ม", student = "Student's t-test", welch = "Welch's t-test", mann_whitney = "Mann-Whitney U",
  bayes = "Bayes factor", prior = "Prior ของ Bayes factor", missing = "ค่าที่ขาดหาย", mean_diff = "ผลต่างค่าเฉลี่ย",
  diff_ci = "ช่วงความเชื่อมั่นของผลต่าง", diff_level = "ระดับความเชื่อมั่นของผลต่าง (%)", es_ci = "ช่วงความเชื่อมั่นของขนาดอิทธิพล",
  es_level = "ระดับความเชื่อมั่นของขนาดอิทธิพล (%)", descriptives = "สถิติเชิงพรรณนา", mean_plot = "กราฟค่าเฉลี่ย",
  first = "ตัวแปรครั้งที่ 1", second = "ตัวแปรครั้งที่ 2", layout = "รูปแบบข้อมูล", statistics = "สถิติ",
  category = "ตัวแปรหมวดหมู่", observed_value = "คอลัมน์ค่าสังเกต", visualizations = "แผนภาพ",
  simple = "ทดสอบ simple effect", simple_sig = "Simple effect เฉพาะปฏิสัมพันธ์ที่มีนัยสำคัญ", factors = "ปัจจัย", interactions = "ปฏิสัมพันธ์ในแบบจำลอง", factor_a = "ปัจจัย A", factor_b = "ปัจจัย B",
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
  plots = "แผนภาพเมทริกซ์สหสัมพันธ์", plot_dens = "เส้นความหนาแน่นแนวทแยง", plot_stats = "แสดงค่าสถิติบนแผนภาพ",
  reverse = "ข้อที่กลับคะแนน", scale_min = "คะแนนต่ำสุดของแบบวัด", scale_max = "คะแนนสูงสุดของแบบวัด",
  scale_alpha = "Cronbach's α", scale_omega = "McDonald's ω", scale_mean = "ค่าเฉลี่ยทั้งฉบับ", scale_sd = "S.D. ทั้งฉบับ",
  item_alpha = "α เมื่อตัดข้อ", item_omega = "ω เมื่อตัดข้อ", item_mean = "ค่าเฉลี่ยรายข้อ", item_sd = "S.D. รายข้อ",
  item_rest = "สหสัมพันธ์รายข้อกับข้ออื่นรวม", heatmap = "แผนภาพสหสัมพันธ์ระหว่างข้อ",
  rotation = "การหมุนแกน", number = "วิธีกำหนดจำนวนองค์ประกอบ", min_eigen = "เกณฑ์ eigenvalue", components = "จำนวนองค์ประกอบที่กำหนด",
  hide = "ซ่อนน้ำหนักที่ต่ำกว่า", sort = "เรียงน้ำหนักตามขนาด", kmo = "ค่า KMO", bartlett = "Bartlett's test",
  summary = "สรุปองค์ประกอบ", correlations = "สหสัมพันธ์ระหว่างองค์ประกอบ", eigenvalues = "Eigenvalue เริ่มต้น",
  scree = "Scree plot", biplot = "Biplot", biplot_label = "ป้ายชื่อใน biplot",
  cohen_d = "Cohen's d", d_label = "แสดงความหมายของ Cohen's d", eta = "Eta squared (η²)", partial_eta = "Partial eta squared (η²p)",
  omega = "Omega squared (ω²)", row = "ตัวแปรแถว", column = "ตัวแปรคอลัมน์", chisq = "Pearson χ²",
  corrected = "χ² ปรับค่าความต่อเนื่อง", fisher = "Fisher's exact test", association = "Phi และ Cramér's V",
  observed = "จำนวนที่นับได้", expected = "จำนวนที่คาดหวัง", percent_row = "ร้อยละตามแถว", percent_column = "ร้อยละตามคอลัมน์",
  percent_total = "ร้อยละของทั้งหมด", bar = "แผนภูมิแท่ง", median = "มัธยฐานและ IQR", mean_rank = "อันดับเฉลี่ย",
  effect = "ขนาดอิทธิพล", boxplot = "แผนภาพกล่อง", pairs = "ตารางเปรียบเทียบรายคู่", letters = "ตารางกลุ่มอักษร",
  outcome = "ตัวแปรตาม", covariates = "ตัวแปรต้นที่เป็นตัวเลข", fit = "R, R² และ R² ปรับแล้ว", f_test = "ผลทดสอบ F ของแบบจำลอง",
  beta = "สัมประสิทธิ์มาตรฐาน (β)", equation = "สมการถดถอย", vif = "VIF", shapiro = "Shapiro-Wilk", levene = "Levene",
  scale = "สเกล JAR (ระดับ)", basis = "คำนวณ Mean drop จาก", direction = "เทียบน้อยไปกับมากไป (Sign test)",
  between = "เทียบสัดส่วนพอดีระหว่างผลิตภัณฑ์ (Cochran's Q)", pairwise = "เทียบรายคู่ (McNemar)",
  durbin = "Durbin-Watson", residual_plot = "Residual plot", qq_plot = "Q-Q plot")

project_describe_parameters <- function(parameters) {
  labels <- project_parameter_labels()
  lines <- character()
  # A setting whose own box is not ticked had no effect, so it is not listed.
  parent <- c(bayes = "student", prior = "bayes", diff_ci = "mean_diff", diff_level = "diff_ci", es_ci = "cohen_d", es_level = "es_ci")
  used <- function(name) is.na(parent[name]) || (isTRUE(as.logical(parameters[[parent[[name]]]])) && used(parent[[name]]))
  for (name in names(parameters)) {
    value <- parameters[[name]]
    if (is.null(value) || !length(value) || !used(name)) next
    if (name %in% c("low", "high")) {
      value <- value[nzchar(value)]
      if (!length(value)) next
      value <- paste0(names(value), " = ", value)
    }
    if (name == "basis") value <- if (identical(value, "product")) "แยกแต่ละผลิตภัณฑ์" else "ทุกผลิตภัณฑ์รวมกัน"
    if (name == "missing") value <- if (identical(value, "listwise")) "ตัดทั้งแถว (Listwise)" else "ตัดเฉพาะการวิเคราะห์ที่ขาดข้อมูล"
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
  # Files saved before 0.1.2 have no assumption checks: none were made.
  checks <- intersect(ids, c("as_shapiro", "as_levene", "as_qq"))
  for (id in setdiff(checks, names(inputs))) inputs[[id]] <- FALSE
  if (identical(method, "independent")) {
    # Files saved before these options ran one test: Student's when equal variances were assumed, otherwise Welch's.
    pooled <- identical(as.character(unlist(parameters$var_equal)), "TRUE")
    older <- list(tt_student = pooled, tt_welch = !pooled, tt_mann_whitney = FALSE, tt_bayes = FALSE, tt_prior = 0.707, tt_missing = "analysis",
      tt_diff = FALSE, tt_diff_ci = FALSE, tt_diff_level = 95, tt_es_ci = FALSE, tt_es_level = 95, tt_descriptives = FALSE, tt_mean_plot = FALSE)
    inputs <- c(inputs, older[setdiff(names(older), names(inputs))])
  }
  if (identical(method, "descriptive")) {
    # The statistics are four groups of boxes on the page; "" unticks a whole group.
    chosen <- unlist(parameters$statistics)
    inputs$descriptive_statistics <- NULL
    groups <- list(desc_stat_sample = c("n", "frequency"), desc_stat_center = c("mean", "median"),
      desc_stat_disp = c("sd", "iqr", "min", "max"), desc_stat_dist = c("skewness", "kurtosis", "shapiro"))
    for (id in names(groups)) inputs[[id]] <- if (any(groups[[id]] %in% chosen)) intersect(groups[[id]], chosen) else ""
    if (!length(parameters$visualizations)) inputs$descriptive_visualizations <- ""
  }
  if (identical(method, "penalty")) {
    # Files saved before 0.1.2 have none of these: they used 3 points, pooled products and no extra tests.
    older <- list(penalty_scale = "3", penalty_basis = "pooled", penalty_direction = FALSE, penalty_between = FALSE,
      penalty_pairwise = TRUE)
    inputs <- c(inputs, older[setdiff(names(older), names(inputs))])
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

project_snapshot <- function(method, parameters, caption, digits, plot_size, data = NULL, data_name = NULL, prep = NULL) {
  has_prep <- !is.null(prep) && !identical(prep, empty_data_prep())
  snapshot <- list(
    format = PROJECT_FORMAT, format_version = if (has_prep || !nzchar(method)) PROJECT_FORMAT_VERSION else 1L,
    app_version = HET_ANALYTICS_VERSION, saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    method = method, method_label = if (nzchar(method)) unname(METHOD_LABELS[[method]]) else "",
    parameters = lapply(parameters, function(x) if (is.null(x)) NULL else if (is.list(x)) x else as.list(x)),
    caption = caption %||% "", digits = digits, plot_size = plot_size,
    data_name = data_name,
    columns = if (!is.null(data)) lapply(data, function(x) if (is.numeric(x)) "numeric" else "character") else NULL)
  if (has_prep) snapshot$variables <- project_pack_prep(prep)
  snapshot
}

# The data as imported plus the settings, so that everything can still be changed after reopening.
# Columns the user deleted are left out of the file, unless a formula or filter still needs them.
project_data_to_save <- function(raw, prep) {
  if (!length(prep$deleted)) return(list(data = raw, prep = prep))
  bundle <- apply_data_prep(raw, utils::modifyList(prep, list(deleted = NULL)))
  needed <- prep_references(prep)
  for (name in prep$deleted) {
    meta <- bundle$meta[[name]]
    if (is.null(meta) || !identical(meta$origin, "data")) next
    if (any(c(name, names(bundle$aliases)[bundle$aliases == name]) %in% needed)) next
    raw[[meta$orig_name]] <- NULL
    prep$setup[[meta$orig_name]] <- NULL
    prep$deleted <- setdiff(prep$deleted, name)
  }
  list(data = raw, prep = prep)
}

PROJECT_SETUP_FIELDS <- c("rename", "measure", "dtype", "missing", "description", "labels", "level_order")
project_pack_prep <- function(prep) {
  setup <- lapply(names(prep$setup), function(name) {
    cfg <- prep$setup[[name]]
    c(list(column = name), cfg[intersect(PROJECT_SETUP_FIELDS, names(cfg))], list(aliases = as.list(cfg$aliases)))
  })
  derived <- function(items) unname(lapply(items, function(item) { item$aliases <- as.list(item$aliases); item }))
  list(setup = setup, computed = derived(prep$computed), transforms = derived(prep$transforms),
    filters = unname(prep$filters), deleted = as.list(prep$deleted))
}
# Only known fields, as text. Formulas are checked against the allowed functions (see formula_expression).
project_clean_prep <- function(variables, columns) {
  prep <- empty_data_prep()
  if (is.null(variables)) return(prep)
  broken <- function() stop("ไฟล์โครงการไม่ถูกต้อง: อ่านการตั้งค่าตัวแปรไม่ได้", call. = FALSE)
  if (!is.list(variables)) broken()
  text <- function(value) {
    if (is.null(value)) return("")
    if (!is.character(value) || length(value) != 1L || is.na(value) || nchar(value) > 200000L) broken()
    value
  }
  texts <- function(values) vapply(as.list(values), text, "", USE.NAMES = FALSE)
  items <- function(values) { if (!is.null(values) && (!is.list(values) || length(values) > 5000L || !all(vapply(values, is.list, NA)))) broken(); values }
  choice <- function(value, allowed) { value <- text(value); if (!value %in% c("", allowed)) broken(); value }
  settings <- function(x) list(measure = choice(x$measure, c("nominal", "ordinal", "continuous", "id")),
    dtype = { dtype <- choice(x$dtype, c("auto", "numeric", "text")); if (nzchar(dtype)) dtype else "auto" },
    missing = text(x$missing), labels = text(x$labels), level_order = text(x$level_order))
  for (x in items(variables$setup)) {
    column <- text(x$column)
    if (!column %in% columns) broken()
    prep$setup[[column]] <- c(list(rename = text(x$rename), description = text(x$description)), settings(x), list(aliases = texts(x$aliases)))
  }
  derived <- function(x) c(list(name = { name <- text(x$name); if (!nzchar(name)) broken(); name }, description = text(x$description)),
    if (length(x$aliases)) list(aliases = texts(x$aliases)), if (!is.null(x$setup)) list(setup = settings(x$setup)))
  for (x in items(variables$computed)) {
    formula_expression(text(x$formula))
    prep$computed[[length(prep$computed) + 1L]] <- c(derived(x), list(formula = text(x$formula)))
  }
  for (x in items(variables$transforms)) prep$transforms[[length(prep$transforms) + 1L]] <- c(derived(x), list(source = text(x$source),
    mode = choice(x$mode, c("reverse_5", "reverse_7", "reverse_4", "bin", "recode")), spec = text(x$spec)))
  for (x in items(variables$filters)) {
    formula_expression(text(x$expr))
    prep$filters[[length(prep$filters) + 1L]] <- list(expr = text(x$expr), active = isTRUE(x$active))
  }
  prep$deleted <- texts(variables$deleted)
  prep
}

# TRUE when reopening the data as .csv would not give back the variables as they are set now.
csv_loses_settings <- function(bundle) any(vapply(names(bundle$full_data), function(name) {
  values <- bundle$full_data[[name]]
  text <- as.character(values[!is.na(values)])
  numbers <- length(text) > 0L && !anyNA(suppressWarnings(as.numeric(text)))
  (is.factor(values) && !identical(levels(values), sort(unique(text)))) || !identical(bundle$meta[[name]]$measure, if (numbers) "continuous" else "nominal")
}, logical(1)))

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
  write_csv_utf8(data, file.path(directory, "data.csv"), row.names = FALSE, na = "")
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
  if (!is.character(method) || length(method) != 1L || !(method %in% names(METHOD_LABELS) ||
      (identical(method, "") && meta$format_version >= 2L && length(meta$columns))))
    stop("ไฟล์โครงการระบุวิธีวิเคราะห์ที่ไม่รู้จัก", call. = FALSE)
  allowed <- if (nzchar(method)) c(names(project_input_ids(method)), if (identical(method, "penalty")) c("low", "high"),
    if (identical(method, "independent")) "var_equal")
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
  list(method = method, parameters = parameters, prep = project_clean_prep(meta$variables, names(classes)),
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
  header <- names(read_csv_utf8(path, nrows = 1L, check.names = FALSE))
  col_classes <- vapply(header, function(name) if (identical(unname(classes[name]), "numeric")) "numeric" else "character", "")
  data <- read_csv_utf8(path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = "",
    colClasses = unname(col_classes))
  names(data) <- header
  data
}

# Columns named by the settings that the loaded data does not have (for templates).
project_missing_columns <- function(method, parameters, data_names) {
  wanted <- as.character(unlist(recipe_columns(method, parameters), use.names = FALSE))
  setdiff(wanted[nzchar(wanted)], data_names)
}
