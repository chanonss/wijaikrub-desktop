# Use the same argument list for execution and the exported script.
analysis_parameters <- function(method, input) {
  switch(method,
    frequency = list(variables = input$frequency_vars, quantitative = input$frequency_quantitative),
    one_sample = list(outcomes = input$outcomes, mu = input$mu, alternative = input$alternative),
    independent = list(group = input$group, outcomes = input$outcomes, var_equal = input$var_equal, alternative = input$alternative),
    paired = list(first = input$paired_first, second = input$paired_second, alternative = input$alternative),
    descriptive = list(layout = input$descriptive_layout,
      statistics = unique(c(input$desc_stat_sample, input$desc_stat_center, input$desc_stat_disp, input$desc_stat_dist, input$descriptive_statistics)),
      variables = input$descriptive_variables, category = input$descriptive_category,
      observed_value = input$descriptive_value, visualizations = input$descriptive_visualizations),
    twoway = list(outcomes = input$outcomes, factor_a = input$twoway_a, factor_b = input$twoway_b,
      block = input$twoway_block, posthoc = input$posthoc,
      report_table = isTRUE(input$anova_report_table)),
    penalty = {
      jar <- input$penalty_jar
      labels <- function(kind) vapply(jar, function(column)
        trimws(as.character(input[[penalty_input_id(kind, column)]] %||% "")), character(1))
      list(panelist = input$penalty_panelist, product = input$penalty_product,
        overall = input$penalty_overall, jar = jar, low = labels("low"), high = labels("high"),
        pct = input$penalty_pct, drop = input$penalty_drop, alpha = input$penalty_alpha,
        model = input$penalty_model)
    },
    anova = list(treatment = input$treatment, outcomes = input$outcomes, posthoc = input$posthoc,
      require_sig = isTRUE(input$anova_require_sig),
      posthoc_cld = isTRUE(input$anova_posthoc_cld),
      posthoc_desc = if (is.null(input$anova_posthoc_desc)) TRUE else isTRUE(input$anova_posthoc_desc),
      posthoc_matrix = isTRUE(input$anova_posthoc_matrix),
      posthoc_pval = if (is.null(input$anova_posthoc_pval)) TRUE else isTRUE(input$anova_posthoc_pval),
      report_table = isTRUE(input$anova_report_table)),
    rcbd = list(treatment = input$treatment, block = input$block, outcomes = input$outcomes, posthoc = input$posthoc,
      require_sig = isTRUE(input$anova_require_sig),
      posthoc_cld = isTRUE(input$anova_posthoc_cld),
      posthoc_desc = if (is.null(input$anova_posthoc_desc)) TRUE else isTRUE(input$anova_posthoc_desc),
      posthoc_matrix = isTRUE(input$anova_posthoc_matrix),
      posthoc_pval = if (is.null(input$anova_posthoc_pval)) TRUE else isTRUE(input$anova_posthoc_pval),
      report_table = isTRUE(input$anova_report_table)),
    stop("Unknown analysis method"))
}
require_analysis_variables <- function(method, parameters) {
  required <- switch(method,
    frequency = c(variables = "ตัวแปรที่ต้องการนับ"),
    one_sample = c(outcomes = "ตัวแปรตาม"),
    independent = c(group = "ตัวแปรกลุ่ม", outcomes = "ตัวแปรตาม"),
    paired = c(first = "ตัวแปรครั้งที่ 1", second = "ตัวแปรครั้งที่ 2"),
    descriptive = if (identical(parameters$layout, "long"))
      c(category = "ตัวแปรหมวดหมู่", observed_value = "คอลัมน์ค่าสังเกต") else
      c(variables = "ตัวแปรตัวเลข"),
    twoway = c(outcomes = "ตัวแปรตาม", factor_a = "ปัจจัย A", factor_b = "ปัจจัย B"),
    penalty = c(panelist = "คอลัมน์ผู้บริโภค", product = "คอลัมน์ผลิตภัณฑ์",
      overall = "คอลัมน์ความชอบโดยรวม", jar = "คอลัมน์ JAR"),
    anova = c(treatment = "ตัวแปรต้น", outcomes = "ตัวแปรตาม"),
    rcbd = c(treatment = "ตัวแปรต้น", block = "ตัวแปรบล็อก", outcomes = "ตัวแปรตาม"))
  for (name in names(required)) {
    values <- parameters[[name]]
    if (!length(values) || anyNA(values) || any(!nzchar(values)))
      stop("กรุณาเลือก", unname(required[[name]]), "ก่อนวิเคราะห์", call. = FALSE)
  }
  invisible(TRUE)
}

analysis_function <- function(method) {
  switch(method, frequency = "frequency_analysis", one_sample = "one_sample_analysis",
    independent = "independent_analysis", paired = "paired_analysis", descriptive = "descriptive_analysis",
    anova = "anova_analysis", rcbd = "rcbd_analysis", penalty = "penalty_analysis", twoway = "twoway_analysis",
    stop("Unknown analysis method"))
}
# dput uses full precision and escapes names/text as R literals, never as code.
r_literal <- function(value) {
  paste(capture.output(dput(value,
    control = c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17"))), collapse = "\n")
}
recipe_columns <- function(method, parameters) {
  switch(method,
    frequency = parameters$variables,
    one_sample = parameters$outcomes,
    independent = unique(c(parameters$group, parameters$outcomes)),
    paired = unique(c(parameters$first, parameters$second)),
    twoway = unique(c(parameters$factor_a, parameters$factor_b, parameters$block, parameters$outcomes)),
    penalty = unique(c(parameters$panelist, parameters$product, parameters$overall, parameters$jar)),
    anova = unique(c(parameters$treatment, parameters$outcomes)),
    rcbd = unique(c(parameters$treatment, parameters$block, parameters$outcomes)),
    descriptive = if (parameters$layout == "wide") parameters$variables else
      unique(c(parameters$category, parameters$observed_value)))
}
# The penalty script embeds the very functions WijaiKrub runs, so the numbers cannot drift apart.
penalty_recipe_functions <- function() {
  unlist(lapply(c("penalty_compute", "plot_penalty_drop", "plot_penalty_stacked"), function(name)
    c(paste0(name, " <- ", paste(deparse(get(name, mode = "function")), collapse = "\n")), "")))
}
twoway_recipe_functions <- function() {
  unlist(lapply(c("twoway_compute", "plot_twoway_interaction"), function(name)
    c(paste0(name, " <- ", paste(deparse(get(name, mode = "function")), collapse = "\n")), "")))
}
analysis_recipe <- function(method, parameters, caption, data) {
  columns <- recipe_columns(method, parameters)
  packages <- switch(method, frequency = "epiDisplay", anova = "agricolae", rcbd = "agricolae",
    twoway = "agricolae", character())
  factor_columns <- switch(method, independent = parameters$group, anova = parameters$treatment,
    rcbd = c(parameters$treatment, parameters$block),
    twoway = c(parameters$factor_a, parameters$factor_b, parameters$block), character())
  levels <- lapply(data[factor_columns], function(x) base::levels(as.factor(x)))
  template <- function(name) readLines(file.path("R", "recipes", paste0(name, ".R")), encoding = "UTF-8", warn = FALSE)
  code <- c(
    "# WijaiKrub: standalone R analysis; paste the entire script into RStudio.",
    "# Contains the analyzed data. Review it before sharing.",
    paste0("# Generated by WijaiKrub ", HET_ANALYTICS_VERSION, "; ", R.version.string),
    if (length(packages)) paste0("# Package version used: ", packages, " ", utils::packageVersion(packages)),
    if (length(packages)) paste0("# Install once if needed: install.packages(", r_literal(packages), ")"),
    "", "# 1. Data as R vectors (full precision, original types and missing values).",
    paste0("data <- data.frame(row.names = seq_len(", nrow(data), "))"),
    vapply(columns, function(column) paste0("data[[", r_literal(column), "]] <- ", r_literal(data[[column]])), ""),
    "", "# 2. Exact settings from the last successful analysis.",
    paste0("caption <- ", r_literal(caption)), paste0("settings <- ", r_literal(parameters)),
    "alpha <- 0.05",
    if (length(factor_columns)) c(
      "# Preserve factor order across machines/locales, including one-sided tests.",
      paste0("factor_levels <- ", r_literal(levels)),
      "analysis_factor <- function(x, column) {",
      "  if (is.factor(x)) return(x)",
      "  factor(x, levels = factor_levels[[column]][factor_levels[[column]] %in% x])",
      "}",
      paste0("options(contrasts = ", r_literal(getOption("contrasts")), ")")),
    "", "# 3. Statistical analysis using standard R/package functions.",
    template("summary"),
    if (method == "penalty") penalty_recipe_functions(),
    if (method == "twoway") twoway_recipe_functions(),
    template(if (method == "rcbd") "anova" else method),
    "", "# 4. Full-precision numerical results and descriptive summaries.",
    "result <- list(analyses = analyses, summaries = summaries, usage = usage)",
    "for (label in names(analyses)) {",
    '  cat("\n---", label, "---\n")',
    "  print(usage[[label]])",
    "  if (!is.null(summaries[[label]])) print(summaries[[label]], row.names = FALSE)",
    "  print(analyses[[label]])",
    "}",
    "# The ZIP also contains WijaiKrub-report.csv: the formatted table from the app.",
    "sessionInfo()")
  paste(code, collapse = "\n")
}
write_analysis_bundle <- function(result, destination) {
  directory <- tempfile("wijaikrub-export-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  writeLines(enc2utf8(result$code), file.path(directory, "WijaiKrub-analysis.R"), useBytes = TRUE)
  utils::write.csv(result$table, file.path(directory, "WijaiKrub-report.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  writeLines(c("WijaiKrub analysis snapshot", "",
    "WijaiKrub-analysis.R is standalone: it embeds the analyzed columns as R vectors.",
    "Open it in RStudio or run it with Rscript. No RDS or WijaiKrub helper file is required.",
    "Install the package listed at the top of the script if needed.",
    "The script computes full-precision statistics; WijaiKrub-report.csv contains the app's formatted table.",
    "The script contains your analyzed data. Share it only with intended recipients.",
    "No account information is included.",
    paste0("Build: ", HET_ANALYTICS_VERSION)), file.path(directory, "README.txt"))
  zip::zipr(destination, list.files(directory, full.names = TRUE), root = directory)
}
