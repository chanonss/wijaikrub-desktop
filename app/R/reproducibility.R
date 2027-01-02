# Use the same argument list for execution and the exported script.
analysis_parameters <- function(method, input) {
  option <- function(value, default) if (is.null(value)) default else isTRUE(value)
  switch(method,
    frequency = list(variables = input$frequency_vars, quantitative = input$frequency_quantitative),
    one_sample = list(outcomes = input$outcomes, mu = input$mu, alternative = input$alternative,
      cohen_d = isTRUE(input$es_d), d_label = option(input$es_d_label, TRUE),
      shapiro = isTRUE(input$as_shapiro), qq_plot = isTRUE(input$as_qq)),
    independent = {
      # An empty or impossible number falls back to the default, which the report shows.
      number <- function(value, default, low, high) if (length(value) == 1L && is.numeric(value) && is.finite(value) && value >= low && value <= high) value else default
      list(group = input$group, outcomes = input$outcomes, student = isTRUE(input$tt_student), welch = option(input$tt_welch, TRUE),
        mann_whitney = isTRUE(input$tt_mann_whitney), bayes = isTRUE(input$tt_bayes), prior = number(input$tt_prior, 0.707, 0.1, 2),
        alternative = input$alternative, missing = input$tt_missing %||% "analysis",
        mean_diff = isTRUE(input$tt_diff), diff_ci = isTRUE(input$tt_diff_ci), diff_level = number(input$tt_diff_level, 95, 50, 99.9),
        cohen_d = isTRUE(input$es_d), es_ci = isTRUE(input$tt_es_ci), es_level = number(input$tt_es_level, 95, 50, 99.9),
        d_label = option(input$es_d_label, TRUE), descriptives = isTRUE(input$tt_descriptives), mean_plot = isTRUE(input$tt_mean_plot),
        shapiro = isTRUE(input$as_shapiro), levene = isTRUE(input$as_levene), qq_plot = isTRUE(input$as_qq))
    },
    paired = list(first = input$paired_first, second = input$paired_second, alternative = input$alternative,
      cohen_d = isTRUE(input$es_d), d_label = option(input$es_d_label, TRUE),
      shapiro = isTRUE(input$as_shapiro), qq_plot = isTRUE(input$as_qq)),
    descriptive = list(layout = input$descriptive_layout,
      statistics = unique(c(input$desc_stat_sample, input$desc_stat_center, input$desc_stat_disp, input$desc_stat_dist, input$descriptive_statistics)),
      variables = input$descriptive_variables, category = input$descriptive_category,
      observed_value = input$descriptive_value, visualizations = input$descriptive_visualizations),
    twoway = list(outcomes = input$outcomes, factor_a = input$twoway_a, factor_b = input$twoway_b,
      block = input$twoway_block, posthoc = input$posthoc,
      report_table = isTRUE(input$anova_report_table),
      eta = isTRUE(input$es_eta), partial_eta = isTRUE(input$es_partial_eta), omega = isTRUE(input$es_omega)),
    factorial = {
      factors <- as.character(input$factorial_factors)
      possible <- vapply(if (length(factors) <= FACTORIAL_MAX_FACTORS) factorial_terms(factors), factorial_label, "")
      chosen <- intersect(possible, input$factorial_interactions)
      list(outcomes = input$outcomes, factors = input$factorial_factors,
        # "none" is written out so that a saved project can tell it from "not chosen yet".
        interactions = if (length(chosen)) chosen else "none",
        block = input$factorial_block, posthoc = input$posthoc,
        require_sig = if (is.null(input$anova_require_sig)) TRUE else isTRUE(input$anova_require_sig),
        posthoc_cld = isTRUE(input$anova_posthoc_cld),
        posthoc_desc = if (is.null(input$anova_posthoc_desc)) TRUE else isTRUE(input$anova_posthoc_desc),
        posthoc_matrix = isTRUE(input$anova_posthoc_matrix), report_table = isTRUE(input$anova_report_table),
        simple = isTRUE(input$factorial_simple),
        simple_sig = if (is.null(input$factorial_simple_sig)) TRUE else isTRUE(input$factorial_simple_sig),
        eta = isTRUE(input$es_eta), partial_eta = isTRUE(input$es_partial_eta), omega = isTRUE(input$es_omega))
    },
    penalty = {
      jar <- input$penalty_jar
      labels <- function(kind) vapply(jar, function(column)
        trimws(as.character(input[[penalty_input_id(kind, column)]] %||% "")), character(1))
      list(panelist = input$penalty_panelist, product = input$penalty_product,
        overall = input$penalty_overall, jar = jar, low = labels("low"), high = labels("high"),
        pct = input$penalty_pct, drop = input$penalty_drop, alpha = input$penalty_alpha,
        model = input$penalty_model, scale = input$penalty_scale %||% "3",
        basis = if (identical(input$penalty_model, "2")) "pooled" else input$penalty_basis %||% "pooled",
        direction = isTRUE(input$penalty_direction), between = isTRUE(input$penalty_between),
        pairwise = if (is.null(input$penalty_pairwise)) TRUE else isTRUE(input$penalty_pairwise))
    },
    anova = list(treatment = input$treatment, outcomes = input$outcomes, posthoc = input$posthoc,
      require_sig = isTRUE(input$anova_require_sig),
      posthoc_cld = isTRUE(input$anova_posthoc_cld),
      posthoc_desc = if (is.null(input$anova_posthoc_desc)) TRUE else isTRUE(input$anova_posthoc_desc),
      posthoc_matrix = isTRUE(input$anova_posthoc_matrix),
      posthoc_pval = if (is.null(input$anova_posthoc_pval)) TRUE else isTRUE(input$anova_posthoc_pval),
      report_table = isTRUE(input$anova_report_table),
      eta = isTRUE(input$es_eta), partial_eta = isTRUE(input$es_partial_eta), omega = isTRUE(input$es_omega),
      shapiro = isTRUE(input$as_shapiro), levene = isTRUE(input$as_levene), qq_plot = isTRUE(input$as_qq)),
    rcbd = list(treatment = input$treatment, block = input$block, outcomes = input$outcomes, posthoc = input$posthoc,
      require_sig = isTRUE(input$anova_require_sig),
      posthoc_cld = isTRUE(input$anova_posthoc_cld),
      posthoc_desc = if (is.null(input$anova_posthoc_desc)) TRUE else isTRUE(input$anova_posthoc_desc),
      posthoc_matrix = isTRUE(input$anova_posthoc_matrix),
      posthoc_pval = if (is.null(input$anova_posthoc_pval)) TRUE else isTRUE(input$anova_posthoc_pval),
      report_table = isTRUE(input$anova_report_table),
      eta = isTRUE(input$es_eta), partial_eta = isTRUE(input$es_partial_eta), omega = isTRUE(input$es_omega),
      shapiro = isTRUE(input$as_shapiro), qq_plot = isTRUE(input$as_qq)),
    correlation = list(
      variables = input$corr_variables,
      pearson = if (is.null(input$corr_pearson)) TRUE else isTRUE(input$corr_pearson),
      spearman = isTRUE(input$corr_spearman),
      kendall = isTRUE(input$corr_kendall),
      sig = if (is.null(input$corr_sig)) TRUE else isTRUE(input$corr_sig),
      flag = isTRUE(input$corr_flag),
      show_n = isTRUE(input$corr_n),
      ci = isTRUE(input$corr_ci),
      ci_width = if (is.null(input$corr_ci_width) || is.na(input$corr_ci_width)) 95 else input$corr_ci_width,
      hypothesis = input$corr_hypothesis %||% "corr",
      plots = isTRUE(input$corr_plots),
      plot_dens = isTRUE(input$corr_plot_dens),
      plot_stats = isTRUE(input$corr_plot_stats)
    ),
    reliability = {
      limit <- function(value) if (length(value) == 1L && is.numeric(value) && is.finite(value)) value
      list(variables = input$rel_items, reverse = intersect(input$rel_items, input$rel_reverse),
        scale_min = limit(input$rel_min), scale_max = limit(input$rel_max),
        scale_alpha = if (is.null(input$rel_alpha)) TRUE else isTRUE(input$rel_alpha),
        scale_omega = isTRUE(input$rel_omega), scale_mean = isTRUE(input$rel_mean), scale_sd = isTRUE(input$rel_sd),
        item_alpha = isTRUE(input$rel_item_alpha), item_omega = isTRUE(input$rel_item_omega),
        item_mean = isTRUE(input$rel_item_mean), item_sd = isTRUE(input$rel_item_sd),
        item_rest = isTRUE(input$rel_item_rest), heatmap = isTRUE(input$rel_heatmap))
    },
    pca = {
      number <- function(value, default) if (length(value) == 1L && is.numeric(value) && is.finite(value)) value else default
      chosen <- function(value, default) if (is.null(value)) default else isTRUE(value)
      list(variables = input$pca_variables, rotation = input$pca_rotation %||% "varimax", number = input$pca_number %||% "parallel",
        min_eigen = if (identical(input$pca_number, "eigen")) number(input$pca_min_eigen, 1),
        components = if (identical(input$pca_number, "fixed")) number(input$pca_components, 1), hide = number(input$pca_hide, 0.3),
        sort = isTRUE(input$pca_sort), kmo = chosen(input$pca_kmo, TRUE), bartlett = chosen(input$pca_bartlett, TRUE),
        summary = chosen(input$pca_summary, TRUE), correlations = isTRUE(input$pca_correlations),
        eigenvalues = isTRUE(input$pca_eigenvalues), scree = isTRUE(input$pca_scree), biplot = isTRUE(input$pca_biplot),
        biplot_label = if (isTRUE(input$pca_biplot) && nzchar(input$pca_biplot_label %||% "")) input$pca_biplot_label)
    },
    crosstab = list(row = input$crosstab_row, column = input$crosstab_column,
      chisq = option(input$crosstab_chisq, TRUE), corrected = isTRUE(input$crosstab_corrected),
      fisher = option(input$crosstab_fisher, TRUE), association = option(input$crosstab_association, TRUE),
      observed = option(input$crosstab_observed, TRUE), expected = isTRUE(input$crosstab_expected),
      percent_row = option(input$crosstab_percent_row, TRUE), percent_column = isTRUE(input$crosstab_percent_column),
      percent_total = isTRUE(input$crosstab_percent_total), bar = isTRUE(input$crosstab_bar)),
    mann_whitney = list(outcomes = input$outcomes, group = input$group, median = option(input$np_median, TRUE), mean_rank = option(input$np_mean_rank, TRUE),
      effect = option(input$np_effect, TRUE), boxplot = isTRUE(input$np_boxplot)),
    wilcoxon = list(first = input$paired_first, second = input$paired_second, median = option(input$np_median, TRUE), mean_rank = option(input$np_mean_rank, TRUE),
      effect = option(input$np_effect, TRUE), boxplot = isTRUE(input$np_boxplot)),
    kruskal = list(outcomes = input$outcomes, group = input$group, posthoc = input$kruskal_posthoc %||% "none",
      pairs = option(input$np_pairs, TRUE), letters = isTRUE(input$np_letters),
      median = option(input$np_median, TRUE), mean_rank = option(input$np_mean_rank, TRUE),
      effect = option(input$np_effect, TRUE), boxplot = isTRUE(input$np_boxplot)),
    friedman = list(variables = input$friedman_variables, posthoc = input$friedman_posthoc %||% "none",
      pairs = option(input$np_pairs, TRUE), letters = isTRUE(input$np_letters),
      median = option(input$np_median, TRUE), mean_rank = option(input$np_mean_rank, TRUE),
      effect = option(input$np_effect, TRUE), boxplot = isTRUE(input$np_boxplot)),
    regression = list(outcome = input$regression_outcome, covariates = input$regression_covariates, factors = input$regression_factors,
      fit = option(input$regression_fit, TRUE), f_test = option(input$regression_f_test, TRUE),
      beta = option(input$regression_beta, TRUE), ci = isTRUE(input$regression_ci), equation = option(input$regression_equation, TRUE),
      vif = option(input$regression_vif, TRUE), shapiro = option(input$regression_shapiro, TRUE), durbin = isTRUE(input$regression_durbin),
      residual_plot = option(input$regression_residual_plot, TRUE), qq_plot = isTRUE(input$regression_qq_plot)),
    plot_bar = c(list(
      plot_kind = "plot_bar",
      bar_mode = input$plot_bar_mode %||% "categorical",
      bar_catvar = input$plot_bar_catvar,
      bar_catgroup = input$plot_bar_catgroup,
      bar_convar = input$plot_bar_convar,
      bar_congroup1 = input$plot_bar_congroup1,
      bar_congroup2 = input$plot_bar_congroup2,
      bar_counts = input$plot_bar_counts,
      bar_counts_labels = input$plot_bar_counts_labels,
      bar_counts_group = input$plot_bar_counts_group,
      bar_width = input$plot_bar_width %||% 0.75,
      bar_type = input$plot_bar_type %||% "grouped",
      value_labels = isTRUE(input$plot_bar_value_labels),
      error_bars = input$plot_error_bars %||% "none",
      ci_width = input$plot_ci_width %||% 95,
      eb_width = input$plot_eb_width %||% 0.15,
      eb_size = input$plot_eb_size %||% 0.55
    ), plot_shared_params(input)),
    plot_box = c(list(
      plot_kind = "plot_box",
      box_var = input$plot_box_var,
      box_group1 = input$plot_box_group1,
      box_group2 = input$plot_box_group2,
      box_width = input$plot_box_width %||% 0.5,
      box_outliers = if (is.null(input$plot_box_outliers)) TRUE else isTRUE(input$plot_box_outliers),
      box_notch = isTRUE(input$plot_box_notch)
    ), plot_shared_params(input)),
    plot_hist = c(list(
      plot_kind = "plot_hist",
      hist_var = input$plot_hist_var,
      hist_group = input$plot_hist_group,
      hist_bins = if (is.null(input$plot_hist_bins)) TRUE else isTRUE(input$plot_hist_bins),
      hist_line = isTRUE(input$plot_hist_line),
      hist_density = isTRUE(input$plot_hist_density),
      hist_bw_type = input$plot_hist_bw_type %||% "auto",
      hist_bw = input$plot_hist_bw %||% 0.5,
      hist_bin_opacity = input$plot_hist_bin_opacity %||% 0.85,
      hist_dens_opacity = input$plot_hist_dens_opacity %||% 0.25
    ), plot_shared_params(input)),
    plot_scatter = c(list(
      plot_kind = "plot_scatter",
      scat_x = input$plot_scat_x,
      scat_y = input$plot_scat_y,
      scat_group = input$plot_scat_group,
      scat_point_size = input$plot_scat_point_size %||% 2.2,
      scat_reg_line = isTRUE(input$plot_scat_reg_line),
      scat_line_method = input$plot_scat_line_method %||% "linear",
      scat_line_se = if (is.null(input$plot_scat_line_se)) TRUE else isTRUE(input$plot_scat_line_se)
    ), plot_shared_params(input)),
    plot_line = c(list(
      plot_kind = "plot_line",
      line_mode = input$plot_line_mode %||% "aggregated",
      line_x = input$plot_line_x,
      line_y = input$plot_line_y,
      line_group = input$plot_line_group,
      line_show_line = if (is.null(input$plot_line_show_line)) TRUE else isTRUE(input$plot_line_show_line),
      line_show_point = if (is.null(input$plot_line_show_point)) TRUE else isTRUE(input$plot_line_show_point),
      line_size = input$plot_line_size %||% 0.9,
      line_point_size = input$plot_line_point_size %||% 2.4,
      line_agg = input$plot_line_agg %||% "mean",
      error_bars = input$plot_error_bars %||% "none",
      ci_width = input$plot_ci_width %||% 95,
      line_diff_color = if (is.null(input$plot_line_diff_color)) TRUE else isTRUE(input$plot_line_diff_color),
      line_diff_lty = isTRUE(input$plot_line_diff_lty),
      line_diff_shape = isTRUE(input$plot_line_diff_shape)
    ), plot_shared_params(input)),
    stop("Unknown analysis method"))
}
plot_shared_params <- function(input) {
  list(
    flip_axes = isTRUE(input$plot_flip_axes),
    title = input$plot_title %||% "",
    subtitle = input$plot_subtitle %||% "",
    caption = input$plot_caption %||% "",
    x_label = input$plot_x_label %||% "",
    y_label = input$plot_y_label %||% "",
    title_align = input$plot_title_align %||% "left",
    title_size = input$plot_title_size %||% 14,
    axis_title_size = input$plot_axis_title_size %||% 12,
    y_range_type = input$plot_y_range_type %||% "auto",
    y_min = input$plot_y_min %||% 0,
    y_max = input$plot_y_max %||% 10,
    y_tick_size = input$plot_y_tick_size %||% 10,
    x_range_type = input$plot_x_range_type %||% "auto",
    x_min = input$plot_x_min %||% 0,
    x_max = input$plot_x_max %||% 10,
    x_tick_size = input$plot_x_tick_size %||% 10,
    x_rot = input$plot_x_rot %||% 0,
    palette = input$plot_palette %||% "krub",
    legend_pos = input$plot_legend_pos %||% "right",
    legend_title = input$plot_legend_title %||% "",
    plot_width = input$plot_width %||% 7,
    plot_height = input$plot_height %||% 5,
    plot_dpi = input$plot_dpi %||% 300
  )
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
    rcbd = c(treatment = "ตัวแปรต้น", block = "ตัวแปรบล็อก", outcomes = "ตัวแปรตาม"),
    factorial = c(outcomes = "ตัวแปรตาม", factors = "ปัจจัยอย่างน้อย 2 ปัจจัย"),
    correlation = c(variables = "ตัวแปรอย่างน้อย 2 ตัวแปร"),
    reliability = c(variables = "ข้อคำถามอย่างน้อย 2 ข้อ"),
    pca = c(variables = "ตัวแปรอย่างน้อย 3 ตัว"),
    crosstab = c(row = "ตัวแปรแถว", column = "ตัวแปรคอลัมน์"),
    mann_whitney = , kruskal = c(outcomes = "ตัวแปรตาม", group = "ตัวแปรกลุ่ม"),
    wilcoxon = c(first = "ตัวแปรครั้งที่ 1", second = "ตัวแปรครั้งที่ 2"),
    friedman = c(variables = "ตัวแปรที่วัดซ้ำอย่างน้อย 3 ตัว"),
    regression = c(outcome = "ตัวแปรตาม"),
    plot_bar = switch(parameters$bar_mode %||% "categorical",
      continuous = c(bar_convar = "ตัวแปรต่อเนื่อง"),
      counts = c(bar_counts = "คอลัมน์ค่า (Counts)", bar_counts_labels = "คอลัมน์ป้ายชื่อ (Labels)"),
      c(bar_catvar = "ตัวแปรหมวดหมู่")),
    plot_box = c(box_var = "ตัวแปรต่อเนื่อง"),
    plot_hist = c(hist_var = "ตัวแปรต่อเนื่อง"),
    plot_scatter = c(scat_x = "แกน X", scat_y = "แกน Y"),
    plot_line = c(line_x = "แกน X", line_y = "แกน Y"))
  for (name in names(required)) {
    values <- parameters[[name]]
    if (!length(values) || anyNA(values) || any(!nzchar(values)))
      stop("กรุณาเลือก", unname(required[[name]]), "ก่อนวิเคราะห์", call. = FALSE)
  }
  if (identical(method, "correlation") && length(unique(parameters$variables)) < 2L)
    stop("กรุณาเลือกตัวแปรตัวเลขอย่างน้อย 2 ตัวแปรก่อนวิเคราะห์", call. = FALSE)
  if (identical(method, "factorial") && length(parameters$factors) < 2L)
    stop("กรุณาเลือกปัจจัยอย่างน้อย 2 ปัจจัยก่อนวิเคราะห์", call. = FALSE)
  if (identical(method, "reliability") && length(unique(parameters$variables)) < 2L)
    stop("กรุณาเลือกข้อคำถามอย่างน้อย 2 ข้อก่อนวิเคราะห์", call. = FALSE)
  if (identical(method, "pca") && length(unique(parameters$variables)) < 3L)
    stop("กรุณาเลือกตัวแปรอย่างน้อย 3 ตัวก่อนวิเคราะห์", call. = FALSE)
  if (identical(method, "friedman") && length(unique(parameters$variables)) < 3L)
    stop("กรุณาเลือกตัวแปรที่วัดซ้ำอย่างน้อย 3 ตัวก่อนวิเคราะห์", call. = FALSE)
  if (identical(method, "regression") && !any(nzchar(c(parameters$covariates, parameters$factors))))
    stop("กรุณาเลือกตัวแปรต้นอย่างน้อย 1 ตัวก่อนวิเคราะห์", call. = FALSE)
  invisible(TRUE)
}

analysis_function <- function(method) {
  switch(method, frequency = "frequency_analysis", one_sample = "one_sample_analysis",
    independent = "independent_analysis", paired = "paired_analysis", descriptive = "descriptive_analysis",
    anova = "anova_analysis", rcbd = "rcbd_analysis", penalty = "penalty_analysis", twoway = "twoway_analysis",
    factorial = "factorial_analysis",
    correlation = "correlation_analysis", reliability = "reliability_analysis", pca = "pca_analysis",
    crosstab = "crosstab_analysis", mann_whitney = "mann_whitney_analysis", wilcoxon = "wilcoxon_analysis",
    kruskal = "kruskal_analysis", friedman = "friedman_analysis", regression = "regression_analysis",
    plot_bar = "plot_bar_analysis", plot_box = "plot_box_analysis", plot_hist = "plot_hist_analysis",
    plot_scatter = "plot_scatter_analysis", plot_line = "plot_line_analysis",
    stop("Unknown analysis method"))
}
# dput uses full precision and escapes names/text as R literals, never as code.
r_literal <- function(value) {
  restore_printed(paste(capture.output(dput(value,
    control = c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17"))), collapse = "\n"))
}
recipe_columns <- function(method, parameters) {
  switch(method,
    frequency = parameters$variables,
    one_sample = parameters$outcomes,
    independent = unique(c(parameters$group, parameters$outcomes)),
    paired = unique(c(parameters$first, parameters$second)),
    factorial = unique(c(parameters$factors, parameters$block, parameters$outcomes)),
    twoway = unique(c(parameters$factor_a, parameters$factor_b, parameters$block, parameters$outcomes)),
    penalty = unique(c(parameters$panelist, parameters$product, parameters$overall, parameters$jar)),
    anova = unique(c(parameters$treatment, parameters$outcomes)),
    rcbd = unique(c(parameters$treatment, parameters$block, parameters$outcomes)),
    correlation = , reliability = unique(parameters$variables),
    pca = unique(c(parameters$variables, parameters$biplot_label)),
    crosstab = unique(c(parameters$row, parameters$column)),
    mann_whitney = , kruskal = unique(c(parameters$group, parameters$outcomes)),
    wilcoxon = unique(c(parameters$first, parameters$second)),
    friedman = unique(parameters$variables),
    regression = unique(c(parameters$outcome, parameters$covariates, parameters$factors)),
    plot_bar = unique(Filter(function(x) is.character(x) && length(x) == 1L && nzchar(x),
      c(parameters$bar_catvar, parameters$bar_catgroup, parameters$bar_convar, parameters$bar_congroup1,
        parameters$bar_congroup2, parameters$bar_counts, parameters$bar_counts_labels, parameters$bar_counts_group))),
    plot_box = unique(Filter(function(x) is.character(x) && length(x) == 1L && nzchar(x),
      c(parameters$box_var, parameters$box_group1, parameters$box_group2))),
    plot_hist = unique(Filter(function(x) is.character(x) && length(x) == 1L && nzchar(x),
      c(parameters$hist_var, parameters$hist_group))),
    plot_scatter = unique(Filter(function(x) is.character(x) && length(x) == 1L && nzchar(x),
      c(parameters$scat_x, parameters$scat_y, parameters$scat_group))),
    plot_line = unique(Filter(function(x) is.character(x) && length(x) == 1L && nzchar(x),
      c(parameters$line_x, parameters$line_y, parameters$line_group))),
    descriptive = if (parameters$layout == "wide") parameters$variables else
      unique(c(parameters$category, parameters$observed_value)))
}
# The penalty script embeds the very functions WijaiKrub runs, so the numbers cannot drift apart.
penalty_recipe_functions <- function() {
  unlist(lapply(c("penalty_compute", "penalty_by_product", "jar_collapse5", "jar_direction",
    "jar_q_exact", "jar_between", "plot_penalty_drop", "plot_penalty_stacked"), function(name)
    c(paste0(name, " <- ", restore_printed(paste(deparse(get(name, mode = "function")), collapse = "\n"))), "")))
}
twoway_recipe_functions <- function() {
  unlist(lapply(c("twoway_compute", "plot_twoway_interaction"), function(name)
    c(paste0(name, " <- ", restore_printed(paste(deparse(get(name, mode = "function")), collapse = "\n"))), "")))
}
factorial_recipe_functions <- function() {
  unlist(lapply(FACTORIAL_RECIPE_FUNCTIONS, function(name)
    c(paste0(name, " <- ", restore_printed(paste(deparse(get(name, mode = "function")), collapse = "\n"))), "")))
}
reliability_recipe_functions <- function() {
  unlist(lapply(c("reliability_alpha", "reliability_omega", "reliability_compute", "plot_reliability_heatmap"), function(name)
    c(paste0(name, " <- ", restore_printed(paste(deparse(get(name, mode = "function")), collapse = "\n"))), "")))
}
pca_recipe_functions <- function() {
  unlist(lapply(PCA_RECIPE_FUNCTIONS, function(name)
    c(paste0(name, " <- ", restore_printed(paste(deparse(get(name, mode = "function")), collapse = "\n"))), "")))
}
embedded_functions <- function(names) unlist(lapply(names, function(name)
  c(paste0(name, " <- ", restore_printed(paste(deparse(get(name, mode = "function")), collapse = "\n"))), "")))
# TRUE when an effect size was ticked for a t-test or an ANOVA. The independent t-test computes its own.
recipe_effects <- function(method, parameters) method != "independent" && any(vapply(parameters[intersect(names(parameters), c("cohen_d", "eta", "partial_eta", "omega"))], isTRUE, NA))
# TRUE when an assumption check was ticked for a t-test, a one-way ANOVA or an RCBD.
recipe_assumptions <- function(method, parameters) method %in% c("one_sample", "independent", "paired", "anova", "rcbd") &&
  any(vapply(parameters[intersect(names(parameters), c("shapiro", "levene", "qq_plot"))], isTRUE, NA))
analysis_recipe <- function(method, parameters, caption, data) {
  columns <- recipe_columns(method, parameters)
  packages <- switch(method, frequency = "epiDisplay", anova = "agricolae", rcbd = "agricolae",
    twoway = "agricolae",
    plot_bar = "ggplot2", plot_box = "ggplot2", plot_hist = "ggplot2", plot_scatter = "ggplot2", plot_line = "ggplot2",
    character())
  factor_columns <- switch(method, independent = parameters$group, anova = parameters$treatment,
    rcbd = c(parameters$treatment, parameters$block),
    twoway = c(parameters$factor_a, parameters$factor_b, parameters$block),
    factorial = c(parameters$factors, parameters$block),
    mann_whitney = , kruskal = parameters$group, crosstab = c(parameters$row, parameters$column),
    regression = parameters$factors, character())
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
    if (method == "factorial") factorial_recipe_functions(),
    if (method == "reliability") reliability_recipe_functions(),
    if (method == "pca") pca_recipe_functions(),
    if (method == "crosstab") embedded_functions(CROSSTAB_RECIPE_FUNCTIONS),
    if (method %in% c("mann_whitney", "wilcoxon", "kruskal", "friedman")) embedded_functions(NONPARAMETRIC_RECIPE_FUNCTIONS),
    if (method == "regression") embedded_functions(REGRESSION_RECIPE_FUNCTIONS),
    if (method == "independent") embedded_functions(c(INDEPENDENT_RECIPE_FUNCTIONS, if (isTRUE(parameters$mean_plot)) "plot_axis_labels")),
    if (recipe_effects(method, parameters)) embedded_functions(EFFECT_RECIPE_FUNCTIONS),
    if (recipe_assumptions(method, parameters)) embedded_functions(ASSUMPTION_RECIPE_FUNCTIONS),
    if (method == "descriptive" && "shapiro" %in% parameters$statistics) embedded_functions("assumption_shapiro"),
    if ((recipe_assumptions(method, parameters) && isTRUE(parameters$qq_plot)) ||
      (method == "descriptive" && "qq" %in% parameters$visualizations)) embedded_functions("plot_regression_qq"),
    if (method %in% PLOT_METHODS) readLines(file.path("R", "plots.R"), encoding = "UTF-8", warn = FALSE),
    template(if (method == "rcbd") "anova" else if (method %in% PLOT_METHODS) "plot" else method),
    if (recipe_effects(method, parameters)) template(if ("cohen_d" %in% names(parameters)) "effect_t" else "effect_anova"),
    if (recipe_assumptions(method, parameters)) template("assumptions"),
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
  write_csv_utf8(result$table, file.path(directory, "WijaiKrub-report.csv"), row.names = FALSE)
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
