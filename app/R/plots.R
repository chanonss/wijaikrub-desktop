# Standalone Plots engine (Bar, Box, Histogram, Scatter, Line). Own code on ggplot2; no code from jamovi
# Powered by ggplot2 + ragg for publication-grade Thai typography.

PLOT_METHODS <- c("plot_bar", "plot_box", "plot_hist", "plot_scatter", "plot_line")

PLOT_PALETTES <- list(
  krub = c("#7C3AED", "#0D9488", "#2563EB", "#EA580C", "#E11D48", "#CA8A04", "#059669", "#6366F1"),
  okabe = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#333333"),
  gray = c("#1F2937", "#6B7280", "#9CA3AF", "#D1D5DB", "#374151", "#4B5563", "#111827", "#E5E7EB"),
  pastel = c("#A78BFA", "#5EEAD4", "#93C5FD", "#FDBA74", "#FDA4AF", "#FDE047", "#86EFAC", "#C4B5FD")
)

plot_palette_colors <- function(name, n) {
  base_cols <- PLOT_PALETTES[[name %||% "krub"]] %||% PLOT_PALETTES$krub
  if (n <= length(base_cols)) return(base_cols[seq_len(n)])
  grDevices::colorRampPalette(base_cols)(n)
}

plot_num_opt <- function(val, default, lo = -Inf, hi = Inf) {
  x <- suppressWarnings(as.numeric(val))
  if (length(x) != 1L || !is.finite(x) || x < lo || x > hi) default else x
}

plot_size_spec <- function(width, height, dpi) {
  list(
    width = plot_num_opt(width, 7, 3, 14),
    height = plot_num_opt(height, 5, 3, 12),
    dpi = plot_num_opt(dpi, 300, 72, 600)
  )
}

plot_error_summary <- function(vec, error_bars = "none", ci_width = 95, agg = "mean") {
  v <- vec[is.finite(vec)]
  n <- length(v)
  if (!n) return(c(center = NA_real_, ymin = NA_real_, ymax = NA_real_, n = 0))
  center <- if (identical(agg, "median")) stats::median(v) else mean(v)
  s <- if (n > 1L) stats::sd(v) else NA_real_
  se <- if (n > 1L) s / sqrt(n) else NA_real_
  half <- switch(error_bars %||% "none",
    sd = s,
    se = se,
    ci = if (n > 1L) stats::qt(0.5 + plot_num_opt(ci_width, 95, 50, 99.9) / 200, df = n - 1L) * se else NA_real_,
    0)
  if (is.na(half)) half <- 0
  c(center = center, ymin = center - half, ymax = center + half, n = n)
}

plot_apply_common_theme <- function(p, opts, default_x = "", default_y = "", has_group = FALSE) {
  title_txt <- trimws(as.character(opts$title %||% ""))
  subtitle_txt <- trimws(as.character(opts$subtitle %||% ""))
  caption_txt <- trimws(as.character(opts$caption %||% ""))
  xlab_txt <- trimws(as.character(opts$x_label %||% ""))
  ylab_txt <- trimws(as.character(opts$y_label %||% ""))
  leg_title <- trimws(as.character(opts$legend_title %||% ""))

  title_align <- switch(opts$title_align %||% "left", center = 0.5, right = 1, 0)
  title_size <- plot_num_opt(opts$title_size, 14, 8, 32)
  axis_title_size <- plot_num_opt(opts$axis_title_size, 12, 8, 28)
  x_tick_size <- plot_num_opt(opts$x_tick_size, 10, 6, 24)
  y_tick_size <- plot_num_opt(opts$y_tick_size, 10, 6, 24)
  x_rot <- plot_num_opt(opts$x_rot, 0, -90, 90)
  y_rot <- plot_num_opt(opts$y_rot, 0, -90, 90)
  leg_pos <- opts$legend_pos %||% "right"
  if (!has_group) leg_pos <- "none"

  p <- p + ggplot2::labs(
    title = if (nzchar(title_txt)) title_txt else NULL,
    subtitle = if (nzchar(subtitle_txt)) subtitle_txt else NULL,
    caption = if (nzchar(caption_txt)) caption_txt else NULL,
    x = if (nzchar(xlab_txt)) xlab_txt else default_x,
    y = if (nzchar(ylab_txt)) ylab_txt else default_y
  )
  if (has_group && nzchar(leg_title)) {
    p <- p + ggplot2::labs(fill = leg_title, colour = leg_title, linetype = leg_title, shape = leg_title)
  }

  # Axis range limits (coord_cartesian avoids clipping stat summaries)
  xlim <- NULL
  ylim <- NULL
  if (identical(opts$x_range_type, "manual")) {
    xmin <- suppressWarnings(as.numeric(opts$x_min))
    xmax <- suppressWarnings(as.numeric(opts$x_max))
    if (length(xmin) == 1L && length(xmax) == 1L && is.finite(xmin) && is.finite(xmax) && xmin < xmax) {
      xlim <- c(xmin, xmax)
    }
  }
  if (identical(opts$y_range_type, "manual")) {
    ymin <- suppressWarnings(as.numeric(opts$y_min))
    ymax <- suppressWarnings(as.numeric(opts$y_max))
    if (length(ymin) == 1L && length(ymax) == 1L && is.finite(ymin) && is.finite(ymax) && ymin < ymax) {
      ylim <- c(ymin, ymax)
    }
  }
  if (isTRUE(opts$flip_axes)) {
    p <- p + ggplot2::coord_flip(xlim = xlim, ylim = ylim)
  } else if (!is.null(xlim) || !is.null(ylim)) {
    p <- p + ggplot2::coord_cartesian(xlim = xlim, ylim = ylim)
  }

  hjust_x <- if (x_rot > 10) 1 else if (x_rot < -10) 0 else 0.5
  vjust_x <- if (abs(x_rot) > 10) 1 else 0.5

  p + ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E5E7EB", linewidth = 0.4),
      axis.line = ggplot2::element_line(colour = "#374151", linewidth = 0.5),
      plot.title = ggplot2::element_text(size = title_size, face = "bold", hjust = title_align, colour = "#111827"),
      plot.subtitle = ggplot2::element_text(size = max(9, title_size - 2), hjust = title_align, colour = "#4B5563"),
      plot.caption = ggplot2::element_text(size = 9.5, hjust = 1, colour = "#6B7280"),
      axis.title = ggplot2::element_text(size = axis_title_size, face = "bold", colour = "#1F2937"),
      axis.text.x = ggplot2::element_text(size = x_tick_size, angle = x_rot, hjust = hjust_x, vjust = vjust_x, colour = "#374151"),
      axis.text.y = ggplot2::element_text(size = y_tick_size, angle = y_rot, colour = "#374151"),
      legend.position = leg_pos,
      legend.title = ggplot2::element_text(size = 11, face = "bold", colour = "#1F2937"),
      legend.text = ggplot2::element_text(size = 10, colour = "#374151"),
      plot.margin = ggplot2::margin(12, 16, 12, 12)
    )
}

plot_to_factor <- function(x) {
  if (is.factor(x)) return(x)
  vals <- as.character(x)
  factor(vals, levels = unique(vals[!is.na(vals)]))
}

# ---- 1. BAR PLOT ----
build_bar_plot <- function(data, opts) {
  mode <- opts$bar_mode %||% "categorical"
  bw <- plot_num_opt(opts$bar_width, 0.75, 0.1, 1.0)
  bar_type <- opts$bar_type %||% "grouped"
  eb <- opts$error_bars %||% "none"
  ci_w <- plot_num_opt(opts$ci_width, 95, 50, 99.9)
  eb_w <- plot_num_opt(opts$eb_width, 0.15, 0.02, 0.8)
  eb_sz <- plot_num_opt(opts$eb_size, 0.55, 0.2, 2.5)
  val_lbl <- isTRUE(opts$value_labels)
  pal <- opts$palette %||% "krub"

  if (identical(mode, "categorical")) {
    xcol <- opts$bar_catvar
    gcol <- opts$bar_catgroup
    has_g <- !is.null(gcol) && nzchar(gcol) && gcol %in% names(data)
    df <- data[, c(xcol, if (has_g) gcol), drop = FALSE]
    if (isTRUE(opts$na_omit)) df <- stats::na.omit(df)
    df <- df[!is.na(df[[xcol]]), , drop = FALSE]
    if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้างแผนภูมิแท่ง", call. = FALSE)
    df$.x <- plot_to_factor(df[[xcol]])
    if (has_g) {
      df <- df[!is.na(df[[gcol]]), , drop = FALSE]
      df$.g <- plot_to_factor(df[[gcol]])
      agg <- as.data.frame(table(.x = df$.x, .g = df$.g), responseName = ".y")
      pos <- if (identical(bar_type, "stacked")) ggplot2::position_stack() else ggplot2::position_dodge(width = bw)
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .x, y = .y, fill = .g)) +
        ggplot2::geom_col(width = bw, position = pos) +
        ggplot2::scale_fill_manual(values = plot_palette_colors(pal, nlevels(agg$.g)), name = gcol)
      if (val_lbl) {
        lbl_pos <- if (identical(bar_type, "stacked")) ggplot2::position_stack(vjust = 0.5) else ggplot2::position_dodge(width = bw)
        p <- p + ggplot2::geom_text(ggplot2::aes(label = .y), position = lbl_pos,
          vjust = if (identical(bar_type, "stacked")) 0.5 else -0.35, size = 3.4, colour = "#1F2937")
      }
      summary_tbl <- stats::setNames(agg, c(xcol, gcol, "ความถี่ (n)"))
    } else {
      agg <- as.data.frame(table(.x = df$.x), responseName = ".y")
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .x, y = .y)) +
        ggplot2::geom_col(width = bw, fill = plot_palette_colors(pal, 1L)[1])
      if (val_lbl) {
        p <- p + ggplot2::geom_text(ggplot2::aes(label = .y), vjust = -0.35, size = 3.4, colour = "#1F2937")
      }
      summary_tbl <- stats::setNames(agg, c(xcol, "ความถี่ (n)"))
    }
    p <- plot_apply_common_theme(p, opts, default_x = xcol, default_y = "ความถี่ (Count)", has_group = has_g)
    return(list(plot = p, summary = summary_tbl))
  }

  if (identical(mode, "continuous")) {
    ycol <- opts$bar_convar
    g1 <- opts$bar_congroup1
    g2 <- opts$bar_congroup2
    if (!is.numeric(data[[ycol]])) stop("ตัวแปรต่อเนื่องต้องเป็นตัวเลข", call. = FALSE)
    has_g1 <- !is.null(g1) && nzchar(g1) && g1 %in% names(data)
    has_g2 <- !is.null(g2) && nzchar(g2) && g2 %in% names(data)
    keep <- c(ycol, if (has_g1) g1, if (has_g2) g2)
    df <- data[, keep, drop = FALSE]
    df <- df[is.finite(df[[ycol]]), , drop = FALSE]
    if (has_g1) df <- df[!is.na(df[[g1]]), , drop = FALSE]
    if (has_g2) df <- df[!is.na(df[[g2]]), , drop = FALSE]
    if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้างแผนภูมิแท่ง", call. = FALSE)

    df$.x <- if (has_g1) plot_to_factor(df[[g1]]) else factor(ycol)
    if (has_g2) df$.g <- plot_to_factor(df[[g2]])

    split_key <- if (has_g2) interaction(df$.x, df$.g, drop = TRUE, sep = "\x1f") else df$.x
    pieces <- split(df, split_key)
    rows <- lapply(pieces, function(sub) {
      st <- plot_error_summary(sub[[ycol]], eb, ci_w, "mean")
      out <- data.frame(.x = sub$.x[1], .y = st["center"], .ymin = st["ymin"], .ymax = st["ymax"],
        .n = as.integer(st["n"]), stringsAsFactors = FALSE)
      if (has_g2) out$.g <- sub$.g[1]
      out
    })
    agg <- do.call(rbind, rows)
    rownames(agg) <- NULL
    agg$.lbl <- vapply(agg$.y, function(v) format_stat(v, "mean"), character(1))

    if (has_g2) {
      pos <- ggplot2::position_dodge(width = bw)
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .x, y = .y, fill = .g)) +
        ggplot2::geom_col(width = bw, position = pos) +
        ggplot2::scale_fill_manual(values = plot_palette_colors(pal, nlevels(agg$.g)), name = g2)
      if (!identical(eb, "none")) {
        p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .ymin, ymax = .ymax),
          width = eb_w, linewidth = eb_sz, position = pos, colour = "#1F2937")
      }
      if (val_lbl) {
        p <- p + ggplot2::geom_text(ggplot2::aes(label = .lbl, y = if (!identical(eb, "none")) .ymax else .y),
          position = pos, vjust = -0.35, size = 3.3, colour = "#1F2937")
      }
      summary_tbl <- data.frame(
        G1 = as.character(agg$.x), G2 = as.character(agg$.g), N = agg$.n,
        Mean = agg$.lbl, check.names = FALSE, stringsAsFactors = FALSE)
      names(summary_tbl)[1:2] <- c(if (has_g1) g1 else "ตัวแปร", g2)
    } else {
      p <- ggplot2::ggplot(agg, ggplot2::aes(x = .x, y = .y)) +
        ggplot2::geom_col(width = bw, fill = plot_palette_colors(pal, 1L)[1])
      if (!identical(eb, "none")) {
        p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .ymin, ymax = .ymax),
          width = eb_w, linewidth = eb_sz, colour = "#1F2937")
      }
      if (val_lbl) {
        p <- p + ggplot2::geom_text(ggplot2::aes(label = .lbl, y = if (!identical(eb, "none")) .ymax else .y),
          vjust = -0.35, size = 3.3, colour = "#1F2937")
      }
      summary_tbl <- data.frame(
        G1 = as.character(agg$.x), N = agg$.n, Mean = agg$.lbl,
        check.names = FALSE, stringsAsFactors = FALSE)
      names(summary_tbl)[1] <- if (has_g1) g1 else "ตัวแปร"
    }
    p <- plot_apply_common_theme(p, opts, default_x = if (has_g1) g1 else "", default_y = paste0("ค่าเฉลี่ยของ ", ycol), has_group = has_g2)
    return(list(plot = p, summary = summary_tbl))
  }

  # Counts mode (pre-summarized)
  ccol <- opts$bar_counts
  lcol <- opts$bar_counts_labels
  gcol <- opts$bar_counts_group
  if (!is.numeric(data[[ccol]])) stop("คอลัมน์ค่าที่สรุปแล้ว (Counts) ต้องเป็นตัวเลข", call. = FALSE)
  has_g <- !is.null(gcol) && nzchar(gcol) && gcol %in% names(data)
  df <- data[is.finite(data[[ccol]]) & !is.na(data[[lcol]]), , drop = FALSE]
  if (has_g) df <- df[!is.na(df[[gcol]]), , drop = FALSE]
  if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้างแผนภูมิแท่ง", call. = FALSE)
  df$.x <- plot_to_factor(df[[lcol]])
  df$.y <- df[[ccol]]
  df$.lbl <- vapply(df$.y, function(v) format_stat(v, "other"), character(1))
  if (has_g) {
    df$.g <- plot_to_factor(df[[gcol]])
    pos <- if (identical(bar_type, "stacked")) ggplot2::position_stack() else ggplot2::position_dodge(width = bw)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = .y, fill = .g)) +
      ggplot2::geom_col(width = bw, position = pos) +
      ggplot2::scale_fill_manual(values = plot_palette_colors(pal, nlevels(df$.g)), name = gcol)
    if (val_lbl) {
      lbl_pos <- if (identical(bar_type, "stacked")) ggplot2::position_stack(vjust = 0.5) else ggplot2::position_dodge(width = bw)
      p <- p + ggplot2::geom_text(ggplot2::aes(label = .lbl), position = lbl_pos,
        vjust = if (identical(bar_type, "stacked")) 0.5 else -0.35, size = 3.3, colour = "#1F2937")
    }
    summary_tbl <- df[, c(lcol, gcol, ccol), drop = FALSE]
  } else {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = .y)) +
      ggplot2::geom_col(width = bw, fill = plot_palette_colors(pal, 1L)[1])
    if (val_lbl) {
      p <- p + ggplot2::geom_text(ggplot2::aes(label = .lbl), vjust = -0.35, size = 3.3, colour = "#1F2937")
    }
    summary_tbl <- df[, c(lcol, ccol), drop = FALSE]
  }
  p <- plot_apply_common_theme(p, opts, default_x = lcol, default_y = ccol, has_group = has_g)
  list(plot = p, summary = summary_tbl)
}

# ---- 2. BOX PLOT ----
build_box_plot <- function(data, opts) {
  ycol <- opts$box_var
  g1 <- opts$box_group1
  g2 <- opts$box_group2
  if (!is.numeric(data[[ycol]])) stop("ตัวแปรสำหรับ Box Plot ต้องเป็นตัวเลข", call. = FALSE)
  has_g1 <- !is.null(g1) && nzchar(g1) && g1 %in% names(data)
  has_g2 <- !is.null(g2) && nzchar(g2) && g2 %in% names(data)
  bw <- plot_num_opt(opts$box_width, 0.5, 0.1, 1.0)
  pal <- opts$palette %||% "krub"

  df <- data[is.finite(data[[ycol]]), , drop = FALSE]
  if (has_g1) df <- df[!is.na(df[[g1]]), , drop = FALSE]
  if (has_g2) df <- df[!is.na(df[[g2]]), , drop = FALSE]
  if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้าง Box Plot", call. = FALSE)

  df$.x <- if (has_g1) plot_to_factor(df[[g1]]) else factor(ycol)
  df$.y <- df[[ycol]]
  outlier_shape <- if (isTRUE(opts$box_outliers)) 19 else NA

  if (has_g2) {
    df$.g <- plot_to_factor(df[[g2]])
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = .y, fill = .g)) +
      ggplot2::geom_boxplot(width = bw, notch = isTRUE(opts$box_notch),
        outlier.shape = outlier_shape, outlier.alpha = 0.6, alpha = 0.82,
        colour = "#1F2937", position = ggplot2::position_dodge(width = min(0.95, bw + 0.2))) +
      ggplot2::scale_fill_manual(values = plot_palette_colors(pal, nlevels(df$.g)), name = g2)
  } else {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = .y)) +
      ggplot2::geom_boxplot(width = bw, notch = isTRUE(opts$box_notch),
        outlier.shape = outlier_shape, outlier.alpha = 0.6, alpha = 0.78,
        fill = plot_palette_colors(pal, 1L)[1], colour = "#1F2937")
  }
  p <- plot_apply_common_theme(p, opts, default_x = if (has_g1) g1 else "", default_y = ycol, has_group = has_g2)

  # Compact summary table (N, Median, IQR)
  split_key <- if (has_g2) interaction(df$.x, df$.g, drop = TRUE, sep = " / ") else df$.x
  pieces <- split(df$.y, split_key)
  summary_tbl <- data.frame(
    `กลุ่ม` = names(pieces),
    `n` = vapply(pieces, length, integer(1)),
    `มัธยฐาน` = vapply(pieces, function(v) format_stat(stats::median(v), "other"), character(1)),
    `IQR` = vapply(pieces, function(v) format_stat(stats::IQR(v), "other"), character(1)),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(plot = p, summary = summary_tbl)
}

# ---- 3. HISTOGRAM ----
build_hist_plot <- function(data, opts) {
  xcol <- opts$hist_var
  gcol <- opts$hist_group
  if (!is.numeric(data[[xcol]])) stop("ตัวแปรสำหรับ Histogram ต้องเป็นตัวเลข", call. = FALSE)
  has_g <- !is.null(gcol) && nzchar(gcol) && gcol %in% names(data)
  df <- data[is.finite(data[[xcol]]), , drop = FALSE]
  if (has_g) df <- df[!is.na(df[[gcol]]), , drop = FALSE]
  if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้าง Histogram", call. = FALSE)

  df$.x <- df[[xcol]]
  pal <- opts$palette %||% "krub"
  show_bins <- if (is.null(opts$hist_bins)) TRUE else isTRUE(opts$hist_bins)
  show_line <- isTRUE(opts$hist_line)
  show_dens <- isTRUE(opts$hist_density)
  if (!show_bins && !show_line && !show_dens) show_bins <- TRUE

  bw_manual <- if (identical(opts$hist_bw_type, "manual")) plot_num_opt(opts$hist_bw, NA_real_, 1e-9, Inf) else NA_real_
  bin_alpha <- plot_num_opt(opts$hist_bin_opacity, if (has_g) 0.55 else 0.85, 0.05, 1.0)
  dens_alpha <- plot_num_opt(opts$hist_dens_opacity, 0.25, 0.0, 1.0)
  line_sz <- plot_num_opt(opts$hist_line_size, 0.8, 0.2, 3.0)
  use_density_y <- show_dens

  if (has_g) {
    df$.g <- plot_to_factor(df[[gcol]])
    cols <- plot_palette_colors(pal, nlevels(df$.g))
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, fill = .g, colour = .g))
    if (show_bins) {
      aes_y <- if (use_density_y) ggplot2::aes(y = ggplot2::after_stat(density)) else ggplot2::aes()
      if (is.finite(bw_manual)) {
        p <- p + ggplot2::geom_histogram(mapping = aes_y, binwidth = bw_manual, alpha = bin_alpha, position = "identity", colour = "#FFFFFF")
      } else {
        p <- p + ggplot2::geom_histogram(mapping = aes_y, bins = 25, alpha = bin_alpha, position = "identity", colour = "#FFFFFF")
      }
    }
    if (show_line) {
      aes_y <- if (use_density_y) ggplot2::aes(y = ggplot2::after_stat(density)) else ggplot2::aes()
      if (is.finite(bw_manual)) {
        p <- p + ggplot2::geom_freqpoly(mapping = aes_y, binwidth = bw_manual, linewidth = line_sz)
      } else {
        p <- p + ggplot2::geom_freqpoly(mapping = aes_y, bins = 25, linewidth = line_sz)
      }
    }
    if (show_dens) {
      p <- p + ggplot2::geom_density(alpha = dens_alpha, linewidth = line_sz)
    }
    p <- p + ggplot2::scale_fill_manual(values = cols, name = gcol) +
      ggplot2::scale_colour_manual(values = cols, name = gcol)
  } else {
    c1 <- plot_palette_colors(pal, 1L)[1]
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x))
    if (show_bins) {
      aes_y <- if (use_density_y) ggplot2::aes(y = ggplot2::after_stat(density)) else ggplot2::aes()
      if (is.finite(bw_manual)) {
        p <- p + ggplot2::geom_histogram(mapping = aes_y, binwidth = bw_manual, fill = c1, alpha = bin_alpha, colour = "#FFFFFF")
      } else {
        p <- p + ggplot2::geom_histogram(mapping = aes_y, bins = 25, fill = c1, alpha = bin_alpha, colour = "#FFFFFF")
      }
    }
    if (show_line) {
      aes_y <- if (use_density_y) ggplot2::aes(y = ggplot2::after_stat(density)) else ggplot2::aes()
      if (is.finite(bw_manual)) {
        p <- p + ggplot2::geom_freqpoly(mapping = aes_y, binwidth = bw_manual, colour = "#1F2937", linewidth = line_sz)
      } else {
        p <- p + ggplot2::geom_freqpoly(mapping = aes_y, bins = 25, colour = "#1F2937", linewidth = line_sz)
      }
    }
    if (show_dens) {
      p <- p + ggplot2::geom_density(fill = c1, colour = c1, alpha = dens_alpha, linewidth = line_sz)
    }
  }
  p <- plot_apply_common_theme(p, opts, default_x = xcol,
    default_y = if (use_density_y) "ความหนาแน่น (Density)" else "ความถี่ (Count)", has_group = has_g)

  summary_tbl <- data.frame(
    `ตัวแปร` = xcol, `n` = nrow(df),
    `ค่าเฉลี่ย` = format_stat(mean(df$.x), "mean"),
    `S.D.` = format_stat(stats::sd(df$.x), "sd"),
    `ต่ำสุด` = format_stat(min(df$.x), "other"),
    `สูงสุด` = format_stat(max(df$.x), "other"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(plot = p, summary = summary_tbl)
}

# ---- 4. SCATTER PLOT ----
build_scatter_plot <- function(data, opts) {
  xcol <- opts$scat_x
  ycol <- opts$scat_y
  gcol <- opts$scat_group
  if (!is.numeric(data[[xcol]]) || !is.numeric(data[[ycol]])) {
    stop("แกน X และแกน Y ของ Scatter Plot ต้องเป็นตัวเลข", call. = FALSE)
  }
  has_g <- !is.null(gcol) && nzchar(gcol) && gcol %in% names(data)
  df <- data[is.finite(data[[xcol]]) & is.finite(data[[ycol]]), , drop = FALSE]
  if (has_g) df <- df[!is.na(df[[gcol]]), , drop = FALSE]
  if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้าง Scatter Plot", call. = FALSE)

  df$.x <- df[[xcol]]
  df$.y <- df[[ycol]]
  pt_sz <- plot_num_opt(opts$scat_point_size, 2.2, 0.5, 8.0)
  pal <- opts$palette %||% "krub"
  reg_line <- isTRUE(opts$scat_reg_line)
  line_method <- if (identical(opts$scat_line_method, "smooth")) "loess" else "lm"
  line_se <- isTRUE(opts$scat_line_se)

  if (has_g) {
    df$.g <- plot_to_factor(df[[gcol]])
    cols <- plot_palette_colors(pal, nlevels(df$.g))
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = .y, colour = .g, fill = .g)) +
      ggplot2::geom_point(size = pt_sz, alpha = 0.78) +
      ggplot2::scale_colour_manual(values = cols, name = gcol) +
      ggplot2::scale_fill_manual(values = cols, name = gcol)
    if (reg_line) {
      p <- p + ggplot2::geom_smooth(method = line_method, se = line_se, linewidth = 0.9, alpha = 0.18, formula = y ~ x)
    }
  } else {
    c1 <- plot_palette_colors(pal, 1L)[1]
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .x, y = .y)) +
      ggplot2::geom_point(size = pt_sz, alpha = 0.75, colour = c1)
    if (reg_line) {
      p <- p + ggplot2::geom_smooth(method = line_method, se = line_se, colour = c1, fill = c1,
        linewidth = 1.0, alpha = 0.18, formula = y ~ x)
    }
  }
  p <- plot_apply_common_theme(p, opts, default_x = xcol, default_y = ycol, has_group = has_g)

  r_val <- suppressWarnings(tryCatch(stats::cor(df$.x, df$.y), error = function(e) NA_real_))
  summary_tbl <- data.frame(
    `แกน X` = xcol, `แกน Y` = ycol, `n` = nrow(df),
    `Pearson's r` = if (is.finite(r_val)) format_fixed(r_val, 3L) else "NA",
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(plot = p, summary = summary_tbl)
}

# ---- 5. LINE PLOT ----
build_line_plot <- function(data, opts) {
  xcol <- opts$line_x
  ycol <- opts$line_y
  gcol <- opts$line_group
  if (!is.numeric(data[[ycol]])) stop("แกน Y ของ Line Plot ต้องเป็นตัวเลข", call. = FALSE)
  has_g <- !is.null(gcol) && nzchar(gcol) && gcol %in% names(data)
  df <- data[!is.na(data[[xcol]]) & is.finite(data[[ycol]]), , drop = FALSE]
  if (has_g) df <- df[!is.na(df[[gcol]]), , drop = FALSE]
  if (!nrow(df)) stop("ไม่มีข้อมูลที่สมบูรณ์สำหรับสร้าง Line Plot", call. = FALSE)

  mode <- opts$line_mode %||% "aggregated"
  agg_type <- opts$line_agg %||% "mean"
  eb <- opts$error_bars %||% "none"
  ci_w <- plot_num_opt(opts$ci_width, 95, 50, 99.9)
  eb_w <- plot_num_opt(opts$eb_width, 0.15, 0.02, 0.8)
  eb_sz <- plot_num_opt(opts$eb_size, 0.55, 0.2, 2.5)
  dodge_w <- plot_num_opt(opts$line_dodge, 0.2, 0, 1.0)
  show_line <- if (is.null(opts$line_show_line)) TRUE else isTRUE(opts$line_show_line)
  show_pt <- if (is.null(opts$line_show_point)) TRUE else isTRUE(opts$line_show_point)
  if (!show_line && !show_pt) show_line <- TRUE
  ln_sz <- plot_num_opt(opts$line_size, 0.9, 0.2, 3.0)
  pt_sz <- plot_num_opt(opts$line_point_size, 2.4, 0.5, 8.0)
  pal <- opts$palette %||% "krub"

  x_is_num <- is.numeric(df[[xcol]])
  df$.x <- if (x_is_num) df[[xcol]] else plot_to_factor(df[[xcol]])
  df$.y <- df[[ycol]]
  if (has_g) df$.g <- plot_to_factor(df[[gcol]])

  if (identical(mode, "aggregated")) {
    split_key <- if (has_g) interaction(df$.x, df$.g, drop = TRUE, sep = "\x1f") else df$.x
    pieces <- split(df, split_key)
    rows <- lapply(pieces, function(sub) {
      st <- plot_error_summary(sub$.y, eb, ci_w, agg_type)
      out <- data.frame(.x = sub$.x[1], .y = st["center"], .ymin = st["ymin"], .ymax = st["ymax"],
        .n = as.integer(st["n"]), stringsAsFactors = FALSE)
      if (has_g) out$.g <- sub$.g[1]
      out
    })
    plot_df <- do.call(rbind, rows)
    rownames(plot_df) <- NULL
    if (x_is_num) plot_df <- plot_df[order(plot_df$.x), , drop = FALSE]
  } else {
    plot_df <- df
    plot_df$.ymin <- plot_df$.y
    plot_df$.ymax <- plot_df$.y
    plot_df$.n <- 1L
    if (x_is_num) plot_df <- plot_df[order(plot_df$.x), , drop = FALSE]
  }

  pos <- if (has_g && dodge_w > 0) ggplot2::position_dodge(width = dodge_w) else ggplot2::position_identity()
  if (has_g) {
    cols <- plot_palette_colors(pal, nlevels(plot_df$.g))
    use_col <- if (is.null(opts$line_diff_color)) TRUE else isTRUE(opts$line_diff_color)
    use_lty <- isTRUE(opts$line_diff_lty)
    use_shp <- isTRUE(opts$line_diff_shape)
    aes_args <- list(x = quote(.x), y = quote(.y), group = quote(.g))
    if (use_col) aes_args$colour <- quote(.g)
    if (use_lty) aes_args$linetype <- quote(.g)
    if (use_shp) aes_args$shape <- quote(.g)
    p <- ggplot2::ggplot(plot_df, do.call(ggplot2::aes, aes_args))
    if (show_line) p <- p + ggplot2::geom_line(linewidth = ln_sz, position = pos)
    if (show_pt) p <- p + ggplot2::geom_point(size = pt_sz, position = pos)
    if (identical(mode, "aggregated") && !identical(eb, "none")) {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .ymin, ymax = .ymax),
        width = eb_w, linewidth = eb_sz, position = pos)
    }
    if (use_col) p <- p + ggplot2::scale_colour_manual(values = cols, name = gcol)
    if (use_lty) p <- p + ggplot2::scale_linetype_discrete(name = gcol)
    if (use_shp) p <- p + ggplot2::scale_shape_discrete(name = gcol)
  } else {
    c1 <- plot_palette_colors(pal, 1L)[1]
    p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .x, y = .y, group = 1))
    if (show_line) p <- p + ggplot2::geom_line(linewidth = ln_sz, colour = c1)
    if (show_pt) p <- p + ggplot2::geom_point(size = pt_sz, colour = c1)
    if (identical(mode, "aggregated") && !identical(eb, "none")) {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .ymin, ymax = .ymax),
        width = eb_w, linewidth = eb_sz, colour = c1)
    }
  }

  default_y <- if (identical(mode, "aggregated")) {
    paste0(if (identical(agg_type, "median")) "มัธยฐานของ " else "ค่าเฉลี่ยของ ", ycol)
  } else ycol
  p <- plot_apply_common_theme(p, opts, default_x = xcol, default_y = default_y, has_group = has_g)

  summary_tbl <- if (identical(mode, "aggregated")) {
    out <- data.frame(
      X = as.character(plot_df$.x),
      n = plot_df$.n,
      Value = vapply(plot_df$.y, function(v) format_stat(v, "mean"), character(1)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    names(out)[1] <- xcol
    names(out)[3] <- if (identical(agg_type, "median")) "มัธยฐาน" else "ค่าเฉลี่ย"
    if (has_g) {
      out <- cbind(out[, 1, drop = FALSE], setNames(data.frame(as.character(plot_df$.g), stringsAsFactors = FALSE), gcol), out[, 2:3, drop = FALSE])
    }
    out
  } else {
    data.frame(`แกน X` = xcol, `แกน Y` = ycol, `จำนวนจุด (n)` = nrow(plot_df), check.names = FALSE, stringsAsFactors = FALSE)
  }
  list(plot = p, summary = summary_tbl)
}

# Unified dispatcher called by run_selected_analysis()
plot_analysis <- function(data, plot_kind, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ ggplot2 ก่อนสร้างแผนภาพ", call. = FALSE)
  }
  opts <- list(...)
  built <- switch(plot_kind,
    plot_bar = build_bar_plot(data, opts),
    plot_box = build_box_plot(data, opts),
    plot_hist = build_hist_plot(data, opts),
    plot_scatter = build_scatter_plot(data, opts),
    plot_line = build_line_plot(data, opts),
    stop("ไม่รู้จักชนิดแผนภาพที่เลือก", call. = FALSE)
  )
  size <- plot_size_spec(opts$plot_width, opts$plot_height, opts$plot_dpi)
  method_lbl <- if (exists("METHOD_LABELS", inherits = TRUE)) unname(METHOD_LABELS[[plot_kind]]) else plot_kind
  method_desc <- if (exists("METHODOLOGY", inherits = TRUE)) unname(METHODOLOGY[[plot_kind]]) else ""
  list(
    table = built$summary,
    note = "",
    diagnostics = paste0("ขนาดภาพส่งออก: ", size$width, " × ", size$height, " นิ้ว (", size$dpi, " dpi)"),
    methodology = method_desc,
    raw_sections = list(list(
      label = method_lbl,
      details = paste0("สร้างแผนภาพด้วย ggplot2 ", as.character(utils::packageVersion("ggplot2"))),
      outputs = list(`ตารางสรุปข้อมูลในแผนภาพ` = built$summary)
    )),
    gg_plot = built$plot,
    plot_size = size,
    is_standalone_plot = TRUE
  )
}

plot_bar_analysis <- function(data, ...) plot_analysis(data, "plot_bar", ...)
plot_box_analysis <- function(data, ...) plot_analysis(data, "plot_box", ...)
plot_hist_analysis <- function(data, ...) plot_analysis(data, "plot_hist", ...)
plot_scatter_analysis <- function(data, ...) plot_analysis(data, "plot_scatter", ...)
plot_line_analysis <- function(data, ...) plot_analysis(data, "plot_line", ...)

write_gg_png <- function(gg, file, width = 7, height = 5, dpi = 300) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(file, width = width, height = height, units = "in", res = dpi, background = "white")
  } else {
    grDevices::png(file, width = width, height = height, units = "in", res = dpi, bg = "white")
  }
  on.exit(grDevices::dev.off(), add = TRUE)
  print(gg)
  invisible(file)
}

write_gg_pdf <- function(gg, file, width = 7, height = 5, dpi = 300) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    dev <- ragg::agg_capture(width = width, height = height, units = "in", res = dpi, background = "white")
    print(gg)
    raster <- grDevices::dev.capture()
    grDevices::dev.off()
    grDevices::pdf(file, width = width, height = height, onefile = TRUE)
    on.exit(grDevices::dev.off(), add = TRUE)
    grid::grid.newpage()
    grid::grid.raster(raster, width = grid::unit(1, "npc"), height = grid::unit(1, "npc"), interpolate = TRUE)
  } else {
    grDevices::pdf(file, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
    print(gg)
  }
  invisible(file)
}

plot_shared_controls <- function(has_x_range = FALSE) {
  tagList(
    tags$details(class = "krub-opt-box",
      tags$summary("ชื่อเรื่องและป้ายแกน (Titles & Labels)"),
      div(class = "krub-opt-body",
        div(class = "krub-subgrid",
          textInput("plot_title", "ชื่อแผนภาพ (Title)", placeholder = "เว้นว่างได้"),
          textInput("plot_subtitle", "ชื่อรอง (Subtitle)", placeholder = "เว้นว่างได้"),
          textInput("plot_x_label", "ชื่อแกน X", placeholder = "ใช้ชื่อตัวแปรอัตโนมัติ"),
          textInput("plot_y_label", "ชื่อแกน Y", placeholder = "อัตโนมัติ"),
          textInput("plot_caption", "คำบรรยายใต้ภาพ (Caption)", placeholder = "เช่น ที่มา: ข้อมูลการวิจัย"),
          selectInput("plot_title_align", "จัดแนวชื่อเรื่อง",
            c("ชิดซ้าย (Left)" = "left", "กึ่งกลาง (Center)" = "center", "ชิดขวา (Right)" = "right"),
            selected = "left", selectize = FALSE),
          numericInput("plot_title_size", "ขนาดฟอนต์ชื่อเรื่อง", value = 14, min = 8, max = 32, step = 1),
          numericInput("plot_axis_title_size", "ขนาดฟอนต์ชื่อแกน", value = 12, min = 8, max = 28, step = 1)))),
    tags$details(class = "krub-opt-box",
      tags$summary("แกน X / Y (Axes)"),
      div(class = "krub-opt-body",
        div(class = "krub-subgrid",
          div(class = "krub-subgroup",
            div(class = "krub-subgroup-title", "แกน Y"),
            selectInput("plot_y_range_type", "ช่วงแกน Y",
              c("อัตโนมัติ (Auto)" = "auto", "กำหนดเอง (Manual)" = "manual"), selected = "auto", selectize = FALSE),
            conditionalPanel(condition = "input.plot_y_range_type === 'manual'",
              numericInput("plot_y_min", "ต่ำสุด (Y Min)", value = 0),
              numericInput("plot_y_max", "สูงสุด (Y Max)", value = 10)),
            numericInput("plot_y_tick_size", "ขนาดตัวเลขแกน Y", value = 10, min = 6, max = 24, step = 1)),
          div(class = "krub-subgroup",
            div(class = "krub-subgroup-title", "แกน X"),
            if (isTRUE(has_x_range)) tagList(
              selectInput("plot_x_range_type", "ช่วงแกน X",
                c("อัตโนมัติ (Auto)" = "auto", "กำหนดเอง (Manual)" = "manual"), selected = "auto", selectize = FALSE),
              conditionalPanel(condition = "input.plot_x_range_type === 'manual'",
                numericInput("plot_x_min", "ต่ำสุด (X Min)", value = 0),
                numericInput("plot_x_max", "สูงสุด (X Max)", value = 10))
            ),
            numericInput("plot_x_tick_size", "ขนาดป้ายแกน X", value = 10, min = 6, max = 24, step = 1),
            selectInput("plot_x_rot", "หมุนป้ายแกน X",
              c("0° (แนวนอน)" = "0", "45° (เอียง)" = "45", "90° (แนวตั้ง)" = "90"),
              selected = "0", selectize = FALSE))))),
    tags$details(class = "krub-opt-box",
      tags$summary("คำอธิบายสัญลักษณ์ ธีมสี และขนาดภาพ (Style & Export)"),
      div(class = "krub-opt-body",
        div(class = "krub-subgrid",
          selectInput("plot_palette", "ชุดสี (Color Palette)",
            c("KrubOffice (ค่าเริ่มต้น)" = "krub",
              "Academic / Grayscale (ขาว-ดำสำหรับตีพิมพ์)" = "gray",
              "Okabe-Ito (เหมาะสำหรับผู้ตาบอดสี)" = "okabe",
              "Pastel / Soft (โทนอ่อน)" = "pastel"),
            selected = "krub", selectize = FALSE),
          selectInput("plot_legend_pos", "ตำแหน่งคำอธิบายสัญลักษณ์",
            c("ขวา (Right)" = "right", "บน (Top)" = "top", "ล่าง (Bottom)" = "bottom",
              "ซ้าย (Left)" = "left", "ซ่อน (Hide)" = "none"),
            selected = "right", selectize = FALSE),
          textInput("plot_legend_title", "หัวข้อคำอธิบายสัญลักษณ์", placeholder = "ใช้ชื่อตัวแปรกลุ่ม"),
          numericInput("plot_width", "ความกว้างภาพ (นิ้ว)", value = 7, min = 3, max = 14, step = 0.5),
          numericInput("plot_height", "ความสูงภาพ (นิ้ว)", value = 5, min = 3, max = 12, step = 0.5),
          numericInput("plot_dpi", "ความละเอียด PNG (dpi)", value = 300, min = 72, max = 600, step = 50))))
  )
}
