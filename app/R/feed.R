# Jamovi-style Continuous Report Feed for WijaiKrub.
# Pins completed analyses & plots as lightweight cards with embedded PNGs,
# supports editing/deleting individual cards, and exports the entire feed to Word (.docx) and PDF.

feed_png_to_data_uri <- function(path) {
  raw_bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  paste0("data:image/png;base64,", jsonlite::base64_enc(raw_bytes))
}

feed_capture_plots <- function(result) {
  plots <- list()
  if (is.null(result)) return(plots)
  tmp_dir <- tempfile("wijaikrub-feed-")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  if (isTRUE(result$is_standalone_plot) && !is.null(result$gg_plot)) {
    sz <- result$plot_size %||% list(width = 7, height = 5, dpi = 220)
    p <- file.path(tmp_dir, "plot.png")
    write_gg_png(result$gg_plot, p, width = sz$width, height = sz$height, dpi = min(220, sz$dpi))
    plots[[1L]] <- list(
      title = unname(METHOD_LABELS[[result$method]]),
      filename = paste0("WijaiKrub-", result$method, ".png"),
      uri = feed_png_to_data_uri(p),
      width = sz$width,
      height = sz$height
    )
  } else if (identical(result$method, "correlation") && isTRUE(result$corr_plots)) {
    p <- file.path(tmp_dir, "corr.png")
    penalty_png(p, 7, 7, function() plot_correlation_matrix(result), res = 180)
    plots[[1L]] <- list(
      title = "แผนภาพเมทริกซ์สหสัมพันธ์",
      filename = "WijaiKrub-correlation-matrix.png",
      uri = feed_png_to_data_uri(p),
      width = 7,
      height = 7
    )
  } else if (has_reliability_heatmap(result)) {
    p <- file.path(tmp_dir, "reliability.png")
    side <- reliability_heatmap_size(result)
    reliability_heatmap_png(result, p, res = 150)
    plots[[1L]] <- list(title = "แผนภาพสหสัมพันธ์ระหว่างข้อ", filename = "WijaiKrub-reliability-heatmap.png",
      uri = feed_png_to_data_uri(p), width = side, height = side)
  } else if (identical(result$method, "descriptive") && length(result$visualizations)) {
    if ("histogram" %in% result$visualizations) {
      p <- file.path(tmp_dir, "hist.png")
      h_in <- max(3.5, ceiling(max(1, length(result$plot_series)) / 2) * 2.6)
      penalty_png(p, 7, h_in, function() plot_descriptive_histograms(result$plot_series), res = 150)
      plots[[length(plots) + 1L]] <- list(
        title = "ฮิสโตแกรม", filename = "WijaiKrub-histogram.png",
        uri = feed_png_to_data_uri(p), width = 7, height = h_in)
    }
    if ("boxplot" %in% result$visualizations) {
      p <- file.path(tmp_dir, "box.png")
      h_in <- max(3.2, length(result$plot_series) * 0.45 + 1.2)
      penalty_png(p, 7, h_in, function() plot_descriptive_boxplot(result$plot_series), res = 150)
      plots[[length(plots) + 1L]] <- list(
        title = "แผนภาพกล่อง", filename = "WijaiKrub-boxplot.png",
        uri = feed_png_to_data_uri(p), width = 7, height = h_in)
    }
  } else if (length(result$report_plots)) {
    for (plot in result$report_plots) {
      p <- file.path(tmp_dir, paste0(plot$file, ".png"))
      report_plot_png(plot, p, res = 160)
      plots[[length(plots) + 1L]] <- list(title = plot$title, filename = paste0("WijaiKrub-", result$method, "-", plot$file, ".png"),
        uri = feed_png_to_data_uri(p), width = plot$width, height = plot$height)
    }
  } else if (length(result$pca_plots)) {
    for (plot in result$pca_plots) {
      p <- file.path(tmp_dir, paste0(plot$file, ".png"))
      pca_plot_png(plot, p, res = 160)
      plots[[length(plots) + 1L]] <- list(title = plot$title, filename = paste0("WijaiKrub-pca-", plot$file, ".png"),
        uri = feed_png_to_data_uri(p), width = plot$width, height = plot$height)
    }
  } else if (length(result$factorial_plots)) {
    for (plot in result$factorial_plots) {
      p <- file.path(tmp_dir, paste0("factorial-", length(plots) + 1L, ".png"))
      factorial_plot_png(plot, p, res = 160)
      plots[[length(plots) + 1L]] <- list(title = paste0("Interaction plot — ", plot$title),
        filename = paste0("WijaiKrub-interaction-", length(plots) + 1L, ".png"),
        uri = feed_png_to_data_uri(p), width = plot$width, height = plot$height)
    }
  } else if (identical(result$method, "twoway") && length(result$outcomes)) {
    for (outcome in utils::head(result$outcomes, TWOWAY_MAX_PLOTS)) {
      p <- file.path(tmp_dir, paste0("twoway-", length(plots) + 1L, ".png"))
      penalty_png(p, 7, 5, function() plot_twoway_interaction(result$twoway[[outcome]]$cells, outcome,
        result$factor_a, result$factor_b), res = 160)
      plots[[length(plots) + 1L]] <- list(
        title = paste0("Interaction plot — ", outcome),
        filename = paste0("WijaiKrub-interaction-", length(plots) + 1L, ".png"),
        uri = feed_png_to_data_uri(p), width = 7, height = 5)
    }
  }
  plots
}

feed_make_item <- function(id, result) {
  list(
    id = as.integer(id),
    method = result$method,
    method_label = unname(METHOD_LABELS[[result$method]] %||% result$method),
    caption = result$caption %||% "",
    parameters = result$parameters,
    result = result,
    plots = tryCatch(feed_capture_plots(result), error = function(e) list()),
    created_at = format(Sys.time(), "%H:%M")
  )
}

feed_render_card_ui <- function(item, index) {
  res <- item$result
  title_txt <- if (nzchar(trimws(item$caption))) {
    paste0(item$method_label, " — ", trimws(item$caption))
  } else {
    item$method_label
  }

  plot_nodes <- lapply(item$plots, function(pl) {
    div(class = "krub-feed-plot",
      div(class = "krub-feed-plot-bar",
        span(class = "krub-feed-plot-title", pl$title),
        tags$a(href = pl$uri, download = pl$filename, class = "btn btn-quiet krub-mini-btn", "บันทึกภาพ PNG")),
      tags$img(src = pl$uri, alt = pl$title, class = "krub-feed-img"))
  })

  table_nodes <- if (!is.null(res$tables)) {
    lapply(seq_along(res$tables), function(k) div(class = "report-table-block",
      h4(class = "secondary-table-title", res$tables[[k]]$title),
      report_html_table(res$tables[[k]]$data)))
  } else if (!is.null(res$table) && nrow(res$table) > 0L) {
    tagList(
      report_html_table(res$table),
      if (!is.null(res$frequency_table)) tagList(
        h4(class = "secondary-table-title", res$frequency_title %||% "ตารางแจกแจงความถี่และร้อยละ"),
        report_html_table(res$frequency_table))
    )
  }

  div(class = paste0("krub-feed-card method-", res$method), `data-feed-id` = item$id,
    div(class = "krub-feed-head",
      div(class = "krub-feed-title-wrap",
        span(class = "krub-feed-pin", title = "เก็บไว้ในรายงานแล้ว", ui_icon("pin")),
        span(class = "krub-feed-num", paste0("#", index)),
        strong(class = "krub-feed-title", title_txt),
        span(class = "krub-feed-time", paste("เก็บแล้ว", item$created_at))),
      div(class = "krub-feed-actions",
        tags$button(type = "button", class = "btn btn-quiet krub-mini-btn",
          onclick = sprintf("Shiny.setInputValue('feed_edit_id', %d, {priority:'event'})", item$id),
          "แก้ไข"),
        tags$button(type = "button", class = "btn btn-quiet krub-mini-btn krub-feed-del",
          title = "ลบรายการนี้", `aria-label` = "ลบรายการนี้",
          onclick = sprintf("Shiny.setInputValue('feed_delete_id', %d, {priority:'event'})", item$id),
          "×"))
    ),
    div(class = "krub-feed-body",
      if (isTRUE(res$is_standalone_plot)) tagList(plot_nodes, table_nodes) else tagList(table_nodes, plot_nodes),
      if (nzchar(res$note %||% "")) div(class = "report-note", strong("หมายเหตุ "), HTML(gsub("\n", "<br>", res$note, fixed = TRUE)))
    )
  )
}

# Export all accumulated items (pinned feed + optional live result) into one Word (.docx) document.
write_docx_feed <- function(results_list, file) {
  if (!length(results_list)) stop("ยังไม่มีผลลัพธ์สำหรับส่งออก", call. = FALSE)
  if (length(results_list) == 1L) {
    r <- results_list[[1L]]
    return(write_docx_report(r, r$caption %||% "", file))
  }
  if (!requireNamespace("officer", quietly = TRUE) || !requireNamespace("flextable", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ officer และ flextable ก่อนส่งออกรายงาน Word", call. = FALSE)
  }
  format_report_table <- function(data) {
    table <- report_flextable(data)
    table <- flextable::theme_booktabs(table)
    table <- flextable::font(table, fontname = "TH Sarabun New", part = "all")
    table <- flextable::fontsize(table, size = 14, part = "all")
    table <- flextable::align(table, align = "center", part = "all")
    table <- flextable::align(table, j = 1, align = "left", part = "body")
    flextable::autofit(table)
  }

  images <- tempfile("wijaikrub-docx-feed-")
  dir.create(images)
  on.exit(unlink(images, recursive = TRUE), add = TRUE)

  document <- officer::read_docx()
  table_counter <- 0L
  img_counter <- 0L

  for (idx in seq_along(results_list)) {
    res <- results_list[[idx]]
    cap <- trimws(res$caption %||% "")
    sec_title <- paste0(idx, ". ", unname(METHOD_LABELS[[res$method]] %||% res$method),
      if (nzchar(cap)) paste0(" — ", cap) else "")
    document <- officer::body_add_par(document, sec_title, style = "heading 1")

    if (isTRUE(res$is_standalone_plot) && !is.null(res$gg_plot)) {
      img_counter <- img_counter + 1L
      sz <- res$plot_size %||% list(width = 7, height = 5, dpi = 300)
      path <- file.path(images, paste0("img-", img_counter, ".png"))
      write_gg_png(res$gg_plot, path, width = sz$width, height = sz$height, dpi = sz$dpi)
      shown_w <- min(6, sz$width)
      document <- officer::body_add_img(document, src = path, width = shown_w, height = shown_w * sz$height / sz$width)
    }

    if (!is.null(res$tables)) {
      for (k in seq_along(res$tables)) {
        table_counter <- table_counter + 1L
        document <- officer::body_add_par(document, paste0("ตารางที่ ", table_counter, " ", res$tables[[k]]$title), style = "heading 2")
        document <- flextable::body_add_flextable(document, format_report_table(res$tables[[k]]$data))
      }
    } else if (!is.null(res$table) && nrow(res$table) > 0L) {
      table_counter <- table_counter + 1L
      document <- officer::body_add_par(document, paste0("ตารางที่ ", table_counter, " ",
        if (nzchar(cap)) cap else unname(METHOD_LABELS[[res$method]])), style = "heading 2")
      document <- flextable::body_add_flextable(document, format_report_table(res$table))
    }

    if (is.null(res$tables) && !is.null(res$frequency_table)) {
      table_counter <- table_counter + 1L
      document <- officer::body_add_par(document, paste0("ตารางที่ ", table_counter, " ตารางแจกแจงความถี่และร้อยละ"), style = "heading 2")
      document <- flextable::body_add_flextable(document, format_report_table(res$frequency_table))
    }

    if (nzchar(res$note %||% "")) {
      document <- officer::body_add_par(document, paste0("หมายเหตุ ", res$note), style = "Normal")
    }

    if (identical(res$method, "correlation") && isTRUE(res$corr_plots)) {
      img_counter <- img_counter + 1L
      path <- file.path(images, paste0("img-", img_counter, ".png"))
      penalty_png(path, 7, 7, function() plot_correlation_matrix(res), res = 200)
      document <- officer::body_add_img(document, src = path, width = 6, height = 6)
    }
    for (plot in res$factorial_plots) {
      img_counter <- img_counter + 1L
      path <- file.path(images, paste0("img-", img_counter, ".png"))
      factorial_plot_png(plot, path)
      size <- factorial_word_size(plot)
      document <- officer::body_add_par(document, paste("Interaction plot —", plot$title), style = "Normal")
      document <- officer::body_add_img(document, src = path, width = size[1], height = size[2])
    }
    for (plot in res$pca_plots) {
      img_counter <- img_counter + 1L
      path <- file.path(images, paste0("img-", img_counter, ".png"))
      pca_plot_png(plot, path)
      size <- pca_word_size(plot)
      document <- officer::body_add_par(document, plot$title, style = "Normal")
      document <- officer::body_add_img(document, src = path, width = size[1], height = size[2])
    }
    for (plot in res$report_plots) {
      img_counter <- img_counter + 1L
      path <- file.path(images, paste0("img-", img_counter, ".png"))
      report_plot_png(plot, path)
      size <- report_plot_word_size(plot)
      document <- officer::body_add_par(document, plot$title, style = "Normal")
      document <- officer::body_add_img(document, src = path, width = size[1], height = size[2])
    }
    if (has_reliability_heatmap(res)) {
      img_counter <- img_counter + 1L
      path <- file.path(images, paste0("img-", img_counter, ".png"))
      reliability_heatmap_png(res, path)
      document <- officer::body_add_img(document, src = path, width = 6, height = 6)
    }
  }
  print(document, target = file)
  invisible(file)
}
