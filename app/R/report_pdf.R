# PDF report: the same content as the Word report (settings, tables, note, plots), laid out on
# A4 pages. Each page is drawn with ragg, the renderer that already shapes Thai correctly for the
# on-screen plots, and then placed into a PDF. No LaTeX, Pandoc or browser is needed.

pdf_report_text_width <- function(text, size, face = "plain") {
  grid::convertWidth(grid::grobWidth(grid::textGrob(text, gp = grid::gpar(fontsize = size, fontface = face))),
    "in", valueOnly = TRUE)
}
# Break text into lines no wider than `width` inches (at spaces when there are any, else by character).
pdf_report_wrap <- function(text, width, size) {
  out <- character()
  for (paragraph in strsplit(as.character(text), "\n", fixed = TRUE)[[1]]) {
    if (!nzchar(paragraph)) { out <- c(out, ""); next }
    words <- strsplit(paragraph, "(?<=\\s)", perl = TRUE)[[1]]
    line <- ""
    for (word in words) {
      candidate <- paste0(line, word)
      if (pdf_report_text_width(trimws(candidate, "right"), size) <= width) { line <- candidate; next }
      if (nzchar(line)) { out <- c(out, trimws(line, "right")); line <- "" }
      # a single word wider than the line: split by characters
      chars <- strsplit(word, "")[[1]]
      for (ch in chars) {
        candidate <- paste0(line, ch)
        if (nzchar(line) && pdf_report_text_width(candidate, size) > width) { out <- c(out, line); line <- ch }
        else line <- candidate
      }
    }
    out <- c(out, trimws(line, "right"))
  }
  out
}
pdf_report_fit <- function(text, width, size) {
  if (pdf_report_text_width(text, size) <= width) return(text)
  chars <- strsplit(text, "")[[1]]
  for (n in rev(seq_along(chars))) {
    candidate <- paste0(paste(chars[seq_len(n)], collapse = ""), "…")
    if (pdf_report_text_width(candidate, size) <= width) return(candidate)
  }
  "…"
}

# Draw one table (header + `rows`) with its top-left corner at (x, y) inches from the page's top-left.
pdf_report_table <- function(data, rows, x, y, width, page_height, size) {
  cells <- as.matrix(data); cells[is.na(cells)] <- ""
  numeric <- report_numeric_columns(data)  # number headings sit above their right-aligned numbers
  pad <- 0.06
  natural <- vapply(seq_len(ncol(cells)), function(j)
    max(pdf_report_text_width(colnames(cells)[j], size, "bold"),
      vapply(cells[, j], pdf_report_text_width, numeric(1), size = size)) + 2 * pad, numeric(1))
  widths <- if (sum(natural) > width) natural * width / sum(natural) else natural + (width - sum(natural)) / length(natural)
  row_h <- size / 72 * 1.9
  to_y <- function(top) grid::unit(1, "npc") - grid::unit(top, "in")
  header_h <- row_h
  total_h <- header_h + row_h * length(rows)
  grid::grid.rect(x = grid::unit(x, "in"), y = to_y(y), width = grid::unit(sum(widths), "in"),
    height = grid::unit(header_h, "in"), just = c("left", "top"), gp = grid::gpar(fill = "#f3f3f3", col = NA))
  left <- x
  for (j in seq_len(ncol(cells))) {
    grid::grid.text(pdf_report_fit(colnames(cells)[j], widths[j] - 2 * pad, size),
      x = grid::unit(if (numeric[j]) left + widths[j] - pad else left + pad, "in"),
      y = to_y(y + header_h / 2), just = c(if (numeric[j]) "right" else "left", "center"), gp = grid::gpar(fontsize = size, fontface = "bold"))
    left <- left + widths[j]
  }
  for (k in seq_along(rows)) {
    top <- y + header_h + row_h * (k - 1)
    left <- x
    for (j in seq_len(ncol(cells))) {
      text <- cells[rows[k], j]
      numeric_like <- numeric[j] || grepl("^[<>]?\\s*[-+0-9.,]+[*a-zA-Zᵃᵇᶜⁿˢ]*$", text)
      grid::grid.text(pdf_report_fit(text, widths[j] - 2 * pad, size),
        x = grid::unit(if (numeric_like) left + widths[j] - pad else left + pad, "in"), y = to_y(top + row_h / 2),
        just = c(if (numeric_like) "right" else "left", "center"), gp = grid::gpar(fontsize = size))
      left <- left + widths[j]
    }
  }
  # booktabs-style rules
  for (offset in c(0, header_h, total_h)) {
    grid::grid.lines(x = grid::unit(c(x, x + sum(widths)), "in"), y = to_y(y + offset),
      gp = grid::gpar(col = "#1a1a1a", lwd = if (offset == header_h) 0.8 else 1.4))
  }
  y + total_h
}

write_pdf_report <- function(result, caption, file, settings = character(), generated = Sys.time()) {
  if (!requireNamespace("ragg", quietly = TRUE))
    stop("ต้องติดตั้งแพ็กเกจ ragg ก่อนส่งออกรายงาน PDF", call. = FALSE)
  if (!is.null(result$tables)) {
    tables <- lapply(seq_along(result$tables), function(k) list(
      title = paste0("ตารางที่ ", k, " ", if (k == 1L && nzchar(caption)) paste0(caption, " — "), result$tables[[k]]$title),
      data = result$tables[[k]]$data))
  } else {
    tables <- list(list(title = paste0("ตารางที่ 1 ", caption), data = result$table))
    if (!is.null(result$frequency_table))
      tables[[2]] <- list(title = result$frequency_title %||% "ตารางแจกแจงความถี่และร้อยละ", data = result$frequency_table)
  }
  widest <- max(vapply(tables, function(t) ncol(t$data), numeric(1)))
  landscape <- widest > 6L
  page_w <- if (landscape) 11.69 else 8.27
  page_h <- if (landscape) 8.27 else 11.69
  margin <- 0.6; top <- 0.95; bottom <- 0.6
  usable_w <- page_w - 2 * margin
  body_size <- if (landscape) 8.5 else 10
  method_label <- unname(METHOD_LABELS[[result$method %||% "descriptive"]])
  stamp <- format(generated, "%d/%m/%Y %H:%M")
  res <- 130

  # ---- plan the pages: each page is a function drawing its body from y = top ----
  pages <- list()
  new_page <- function() { pages[[length(pages) + 1L]] <<- list(); length(pages) }
  add <- function(page, step) pages[[page]][[length(pages[[page]]) + 1L]] <<- step
  page <- new_page(); y <- top
  room <- function() page_h - bottom - y
  text_block <- function(lines, size, face = "plain", color = "#1a1a1a", gap = 0.04) {
    line_h <- size / 72 * 1.5
    for (line in lines) {
      if (room() < line_h) { page <<- new_page(); y <<- top }
      local({ yy <- y; ll <- line
        add(page, function() grid::grid.text(ll, x = grid::unit(margin, "in"), y = grid::unit(1, "npc") - grid::unit(yy + line_h / 2, "in"),
          just = c("left", "center"), gp = grid::gpar(fontsize = size, fontface = face, col = color))) })
      y <<- y + line_h
    }
    y <<- y + gap
  }
  text_block("รายงานการวิเคราะห์ทางสถิติ", 16, "bold", gap = 0.02)
  text_block(method_label, 12, gap = 0.02)
  text_block(paste0("สร้างเมื่อ ", stamp, " · WijaiKrub เวอร์ชัน ", HET_ANALYTICS_DISPLAY_VERSION), 8.5, color = "#605e5c", gap = 0.12)
  if (length(settings)) {
    text_block("การตั้งค่าที่ใช้", 10, "bold", gap = 0.01)
    for (line in settings) text_block(pdf_report_wrap(line, usable_w, body_size - 0.5), body_size - 0.5, color = "#333333", gap = 0)
    y <- y + 0.12
  }
  for (spec in tables) {
    row_h <- body_size / 72 * 1.9
    # Keep the title with its table: the table itself needs room for a header and three rows.
    if (room() - (11 / 72 * 1.5 + 0.04) < row_h * 4.5) { page <- new_page(); y <- top }
    text_block(spec$title, 11, "bold", gap = 0.04)
    data <- spec$data
    remaining <- seq_len(nrow(data))
    while (length(remaining)) {
      capacity <- floor((room() - row_h * 1.5) / row_h)
      if (capacity < 3L) { page <- new_page(); y <- top; capacity <- floor((room() - row_h * 1.5) / row_h) }
      take <- remaining[seq_len(min(capacity, length(remaining)))]
      local({ rows <- take; yy <- y; d <- data
        add(page, function() pdf_report_table(d, rows, margin, yy, usable_w, page_h, body_size)) })
      y <- y + row_h * (length(take) + 1) + 0.15
      remaining <- setdiff(remaining, take)
      if (length(remaining)) { page <- new_page(); y <- top }
    }
  }
  if (nzchar(result$note %||% "")) text_block(pdf_report_wrap(paste0("หมายเหตุ ", result$note), usable_w, body_size - 0.5),
    body_size - 0.5, color = "#333333")
  if (!is.null(result$diagnostics)) text_block(pdf_report_wrap(result$diagnostics, usable_w, body_size - 0.5),
    body_size - 0.5, color = "#605e5c")

  # plots (Penalty analysis): one page each, drawn by the same functions as on screen
  plot_pages <- list()
  if (identical(result$method, "penalty")) {
    size <- do.call(penalty_plot_size, result$plot_size %||% list())
    for (product_name in result$products) local({ p <- product_name
      plot_pages[[length(plot_pages) + 1L]] <<- list(title = paste("Mean drop —", p), kind = "drop", product = p) })
    plot_pages[[length(plot_pages) + 1L]] <- list(title = "ร้อยละของผู้บริโภคในแต่ละระดับ JAR", kind = "stacked")
  }
  if (identical(result$method, "twoway")) {
    for (outcome in utils::head(result$outcomes, TWOWAY_MAX_PLOTS)) local({ o <- outcome
      plot_pages[[length(plot_pages) + 1L]] <<- list(title = paste("Interaction plot —", o), kind = "twoway", outcome = o) })
  }
  for (plot in result$factorial_plots) {
    plot_pages[[length(plot_pages) + 1L]] <- list(title = paste("Interaction plot —", plot$title), kind = "factorial", plot = plot)
  }
  if (identical(result$method, "correlation") && isTRUE(result$corr_plots)) {
    plot_pages[[length(plot_pages) + 1L]] <- list(title = "แผนภาพเมทริกซ์สหสัมพันธ์", kind = "correlation")
  }
  for (plot in result$pca_plots) {
    plot_pages[[length(plot_pages) + 1L]] <- list(title = plot$title, kind = "pca", plot = plot)
  }
  for (plot in result$report_plots) {
    plot_pages[[length(plot_pages) + 1L]] <- list(title = plot$title, kind = "report", plot = plot)
  }
  if (has_reliability_heatmap(result)) {
    plot_pages[[length(plot_pages) + 1L]] <- list(title = "แผนภาพสหสัมพันธ์ระหว่างข้อ", kind = "reliability")
  }
  if (isTRUE(result$is_standalone_plot) && !is.null(result$gg_plot)) {
    plot_pages[[length(plot_pages) + 1L]] <- list(title = unname(METHOD_LABELS[[result$method]]), kind = "standalone_gg")
  }
  total_pages <- length(pages) + length(plot_pages)

  # ---- render every page with ragg and collect the rasters ----
  rasters <- list()
  render <- function(body, index) {
    device <- ragg::agg_capture(width = page_w, height = page_h, units = "in", res = res, background = "white")
    on.exit(grDevices::dev.off(), add = TRUE)
    grid::grid.newpage()
    # Header and footer first: a base-graphics plot drawn afterwards would hide later grid output.
    grid::grid.text(paste0("WijaiKrub — ", method_label), x = grid::unit(margin, "in"), y = grid::unit(1, "npc") - grid::unit(0.38, "in"),
      just = c("left", "center"), gp = grid::gpar(fontsize = 8, col = "#605e5c"))
    grid::grid.text(paste0(index, " / ", total_pages), x = grid::unit(page_w - margin, "in"), y = grid::unit(0.3, "in"),
      just = c("right", "center"), gp = grid::gpar(fontsize = 8, col = "#605e5c"))
    grid::grid.lines(x = grid::unit(c(margin, page_w - margin), "in"), y = grid::unit(1, "npc") - grid::unit(0.55, "in"),
      gp = grid::gpar(col = "#d1d1d1", lwd = 0.8))
    body()
    grDevices::dev.capture()
  }
  for (i in seq_along(pages)) {
    steps <- pages[[i]]
    rasters[[length(rasters) + 1L]] <- render(function() { for (step in steps) step() }, i)
  }
  for (k in seq_along(plot_pages)) {
    spec <- plot_pages[[k]]
    rasters[[length(rasters) + 1L]] <- render(function() {
      op <- graphics::par(omi = c(bottom, margin, top, margin))
      on.exit(graphics::par(op), add = TRUE)
      if (identical(spec$kind, "drop")) {
        plot_penalty_drop(result$penalty_numeric, spec$product, result$pct_threshold, result$drop_threshold)
      } else if (identical(spec$kind, "twoway")) {
        plot_twoway_interaction(result$twoway[[spec$outcome]]$cells, spec$outcome, result$factor_a, result$factor_b)
      } else if (identical(spec$kind, "factorial")) {
        draw_factorial_plot(spec$plot)
      } else if (identical(spec$kind, "pca")) {
        draw_pca_plot(spec$plot)
      } else if (identical(spec$kind, "report")) {
        draw_report_plot(spec$plot)
      } else if (identical(spec$kind, "correlation")) {
        plot_correlation_matrix(result)
      } else if (identical(spec$kind, "reliability")) {
        draw_reliability_heatmap(result)
      } else if (identical(spec$kind, "standalone_gg")) {
        vp <- grid::viewport(x = 0.5, y = 0.48, width = grid::unit(usable_w, "in"), height = grid::unit(page_h - top - bottom - 0.2, "in"))
        print(result$gg_plot, vp = vp)
      } else {
        plot_penalty_stacked(result$frequency_numeric, result$products, result$attributes)
      }
    }, length(pages) + k)
  }

  grDevices::pdf(file, width = page_w, height = page_h, onefile = TRUE, title = paste("WijaiKrub —", method_label))
  on.exit(grDevices::dev.off(), add = TRUE)
  for (raster in rasters) {
    grid::grid.newpage()
    grid::grid.raster(raster, width = grid::unit(1, "npc"), height = grid::unit(1, "npc"), interpolate = TRUE)
  }
  invisible(file)
}
