# Reliability analysis (Cronbach's alpha, McDonald's omega and item statistics) in base R.
# reliability_* functions called by reliability_compute() use only base R, so the exported
# standalone script embeds them unchanged.
#
#   * rows with any missing answer among the chosen items are left out (listwise);
#   * a reverse-scored item becomes (scale minimum + scale maximum) - answer;
#   * the scale score is the mean of the items, and its SD is the SD of those row means;
#   * omega is omega total from a one-factor minimum-residual solution of the correlation matrix.

reliability_alpha <- function(items) {
  k <- ncol(items)
  if (k < 2L) return(NA_real_)
  covariances <- stats::cov(items)
  k / (k - 1) * (1 - sum(diag(covariances)) / sum(covariances))
}

reliability_omega <- function(items) {
  k <- ncol(items)
  if (k < 2L) return(NA_real_)
  correlations <- stats::cor(items)
  if (anyNA(correlations)) return(NA_real_)
  lower <- lower.tri(correlations)
  misfit <- function(loading) sum((correlations - tcrossprod(loading))[lower]^2)
  slope <- function(loading) {
    residual <- correlations - tcrossprod(loading)
    diag(residual) <- 0
    as.vector(-2 * residual %*% loading)
  }
  first <- eigen(correlations, symmetric = TRUE)
  # Uniqueness stays at 0.005 or more, the usual guard against impossible solutions.
  limit <- sqrt(1 - 0.005)
  start <- pmax(-0.95, pmin(0.95, first$vectors[, 1] * sqrt(first$values[1])))
  fit <- tryCatch(stats::optim(start, misfit, slope, method = "L-BFGS-B", lower = -limit, upper = limit,
    control = list(factr = 10, maxit = 2000)), error = function(e) NULL)
  if (is.null(fit)) return(NA_real_)
  1 - sum(1 - fit$par^2) / sum(correlations)
}

reliability_compute <- function(data, variables, reverse = character(), scale_min = NULL, scale_max = NULL,
                                omega = TRUE, item_omega = TRUE) {
  items <- as.matrix(data[variables])
  storage.mode(items) <- "double"
  complete <- rowSums(!is.finite(items)) == 0
  items <- items[complete, , drop = FALSE]
  low <- if (is.null(scale_min)) min(items) else scale_min
  high <- if (is.null(scale_max)) max(items) else scale_max
  for (item in reverse) items[, item] <- low + high - items[, item]
  rest <- function(j) items[, -j, drop = FALSE]
  each <- function(f) vapply(seq_along(variables), f, numeric(1))
  score <- rowMeans(items)
  list(
    items = items, used = sum(complete), excluded = sum(!complete), low = low, high = high,
    scale = data.frame(alpha = reliability_alpha(items),
      omega = if (omega) reliability_omega(items) else NA_real_,
      mean = mean(score), sd = stats::sd(score)),
    item_statistics = data.frame(item = variables, reversed = variables %in% reverse,
      mean = colMeans(items), sd = apply(items, 2, stats::sd),
      item_rest = each(function(j) suppressWarnings(stats::cor(items[, j], rowSums(rest(j))))),
      alpha_if_dropped = each(function(j) reliability_alpha(rest(j))),
      omega_if_dropped = if (item_omega) each(function(j) reliability_omega(rest(j))) else NA_real_,
      row.names = NULL, stringsAsFactors = FALSE),
    correlations = suppressWarnings(stats::cor(items))
  )
}

# Lower-triangle heatmap: violet = positive, orange = negative, grey = none. Every cell prints its r.
plot_reliability_heatmap <- function(correlations, labels) {
  k <- ncol(correlations)
  shorten <- function(x) ifelse(nchar(x) > 24L, paste0(substr(x, 1L, 23L), "\u2026"), x)
  labels <- shorten(labels)
  ramp <- grDevices::colorRamp(c("#C2410C", "#EFEFEF", "#6D28D9"), space = "Lab")
  shade <- function(r) { v <- ramp((r + 1) / 2) / 255; grDevices::rgb(v[, 1], v[, 2], v[, 3]) }
  text_size <- max(0.5, min(0.95, 1.2 - k * 0.03))
  room <- max(graphics::strwidth(labels, units = "inches", cex = text_size)) + 0.2
  old <- graphics::par(mai = c(room, room, 0.15, 0.85), xpd = NA)
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot.new()
  graphics::plot.window(c(0, k - 1), c(k - 1, 0), asp = 1, xaxs = "i", yaxs = "i")
  for (row in 2:k) for (column in seq_len(row - 1L)) {
    r <- round(correlations[row, column], 2) + 0  # + 0 turns -0 into 0
    graphics::rect(column - 1, row - 2, column, row - 1, border = "white", lwd = 2,
      col = if (is.na(r)) "white" else shade(r))
    graphics::text(column - 0.5, row - 1.5, if (is.na(r)) "NA" else sprintf("%.2f", r), cex = text_size,
      col = if (!is.na(r) && abs(r) > 0.55) "white" else "#1F2937")
  }
  gap <- graphics::strwidth("n", cex = text_size)
  graphics::text(-gap, 2:k - 1.5, labels[-1], adj = c(1, 0.5), cex = text_size, col = "#1F2937")
  graphics::text(seq_len(k - 1) - 0.5, k - 1 + gap, labels[-k], adj = c(1, 0.5), srt = 90, cex = text_size, col = "#1F2937")
  # Colour key, sized in inches so it stays the same however many items there are
  inch <- diff(graphics::par("usr")[1:2]) / graphics::par("pin")[1]
  left <- k - 1 + 0.2 * inch
  height <- min(1.8 * inch, k - 1)
  steps <- seq(1, -1, length.out = 61)
  edges <- seq(0, height, length.out = 61)
  graphics::rect(left, edges[-61], left + 0.13 * inch, edges[-1], col = shade(steps[-61]), border = NA)
  graphics::text(left + 0.2 * inch, c(0, 0.5, 1) * height, c("1.0", "0", "-1.0"), adj = c(0, 0.5), cex = 0.75, col = "#4B5563")
  invisible(NULL)
}

# Side of the square plot in inches: enough for a readable number in every cell.
reliability_heatmap_size <- function(result) max(5, min(12, 2.4 + 0.5 * length(result$rel_items)))
draw_reliability_heatmap <- function(result) plot_reliability_heatmap(result$rel_correlations, result$rel_labels)
reliability_heatmap_png <- function(result, file, res = 200) {
  side <- reliability_heatmap_size(result)
  penalty_png(file, side, side, function() draw_reliability_heatmap(result), res = res)
}
has_reliability_heatmap <- function(result) identical(result$method, "reliability") && isTRUE(result$rel_heatmap)

reliability_analysis <- function(data, variables, reverse = character(), scale_min = NULL, scale_max = NULL,
                                 scale_alpha = TRUE, scale_omega = FALSE, scale_mean = FALSE, scale_sd = FALSE,
                                 item_alpha = FALSE, item_omega = FALSE, item_mean = FALSE, item_sd = FALSE,
                                 item_rest = FALSE, heatmap = FALSE) {
  variables <- unique(as.character(variables))
  if (length(variables) < 2L) stop("กรุณาเลือกข้อคำถามอย่างน้อย 2 ข้อ", call. = FALSE)
  assert_columns(data, variables)
  text_items <- variables[!vapply(data[variables], is.numeric, logical(1))]
  if (length(text_items)) stop("ข้อคำถามต้องเป็นตัวเลข กรุณาตรวจสอบคอลัมน์: ", paste(text_items, collapse = ", "), call. = FALSE)
  if (!any(scale_alpha, scale_omega, scale_mean, scale_sd, item_alpha, item_omega, item_mean, item_sd, item_rest, heatmap))
    stop("กรุณาเลือกสถิติอย่างน้อย 1 รายการ", call. = FALSE)
  reverse <- intersect(variables, reverse)

  answers <- as.matrix(data[variables])
  complete <- rowSums(!is.finite(answers)) == 0
  if (sum(complete) < 3L)
    stop("มีผู้ตอบที่ตอบครบทุกข้อเพียง ", sum(complete), " แถว (ต้องมีอย่างน้อย 3 แถว) กรุณาตรวจสอบค่าสูญหาย", call. = FALSE)
  answers <- answers[complete, , drop = FALSE]
  constant <- variables[apply(answers, 2, near_zero_variance)]
  if (length(constant)) stop("ข้อต่อไปนี้มีคำตอบเหมือนกันทุกแถว จึงคำนวณความเชื่อมั่นไม่ได้ กรุณานำออก: ",
    paste(constant, collapse = ", "), call. = FALSE)
  if (length(reverse)) {
    if (!is.null(scale_min) && !is.null(scale_max) && scale_min >= scale_max)
      stop("คะแนนต่ำสุดของแบบวัดต้องน้อยกว่าคะแนนสูงสุด", call. = FALSE)
    if ((!is.null(scale_min) && min(answers[, reverse]) < scale_min) || (!is.null(scale_max) && max(answers[, reverse]) > scale_max))
      stop("ข้อที่กลับคะแนนมีคำตอบอยู่นอกช่วงคะแนนที่ระบุ กรุณาตรวจสอบคะแนนต่ำสุดและสูงสุดของแบบวัด", call. = FALSE)
  }

  computed <- reliability_compute(data, variables, reverse, scale_min, scale_max,
    omega = isTRUE(scale_omega), item_omega = isTRUE(item_omega))
  labels <- ifelse(variables %in% reverse, paste0(variables, " (R)"), variables)
  coefficient <- function(x) {
    digits <- display_digits("other")
    ifelse(is.finite(x), format_fixed(x, if (is.na(digits)) 3L else digits), "—")
  }
  cells <- function(x, kind) vapply(x, format_stat, "", kind = kind, USE.NAMES = FALSE)
  frame <- function(first, columns) data.frame(c(first, columns), check.names = FALSE, stringsAsFactors = FALSE)

  scale <- computed$scale
  scale_columns <- c(
    if (isTRUE(scale_alpha)) list(`Cronbach's α` = coefficient(scale$alpha)),
    if (isTRUE(scale_omega)) list(`McDonald's ω` = coefficient(scale$omega)),
    if (isTRUE(scale_mean)) list(`ค่าเฉลี่ย` = cells(scale$mean, "mean")),
    if (isTRUE(scale_sd)) list(`S.D.` = cells(scale$sd, "sd")))
  item <- computed$item_statistics
  item_columns <- c(
    if (isTRUE(item_mean)) list(`ค่าเฉลี่ย` = cells(item$mean, "mean")),
    if (isTRUE(item_sd)) list(`S.D.` = cells(item$sd, "sd")),
    if (isTRUE(item_rest)) list(`สหสัมพันธ์กับข้ออื่นรวม (Item-rest)` = coefficient(item$item_rest)),
    if (isTRUE(item_alpha)) list(`α เมื่อตัดข้อนี้` = coefficient(item$alpha_if_dropped)),
    if (isTRUE(item_omega)) list(`ω เมื่อตัดข้อนี้` = coefficient(item$omega_if_dropped)))
  tables <- list()
  if (length(scale_columns)) tables[[1L]] <- list(title = "ความเชื่อมั่นของแบบวัดทั้งฉบับ (Scale reliability)",
    data = frame(list(`แบบวัด` = "ทั้งฉบับ", `จำนวนข้อ` = as.character(length(variables)), n = as.character(computed$used)), scale_columns))
  if (length(item_columns)) tables[[length(tables) + 1L]] <- list(title = "สถิติรายข้อ (Item reliability)",
    data = frame(list(`ข้อคำถาม` = labels), item_columns))
  if (!length(tables)) tables[[1L]] <- list(title = "ข้อมูลที่ใช้",
    data = frame(list(`แบบวัด` = "ทั้งฉบับ", `จำนวนข้อ` = as.character(length(variables)), n = as.character(computed$used)), list()))

  # One full table for the CSV in the analysis bundle, whatever is ticked on screen.
  full <- data.frame(item = c("scale", labels), n = computed$used, mean = c(scale$mean, item$mean), sd = c(scale$sd, item$sd),
    item_rest = c(NA, item$item_rest), alpha = c(scale$alpha, item$alpha_if_dropped))
  if (isTRUE(scale_omega) || isTRUE(item_omega)) full$omega <- c(scale$omega, item$omega_if_dropped)
  names(full) <- sub("^(alpha|omega)$", "\\1 (item rows: if dropped)", names(full))

  negative <- variables[is.finite(item$item_rest) & item$item_rest < 0]
  notes <- c(
    if (length(reverse)) paste0("(R) คือข้อที่กลับคะแนนแล้ว โดยคะแนนใหม่ = ", format(computed$low + computed$high), " − คะแนนเดิม",
      if (is.null(scale_min) || is.null(scale_max)) paste0(" (ใช้ช่วงคะแนน ", format(computed$low), "–", format(computed$high),
        " ตามคำตอบที่พบจริง หากแบบวัดมีช่วงกว้างกว่านี้ กรุณาระบุคะแนนต่ำสุดและสูงสุดเอง)")),
    if (length(negative)) paste0("พบข้อที่สัมพันธ์ทางลบกับข้ออื่นรวมกัน (อาจเป็นข้อความเชิงลบที่ต้องกลับคะแนน กรุณาตรวจสอบ): ",
      paste(negative, collapse = ", ")),
    if (length(variables) == 2L && (isTRUE(item_alpha) || isTRUE(item_omega)))
      "มีข้อคำถาม 2 ข้อ จึงไม่มีค่าเมื่อตัดข้อ (—)")

  result_outputs <- list(`Scale statistics` = if (isTRUE(scale_omega)) scale else scale[c("alpha", "mean", "sd")],
    `Item statistics` = if (isTRUE(item_omega)) item else item[names(item) != "omega_if_dropped"],
    `Inter-item correlations (Pearson)` = computed$correlations)
  list(
    table = full, tables = tables, note = paste(notes, collapse = "\n"),
    diagnostics = paste0("ใช้ข้อมูลผู้ตอบที่ตอบครบทุกข้อ ", computed$used, " แถว",
      if (computed$excluded) paste0(" (ตัดแถวที่มีค่าสูญหายออก ", computed$excluded, " แถว)")),
    methodology = unname(METHODOLOGY[["reliability"]]),
    raw_sections = list(list(label = "Reliability analysis",
      details = paste0("Items: ", length(variables), "; complete rows: ", computed$used, "; excluded rows: ", computed$excluded,
        if (length(reverse)) paste0("; reversed: ", paste(reverse, collapse = ", "))),
      outputs = result_outputs)),
    rel_items = variables, rel_labels = labels, rel_reverse = reverse, rel_low = computed$low, rel_high = computed$high,
    rel_correlations = computed$correlations, rel_heatmap = isTRUE(heatmap))
}

# Formula of a saved score, in the same language as "คำนวณตัวแปร". Plain arithmetic on purpose: a
# respondent who skipped an item gets an empty score, like the rows used for the coefficients.
reliability_score_formula <- function(result, kind) {
  name <- function(x) restore_printed(paste(deparse(as.name(x), backtick = TRUE), collapse = ""))
  terms <- vapply(result$rel_items, function(item) if (item %in% result$rel_reverse)
    paste0("(", format(result$rel_low + result$rel_high, digits = 15), " - ", name(item), ")") else name(item), "")
  total <- paste(terms, collapse = " + ")
  if (identical(kind, "mean")) paste0("(", total, ") / ", length(terms)) else total
}
