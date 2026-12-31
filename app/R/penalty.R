# Penalty analysis for Just-About-Right (JAR) data.
# Codes: 1 = too little, 2 = JAR, 3 = too much; 5-point scales are collapsed to these (jar_tests.R).
#
# The numeric core follows SensoMineR::JAR():
#   * mean drop = mean overall liking of the JAR group - mean of the non-JAR group, estimated
#     from ALL products together (model 1: one linear model per attribute, JAR as reference;
#     model 2: one model with every attribute, the product and the consumer);
#   * % of consumers is computed within each product;
#   * weighted penalty = mean drop x % of consumers / 100.
# penalty_compute() and the plotting functions use only base R so they can be pasted into the
# exported standalone script unchanged.

PENALTY_MAX_PLOTS <- 12L
PENALTY_MODELS <- c("แบบจำลอง 1: แยกรายตัวแปร JAR" = "1",
  "แบบจำลอง 2: ปรับด้วยตัวแปร JAR อื่น ผลิตภัณฑ์ และผู้บริโภค" = "2")

# Label inputs are keyed by the column name, so choosing or removing columns never shifts them.
penalty_input_id <- function(kind, column) paste0("penalty_", kind, "_", paste(utf8ToInt(column), collapse = "x"))

penalty_compute <- function(consumer, product, overall, jar, low = NULL, high = NULL,
                            model = "1", alpha = 0.05, pct_threshold = 20, drop_threshold = 1) {
  consumer <- as.character(consumer)
  product <- as.character(product)
  attributes <- names(jar)
  products <- unique(product[!is.na(product) & nzchar(product)])
  usable <- !is.na(product) & nzchar(product) & is.finite(overall)
  empty <- data.frame(code = c(1, 3), drop = NA_real_, se = NA_real_, p = NA_real_)
  level_order <- function(code) c(2, 1, 3)[c(2, 1, 3) %in% code]

  coefficients <- stats::setNames(rep(list(empty), length(attributes)), attributes)
  if (identical(as.character(model), "2")) {
    complete <- usable
    for (a in attributes) complete <- complete & !is.na(jar[[a]])
    d <- data.frame(overall = overall[complete], product = factor(product[complete]),
      consumer = factor(consumer[complete]))
    terms <- character()
    for (i in seq_along(attributes)) {
      code <- jar[[attributes[i]]][complete]
      if (length(unique(code)) >= 2L && 2 %in% code) {
        d[[paste0("J", i, "_")]] <- factor(code, levels = level_order(code))
        terms <- c(terms, paste0("J", i, "_"))
      }
    }
    if (nlevels(d$product) >= 2L) terms <- c(terms, "product")
    if (nlevels(d$consumer) >= 2L) terms <- c(terms, "consumer")
    if (length(terms) && nrow(d)) {
      fit <- tryCatch(stats::lm(stats::reformulate(terms, "overall"), data = d), error = function(e) NULL)
      table <- if (!is.null(fit)) suppressWarnings(summary(fit)$coefficients) else NULL
      if (!is.null(table)) for (i in seq_along(attributes)) {
        out <- empty
        for (k in c(1, 3)) {
          name <- paste0("J", i, "_", k)
          if (name %in% rownames(table)) {
            out$drop[out$code == k] <- -table[name, 1]
            out$se[out$code == k] <- table[name, 2]
            out$p[out$code == k] <- table[name, 4]
          }
        }
        coefficients[[i]] <- out
      }
    }
  } else {
    for (a in attributes) {
      keep <- usable & !is.na(jar[[a]])
      code <- jar[[a]][keep]
      out <- empty
      if (2 %in% code && length(unique(code)) >= 2L) {
        group <- factor(code, levels = level_order(code))
        fit <- stats::lm(overall[keep] ~ group)
        table <- suppressWarnings(summary(fit)$coefficients)
        for (k in c(1, 3)) {
          name <- paste0("group", k)
          if (name %in% rownames(table)) {
            out$drop[out$code == k] <- -table[name, 1]
            out$se[out$code == k] <- table[name, 2]
            out$p[out$code == k] <- table[name, 4]
          }
        }
      }
      coefficients[[a]] <- out
    }
  }

  pick <- function(values, attribute, default) {
    value <- if (!is.null(values) && attribute %in% names(values)) values[[attribute]] else ""
    if (is.na(value) || !nzchar(trimws(value))) default else trimws(value)
  }
  penalty <- frequency <- list()
  for (p in products) {
    in_product <- usable & product == p
    for (a in attributes) {
      code <- jar[[a]][in_product]
      code <- code[!is.na(code)]
      total <- length(code)
      for (k in 1:3) {
        n <- sum(code == k)
        frequency[[length(frequency) + 1L]] <- data.frame(product = p, attribute = a, code = k,
          n = n, total = total, pct = if (total) 100 * n / total else NA_real_)
      }
      for (k in c(1, 3)) {
        n <- sum(code == k)
        pct <- if (total) 100 * n / total else NA_real_
        fit <- coefficients[[a]]
        i <- fit$code == k
        label <- if (k == 1) pick(low, a, paste0(a, " (น้อยไป)")) else pick(high, a, paste0(a, " (มากไป)"))
        drop <- fit$drop[i]
        penalty[[length(penalty) + 1L]] <- data.frame(product = p, attribute = a, code = k, label = label,
          n = n, total = total, pct = pct, drop = drop, se = fit$se[i], p = fit$p[i],
          weighted = drop * pct / 100, stringsAsFactors = FALSE)
      }
    }
  }
  penalty <- do.call(rbind, penalty)
  frequency <- do.call(rbind, frequency)
  significant <- !is.na(penalty$p) & penalty$p < alpha
  critical <- !is.na(penalty$pct) & penalty$pct >= pct_threshold
  large <- !is.na(penalty$drop) & penalty$drop >= drop_threshold
  penalty$significant <- significant
  penalty$status <- ifelse(is.na(penalty$drop), "ประเมินไม่ได้",
    ifelse(!critical, "ต่ำกว่าเกณฑ์สัดส่วนผู้บริโภค",
      ifelse(large & significant, "ควรปรับปรุง", "ถึงเกณฑ์สัดส่วน แต่ผลกระทบยังไม่ชัดเจน")))
  rownames(penalty) <- rownames(frequency) <- NULL
  list(penalty = penalty, frequency = frequency, products = products, attributes = attributes)
}

# One mean-drop plot per product: x = % of consumers (that product), y = mean drop (all products).
plot_penalty_drop <- function(penalty, product_name, pct_threshold = 20, drop_threshold = 1) {
  d <- penalty[penalty$product == product_name, , drop = FALSE]
  colors <- c(`1` = "#2F6FA8", `3` = "#D8683C")
  # The legend gets its own strip below the plot so it can never overlap the axis.
  graphics::layout(matrix(c(1, 2), nrow = 2), heights = c(1, 0.17))
  op <- graphics::par(mar = c(4.4, 4.6, 3.8, 1.6))
  on.exit({ graphics::par(op); graphics::layout(1) }, add = TRUE)
  finite <- d[is.finite(d$pct) & is.finite(d$drop), , drop = FALSE]
  x_max <- max(c(pct_threshold * 1.6, finite$pct, 30), na.rm = TRUE) * 1.15
  y_range <- range(c(0, drop_threshold * 1.3, finite$drop), na.rm = TRUE)
  y_pad <- 0.14 * diff(y_range)
  # xaxs = "i": the % axis starts exactly at 0 (no default 4% padding below zero).
  graphics::plot(NA, xlim = c(0, x_max), ylim = c(y_range[1] - y_pad, y_range[2] + y_pad), xaxs = "i",
    xlab = "สัดส่วนผู้บริโภค (%)", ylab = "Mean drop", las = 1,
    main = paste0("Mean drop plot — ", product_name))
  usr <- graphics::par("usr")
  graphics::rect(pct_threshold, drop_threshold, usr[2], usr[4], col = "#D8683C14", border = NA)
  graphics::abline(h = 0, col = "grey75")
  graphics::abline(h = drop_threshold, lty = 2, col = "#C0392B")
  graphics::abline(v = pct_threshold, lty = 2, col = "#C0392B")
  graphics::mtext(paste0("เส้นประ: ", format(pct_threshold), "% ของผู้บริโภค และ mean drop = ", format(drop_threshold)),
    side = 3, line = 0.3, cex = 0.8, col = "grey35")
  if (nrow(finite)) {
    graphics::points(finite$pct, finite$drop, pch = ifelse(finite$significant, 19, 1),
      col = colors[as.character(finite$code)], cex = 1.5, lwd = 2)
    # Greedy label placement: try right, left, above, below; keep the first spot that is free.
    cex_label <- 0.8
    w <- graphics::strwidth(finite$label, cex = cex_label)
    h <- graphics::strheight("Ag", cex = cex_label)
    ox <- 0.016 * diff(usr[1:2]); oy <- 0.03 * diff(usr[3:4])
    box <- function(i, pos) {
      x <- finite$pct[i]; y <- finite$drop[i]
      switch(as.character(pos),
        `4` = c(x + ox, y - h / 2, x + ox + w[i], y + h / 2),
        `2` = c(x - ox - w[i], y - h / 2, x - ox, y + h / 2),
        `3` = c(x - w[i] / 2, y + oy, x + w[i] / 2, y + oy + h),
        `1` = c(x - w[i] / 2, y - oy - h, x + w[i] / 2, y - oy))
    }
    clash <- function(a, b) a[1] < b[3] && a[3] > b[1] && a[2] < b[4] && a[4] > b[2]
    taken <- lapply(seq_len(nrow(finite)), function(i)
      c(finite$pct[i] - ox / 2, finite$drop[i] - oy / 2, finite$pct[i] + ox / 2, finite$drop[i] + oy / 2))
    for (i in order(finite$pct)) {
      chosen <- 4
      for (pos in c(4, 2, 3, 1)) {
        b <- box(i, pos)
        inside <- b[1] >= usr[1] && b[3] <= usr[2] && b[2] >= usr[3] && b[4] <= usr[4]
        if (inside && !any(vapply(taken[-i], clash, logical(1), b = b))) { chosen <- pos; break }
      }
      taken[[i]] <- box(i, chosen)
      graphics::text(finite$pct[i], finite$drop[i], labels = finite$label[i], pos = chosen,
        cex = cex_label, offset = 0.6, col = colors[as.character(finite$code[i])])
    }
  }
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::legend("center", bty = "n", cex = 0.9, ncol = 2,
    legend = c("น้อยเกินไป (รหัส 1)", "มากเกินไป (รหัส 3)", "ต่างจาก JAR อย่างมีนัยสำคัญ", "ไม่มีนัยสำคัญ"),
    col = c(colors[["1"]], colors[["3"]], "grey30", "grey30"), pch = c(15, 15, 19, 1))
  invisible(NULL)
}

# One stacked bar per product inside a panel per JAR attribute (percent of consumers).
plot_penalty_stacked <- function(frequency, products, attributes) {
  colors <- c("#2F6FA8", "#C9D0D6", "#D8683C")
  n_panels <- length(attributes)
  columns <- if (n_panels > 1L) 2L else 1L
  rows <- ceiling(n_panels / columns)
  op <- graphics::par(mfrow = c(rows, columns), mar = c(4.8, 5.2, 2.6, 1), oma = c(3.6, 0, 0.5, 0))
  on.exit(graphics::par(op), add = TRUE)
  for (a in attributes) {
    m <- vapply(products, function(p) {
      d <- frequency[frequency$product == p & frequency$attribute == a, , drop = FALSE]
      d$pct[match(1:3, d$code)]
    }, numeric(3))
    m[is.na(m)] <- 0
    # barplot draws the first column at the bottom; reverse so the first product is on top.
    m <- m[, rev(seq_len(ncol(m))), drop = FALSE]
    mid <- graphics::barplot(m, horiz = TRUE, col = colors, border = "white", xlim = c(0, 100),
      names.arg = rev(products), las = 1, main = a, xlab = "ร้อยละของผู้บริโภค (%)")
    left <- 0
    for (k in 1:3) {
      value <- m[k, ]
      show <- value >= 7
      if (any(show)) graphics::text(left[show] + value[show] / 2, mid[show],
        labels = paste0(round(value[show]), "%"), col = if (k == 2) "grey15" else "white", cex = 0.85)
      left <- left + value
    }
  }
  graphics::par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  graphics::plot(0, 0, type = "n", axes = FALSE, xlab = "", ylab = "")
  graphics::legend("bottom", horiz = TRUE, bty = "n", fill = colors, border = NA, cex = 0.95,
    legend = c("น้อยเกินไป", "JAR", "มากเกินไป"), inset = 0.01)
  invisible(NULL)
}

penalty_stacked_height <- function(n_products, n_attributes) {
  panels <- ceiling(n_attributes / 2)
  max(4.5, panels * (0.55 * n_products + 1.5) + 0.8)
}

penalty_analysis <- function(data, panelist, product, overall, jar, low = NULL, high = NULL,
                             pct = 20, drop = 1, alpha = 0.05, model = "1", scale = "3",
                             basis = "pooled", direction = FALSE, between = FALSE, pairwise = TRUE) {
  scale <- as.character(scale); basis <- as.character(basis)
  direction <- isTRUE(direction); between <- isTRUE(between); pairwise <- isTRUE(pairwise)
  chosen <- c(panelist, product, overall, jar)
  absent <- setdiff(chosen, names(data))
  if (length(absent)) stop("ไม่พบคอลัมน์: ", paste(absent, collapse = ", "), call. = FALSE)
  if (anyDuplicated(chosen)) stop("แต่ละช่องต้องเลือกคอลัมน์ที่ไม่ซ้ำกัน", call. = FALSE)
  pct <- suppressWarnings(as.numeric(pct)); drop <- suppressWarnings(as.numeric(drop))
  alpha <- suppressWarnings(as.numeric(alpha))
  if (length(pct) != 1L || is.na(pct) || pct < 0 || pct > 100)
    stop("เกณฑ์สัดส่วนผู้บริโภคต้องอยู่ระหว่าง 0–100", call. = FALSE)
  if (length(drop) != 1L || is.na(drop) || drop < 0) stop("เกณฑ์ mean drop ต้องไม่ติดลบ", call. = FALSE)
  if (length(alpha) != 1L || is.na(alpha) || alpha <= 0 || alpha >= 1)
    stop("ระดับนัยสำคัญต้องอยู่ระหว่าง 0 ถึง 1", call. = FALSE)
  if (!model %in% c("1", "2")) stop("ไม่รู้จักแบบจำลองที่เลือก", call. = FALSE)
  if (!scale %in% c("3", "5")) stop("สเกล JAR ต้องเป็น 3 หรือ 5 ระดับ", call. = FALSE)
  if (!basis %in% c("pooled", "product")) stop("ไม่รู้จักวิธีคำนวณ mean drop ที่เลือก", call. = FALSE)
  if (basis == "product" && model != "1") stop("Mean drop แยกแต่ละผลิตภัณฑ์ใช้ได้กับแบบจำลอง 1 เท่านั้น", call. = FALSE)
  if (!is.numeric(data[[overall]]))
    stop("คอลัมน์ความชอบโดยรวม '", overall, "' ต้องเป็นตัวเลข", call. = FALSE)

  codes <- list()
  for (column in jar) {
    values <- data[[column]]
    if (!is.numeric(values))
      stop("คอลัมน์ JAR '", column, "' ต้องเป็นรหัสตัวเลข 1–", scale, "", call. = FALSE)
    outside <- sort(unique(values[!is.na(values) & !values %in% seq_len(as.integer(scale))]))
    if (length(outside)) stop("คอลัมน์ JAR '", column, "' มีค่านอกเหนือ 1–", scale, ": ",
      paste(utils::head(outside, 5), collapse = ", "),
      if (scale == "3" && all(outside %in% 4:5))
        " · ถ้าไฟล์ใช้สเกล 5 ระดับ ให้เลือก “5 ระดับ” ที่ช่อง สเกล JAR ในไฟล์", call. = FALSE)
    codes[[column]] <- if (scale == "5") jar_collapse5(values) else values
  }

  computed <- penalty_compute(data[[panelist]], data[[product]], data[[overall]], codes,
    low = low, high = high, model = model, alpha = alpha, pct_threshold = pct, drop_threshold = drop)
  if (basis == "product") computed$penalty <- penalty_by_product(data[[panelist]], data[[product]], data[[overall]], codes,
    low = low, high = high, alpha = alpha, pct_threshold = pct, drop_threshold = drop)
  pen <- computed$penalty
  freq <- computed$frequency

  pct_digits <- display_digits("percent")
  mean_drop <- function(x) vapply(x, format_stat, character(1), kind = "mean")
  other <- function(x) vapply(x, format_stat, character(1), kind = "other")
  p_text <- vapply(pen$p, format_p, character(1))
  drop_text <- paste0(mean_drop(pen$drop), ifelse(pen$significant, "*", ""))
  table <- data.frame(
    `ผลิตภัณฑ์` = pen$product, `คุณลักษณะ` = pen$attribute, `ระดับ` = pen$label,
    `ผู้บริโภค (n)` = pen$n,
    `ผู้บริโภค (%)` = format_fixed(pen$pct, pct_digits),
    `Mean drop` = drop_text, `S.E.` = other(pen$se), `p-value` = p_text,
    `Weighted penalty` = other(pen$weighted), `ข้อสรุป` = pen$status,
    check.names = FALSE, stringsAsFactors = FALSE)

  cell <- function(product_name, attribute, code) {
    row <- freq[freq$product == product_name & freq$attribute == attribute & freq$code == code, ]
    paste0(row$n, " (", format_fixed(row$pct, pct_digits), "%)")
  }
  combos <- unique(freq[c("product", "attribute")])
  frequency_table <- data.frame(
    `ผลิตภัณฑ์` = combos$product, `คุณลักษณะ` = combos$attribute,
    `น้อยเกินไป (1)` = mapply(cell, combos$product, combos$attribute, 1),
    `JAR (2)` = mapply(cell, combos$product, combos$attribute, 2),
    `มากเกินไป (3)` = mapply(cell, combos$product, combos$attribute, 3),
    `รวม (n)` = vapply(seq_len(nrow(combos)), function(i)
      freq$total[freq$product == combos$product[i] & freq$attribute == combos$attribute[i]][1], numeric(1)),
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL)

  duplicate_pairs <- sum(duplicated(paste(data[[panelist]], data[[product]])) &
    !is.na(data[[product]]))
  dropped <- sum(is.na(data[[product]]) | !is.finite(data[[overall]]))
  notes <- c(
    paste0(if (basis == "product") "Mean drop คำนวณแยกแต่ละผลิตภัณฑ์ (" else "Mean drop คำนวณจากข้อมูลทุกผลิตภัณฑ์รวมกัน (", if (identical(model, "1"))
      "แบบจำลอง 1: ถดถอยความชอบโดยรวมต่อรหัส JAR ของแต่ละตัวแปร" else
      "แบบจำลอง 2: ปรับด้วยตัวแปร JAR อื่น ผลิตภัณฑ์ และผู้บริโภค",
      ") ส่วนร้อยละของผู้บริโภคคำนวณแยกตามผลิตภัณฑ์; Weighted penalty = Mean drop × ร้อยละ / 100"),
    paste0("* ต่างจากกลุ่ม JAR อย่างมีนัยสำคัญที่ระดับ ", format(alpha),
      "; เกณฑ์ ‘ควรปรับปรุง’ = ผู้บริโภค ≥ ", format(pct), "% และ mean drop ≥ ", format(drop)))
  diagnostics <- c(
    if (duplicate_pairs) paste0("พบผู้บริโภคที่มีหลายแถวในผลิตภัณฑ์เดียวกัน ", duplicate_pairs,
      " แถว กรุณาตรวจสอบคอลัมน์ผู้บริโภคและผลิตภัณฑ์"),
    if (dropped) paste0("ตัดแถวที่ไม่มีผลิตภัณฑ์หรือความชอบโดยรวม ", dropped, " แถว"))

  tables <- list(
    list(title = if (basis == "product") "Penalty analysis (mean drop แยกแต่ละผลิตภัณฑ์)" else
      "Penalty analysis (mean drop รวมทุกผลิตภัณฑ์)", data = table),
    list(title = "ความถี่ของแต่ละระดับ JAR", data = frequency_table))
  add_table <- function(title, data) tables[[length(tables) + 1L]] <<- list(title = title, data = data)
  extra_raw <- list()
  if (scale == "5") {
    notes <- c(notes, "สเกล JAR 5 ระดับรวมเป็น 3 ระดับก่อนวิเคราะห์: 1–2 = น้อยไป, 3 = พอดี, 4–5 = มากไป")
    if (!any(unlist(lapply(jar, function(column) data[[column]])) %in% 4:5)) diagnostics <- c(diagnostics,
      "เลือกสเกล 5 ระดับ แต่ไม่พบรหัส 4 หรือ 5 ในข้อมูล กรุณาตรวจสอบว่าไฟล์ใช้สเกล 3 ระดับหรือไม่")
  }
  if (direction) {
    sides <- jar_direction(data[[product]], data[[overall]], codes, alpha)
    add_table("ควรปรับไปทางไหน: “น้อยไป” เทียบกับ “มากไป” (Sign test)", jar_direction_table(sides, pct, pct_digits))
    notes <- c(notes, paste0("Sign test (exact binomial) ใช้เฉพาะผู้ที่ตอบน้อยไปหรือมากไป; ส่วนต่าง = มากไป − น้อยไป; ",
      "* สองฝั่งต่างกันอย่างมีนัยสำคัญที่ระดับ ", format(alpha), "; ค่า p ไม่ได้ปรับสำหรับการทดสอบหลายครั้ง"))
    extra_raw <- c(extra_raw, list(raw_section("Too little vs too much (exact sign test)",
      "Within product; JAR answers are left out of the test. p-values are not adjusted.", outputs = list(`Sign test` = sides))))
  }
  if (between) {
    same <- jar_between(data[[panelist]], data[[product]], data[[overall]], codes, alpha, pairwise)
    if (same$repeated) diagnostics <- c(diagnostics,
      "คำนวณ Cochran's Q ไม่ได้ เพราะมีผู้บริโภคที่มีหลายแถวในผลิตภัณฑ์เดียวกัน")
    else if (length(same$products) < 2L) diagnostics <- c(diagnostics,
      "คำนวณ Cochran's Q ไม่ได้ เพราะต้องมีอย่างน้อย 2 ผลิตภัณฑ์")
    if (!is.null(same$tests)) {
      add_table("ผลิตภัณฑ์ไหนพอดีกว่า: ร้อยละที่ตอบ “พอดี” (Cochran's Q)", jar_between_table(same$tests, alpha, pct_digits))
      notes <- c(notes, paste0("Cochran's Q ใช้เฉพาะผู้บริโภคที่ตอบครบทุกผลิตภัณฑ์ในคุณลักษณะนั้น ร้อยละจึงอาจต่างจากตารางความถี่; ",
        "* สัดส่วนต่างกันอย่างมีนัยสำคัญที่ระดับ ", format(alpha)),
        if (any(same$tests$exact)) "† ค่า p แบบแม่นยำ (exact) ใช้เมื่อมี 2 ผลิตภัณฑ์หรือข้อมูลน้อย")
      lost <- same$tests[same$tests$dropped > 0, ]
      if (nrow(lost)) diagnostics <- c(diagnostics, paste0("Cochran's Q ไม่รวมผู้บริโภคที่ตอบไม่ครบทุกผลิตภัณฑ์: ",
        paste0(lost$attribute, " ", lost$dropped, " คน", collapse = ", ")))
      extra_raw <- c(extra_raw, list(raw_section("JAR between products (Cochran's Q)",
        "Consumers with an answer for every product only. Pairwise: exact McNemar, Holm-adjusted within attribute.",
        outputs = c(list(`Cochran's Q` = same$tests), if (!is.null(same$pairs)) list(`Pairwise McNemar` = same$pairs)))))
    }
    if (!is.null(same$pairs)) {
      add_table("เทียบรายคู่: ร้อยละที่ตอบ “พอดี” (McNemar แบบแม่นยำ)", jar_pairs_table(same$pairs, alpha, pct_digits))
      notes <- c(notes, "รายคู่: ส่วนต่าง = ตัวแรก − ตัวหลัง; แสดงเฉพาะคุณลักษณะที่ Q มีนัยสำคัญ และปรับค่า p แบบ Holm ภายในแต่ละคุณลักษณะ")
    }
  }

  raw_penalty <- pen[c("product", "attribute", "code", "n", "total", "pct", "drop", "se", "p", "weighted")]
  raw_frequency <- freq
  list(
    table = table,
    tables = tables,
    raw_sections = c(list(
      raw_section("Penalty analysis (mean drop)", c(
        paste0("Overall liking: ", overall, "; consumers: ", panelist, "; products: ", product),
        paste0("JAR columns: ", paste(jar, collapse = ", "), " (", if (scale == "5") "5-point, collapsed: 1-2 = too little, 3 = JAR, 4-5 = too much)" else "1 = too little, 2 = JAR, 3 = too much)"),
        paste0("Model: ", model, "; thresholds: ", pct, "% consumers, mean drop ", drop, "; alpha = ", alpha),
        if (basis == "product") "Mean drop and % of consumers within each product." else
          "Method follows SensoMineR::JAR(): mean drop from all products, % of consumers within product."),
        outputs = list(`Mean drop and weighted penalty` = raw_penalty)),
      raw_section("JAR frequency by product", c(paste0("Rows used: ", sum(is.finite(data[[overall]])))),
        outputs = list(Frequency = raw_frequency))), extra_raw),
    note = paste(notes, collapse = "\n"),
    methodology = penalty_methodology(scale, basis, model, direction, between, pairwise),
    diagnostics = if (length(diagnostics)) paste(diagnostics, collapse = "; ") else NULL,
    visualizations = character(),
    penalty_numeric = pen,
    frequency_numeric = freq,
    products = computed$products,
    attributes = computed$attributes,
    pct_threshold = pct,
    drop_threshold = drop,
    alpha = alpha
  )
}

# PNG devices differ by platform (cairo on Linux/Windows, quartz on macOS); use the first that opens.
penalty_png <- function(file, width, height, draw, res = 200) {
  # ragg (when installed, as Shiny prefers it too) renders Thai text with system fonts everywhere.
  if (requireNamespace("ragg", quietly = TRUE)) {
    ok <- tryCatch({
      ragg::agg_png(file, width = width, height = height, units = "in", res = res)
      TRUE
    }, error = function(e) FALSE)
    if (ok) {
      drawn <- tryCatch({ draw(); TRUE }, error = function(e) e)
      grDevices::dev.off()
      if (!isTRUE(drawn)) stop(drawn)
      if (file.exists(file) && file.size(file) > 0) return(invisible(file))
    }
  }
  for (type in unique(c("cairo", "quartz", "Xlib"))) {
    opened <- tryCatch({
      if (identical(type, "quartz")) {
        # macOS default font has no Thai glyphs; Thonburi ships with the system.
        suppressWarnings(grDevices::png(file, width = width, height = height, units = "in", res = res,
          type = "quartz", family = "Thonburi"))
      } else {
        suppressWarnings(grDevices::png(file, width = width, height = height, units = "in", res = res, type = type))
      }
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!opened) next
    drawn <- tryCatch({ draw(); TRUE }, error = function(e) e)
    grDevices::dev.off()
    if (!isTRUE(drawn)) stop(drawn)
    if (file.exists(file) && file.size(file) > 0) return(invisible(file))
  }
  stop("ไม่สามารถสร้างไฟล์ภาพ PNG บนเครื่องนี้ได้", call. = FALSE)
}
# Plot size in inches and resolution in dpi, clamped to sensible limits.
penalty_plot_size <- function(width = 7, height = 5.2, dpi = 200) {
  clamp <- function(value, default, low, high) {
    value <- suppressWarnings(as.numeric(value))
    if (length(value) != 1L || is.na(value)) default else min(high, max(low, value))
  }
  list(width = clamp(width, 7, 3, 14), height = clamp(height, 5.2, 3, 12), dpi = clamp(dpi, 200, 72, 600))
}
penalty_plot_files <- function(result, directory, size = penalty_plot_size()) {
  files <- character()
  for (product_name in result$products) {
    safe <- gsub("[^A-Za-z0-9ก-๙_.-]+", "_", product_name)
    path <- file.path(directory, paste0("mean-drop-", safe, ".png"))
    penalty_png(path, size$width, size$height, function() plot_penalty_drop(result$penalty_numeric,
      product_name, result$pct_threshold, result$drop_threshold), res = size$dpi)
    files[[product_name]] <- path
  }
  stacked <- file.path(directory, "stacked-bar-jar.png")
  penalty_png(stacked, size$width, penalty_stacked_height(length(result$products), length(result$attributes)),
    function() plot_penalty_stacked(result$frequency_numeric, result$products, result$attributes), res = size$dpi)
  list(drop = files, stacked = stacked)
}
