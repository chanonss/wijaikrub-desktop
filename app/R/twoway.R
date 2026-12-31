# Two-way (full factorial) ANOVA: factor A x factor B with interaction, optional block.
#
#  * Sums of squares are Type III (sum-to-zero contrasts, each term adjusted for all others). With
#    equal cell sizes they equal the sequential (Type I) values used by the other ANOVA methods.
#  * Post hoc letters (DMRT / LSD / HSD via agricolae) use the full model's error term:
#      interaction significant     -> letters on the A x B cell means (main-effect letters withheld);
#      interaction not significant -> letters on the main effects that are themselves significant.
#  * Residual checks: Shapiro-Wilk, and Levene's test (median-centred) across the cells.
# twoway_compute() and plot_twoway_interaction() use base R + agricolae only, so they can be pasted
# unchanged into the exported standalone script.

TWOWAY_MAX_PLOTS <- 12L

twoway_compute <- function(data, outcomes, factor_a, factor_b, block = NULL, posthoc = "DMRT", alpha = 0.05) {
  block <- if (length(block) && !is.na(block[1]) && nzchar(block[1])) block[1] else NULL
  if (!requireNamespace("agricolae", quietly = TRUE)) stop("ต้องติดตั้งแพ็กเกจ agricolae ก่อนทำ post hoc", call. = FALSE)
  results <- list()
  for (outcome in outcomes) {
    columns <- c(outcome, factor_a, factor_b, block)
    keep <- stats::complete.cases(data[columns])
    d <- data[keep, columns, drop = FALSE]
    if (nrow(d) < 4L) stop("ตัวแปร ", outcome, " มีข้อมูลสมบูรณ์ไม่เพียงพอ (เหลือ ", nrow(d), " แถว)", call. = FALSE)
    frame <- data.frame(.response = d[[outcome]], .a = droplevels(as.factor(d[[factor_a]])),
      .b = droplevels(as.factor(d[[factor_b]])))
    if (!is.null(block)) frame$.block <- droplevels(as.factor(d[[block]]))
    if (nlevels(frame$.a) < 2L || nlevels(frame$.b) < 2L)
      stop("ตัวแปร ", outcome, ": ปัจจัยแต่ละตัวต้องมีอย่างน้อย 2 ระดับหลังตัดค่าสูญหาย", call. = FALSE)
    if (!is.null(block) && nlevels(frame$.block) < 2L) stop("ตัวแปรบล็อกต้องมีอย่างน้อย 2 ระดับ", call. = FALSE)
    if (!all(is.finite(frame$.response))) stop("ตัวแปร ", outcome, " มีค่าอนันต์หรือไม่ใช่ตัวเลข", call. = FALSE)
    if (stats::var(frame$.response) < 1e-12) {
      stop("ตัวแปร ", outcome, " มีค่าเท่ากันทุกแถว ไม่มีความแปรปรวน จึงไม่สามารถวิเคราะห์ได้", call. = FALSE)
    }
    counts <- table(frame$.a, frame$.b)
    if (any(counts == 0L)) {
      empty <- which(counts == 0L, arr.ind = TRUE)
      stop("ตัวแปร ", outcome, ": ไม่มีข้อมูลในชุดสิ่งทดลอง ",
        paste0(rownames(counts)[empty[, 1]], " × ", colnames(counts)[empty[, 2]], collapse = ", "),
        " จึงประมาณปฏิสัมพันธ์ไม่ได้", call. = FALSE)
    }
    frame$.cell <- interaction(frame$.a, frame$.b, sep = " × ", lex.order = TRUE)

    old <- options(contrasts = c("contr.sum", "contr.poly"))
    formula <- if (is.null(block)) .response ~ .a * .b else .response ~ .block + .a * .b
    fit <- stats::lm(formula, data = frame)
    options(old)
    dfe <- stats::df.residual(fit)
    if (dfe < 1L) {
      stop("ตัวแปร ", outcome, ": ข้อมูลไม่เพียงพอสำหรับประมาณความคลาดเคลื่อน ต้องมีข้อมูลซ้ำในแต่ละชุดสิ่งทดลอง",
        call. = FALSE)
    }
    mse <- stats::deviance(fit) / dfe
    marginal <- suppressWarnings(stats::drop1(fit, scope = ~ ., test = "F"))
    term_names <- setdiff(rownames(marginal), "<none>")
    labels <- c(.a = factor_a, .b = factor_b, `.a:.b` = paste0(factor_a, " × ", factor_b),
      .block = if (!is.null(block)) paste0(block, " (บล็อก)") else NA_character_)
    ss <- marginal[term_names, "Sum of Sq"]; df <- marginal[term_names, "Df"]
    ms <- ss / df; f <- ms / mse
    p <- stats::pf(f, df, dfe, lower.tail = FALSE)
    anova <- data.frame(term = term_names, label = unname(labels[term_names]), df = df, ss = ss, ms = ms, f = f, p = p,
      stringsAsFactors = FALSE)
    anova <- rbind(anova,
      data.frame(term = ".error", label = "ความคลาดเคลื่อน (Error)", df = dfe, ss = stats::deviance(fit), ms = mse,
        f = NA_real_, p = NA_real_, stringsAsFactors = FALSE),
      data.frame(term = ".total", label = "รวม (Total)", df = nrow(frame) - 1L,
        ss = sum((frame$.response - mean(frame$.response))^2), ms = NA_real_, f = NA_real_, p = NA_real_,
        stringsAsFactors = FALSE))
    rownames(anova) <- NULL
    p_of <- function(term) { v <- anova$p[anova$term == term]; if (length(v)) v else NA_real_ }
    p_a <- p_of(".a"); p_b <- p_of(".b"); p_ab <- p_of(".a:.b")

    run_posthoc <- function(trt) {
      tested <- switch(posthoc,
        DMRT = agricolae::duncan.test(frame$.response, trt, dfe, mse, alpha = alpha, group = TRUE, console = FALSE),
        LSD = agricolae::LSD.test(frame$.response, trt, dfe, mse, alpha = alpha, group = TRUE, console = FALSE),
        HSD = agricolae::HSD.test(frame$.response, trt, dfe, mse, alpha = alpha, group = TRUE,
          unbalanced = TRUE, console = FALSE),
        stop("ไม่รู้จักวิธี post hoc ที่เลือก", call. = FALSE))
      groups <- tested$groups
      list(letters = stats::setNames(as.character(groups$groups), rownames(groups)), result = tested)
    }
    summarise <- function(values, key) {
      data.frame(level = levels(key), n = as.integer(table(key)),
        mean = as.numeric(tapply(values, key, mean)), sd = as.numeric(tapply(values, key, stats::sd)),
        stringsAsFactors = FALSE)
    }
    main_a <- summarise(frame$.response, frame$.a)
    main_b <- summarise(frame$.response, frame$.b)
    cells <- summarise(frame$.response, frame$.cell)
    cells$a <- rep(levels(frame$.a), each = nlevels(frame$.b))
    cells$b <- rep(levels(frame$.b), times = nlevels(frame$.a))
    cells$se <- cells$sd / sqrt(cells$n)
    main_a$letter <- main_b$letter <- cells$letter <- NA_character_
    posthoc_results <- list()
    interaction_significant <- is.finite(p_ab) && p_ab <= alpha
    use_posthoc <- length(posthoc) == 1L && !is.na(posthoc) && nzchar(posthoc) && !identical(posthoc, "none")
    if (!use_posthoc) {
      # post hoc comparison is optional: ANOVA results are reported without letters
    } else if (interaction_significant) {
      tested <- run_posthoc(frame$.cell)
      cells$letter <- unname(tested$letters[cells$level])
      posthoc_results[["A x B cells"]] <- tested$result
    } else {
      if (is.finite(p_a) && p_a <= alpha) {
        tested <- run_posthoc(frame$.a); main_a$letter <- unname(tested$letters[main_a$level])
        posthoc_results[[paste0("Main effect: ", factor_a)]] <- tested$result
      }
      if (is.finite(p_b) && p_b <= alpha) {
        tested <- run_posthoc(frame$.b); main_b$letter <- unname(tested$letters[main_b$level])
        posthoc_results[[paste0("Main effect: ", factor_b)]] <- tested$result
      }
    }
    residuals <- stats::residuals(fit)
    shapiro <- if (length(residuals) >= 3L && length(residuals) <= 5000L && stats::sd(residuals) > 0)
      stats::shapiro.test(residuals)$p.value else NA_real_
    deviation <- abs(frame$.response - stats::ave(frame$.response, frame$.cell, FUN = stats::median))
    # Two values are always equally far from their median: Levene needs at least three in every cell.
    levene <- if (min(table(droplevels(as.factor(frame$.cell)))) < 3L) NA_real_ else tryCatch({
      table_l <- stats::anova(stats::lm(deviation ~ frame$.cell))
      table_l[["Pr(>F)"]][1]
    }, error = function(e) NA_real_)
    results[[outcome]] <- list(anova = anova, main_a = main_a, main_b = main_b, cells = cells,
      p_a = p_a, p_b = p_b, p_ab = p_ab, shapiro_p = shapiro, levene_p = levene,
      series = split(frame$.response, frame$.cell), n_used = nrow(frame), excluded = sum(!keep), balanced = length(unique(as.integer(counts))) == 1L,
      posthoc = posthoc_results, assumptions = data.frame(
        test = c("Shapiro-Wilk (residuals)", "Levene (median-centred, across cells)"),
        p_value = c(shapiro, levene), stringsAsFactors = FALSE))
  }
  results
}

# Interaction plot: mean of every A x B cell; one line per level of B; bars = +/- standard error.
plot_twoway_interaction <- function(cells, outcome, factor_a, factor_b) {
  b_levels <- unique(cells$b)
  a_levels <- unique(cells$a)
  palette <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000")
  colours <- stats::setNames(rep(palette, length.out = length(b_levels)), b_levels)
  shapes <- stats::setNames(rep(c(16, 17, 15, 18, 1, 2, 0, 5), length.out = length(b_levels)), b_levels)
  graphics::layout(matrix(c(1, 2), nrow = 2), heights = c(1, 0.16))
  op <- graphics::par(mar = c(4.4, 4.6, 3.6, 1.6))
  on.exit({ graphics::par(op); graphics::layout(1) }, add = TRUE)
  upper <- cells$mean + ifelse(is.finite(cells$se), cells$se, 0)
  lower <- cells$mean - ifelse(is.finite(cells$se), cells$se, 0)
  span <- range(c(upper, lower), na.rm = TRUE)
  pad <- 0.12 * diff(span)
  if (!is.finite(pad) || pad == 0) pad <- 1
  graphics::plot(NA, xlim = c(0.6, length(a_levels) + 0.4), ylim = c(span[1] - pad, span[2] + pad), xaxt = "n",
    xlab = factor_a, ylab = paste0("ค่าเฉลี่ย ", outcome), las = 1,
    main = paste0("Interaction plot — ", outcome))
  graphics::axis(1, at = seq_along(a_levels), labels = a_levels)
  graphics::mtext(paste0("เส้นแต่ละเส้น = ระดับของ ", factor_b, " · แถบ = ± S.E."), side = 3, line = 0.2, cex = 0.8, col = "grey35")
  for (level in b_levels) {
    sub <- cells[cells$b == level, , drop = FALSE]
    x <- match(sub$a, a_levels)
    ordering <- order(x)
    x <- x[ordering]; sub <- sub[ordering, , drop = FALSE]
    graphics::lines(x, sub$mean, col = colours[[level]], lwd = 2)
    finite <- is.finite(sub$se) & sub$se > 0
    if (any(finite)) graphics::arrows(x[finite], sub$mean[finite] - sub$se[finite], x[finite], sub$mean[finite] + sub$se[finite],
      angle = 90, code = 3, length = 0.04, col = colours[[level]])
    graphics::points(x, sub$mean, pch = shapes[[level]], col = colours[[level]], cex = 1.4)
    # Letters: above the bar for the highest line at each x position, below the bar for the others,
    # so they never sit on a point, a bar or another line.
    if (any(!is.na(sub$letter))) {
      is_top <- vapply(seq_len(nrow(sub)), function(i)
        sub$mean[i] >= max(cells$mean[cells$a == sub$a[i]], na.rm = TRUE), logical(1))
      spread <- ifelse(is.finite(sub$se), sub$se, 0)
      graphics::text(x, ifelse(is_top, sub$mean + spread, sub$mean - spread), labels = sub$letter,
        pos = ifelse(is_top, 3, 1), offset = 0.5, cex = 0.85, col = colours[[level]], font = 2)
    }
  }
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::legend("center", bty = "n", ncol = min(length(b_levels), 4L),
    legend = b_levels, col = colours[b_levels], pch = shapes[b_levels], lty = 1, lwd = 2,
    title = factor_b, cex = 0.9)
  invisible(NULL)
}

twoway_analysis <- function(data, outcomes, factor_a, factor_b, block = NULL, posthoc = "DMRT", report_table = FALSE, eta = FALSE, partial_eta = FALSE, omega = FALSE) {
  block <- if (length(block) && !is.na(block[1]) && nzchar(block[1])) block[1] else NULL
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  chosen <- c(outcomes, factor_a, factor_b, block)
  absent <- setdiff(chosen, names(data))
  if (length(absent)) stop("ไม่พบคอลัมน์: ", paste(absent, collapse = ", "), call. = FALSE)
  if (anyDuplicated(chosen)) stop("แต่ละช่องต้องเลือกคอลัมน์ที่ไม่ซ้ำกัน", call. = FALSE)
  for (outcome in outcomes) {
    if (!is.numeric(data[[outcome]])) stop("ตัวแปรตาม '", outcome, "' ต้องเป็นตัวเลข", call. = FALSE)
  }
  alpha <- HET_ANALYTICS_ALPHA
  computed <- twoway_compute(data, outcomes, factor_a, factor_b, block, posthoc, alpha)

  fmt <- function(x, kind = "other") vapply(x, function(v) if (is.na(v)) "" else format_stat(v, kind), "")
  anova_rows <- lapply(outcomes, function(outcome) {
    r <- computed[[outcome]]$anova
    p_text <- vapply(r$p, function(v) if (is.na(v)) "" else format_p(v), "")
    f_text <- paste0(fmt(r$f), ifelse(!is.na(r$p) & r$p <= alpha, "*", ""))
    add_anova_effects(data.frame(`ตัวแปรตาม` = outcome, `แหล่งความแปรปรวน` = r$label, df = r$df, SS = fmt(r$ss), MS = fmt(r$ms),
      F = f_text, `p-value` = p_text, check.names = FALSE, stringsAsFactors = FALSE), r$ss, r$df, eta, partial_eta, omega)
  })
  table <- do.call(rbind, anova_rows)

  marker <- function(letter) if (is.na(letter)) "" else superscript_marker(letter)
  mean_rows <- lapply(outcomes, function(outcome) {
    r <- computed[[outcome]]
    one <- function(section, source, key) {
      source <- source
      data.frame(`ตัวแปรตาม` = outcome, `ส่วน` = section, `ระดับ` = key, n = source$n,
        `Mean ± S.D.` = vapply(seq_len(nrow(source)), function(i) {
          paste0(format_stat(source$mean[i], "mean"), " ± ", format_stat(source$sd[i], "sd"), marker(source$letter[i]))
        }, ""), check.names = FALSE, stringsAsFactors = FALSE)
    }
    rbind(one(paste0("ปัจจัย ", factor_a), r$main_a, r$main_a$level),
      one(paste0("ปัจจัย ", factor_b), r$main_b, r$main_b$level),
      one(paste0(factor_a, " × ", factor_b), r$cells, r$cells$level))
  })
  frequency_table <- do.call(rbind, mean_rows)

  notes <- c(
    paste0("* หมายถึง มีนัยสำคัญทางสถิติที่ระดับ ", format(alpha), " (p ≤ ", format(alpha), "); ผลรวมกำลังสอง Type III (ปรับด้วยปัจจัยอื่นทุกตัว) ซึ่งเท่ากับ Type I เมื่อจำนวนซ้ำในทุกชุดเท่ากัน"),
    if (!identical(posthoc, "none") && nzchar(posthoc %||% "")) paste0("ตัวอักษรกำกับค่าเฉลี่ย (", posthoc, "): ถ้าปฏิสัมพันธ์ ", factor_a, " × ", factor_b,
      " มีนัยสำคัญ จะเปรียบเทียบค่าเฉลี่ยของทุกชุดสิ่งทดลอง (A × B) และไม่แสดงตัวอักษรของผลหลัก ",
      "ถ้าไม่มีนัยสำคัญ จะแสดงตัวอักษรของผลหลักที่มีนัยสำคัญ; ตัวอักษรเหมือนกัน = ไม่แตกต่างกัน"))
  notes <- c(notes[!is.na(notes)], anova_effect_note(eta, partial_eta, omega))
  diag <- unlist(lapply(outcomes, function(outcome) {
    r <- computed[[outcome]]
    c(paste0(outcome, ": Shapiro-Wilk p = ", if (is.na(r$shapiro_p)) "NA" else format_p(r$shapiro_p),
        "; ", levene_text(if (is.na(r$levene_p)) "NA" else format_p(r$levene_p), r$series),
        if ((is.finite(r$shapiro_p) && r$shapiro_p < 0.05) || (is.finite(r$levene_p) && r$levene_p < 0.05))
          " (ข้อตกลงเบื้องต้นอาจไม่เป็นไปตามเกณฑ์)" else ""),
      if (!r$balanced) paste0(outcome, ": จำนวนซ้ำในแต่ละชุดไม่เท่ากัน (ใช้ SS แบบ Type III)"),
      if (r$excluded > 0) paste0(outcome, ": ตัดแถวที่มีค่าสูญหาย ", r$excluded, " แถว"))
  }), use.names = FALSE)

  raw_sections <- lapply(outcomes, function(outcome) {
    r <- computed[[outcome]]
    raw_section(outcome,
      c(paste0("Response: ", outcome, "; factors: ", factor_a, " x ", factor_b, if (!is.null(block)) paste0("; block: ", block)),
        "Model: lm() with sum-to-zero contrasts; Type III sums of squares via drop1(test = 'F').",
        paste0("Used: ", r$n_used, "; excluded missing rows: ", r$excluded, "; balanced: ", r$balanced),
        paste0("Post-hoc selected: ", if (is.null(posthoc) || !nzchar(posthoc)) "none" else posthoc, "; alpha = ", alpha)),
      raw_descriptive_summary(r$series),
      c(list("ANOVA (Type III)" = r$anova[c("label", "df", "ss", "ms", "f", "p")],
          "Residual assumption checks" = r$assumptions),
        if (length(r$posthoc)) r$posthoc else list("Post-hoc status" = if (identical(posthoc, "none") || !nzchar(posthoc %||% "")) "Not requested." else
          "Not run: no significant interaction or main effect.")),
      descriptive_title = "Descriptive summary by A x B cells")
  })

  # ANOVA table always; means table only when requested via report_table.
  tables <- list()
  for (outcome in outcomes) {
    a_rows <- anova_rows[[match(outcome, outcomes)]]
    m_rows <- mean_rows[[match(outcome, outcomes)]]
    tables[[length(tables) + 1L]] <- list(
      title = paste0("ตัวแปรตาม: ", outcome, " — ตารางวิเคราะห์ความแปรปรวน (ANOVA)"),
      data = a_rows[setdiff(names(a_rows), "ตัวแปรตาม")])
    if (isTRUE(report_table)) {
      tables[[length(tables) + 1L]] <- list(
        title = paste0("ตัวแปรตาม: ", outcome, " — ค่าเฉลี่ย ± ส่วนเบี่ยงเบนมาตรฐาน"),
        data = m_rows[setdiff(names(m_rows), "ตัวแปรตาม")])
    }
  }

  list(
    table = table,
    tables = tables,
    frequency_table = frequency_table,
    frequency_title = "ค่าเฉลี่ย ± ส่วนเบี่ยงเบนมาตรฐาน ของผลหลักและชุดสิ่งทดลอง (A × B)",
    note = paste(notes, collapse = "\n"),
    diagnostics = if (length(diag)) paste(diag, collapse = "; ") else NULL,
    raw_sections = raw_sections,
    methodology = unname(METHODOLOGY[["twoway"]]),
    visualizations = character(),
    twoway = computed,
    outcomes = outcomes, factor_a = factor_a, factor_b = factor_b
  )
}
