# Factorial ANOVA: two or more factors, any set of interactions, optional block.
#
#  * Sums of squares are Type III (sum-to-zero contrasts). With equal cell sizes they equal Type I.
#  * An interaction can be left out only together with every higher one that contains it.
#  * Pairwise comparisons use the model's error term and its adjusted means (estimated marginal
#    means). With equal cell sizes those are the ordinary means, and the results equal agricolae's.
#    LSD: t test; HSD: Tukey-Kramer; DMRT: Duncan's range test with each pair's own standard error.
#  * Which effects are compared: significant ones that are not part of a larger significant
#    interaction (the rule of the two-way analysis, extended to more factors).
#  * Simple effects: each factor of an interaction is tested, and its levels compared, at every level
#    (or combination of levels) of the interaction's other factors, with the whole model's error term.
#    The p-values are not adjusted for the number of simple effects.
# The functions listed in FACTORIAL_RECIPE_FUNCTIONS use base R only, so the exported standalone
# script embeds them unchanged.

FACTORIAL_MAX_FACTORS <- 6L
FACTORIAL_MAX_PLOTS <- 12L
FACTORIAL_MAX_PANELS <- 12L
FACTORIAL_MAX_MATRIX <- 20L
FACTORIAL_RECIPE_FUNCTIONS <- c("factorial_terms", "factorial_label", "factorial_letters", "factorial_pairs",
  "factorial_simple", "factorial_fit", "factorial_compute", "plot_factorial_interaction")

# Every interaction of the chosen factors, two-factor ones first; each is a vector of factor names.
factorial_terms <- function(factors) {
  if (length(factors) < 2L) return(list())
  do.call(c, lapply(2:length(factors), function(size) utils::combn(factors, size, simplify = FALSE)))
}
factorial_label <- function(term) paste(term, collapse = " × ")

# Keep a set of interactions consistent after the user ticks or unticks some of them: a newly ticked
# interaction brings in the smaller ones inside it; an unticked one removes the larger ones around it.
factorial_consistent <- function(factors, before, after) {
  terms <- factorial_terms(factors)
  labels <- vapply(terms, factorial_label, "")
  within <- function(small, large) all(small %in% large)
  keep <- labels %in% after
  for (i in which(labels %in% before & !keep)) keep[vapply(terms, function(term) within(terms[[i]], term), NA)] <- FALSE
  for (i in which(keep & !labels %in% before)) keep[vapply(terms, within, NA, large = terms[[i]])] <- TRUE
  labels[keep]
}

# Letter groups from a matrix of p-values: levels sharing a letter do not differ. "a" = highest mean.
factorial_letters <- function(means, p, alpha) {
  k <- length(means)
  order_down <- order(means, decreasing = TRUE)
  different <- (p <= alpha)[order_down, order_down, drop = FALSE]
  different[is.na(different)] <- FALSE
  groups <- list(rep(TRUE, k))
  for (i in seq_len(k - 1L)) for (j in (i + 1L):k) {
    if (!different[i, j]) next
    split <- list()
    for (group in groups) {
      if (group[i] && group[j]) {
        without_i <- without_j <- group
        without_i[i] <- FALSE; without_j[j] <- FALSE
        split <- c(split, list(without_j, without_i))
      } else split <- c(split, list(group))
    }
    split <- unique(split)
    inside_other <- vapply(seq_along(split), function(a) any(vapply(seq_along(split), function(b)
      a != b && all(split[[b]][split[[a]]]), NA)), NA)
    groups <- split[!inside_other]
  }
  groups <- groups[do.call(order, lapply(seq_len(k), function(i) !vapply(groups, `[`, NA, i)))]
  symbols <- c(letters, LETTERS)
  if (length(groups) > length(symbols)) symbols <- c(symbols, paste0("[", seq_len(length(groups)), "]"))
  text <- vapply(seq_len(k), function(i) paste(symbols[seq_along(groups)][vapply(groups, `[`, NA, i)], collapse = ""), "")
  out <- character(k)
  out[order_down] <- text
  out
}

# p-values of all pairs of means; `variance` is the covariance matrix of the means.
factorial_pairs <- function(means, variance, dfe, method, alpha) {
  k <- length(means)
  difference <- outer(means, means, "-")
  error <- sqrt(pmax(0, outer(diag(variance), diag(variance), "+") - 2 * variance))
  t <- abs(difference) / error
  diag(t) <- 0
  p <- switch(method,
    LSD = 2 * stats::pt(t, dfe, lower.tail = FALSE),
    HSD = stats::ptukey(t * sqrt(2), k, dfe, lower.tail = FALSE),
    DMRT = {
      position <- rank(means, ties.method = "first")
      steps <- abs(outer(position, position, "-")) + 1
      value <- matrix(1, k, k)
      pairs <- which(steps > 1)
      value[pairs] <- 1 - stats::ptukey(t[pairs] * sqrt(2), steps[pairs], dfe)^(1 / (steps[pairs] - 1))
      value
    },
    stop("ไม่รู้จักวิธี post hoc ที่เลือก", call. = FALSE))
  p <- matrix(p, k, k)
  diag(p) <- NA_real_
  if (method == "DMRT" && k > 2L) {
    # Duncan's rule: two means inside a range that is not significant cannot differ.
    o <- order(means, decreasing = TRUE)
    for (width in rev(seq_len(k - 1L))) for (from in seq_len(k - width)) {
      to <- from + width
      wider <- c(if (from > 1L) p[o[from - 1L], o[to]], if (to < k) p[o[from], o[to + 1L]])
      if (p[o[from], o[to]] <= alpha && any(wider > alpha)) p[o[from], o[to]] <- p[o[to], o[from]] <- max(wider)
    }
  }
  p
}

# Simple effects of every factor of one interaction. `effect` has the interaction's grid, table and
# covariance matrix; the result has one entry per factor.
factorial_simple <- function(effect, dfe, mse, posthoc, require_sig, alpha) {
  lapply(effect$term, function(name) {
    others <- setdiff(effect$term, name)
    at <- do.call(paste, c(unname(as.list(effect$grid[others])), sep = " × "))
    parts <- lapply(unique(at), function(slice) {
      rows <- which(at == slice)
      k <- length(rows)
      means <- effect$table$adjusted[rows]
      variance <- effect$variance[rows, rows, drop = FALSE]
      contrast <- cbind(-1, diag(k - 1L))
      difference <- contrast %*% means
      f <- sum(difference * solve(contrast %*% variance %*% t(contrast), difference)) / (k - 1L)
      p <- stats::pf(f, k - 1L, dfe, lower.tail = FALSE)
      table <- data.frame(at = slice, level = effect$grid[[name]][rows], effect$table[rows, c("n", "mean", "sd", "adjusted", "se")],
        letter = NA_character_, row.names = NULL, stringsAsFactors = FALSE)
      pairs <- NULL
      if (posthoc != "none") {
        pairs <- factorial_pairs(means, variance, dfe, posthoc, alpha)
        dimnames(pairs) <- list(table$level, table$level)
        table$letter <- if (p <= alpha || !require_sig) factorial_letters(means, pairs, alpha) else "ns"
      }
      list(test = data.frame(at = slice, df = k - 1L, ss = f * (k - 1L) * mse, ms = f * mse, f = f, p = p, stringsAsFactors = FALSE),
        table = table, pairs = pairs)
    })
    list(factor = name, others = paste(others, collapse = " × "), interaction = effect$label,
      tests = do.call(rbind, lapply(parts, `[[`, "test")), table = do.call(rbind, lapply(parts, `[[`, "table")),
      pairs = if (posthoc != "none") stats::setNames(lapply(parts, `[[`, "pairs"), unique(at)))
  })
}

# The model, its Type III table, and a function giving the adjusted means of any effect.
factorial_fit <- function(frame, factor_names, terms, has_block) {
  codes <- stats::setNames(paste0(".f", seq_along(factor_names)), factor_names)
  code_terms <- c(as.list(unname(codes)), lapply(terms, function(term) unname(codes[term])))
  right <- c(if (has_block) ".block", vapply(code_terms, paste, "", collapse = ":"))
  coded <- c(if (has_block) ".block", unname(codes))
  contrasts <- stats::setNames(rep(list("contr.sum"), length(coded)), coded)
  formula <- stats::as.formula(paste(".response ~", paste(right, collapse = " + ")))
  # Keep the user's order of the terms instead of R's.
  model_terms <- stats::terms(formula, keep.order = TRUE)
  fit <- stats::lm(model_terms, data = frame, contrasts = contrasts)
  dfe <- stats::df.residual(fit)
  estimable <- !anyNA(stats::coef(fit))
  if (!estimable || dfe < 1L) return(list(estimable = estimable, dfe = dfe))
  assign <- fit$assign
  sse <- stats::deviance(fit)
  mse <- sse / dfe
  unscaled <- chol2inv(qr.R(fit$qr))
  b <- unname(stats::coef(fit))
  ss <- vapply(seq_along(right), function(i) {
    at <- which(assign == i)
    sum(b[at] * solve(unscaled[at, at, drop = FALSE], b[at]))
  }, 0)
  df <- vapply(seq_along(right), function(i) sum(assign == i), 0L)
  f <- (ss / df) / mse
  effects <- c(if (has_block) list(NULL), as.list(factor_names), terms)
  # With sum-to-zero contrasts, averaging evenly over the other factors leaves only the terms made up
  # of the effect's own factors.
  adjusted <- function(term) {
    grid <- rev(expand.grid(rev(lapply(codes[term], function(code) levels(frame[[code]]))), stringsAsFactors = FALSE))
    full <- frame[rep(1L, nrow(grid)), coded, drop = FALSE]
    for (name in term) full[[codes[[name]]]] <- factor(grid[[name]], levels = levels(frame[[codes[[name]]]]))
    L <- stats::model.matrix(stats::delete.response(model_terms), full, contrasts.arg = contrasts)
    inside <- c(TRUE, vapply(effects, function(effect) !is.null(effect) && all(effect %in% term), NA))
    L[, !inside[assign + 1L]] <- 0
    list(grid = grid, mean = as.vector(L %*% b), variance = mse * L %*% unscaled %*% t(L))
  }
  list(estimable = TRUE, dfe = dfe, mse = mse, sse = sse, residuals = unname(stats::residuals(fit)), codes = codes,
    effects = effects, adjusted = adjusted,
    table = data.frame(df = df, ss = ss, ms = ss / df, f = f, p = stats::pf(f, df, dfe, lower.tail = FALSE)))
}

factorial_compute <- function(data, outcomes, factors, interactions, block = NULL, posthoc = "none",
                              require_sig = TRUE, alpha = 0.05, simple = FALSE, simple_sig = TRUE) {
  terms <- factorial_terms(factors)
  terms <- terms[vapply(terms, factorial_label, "") %in% interactions]
  use_posthoc <- length(posthoc) == 1L && !is.na(posthoc) && nzchar(posthoc) && posthoc != "none"
  results <- list()
  for (outcome in outcomes) {
    fail <- function(...) stop("ตัวแปร ", outcome, ": ", ..., call. = FALSE)
    keep <- stats::complete.cases(data[c(outcome, factors, block)])
    d <- data[keep, , drop = FALSE]
    frame <- data.frame(.response = as.numeric(d[[outcome]]))
    for (i in seq_along(factors)) frame[[paste0(".f", i)]] <- droplevels(as.factor(d[[factors[i]]]))
    if (length(block)) frame$.block <- droplevels(as.factor(d[[block]]))
    if (nrow(frame) < 4L) fail("มีข้อมูลสมบูรณ์ไม่เพียงพอ (เหลือ ", nrow(frame), " แถว)")
    if (!all(is.finite(frame$.response))) fail("มีค่าอนันต์หรือไม่ใช่ตัวเลข")
    single <- c(factors, block)[vapply(frame[-1L], nlevels, 0L) < 2L]
    if (length(single)) fail("ปัจจัยหรือบล็อกต้องมีอย่างน้อย 2 ระดับ กรุณาตรวจสอบ: ", paste(single, collapse = ", "))
    if (stats::sd(frame$.response) <= max(abs(frame$.response)) * 1e-10) fail("มีค่าเท่ากันทุกแถว จึงวิเคราะห์ความแปรปรวนไม่ได้")
    # An interaction needs data in every combination of its factors.
    for (term in terms) {
      counts <- as.data.frame(table(frame[match(term, factors) + 1L]), stringsAsFactors = FALSE)
      empty <- counts[counts$Freq == 0L, seq_along(term), drop = FALSE]
      if (nrow(empty)) {
        shown <- apply(utils::head(empty, 5L), 1L, paste, collapse = " × ")
        fail("ไม่มีข้อมูลในบางชุดของ ", factorial_label(term), " (", paste(shown, collapse = ", "),
          if (nrow(empty) > 5L) paste0(" และอีก ", nrow(empty) - 5L, " ชุด"), ") กรุณาตัดปฏิสัมพันธ์นี้ออกหรือเพิ่มข้อมูล")
      }
    }
    fit <- factorial_fit(frame, factors, terms, length(block) > 0L)
    if (!fit$estimable) fail("ข้อมูลไม่พอสำหรับแยกผลของปัจจัยที่เลือกออกจากกัน (บางปัจจัยหรือบล็อกซ้อนทับกัน) กรุณาตรวจสอบปัจจัยหรือตัดปฏิสัมพันธ์บางรายการออก")
    if (fit$dfe < 1L) fail("ข้อมูลซ้ำไม่พอสำหรับประมาณความคลาดเคลื่อน กรุณาตัดปฏิสัมพันธ์ระดับสูงสุดออก หรือเพิ่มจำนวนซ้ำ")
    total <- sum((frame$.response - mean(frame$.response))^2)
    if (fit$sse <= total * 1e-20) fail("ข้อมูลในแต่ละชุดไม่มีความแตกต่างกันเลย จึงประมาณความคลาดเคลื่อนไม่ได้")

    anova <- data.frame(label = c(if (length(block)) paste0(block, " (บล็อก)"), factors, vapply(terms, factorial_label, "")),
      fit$table, stringsAsFactors = FALSE)
    anova <- rbind(anova, data.frame(label = c("ความคลาดเคลื่อน (Error)", "รวม (Total)"), df = c(fit$dfe, nrow(frame) - 1L),
      ss = c(fit$sse, total), ms = c(fit$mse, NA), f = NA_real_, p = NA_real_))

    # Means of every effect in the model.
    effects <- c(as.list(factors), terms)
    p_effect <- fit$table$p[(length(block) > 0L) + seq_along(effects)]
    significant <- is.finite(p_effect) & p_effect <= alpha
    covered <- vapply(effects, function(small) any(vapply(effects[significant], function(large)
      length(large) > length(small) && all(small %in% large), NA)), NA)
    compared <- use_posthoc & (if (isTRUE(require_sig)) significant & !covered else TRUE)
    compared <- rep(compared, length.out = length(effects))
    means <- lapply(seq_along(effects), function(i) {
      term <- effects[[i]]
      model <- fit$adjusted(term)
      level <- do.call(paste, c(unname(as.list(model$grid)), sep = " × "))
      key <- do.call(paste, c(unname(lapply(fit$codes[term], function(code) as.character(frame[[code]]))), sep = " × "))
      series <- lapply(level, function(name) frame$.response[key == name])
      table <- data.frame(level = level, n = lengths(series), mean = vapply(series, mean, 0),
        sd = vapply(series, function(x) if (length(x) > 1L) stats::sd(x) else NA_real_, 0),
        adjusted = model$mean, se = sqrt(diag(model$variance)), letter = NA_character_, stringsAsFactors = FALSE)
      pairs <- NULL
      if (compared[i]) {
        pairs <- factorial_pairs(model$mean, model$variance, fit$dfe, posthoc, alpha)
        dimnames(pairs) <- list(level, level)
        table$letter <- factorial_letters(model$mean, pairs, alpha)
      }
      list(term = term, label = factorial_label(term), significant = significant[i], covered = covered[i],
        grid = model$grid, table = table, variance = model$variance, pairs = pairs)
    })
    names(means) <- vapply(means, `[[`, "", "label")

    cell <- do.call(paste, c(unname(frame[paste0(".f", seq_along(factors))]), sep = " × "))
    shapiro <- if (length(fit$residuals) >= 3L && length(fit$residuals) <= 5000L)
      stats::shapiro.test(fit$residuals)$p.value else NA_real_
    deviation <- abs(frame$.response - stats::ave(frame$.response, cell, FUN = stats::median))
    # Two values are always equally far from their median: Levene needs at least three in every combination.
    levene <- if (min(table(cell)) >= 3L && stats::sd(deviation) > 0)
      suppressWarnings(stats::anova(stats::lm(deviation ~ cell))[["Pr(>F)"]][1]) else NA_real_
    tolerance <- 1e-8 * max(1e-300, stats::sd(frame$.response))
    explored <- if (isTRUE(simple)) Filter(function(m) length(m$term) > 1L &&
      (!isTRUE(simple_sig) || (m$significant && !m$covered)), means)
    results[[outcome]] <- list(anova = anova, means = means, dfe = fit$dfe, mse = fit$mse, sse = fit$sse,
      simple = do.call(c, lapply(unname(explored), factorial_simple, dfe = fit$dfe, mse = fit$mse,
        posthoc = if (use_posthoc) posthoc else "none", require_sig = isTRUE(require_sig), alpha = alpha)), n_used = nrow(frame), excluded = sum(!keep),
      adjusted = any(vapply(means, function(m) any(abs(m$table$mean - m$table$adjusted) > tolerance), NA)),
      balanced = length(unique(as.vector(table(frame[paste0(".f", seq_along(factors))])))) == 1L,
      series = split(frame$.response, factor(cell, levels = unique(cell[do.call(order, unname(frame[paste0(".f", seq_along(factors))]))]))),
      assumptions = data.frame(test = c("Shapiro-Wilk (residuals)", "Levene (median-centred, across cells)"),
        p_value = c(shapiro, levene), stringsAsFactors = FALSE))
  }
  results
}

# Interaction plot of one effect: first factor on the x axis, second as lines, the others as panels.
# Points are the model's adjusted means; bars are +/- their standard error.
plot_factorial_interaction <- function(effect, outcome) {
  grid <- effect$grid
  cells <- effect$table
  term <- effect$term
  x_levels <- unique(grid[[1L]]); line_levels <- unique(grid[[2L]])
  others <- term[-(1:2)]
  panel <- if (length(others)) do.call(paste, c(lapply(others, function(name) paste0(name, " = ", grid[[name]])), sep = ", ")) else rep("", nrow(grid))
  panels <- unique(panel)
  palette <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#B8A900", "#000000")
  colours <- rep(palette, length.out = length(line_levels))
  shapes <- rep(c(16, 17, 15, 18, 1, 2, 0, 5), length.out = length(line_levels))
  columns <- if (length(panels) == 1L) 1L else if (length(panels) <= 4L) 2L else 3L
  rows <- ceiling(length(panels) / columns)
  places <- c(seq_along(panels), rep(0L, rows * columns - length(panels)))
  key_columns <- min(length(line_levels), 4L)
  key_height <- 0.35 + 0.2 * ceiling(length(line_levels) / key_columns)
  graphics::layout(rbind(matrix(places, rows, columns, byrow = TRUE), length(panels) + 1L),
    heights = c(rep(1, rows), graphics::lcm(2.54 * key_height)))
  op <- graphics::par(mar = c(4.2, 4.6, if (length(others)) 2.4 else 3.2, 1.2),
    oma = graphics::par("oma") + c(0, 0, if (length(others)) 3.2 else 0, 0), cex = 0.83)
  on.exit({ graphics::par(op); graphics::layout(1) }, add = TRUE)
  heading <- paste0("Interaction plot — ", outcome)
  subtitle <- paste0("เส้นแต่ละเส้น = ระดับของ ", term[2L], " · แถบ = ± S.E. จากแบบจำลอง")
  upper <- cells$adjusted + cells$se; lower <- cells$adjusted - cells$se
  span <- range(c(upper, lower))
  span <- span + c(-0.14, 0.14) * diff(span)
  shift <- if (length(line_levels) > 1L) seq(-0.08, 0.08, length.out = length(line_levels)) else 0
  for (name in panels) {
    graphics::plot(NA, xlim = c(0.6, length(x_levels) + 0.4), ylim = span, xaxt = "n", las = 1,
      xlab = term[1L], ylab = paste0("ค่าเฉลี่ย ", outcome), main = "")
    graphics::axis(1, at = seq_along(x_levels), labels = x_levels)
    if (length(others)) graphics::title(main = name, cex.main = 1, line = 0.7) else {
      graphics::title(main = heading, line = 1.7)
      graphics::mtext(subtitle, side = 3, line = 0.4, cex = 0.72, col = "grey35")
    }
    for (i in seq_along(line_levels)) {
      at <- which(panel == name & grid[[2L]] == line_levels[i])
      at <- at[order(match(grid[[1L]][at], x_levels))]
      x <- match(grid[[1L]][at], x_levels) + shift[i]
      graphics::lines(x, cells$adjusted[at], col = colours[i], lwd = 2)
      graphics::arrows(x, lower[at], x, upper[at], angle = 90, code = 3, length = 0.03, col = colours[i])
      graphics::points(x, cells$adjusted[at], pch = shapes[i], col = colours[i], cex = 1.3)
      if (any(!is.na(cells$letter[at]))) {
        top <- vapply(at, function(row) cells$adjusted[row] >=
          max(cells$adjusted[panel == name & grid[[1L]] == grid[[1L]][row]]), NA)
        graphics::text(x, ifelse(top, upper[at], lower[at]), labels = cells$letter[at], pos = ifelse(top, 3, 1),
          offset = 0.35, cex = 0.8, col = colours[i], font = 2)
      }
    }
  }
  if (length(others)) {
    graphics::mtext(heading, side = 3, line = 1.5, outer = TRUE, font = 2, cex = 1)
    graphics::mtext(subtitle, side = 3, line = 0.3, outer = TRUE, cex = 0.72, col = "grey35")
  }
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::legend("center", bty = "n", ncol = key_columns, legend = paste0(line_levels, "   "), col = colours, pch = shapes, lty = 1,
    lwd = 2, title = term[2L], cex = 0.95)
  invisible(NULL)
}

# Plots of a result: the interactions that matter for each outcome, or the first one in the model.
factorial_plots <- function(computed) {
  plots <- list()
  for (outcome in names(computed)) {
    effects <- Filter(function(m) length(m$term) > 1L, computed[[outcome]]$means)
    chosen <- Filter(function(m) m$significant && !m$covered, effects)
    if (!length(chosen)) chosen <- utils::head(effects, 1L)
    for (effect in chosen) {
      panels <- nrow(unique(effect$grid[-(1:2)]))
      if (length(effect$term) == 2L) panels <- 1L
      if (panels > FACTORIAL_MAX_PANELS) next
      rows <- ceiling(panels / if (panels == 1L) 1L else if (panels <= 4L) 2L else 3L)
      plots[[length(plots) + 1L]] <- list(outcome = outcome, effect = effect,
        title = paste0(outcome, " — ", effect$label), width = 7, height = if (panels == 1L) 5 else 1.4 + 3 * rows)
    }
  }
  utils::head(plots, FACTORIAL_MAX_PLOTS)
}
draw_factorial_plot <- function(plot) plot_factorial_interaction(plot$effect, plot$outcome)
factorial_plot_png <- function(plot, file, res = 200)
  penalty_png(file, plot$width, plot$height, function() draw_factorial_plot(plot), res = res)
# Width and height in inches that fit a Word page.
factorial_word_size <- function(plot) c(plot$width, plot$height) * min(6 / plot$width, 8 / plot$height)

factorial_analysis <- function(data, outcomes, factors, interactions = NULL, block = NULL, posthoc = "none",
                               require_sig = TRUE, posthoc_cld = TRUE, posthoc_desc = TRUE, posthoc_matrix = FALSE,
                               report_table = FALSE, simple = FALSE, simple_sig = TRUE,
                               eta = FALSE, partial_eta = FALSE, omega = FALSE) {
  block <- if (length(block) && !is.na(block[1]) && nzchar(block[1])) block[1]
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  if (length(factors) < 2L) stop("กรุณาเลือกปัจจัยอย่างน้อย 2 ปัจจัย", call. = FALSE)
  if (length(factors) > FACTORIAL_MAX_FACTORS) stop("เลือกปัจจัยได้ไม่เกิน ", FACTORIAL_MAX_FACTORS, " ปัจจัย", call. = FALSE)
  assert_columns(data, c(factors, block))
  assert_numeric(data, outcomes)
  if (anyDuplicated(c(outcomes, factors, block))) stop("แต่ละช่องต้องเลือกคอลัมน์ที่ไม่ซ้ำกัน", call. = FALSE)
  all_terms <- factorial_terms(factors)
  all_labels <- vapply(all_terms, factorial_label, "")
  interactions <- if (is.null(interactions)) all_labels else intersect(all_labels, interactions)
  if (!setequal(interactions, factorial_consistent(factors, character(), interactions)))
    stop("ปฏิสัมพันธ์ระดับสูงต้องมีปฏิสัมพันธ์ย่อยของมันอยู่ในแบบจำลองด้วย กรุณาเลือกให้ครบ", call. = FALSE)

  alpha <- HET_ANALYTICS_ALPHA
  compare <- posthoc_requested(posthoc)
  computed <- factorial_compute(data, outcomes, factors, interactions, block, if (compare) posthoc else "none",
    require_sig, alpha, simple, simple_sig)
  adjusted <- any(vapply(computed, `[[`, NA, "adjusted"))
  cells <- function(x, kind = "other") vapply(x, function(v) if (is.na(v)) "" else format_stat(v, kind), "", USE.NAMES = FALSE)
  marker <- function(letter) ifelse(is.na(letter), "", ifelse(grepl("[A-Z\\[]", letter), paste0(" ", letter), superscript_marker(letter)))

  anova_table <- function(r) {
    a <- r$anova
    add_anova_effects(data.frame(`แหล่งความแปรปรวน` = a$label, df = as.integer(a$df), SS = cells(a$ss), MS = cells(a$ms),
      F = paste0(cells(a$f), ifelse(!is.na(a$p) & a$p <= alpha, "*", "")),
      `p-value` = vapply(a$p, function(v) if (is.na(v)) "" else format_p(v), ""), check.names = FALSE, stringsAsFactors = FALSE),
      a$ss, a$df, eta, partial_eta, omega)
  }
  letter_table <- function(m) {
    t <- m$table[order(m$table$adjusted, decreasing = TRUE), ]
    out <- stats::setNames(data.frame(t$level, stringsAsFactors = FALSE), m$label)
    if (isTRUE(posthoc_desc)) { out$N <- t$n; out[["S.D."]] <- cells(t$sd, "sd") }
    out[[if (adjusted) "ค่าเฉลี่ยปรับ" else "Mean"]] <- cells(t$adjusted, "mean")
    out[["กลุ่ม"]] <- t$letter
    out
  }
  matrix_table <- function(m) {
    out <- stats::setNames(data.frame(m$table$level, cells(m$table$adjusted, "mean"), stringsAsFactors = FALSE),
      c(m$label, if (adjusted) "ค่าเฉลี่ยปรับ" else "X̄"))
    k <- nrow(m$pairs)
    for (j in seq_len(k)) out[[m$table$level[j]]] <- vapply(seq_len(k), function(i)
      if (i == j) "—" else if (i > j) "" else paste0(format_p(m$pairs[i, j]), if (m$pairs[i, j] <= alpha) "*" else ""), "")
    out
  }
  means_table <- function(r) do.call(rbind, lapply(unname(r$means), function(m) {
    t <- m$table
    spread <- paste0(cells(t$mean, "mean"), ifelse(is.na(t$sd), "", paste0(" ± ", cells(t$sd, "sd"))))
    out <- data.frame(`ปัจจัย` = m$label, `ระดับ` = t$level, n = t$n,
      `Mean ± S.D.` = if (adjusted) spread else paste0(spread, marker(t$letter)), check.names = FALSE, stringsAsFactors = FALSE)
    if (adjusted) out[["ค่าเฉลี่ยปรับ"]] <- paste0(cells(t$adjusted, "mean"), marker(t$letter))
    out
  }))

  simple_test_table <- function(s, r) {
    out <- data.frame(at = c(s$tests$at, "ความคลาดเคลื่อน (Error)"), df = as.integer(c(s$tests$df, r$dfe)),
      SS = cells(c(s$tests$ss, r$sse)), MS = cells(c(s$tests$ms, r$mse)),
      F = c(paste0(cells(s$tests$f), ifelse(s$tests$p <= alpha, "*", "")), ""),
      `p-value` = c(vapply(s$tests$p, format_p, ""), ""), check.names = FALSE, stringsAsFactors = FALSE)
    names(out)[1L] <- s$others
    out
  }
  simple_letter_table <- function(s) {
    t <- s$table[order(match(s$table$at, s$tests$at), -s$table$adjusted), ]
    out <- stats::setNames(data.frame(t$at, t$level, stringsAsFactors = FALSE), c(s$others, s$factor))
    if (isTRUE(posthoc_desc)) { out$N <- t$n; out[["S.D."]] <- cells(t$sd, "sd") }
    out[[if (adjusted) "ค่าเฉลี่ยปรับ" else "Mean"]] <- cells(t$adjusted, "mean")
    out[["กลุ่ม"]] <- t$letter
    out
  }

  tables <- list()
  unexplored <- character()
  add <- function(outcome, title, data) tables[[length(tables) + 1L]] <<- list(title = paste0("ตัวแปรตาม: ", outcome, " — ", title), data = data)
  oversized <- character()
  nothing <- character()
  for (outcome in outcomes) {
    r <- computed[[outcome]]
    add(outcome, "ตารางวิเคราะห์ความแปรปรวน (ANOVA)", anova_table(r))
    compared <- Filter(function(m) !is.null(m$pairs), r$means)
    if (compare && !length(compared)) nothing <- c(nothing, outcome)
    for (m in compared) {
      if (isTRUE(posthoc_cld)) add(outcome, paste0("การเปรียบเทียบค่าเฉลี่ยรายคู่ของ ", m$label, " (", posthoc, ")"), letter_table(m))
      if (isTRUE(posthoc_matrix)) {
        if (nrow(m$table) > FACTORIAL_MAX_MATRIX) oversized <- c(oversized, m$label) else
          add(outcome, paste0("ตารางเมทริกซ์เปรียบเทียบรายคู่ของ ", m$label, " (", posthoc, ")"), matrix_table(m))
      }
    }
    if (isTRUE(simple) && !length(r$simple)) unexplored <- c(unexplored, outcome)
    for (s in r$simple) {
      where <- paste0(s$factor, " ในแต่ละระดับของ ", s$others)
      add(outcome, paste0("Simple effect ของ ", where), simple_test_table(s, r))
      if (compare && isTRUE(posthoc_cld)) add(outcome, paste0("การเปรียบเทียบรายคู่ของ ", where, " (", posthoc, ")"), simple_letter_table(s))
    }
    if (isTRUE(report_table)) add(outcome, "ค่าเฉลี่ย ± ส่วนเบี่ยงเบนมาตรฐาน", means_table(r))
  }

  letters_shown <- compare && length(nothing) < length(outcomes) && (isTRUE(posthoc_cld) || isTRUE(report_table) || length(interactions))
  removed <- setdiff(all_labels, interactions)
  notes <- c(
    paste0("* หมายถึง มีนัยสำคัญทางสถิติที่ระดับ ", format(alpha), " (p ≤ ", format(alpha), ") · ผลรวมกำลังสองแบบ Type III"),
    if (length(removed)) paste0("ไม่ได้รวมปฏิสัมพันธ์ต่อไปนี้ในแบบจำลอง: ", paste(removed, collapse = ", ")),
    if (letters_shown) "ค่าเฉลี่ยที่มีตัวอักษรเหมือนกันอย่างน้อยหนึ่งตัว ไม่แตกต่างกันอย่างมีนัยสำคัญ",
    if (compare && isTRUE(require_sig)) "เปรียบเทียบรายคู่เฉพาะผลที่มีนัยสำคัญ ถ้าปฏิสัมพันธ์มีนัยสำคัญ จะเปรียบเทียบชุดของปฏิสัมพันธ์นั้นแทนปัจจัยเดี่ยวที่อยู่ในนั้น",
    if (length(nothing)) paste0("ไม่พบผลที่มีนัยสำคัญ จึงไม่ได้เปรียบเทียบรายคู่: ", paste(nothing, collapse = ", ")),
    if (compare && isTRUE(posthoc_matrix) && length(nothing) < length(outcomes)) "ตารางเมทริกซ์เปรียบเทียบรายคู่แสดงค่า p-value",
    if (isTRUE(simple) && length(unexplored) < length(outcomes)) paste0(
      "Simple effect ใช้ความคลาดเคลื่อนของแบบจำลองรวม และไม่ได้ปรับค่า p ตามจำนวนครั้งที่ทดสอบ",
      if (compare && isTRUE(posthoc_cld)) " · ตัวอักษรในตารางเปรียบเทียบของ simple effect ใช้เทียบเฉพาะภายในระดับเดียวกัน (ns = ผลไม่มีนัยสำคัญ)"),
    if (length(unexplored)) paste0(if (isTRUE(simple_sig) && length(interactions)) "ไม่มีปฏิสัมพันธ์ที่มีนัยสำคัญ" else "ไม่มีปฏิสัมพันธ์ในแบบจำลอง",
      " จึงไม่ได้ทดสอบ simple effect: ", paste(unexplored, collapse = ", ")),
    if (length(oversized)) paste0("ไม่แสดงตารางเมทริกซ์ที่มีเกิน ", FACTORIAL_MAX_MATRIX, " ระดับ: ", paste(unique(oversized), collapse = ", ")),
    if (adjusted) "ค่าเฉลี่ยปรับ คือค่าเฉลี่ยจากแบบจำลอง (estimated marginal means) ใช้เปรียบเทียบเมื่อจำนวนซ้ำในแต่ละชุดไม่เท่ากัน",
    anova_effect_note(eta, partial_eta, omega))

  diagnostics <- unlist(lapply(outcomes, function(outcome) {
    r <- computed[[outcome]]
    p <- r$assumptions$p_value
    shown <- vapply(p, function(v) if (is.na(v)) "NA" else format_p(v), "")
    c(paste0(outcome, ": Shapiro-Wilk p = ", shown[1], "; ", levene_text(shown[2], r$series),
        if (any(p < 0.05, na.rm = TRUE)) " (ข้อตกลงเบื้องต้นอาจไม่เป็นไปตามเกณฑ์)"),
      if (!r$balanced) paste0(outcome, ": จำนวนซ้ำในแต่ละชุดไม่เท่ากัน"),
      if (r$excluded > 0L) paste0(outcome, ": ตัดแถวที่มีค่าสูญหาย ", r$excluded, " แถว"))
  }), use.names = FALSE)

  raw_sections <- lapply(outcomes, function(outcome) {
    r <- computed[[outcome]]
    compared <- Filter(function(m) !is.null(m$pairs), r$means)
    pair_outputs <- stats::setNames(lapply(compared, `[[`, "pairs"), sprintf("%s p-values: %s", posthoc, names(compared)))
    raw_section(outcome,
      c(paste0("Response: ", outcome, "; factors: ", paste(factors, collapse = ", "), if (length(block)) paste0("; block: ", block)),
        paste0("Interactions in the model: ", if (length(interactions)) paste(interactions, collapse = ", ") else "none"),
        "Model: lm() with sum-to-zero contrasts; Type III sums of squares.",
        paste0("Used: ", r$n_used, "; excluded missing rows: ", r$excluded, "; balanced: ", r$balanced),
        paste0("Post-hoc selected: ", if (compare) posthoc else "none", "; alpha = ", alpha)),
      raw_descriptive_summary(r$series),
      c(list("ANOVA (Type III)" = r$anova, "Residual assumption checks" = r$assumptions),
        stats::setNames(lapply(r$means, function(m) m$table), paste0("Means: ", names(r$means))),
        stats::setNames(lapply(r$simple, `[`, c("tests", "table", "pairs")),
          vapply(r$simple, function(s) paste0("Simple effects of ", s$factor, " at each ", s$others), "")),
        if (length(compared)) pair_outputs else
          list("Post-hoc status" = if (compare) "Not run: no significant effect." else "Not requested.")),
      descriptive_title = "Descriptive summary by cells")
  })

  list(
    table = do.call(rbind, lapply(outcomes, function(outcome)
      cbind(data.frame(`ตัวแปรตาม` = outcome, check.names = FALSE), anova_table(computed[[outcome]])))),
    tables = tables, note = paste(notes, collapse = "\n"),
    diagnostics = paste(diagnostics, collapse = "; "),
    raw_sections = raw_sections,
    methodology = unname(METHODOLOGY[["factorial"]]),
    visualizations = character(),
    factorial = computed, factorial_plots = factorial_plots(computed), outcomes = outcomes)
}
