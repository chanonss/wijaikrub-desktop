# Correlation Matrix engine (modeled on jamovi jmv::corrMatrix) using base R stats::cor.test().
# Zero external CRAN dependencies.

CORR_MAX_PLOT_VARS <- 10L

corr_sig_stars <- function(p) {
  if (is.na(p) || !is.finite(p)) return("")
  if (p < 0.001) return("***")
  if (p < 0.01) return("**")
  if (p < 0.05) return("*")
  ""
}

corr_format_r <- function(val, stars = "") {
  if (is.na(val) || !is.finite(val)) return("NA")
  d <- display_digits("other")
  if (is.na(d)) d <- 3L
  paste0(format_fixed(val, d), stars)
}

corr_safe_test <- function(x, y, method, alternative, conf_level) {
  ok <- is.finite(x) & is.finite(y)
  xv <- x[ok]
  yv <- y[ok]
  n_pair <- length(xv)
  if (n_pair < 3L || stats::sd(xv) == 0 || stats::sd(yv) == 0) {
    return(list(estimate = NA_real_, p.value = NA_real_, conf.int = c(NA_real_, NA_real_),
      n = n_pair, test = NULL))
  }
  res <- suppressWarnings(tryCatch(
    stats::cor.test(xv, yv, method = method, alternative = alternative, conf.level = conf_level),
    error = function(e) NULL
  ))
  if (is.null(res)) {
    return(list(estimate = NA_real_, p.value = NA_real_, conf.int = c(NA_real_, NA_real_),
      n = n_pair, test = NULL))
  }
  ci <- if (identical(method, "pearson") && !is.null(res$conf.int) && length(res$conf.int) == 2L) {
    as.numeric(res$conf.int)
  } else {
    c(NA_real_, NA_real_)
  }
  list(
    estimate = unname(as.numeric(res$estimate)),
    p.value = unname(as.numeric(res$p.value)),
    conf.int = ci,
    n = n_pair,
    test = res
  )
}

correlation_analysis <- function(data, variables,
                                 pearson = TRUE, spearman = FALSE, kendall = FALSE,
                                 sig = TRUE, flag = FALSE, show_n = FALSE,
                                 ci = FALSE, ci_width = 95,
                                 hypothesis = "corr",
                                 plots = FALSE, plot_dens = FALSE, plot_stats = FALSE) {
  variables <- unique(as.character(variables))
  if (length(variables) < 2L) {
    stop("กรุณาเลือกตัวแปรตัวเลขอย่างน้อย 2 ตัวแปรสำหรับ Correlation Matrix", call. = FALSE)
  }
  missing_cols <- setdiff(variables, names(data))
  if (length(missing_cols)) {
    stop("ไม่พบตัวแปรในชุดข้อมูล: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  non_num <- variables[!vapply(variables, function(v) is.numeric(data[[v]]), logical(1))]
  if (length(non_num)) {
    stop("Correlation Matrix รองรับเฉพาะตัวแปรตัวเลขเท่านั้น: ", paste(non_num, collapse = ", "), call. = FALSE)
  }
  methods <- character()
  if (isTRUE(pearson)) methods <- c(methods, "pearson")
  if (isTRUE(spearman)) methods <- c(methods, "spearman")
  if (isTRUE(kendall)) methods <- c(methods, "kendall")
  if (!length(methods)) {
    stop("กรุณาเลือกค่าสัมประสิทธิ์สหสัมพันธ์อย่างน้อย 1 ชนิด (Pearson, Spearman หรือ Kendall)", call. = FALSE)
  }

  alternative <- switch(hypothesis %||% "corr",
    pos = "greater",
    neg = "less",
    "two.sided")
  ci_num <- suppressWarnings(as.numeric(ci_width))
  if (length(ci_num) != 1L || !is.finite(ci_num) || ci_num < 50 || ci_num > 99.9) ci_num <- 95
  conf_level <- ci_num / 100

  k <- length(variables)
  pair_results <- list()
  raw_sections <- list()

  for (m in methods) {
    pair_results[[m]] <- vector("list", k * k)
    dim(pair_results[[m]]) <- c(k, k)
  }
  n_mat <- matrix(NA_integer_, nrow = k, ncol = k)

  for (i in seq_len(k)) {
    x <- data[[variables[i]]]
    n_mat[i, i] <- sum(is.finite(x))
    for (j in seq_len(k)) {
      if (i <= j) next
      y <- data[[variables[j]]]
      for (m in methods) {
        res <- corr_safe_test(x, y, m, alternative, conf_level)
        pair_results[[m]][[i, j]] <- res
        pair_results[[m]][[j, i]] <- res
        n_mat[i, j] <- res$n
        n_mat[j, i] <- res$n
        if (!is.null(res$test)) {
          method_title <- switch(m, pearson = "Pearson's r", spearman = "Spearman's rho", kendall = "Kendall's tau-b")
          label <- paste0(variables[i], " × ", variables[j], " (", method_title, ")")
          raw_sections[[length(raw_sections) + 1L]] <- list(
            label = label,
            details = paste0("Pairwise complete cases: n = ", res$n, " (excluded = ", nrow(data) - res$n, ")"),
            outputs = stats::setNames(list(res$test), paste0("stats::cor.test (", method_title, ")"))
          )
        }
      }
    }
  }

  # Define sub-rows per variable (exact jamovi ordering)
  subrows <- list()
  if ("pearson" %in% methods) {
    subrows[[length(subrows) + 1L]] <- list(key = "pearson_r", label = "Pearson's r")
    if (isTRUE(sig)) subrows[[length(subrows) + 1L]] <- list(key = "pearson_p", label = "p-value")
    if (isTRUE(ci)) subrows[[length(subrows) + 1L]] <- list(key = "pearson_ci",
      label = paste0(format(ci_num, trim = TRUE), "% CI"))
  }
  if ("spearman" %in% methods) {
    subrows[[length(subrows) + 1L]] <- list(key = "spearman_r", label = "Spearman's rho")
    if (isTRUE(sig)) subrows[[length(subrows) + 1L]] <- list(key = "spearman_p", label = "p-value")
  }
  if ("kendall" %in% methods) {
    subrows[[length(subrows) + 1L]] <- list(key = "kendall_r", label = "Kendall's tau-b")
    if (isTRUE(sig)) subrows[[length(subrows) + 1L]] <- list(key = "kendall_p", label = "p-value")
  }
  if (isTRUE(show_n)) {
    subrows[[length(subrows) + 1L]] <- list(key = "n", label = "N")
  }

  # Assemble lower-triangular APA table
  total_rows <- k * length(subrows)
  out_var <- character(total_rows)
  out_stat <- character(total_rows)
  out_cols <- stats::setNames(lapply(seq_len(k), function(.) character(total_rows)), variables)

  row_idx <- 0L
  for (i in seq_len(k)) {
    for (s_idx in seq_along(subrows)) {
      row_idx <- row_idx + 1L
      sr <- subrows[[s_idx]]
      out_var[row_idx] <- if (s_idx == 1L) variables[i] else ""
      out_stat[row_idx] <- sr$label
      for (j in seq_len(k)) {
        if (i == j) {
          out_cols[[j]][row_idx] <- if (identical(sr$key, "n")) as.character(n_mat[i, i]) else "—"
        } else if (i < j) {
          out_cols[[j]][row_idx] <- ""
        } else {
          out_cols[[j]][row_idx] <- switch(sr$key,
            pearson_r = {
              r <- pair_results$pearson[[i, j]]
              stars <- if (isTRUE(flag)) corr_sig_stars(r$p.value) else ""
              corr_format_r(r$estimate, stars)
            },
            pearson_p = format_p(pair_results$pearson[[i, j]]$p.value),
            pearson_ci = {
              ci_v <- pair_results$pearson[[i, j]]$conf.int
              if (anyNA(ci_v)) "NA" else paste0("[", corr_format_r(ci_v[1]), ", ", corr_format_r(ci_v[2]), "]")
            },
            spearman_r = {
              r <- pair_results$spearman[[i, j]]
              stars <- if (isTRUE(flag)) corr_sig_stars(r$p.value) else ""
              corr_format_r(r$estimate, stars)
            },
            spearman_p = format_p(pair_results$spearman[[i, j]]$p.value),
            kendall_r = {
              r <- pair_results$kendall[[i, j]]
              stars <- if (isTRUE(flag)) corr_sig_stars(r$p.value) else ""
              corr_format_r(r$estimate, stars)
            },
            kendall_p = format_p(pair_results$kendall[[i, j]]$p.value),
            n = as.character(n_mat[i, j]),
            ""
          )
        }
      }
    }
  }

  table_df <- data.frame(
    `ตัวแปร` = out_var,
    `สถิติ` = out_stat,
    out_cols,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  notes <- character()
  if (isTRUE(flag)) {
    notes <- c(notes, "* p < 0.05, ** p < 0.01, *** p < 0.001")
  }
  hyp_note <- switch(hypothesis %||% "corr",
    pos = "Hₐ: ความสัมพันธ์ทางบวก (การทดสอบด้านเดียว)",
    neg = "Hₐ: ความสัมพันธ์ทางลบ (การทดสอบด้านเดียว)",
    "Hₐ: มีความสัมพันธ์กัน (การทดสอบสองด้าน)")
  notes <- c(notes, paste0(hyp_note, " · คำนวณแบบ Pairwise complete cases"))

  list(
    table = table_df,
    note = paste(notes, collapse = "\n"),
    diagnostics = paste0("วิเคราะห์ทั้งหมด ", k, " ตัวแปร (", k * (k - 1L) / 2L, " คู่)"),
    methodology = unname(METHODOLOGY[["correlation"]]),
    raw_sections = raw_sections,
    corr_data = data[, variables, drop = FALSE],
    corr_variables = variables,
    corr_methods = methods,
    corr_pairs = pair_results,
    corr_flag = isTRUE(flag),
    corr_plots = isTRUE(plots),
    corr_plot_dens = isTRUE(plot_dens),
    corr_plot_stats = isTRUE(plot_stats)
  )
}

plot_correlation_matrix <- function(result) {
  vars <- utils::head(result$corr_variables, CORR_MAX_PLOT_VARS)
  k <- length(vars)
  if (k < 2L) return(invisible(NULL))
  df <- result$corr_data[, vars, drop = FALSE]
  methods <- result$corr_methods
  pairs_res <- result$corr_pairs
  show_dens <- isTRUE(result$corr_plot_dens)
  show_stats <- isTRUE(result$corr_plot_stats)
  flag <- isTRUE(result$corr_flag)

  op <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(op), add = TRUE)
  graphics::par(
    mfrow = c(k, k),
    mar = c(1.6, 1.8, 0.8, 0.6),
    oma = c(1.5, 1.5, 1.2, 0.8),
    mgp = c(1.2, 0.35, 0),
    cex.axis = max(0.65, 0.9 - k * 0.04),
    las = 1,
    bty = "o",
    col.axis = "#4B5563",
    fg = "#D1D5DB"
  )

  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      if (i == j) {
        # Diagonal: variable name + optional density & histogram
        xv <- df[[vars[i]]]
        xv <- xv[is.finite(xv)]
        if (show_dens && length(xv) >= 3L && stats::sd(xv) > 0) {
          d <- stats::density(xv, na.rm = TRUE)
          h <- graphics::hist(xv, plot = FALSE)
          ymax <- max(d$y, h$density, na.rm = TRUE) * 1.32
          graphics::plot(d$x, d$y, type = "n", xlim = range(d$x, h$breaks), ylim = c(0, ymax),
            xlab = "", ylab = "", xaxt = if (i == k) "s" else "n", yaxt = "n")
          graphics::rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$density,
            col = grDevices::adjustcolor("#7C3AED", alpha.f = 0.14),
            border = grDevices::adjustcolor("#7C3AED", alpha.f = 0.32))
          graphics::polygon(c(d$x, rev(d$x)), c(d$y, rep(0, length(d$y))),
            col = grDevices::adjustcolor("#7C3AED", alpha.f = 0.18), border = NA)
          graphics::lines(d$x, d$y, col = "#6D28D9", lwd = 1.8)
          usr <- graphics::par("usr")
          graphics::text(mean(usr[1:2]), usr[4] * 0.91, labels = vars[i],
            font = 2, cex = max(0.75, 1.05 - k * 0.04), col = "#111827")
        } else {
          graphics::plot.new()
          graphics::box(col = "#E5E7EB")
          graphics::text(0.5, 0.5, labels = vars[i],
            font = 2, cex = max(0.8, 1.15 - k * 0.04), col = "#111827")
        }
      } else if (i > j) {
        # Lower triangle: scatterplot + linear fit + 95% CI band
        xv <- df[[vars[j]]]
        yv <- df[[vars[i]]]
        ok <- is.finite(xv) & is.finite(yv)
        xv <- xv[ok]; yv <- yv[ok]
        graphics::plot(xv, yv,
          pch = 16, cex = max(0.55, 0.85 - k * 0.03),
          col = grDevices::adjustcolor("#6D28D9", alpha.f = 0.52),
          xlab = "", ylab = "",
          xaxt = if (i == k) "s" else "n",
          yaxt = if (j == 1L) "s" else "n")
        if (length(xv) >= 3L && stats::sd(xv) > 0 && stats::sd(yv) > 0) {
          fit <- tryCatch(stats::lm(yv ~ xv), error = function(e) NULL)
          if (!is.null(fit)) {
            xg <- seq(min(xv), max(xv), length.out = 50)
            pr <- tryCatch(stats::predict(fit, newdata = data.frame(xv = xg), interval = "confidence"),
              error = function(e) NULL)
            if (!is.null(pr) && all(is.finite(pr))) {
              graphics::polygon(c(xg, rev(xg)), c(pr[, "lwr"], rev(pr[, "upr"])),
                col = grDevices::adjustcolor("#7C3AED", alpha.f = 0.16), border = NA)
              graphics::lines(xg, pr[, "fit"], col = "#6D28D9", lwd = 1.6)
            }
          }
        }
      } else {
        # Upper triangle: optional correlation statistics
        graphics::plot.new()
        graphics::box(col = "#E5E7EB")
        if (show_stats) {
          lines_txt <- character()
          for (m in methods) {
            r <- pairs_res[[m]][[i, j]]
            prefix <- switch(m, pearson = "r = ", spearman = "\u03c1 = ", kendall = "\u03c4 = ")
            stars <- if (flag) corr_sig_stars(r$p.value) else ""
            lines_txt <- c(lines_txt, paste0(prefix, corr_format_r(r$estimate, stars)))
          }
          txt <- paste(lines_txt, collapse = "\n")
          graphics::text(0.5, 0.5, labels = txt,
            cex = max(0.72, 1.05 - k * 0.045), font = 2, col = "#1F2937")
        }
      }
    }
  }
  invisible(NULL)
}
