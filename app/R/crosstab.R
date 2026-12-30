# Contingency tables: Pearson chi-square, continuity correction, Fisher's exact test, phi and Cramer's V.
# The functions in CROSSTAB_RECIPE_FUNCTIONS use base R only and are embedded in the exported script.

CROSSTAB_MAX_LEVELS <- 30L
CROSSTAB_SIMULATIONS <- 100000L
CROSSTAB_RECIPE_FUNCTIONS <- c("crosstab_fisher", "crosstab_compute", "plot_axis_labels", "plot_crosstab")

# Exact p-value; tables too large for the exact method use a seeded Monte Carlo p-value instead.
crosstab_fisher <- function(counts, simulations) {
  exact <- tryCatch(stats::fisher.test(counts, workspace = 2e7)$p.value, error = function(e) NULL)
  if (!is.null(exact)) return(list(p = exact, simulated = FALSE))
  old <- if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv())
  on.exit(if (is.null(old)) suppressWarnings(rm(".Random.seed", envir = globalenv())) else assign(".Random.seed", old, globalenv()), add = TRUE)
  set.seed(1922, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  list(p = stats::fisher.test(counts, simulate.p.value = TRUE, B = simulations)$p.value, simulated = TRUE)
}
crosstab_compute <- function(x, y, fisher = TRUE, simulations = 100000L) {
  keep <- !is.na(x) & !is.na(y) & nzchar(trimws(as.character(x))) & nzchar(trimws(as.character(y)))
  counts <- table(droplevels(as.factor(x)[keep]), droplevels(as.factor(y)[keep]))
  counts <- matrix(as.integer(counts), nrow(counts), dimnames = unname(dimnames(counts)))
  out <- list(counts = counts, used = sum(keep), excluded = sum(!keep))
  if (min(dim(counts)) < 2L) return(out)
  test <- suppressWarnings(stats::chisq.test(counts, correct = FALSE))
  out$expected <- unname(test$expected)
  dimnames(out$expected) <- dimnames(counts)
  out$pearson <- c(statistic = unname(test$statistic), df = unname(test$parameter), p = test$p.value)
  if (all(dim(counts) == 2L)) {
    corrected <- suppressWarnings(stats::chisq.test(counts, correct = TRUE))
    out$corrected <- c(statistic = unname(corrected$statistic), df = unname(corrected$parameter), p = corrected$p.value)
    out$phi <- sqrt(unname(test$statistic) / sum(counts))
  }
  out$cramer_v <- sqrt(unname(test$statistic) / sum(counts) / (min(dim(counts)) - 1))
  if (isTRUE(fisher)) out$fisher <- crosstab_fisher(counts, simulations)
  out
}

plot_crosstab <- function(counts, row, column) {
  colours <- rep(c("#5B21B6", "#E69F00", "#009E73", "#0072B2", "#CC79A7", "#D55E00", "#56B4E9", "#7D8792"), length.out = ncol(counts))
  key_columns <- min(ncol(counts), 4L)
  graphics::layout(matrix(1:2, 2), heights = c(1, graphics::lcm(2.54 * (0.45 + 0.22 * ceiling(ncol(counts) / key_columns)))))
  old <- graphics::par(mar = c(4.6, 4.4, 1, 1), mgp = c(2.7, 0.7, 0))
  on.exit({ graphics::par(old); graphics::layout(1) }, add = TRUE)
  middle <- graphics::barplot(t(counts), beside = TRUE, col = colours, border = NA, las = 1, axisnames = FALSE,
    ylim = c(0, max(counts) * 1.12), ylab = "จำนวน", col.axis = "#1F2937", col.lab = "#1F2937")
  graphics::abline(h = 0, col = "#1F2937")
  if (length(counts) <= 40L) graphics::text(middle, t(counts), t(counts), pos = 3, offset = 0.25, cex = 0.75, col = "#1F2937")
  plot_axis_labels(colMeans(middle), rownames(counts))
  graphics::title(xlab = row, line = 3.4, col.lab = "#1F2937")
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::legend("center", paste0(colnames(counts), "   "), fill = colours, border = NA, bty = "n", ncol = key_columns, title = column, cex = 0.9)
  invisible(NULL)
}

crosstab_analysis <- function(data, row, column, chisq = TRUE, corrected = FALSE, fisher = TRUE, association = TRUE,
                              observed = TRUE, expected = FALSE, percent_row = TRUE, percent_column = FALSE,
                              percent_total = FALSE, bar = FALSE) {
  assert_columns(data, c(row, column))
  if (identical(row, column)) stop("ตัวแปรแถวและตัวแปรคอลัมน์ต้องแตกต่างกัน", call. = FALSE)
  for (name in c(row, column)) {
    levels_found <- length(unique(stats::na.omit(data[[name]])))
    if (levels_found > CROSSTAB_MAX_LEVELS) stop("ตัวแปร ", name, " มี ", levels_found, " ค่า ซึ่งมากเกินไปสำหรับตารางไขว้ (ไม่เกิน ",
      CROSSTAB_MAX_LEVELS, " ค่า) กรุณาจัดกลุ่มข้อมูลก่อน", call. = FALSE)
  }
  r <- crosstab_compute(data[[row]], data[[column]], fisher, CROSSTAB_SIMULATIONS)
  if (min(dim(r$counts)) < 2L) stop("ตัวแปรแถวและตัวแปรคอลัมน์ต้องมีอย่างน้อย 2 กลุ่ม (พบ ", nrow(r$counts), " × ", ncol(r$counts),
    " หลังตัดแถวที่มีค่าสูญหาย)", call. = FALSE)
  two_by_two <- all(dim(r$counts) == 2L)

  # Every statistic as a matrix that already has its total row and column.
  with_totals <- function(m) { m <- cbind(m, rowSums(m)); rbind(m, colSums(m)) }
  n <- with_totals(r$counts)
  size <- nrow(n); wide <- ncol(n)
  percent <- function(share) matrix(paste0(format_fixed(100 * share, display_digits("percent")), "%"), size)
  cells <- list()
  if (isTRUE(observed)) cells[["จำนวน"]] <- matrix(format(n, big.mark = ",", trim = TRUE), size)
  if (isTRUE(expected)) cells[["จำนวนที่คาดหวัง"]] <- matrix(format_fixed(with_totals(r$expected), 2L), size)
  if (isTRUE(percent_row)) cells[["ร้อยละตามแถว"]] <- percent(n / n[, wide])
  if (isTRUE(percent_column)) cells[["ร้อยละตามคอลัมน์"]] <- percent(sweep(n, 2, n[size, ], "/"))
  if (isTRUE(percent_total)) cells[["ร้อยละของทั้งหมด"]] <- percent(n / n[size, wide])
  if (!length(cells)) cells[["จำนวน"]] <- matrix(format(n, big.mark = ",", trim = TRUE), size)
  row_names <- c(rownames(r$counts), "รวม")
  column_names <- c(colnames(r$counts), "รวม")
  title <- paste0(row, " × ", column, ": ", if (length(cells) == 1L) names(cells) else "")
  as_table <- function(m) stats::setNames(as.data.frame(m, stringsAsFactors = FALSE), column_names)
  first <- function(values) stats::setNames(data.frame(values, stringsAsFactors = FALSE), row)
  if (length(cells) == 1L) {
    main <- cbind(first(row_names), as_table(cells[[1L]]))
  } else if (length(cells) == 2L && isTRUE(observed) && !isTRUE(expected)) {
    combined <- matrix(paste0(cells[[1L]], " (", cells[[2L]], ")"), size)
    # The total column of row percentages is always 100%, so only the count is useful there.
    if (isTRUE(percent_row)) combined[, wide] <- cells[[1L]][, wide]
    if (isTRUE(percent_column)) combined[size, ] <- cells[[1L]][size, ]
    main <- cbind(first(row_names), as_table(combined))
    title <- paste0(title, "จำนวน (", names(cells)[2L], ")")
  } else {
    main <- do.call(rbind, lapply(seq_len(size), function(i) cbind(first(c(row_names[i], rep("", length(cells) - 1L))),
      data.frame(`ค่าที่แสดง` = names(cells), check.names = FALSE, stringsAsFactors = FALSE),
      as_table(do.call(rbind, lapply(cells, function(m) m[i, ]))))))
    rownames(main) <- NULL
    title <- paste0(row, " × ", column)
  }

  tests <- list()
  line <- function(name, value) data.frame(`การทดสอบ` = name, `ค่าสถิติ` = if (length(value) == 1L) "–" else starred_stat(value[["statistic"]], value[["p"]]),
    df = if (length(value) == 1L) "–" else format_df(value[["df"]]), `p-value` = format_p(value[["p"]]), check.names = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(chisq)) tests$pearson <- line("Pearson χ²", r$pearson)
  if (isTRUE(corrected) && two_by_two) tests$corrected <- line("χ² ปรับค่าความต่อเนื่อง", r$corrected)
  if (isTRUE(fisher)) tests$fisher <- line(paste0("Fisher's exact test", if (r$fisher$simulated) " (Monte Carlo)"), c(p = r$fisher$p))
  tables <- list(list(title = title, data = main))
  if (length(tests)) tables[[2L]] <- list(title = "ผลการทดสอบความสัมพันธ์", data = do.call(rbind, unname(tests)))
  if (isTRUE(association)) tables[[length(tables) + 1L]] <- list(title = "ขนาดความสัมพันธ์",
    data = data.frame(`ขนาดความสัมพันธ์` = c(if (two_by_two) "Phi (φ)", "Cramér's V"),
      `ค่า` = format_effect(c(if (two_by_two) r$phi, r$cramer_v)), check.names = FALSE, stringsAsFactors = FALSE))

  low <- sum(r$expected < 5)
  lowest <- format_fixed(min(r$expected), 2L)
  shows_chi <- isTRUE(chisq) || (isTRUE(corrected) && two_by_two)
  notes <- c(
    if (shows_chi) SIGNIFICANCE_NOTE,
    if (shows_chi && !low) paste0("ทุกช่องมีจำนวนที่คาดหวังตั้งแต่ 5 ขึ้นไป (ต่ำสุด ", lowest, ") จึงใช้ผลไคสแควร์ได้"),
    if (shows_chi && low) paste0("มี ", low, " จาก ", length(r$expected), " ช่อง (ร้อยละ ", format_fixed(100 * low / length(r$expected), 1L),
      ") ที่จำนวนที่คาดหวังน้อยกว่า 5 (ต่ำสุด ", lowest, ") ",
      if (low / length(r$expected) > 0.2 || min(r$expected) < 1) "แนะนำให้ใช้ผล Fisher's exact test แทนไคสแควร์" else
        "ซึ่งไม่เกินร้อยละ 20 จึงยังใช้ผลไคสแควร์ได้"),
    if (isTRUE(corrected) && !two_by_two) "ค่าปรับความต่อเนื่องใช้ได้เฉพาะตาราง 2×2 จึงไม่แสดงในผลนี้",
    if (isTRUE(fisher) && r$fisher$simulated) paste0("ตารางใหญ่เกินกว่าจะคำนวณ Fisher's exact test แบบตรง จึงประมาณค่า p ด้วยการสุ่ม ",
      format(CROSSTAB_SIMULATIONS, big.mark = ","), " ครั้ง"))
  list(table = main, tables = tables, note = paste(notes, collapse = "\n"),
    diagnostics = paste0("ใช้ข้อมูล ", r$used, " แถว", if (r$excluded) paste0(" (ตัดแถวที่มีค่าสูญหาย ", r$excluded, " แถว)")),
    methodology = unname(METHODOLOGY[["crosstab"]]),
    raw_sections = list(raw_section(paste(row, "x", column),
      c(paste0("Rows: ", row, "; columns: ", column), paste0("Used: ", r$used, "; excluded missing rows: ", r$excluded)),
      data.frame(level = rownames(r$counts), r$counts, check.names = FALSE, row.names = NULL),
      r[setdiff(names(r), c("counts", "used", "excluded"))], descriptive_title = "Observed counts")),
    visualizations = character(), crosstab = r,
    report_plots = if (isTRUE(bar)) list(list(kind = "crosstab", title = paste0("แผนภูมิแท่ง: ", row, " × ", column), file = "bar",
      width = 7, height = 4.8, counts = r$counts, row = row, column = column)))
}
