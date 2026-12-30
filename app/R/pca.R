# Principal component analysis of the correlation matrix, in base R (no extra package).
# The functions listed in PCA_RECIPE_FUNCTIONS use only base R, so the exported standalone
# script embeds them unchanged.
#
#   * rows with any missing value among the chosen variables are left out (listwise);
#   * varimax and promax (power 4) start from stats::varimax with Kaiser normalisation;
#   * quartimax and oblimin (gamma = 0, "direct quartimin") are found by gradient projection,
#     Jennrich (2001, 2002), without normalisation;
#   * parallel analysis (Horn, 1965) compares each eigenvalue with the mean eigenvalue of random
#     normal data of the same size and keeps the leading components that are larger;
#   * component scores are exact PCA scores (mean 0, S.D. 1), rotated with the loadings.

PCA_ROTATIONS <- c(varimax = "Varimax", quartimax = "Quartimax", promax = "Promax", oblimin = "Oblimin", none = "ไม่หมุนแกน (None)")
PCA_SIMULATIONS <- 1000L
PCA_MAX_LABELS <- 30L
PCA_RECIPE_FUNCTIONS <- c("pca_rotate_gradient", "pca_rotate", "pca_parallel", "pca_kmo", "pca_bartlett", "pca_compute",
  "plot_pca_scree", "plot_pca_biplot")

# Minimises a rotation criterion. Returns the rotated loadings and the component correlations.
pca_rotate_gradient <- function(loadings, method) {
  k <- ncol(loadings)
  oblique <- identical(method, "oblimin")
  others <- 1 - diag(k)
  evaluate <- function(turn) {
    rotated <- if (oblique) loadings %*% t(solve(turn)) else loadings %*% turn
    if (oblique) {
      cross <- rotated^2 %*% others
      value <- sum(rotated^2 * cross) / 4
      slope <- -t(t(rotated) %*% (rotated * cross) %*% solve(turn))
    } else {
      value <- -sum(rotated^4) / 4
      slope <- -t(loadings) %*% rotated^3
    }
    list(rotated = rotated, value = value, slope = slope)
  }
  project <- function(x) if (oblique) sweep(x, 2, sqrt(colSums(x^2)), "/") else { s <- svd(x); s$u %*% t(s$v) }
  turn <- diag(k)
  current <- evaluate(turn)
  step <- 1
  for (iteration in seq_len(2000L)) {
    direction <- if (oblique) current$slope - sweep(turn, 2, colSums(turn * current$slope), "*") else {
      m <- crossprod(turn, current$slope)
      current$slope - turn %*% (m + t(m)) / 2
    }
    size <- sqrt(sum(direction^2))
    if (size < 1e-8) break
    step <- 2 * step
    improved <- FALSE
    for (attempt in 1:40) {
      candidate <- project(turn - step * direction)
      trial <- tryCatch(evaluate(candidate), error = function(e) NULL)
      if (!is.null(trial) && trial$value < current$value - 0.5 * size^2 * step) { improved <- TRUE; break }
      step <- step / 2
    }
    if (!improved) break
    turn <- candidate
    current <- trial
  }
  list(loadings = current$rotated, phi = if (oblique) crossprod(turn) else diag(k))
}

pca_rotate <- function(loadings, rotation) {
  k <- ncol(loadings)
  if (k < 2L || identical(rotation, "none")) return(list(loadings = loadings, phi = diag(k)))
  if (rotation %in% c("quartimax", "oblimin")) return(pca_rotate_gradient(loadings, rotation))
  start <- unclass(stats::varimax(loadings)$loadings)
  if (identical(rotation, "varimax")) return(list(loadings = start, phi = diag(k)))
  turn <- stats::lm.fit(start, start * abs(start)^3)$coefficients
  turn <- turn %*% diag(sqrt(diag(solve(crossprod(turn)))), k)
  back <- solve(turn)
  list(loadings = start %*% turn, phi = back %*% t(back))
}

# Mean eigenvalues of random normal data. The fixed seed gives the same answer every time, and
# the caller's random numbers are left untouched.
pca_parallel <- function(n, p, simulations = 1000L) {
  old <- if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv())
  on.exit(if (is.null(old)) suppressWarnings(rm(".Random.seed", envir = globalenv())) else assign(".Random.seed", old, globalenv()), add = TRUE)
  set.seed(1965, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  values <- if (n - 1L >= p) {
    # The scatter matrix of normal data is Wishart, so the rows themselves need not be drawn.
    apply(stats::rWishart(simulations, n - 1, diag(p)), 3, function(s)
      eigen(stats::cov2cor(s), symmetric = TRUE, only.values = TRUE)$values)
  } else replicate(simulations, eigen(stats::cor(matrix(stats::rnorm(n * p), n)), symmetric = TRUE, only.values = TRUE)$values)
  rowMeans(values)
}

# Kaiser-Meyer-Olkin measure: overall and for each variable. NULL when the matrix has no inverse.
pca_kmo <- function(correlations) {
  inverse <- tryCatch(solve(correlations), error = function(e) NULL)
  if (is.null(inverse) || any(diag(inverse) <= 0)) return(NULL)
  partial <- stats::cov2cor(inverse)^2
  simple <- correlations^2
  diag(partial) <- diag(simple) <- 0
  list(overall = sum(simple) / (sum(simple) + sum(partial)), each = colSums(simple) / (colSums(simple) + colSums(partial)))
}

pca_bartlett <- function(correlations, n) {
  p <- ncol(correlations)
  log_determinant <- as.numeric(determinant(correlations, logarithm = TRUE)$modulus)
  chi <- -(n - 1 - (2 * p + 5) / 6) * log_determinant
  df <- p * (p - 1) / 2
  c(chi_square = chi, df = df, p_value = stats::pchisq(chi, df, lower.tail = FALSE))
}

pca_compute <- function(data, variables, rotation = "varimax", number = "parallel", min_eigen = 1, components = 1) {
  x <- as.matrix(data[variables])
  storage.mode(x) <- "double"
  complete <- rowSums(!is.finite(x)) == 0
  x <- x[complete, , drop = FALSE]
  n <- nrow(x)
  p <- ncol(x)
  center <- colMeans(x)
  spread <- apply(x, 2, stats::sd)
  z <- sweep(sweep(x, 2, center), 2, spread, "/")
  correlations <- stats::cor(x)
  parts <- eigen(correlations, symmetric = TRUE)
  values <- pmax(parts$values, 0)
  available <- sum(values > 1e-8)
  random <- if (identical(number, "parallel")) pca_parallel(n, p)
  wanted <- switch(number,
    parallel = sum(cumprod(values > random)),
    eigen = sum(values > min_eigen),
    as.integer(components))
  k <- max(1L, min(wanted, available))
  start <- parts$vectors[, seq_len(k), drop = FALSE] %*% diag(sqrt(values[seq_len(k)]), k)
  start <- start %*% diag(ifelse(colSums(start) < 0, -1, 1), k)
  fit <- pca_rotate(start, rotation)
  # Components point towards their positive side and are ordered by the variance they explain.
  sign <- diag(ifelse(colSums(fit$loadings) < 0, -1, 1), k)
  loadings <- fit$loadings %*% sign
  phi <- sign %*% fit$phi %*% sign
  explained <- colSums(loadings * (loadings %*% phi))
  order <- order(-explained)
  loadings <- loadings[, order, drop = FALSE]
  phi <- phi[order, order, drop = FALSE]
  structure <- loadings %*% phi
  # Weights W with scores = z %*% W; no inverse of the correlation matrix is needed.
  inner <- diag(1 / values[seq_len(k)], k)
  weights <- start %*% inner %*% t(solve(inner %*% crossprod(start, loadings)))
  dimnames(loadings) <- dimnames(structure) <- dimnames(weights) <- list(variables, seq_len(k))
  dimnames(phi) <- list(seq_len(k), seq_len(k))
  list(used = n, excluded = sum(!complete), complete = complete, wanted = wanted, available = available, components = k,
    correlations = correlations, eigenvalues = values, random_eigenvalues = random, loadings = loadings,
    structure = structure, uniqueness = 1 - rowSums(loadings * structure), component_correlations = phi,
    explained = explained[order], center = center, spread = spread, weights = weights, scores = z %*% weights,
    kmo = if (available == p) pca_kmo(correlations), bartlett = if (available == p) pca_bartlett(correlations, n))
}

plot_pca_scree <- function(eigenvalues, random = NULL, cutoff = NULL) {
  n <- length(eigenvalues)
  old <- graphics::par(mar = c(4.2, 4.4, 1, 1), mgp = c(2.7, 0.7, 0))
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(seq_len(n), eigenvalues, type = "n", ylim = c(0, max(eigenvalues, random, cutoff) * 1.08), bty = "l", las = 1,
    xaxt = "n", xlab = "องค์ประกอบ (Component)", ylab = "Eigenvalue", col.axis = "#1F2937", col.lab = "#1F2937")
  graphics::axis(1, unique(round(pretty(seq_len(n), min(n, 12)))[round(pretty(seq_len(n), min(n, 12))) >= 1]), col.axis = "#1F2937")
  if (!is.null(random)) graphics::lines(seq_len(n), random, type = "b", pch = 1, lty = 2, lwd = 2, col = "#C2410C")
  if (!is.null(cutoff)) graphics::abline(h = cutoff, lty = 2, lwd = 2, col = "#C2410C")
  graphics::lines(seq_len(n), eigenvalues, type = "o", pch = 19, lwd = 2, col = "#5B21B6")
  second <- if (!is.null(random)) "ข้อมูลสุ่ม (parallel analysis)" else if (!is.null(cutoff)) paste("เกณฑ์ eigenvalue =", format(cutoff))
  graphics::legend("topright", c("ข้อมูลจริง", second), lty = c(1, if (!is.null(second)) 2), lwd = 2,
    pch = c(19, if (!is.null(random)) 1 else if (!is.null(second)) NA), col = c("#5B21B6", if (!is.null(second)) "#C2410C"), bty = "n")
  invisible(NULL)
}

# Points = rows (component scores), arrows = correlation of each variable with components 1 and 2.
# Each distinct label is written once, at the mean position of its rows.
plot_pca_biplot <- function(scores, structure, percent, labels = NULL, max_labels = 30L) {
  points <- scores[, 1:2, drop = FALSE]
  arrows <- structure[, 1:2, drop = FALSE]
  limit <- max(abs(points)) * 1.12
  scale <- limit * 0.72 / max(sqrt(rowSums(arrows^2)))
  old <- graphics::par(mar = c(4.2, 4.4, 1, 1), mgp = c(2.7, 0.7, 0), pty = "s")
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(points, type = "n", xlim = c(-limit, limit), ylim = c(-limit, limit), asp = 1, las = 1, bty = "l",
    xlab = sprintf("องค์ประกอบ 1 (%.1f%%)", percent[1]), ylab = sprintf("องค์ประกอบ 2 (%.1f%%)", percent[2]),
    col.axis = "#1F2937", col.lab = "#1F2937")
  graphics::abline(h = 0, v = 0, col = "#D5DAE2")
  graphics::points(points, pch = 19, cex = 0.7, col = "#7D879780")
  groups <- if (!is.null(labels)) unique(as.character(labels[!is.na(labels)]))
  if (length(groups) > max_labels) groups <- NULL
  middles <- do.call(rbind, lapply(groups, function(group) colMeans(points[which(as.character(labels) == group), , drop = FALSE])))
  # Moves labels apart: each one takes the first free place around its point, clear of the markers.
  marker <- limit * 0.025
  marks <- do.call(rbind, c(lapply(seq(0.3, 1, by = 0.1), function(part) arrows * scale * part), list(middles)))
  taken <- cbind(marks[, 1] - marker, marks[, 1] + marker, marks[, 2] - marker, marks[, 2] + marker)
  write <- function(x, y, text, colour, bold, outward = c(0, 1)) {
    size <- 0.85
    width <- graphics::strwidth(text, cex = size, font = if (bold) 2 else 1) / 2
    height <- graphics::strheight("กี", cex = size) / 2 * 1.5
    turn <- atan2(outward[2], outward[1])
    best <- NULL
    places <- expand.grid(angle = turn + c(0, 0.5, -0.5, 1, -1, 1.6, -1.6, 2.4, -2.4, pi), distance = c(1.5, 2.2, 3, 4, 5.5, 7))
    for (place in seq_len(nrow(places))) {
      angle <- places$angle[place]
      distance <- places$distance[place]
      cx <- x + cos(angle) * (width + height * 0.6 * distance)
      cy <- y + sin(angle) * height * 1.3 * distance
      cx <- max(-limit + width, min(limit - width, cx)); cy <- max(-limit + height, min(limit - height, cy))
      box <- c(cx - width, cx + width, cy - height, cy + height)
      free <- !any(taken[, 1] < box[2] & taken[, 2] > box[1] & taken[, 3] < box[4] & taken[, 4] > box[3])
      if (is.null(best)) best <- box
      if (free) { best <- box; break }
    }
    taken <<- rbind(taken, best)
    nudge <- height * 0.12
    for (halo in seq(0, 2 * pi, length.out = 13)[-1]) graphics::text(mean(best[1:2]) + cos(halo) * nudge,
      mean(best[3:4]) + sin(halo) * nudge, text, cex = size, col = "white", font = if (bold) 2 else 1)
    graphics::text(mean(best[1:2]), mean(best[3:4]), text, cex = size, col = colour, font = if (bold) 2 else 1)
  }
  for (i in seq_len(nrow(arrows))) if (sum(arrows[i, ]^2) > 1e-6)
    graphics::arrows(0, 0, arrows[i, 1] * scale, arrows[i, 2] * scale, length = 0.08, lwd = 1.6, col = "#5B21B6")
  for (i in seq_len(nrow(arrows))) {
    name <- rownames(arrows)[i]
    if (nchar(name) > 24L) name <- paste0(substr(name, 1L, 23L), "\u2026")
    write(arrows[i, 1] * scale, arrows[i, 2] * scale, name, "#5B21B6", FALSE, arrows[i, ])
  }
  if (length(groups)) graphics::points(middles, pch = 18, cex = 1.6, col = "#C2410C")
  for (i in seq_along(groups)) write(middles[i, 1], middles[i, 2], groups[i], "#9A3412", TRUE)
  invisible(NULL)
}

draw_pca_plot <- function(plot) {
  if (identical(plot$kind, "scree")) plot_pca_scree(plot$eigenvalues, plot$random, plot$cutoff)
  else plot_pca_biplot(plot$scores, plot$structure, plot$percent, plot$labels, PCA_MAX_LABELS)
}
pca_plot_png <- function(plot, file, res = 200) penalty_png(file, plot$width, plot$height, function() draw_pca_plot(plot), res = res)
pca_word_size <- function(plot) { width <- min(6, plot$width); c(width, width * plot$height / plot$width) }

pca_analysis <- function(data, variables, rotation = "varimax", number = "parallel", min_eigen = 1, components = 1,
                         hide = 0.3, sort = FALSE, kmo = TRUE, bartlett = TRUE, summary = TRUE, correlations = FALSE,
                         eigenvalues = FALSE, scree = FALSE, biplot = FALSE, biplot_label = NULL) {
  variables <- unique(as.character(variables))
  if (length(variables) < 3L) stop("กรุณาเลือกตัวแปรอย่างน้อย 3 ตัว", call. = FALSE)
  assert_columns(data, variables)
  if (!rotation %in% names(PCA_ROTATIONS)) stop("ไม่รู้จักวิธีหมุนแกนที่เลือก", call. = FALSE)
  if (!number %in% c("parallel", "eigen", "fixed")) stop("ไม่รู้จักวิธีกำหนดจำนวนองค์ประกอบที่เลือก", call. = FALSE)
  text_columns <- variables[!vapply(data[variables], is.numeric, logical(1))]
  if (length(text_columns)) stop("ตัวแปรต้องเป็นตัวเลข กรุณาตรวจสอบคอลัมน์: ", paste(text_columns, collapse = ", "), call. = FALSE)
  if (number == "fixed" && (!is.numeric(components) || components < 1 || components > length(variables) || components != round(components)))
    stop("จำนวนองค์ประกอบต้องเป็นจำนวนเต็ม 1 ถึง ", length(variables), call. = FALSE)
  if (number == "eigen" && (!is.numeric(min_eigen) || min_eigen < 0)) stop("เกณฑ์ eigenvalue ต้องไม่ติดลบ", call. = FALSE)
  if (!is.numeric(hide) || hide < 0 || hide > 1) stop("ค่าที่ใช้ซ่อนน้ำหนักต้องอยู่ระหว่าง 0 ถึง 1", call. = FALSE)

  answers <- as.matrix(data[variables])
  complete <- rowSums(!is.finite(answers)) == 0
  if (sum(complete) < 3L)
    stop("มีแถวที่ข้อมูลครบทุกตัวแปรเพียง ", sum(complete), " แถว (ต้องมีอย่างน้อย 3 แถว) กรุณาตรวจสอบค่าสูญหาย", call. = FALSE)
  constant <- variables[apply(answers[complete, , drop = FALSE], 2, near_zero_variance)]
  if (length(constant)) stop("ตัวแปรต่อไปนี้มีค่าเหมือนกันทุกแถว จึงทำ PCA ไม่ได้ กรุณานำออก: ", paste(constant, collapse = ", "), call. = FALSE)

  computed <- pca_compute(data, variables, rotation, number, min_eigen, components)
  if (number == "eigen" && computed$wanted < 1L)
    stop("ไม่มีองค์ประกอบใดที่ eigenvalue มากกว่า ", format(min_eigen), " กรุณาลดเกณฑ์", call. = FALSE)
  k <- computed$components
  p <- length(variables)
  oblique <- k > 1L && rotation %in% c("promax", "oblimin")
  digits <- display_digits("other")
  value <- function(x) sub("^-(0\\.?0*)$", "\\1", format_fixed(x, if (is.na(digits)) 3L else digits))
  percent <- function(x) format_fixed(x, 1L)
  frame <- function(columns) data.frame(columns, check.names = FALSE, stringsAsFactors = FALSE)
  names_k <- paste("องค์ประกอบ", seq_len(k))

  rows <- seq_len(p)
  if (isTRUE(sort)) {
    home <- max.col(abs(computed$loadings), ties.method = "first")
    rows <- order(home, -abs(computed$loadings[cbind(rows, home)]))
  }
  shown <- lapply(seq_len(k), function(j) {
    x <- computed$loadings[rows, j]
    ifelse(abs(x) < hide, "", value(x))
  })
  tables <- list(list(title = "น้ำหนักองค์ประกอบ (Component loadings)",
    data = frame(c(list(`ตัวแปร` = variables[rows]), stats::setNames(shown, names_k), list(Uniqueness = value(computed$uniqueness[rows]))))))
  add <- function(title, columns) tables[[length(tables) + 1L]] <<- list(title = title, data = frame(columns))
  share <- computed$explained / p * 100
  if (isTRUE(summary)) add("สรุปองค์ประกอบ (Component summary)", list(`องค์ประกอบ` = as.character(seq_len(k)),
    `SS loadings` = value(computed$explained), `% ความแปรปรวน` = percent(share), `% สะสม` = percent(cumsum(share))))
  test <- computed$bartlett
  measure <- computed$kmo
  checks <- c(
    if (isTRUE(kmo) && !is.null(measure)) list(`KMO ทั้งชุด` = value(measure$overall)),
    if (isTRUE(bartlett) && !is.null(test)) list(
      `χ² (Bartlett)` = paste0(format_fixed(test[["chi_square"]], 2L), if (test[["p_value"]] <= HET_ANALYTICS_ALPHA) "*"),
      df = as.character(test[["df"]]), `p-value` = format_p(test[["p_value"]])))
  if (length(checks)) add(if (length(checks) == 1L) "ค่า KMO" else if (length(checks) == 3L) "Bartlett's test of sphericity" else
    "KMO และ Bartlett's test", checks)
  if (isTRUE(kmo) && !is.null(measure)) add("ค่า KMO รายตัวแปร (MSA)", list(`ตัวแปร` = variables[rows], KMO = value(measure$each[rows])))
  if (isTRUE(correlations) && k > 1L) add("สหสัมพันธ์ระหว่างองค์ประกอบ (Component correlations)",
    c(list(`องค์ประกอบ` = as.character(seq_len(k))), stats::setNames(lapply(seq_len(k), function(j)
      ifelse(seq_len(k) > j, "", ifelse(seq_len(k) == j, "—", value(computed$component_correlations[, j])))), as.character(seq_len(k)))))
  if (isTRUE(eigenvalues)) add("Eigenvalue เริ่มต้น (Initial eigenvalues)", c(list(`องค์ประกอบ` = as.character(seq_len(p)),
    Eigenvalue = value(computed$eigenvalues), `% ความแปรปรวน` = percent(computed$eigenvalues / p * 100),
    `% สะสม` = percent(cumsum(computed$eigenvalues) / p * 100)),
    if (!is.null(computed$random_eigenvalues)) list(`Eigenvalue ของข้อมูลสุ่ม` = value(computed$random_eigenvalues))))

  plots <- list()
  if (isTRUE(scree)) plots[[1L]] <- list(title = "Scree plot", kind = "scree", file = "scree", width = 6.5, height = 4.6,
    eigenvalues = computed$eigenvalues, random = computed$random_eigenvalues, cutoff = if (number == "eigen") min_eigen)
  label_values <- if (length(biplot_label) == 1L && biplot_label %in% names(data)) data[[biplot_label]][computed$complete]
  too_many <- length(unique(stats::na.omit(label_values))) > PCA_MAX_LABELS
  if (isTRUE(biplot) && k > 1L) plots[[length(plots) + 1L]] <- list(title = "Biplot", kind = "biplot", file = "biplot",
    width = 6.5, height = 6.5, scores = computed$scores, structure = computed$structure, percent = share, labels = label_values)

  starred <- isTRUE(bartlett) && !is.null(test) && test[["p_value"]] <= HET_ANALYTICS_ALPHA
  notes <- c(
    paste0(if (k == 1L) "มีองค์ประกอบเดียว จึงไม่มีการหมุนแกน" else if (rotation == "none") "ไม่ได้หมุนแกน" else paste("หมุนแกนแบบ", PCA_ROTATIONS[[rotation]]),
      if (hide > 0) paste0(" · ช่องว่างคือน้ำหนักที่ต่ำกว่า ", format(hide))),
    if (starred) paste0("* หมายถึง มีนัยสำคัญทางสถิติที่ระดับ ", format(HET_ANALYTICS_ALPHA)),
    if (number == "parallel" && computed$wanted < 1L) "Parallel analysis ไม่พบองค์ประกอบที่เด่นกว่าข้อมูลสุ่ม จึงแสดง 1 องค์ประกอบ ควรพิจารณาว่าข้อมูลชุดนี้เหมาะกับ PCA หรือไม่",
    if (number == "fixed" && computed$wanted > k) paste0("ข้อมูลชุดนี้มีได้ไม่เกิน ", k, " องค์ประกอบ"),
    if ((isTRUE(kmo) || isTRUE(bartlett)) && computed$available < p)
      "คำนวณ KMO และ Bartlett's test ไม่ได้ เพราะมีตัวแปรที่คำนวณได้จากตัวแปรอื่น หรือจำนวนแถวน้อยเกินไป",
    if (isTRUE(correlations) && k == 1L) "มีองค์ประกอบเดียว จึงไม่มีสหสัมพันธ์ระหว่างองค์ประกอบ" else
      if (isTRUE(correlations) && !oblique) "การหมุนแกนแบบนี้กำหนดให้องค์ประกอบไม่สัมพันธ์กัน สหสัมพันธ์จึงเป็น 0",
    if (isTRUE(biplot) && k == 1L) "Biplot ต้องมีอย่างน้อย 2 องค์ประกอบ",
    if (isTRUE(biplot) && k > 1L) "Biplot: จุดคือแต่ละแถวของข้อมูล ลูกศรคือสหสัมพันธ์ของตัวแปรกับองค์ประกอบ 1 และ 2 ยิ่งยาวยิ่งสัมพันธ์มาก",
    if (isTRUE(biplot) && k > 1L && too_many) paste0("ไม่ได้แสดงป้ายชื่อใน biplot เพราะมีมากกว่า ", PCA_MAX_LABELS, " ชื่อ"))

  full <- data.frame(variable = variables, computed$loadings, uniqueness = computed$uniqueness, check.names = FALSE, row.names = NULL)
  names(full)[1L + seq_len(k)] <- paste("component", seq_len(k))
  if (!is.null(measure)) full$kmo <- unname(measure$each)
  list(
    table = full, tables = tables, note = paste(notes, collapse = "\n"),
    diagnostics = paste0("ใช้ข้อมูลที่ครบทุกตัวแปร ", computed$used, " แถว",
      if (computed$excluded) paste0(" (ตัดแถวที่มีค่าสูญหายออก ", computed$excluded, " แถว)")),
    methodology = paste0("การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R วิเคราะห์องค์ประกอบหลัก (Principal Component Analysis) จากเมทริกซ์สหสัมพันธ์ ",
      switch(number, parallel = "กำหนดจำนวนองค์ประกอบด้วย parallel analysis ",
        eigen = paste0("คัดเลือกองค์ประกอบที่มี eigenvalue มากกว่า ", format(min_eigen), " "), paste0("กำหนดให้มี ", k, " องค์ประกอบ ")),
      if (k > 1L && rotation != "none") paste0("หมุนแกนด้วยวิธี ", PCA_ROTATIONS[[rotation]], " "),
      if (length(checks)) paste0("ตรวจสอบความเหมาะสมของข้อมูลด้วย ", paste(c(if (isTRUE(kmo)) "ค่า KMO", if (isTRUE(bartlett)) "Bartlett's test of sphericity"), collapse = " และ "), " "),
      "โดยใช้เฉพาะแถวที่มีข้อมูลครบทุกตัวแปร (listwise deletion)"),
    raw_sections = list(list(label = "Principal component analysis",
      details = paste0("Variables: ", p, "; complete rows: ", computed$used, "; excluded rows: ", computed$excluded,
        "; components: ", k, "; rotation: ", if (k > 1L) rotation else "none"),
      outputs = c(list(`Component loadings` = computed$loadings, Uniqueness = computed$uniqueness, `SS loadings` = computed$explained,
        `Component correlations` = computed$component_correlations, Eigenvalues = computed$eigenvalues),
        if (!is.null(computed$random_eigenvalues)) list(`Mean eigenvalues of random data` = computed$random_eigenvalues),
        if (!is.null(measure)) list(KMO = c(overall = measure$overall, measure$each)),
        if (!is.null(test)) list(`Bartlett's test` = test)))),
    pca_plots = plots, pca = computed[c("center", "spread", "weights", "components")], pca_variables = variables)
}

# Formula of one saved component score, in the language of "คำนวณตัวแปร". A row with a missing
# value gets an empty score, like the rows used for the analysis.
pca_score_formula <- function(result, component) {
  number <- function(x) paste0("(", format(x, digits = 17, scientific = FALSE, trim = TRUE), ")")
  name <- function(x) restore_printed(paste(deparse(as.name(x), backtick = TRUE), collapse = ""))
  slope <- result$pca$weights[, component] / result$pca$spread
  paste0(number(-sum(slope * result$pca$center)), " + ",
    paste0(number(slope), " * ", vapply(result$pca_variables, name, ""), collapse = " + "))
}
