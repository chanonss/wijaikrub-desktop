# Linear regression with numeric and categorical predictors, all entered together (Enter method).
# The functions in REGRESSION_RECIPE_FUNCTIONS use base R only and are embedded in the exported script.
#
#   * categorical predictors use treatment coding: every level is compared with the first one;
#   * the standardised coefficient scales the outcome and the numeric predictors, not the categories;
#   * VIF is the generalised VIF of Fox & Monette (1992) to the power 1/df: the ordinary VIF for a numeric
#     predictor, and a value on the same scale for a category with several levels.

REGRESSION_RECIPE_FUNCTIONS <- c("regression_compute", "plot_regression_residuals", "plot_regression_qq")

regression_compute <- function(data, outcome, covariates = NULL, factors = NULL) {
  predictors <- c(covariates, factors)
  keep <- stats::complete.cases(data[c(outcome, predictors)])
  frame <- data.frame(.y = as.numeric(data[[outcome]][keep]))
  codes <- paste0(".x", seq_along(predictors))
  for (i in seq_along(predictors)) {
    x <- data[[predictors[i]]][keep]
    frame[[codes[i]]] <- if (predictors[i] %in% factors) droplevels(as.factor(x)) else as.numeric(x)
  }
  coding <- stats::setNames(rep(list("contr.treatment"), length(factors)), codes[predictors %in% factors])
  fit <- stats::lm(stats::reformulate(codes, ".y"), data = frame, contrasts = if (length(coding)) coding)
  df <- stats::df.residual(fit)
  if (anyNA(stats::coef(fit)) || df < 1) return(list(estimable = !anyNA(stats::coef(fit)), df = df, used = nrow(frame), excluded = sum(!keep)))
  table <- summary(fit)$coefficients
  term <- fit$assign
  X <- stats::model.matrix(fit)
  level <- reference <- rep(NA_character_, length(term))
  scale <- rep(1, length(term))
  for (i in seq_along(predictors)) {
    at <- which(term == i)
    if (predictors[i] %in% factors) {
      level[at] <- levels(frame[[codes[i]]])[-1L]
      reference[at] <- levels(frame[[codes[i]]])[1L]
    } else scale[at] <- stats::sd(frame[[codes[i]]])
  }
  correlations <- stats::cor(X[, -1L, drop = FALSE])
  vif <- vapply(seq_along(predictors), function(i) {
    at <- which(term[-1L] == i)
    if (length(predictors) == 1L) return(1)
    (det(correlations[at, at, drop = FALSE]) * det(correlations[-at, -at, drop = FALSE]) / det(correlations))^(1 / length(at))
  }, 0)
  margin <- stats::qt(0.975, df) * table[, 2L]
  overall <- summary(fit)$fstatistic
  residuals <- unname(stats::residuals(fit))
  list(estimable = TRUE, df = df, used = nrow(frame), excluded = sum(!keep),
    coefficients = data.frame(variable = c("(Intercept)", predictors)[term + 1L], level = level, reference = reference,
      b = table[, 1L], se = table[, 2L], beta = c(NA, (table[, 1L] * scale / stats::sd(frame$.y))[-1L]), t = table[, 3L], p = table[, 4L],
      lower = table[, 1L] - margin, upper = table[, 1L] + margin, vif = c(NA, vif)[term + 1L], row.names = NULL, stringsAsFactors = FALSE),
    fit = c(r = sqrt(summary(fit)$r.squared), r2 = summary(fit)$r.squared, adjusted_r2 = summary(fit)$adj.r.squared,
      f = overall[[1L]], df1 = overall[[2L]], df2 = overall[[3L]], p = stats::pf(overall[[1L]], overall[[2L]], overall[[3L]], lower.tail = FALSE)),
    shapiro = if (length(residuals) >= 3L && length(residuals) <= 5000L) {
      test <- stats::shapiro.test(residuals); c(statistic = unname(test$statistic), p = test$p.value)
    },
    durbin_watson = sum(diff(residuals)^2) / sum(residuals^2), fitted = unname(stats::fitted(fit)), residuals = residuals)
}

plot_regression_residuals <- function(fitted, residuals) {
  old <- graphics::par(mar = c(4.4, 4.6, 1, 1), mgp = c(2.9, 0.7, 0))
  on.exit(graphics::par(old), add = TRUE)
  graphics::plot(fitted, residuals, pch = 19, cex = 0.8, col = "#5B21B6A6", bty = "l", las = 1, xlab = "ค่าที่ทำนาย", ylab = "Residual",
    col.axis = "#1F2937", col.lab = "#1F2937")
  graphics::abline(h = 0, lty = 2, col = "#C2410C")
  invisible(NULL)
}
plot_regression_qq <- function(residuals, ylab = "Standardized residual") {
  old <- graphics::par(mar = c(4.4, 4.6, 1, 1), mgp = c(2.9, 0.7, 0))
  on.exit(graphics::par(old), add = TRUE)
  standardised <- (residuals - mean(residuals)) / stats::sd(residuals)
  stats::qqnorm(standardised, main = "", pch = 19, cex = 0.8, col = "#5B21B6A6", bty = "l", las = 1, xlab = "ค่าตามการแจกแจงปกติ",
    ylab = ylab, col.axis = "#1F2937", col.lab = "#1F2937")
  graphics::abline(0, 1, lty = 2, col = "#C2410C")
  invisible(NULL)
}

regression_analysis <- function(data, outcome, covariates = NULL, factors = NULL, fit = TRUE, f_test = TRUE, beta = TRUE,
                                ci = FALSE, equation = TRUE, vif = TRUE, shapiro = TRUE, durbin = FALSE,
                                residual_plot = TRUE, qq_plot = FALSE) {
  predictors <- c(covariates, factors)
  if (!length(predictors)) stop("กรุณาเลือกตัวแปรต้นอย่างน้อย 1 ตัว", call. = FALSE)
  if (anyDuplicated(c(outcome, predictors))) stop("แต่ละช่องต้องเลือกคอลัมน์ที่ไม่ซ้ำกัน", call. = FALSE)
  assert_numeric(data, c(outcome, covariates))
  assert_columns(data, factors)
  complete <- data[stats::complete.cases(data[c(outcome, predictors)]), c(outcome, predictors), drop = FALSE]
  if (nrow(complete) < 3L) stop("มีแถวที่ข้อมูลครบเพียง ", nrow(complete), " แถว ไม่พอสำหรับวิเคราะห์การถดถอย กรุณาตรวจสอบค่าสูญหาย", call. = FALSE)
  for (name in c(outcome, covariates)) {
    assert_finite(complete[[name]], paste0("ตัวแปร ", name))
    if (near_zero_variance(complete[[name]])) stop("ตัวแปร ", name, " มีค่าเท่ากันทุกแถว จึงวิเคราะห์การถดถอยไม่ได้ กรุณานำออก", call. = FALSE)
  }
  for (name in factors) {
    found <- length(unique(complete[[name]]))
    if (found < 2L) stop("ตัวแปรกลุ่ม ", name, " มีเพียงกลุ่มเดียว กรุณานำออก", call. = FALSE)
    if (found > CROSSTAB_MAX_LEVELS) stop("ตัวแปรกลุ่ม ", name, " มี ", found, " กลุ่ม ซึ่งมากเกินไป หากเป็นตัวเลขให้ใส่ในช่องตัวแปรต้นที่เป็นตัวเลข", call. = FALSE)
  }
  r <- regression_compute(data, outcome, covariates, factors)
  if (!r$estimable) stop("ตัวแปรต้นบางตัวซ้ำซ้อนกันอย่างสมบูรณ์ (ตัวหนึ่งคำนวณได้จากตัวอื่น) กรุณานำตัวที่ซ้ำออก", call. = FALSE)
  if (r$df < 1L) stop("จำนวนแถวน้อยเกินไปเมื่อเทียบกับจำนวนตัวแปรต้น (มี ", r$used, " แถว)", call. = FALSE)
  if (stats::sd(r$residuals) <= stats::sd(complete[[outcome]]) * 1e-8)
    stop("ตัวแปรต้นทำนายตัวแปรตามได้พอดีทุกแถว จึงทดสอบนัยสำคัญไม่ได้ กรุณาตรวจสอบว่าเลือกตัวแปรถูกต้อง", call. = FALSE)

  overall <- r$fit
  a <- r$coefficients
  names_shown <- ifelse(a$variable == "(Intercept)" & seq_len(nrow(a)) == 1L, "ค่าคงที่",
    ifelse(is.na(a$level), a$variable, paste0(a$variable, ": ", a$level, " (เทียบกับ ", a$reference, ")")))
  dash <- function(values) ifelse(is.na(values), "–", format_effect(values))
  tables <- list()
  if (isTRUE(fit) || isTRUE(f_test)) {
    model <- list()
    if (isTRUE(fit)) model <- list(R = format_effect(overall[["r"]]), `R²` = format_effect(overall[["r2"]]), `R² ปรับแล้ว` = format_effect(overall[["adjusted_r2"]]))
    if (isTRUE(f_test)) model <- c(model, list(F = starred_stat(overall[["f"]], overall[["p"]]),
      df = paste0(overall[["df1"]], ", ", overall[["df2"]]), `p-value` = format_p(overall[["p"]])))
    tables[[1L]] <- list(title = paste0("สรุปแบบจำลอง: ", outcome), data = as.data.frame(model, check.names = FALSE, stringsAsFactors = FALSE))
  }
  coefficients <- data.frame(`ตัวแปร` = names_shown, b = format_effect(a$b), `S.E.` = format_effect(a$se), check.names = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(ci)) { coefficients[["95% CI ต่ำสุด"]] <- format_effect(a$lower); coefficients[["95% CI สูงสุด"]] <- format_effect(a$upper) }
  if (isTRUE(beta)) coefficients[["β"]] <- dash(a$beta)
  coefficients$t <- starred_stat(a$t, a$p)
  coefficients[["p-value"]] <- vapply(a$p, format_p, "")
  if (isTRUE(vif)) coefficients$VIF <- ifelse(is.na(a$vif), "–", format_fixed(a$vif, 2L))
  tables[[length(tables) + 1L]] <- list(title = "สัมประสิทธิ์การถดถอย", data = coefficients)
  checks <- rbind(
    if (isTRUE(shapiro) && !is.null(r$shapiro)) c("การแจกแจงปกติของค่าคลาดเคลื่อน (Shapiro-Wilk)", format_effect(r$shapiro[["statistic"]]), format_p(r$shapiro[["p"]])),
    if (isTRUE(durbin)) c("ความเป็นอิสระของค่าคลาดเคลื่อน (Durbin-Watson)", format_effect(r$durbin_watson), "–"))
  if (length(checks)) tables[[length(tables) + 1L]] <- list(title = "ผลตรวจข้อตกลงเบื้องต้น",
    data = stats::setNames(as.data.frame(checks, stringsAsFactors = FALSE), c("การตรวจ", "ค่าสถิติ", "p-value")))

  parts <- ifelse(is.na(a$level), a$variable, paste0("[", a$variable, " = ", a$level, "]"))[-1L]
  formula <- paste0(outcome, " = ", sub("^-", "\u2212", format_effect(a$b[1L])), paste0(ifelse(a$b[-1L] < 0, " \u2212 ", " + "), format_effect(abs(a$b[-1L])), " × ", parts, collapse = ""))
  high <- unique(a$variable[!is.na(a$vif) & a$vif >= 10])
  notes <- c(SIGNIFICANCE_NOTE,
    if (isTRUE(equation)) paste0("สมการ: ", formula),
    if (isTRUE(equation) && length(factors)) "[กลุ่ม] มีค่า 1 เมื่ออยู่ในกลุ่มนั้น และ 0 เมื่อไม่ใช่",
    if (isTRUE(beta) && length(factors)) "β ของตัวแปรกลุ่มปรับมาตรฐานเฉพาะตัวแปรตาม",
    if (isTRUE(vif) && length(high)) paste0("VIF ตั้งแต่ 10 ขึ้นไปแสดงว่าตัวแปรต้นซ้ำซ้อนกันมาก: ", paste(high, collapse = ", ")),
    if (isTRUE(shapiro) && is.null(r$shapiro)) "Shapiro-Wilk ใช้ได้กับข้อมูลไม่เกิน 5,000 แถว จึงไม่แสดงในผลนี้",
    if (isTRUE(durbin)) "Durbin-Watson ใกล้ 2 แสดงว่าค่าคลาดเคลื่อนเป็นอิสระต่อกัน (ค่านี้ขึ้นกับลำดับแถวของข้อมูล)")
  plots <- c(
    if (isTRUE(residual_plot)) list(list(kind = "residual", title = "Residual plot", file = "residual", width = 6.5, height = 4.2, fitted = r$fitted, residuals = r$residuals)),
    if (isTRUE(qq_plot)) list(list(kind = "qq", title = "Q-Q plot", file = "qq", width = 6.5, height = 4.6, residuals = r$residuals)))
  list(table = coefficients, tables = tables, note = paste(notes, collapse = "\n"),
    diagnostics = np_usage(outcome, r$used, r$excluded), methodology = unname(METHODOLOGY[["regression"]]),
    raw_sections = list(raw_section(outcome, c(paste0("Response: ", outcome, "; predictors: ", paste(predictors, collapse = ", ")),
        "Model: lm(), all predictors entered together; categories compared with their first level.",
        paste0("Used: ", r$used, "; excluded missing rows: ", r$excluded)),
      raw_descriptive_summary(as.list(complete[c(outcome, covariates)])),
      list("Model" = r$fit, "Coefficients" = a, "Shapiro-Wilk (residuals)" = r$shapiro, "Durbin-Watson" = r$durbin_watson))),
    visualizations = character(), regression = r, report_plots = plots)
}
