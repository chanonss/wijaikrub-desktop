source_utf8(file.path("R", "version.R"))
HET_ANALYTICS_VERSION <- app_version()
HET_ANALYTICS_DISPLAY_VERSION <- sub("\\+.*$", "", HET_ANALYTICS_VERSION)
APP_IS_BETA <- grepl("-beta.", HET_ANALYTICS_DISPLAY_VERSION, fixed = TRUE)
HET_ANALYTICS_ALPHA <- 0.05

METHOD_LABELS <- c(
  frequency = "ตารางแจกแจงความถี่",
  one_sample = "One-sample t-test",
  independent = "Independent-sample t-test",
  paired = "Paired-sample t-test",
  anova = "One-way ANOVA",
  rcbd = "ANOVA in RCBD",
  descriptive = "สถิติเชิงพรรณนา",
  penalty = "Penalty analysis (JAR)",
  twoway = "Two-way ANOVA (Factorial)",
  factorial = "Factorial ANOVA (หลายปัจจัย)",
  correlation = "Correlation Matrix (เมทริกซ์สหสัมพันธ์)",
  reliability = "Reliability Analysis (ความเชื่อมั่นของแบบวัด)",
  pca = "Principal Component Analysis (PCA)",
  crosstab = "ตารางไขว้และไคสแควร์ (Crosstabs, χ²)",
  mann_whitney = "Mann-Whitney U test",
  wilcoxon = "Wilcoxon signed-rank test",
  kruskal = "Kruskal-Wallis test",
  friedman = "Friedman test",
  regression = "Linear Regression (ถดถอยเชิงเส้น)",
  plot_bar = "Bar Plot (แผนภูมิแท่ง)",
  plot_box = "Box Plot (แผนภาพกล่อง)",
  plot_hist = "Histogram (ฮิสโตแกรม)",
  plot_scatter = "Scatter Plot (แผนภาพการกระจาย)",
  plot_line = "Line Plot (กราฟเส้น)"
)

DESCRIPTIVE_STAT_LABELS <- c(
  n = "จำนวนข้อมูล (n)",
  frequency = "ความถี่และร้อยละ",
  mean = "ค่าเฉลี่ย",
  median = "มัธยฐาน",
  sd = "ส่วนเบี่ยงเบนมาตรฐาน",
  iqr = "พิสัยระหว่างควอไทล์ (IQR)",
  min = "ค่าต่ำสุด",
  max = "ค่าสูงสุด",
  skewness = "ความเบ้",
  kurtosis = "ความโด่งส่วนเกิน",
  shapiro = "Shapiro-Wilk"
)

METHODOLOGY <- c(
  twoway = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์ความแปรปรวนแบบสองปัจจัย (Factorial) พร้อมปฏิสัมพันธ์ระหว่างปัจจัย ",
    "ด้วยผลรวมกำลังสองแบบ Type III และเปรียบเทียบค่าเฉลี่ยด้วยฟังก์ชันของแพ็กเกจ agricolae ",
    "เมื่อผลมีนัยสำคัญที่ระดับ 0.05 พร้อมตรวจสอบข้อตกลงเบื้องต้นด้วย Shapiro-Wilk และ Levene"
  ),
  factorial = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์ความแปรปรวนแบบแฟกทอเรียล (Factorial ANOVA) ตั้งแต่ 2 ปัจจัยขึ้นไป พร้อมปฏิสัมพันธ์ระหว่างปัจจัยที่เลือก ",
    "ด้วยผลรวมกำลังสองแบบ Type III และเปรียบเทียบค่าเฉลี่ยจากแบบจำลอง (estimated marginal means) ที่ระดับนัยสำคัญ 0.05 ",
    "พร้อมตรวจสอบข้อตกลงเบื้องต้นด้วย Shapiro-Wilk และ Levene"
  ),
  penalty = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์ Penalty (mean drop) จากข้อมูล Just-About-Right 3 หรือ 5 ระดับ ",
    "โดยเปรียบเทียบคะแนนความชอบโดยรวมของผู้บริโภคที่ตอบ JAR กับผู้ที่ตอบน้อยเกินไปหรือมากเกินไป ",
    "ด้วยการถดถอยเชิงเส้นตามวิธีของแพ็กเกจ SensoMineR (ฟังก์ชัน JAR) ",
    "คำนวณ mean drop จากข้อมูลทุกผลิตภัณฑ์ และคำนวณสัดส่วนผู้บริโภคแยกตามผลิตภัณฑ์"
  ),
  frequency = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์การแจกแจงความถี่และร้อยละด้วยฟังก์ชัน tab1() ของแพ็กเกจ epiDisplay"
  ),
  descriptive = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "สรุปสถิติเชิงพรรณนาตามรายการที่ผู้ใช้เลือก ",
    "โดยไม่รวมค่าสูญหายและค่าที่ไม่เป็นจำนวนจำกัดในการคำนวณ ",
    "และแสดงการกระจายของข้อมูลด้วยฮิสโตแกรมและแผนภาพกล่องตามที่กำหนด"
  ),
  one_sample = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "ทดสอบค่าเฉลี่ยของสิ่งทดลองเปรียบเทียบกับค่ามาตรฐานด้วยฟังก์ชัน t.test()"
  ),
  independent = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "ทดสอบความแตกต่างของค่าเฉลี่ยด้วยฟังก์ชัน t.test()"
  ),
  paired = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "ทดสอบความแตกต่างของค่าเฉลี่ยด้วยฟังก์ชัน t.test() โดยกำหนดพารามิเตอร์ paired = TRUE"
  ),
  anova = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R วิเคราะห์ความแปรปรวน ",
    "ด้วยฟังก์ชัน aov() โดยแปลงตัวแปรต้นเป็นปัจจัยด้วยฟังก์ชัน as.factor() ",
    "เมื่อพบความแตกต่างของสิ่งทดลอง ",
    "จึงเปรียบเทียบความแตกต่างของค่าเฉลี่ยด้วยวิธีที่ผู้ใช้เลือกจากแพ็กเกจ agricolae"
  ),
  rcbd = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R วิเคราะห์ความแปรปรวน ",
    "ของแผนการทดลองแบบสุ่มสมบูรณ์ในบล็อก (RCBD) ด้วยฟังก์ชัน aov() ",
    "โดยแปลงตัวแปรต้นและบล็อกเป็นปัจจัยด้วยฟังก์ชัน as.factor() ",
    "เมื่อพบความแตกต่างของสิ่งทดลอง จึงเปรียบเทียบความแตกต่างของค่าเฉลี่ย ",
    "ด้วยวิธีที่ผู้ใช้เลือกจากแพ็กเกจ agricolae"
  ),
  correlation = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "คำนวณเมทริกซ์สหสัมพันธ์แบบจับคู่ (Pairwise complete cases) ด้วยฟังก์ชัน cor.test() ",
    "รองรับค่าสัมประสิทธิ์สหสัมพันธ์แบบ Pearson's r, Spearman's rho และ Kendall's tau-b ",
    "พร้อมการทดสอบนัยสำคัญแบบสองด้านหรือด้านเดียว ช่วงความเชื่อมั่น และแผนภาพเมทริกซ์สหสัมพันธ์"
  ),
  reliability = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์ความเชื่อมั่นแบบความสอดคล้องภายในของแบบวัดด้วยสัมประสิทธิ์แอลฟาของครอนบาค (Cronbach's α) ",
    "และสัมประสิทธิ์โอเมกาของแมคโดนัลด์ (McDonald's ω, omega total) จากการวิเคราะห์องค์ประกอบเดียวด้วยวิธี minimum residual ",
    "โดยใช้เฉพาะผู้ตอบที่ตอบครบทุกข้อ (listwise deletion)"
  ),
  pca = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์องค์ประกอบหลัก (Principal Component Analysis) จากเมทริกซ์สหสัมพันธ์ ",
    "โดยใช้เฉพาะแถวที่มีข้อมูลครบทุกตัวแปร (listwise deletion)"
  ),
  crosstab = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "ทดสอบความสัมพันธ์ระหว่างตัวแปรเชิงกลุ่มด้วยการทดสอบไคสแควร์ของเพียร์สัน (Pearson's chi-squared test) ",
    "และ Fisher's exact test รายงานขนาดความสัมพันธ์ด้วย Cramér's V"
  ),
  mann_whitney = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "เปรียบเทียบความแตกต่างระหว่าง 2 กลุ่มที่เป็นอิสระต่อกันด้วยการทดสอบ Mann-Whitney U ",
    "รายงานขนาดอิทธิพลด้วย rank-biserial correlation"
  ),
  wilcoxon = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "เปรียบเทียบข้อมูลที่วัดซ้ำ 2 ครั้งด้วยการทดสอบ Wilcoxon signed-rank ",
    "รายงานขนาดอิทธิพลด้วย rank-biserial correlation"
  ),
  kruskal = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "เปรียบเทียบความแตกต่างระหว่างกลุ่มด้วยการทดสอบ Kruskal-Wallis ",
    "และเปรียบเทียบรายคู่ด้วยวิธีที่ผู้ใช้เลือก (Dunn ปรับค่า p ด้วย Bonferroni หรือ Dwass-Steel-Critchlow-Fligner)"
  ),
  friedman = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "เปรียบเทียบข้อมูลที่วัดซ้ำตั้งแต่ 3 ครั้งขึ้นไปด้วยการทดสอบ Friedman ",
    "รายงานขนาดอิทธิพลด้วย Kendall's W และเปรียบเทียบรายคู่ด้วยวิธี Durbin-Conover เมื่อผู้ใช้เลือก"
  ),
  regression = paste0(
    "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R ",
    "วิเคราะห์การถดถอยเชิงเส้น (Linear regression) โดยนำตัวแปรต้นทุกตัวเข้าสู่แบบจำลองพร้อมกัน (Enter) ",
    "ตรวจสอบภาวะร่วมเส้นตรงพหุด้วยค่า VIF และการแจกแจงปกติของค่าคลาดเคลื่อนด้วย Shapiro-Wilk"
  ),
  plot_bar = "สร้างแผนภูมิแท่ง (Bar Plot) ด้วยแพ็กเกจ ggplot2 ในโปรแกรม R พร้อมตัวเลือกแถบความคลาดเคลื่อนและชุดสีสำหรับงานตีพิมพ์",
  plot_box = "สร้างแผนภาพกล่อง (Box Plot) ด้วยแพ็กเกจ ggplot2 ในโปรแกรม R แสดงมัธยฐาน พิสัยระหว่างควอไทล์ และค่าผิดปกติ",
  plot_hist = "สร้างฮิสโตแกรมและเส้นความหนาแน่น (Histogram / Density) ด้วยแพ็กเกจ ggplot2 ในโปรแกรม R",
  plot_scatter = "สร้างแผนภาพการกระจาย (Scatter Plot) และเส้นแนวโน้มด้วยแพ็กเกจ ggplot2 ในโปรแกรม R",
  plot_line = "สร้างกราฟเส้น (Line Plot) พร้อมค่าสรุปและแถบความคลาดเคลื่อนด้วยแพ็กเกจ ggplot2 ในโปรแกรม R"
)

detect_csv_encoding <- function(path, sample_size = 100000L) {
  file_size <- file.info(path)$size
  if (is.na(file_size) || file_size == 0) return("UTF-8")
  bytes <- readBin(path, what = "raw", n = min(file_size, sample_size))

  starts_with <- function(signature) {
    length(bytes) >= length(signature) && identical(bytes[seq_along(signature)], as.raw(signature))
  }
  if (starts_with(c(0xEF, 0xBB, 0xBF))) return("UTF-8-BOM")
  if (starts_with(c(0xFF, 0xFE))) return("UTF-16LE")
  if (starts_with(c(0xFE, 0xFF))) return("UTF-16BE")

  sample_text <- rawToChar(bytes)
  valid_utf8 <- !is.na(iconv(sample_text, from = "UTF-8", to = "UTF-8", sub = NA_character_))
  if (valid_utf8) "UTF-8" else "CP874"
}

# Post hoc comparison is optional: "", NULL and "none" mean "do not run it".
posthoc_requested <- function(value) {
  length(value) == 1L && !is.na(value) && nzchar(value) && !identical(value, "none")
}
require_posthoc_selection <- function(value) {
  if (!posthoc_requested(value)) return("none")
  if (!value %in% c("DMRT", "LSD", "HSD")) {
    stop("ไม่รู้จักวิธีเปรียบเทียบค่าเฉลี่ยที่เลือก", call. = FALSE)
  }
  value
}

quote_levels <- function(values, limit = 6) {
  quoted <- paste0("'", values, "'")
  if (length(quoted) > limit) {
    return(paste0(paste(quoted[seq_len(limit)], collapse = ", "), " และอีก ", length(quoted) - limit, " ค่า"))
  }
  paste(quoted, collapse = ", ")
}

assert_columns <- function(data, columns) {
  missing_columns <- setdiff(columns, names(data))
  if (length(missing_columns)) {
    stop("ไม่พบคอลัมน์: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }
}

assert_numeric <- function(data, columns) {
  assert_columns(data, columns)
  invalid <- columns[!vapply(data[columns], is.numeric, logical(1))]
  if (length(invalid)) {
    stop(
      "ตัวแปรตามต้องเป็นตัวเลข กรุณาตรวจสอบคอลัมน์: ",
      paste(invalid, collapse = ", "),
      call. = FALSE
    )
  }
}

# Decimal places for report tables. NA means the original automatic rule
# (3 decimals below 1, otherwise 2). Values come from options("wijaikrub.digits"),
# which is only set for the duration of one synchronous analysis run.
WIJAIKRUB_DIGIT_DEFAULTS <- list(mean = NA_integer_, sd = NA_integer_, other = NA_integer_, p = 3L, percent = 2L)
display_digits <- function(kind) {
  settings <- getOption("wijaikrub.digits", WIJAIKRUB_DIGIT_DEFAULTS)
  value <- settings[[kind]]
  if (is.null(value)) value <- WIJAIKRUB_DIGIT_DEFAULTS[[kind]]
  as.integer(value)
}
with_display_digits <- function(settings, code) {
  old <- options(wijaikrub.digits = utils::modifyList(WIJAIKRUB_DIGIT_DEFAULTS, as.list(settings)))
  on.exit(options(old), add = TRUE)
  force(code)
}

format_stat <- function(value, kind = "other") {
  if (is.na(value)) return("NA")
  digits <- display_digits(kind)
  if (is.na(digits)) digits <- if (abs(value) < 1) 3 else 2
  formatC(value, format = "f", digits = digits, big.mark = ",")
}

format_fixed <- function(value, digits = 2) {
  ifelse(
    is.na(value),
    "NA",
    formatC(value, format = "f", digits = digits, big.mark = ",")
  )
}

format_p <- function(value) {
  if (is.na(value)) return("NA")
  digits <- display_digits("p")
  if (is.na(digits)) digits <- 3L
  if (value < 10^-digits) return(paste0("< ", formatC(10^-digits, format = "f", digits = digits)))
  formatC(value, format = "f", digits = digits)
}

mean_sd <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return("NA")
  if (length(x) == 1) return(paste0(format_stat(x, "mean"), " (n = 1)"))
  paste0(format_stat(mean(x), "mean"), " ± ", format_stat(stats::sd(x), "sd"))
}

# Exact zeros and float-export noise (sd ~1e-17 on values like
# 0.30000000000000004) must both count as "no variance", otherwise t.test()
# raises its own English error past the Thai guards.
near_zero_variance <- function(x) {
  spread <- stats::sd(x)
  if (!is.finite(spread)) return(FALSE)
  spread == 0 || spread < max(abs(x)) * 1e-10
}

assert_finite <- function(x, label) {
  if (any(!is.finite(x))) {
    stop(
      "พบค่าอนันต์ (Inf) ใน", label,
      " จึงไม่สามารถวิเคราะห์ได้ กรุณาตรวจสอบข้อมูล",
      call. = FALSE
    )
  }
}

run_t_test <- function(label, ...) {
  tryCatch(
    stats::t.test(...),
    error = function(error) {
      if (grepl("essentially constant", conditionMessage(error), fixed = TRUE)) {
        stop(
          "ข้อมูลของ", label, " แทบไม่มีความแปรปรวน (ค่าเกือบเท่ากันทั้งหมด) ",
          "จึงไม่สามารถทดสอบ t ได้ กรุณาตรวจสอบข้อมูล",
          call. = FALSE
        )
      }
      stop(
        "ไม่สามารถคำนวณผลทดสอบ t ของ", label, " ได้ กรุณาตรวจสอบข้อมูล",
        call. = FALSE
      )
    }
  )
}

superscript_marker <- function(marker) {
  glyphs <- c(
    a = "ᵃ", b = "ᵇ", c = "ᶜ", d = "ᵈ", e = "ᵉ", f = "ᶠ",
    g = "ᵍ", h = "ʰ", i = "ⁱ", j = "ʲ", k = "ᵏ", l = "ˡ",
    m = "ᵐ", n = "ⁿ", o = "ᵒ", p = "ᵖ", r = "ʳ", s = "ˢ",
    t = "ᵗ", u = "ᵘ", v = "ᵛ", w = "ʷ", x = "ˣ", y = "ʸ", z = "ᶻ"
  )
  convert_one <- function(value) {
    chars <- strsplit(tolower(as.character(value)), "", fixed = TRUE)[[1]]
    paste0(vapply(chars, function(ch) if (ch %in% names(glyphs)) glyphs[[ch]] else ch, ""), collapse = "")
  }
  unname(vapply(marker, convert_one, ""))
}

note_one_sample <- function(significant) {
  notes <- character()
  if (any(!significant)) {
    notes <- c(notes, paste0(
      "สัญลักษณ์ตัวยก ns หมายถึง แตกต่างกับค่ามาตรฐานอย่างไม่มีนัยสำคัญทางสถิติ ",
      "ที่ระดับความเชื่อมั่นร้อยละ 95 (p > 0.05)"
    ))
  }
  if (any(significant)) {
    notes <- c(notes, paste0(
      "สัญลักษณ์ * หมายถึง แตกต่างกับค่ามาตรฐานอย่างมีนัยสำคัญทางสถิติ ",
      "ที่ระดับความเชื่อมั่นร้อยละ 95 (p ≤ 0.05)"
    ))
  }
  paste(notes, collapse = "\n")
}

note_group_comparison <- function(significant, last_letter = "b") {
  notes <- character()
  if (any(!significant)) {
    notes <- c(notes, paste0(
      "สัญลักษณ์อักษรภาษาอังกฤษตัวยก ns หมายถึง แตกต่างกันอย่างไม่มีนัยสำคัญทางสถิติ ",
      "ที่ระดับความเชื่อมั่นร้อยละ 95 (p > 0.05)"
    ))
  }
  if (any(significant)) {
    letter_range <- if (identical(last_letter, "a")) "a" else paste0("a–", last_letter)
    notes <- c(notes, paste0(
      "สัญลักษณ์อักษรภาษาอังกฤษตัวยก ", letter_range,
      " หมายถึง แตกต่างกันอย่างมีนัยสำคัญทางสถิติ ",
      "ที่ระดับความเชื่อมั่นร้อยละ 95 (p ≤ 0.05) โดยอักษรเดียวกันหมายถึงค่าเฉลี่ยไม่แตกต่างกัน"
    ))
  }
  paste(notes, collapse = "\n")
}

descriptive_skewness <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3) return(NA_real_)
  spread <- stats::sd(x)
  if (!is.finite(spread) || spread == 0) return(NA_real_)
  z <- (x - mean(x)) / spread
  n / ((n - 1) * (n - 2)) * sum(z^3)
}

descriptive_kurtosis <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 4) return(NA_real_)
  spread <- stats::sd(x)
  if (!is.finite(spread) || spread == 0) return(NA_real_)
  z <- (x - mean(x)) / spread
  (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum(z^4) -
    (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
}

prepare_descriptive_series <- function(data, layout, variables = NULL,
                                       category = NULL, observed_value = NULL) {
  if (!layout %in% c("wide", "long")) {
    stop("ไม่รู้จักรูปแบบข้อมูลที่เลือก", call. = FALSE)
  }

  if (identical(layout, "wide")) {
    if (!length(variables)) {
      stop("กรุณาเลือกตัวแปรตัวเลขอย่างน้อย 1 ตัวแปร", call. = FALSE)
    }
    assert_numeric(data, variables)
    series <- lapply(data[variables], function(x) x[is.finite(x)])
    return(list(
      series = series,
      first_column = "ตัวแปร",
      note = paste0(
        "n คือจำนวนค่าที่นำมาคำนวณ ",
        "โดยไม่รวมค่าสูญหายและค่าที่ไม่เป็นจำนวนจำกัด"
      ),
      layout_label = "ตัวแปรแยกเป็นรายคอลัมน์ (Type 1)"
    ))
  }

  if (!length(category) || !length(observed_value)) {
    stop("กรุณาเลือกตัวแปรหมวดหมู่และคอลัมน์ค่าสังเกต", call. = FALSE)
  }
  if (identical(category, observed_value)) {
    stop("ตัวแปรหมวดหมู่และคอลัมน์ค่าสังเกตต้องแตกต่างกัน", call. = FALSE)
  }
  assert_columns(data, category)
  assert_numeric(data, observed_value)

  category_values <- as.character(data[[category]])
  valid_category <- !is.na(category_values) & nzchar(trimws(category_values))
  category_levels <- unique(category_values[valid_category])
  if (!length(category_levels)) {
    stop("ตัวแปรหมวดหมู่ไม่มีข้อมูลที่ใช้ได้", call. = FALSE)
  }
  series <- stats::setNames(lapply(category_levels, function(level) {
    values <- data[[observed_value]][valid_category & category_values == level]
    values[is.finite(values)]
  }), category_levels)

  list(
    series = series,
    first_column = category,
    note = paste0(
      "n คือจำนวนค่าสังเกตที่ใช้ได้ในแต่ละหมวดหมู่ ",
      "โดยไม่รวมหมวดหมู่ที่ว่าง ค่าสูญหาย และค่าที่ไม่เป็นจำนวนจำกัด"
    ),
    layout_label = "ข้อมูลแบบหมวดหมู่ (Type 2)"
  )
}

raw_descriptive_summary <- function(series) {
  do.call(rbind, lapply(names(series), function(label) {
    x <- series[[label]]
    data.frame(Variable = label, n = length(x),
      Mean = if (length(x)) mean(x) else NA_real_,
      SD = if (length(x) > 1) stats::sd(x) else NA_real_,
      check.names = FALSE, stringsAsFactors = FALSE)
  }))
}

raw_section <- function(label, details, descriptive = NULL, outputs = list(),
                        descriptive_title = "Descriptive summary") {
  list(label = label, details = details, descriptive = descriptive, outputs = outputs,
    descriptive_title = descriptive_title)
}

raw_print <- function(object) {
  old <- options(digits = 10, width = 110, max.print = .Machine$integer.max)
  on.exit(options(old), add = TRUE)
  restore_printed(paste(utils::capture.output(print(object)), collapse = "\n"))
}

raw_technical_info <- function() {
  packages <- c("shiny", "stats", "epiDisplay", "agricolae")
  paste(c(R.version.string, paste0("WijaiKrub: ", HET_ANALYTICS_VERSION),
    vapply(packages, function(package) paste0(package, ": ",
      as.character(utils::packageVersion(package))), "")), collapse = "\n")
}

format_raw_report <- function(result, method, caption = "") {
  sections <- vapply(result$raw_sections, function(section) {
    blocks <- c(paste0("── ", section$label, " ──"), paste(section$details, collapse = "\n"))
    if (!is.null(section$descriptive)) {
      blocks <- c(blocks, paste0(section$descriptive_title %||% "Descriptive summary", " (SD = sample standard deviation)"),
        raw_print(section$descriptive))
    }
    for (label in names(section$outputs)) {
      blocks <- c(blocks, label, raw_print(section$outputs[[label]]))
    }
    paste(blocks, collapse = "\n\n")
  }, "")
  paste(c("WijaiKrub — ผลลัพธ์จาก R", paste0("Method: ", METHOD_LABELS[[method]]),
    if (nzchar(caption)) paste0("Report: ", caption),
    "Original R results plus descriptive summaries; no hypothesis tests beyond the ones shown are run.",
    if (!is.null(result$diagnostics)) result$diagnostics, sections), collapse = "\n\n")
}

descriptive_analysis <- function(data, layout, statistics, variables = NULL,
                                 category = NULL, observed_value = NULL,
                                 visualizations = character()) {
  allowed_statistics <- names(DESCRIPTIVE_STAT_LABELS)
  statistics <- unique(statistics)
  if (!length(statistics)) {
    stop("กรุณาเลือกสถิติเชิงพรรณนาอย่างน้อย 1 รายการ", call. = FALSE)
  }
  invalid_statistics <- setdiff(statistics, allowed_statistics)
  if (length(invalid_statistics)) {
    stop("ไม่รู้จักสถิติที่เลือก: ", paste(invalid_statistics, collapse = ", "), call. = FALSE)
  }
  invalid_visualizations <- setdiff(visualizations, c("histogram", "boxplot", "qq"))
  if (length(invalid_visualizations)) {
    stop("ไม่รู้จักแผนภาพที่เลือก", call. = FALSE)
  }

  prepared <- prepare_descriptive_series(
    data = data,
    layout = layout,
    variables = variables,
    category = category,
    observed_value = observed_value
  )
  series <- prepared$series
  report <- data.frame(names(series), check.names = FALSE, stringsAsFactors = FALSE)
  names(report) <- prepared$first_column

  calculate <- function(x, statistic, formatted = TRUE) {
    n <- length(x)
    value <- switch(
      statistic,
      n = n,
      mean = if (n) mean(x) else NA_real_,
      median = if (n) stats::median(x) else NA_real_,
      sd = if (n > 1) stats::sd(x) else NA_real_,
      iqr = if (n) stats::IQR(x) else NA_real_,
      min = if (n) min(x) else NA_real_,
      max = if (n) max(x) else NA_real_,
      skewness = descriptive_skewness(x),
      kurtosis = descriptive_kurtosis(x)
    )
    if (!formatted) return(value)
    if (identical(statistic, "n")) as.integer(value) else
      format_stat(value, if (statistic %in% c("mean", "sd")) statistic else "other")
  }

  summary_statistics <- setdiff(statistics, c("frequency", "shapiro"))
  for (statistic in summary_statistics) {
    report[[DESCRIPTIVE_STAT_LABELS[[statistic]]]] <- vapply(
      seq_along(series),
      function(index) calculate(series[[index]], statistic),
      if (identical(statistic, "n")) integer(1) else character(1)
    )
  }

  normality <- if ("shapiro" %in% statistics) lapply(series, assumption_shapiro)
  if (!is.null(normality)) {
    tested <- function(r, value) if (is.na(r$p)) "\u2013" else value
    report[["Shapiro-Wilk W"]] <- vapply(normality, function(r) tested(r, format_effect(r$statistic)), "")
    report[["p-value (ปกติ)"]] <- vapply(normality, function(r) tested(r, format_p(r$p)), "")
  }

  frequency_table <- NULL
  if ("frequency" %in% statistics) {
    frequency_rows <- lapply(names(series), function(series_name) {
      values <- sort(unique(series[[series_name]]))
      if (!length(values)) return(NULL)
      counts <- vapply(values, function(value) sum(series[[series_name]] == value), integer(1))
      row <- data.frame(
        series_name,
        `ค่าที่สังเกต` = vapply(values, format_stat, character(1)),
        `ความถี่` = counts,
        `ร้อยละ (%)` = format_fixed(counts / sum(counts) * 100, display_digits("percent")),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      names(row)[1] <- prepared$first_column
      row
    })
    frequency_rows <- Filter(Negate(is.null), frequency_rows)
    frequency_table <- if (length(frequency_rows)) do.call(rbind, frequency_rows) else NULL
  }

  if (!length(summary_statistics) && is.null(normality) && !is.null(frequency_table)) {
    report <- frequency_table
    frequency_table <- NULL
  }

  note <- prepared$note
  if ("frequency" %in% statistics) {
    note <- paste0(
      note,
      "; ร้อยละในตารางแจกแจงความถี่คำนวณภายในแต่ละตัวแปรหรือหมวดหมู่"
    )
  }
  if (!is.null(normality)) {
    p <- vapply(normality, `[[`, 0, "p"); n <- vapply(normality, `[[`, 0L, "n")
    problems <- Filter(function(r) !is.na(r$problem), normality)
    note <- paste(c(note, "Shapiro-Wilk: p ≤ 0.05 หมายถึง ข้อมูลผิดจากการแจกแจงปกติ",
      if (any(p > HET_ANALYTICS_ALPHA & n < ASSUMPTION_SMALL, na.rm = TRUE)) paste0("เมื่อข้อมูลไม่ถึง ", ASSUMPTION_SMALL,
        " ค่า การทดสอบจับความผิดปกติได้ยาก p > 0.05 จึงไม่ได้ยืนยันว่าปกติ ควรดู Q-Q plot ประกอบ"),
      if (any(p <= HET_ANALYTICS_ALPHA & n >= ASSUMPTION_LARGE, na.rm = TRUE)) paste0("เมื่อข้อมูลมาก (ตั้งแต่ ", ASSUMPTION_LARGE,
        " ค่า) ความต่างเพียงเล็กน้อยก็มีนัยสำคัญได้ ควรตัดสินจาก Q-Q plot"),
      if (length(problems)) paste0("ไม่ได้ทดสอบ Shapiro-Wilk: ", paste0(names(problems), " (",
        vapply(problems, function(r) assumption_problem(r$problem), ""), ")", collapse = ", "))), collapse = "\n")
  }
  if ("qq" %in% visualizations) note <- paste(c(note, assumption_qq_note(series)), collapse = "\n")

  list(
    table = report,
    frequency_table = frequency_table,
    raw_sections = lapply(names(series), function(label) {
      x <- series[[label]]
      selected <- data.frame(Statistic = summary_statistics,
        Value = vapply(summary_statistics, function(stat) calculate(x, stat, FALSE), numeric(1)))
      values <- sort(unique(x))
      counts <- vapply(values, function(value) sum(x == value), integer(1))
      outputs <- list()
      if (nrow(selected)) outputs[["Selected descriptive statistics"]] <- selected
      if (!is.null(normality)) outputs[["Shapiro-Wilk"]] <- data.frame(n = normality[[label]]$n,
        statistic = normality[[label]]$statistic, p_value = normality[[label]]$p)
      if ("frequency" %in% statistics) outputs[["Frequency distribution"]] <- data.frame(
        Value = values, Frequency = counts, Percent = 100 * counts / length(x))
      raw_section(label, c(paste0("Layout: ", layout),
        if (layout == "long") paste0("Category: ", category, "; observed value: ", observed_value),
        paste0("Input rows: ", nrow(data), "; observations used in this series: ", length(x)),
        if (layout == "wide") paste0("Excluded missing/non-finite values: ", nrow(data) - length(x)) else
          paste0("Excluded rows across all categories: ", nrow(data) - sum(lengths(series))),
        paste0("Selected plots: ", paste(visualizations, collapse = ", "))),
        raw_descriptive_summary(stats::setNames(list(x), label)), outputs)
    }),
    note = note,
    methodology = unname(METHODOLOGY[["descriptive"]]),
    diagnostics = paste0("รูปแบบข้อมูล: ", prepared$layout_label),
    plot_series = series,
    report_plots = if ("qq" %in% visualizations) assumption_qq_plots(series, "ค่ามาตรฐาน (z)"),
    visualizations = unique(visualizations)
  )
}

plot_descriptive_histograms <- function(series) {
  series <- series[lengths(series) > 0]
  if (!length(series)) {
    graphics::plot.new()
    graphics::text(0.5, 0.5, "ไม่มีข้อมูลสำหรับสร้างฮิสโตแกรม")
    return(invisible(NULL))
  }
  columns <- if (length(series) > 1) 2 else 1
  rows <- ceiling(length(series) / columns)
  old_parameters <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_parameters), add = TRUE)
  graphics::par(mfrow = c(rows, columns), mar = c(4, 4, 3, 1))
  for (name in names(series)) {
    graphics::hist(
      series[[name]],
      main = name,
      xlab = "ค่า",
      ylab = "ความถี่",
      col = "#c9dcb9",
      border = "#2d60a5"
    )
  }
  invisible(NULL)
}

plot_descriptive_boxplot <- function(series) {
  series <- series[lengths(series) > 0]
  if (!length(series)) {
    graphics::plot.new()
    graphics::text(0.5, 0.5, "ไม่มีข้อมูลสำหรับสร้างแผนภาพกล่อง")
    return(invisible(NULL))
  }
  graphics::boxplot(
    series,
    horizontal = TRUE,
    las = 1,
    xlab = "ค่า",
    col = "#f096b8",
    border = "#2d60a5"
  )
  invisible(NULL)
}

frequency_analysis <- function(data, variables, quantitative = character()) {
  if (!length(variables)) stop("กรุณาเลือกตัวแปรอย่างน้อย 1 ตัวแปร", call. = FALSE)
  assert_columns(data, variables)
  quantitative <- intersect(quantitative, variables)
  if (length(quantitative)) assert_numeric(data, quantitative)
  if (!requireNamespace("epiDisplay", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ epiDisplay ก่อนวิเคราะห์ตารางแจกแจงความถี่", call. = FALSE)
  }

  raw_sections <- vector("list", length(variables))
  rows <- lapply(seq_along(variables), function(index) {
    variable <- variables[[index]]
    x <- data[[variable]]
    if (!length(x)) stop("คอลัมน์ ", variable, " ไม่มีข้อมูล", call. = FALSE)

    # tab1() is the specified analysis engine. The compact report is rebuilt
    # from the same observations so multiple variables share one Thai table.
    native <- epiDisplay::tab1(
      x,
      decimal = 2,
      cum.percent = FALSE,
      graph = FALSE,
      missing = TRUE
    )

    raw_sections[[index]] <<- raw_section(variable,
      c(paste0("Input rows: ", length(x), "; non-missing: ", sum(!is.na(x)),
        "; missing: ", sum(is.na(x))),
        "Frequency percentages include missing values, matching the standard report.",
        if (variable %in% quantitative) paste0("Quantitative summary excludes ", sum(!is.finite(x)),
          " missing/non-finite values.") else
          "Mean/SD omitted: this variable has not been identified as quantitative."),
      if (variable %in% quantitative) raw_descriptive_summary(
        stats::setNames(list(x[is.finite(x)]), variable)),
      list("epiDisplay::tab1()" = native))

    frequency <- table(x, useNA = "ifany")
    labels <- names(frequency)
    labels[is.na(labels) | labels == "<NA>"] <- "ข้อมูลสูญหาย (NA)"
    total <- sum(frequency)
    data.frame(
      `คำถาม` = paste0(variable, ": ", labels),
      `ร้อยละ` = format_fixed(as.numeric(frequency) / total * 100, display_digits("percent")),
      `ความถี่` = as.integer(frequency),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })

  list(
    table = do.call(rbind, rows),
    raw_sections = raw_sections,
    note = "ร้อยละคำนวณจากจำนวนข้อมูลทั้งหมดของแต่ละตัวแปร รวมข้อมูลสูญหาย (ถ้ามี)",
    methodology = unname(METHODOLOGY[["frequency"]]),
    diagnostics = NULL
  )
}

one_sample_analysis <- function(data, outcomes, mu = 0, alternative = "two.sided", cohen_d = FALSE, d_label = TRUE, shapiro = FALSE, qq_plot = FALSE) {
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  assert_numeric(data, outcomes)

  raw_sections <- vector("list", length(outcomes))
  results <- lapply(seq_along(outcomes), function(index) {
    outcome <- outcomes[[index]]
    x <- data[[outcome]]
    x <- x[!is.na(x)]
    if (length(x) < 2) stop("ตัวแปร ", outcome, " ต้องมีข้อมูลอย่างน้อย 2 ค่า", call. = FALSE)
    assert_finite(x, paste0("ตัวแปร ", outcome))
    if (near_zero_variance(x)) {
      stop(
        "ตัวแปร ", outcome, " มีค่าเท่ากันหรือแทบเท่ากันทุกค่า (", format_stat(x[[1]]),
        ") ไม่มีความแปรปรวน จึงไม่สามารถทดสอบ t ได้ กรุณาตรวจสอบข้อมูล",
        call. = FALSE
      )
    }
    test <- run_t_test(paste0("ตัวแปร ", outcome), x, mu = mu, alternative = alternative)
    raw_sections[[index]] <<- raw_section(outcome,
      c(paste0("x = ", outcome, "; mu = ", mu, "; alternative = ", alternative),
        paste0("Used: ", length(x), "; excluded missing values: ", nrow(data) - length(x))),
      raw_descriptive_summary(stats::setNames(list(x), outcome)),
      c(list("stats::t.test()" = test), if (isTRUE(cohen_d)) list("Cohen's d" = cohens_d(x, mu = mu))))
    significant <- is.finite(test$p.value) && test$p.value <= HET_ANALYTICS_ALPHA
    marker <- if (significant) "*" else superscript_marker("ns")
    data.frame(
      `ตัวแปร` = outcome,
      `ค่าเฉลี่ย (x̄)` = mean_sd(x),
      `ค่ามาตรฐาน (μ₀)` = format_stat(mu),
      `ซ้ำ (n)` = length(x),
      t = paste0(format_stat(unname(test$statistic)), marker),
      `p-value` = format_p(test$p.value),
      d = cohens_d(x, mu = mu),
      significant = significant,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  result <- do.call(rbind, results)
  significant <- result$significant
  d <- result$d
  result$significant <- result$d <- NULL
  if (isTRUE(cohen_d)) result <- add_cohens_d(result, d, d_label)

  dropped_counts <- vapply(outcomes, function(outcome) sum(is.na(data[[outcome]])), integer(1))
  diagnostics <- if (any(dropped_counts > 0)) {
    paste0(
      "ตัดค่าสูญหายออกก่อนคำนวณ — ",
      paste0(outcomes[dropped_counts > 0], ": ", dropped_counts[dropped_counts > 0], " ค่า", collapse = "; ")
    )
  }

  add_assumptions(list(
    table = result,
    raw_sections = raw_sections,
    note = paste(c(note_one_sample(significant), if (isTRUE(cohen_d) && isTRUE(d_label)) COHENS_D_NOTE), collapse = "\n"),
    methodology = unname(METHODOLOGY[["one_sample"]]),
    diagnostics = diagnostics
  ), data, "one_sample", list(outcomes = outcomes), shapiro = shapiro, qq_plot = qq_plot)
}

independent_analysis <- function(data, group, outcomes, var_equal = FALSE,
                                 alternative = "two.sided", cohen_d = FALSE, d_label = TRUE, shapiro = FALSE, levene = FALSE, qq_plot = FALSE) {
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  assert_columns(data, group)
  assert_numeric(data, outcomes)
  group_values <- droplevels(as.factor(data[[group]]))
  levels_group <- levels(group_values)
  if (length(levels_group) < 2) {
    stop(
      "ตัวแปรกลุ่มต้องมีข้อมูล 2 กลุ่มพอดี แต่คอลัมน์ ", group, " มีเพียง ",
      length(levels_group), " กลุ่ม (", quote_levels(levels_group), ")",
      call. = FALSE
    )
  }
  if (length(levels_group) > 2) {
    stop(
      "ตัวแปรกลุ่มต้องมีข้อมูล 2 กลุ่มพอดี แต่คอลัมน์ ", group, " มี ",
      length(levels_group), " กลุ่ม: ", quote_levels(levels_group),
      " หากบางกลุ่มเกิดจากการพิมพ์ต่างกัน (เช่น เว้นวรรคหรือตัวพิมพ์เล็ก-ใหญ่ไม่ตรงกัน) ",
      "กรุณาแก้ไขไฟล์ให้สะกดเหมือนกันทุกแถว",
      call. = FALSE
    )
  }

  table_rows <- lapply(levels_group, function(level) {
    row <- list(`ตัวแปร` = level)
    for (outcome in outcomes) row[[outcome]] <- ""
    as.data.frame(row, check.names = FALSE, stringsAsFactors = FALSE)
  })
  report <- do.call(rbind, table_rows)
  significant <- logical(length(outcomes))
  usage_notes <- character(length(outcomes))
  raw_sections <- statistics <- vector("list", length(outcomes))

  for (i in seq_along(outcomes)) {
    outcome <- outcomes[[i]]
    complete <- stats::complete.cases(data[[outcome]], group_values)
    y <- data[[outcome]][complete]
    g <- droplevels(group_values[complete])
    if (length(levels(g)) != 2 || any(table(g) < 2)) {
      stop("ตัวแปร ", outcome, " ต้องมีข้อมูลอย่างน้อย 2 ค่าในแต่ละกลุ่ม (หลังตัดแถวที่มีค่าสูญหาย)", call. = FALSE)
    }
    assert_finite(y, paste0("ตัวแปร ", outcome))
    if (all(vapply(split(y, g), near_zero_variance, logical(1)))) {
      stop(
        "ตัวแปร ", outcome, " มีค่าคงที่หรือแทบคงที่ในทั้งสองกลุ่ม (ไม่มีความแปรปรวน) ",
        "จึงไม่สามารถทดสอบ t ได้ กรุณาตรวจสอบข้อมูล",
        call. = FALSE
      )
    }
    dropped_rows <- sum(!complete)
    group_counts <- table(g)
    usage_notes[[i]] <- paste0(
      outcome, ": ", paste0(names(group_counts), " = ", as.integer(group_counts), collapse = ", "),
      if (dropped_rows > 0) paste0(" (ตัดแถวที่มีค่าสูญหาย ", dropped_rows, " แถว)")
    )
    test <- run_t_test(
      paste0("ตัวแปร ", outcome),
      y ~ g, var.equal = var_equal, alternative = alternative
    )
    halves <- split(y, g)
    d <- cohens_d(halves[[1L]], halves[[2L]], pooled = var_equal)
    raw_sections[[i]] <- raw_section(outcome,
      c(paste0("y = ", outcome, "; g = ", group, "; var.equal = ", var_equal,
        "; alternative = ", alternative),
        paste0("Used: ", length(y), "; excluded missing rows: ", dropped_rows)),
      raw_descriptive_summary(split(y, g)), c(list("stats::t.test()" = test), if (isTRUE(cohen_d)) list("Cohen's d" = d)))
    statistics[[i]] <- t_statistics_table(outcome, test, if (isTRUE(cohen_d)) d, d_label)
    significant[[i]] <- is.finite(test$p.value) && test$p.value <= HET_ANALYTICS_ALPHA
    means <- tapply(y, g, mean)
    markers <- rep(superscript_marker("ns"), 2)
    if (significant[[i]]) {
      order_high_to_low <- order(means, decreasing = TRUE)
      markers[order_high_to_low] <- superscript_marker(c("a", "b"))
    }
    for (j in seq_along(levels_group)) {
      values <- y[g == levels_group[[j]]]
      report[j, outcome] <- paste0(mean_sd(values), markers[[j]])
    }
  }

  if (length(outcomes) == 1) names(report)[2] <- "ค่าเฉลี่ย (x̄)"
  add_assumptions(list(
    table = report,
    tables = list(list(title = "ค่าเฉลี่ยแต่ละกลุ่ม", data = report),
      list(title = if (isTRUE(cohen_d)) "ค่าสถิติ t และขนาดอิทธิพล" else "ค่าสถิติ t", data = do.call(rbind, statistics))),
    note = paste(c(note_group_comparison(significant), SIGNIFICANCE_NOTE,
      if (isTRUE(cohen_d) && isTRUE(d_label)) COHENS_D_NOTE), collapse = "\n"),
    raw_sections = raw_sections,
    methodology = unname(METHODOLOGY[["independent"]]),
    diagnostics = paste0("จำนวนข้อมูลที่ใช้ — ", paste(usage_notes, collapse = "; "))
  ), data, "independent", list(group = group, outcomes = outcomes, var_equal = var_equal), shapiro = shapiro, levene = levene, qq_plot = qq_plot)
}

paired_analysis <- function(data, first, second, alternative = "two.sided", cohen_d = FALSE, d_label = TRUE, shapiro = FALSE, qq_plot = FALSE) {
  if (identical(first, second)) stop("กรุณาเลือกตัวแปรคู่ที่แตกต่างกัน", call. = FALSE)
  assert_numeric(data, c(first, second))
  complete <- stats::complete.cases(data[[first]], data[[second]])
  x <- data[[first]][complete]
  y <- data[[second]][complete]
  if (length(x) < 2) stop("ต้องมีข้อมูลคู่สมบูรณ์อย่างน้อย 2 คู่", call. = FALSE)
  assert_finite(c(x, y), paste0("ตัวแปร ", first, " หรือ ", second))
  if (all(x == y)) {
    stop(
      "ตัวแปร ", first, " และ ", second, " มีค่าเท่ากันทุกคู่ (ผลต่างเป็นศูนย์ทั้งหมด) ",
      "จึงไม่สามารถทดสอบ t ได้ กรุณาตรวจสอบว่าเลือกตัวแปรถูกต้อง",
      call. = FALSE
    )
  }
  if (near_zero_variance(x - y)) {
    stop(
      "ผลต่างระหว่างคู่ของ ", first, " และ ", second, " มีค่าคงที่หรือแทบคงที่ทุกคู่ (",
      format_stat(x[[1]] - y[[1]]), ") ไม่มีความแปรปรวน จึงไม่สามารถทดสอบ t ได้",
      call. = FALSE
    )
  }
  test <- run_t_test(
    paste0("คู่ตัวแปร ", first, " และ ", second),
    x, y, paired = TRUE, alternative = alternative
  )
  significant <- is.finite(test$p.value) && test$p.value <= HET_ANALYTICS_ALPHA
  markers <- rep(superscript_marker("ns"), 2)
  if (significant) {
    markers[order(c(mean(x), mean(y)), decreasing = TRUE)] <- superscript_marker(c("a", "b"))
  }
  report <- data.frame(
    `ตัวแปร` = c(first, second),
    `ค่าเฉลี่ย (x̄)` = c(paste0(mean_sd(x), markers[[1]]), paste0(mean_sd(y), markers[[2]])),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  d <- cohens_d(x - y)
  add_assumptions(list(
    table = report,
    tables = if (isTRUE(cohen_d)) list(list(title = "ค่าเฉลี่ยแต่ละครั้ง", data = report),
      list(title = "ค่าสถิติ t และขนาดอิทธิพล", data = stats::setNames(
        t_statistics_table(paste(first, "กับ", second), test, d, d_label), c("คู่ที่เปรียบเทียบ", "t", "df", "p-value", "Cohen's d", if (isTRUE(d_label)) "ความหมาย")))),
    note = paste(c(note_group_comparison(significant), if (isTRUE(cohen_d)) SIGNIFICANCE_NOTE,
      if (isTRUE(cohen_d) && isTRUE(d_label)) COHENS_D_NOTE), collapse = "\n"),
    raw_sections = list(raw_section(paste(first, "vs", second),
      c(paste0("x = ", first, "; y = ", second, "; paired = TRUE; alternative = ", alternative),
        paste0("Complete pairs: ", length(x), "; excluded pairs: ", sum(!complete)),
        "All three descriptive rows use the same complete pairs as the test; difference = x - y."),
      raw_descriptive_summary(stats::setNames(list(x, y, x - y),
        c(first, second, paste0("Difference (", first, " - ", second, ")")))),
      c(list("stats::t.test()" = test), if (isTRUE(cohen_d)) list("Cohen's d" = d)))),
    methodology = unname(METHODOLOGY[["paired"]]),
    diagnostics = paste0(
      "จำนวนข้อมูลคู่สมบูรณ์ = ", length(x),
      if (sum(!complete) > 0) paste0(" (ตัดคู่ที่มีค่าสูญหาย ", sum(!complete), " คู่)"),
      "; p-value = ", format_p(test$p.value)
    )
  ), data, "paired", list(first = first, second = second), shapiro = shapiro, qq_plot = qq_plot)
}

anova_term_p <- function(model, term) {
  table <- summary(model)[[1]]
  term_row <- match(term, trimws(rownames(table)))
  p_column <- match("Pr(>F)", trimws(colnames(table)))
  if (is.na(term_row) || is.na(p_column)) return(NA_real_)
  unname(table[term_row, p_column])
}

posthoc_groups <- function(model, treatment_term, method, return_result = FALSE) {
  if (!requireNamespace("agricolae", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ agricolae ก่อนทำ post hoc", call. = FALSE)
  }
  result <- switch(
    method,
    DMRT = agricolae::duncan.test(model, treatment_term, group = TRUE, console = FALSE),
    LSD = agricolae::LSD.test(model, treatment_term, group = TRUE, console = FALSE),
    HSD = agricolae::HSD.test(model, treatment_term, group = TRUE, unbalanced = TRUE, console = FALSE),
    stop("ไม่รู้จักวิธี post hoc ที่เลือก", call. = FALSE)
  )
  groups <- result$groups
  if (is.null(groups) || !nrow(groups) || !"groups" %in% names(groups)) {
    stop("ไม่สามารถสร้างกลุ่มตัวอักษรจากผล post hoc ได้", call. = FALSE)
  }
  if (return_result) return(result)
  stats::setNames(as.character(groups$groups), rownames(groups))
}

last_posthoc_letter <- function(fits) {
  grouping_labels <- unlist(lapply(fits, function(fit) {
    if (isTRUE(fit$significant)) fit$group_letters else character()
  }), use.names = FALSE)
  characters <- unlist(strsplit(tolower(paste(grouping_labels, collapse = "")), "", fixed = TRUE))
  characters <- characters[characters %in% letters]
  if (!length(characters)) return("a")
  letters[max(match(characters, letters))]
}

posthoc_pairwise_matrix <- function(model, treatment_term, method, treatment_levels, response_by_level, show_pval = TRUE) {
  if (!requireNamespace("agricolae", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ agricolae ก่อนทำ post hoc", call. = FALSE)
  }
  comp_res <- switch(
    method,
    DMRT = agricolae::duncan.test(model, treatment_term, group = FALSE, console = FALSE),
    LSD  = agricolae::LSD.test(model, treatment_term, group = FALSE, console = FALSE),
    HSD  = agricolae::HSD.test(model, treatment_term, group = FALSE, unbalanced = TRUE, console = FALSE),
    stop("ไม่รู้จักวิธี post hoc ที่เลือก", call. = FALSE)
  )
  comp <- comp_res$comparison
  p_lookup <- list()
  if (!is.null(comp) && nrow(comp) > 0 && "pvalue" %in% names(comp)) {
    pairs <- strsplit(rownames(comp), " - ", fixed = TRUE)
    for (idx in seq_along(pairs)) {
      if (length(pairs[[idx]]) == 2L) {
        a <- trimws(pairs[[idx]][1]); b <- trimws(pairs[[idx]][2])
        pv <- suppressWarnings(as.numeric(comp$pvalue[idx]))
        p_lookup[[paste0(a, "\r", b)]] <- pv
        p_lookup[[paste0(b, "\r", a)]] <- pv
      }
    }
  }
  means_num <- vapply(treatment_levels, function(lv) mean(response_by_level[[lv]], na.rm = TRUE), numeric(1))
  k <- length(treatment_levels)
  out <- data.frame(
    `ระดับ` = treatment_levels,
    `X̄` = vapply(means_num, format_stat, "", kind = "mean"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  for (j in seq_len(k)) {
    col_vals <- character(k)
    for (i in seq_len(k)) {
      if (i == j) {
        col_vals[i] <- "—"
      } else if (i > j) {
        col_vals[i] <- ""
      } else {
        pv <- p_lookup[[paste0(treatment_levels[i], "\r", treatment_levels[j])]]
        if (!is.null(pv) && is.finite(pv)) {
          star <- if (pv <= HET_ANALYTICS_ALPHA) "*" else ""
          col_vals[i] <- paste0(format_p(pv), star)
        } else {
          col_vals[i] <- ""
        }
      }
    }
    out[[treatment_levels[j]]] <- col_vals
  }
  out
}

run_anova_model <- function(data, outcome, treatment, block = NULL, posthoc = "DMRT",
                            require_sig = TRUE, posthoc_cld = TRUE, posthoc_desc = TRUE,
                            posthoc_matrix = FALSE, posthoc_pval = TRUE, eta = FALSE, partial_eta = FALSE, omega = FALSE) {
  columns <- c(outcome, treatment, block)
  complete <- stats::complete.cases(data[columns])
  model_data <- data[complete, columns, drop = FALSE]
  if (nrow(model_data) < 3) {
    stop(
      "ตัวแปร ", outcome, " มีข้อมูลสมบูรณ์ไม่เพียงพอ (เหลือ ", nrow(model_data),
      " แถวหลังตัดแถวที่มีค่าสูญหาย ต้องมีอย่างน้อย 3 แถว)",
      call. = FALSE
    )
  }
  model_frame <- data.frame(
    .response = model_data[[outcome]],
    .treatment = as.factor(model_data[[treatment]])
  )
  full_treatment_levels <- levels(droplevels(as.factor(data[[treatment]])))
  missing_treatment_levels <- setdiff(full_treatment_levels, levels(model_frame$.treatment))
  if (nlevels(model_frame$.treatment) < 2) {
    if (length(missing_treatment_levels)) {
      stop(
        "ตัวแปร ", outcome, ": หลังตัดแถวที่มีค่าสูญหาย ตัวแปรต้นเหลือไม่ถึง 2 ระดับ ",
        "(ระดับ ", quote_levels(missing_treatment_levels), " ไม่มีข้อมูลเหลือ) จึงไม่สามารถวิเคราะห์ได้",
        call. = FALSE
      )
    }
    stop(
      "ตัวแปรต้นต้องมีอย่างน้อย 2 ระดับ (พบเพียง ",
      quote_levels(levels(model_frame$.treatment)), ")",
      call. = FALSE
    )
  }
  assert_finite(model_frame$.response, paste0("ตัวแปร ", outcome))
  if (near_zero_variance(model_frame$.response)) {
    stop(
      "ตัวแปร ", outcome, " มีค่าเท่ากันหรือแทบเท่ากันทุกแถว (", format_stat(model_frame$.response[[1]]),
      ") ไม่มีความแปรปรวน จึงไม่สามารถวิเคราะห์ความแปรปรวนได้ กรุณาตรวจสอบข้อมูล",
      call. = FALSE
    )
  }
  missing_block_levels <- character()
  if (!is.null(block)) {
    model_frame$.block <- as.factor(model_data[[block]])
    missing_block_levels <- setdiff(
      levels(droplevels(as.factor(data[[block]]))),
      levels(model_frame$.block)
    )
    if (nlevels(model_frame$.block) < 2) stop("ตัวแปรบล็อกต้องมีอย่างน้อย 2 ระดับ", call. = FALSE)
  }

  formula <- if (is.null(block)) .response ~ .treatment else .response ~ .block + .treatment
  model <- stats::aov(formula, data = model_frame)
  if (stats::df.residual(model) < 1) {
    stop(
      "ตัวแปร ", outcome, ": ข้อมูลไม่เพียงพอสำหรับประมาณความคลาดเคลื่อน ",
      "(จำนวนแถวน้อยเกินไปเมื่อเทียบกับจำนวนระดับของสิ่งทดลอง",
      if (!is.null(block)) "และบล็อก", ") ",
      "กรุณาตรวจสอบว่าเลือกคอลัมน์ถูกต้อง และมีข้อมูลซ้ำ (replication) เพียงพอ",
      call. = FALSE
    )
  }
  treatment_p <- anova_term_p(model, ".treatment")
  block_p <- if (is.null(block)) NULL else anova_term_p(model, ".block")
  if (!is.finite(treatment_p)) {
    stop(
      "ไม่สามารถคำนวณค่า p ของตัวแปร ", outcome,
      " ได้ กรุณาตรวจสอบข้อมูลและการเลือกตัวแปร",
      call. = FALSE
    )
  }
  significant <- treatment_p <= HET_ANALYTICS_ALPHA

  treatment_levels <- levels(model_frame$.treatment)
  labels <- stats::setNames(rep("ns", length(treatment_levels)), treatment_levels)

  # Gate post-hoc letters on significant F-test when require_sig is TRUE (default).
  posthoc_result <- NULL
  matrix_df <- NULL
  use_posthoc <- posthoc_requested(posthoc)
  run_ph <- use_posthoc && (significant || !isTRUE(require_sig))
  if (!use_posthoc) labels[] <- ""
  if (run_ph) {
    posthoc_result <- posthoc_groups(model, ".treatment", posthoc, return_result = TRUE)
    labels <- stats::setNames(as.character(posthoc_result$groups$groups), rownames(posthoc_result$groups))
  }
  # Always build the pairwise matrix whenever the user checks it, even if omnibus F is not significant.
  if (use_posthoc && isTRUE(posthoc_matrix)) {
    by_level <- split(model_frame$.response, model_frame$.treatment)
    matrix_df <- posthoc_pairwise_matrix(model, ".treatment", posthoc, treatment_levels, by_level, show_pval = posthoc_pval)
  }

  summaries <- vapply(treatment_levels, function(level) {
    values <- model_frame$.response[model_frame$.treatment == level]
    marker <- labels[[level]]
    paste0(mean_sd(values), if (nzchar(marker)) superscript_marker(marker) else "")
  }, "")

  # CLD Post Hoc table (sorted by descending Mean, with optional N and S.D.)
  cld_df <- NULL
  if (use_posthoc && isTRUE(posthoc_cld)) {
    means_num <- vapply(treatment_levels, function(lv) mean(model_frame$.response[model_frame$.treatment == lv]), numeric(1))
    ord <- order(means_num, decreasing = TRUE)
    lv_ord <- treatment_levels[ord]
    cld_df <- data.frame(`ระดับ` = lv_ord, check.names = FALSE, stringsAsFactors = FALSE)
    if (isTRUE(posthoc_desc)) {
      cld_df$N <- vapply(lv_ord, function(lv) sum(model_frame$.treatment == lv), integer(1))
      cld_df$`S.D.` <- vapply(lv_ord, function(lv) format_stat(stats::sd(model_frame$.response[model_frame$.treatment == lv]), "sd"), "")
    }
    cld_df$Mean <- vapply(lv_ord, function(lv) format_stat(means_num[[lv]], "mean"), "")
    cld_df$`กลุ่ม` <- unname(labels[lv_ord])
  }

  # One ANOVA source table and optional post-hoc / means tables per dependent variable.
  source_table <- summary(model)[[1]]
  row_names <- trimws(rownames(source_table))
  term_label <- c(.block = paste0(block %||% "", " (บล็อก)"), .treatment = paste0(treatment, " (ตัวแปรต้น)"),
    Residuals = "ความคลาดเคลื่อน (Error)")
  anova_df <- data.frame(
    `แหล่งความแปรปรวน` = unname(term_label[row_names]),
    df = as.integer(source_table[["Df"]]),
    SS = vapply(source_table[["Sum Sq"]], format_stat, "", kind = "other"),
    MS = vapply(source_table[["Mean Sq"]], format_stat, "", kind = "other"),
    # The significance marker belongs to the test statistic (F), not to its p-value.
    F = vapply(seq_along(row_names), function(i) {
      v <- source_table[["F value"]][i]
      p <- source_table[["Pr(>F)"]][i]
      if (is.na(v)) "" else paste0(format_stat(v, "other"), if (!is.na(p) && p <= HET_ANALYTICS_ALPHA) "*" else "")
    }, ""),
    `p-value` = vapply(source_table[["Pr(>F)"]], function(v) if (is.na(v)) "" else format_p(v), ""),
    check.names = FALSE, stringsAsFactors = FALSE)
  anova_df <- rbind(anova_df, data.frame(`แหล่งความแปรปรวน` = "รวม (Total)", df = sum(anova_df$df),
    SS = format_stat(sum(source_table[["Sum Sq"]]), "other"), MS = "", F = "", `p-value` = "",
    check.names = FALSE, stringsAsFactors = FALSE))
  anova_df <- add_anova_effects(anova_df, source_table[["Sum Sq"]], source_table[["Df"]], eta, partial_eta, omega)
  means_df <- data.frame(
    `ระดับ` = treatment_levels,
    n = vapply(treatment_levels, function(level) sum(model_frame$.treatment == level), integer(1)),
    `Mean ± S.D.` = unname(summaries),
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL)

  list(
    summaries = summaries,
    group_letters = labels,
    treatment_p = treatment_p,
    block_p = block_p,
    significant = significant,
    model = model,
    raw = raw_section(outcome,
      c(paste0(".response = ", outcome, "; .treatment = as.factor(", treatment, ")"),
        if (!is.null(block)) paste0(".block = as.factor(", block, ")"),
        paste0("Formula: ", restore_printed(paste(deparse(formula), collapse = " "))),
        "ANOVA: summary(aov()); sequential sums of squares, matching the standard report.",
        paste0("Used: ", nrow(model_data), "; excluded missing rows: ", sum(!complete)),
        paste0("Post-hoc selected: ", if (use_posthoc) posthoc else "none", "; alpha = ", HET_ANALYTICS_ALPHA)),
      raw_descriptive_summary(split(model_frame$.response, model_frame$.treatment)),
      c(list("summary(aov())" = summary(model)),
        if (!is.null(posthoc_result)) stats::setNames(list(posthoc_result), paste0("agricolae: ", posthoc)) else
          list("Post-hoc status" = if (!use_posthoc) "Not requested." else
            "Not run because the omnibus treatment test was not significant.")),
      descriptive_title = "Descriptive summary by treatments"),
    anova_table = anova_df,
    means_table = means_df,
    cld_table = cld_df,
    matrix_table = matrix_df,
    n_used = nrow(model_data),
    dropped_rows = sum(!complete),
    missing_treatment_levels = missing_treatment_levels,
    missing_block_levels = missing_block_levels
  )
}

anova_data_notes <- function(outcomes, fits) {
  unlist(lapply(seq_along(outcomes), function(i) {
    fit <- fits[[i]]
    notes <- character()
    if (fit$dropped_rows > 0) {
      notes <- c(notes, paste0(
        outcomes[[i]], ": ใช้ข้อมูล ", fit$n_used, " แถว (ตัดแถวที่มีค่าสูญหาย ",
        fit$dropped_rows, " แถว)"
      ))
    }
    if (length(fit$missing_treatment_levels)) {
      notes <- c(notes, paste0(
        outcomes[[i]], ": สิ่งทดลองระดับ ", quote_levels(fit$missing_treatment_levels),
        " ไม่มีข้อมูลเหลือหลังตัดค่าสูญหาย จึงไม่ถูกนำมาวิเคราะห์"
      ))
    }
    if (length(fit$missing_block_levels)) {
      notes <- c(notes, paste0(
        outcomes[[i]], ": บล็อกระดับ ", quote_levels(fit$missing_block_levels),
        " ไม่มีข้อมูลเหลือหลังตัดค่าสูญหาย จึงไม่ถูกนำมาวิเคราะห์"
      ))
    }
    notes
  }))
}

summary_cells <- function(fit, treatment_levels) {
  vapply(treatment_levels, function(level) {
    if (level %in% names(fit$summaries)) fit$summaries[[level]] else "ไม่มีข้อมูล"
  }, "")
}

# Explains the * on F (and in the pairwise matrix) and, with a post hoc method, the letters.
anova_note <- function(posthoc, significant, final_letter, posthoc_cld = TRUE, posthoc_matrix = FALSE,
                       starred = any(significant)) {
  star_note <- paste0("* หมายถึง แตกต่างกันอย่างมีนัยสำคัญทางสถิติที่ระดับ ", format(HET_ANALYTICS_ALPHA),
    " (p ≤ ", format(HET_ANALYTICS_ALPHA), ")")
  if (!posthoc_requested(posthoc)) return(paste0(star_note, " ไม่ได้เปรียบเทียบค่าเฉลี่ยรายคู่"))
  notes <- if (isTRUE(starred) || isTRUE(posthoc_matrix)) star_note else character()
  if (posthoc_requested(posthoc) && isTRUE(posthoc_cld)) {
    notes <- c(notes, note_group_comparison(significant, final_letter))
  }
  if (posthoc_requested(posthoc) && isTRUE(posthoc_matrix)) {
    notes <- c(notes, "ตารางเมทริกซ์เปรียบเทียบรายคู่แสดงค่า p-value")
  }
  paste(notes, collapse = "\n")
}
anova_starred <- function(fits) {
  any(vapply(fits, function(fit) any(grepl("*", fit$anova_table$F, fixed = TRUE)), logical(1)))
}
# Build only the tables requested: ANOVA always; Post Hoc CLD/Matrix & Descriptive report table are optional.
anova_report_tables <- function(outcomes, fits, posthoc = "none", report_table = FALSE) {
  tables <- list()
  for (i in seq_along(outcomes)) {
    tables[[length(tables) + 1L]] <- list(
      title = paste0("ตัวแปรตาม: ", outcomes[[i]], " — ตารางวิเคราะห์ความแปรปรวน (ANOVA)"),
      data = fits[[i]]$anova_table)
    if (!is.null(fits[[i]]$cld_table)) {
      tables[[length(tables) + 1L]] <- list(
        title = paste0("ตัวแปรตาม: ", outcomes[[i]], " — การเปรียบเทียบค่าเฉลี่ยรายคู่ (", posthoc, ")"),
        data = fits[[i]]$cld_table)
    }
    if (!is.null(fits[[i]]$matrix_table)) {
      tables[[length(tables) + 1L]] <- list(
        title = paste0("ตัวแปรตาม: ", outcomes[[i]], " — ตารางเมทริกซ์เปรียบเทียบรายคู่ (", posthoc, ")"),
        data = fits[[i]]$matrix_table)
    }
    if (isTRUE(report_table)) {
      tables[[length(tables) + 1L]] <- list(
        title = paste0("ตัวแปรตาม: ", outcomes[[i]], " — ค่าเฉลี่ย ± ส่วนเบี่ยงเบนมาตรฐาน"),
        data = fits[[i]]$means_table)
    }
  }
  tables
}

anova_analysis <- function(data, treatment, outcomes, posthoc = "DMRT",
                           require_sig = TRUE, posthoc_cld = TRUE, posthoc_desc = TRUE,
                           posthoc_matrix = FALSE, posthoc_pval = TRUE, report_table = FALSE, eta = FALSE, partial_eta = FALSE, omega = FALSE, shapiro = FALSE, levene = FALSE, qq_plot = FALSE) {
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  assert_columns(data, treatment)
  assert_numeric(data, outcomes)
  treatment_levels <- levels(droplevels(as.factor(data[[treatment]])))
  if (length(treatment_levels) < 2) {
    stop(
      "ตัวแปรต้นต้องมีอย่างน้อย 2 ระดับ (คอลัมน์ ", treatment, " มีเพียง ",
      quote_levels(treatment_levels), ")",
      call. = FALSE
    )
  }

  fits <- lapply(outcomes, function(outcome) {
    run_anova_model(data, outcome, treatment, posthoc = posthoc,
      require_sig = require_sig, posthoc_cld = posthoc_cld, posthoc_desc = posthoc_desc,
      posthoc_matrix = posthoc_matrix, posthoc_pval = posthoc_pval, eta = eta, partial_eta = partial_eta, omega = omega)
  })
  rows <- lapply(seq_along(outcomes), function(i) {
    fit <- fits[[i]]
    row <- c(list(`ตัวแปร` = outcomes[[i]]), as.list(summary_cells(fit, treatment_levels)))
    row[["p-value"]] <- format_p(fit$treatment_p)
    as.data.frame(row, check.names = FALSE, stringsAsFactors = FALSE)
  })
  report <- do.call(rbind, rows)
  significant <- vapply(fits, `[[`, logical(1), "significant")
  final_letter <- last_posthoc_letter(fits)
  data_notes <- anova_data_notes(outcomes, fits)

  add_assumptions(list(
    table = report,
    tables = anova_report_tables(outcomes, fits, posthoc = posthoc, report_table = report_table),
    note = paste(c(anova_note(posthoc, significant, final_letter, posthoc_cld = posthoc_cld, posthoc_matrix = posthoc_matrix,
      starred = anova_starred(fits)), anova_effect_note(eta, partial_eta, omega)), collapse = "\n"),
    raw_sections = lapply(fits, `[[`, "raw"),
    methodology = unname(METHODOLOGY[["anova"]]),
    diagnostics = paste0(
      if (posthoc_requested(posthoc)) paste0("ผล post hoc: ", posthoc, if (isTRUE(require_sig)) " (ทำเฉพาะตัวแปรที่ omnibus p ≤ 0.05)" else " (แสดงทุกตัวแปร)")
      else "ไม่ได้เลือกวิธีเปรียบเทียบค่าเฉลี่ย (post hoc)",
      if (length(data_notes)) paste0("; ", paste(data_notes, collapse = "; "))
    )
  ), data, "anova", list(treatment = treatment, outcomes = outcomes), shapiro = shapiro, levene = levene, qq_plot = qq_plot)
}

rcbd_analysis <- function(data, treatment, block, outcomes, posthoc = "DMRT",
                          require_sig = TRUE, posthoc_cld = TRUE, posthoc_desc = TRUE,
                          posthoc_matrix = FALSE, posthoc_pval = TRUE, report_table = FALSE, eta = FALSE, partial_eta = FALSE, omega = FALSE, shapiro = FALSE, qq_plot = FALSE) {
  if (identical(treatment, block)) stop("ตัวแปรต้นและตัวแปรบล็อกต้องแตกต่างกัน", call. = FALSE)
  if (!length(outcomes)) stop("กรุณาเลือกตัวแปรตามอย่างน้อย 1 ตัวแปร", call. = FALSE)
  assert_columns(data, c(treatment, block))
  assert_numeric(data, outcomes)
  treatment_levels <- levels(droplevels(as.factor(data[[treatment]])))

  fits <- lapply(outcomes, function(outcome) {
    run_anova_model(data, outcome, treatment, block = block, posthoc = posthoc,
      require_sig = require_sig, posthoc_cld = posthoc_cld, posthoc_desc = posthoc_desc,
      posthoc_matrix = posthoc_matrix, posthoc_pval = posthoc_pval, eta = eta, partial_eta = partial_eta, omega = omega)
  })
  rows <- lapply(seq_along(outcomes), function(i) {
    fit <- fits[[i]]
    row <- c(list(`ตัวแปร` = outcomes[[i]]), as.list(summary_cells(fit, treatment_levels)))
    row[["p-value (block)"]] <- format_p(fit$block_p)
    row[["p-value (treatment)"]] <- format_p(fit$treatment_p)
    as.data.frame(row, check.names = FALSE, stringsAsFactors = FALSE)
  })
  report <- do.call(rbind, rows)
  significant <- vapply(fits, `[[`, logical(1), "significant")
  final_letter <- last_posthoc_letter(fits)
  data_notes <- anova_data_notes(outcomes, fits)

  add_assumptions(list(
    table = report,
    tables = anova_report_tables(outcomes, fits, posthoc = posthoc, report_table = report_table),
    note = paste(c(anova_note(posthoc, significant, final_letter, posthoc_cld = posthoc_cld, posthoc_matrix = posthoc_matrix,
      starred = anova_starred(fits)), anova_effect_note(eta, partial_eta, omega)), collapse = "\n"),
    raw_sections = lapply(fits, `[[`, "raw"),
    methodology = unname(METHODOLOGY[["rcbd"]]),
    diagnostics = paste0(
      if (posthoc_requested(posthoc)) paste0("ผล post hoc: ", posthoc, if (isTRUE(require_sig)) " (ทำเฉพาะตัวแปรที่ treatment p ≤ 0.05)" else " (แสดงทุกตัวแปร)")
      else "ไม่ได้เลือกวิธีเปรียบเทียบค่าเฉลี่ย (post hoc)",
      if (length(data_notes)) paste0("; ", paste(data_notes, collapse = "; "))
    )
  ), data, "rcbd", list(treatment = treatment, block = block, outcomes = outcomes), shapiro = shapiro, qq_plot = qq_plot)
}

write_docx_report <- function(result, caption, file) {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ officer และ flextable ก่อนส่งออกรายงาน Word", call. = FALSE)
  }
  caption <- trimws(caption)
  if (!nzchar(caption)) caption <- "ผลการวิเคราะห์ทางสถิติ"

  format_report_table <- function(data) {
    table <- report_flextable(data)
    table <- flextable::theme_booktabs(table)
    table <- flextable::font(table, fontname = "TH Sarabun New", part = "all")
    table <- flextable::fontsize(table, size = 14, part = "all")
    table <- flextable::align(table, align = "center", part = "all")
    table <- flextable::align(table, j = 1, align = "left", part = "body")
    flextable::autofit(table)
  }

  document <- officer::read_docx()
  if (!is.null(result$tables)) {
    # One table per dependent variable (and per kind of table), numbered in order.
    for (k in seq_along(result$tables)) {
      heading <- paste0("ตารางที่ ", k, " ", if (k == 1L && nzchar(caption)) paste0(caption, " — "), result$tables[[k]]$title)
      document <- officer::body_add_par(document, heading, style = "heading 2")
      document <- flextable::body_add_flextable(document, format_report_table(result$tables[[k]]$data))
    }
  } else {
    document <- officer::body_add_par(document, paste0("ตารางที่ 1 ", caption), style = "heading 2")
    document <- flextable::body_add_flextable(document, format_report_table(result$table))
  }
  if (is.null(result$tables) && !is.null(result$frequency_table)) {
    document <- officer::body_add_par(
      document,
      "ตารางแจกแจงความถี่และร้อยละ",
      style = "heading 2"
    )
    document <- flextable::body_add_flextable(
      document,
      format_report_table(result$frequency_table)
    )
  }
  if (nzchar(result$note)) {
    document <- officer::body_add_par(document, paste0("หมายเหตุ ", result$note), style = "Normal")
  }
  if (identical(result$method, "twoway")) {
    images <- tempfile("wijaikrub-twoway-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    document <- officer::body_add_par(document, "แผนภาพปฏิสัมพันธ์ (Interaction plot)", style = "heading 2")
    for (outcome in utils::head(result$outcomes, TWOWAY_MAX_PLOTS)) {
      path <- file.path(images, paste0("interaction-", match(outcome, result$outcomes), ".png"))
      penalty_png(path, 7, 5, function() plot_twoway_interaction(result$twoway[[outcome]]$cells, outcome,
        result$factor_a, result$factor_b), res = 200)
      document <- officer::body_add_par(document, outcome, style = "Normal")
      document <- officer::body_add_img(document, src = path, width = 6, height = 6 * 5 / 7)
    }
  }
  if (length(result$factorial_plots)) {
    images <- tempfile("wijaikrub-factorial-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    document <- officer::body_add_par(document, "แผนภาพปฏิสัมพันธ์ (Interaction plot)", style = "heading 2")
    for (k in seq_along(result$factorial_plots)) {
      plot <- result$factorial_plots[[k]]
      path <- file.path(images, paste0("interaction-", k, ".png"))
      factorial_plot_png(plot, path)
      size <- factorial_word_size(plot)
      document <- officer::body_add_par(document, plot$title, style = "Normal")
      document <- officer::body_add_img(document, src = path, width = size[1], height = size[2])
    }
  }
  if (identical(result$method, "penalty")) {
    images <- tempfile("wijaikrub-penalty-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    size <- do.call(penalty_plot_size, result$plot_size %||% list())
    plots <- penalty_plot_files(result, images, size)
    document <- officer::body_add_par(document, "แผนภาพ Mean drop แยกตามผลิตภัณฑ์", style = "heading 2")
    shown_width <- min(6, size$width)
    for (product_name in names(plots$drop)) {
      document <- officer::body_add_par(document, product_name, style = "Normal")
      document <- officer::body_add_img(document, src = plots$drop[[product_name]],
        width = shown_width, height = shown_width * size$height / size$width)
    }
    document <- officer::body_add_par(document, "แผนภูมิแท่งซ้อน: ร้อยละของผู้บริโภคในแต่ละระดับ JAR", style = "heading 2")
    stacked_height <- penalty_stacked_height(length(result$products), length(result$attributes))
    document <- officer::body_add_img(document, src = plots$stacked,
      width = shown_width, height = shown_width * stacked_height / size$width)
  }
  if (identical(result$method, "correlation") && isTRUE(result$corr_plots)) {
    images <- tempfile("wijaikrub-corr-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    path <- file.path(images, "correlation-matrix.png")
    penalty_png(path, 7, 7, function() plot_correlation_matrix(result), res = 200)
    document <- officer::body_add_par(document, "แผนภาพเมทริกซ์สหสัมพันธ์ (Correlation matrix plot)", style = "heading 2")
    document <- officer::body_add_img(document, src = path, width = 6, height = 6)
  }
  if (has_reliability_heatmap(result)) {
    images <- tempfile("wijaikrub-reliability-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    path <- file.path(images, "heatmap.png")
    reliability_heatmap_png(result, path)
    document <- officer::body_add_par(document, "แผนภาพสหสัมพันธ์ระหว่างข้อ (Correlation heatmap)", style = "heading 2")
    document <- officer::body_add_img(document, src = path, width = 6, height = 6)
  }
  if (length(result$pca_plots)) {
    images <- tempfile("wijaikrub-pca-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    for (plot in result$pca_plots) {
      path <- file.path(images, paste0(plot$file, ".png"))
      pca_plot_png(plot, path)
      size <- pca_word_size(plot)
      document <- officer::body_add_par(document, plot$title, style = "heading 2")
      document <- officer::body_add_img(document, src = path, width = size[1], height = size[2])
    }
  }
  if (length(result$report_plots)) {
    images <- tempfile("wijaikrub-report-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    for (plot in result$report_plots) {
      path <- file.path(images, paste0(plot$file, ".png"))
      report_plot_png(plot, path)
      size <- report_plot_word_size(plot)
      document <- officer::body_add_par(document, plot$title, style = "heading 2")
      document <- officer::body_add_img(document, src = path, width = size[1], height = size[2])
    }
  }
  if (isTRUE(result$is_standalone_plot) && !is.null(result$gg_plot)) {
    images <- tempfile("wijaikrub-plot-")
    dir.create(images)
    on.exit(unlink(images, recursive = TRUE), add = TRUE)
    sz <- result$plot_size %||% list(width = 7, height = 5, dpi = 300)
    path <- file.path(images, "plot.png")
    write_gg_png(result$gg_plot, path, width = sz$width, height = sz$height, dpi = sz$dpi)
    shown_w <- min(6, sz$width)
    document <- officer::body_add_par(document, unname(METHOD_LABELS[[result$method]]), style = "heading 2")
    document <- officer::body_add_img(document, src = path, width = shown_w, height = shown_w * sz$height / sz$width)
  }
  print(document, target = file)
  invisible(file)
}
