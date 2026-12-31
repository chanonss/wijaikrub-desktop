# Extra tests for Just-About-Right data. Every function takes codes 1 = too little, 2 = JAR, 3 = too much
# and uses only base R, so it can be pasted into the exported standalone script unchanged.

# 5-point answers: 1-2 = too little, 3 = JAR, 4-5 = too much.
jar_collapse5 <- function(x) ifelse(is.na(x), NA, ifelse(x < 3, 1, ifelse(x > 3, 3, 2)))

# Mean drop estimated within each product instead of from all products together (model 1 only).
penalty_by_product <- function(consumer, product, overall, jar, ...) {
  product <- as.character(product)
  names <- unique(product[!is.na(product) & nzchar(product)])
  parts <- lapply(names, function(one) {
    row <- !is.na(product) & product == one
    penalty_compute(consumer[row], product[row], overall[row], lapply(jar, function(x) x[row]), model = "1", ...)$penalty
  })
  do.call(rbind, parts)
}

# "Too little" against "too much" within one product and attribute: exact two-sided sign test.
# JAR answers are ties and are left out of the test, but stay in the percentages.
jar_direction <- function(product, overall, jar, alpha = 0.05) {
  product <- as.character(product)
  usable <- !is.na(product) & nzchar(product) & is.finite(overall)
  rows <- list()
  for (p in unique(product[usable])) for (a in names(jar)) {
    code <- jar[[a]][usable & product == p]
    code <- code[!is.na(code)]
    n <- length(code); low <- sum(code == 1); high <- sum(code == 3)
    p_value <- if (low + high > 0) stats::binom.test(low, low + high, 0.5)$p.value else NA_real_
    rows[[length(rows) + 1L]] <- data.frame(product = p, attribute = a, n = n, low = low, high = high,
      pct_low = if (n) 100 * low / n else NA_real_, pct_high = if (n) 100 * high / n else NA_real_,
      p = p_value, significant = !is.na(p_value) && p_value < alpha, stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

# Exact p-value of Cochran's Q: within a consumer every arrangement of the JAR answers is equally likely.
jar_q_exact <- function(x) {
  k <- ncol(x)
  x <- x[rowSums(x) > 0 & rowSums(x) < k, , drop = FALSE]
  if (!nrow(x)) return(NA_real_)
  totals <- matrix(0, 1, k); chance <- 1
  for (r in rowSums(x)) {
    moves <- t(utils::combn(k, r, function(i) as.numeric(seq_len(k) %in% i)))
    pick <- expand.grid(from = seq_len(nrow(totals)), move = seq_len(nrow(moves)))
    grown <- totals[pick$from, , drop = FALSE] + moves[pick$move, , drop = FALSE]
    key <- apply(grown, 1, paste, collapse = ",")
    first <- !duplicated(key)
    chance <- as.vector(rowsum(chance[pick$from] / nrow(moves), factor(key, levels = key[first])))
    totals <- grown[first, , drop = FALSE]
  }
  spread <- function(m) rowSums((m - rowMeans(m))^2)
  min(1, sum(chance[spread(totals) >= spread(matrix(colSums(x), 1)) - 1e-9]))
}

# Percentage of "just right" compared between products tasted by the same consumers: Cochran's Q, then
# exact McNemar tests with Holm's adjustment within the attribute. Only consumers with an answer for
# every product are used. The chi-square approximation is replaced by the exact distribution for two
# products, or when (consumers whose answers differ) x (products) is below 24.
jar_between <- function(consumer, product, overall, jar, alpha = 0.05, pairwise = TRUE) {
  consumer <- as.character(consumer); product <- as.character(product)
  usable <- !is.na(product) & nzchar(product) & is.finite(overall) & !is.na(consumer) & nzchar(consumer)
  products <- unique(product[usable]); k <- length(products)
  tests <- pairs <- list()
  repeated <- anyDuplicated(data.frame(consumer, product)[usable, ]) > 0
  if (k >= 2 && !repeated) for (a in names(jar)) {
    keep <- usable & !is.na(jar[[a]])
    people <- unique(consumer[keep])
    m <- matrix(NA_real_, length(people), k)
    m[cbind(match(consumer[keep], people), match(product[keep], products))] <- as.numeric(jar[[a]][keep] == 2)
    x <- m[stats::complete.cases(m), , drop = FALSE]
    n <- nrow(x); by_person <- rowSums(x); by_product <- colSums(x)
    differ <- sum(by_person > 0 & by_person < k)
    q <- if (differ) (k - 1) * (k * sum(by_product^2) - sum(by_product)^2) / (k * sum(by_person) - sum(by_person^2)) else NA_real_
    exact <- differ > 0 && (k == 2 || differ * k < 24)
    p <- if (!differ) NA_real_ else if (exact) jar_q_exact(x) else stats::pchisq(q, k - 1, lower.tail = FALSE)
    tests[[a]] <- data.frame(attribute = a, n = n, dropped = length(people) - n, q = q, df = k - 1, p = p, exact = exact,
      stringsAsFactors = FALSE)
    tests[[a]]$pct <- matrix(if (n) 100 * by_product / n else rep(NA_real_, k), 1, dimnames = list(NULL, products))
    if (pairwise && k > 2 && !is.na(p) && p < alpha) {
      both <- utils::combn(k, 2)
      one <- do.call(rbind, lapply(seq_len(ncol(both)), function(i) {
        first <- x[, both[1, i]]; second <- x[, both[2, i]]
        b <- sum(first > second); c <- sum(first < second)
        data.frame(attribute = a, first = products[both[1, i]], second = products[both[2, i]], only_first = b, only_second = c,
          difference = 100 * (b - c) / n, p_raw = if (b + c) stats::binom.test(b, b + c)$p.value else 1, stringsAsFactors = FALSE)
      }))
      one$p_holm <- stats::p.adjust(one$p_raw, "holm")
      pairs[[a]] <- one
    }
  }
  list(products = products, repeated = repeated, tests = do.call(rbind, unname(tests)), pairs = do.call(rbind, unname(pairs)))
}

# ---- Report tables (Thai); not part of the standalone script ----
jar_signed <- function(x, digits) paste0(ifelse(is.na(x) | x == 0, "", ifelse(x > 0, "+", "−")), format_fixed(abs(x), digits))

jar_direction_table <- function(d, pct_threshold, digits) {
  count <- function(n, pct) paste0(n, " (", format_fixed(pct, digits), "%)")
  side <- ifelse(d$low > d$high, "น้อยไป", "มากไป")
  low <- !is.na(d$pct_low) & d$pct_low >= pct_threshold
  high <- !is.na(d$pct_high) & d$pct_high >= pct_threshold
  verdict <- ifelse(is.na(d$p), "ประเมินไม่ได้",
    ifelse(d$significant, paste0("เอนไปทาง “", side, "”", ifelse(low | high, "", " แต่ต่ำกว่าเกณฑ์สัดส่วน")),
      ifelse(low & high, "เห็นต่างกันสองฝั่ง", "ไม่พบทิศทางชัดเจน")))
  data.frame(`ผลิตภัณฑ์` = d$product, `คุณลักษณะ` = d$attribute, `น้อยไป` = count(d$low, d$pct_low),
    `มากไป` = count(d$high, d$pct_high),
    `ส่วนต่าง (จุด%)` = paste0(jar_signed(d$pct_high - d$pct_low, digits), ifelse(d$significant, "*", "")),
    `p-value` = vapply(d$p, format_p, character(1)), `ผล` = verdict, check.names = FALSE, stringsAsFactors = FALSE)
}

jar_between_table <- function(tests, alpha, digits) {
  shares <- as.data.frame(lapply(seq_len(ncol(tests$pct)), function(i)
    ifelse(is.na(tests$pct[, i]), "–", paste0(format_fixed(tests$pct[, i], digits), "%"))), stringsAsFactors = FALSE)
  names(shares) <- colnames(tests$pct)
  significant <- !is.na(tests$p) & tests$p < alpha
  cbind(data.frame(`คุณลักษณะ` = tests$attribute, `ผู้บริโภค (n)` = tests$n, check.names = FALSE, stringsAsFactors = FALSE), shares,
    data.frame(Q = ifelse(is.na(tests$q), "–", paste0(format_fixed(tests$q, 2L), ifelse(significant, "*", ""))),
      df = as.character(tests$df), `p-value` = paste0(vapply(tests$p, format_p, character(1)), ifelse(tests$exact, " †", "")),
      check.names = FALSE, stringsAsFactors = FALSE))
}

jar_pairs_table <- function(d, alpha, digits) data.frame(`คุณลักษณะ` = d$attribute, `คู่ที่เทียบ` = paste(d$first, "กับ", d$second),
  `พอดีเฉพาะตัวแรก` = d$only_first, `พอดีเฉพาะตัวหลัง` = d$only_second,
  `ส่วนต่าง (จุด%)` = paste0(jar_signed(d$difference, digits), ifelse(d$p_holm < alpha, "*", "")),
  `p-value (Holm)` = vapply(d$p_holm, format_p, character(1)), check.names = FALSE, stringsAsFactors = FALSE)

# Methods text for the options that were really used.
penalty_methodology <- function(scale, basis, model, direction, between, pairwise) paste0(
  "การวิเคราะห์ทางสถิติทั้งหมดดำเนินการด้วยโปรแกรม R วิเคราะห์ Penalty (mean drop) จากข้อมูล Just-About-Right ",
  if (scale == "5") "5 ระดับ ซึ่งรวมเป็น 3 ระดับก่อนวิเคราะห์ (1–2 = น้อยเกินไป, 3 = พอดี, 4–5 = มากเกินไป) " else "3 ระดับ ",
  "โดยเปรียบเทียบคะแนนความชอบโดยรวมของผู้บริโภคที่ตอบ JAR กับผู้ที่ตอบน้อยเกินไปหรือมากเกินไป ",
  if (basis == "product") "ด้วยการถดถอยเชิงเส้น คำนวณ mean drop และสัดส่วนผู้บริโภคแยกตามผลิตภัณฑ์" else paste0(
    "ด้วยการถดถอยเชิงเส้นตามวิธีของแพ็กเกจ SensoMineR (ฟังก์ชัน JAR) ",
    if (model == "2") "โดยปรับด้วยตัวแปร JAR อื่น ผลิตภัณฑ์ และผู้บริโภค ",
    "คำนวณ mean drop จากข้อมูลทุกผลิตภัณฑ์ และคำนวณสัดส่วนผู้บริโภคแยกตามผลิตภัณฑ์"),
  if (direction) " ทดสอบว่าสัดส่วนผู้ที่ตอบน้อยเกินไปกับมากเกินไปต่างกันหรือไม่ภายในแต่ละผลิตภัณฑ์ด้วย Sign test แบบแม่นยำ (exact binomial)",
  if (between) paste0(" เปรียบเทียบสัดส่วนผู้ที่ตอบพอดีระหว่างผลิตภัณฑ์ด้วย Cochran's Q test โดยใช้เฉพาะผู้บริโภคที่ประเมินครบทุกผลิตภัณฑ์",
    if (pairwise) " และเปรียบเทียบรายคู่ด้วย McNemar's test แบบแม่นยำ ปรับค่า p ด้วยวิธี Holm"))
