# Non-destructive variable setup, computed variables, transforms, and row filters (jamovi-inspired).

empty_data_prep <- function() {
  list(
    setup = list(),      # named list keyed by original/current column name
    computed = list(),   # list of list(name, formula, description)
    transforms = list(), # list of list(name, source, mode, spec, description)
    filters = list(),    # list of list(id, expr, active)
    deleted = character()
  )
}

# Parse comma-separated missing value tokens (e.g. "99, 999, ไม่ระบุ")
parse_missing_tokens <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) return(character())
  tokens <- trimws(strsplit(as.character(text), ",", fixed = TRUE)[[1]])
  unique(tokens[nzchar(tokens)])
}

# Parse "old = new" lines for value labels or recoding
parse_mapping_lines <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) return(character())
  lines <- trimws(strsplit(as.character(text), "\r?\n")[[1]])
  lines <- lines[nzchar(lines)]
  out <- character()
  for (ln in lines) {
    pos <- regexpr("=", ln, fixed = TRUE)
    if (pos > 1L) {
      k <- trimws(substr(ln, 1L, pos - 1L))
      v <- trimws(substr(ln, pos + 1L, nchar(ln)))
      if (nzchar(k)) out[[k]] <- v
    }
  }
  out
}

# Safe row-wise helpers available inside Compute Variable formulas
compute_eval_env <- function(df) {
  env <- new.env(parent = baseenv())
  for (nm in names(df)) assign(nm, df[[nm]], envir = env)
  mat_args <- function(...) {
    args <- list(...)
    if (!length(args)) stop("กรุณาระบุคอลัมน์อย่างน้อย 1 คอลัมน์ในสูตร", call. = FALSE)
    do.call(cbind, lapply(args, function(x) suppressWarnings(as.numeric(as.character(x)))))
  }
  env$MEAN <- function(...) {
    m <- mat_args(...)
    out <- rowMeans(m, na.rm = TRUE)
    out[is.nan(out)] <- NA_real_
    out
  }
  env$SUM <- function(...) {
    m <- mat_args(...)
    all_na <- apply(is.na(m), 1L, all)
    out <- rowSums(m, na.rm = TRUE)
    out[all_na] <- NA_real_
    out
  }
  env$SD <- function(...) {
    m <- mat_args(...)
    apply(m, 1L, function(r) if (sum(is.finite(r)) < 2L) NA_real_ else stats::sd(r, na.rm = TRUE))
  }
  env$MIN <- function(...) {
    m <- mat_args(...)
    apply(m, 1L, function(r) if (!any(is.finite(r))) NA_real_ else min(r, na.rm = TRUE))
  }
  env$MAX <- function(...) {
    m <- mat_args(...)
    apply(m, 1L, function(r) if (!any(is.finite(r))) NA_real_ else max(r, na.rm = TRUE))
  }
  env$Z <- function(x) {
    v <- suppressWarnings(as.numeric(as.character(x)))
    s <- stats::sd(v, na.rm = TRUE)
    if (!is.finite(s) || s == 0) return(rep(NA_real_, length(v)))
    (v - mean(v, na.rm = TRUE)) / s
  }
  env$LOG10 <- function(x) suppressWarnings(log10(as.numeric(as.character(x))))
  env$LN <- function(x) suppressWarnings(log(as.numeric(as.character(x))))
  env$SQRT <- function(x) suppressWarnings(sqrt(as.numeric(as.character(x))))
  env$ABS <- function(x) suppressWarnings(abs(as.numeric(as.character(x))))
  env$ROUND <- function(x, digits = 0) round(suppressWarnings(as.numeric(as.character(x))), digits = digits)
  env$IF <- function(cond, yes, no) ifelse(cond, yes, no)
  env
}

eval_compute_formula <- function(df, formula_text) {
  expr_txt <- trimws(as.character(formula_text %||% ""))
  if (!nzchar(expr_txt)) stop("กรุณากรอกสูตรคำนวณ", call. = FALSE)
  parsed <- tryCatch(parse_formula_text(expr_txt), error = function(e) stop("สูตรไม่ถูกต้อง: ", conditionMessage(e), call. = FALSE))
  if (length(parsed) != 1L) stop("กรุณากรอกสูตรเพียง 1 นิพจน์", call. = FALSE)
  val <- tryCatch(eval(parsed[[1]], envir = compute_eval_env(df)),
    error = function(e) stop("คำนวณสูตรไม่สำเร็จ: ", conditionMessage(e), call. = FALSE))
  if (length(val) == 1L) val <- rep(val, nrow(df))
  if (length(val) != nrow(df)) stop("ผลลัพธ์ของสูตรมีจำนวนแถวไม่ตรงกับชุดข้อมูล", call. = FALSE)
  val
}

eval_transform_column <- function(vec, mode, spec = "") {
  if (mode %in% c("reverse_5", "reverse_7", "reverse_4")) {
    max_val <- switch(mode, reverse_5 = 5, reverse_7 = 7, reverse_4 = 4)
    num <- suppressWarnings(as.numeric(as.character(vec)))
    out <- ifelse(is.finite(num) & num >= 1 & num <= max_val, (max_val + 1) - num, NA_real_)
    return(out)
  }
  if (identical(mode, "bin")) {
    num <- suppressWarnings(as.numeric(as.character(vec)))
    parts <- strsplit(trimws(as.character(spec %||% "")), "|", fixed = TRUE)[[1]]
    breaks_txt <- if (length(parts) >= 1L) parts[1] else ""
    labels_txt <- if (length(parts) >= 2L) parts[2] else ""
    cuts <- sort(unique(stats::na.omit(suppressWarnings(as.numeric(trimws(strsplit(breaks_txt, ",", fixed = TRUE)[[1]]))))))
    if (!length(cuts)) stop("กรุณาระบุจุดแบ่งช่วงเป็นตัวเลขคั่นด้วยจุลภาค เช่น 20, 30, 40", call. = FALSE)
    full_breaks <- c(-Inf, cuts, Inf)
    default_labels <- c(
      paste0("≤ ", cuts[1]),
      if (length(cuts) > 1L) vapply(seq_len(length(cuts) - 1L), function(i) paste0("> ", cuts[i], " – ", cuts[i + 1L]), ""),
      paste0("> ", cuts[length(cuts)])
    )
    user_labels <- if (nzchar(trimws(labels_txt))) trimws(strsplit(labels_txt, ",", fixed = TRUE)[[1]]) else character()
    labs <- if (length(user_labels) == length(default_labels)) user_labels else default_labels
    return(cut(num, breaks = full_breaks, labels = labs, right = TRUE, ordered_result = TRUE))
  }
  if (identical(mode, "recode")) {
    mp <- parse_mapping_lines(spec)
    if (!length(mp)) stop("กรุณาระบุการจับคู่ค่าในรูปแบบ ค่าเดิม = ค่าใหม่ (บรรทัดละ 1 คู่)", call. = FALSE)
    chr <- as.character(vec)
    out <- chr
    hit <- !is.na(chr) & (chr %in% names(mp))
    out[hit] <- unname(mp[chr[hit]])
    # Preserve level order from mapping + any untouched values
    lvls <- unique(c(unname(mp), unique(out[!is.na(out)])))
    return(factor(out, levels = lvls))
  }
  stop("ไม่รู้จักรูปแบบการแปลงค่าที่เลือก", call. = FALSE)
}

# Infer default measure type for display in the Variables tab
infer_measure_type <- function(vec, setup_entry = NULL) {
  if (!is.null(setup_entry$measure) && nzchar(setup_entry$measure)) return(setup_entry$measure)
  if (is.ordered(vec)) return("ordinal")
  if (is.numeric(vec)) return("continuous")
  "nominal"
}

measure_type_label <- function(m) {
  switch(m,
    nominal = "นามบัญญัติ",
    ordinal = "เรียงลำดับ",
    continuous = "ต่อเนื่อง",
    id = "รหัส (ID)",
    "นามบัญญัติ"
  )
}

# Apply all data-prep steps (setup -> computed -> transforms -> deleted -> filters).
# Returns list(data = filtered_df, full_data = unfiltered_df, row_mask = logical, meta = list, filter_errors = character).
apply_data_prep <- function(raw_data, prep = empty_data_prep()) {
  if (is.null(raw_data)) return(NULL)
  df <- raw_data
  meta <- list()

  # 1. Variable Setup (missing values, type conversion, value labels, level order, rename)
  if (length(prep$setup)) {
    for (orig_name in names(prep$setup)) {
      if (!orig_name %in% names(df)) next
      cfg <- prep$setup[[orig_name]]
      vec <- df[[orig_name]]

      # Custom missing values -> NA
      miss <- parse_missing_tokens(cfg$missing)
      if (length(miss)) {
        chr <- trimws(as.character(vec))
        is_miss <- !is.na(chr) & (chr %in% miss)
        if (is.numeric(vec)) {
          miss_num <- suppressWarnings(as.numeric(miss))
          miss_num <- miss_num[is.finite(miss_num)]
          if (length(miss_num)) is_miss <- is_miss | (!is.na(vec) & vec %in% miss_num)
        }
        vec[is_miss] <- NA
      }

      # Value labels (old = new) before factor ordering
      lbl_map <- parse_mapping_lines(cfg$labels)
      if (length(lbl_map)) {
        chr <- as.character(vec)
        hit <- !is.na(chr) & (chr %in% names(lbl_map))
        chr[hit] <- unname(lbl_map[chr[hit]])
        vec <- chr
      }

      # Data type & measure type conversion
      dtype <- cfg$dtype %||% "auto"
      measure <- cfg$measure %||% ""
      if (identical(dtype, "numeric") || (identical(dtype, "auto") && identical(measure, "continuous"))) {
        vec <- suppressWarnings(as.numeric(as.character(vec)))
      } else if (identical(dtype, "text") || identical(measure, "nominal") || identical(measure, "ordinal") || identical(measure, "id")) {
        vec <- as.character(vec)
      }

      # Explicit level order for categorical variables
      order_txt <- trimws(as.character(cfg$level_order %||% ""))
      if (!is.numeric(vec) && nzchar(order_txt)) {
        ord <- trimws(strsplit(order_txt, "\r?\n")[[1]])
        ord <- unique(ord[nzchar(ord)])
        present <- unique(as.character(vec[!is.na(vec)]))
        final_levels <- unique(c(ord, setdiff(present, ord)))
        vec <- factor(as.character(vec), levels = final_levels, ordered = identical(measure, "ordinal"))
      } else if (!is.numeric(vec) && identical(measure, "ordinal")) {
        vec <- factor(as.character(vec), ordered = TRUE)
      }

      df[[orig_name]] <- vec

      # Rename column if requested and valid
      new_name <- trimws(as.character(cfg$rename %||% ""))
      target_name <- orig_name
      if (nzchar(new_name) && !identical(new_name, orig_name) && !(new_name %in% names(df))) {
        names(df)[match(orig_name, names(df))] <- new_name
        target_name <- new_name
      }
      meta[[target_name]] <- list(
        origin = "data",
        orig_name = orig_name,
        measure = infer_measure_type(df[[target_name]], cfg),
        description = trimws(as.character(cfg$description %||% "")),
        missing = trimws(as.character(cfg$missing %||% ""))
      )
    }
  }

  # 2-3. Computed variables, then transformed ones. An item may build on another that comes later
  # in this order (a score made from reverse-coded items), so those left over are tried again
  # until nothing more can be worked out.
  apply_item <- function(item) {
    nm <- trimws(as.character(item$name %||% ""))
    if (!nzchar(nm)) return(TRUE)
    if (identical(item$kind, "computed")) {
      val <- tryCatch(eval_compute_formula(df, item$formula), error = function(e) NULL)
      if (is.null(val)) return(FALSE)
      entry <- list(
        origin = "computed",
        formula = item$formula,
        measure = if (is.numeric(val)) "continuous" else "nominal",
        description = trimws(as.character(item$description %||% item$formula))
      )
    } else {
      src <- as.character(item$source %||% "")
      if (!(src %in% names(df))) return(FALSE)
      val <- tryCatch(eval_transform_column(df[[src]], item$mode, item$spec), error = function(e) NULL)
      if (is.null(val)) return(FALSE)
      entry <- list(
        origin = "transformed",
        source = src,
        mode = item$mode,
        measure = infer_measure_type(val),
        description = trimws(as.character(item$description %||% paste0("แปลงจาก ", src)))
      )
    }
    df[[nm]] <<- val
    meta[[nm]] <<- entry
    TRUE
  }
  pending <- c(lapply(prep$computed, function(x) c(x, kind = "computed")),
    lapply(prep$transforms, function(x) c(x, kind = "transformed")))
  while (length(pending)) {
    done <- vapply(pending, apply_item, logical(1))
    if (!any(done)) break
    pending <- pending[!done]
  }

  # 4. Deleted columns
  if (length(prep$deleted)) {
    keep <- setdiff(names(df), prep$deleted)
    if (length(keep)) df <- df[keep]
  }

  # Fill default metadata for untouched columns
  for (nm in names(df)) {
    if (is.null(meta[[nm]])) {
      meta[[nm]] <- list(
        origin = "data",
        orig_name = nm,
        measure = infer_measure_type(df[[nm]]),
        description = "",
        missing = ""
      )
    }
  }

  # 5. Row Filters
  row_mask <- rep(TRUE, nrow(df))
  filter_errors <- character()
  active_count <- 0L
  if (length(prep$filters)) {
    env <- compute_eval_env(df)
    for (flt in prep$filters) {
      if (!isTRUE(flt$active)) next
      expr_txt <- trimws(as.character(flt$expr %||% ""))
      if (!nzchar(expr_txt)) next
      active_count <- active_count + 1L
      ok <- tryCatch({
        res <- eval(parse_formula_text(expr_txt)[[1]], envir = env)
        if (!is.logical(res) || length(res) != nrow(df)) stop("เงื่อนไขต้องให้ค่า TRUE/FALSE")
        res[is.na(res)] <- FALSE
        res
      }, error = function(e) {
        filter_errors <<- c(filter_errors, paste0(expr_txt, ": ", conditionMessage(e)))
        NULL
      })
      if (!is.null(ok)) row_mask <- row_mask & ok
    }
  }

  filtered_df <- df[row_mask, , drop = FALSE]
  rownames(filtered_df) <- NULL

  list(
    data = filtered_df,
    full_data = df,
    row_mask = row_mask,
    active_filters = active_count,
    filter_errors = filter_errors,
    meta = meta
  )
}
