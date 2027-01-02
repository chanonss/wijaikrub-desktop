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
# `aliases` (earlier name -> present name) keeps formulas written before a rename working.
compute_eval_env <- function(df, aliases = character()) {
  env <- new.env(parent = baseenv())
  for (nm in names(df)) assign(nm, formula_values(df[[nm]]), envir = env)
  for (old in setdiff(names(aliases), names(df))) {
    if (aliases[[old]] %in% names(df)) assign(old, formula_values(df[[aliases[[old]]]]), envir = env)
  }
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

# Ordinal answers stored as numbers count as numbers in a formula or filter.
formula_values <- function(vec) if (is.ordered(vec) && levels_are_numbers(vec)) rank_values(vec) else vec
levels_are_numbers <- function(vec) nlevels(vec) > 0L && !anyNA(suppressWarnings(as.numeric(levels(vec))))
# An ordinal variable as numbers that keep its order: its own numbers, or else the position of each level.
rank_values <- function(vec) {
  if (!is.ordered(vec)) return(vec)
  if (levels_are_numbers(vec)) as.numeric(levels(vec))[as.integer(vec)] else as.integer(vec)
}

# Functions a formula or filter may call. Formulas are saved in project files, so opening a file from
# someone else must not be able to run anything beyond calculations on the data.
FORMULA_FUNCTIONS <- c("(", "+", "-", "*", "/", "^", "%%", "%/%", ":", "==", "!=", ">", ">=", "<", "<=", "&", "|", "!", "&&", "||", "%in%",
  "MEAN", "SUM", "SD", "MIN", "MAX", "Z", "LOG10", "LN", "SQRT", "ABS", "ROUND", "IF", "c", "is.na", "is.finite", "ifelse", "xor",
  "abs", "sqrt", "exp", "log", "log10", "log2", "log1p", "round", "floor", "ceiling", "trunc", "signif", "sum", "mean", "min", "max",
  "pmin", "pmax", "range", "cumsum", "rank", "length", "nchar", "substr", "toupper", "tolower", "trimws", "startsWith", "endsWith",
  "grepl", "sub", "gsub", "paste", "paste0", "rowSums", "rowMeans", "cbind", "as.numeric", "as.integer", "as.character", "as.logical",
  "sin", "cos", "tan", "duplicated", "unique", "seq_along", "nlevels", "any", "all")
formula_expression <- function(text) {
  parsed <- tryCatch(parse_formula_text(text), error = function(e) stop("สูตรไม่ถูกต้อง: ", conditionMessage(e), call. = FALSE))
  if (length(parsed) != 1L) stop("กรุณากรอกสูตรเพียง 1 นิพจน์", call. = FALSE)
  check <- function(e) {
    if (!is.call(e)) {
      if (!is.name(e) && !is.atomic(e)) stop("สูตรมีรูปแบบที่ใช้ไม่ได้", call. = FALSE)
      return(invisible(TRUE))
    }
    name <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (!name %in% FORMULA_FUNCTIONS) stop("สูตรใช้คำสั่งนี้ไม่ได้: ", if (nzchar(name)) name else paste(deparse(e[[1L]]), collapse = ""), call. = FALSE)
    for (i in seq_along(e)[-1L]) if (!identical(e[[i]], quote(expr = ))) check(e[[i]])
    invisible(TRUE)
  }
  check(parsed[[1L]])
  parsed[[1L]]
}
# Names used by every formula, filter and transform of a set of settings.
formula_names <- function(text) tryCatch(all.vars(formula_expression(text)), error = function(e) character())
prep_references <- function(prep, without = NULL) {
  items <- Filter(function(x) !identical(x$name, without), c(prep$computed, prep$transforms))
  unique(unlist(c(lapply(items, function(x) if (is.null(x$formula)) x$source else formula_names(x$formula)),
    lapply(prep$filters, function(x) formula_names(x$expr)))))
}
# Names a new or renamed variable cannot take: those in use, those of deleted columns, and earlier names
# that a formula still uses for another variable. `except` is the variable being renamed.
reserved_variable_names <- function(prep, bundle, except = NULL) {
  aliases <- bundle$aliases[bundle$aliases != (except %||% "")]
  setdiff(unique(c(names(bundle$full_data), prep$deleted, vapply(c(prep$computed, prep$transforms), function(x) x$name, ""),
    intersect(names(aliases), prep_references(prep)))), except)
}
# Not make.unique(): it misses a match when the same Thai name is stored in two encodings.
free_variable_name <- function(name, taken) {
  free <- name; i <- 0L
  while (free %in% taken) { i <- i + 1L; free <- paste0(name, "_", i) }
  free
}
# "" when the name can be used, otherwise what is wrong with it.
variable_name_problem <- function(name, prep, bundle, except = NULL) {
  if (!name %in% reserved_variable_names(prep, bundle, except)) return("")
  if (name %in% names(bundle$full_data)) return("มีตัวแปรชื่อนี้อยู่แล้วในข้อมูล ถ้าใช้ชื่อซ้ำ ข้อมูลเดิมอาจถูกทับ")
  if (name %in% prep$deleted) return("ชื่อนี้เป็นของตัวแปรที่ลบไปแล้ว กด ‘เลิกทำ’ เพื่อนำตัวแปรเดิมกลับมา หรือตั้งชื่ออื่น")
  "ชื่อนี้เป็นชื่อเดิมของตัวแปรอื่นที่สูตรยังใช้อยู่"
}
# Takes a variable out. A computed one leaves completely, unless something else is calculated from it.
delete_variable <- function(prep, bundle, name) {
  derived <- bundle$meta[[name]]$origin %in% c("computed", "transformed")
  known_as <- c(name, names(bundle$aliases)[bundle$aliases == name])
  if (derived && !any(known_as %in% prep_references(prep, without = name))) {
    for (kind in c("computed", "transforms")) prep[[kind]] <- Filter(function(x) !identical(x$name, name), prep[[kind]])
  } else prep$deleted <- unique(c(prep$deleted, name))
  prep
}
# Saves the settings of one variable, whether it came from the file or was calculated.
set_variable <- function(prep, bundle, name, cfg) {
  renamed <- nzchar(cfg$rename) && !identical(cfg$rename, name)
  meta <- bundle$meta[[name]]
  if (meta$origin %in% c("computed", "transformed")) {
    for (kind in c("computed", "transforms")) prep[[kind]] <- lapply(prep[[kind]], function(item) {
      if (!identical(item$name, name)) return(item)
      if (renamed) { item$aliases <- unique(c(item$aliases, name)); item$name <- cfg$rename }
      item$description <- cfg$description
      item$setup <- cfg[c("measure", "dtype", "missing", "labels", "level_order")]
      item
    })
    return(prep)
  }
  key <- meta$orig_name %||% name
  cfg$aliases <- unique(c(prep$setup[[key]]$aliases, if (renamed) name))
  prep$setup[[key]] <- cfg
  prep
}
variable_settings <- function(prep, bundle, name) {
  meta <- bundle$meta[[name]]
  if (!meta$origin %in% c("computed", "transformed")) return(prep$setup[[meta$orig_name %||% name]] %||% list())
  item <- Find(function(x) identical(x$name, name), c(prep$computed, prep$transforms))
  c(list(description = item$description), item$setup)
}

eval_compute_formula <- function(df, formula_text, aliases = character()) {
  expr_txt <- trimws(as.character(formula_text %||% ""))
  if (!nzchar(expr_txt)) stop("กรุณากรอกสูตรคำนวณ", call. = FALSE)
  parsed <- formula_expression(expr_txt)
  val <- tryCatch(eval(parsed, envir = compute_eval_env(df, aliases)),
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

MEASURE_TYPES <- list(
  nominal = c("แบ่งกลุ่ม", "Nominal", "ไม่มีกลุ่มไหนมากกว่ากัน เช่น เพศ คณะ"),
  ordinal = c("เรียงลำดับได้", "Ordinal", "มีมากน้อย เช่น ความพึงพอใจ วุฒิ"),
  continuous = c("ตัวเลขที่วัดได้", "Continuous", "หาค่าเฉลี่ยได้ เช่น อายุ คะแนนสอบ"),
  id = c("รหัส", "ID", "ใช้ระบุคน ไม่นำไปวิเคราะห์"))
measure_type_label <- function(m) (MEASURE_TYPES[[m]] %||% MEASURE_TYPES$nominal)[1]

# Values given as "no answer" -> NA
drop_missing <- function(vec, text) {
  miss <- parse_missing_tokens(text)
  if (!length(miss)) return(vec)
  chr <- trimws(as.character(vec))
  is_miss <- !is.na(chr) & (chr %in% miss)
  if (is.numeric(vec)) {
    miss_num <- suppressWarnings(as.numeric(miss))
    miss_num <- miss_num[is.finite(miss_num)]
    if (length(miss_num)) is_miss <- is_miss | (!is.na(vec) & vec %in% miss_num)
  }
  vec[is_miss] <- NA
  vec
}
# Values in order: by number when all are numbers (2 before 10), otherwise by text
sort_values <- function(values) {
  values <- sort(unique(values))
  if (length(values) && !anyNA(suppressWarnings(as.numeric(values)))) values[order(as.numeric(values))] else values
}
# The different values of a column as they are, without spaces around them.
natural_values <- function(vec) {
  present <- trimws(as.character(unique(vec[!is.na(vec)])))
  if (is.factor(vec)) unique(intersect(trimws(levels(vec)), present)) else sort_values(present)
}
order_lines <- function(text) {
  lines <- trimws(strsplit(as.character(text %||% ""), "\r?\n")[[1]])
  unique(lines[nzchar(lines)])
}
# How many answers are not numbers, and so would be left empty in a continuous variable.
not_numbers <- function(vec) sum(!is.na(vec) & nzchar(trimws(as.character(vec))) & is.na(suppressWarnings(as.numeric(as.character(vec)))))

# One column with its settings: missing values, value labels, type and order of the levels.
prepare_column <- function(vec, cfg) {
  vec <- drop_missing(vec, cfg$missing)
  natural <- natural_values(vec)
  dtype <- cfg$dtype %||% "auto"
  measure <- cfg$measure %||% ""
  to_number <- identical(dtype, "numeric") || (identical(dtype, "auto") && identical(measure, "continuous"))

  # Value labels (old = new) before factor ordering. Worded labels do not fit a column of numbers:
  # they wait in the settings until the variable is a group again.
  lbl_map <- parse_mapping_lines(cfg$labels)
  if (to_number) lbl_map <- lbl_map[!is.na(suppressWarnings(as.numeric(lbl_map)))]
  if (length(lbl_map)) {
    chr <- as.character(vec)
    key <- trimws(chr)
    hit <- !is.na(chr) & (key %in% names(lbl_map))
    chr[hit] <- unname(lbl_map[key[hit]])
    vec <- chr
    hit <- natural %in% names(lbl_map)
    natural[hit] <- unname(lbl_map[natural[hit]])
    natural <- unique(natural)
  }

  # Data type & measure type conversion
  if (to_number) {
    vec <- suppressWarnings(as.numeric(as.character(vec)))
  } else if (identical(dtype, "text") || identical(measure, "nominal") || identical(measure, "ordinal") || identical(measure, "id")) {
    vec <- as.character(vec)
  }

  # Levels: the order that was set, then the other values in their natural order
  if (!is.numeric(vec)) {
    ord <- setdiff(order_lines(cfg$level_order), parse_missing_tokens(cfg$missing))
    hit <- ord %in% names(lbl_map)
    ord[hit] <- unname(lbl_map[ord[hit]])
    if (length(ord) || measure %in% c("nominal", "ordinal"))
      vec <- factor(trimws(as.character(vec)), levels = unique(c(ord, natural)), ordered = identical(measure, "ordinal"))
  }
  vec
}

# ---- The variable settings panel ----
# The column as it is before its settings are applied.
variable_source <- function(prep, bundle, raw, name) {
  meta <- bundle$meta[[name]]
  if (!meta$origin %in% c("computed", "transformed")) return(raw[[meta$orig_name %||% name]])
  for (kind in c("computed", "transforms")) prep[[kind]] <- lapply(prep[[kind]], function(item) {
    if (identical(item$name, name)) item$setup <- NULL
    item
  })
  prep$filters <- list()
  apply_data_prep(raw, prep)$full_data[[name]]
}
# One row for each value: the value in the file, its label ("" = none) and whether the data has it.
variable_levels <- function(vec, cfg) {
  natural <- natural_values(drop_missing(vec, cfg$missing))
  labels <- parse_mapping_lines(cfg$labels)
  ord <- order_lines(cfg$level_order)
  # The order may be written with labels instead of values
  worded <- !ord %in% c(natural, names(labels)) & ord %in% labels
  ord[worded] <- names(labels)[match(ord[worded], labels)]
  unused <- setdiff(names(labels), natural)
  rest <- if (is.factor(vec)) c(natural, unused) else sort_values(c(natural, unused))
  value <- setdiff(unique(c(ord, rest)), parse_missing_tokens(cfg$missing))
  label <- unname(labels[value]); label[is.na(label)] <- ""
  data.frame(value = value, label = as.character(label), present = value %in% natural, ordered = value %in% ord, stringsAsFactors = FALSE)
}
# One change made in the panel. Gives back the new settings; the other settings of the variable stay.
edit_variable <- function(prep, bundle, raw, name, field, value, item = NULL) {
  old <- variable_settings(prep, bundle, name)
  cfg <- list(rename = name, measure = bundle$meta[[name]]$measure, dtype = "auto", missing = "", description = "", labels = "", level_order = "")
  for (key in setdiff(names(cfg), "rename")) if (length(old[[key]]) && nzchar(old[[key]])) cfg[[key]] <- old[[key]]
  value <- trimws(gsub("[\r\n]+", " ", as.character(value)))
  if (field == "name") {
    if (!nzchar(value)) return(prep)
    cfg$rename <- value
  } else if (field == "measure") {
    if (!value %in% names(MEASURE_TYPES)) return(prep)
    cfg$measure <- value; cfg$dtype <- "auto"
  } else if (field %in% c("missing", "description")) {
    cfg[[field]] <- value
  } else if (field %in% c("label", "move")) {
    rows <- variable_levels(variable_source(prep, bundle, raw, name), cfg)
    at <- match(item, rows$value)
    if (is.na(at)) return(prep)
    if (field == "label") {
      if (grepl("=", item, fixed = TRUE)) return(prep)
      rows$label[at] <- if (identical(value, item)) "" else value
      has <- nzchar(rows$label)
      cfg$labels <- paste(rows$value[has], "=", rows$label[has], collapse = "\n")
    } else {
      to <- at + if (identical(value, "up")) -1L else 1L
      if (to < 1L || to > nrow(rows)) return(prep)
      rows[c(at, to), ] <- rows[c(to, at), ]
      cfg$level_order <- paste(rows$value[rows$present | rows$ordered], collapse = "\n")
    }
  } else return(prep)
  set_variable(prep, bundle, name, cfg)
}

# Apply all data-prep steps (setup -> computed -> transforms -> deleted -> filters).
# Returns list(data = filtered_df, full_data = unfiltered_df, row_mask = logical, meta = list, filter_errors = character).
apply_data_prep <- function(raw_data, prep = empty_data_prep()) {
  if (is.null(raw_data)) return(NULL)
  df <- raw_data
  meta <- list()
  aliases <- character()   # earlier name -> present name

  # 1. Variable Setup (missing values, type conversion, value labels, level order, rename)
  if (length(prep$setup)) {
    for (orig_name in names(prep$setup)) {
      if (!orig_name %in% names(df)) next
      cfg <- prep$setup[[orig_name]]
      vec <- df[[orig_name]]

      vec <- prepare_column(vec, cfg)
      df[[orig_name]] <- vec
    }
    # All renames at once, so a name given up by one column can go to another. A name that would be used
    # twice is not applied (the app asks for another one before it gets here).
    original <- names(df)
    wanted <- vapply(original, function(nm) {
      new_name <- trimws(as.character(prep$setup[[nm]]$rename %||% ""))
      if (nzchar(new_name)) new_name else nm
    }, "", USE.NAMES = FALSE)
    repeat {
      clash <- wanted != original & wanted %in% wanted[duplicated(wanted)]
      if (!any(clash)) break
      wanted[clash] <- original[clash]
    }
    names(df) <- wanted
    for (i in which(original %in% names(prep$setup))) {
      cfg <- prep$setup[[original[i]]]
      meta[[wanted[i]]] <- list(
        origin = "data",
        orig_name = original[i],
        measure = infer_measure_type(df[[i]], cfg),
        description = trimws(as.character(cfg$description %||% "")),
        missing = trimws(as.character(cfg$missing %||% ""))
      )
      aliases[setdiff(c(original[i], cfg$aliases), wanted[i])] <- wanted[i]
    }
  }

  # 2-3. Computed variables, then transformed ones. An item may build on another that comes later
  # in this order (a score made from reverse-coded items), so those left over are tried again
  # until nothing more can be worked out.
  apply_item <- function(item) {
    nm <- trimws(as.character(item$name %||% ""))
    if (!nzchar(nm)) return(TRUE)
    if (identical(item$kind, "computed")) {
      val <- tryCatch(eval_compute_formula(df, item$formula, aliases), error = function(e) NULL)
      if (is.null(val)) return(FALSE)
      entry <- list(
        origin = "computed",
        formula = item$formula,
        measure = if (is.numeric(val)) "continuous" else "nominal",
        description = trimws(as.character(item$description %||% item$formula))
      )
    } else {
      src <- as.character(item$source %||% "")
      if (!(src %in% names(df)) && src %in% names(aliases)) src <- aliases[[src]]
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
    if (length(item$setup)) {
      val <- prepare_column(val, item$setup)
      entry$measure <- infer_measure_type(val, item$setup)
      entry$missing <- trimws(as.character(item$setup$missing %||% ""))
    }
    df[[nm]] <<- val
    meta[[nm]] <<- entry
    aliases[setdiff(as.character(item$aliases), nm)] <<- nm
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
    env <- compute_eval_env(df, aliases)
    for (flt in prep$filters) {
      if (!isTRUE(flt$active)) next
      expr_txt <- trimws(as.character(flt$expr %||% ""))
      if (!nzchar(expr_txt)) next
      active_count <- active_count + 1L
      ok <- tryCatch({
        res <- eval(formula_expression(expr_txt), envir = env)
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
  # Groups that a filter takes out completely are no longer groups
  for (nm in names(filtered_df)) if (is.factor(filtered_df[[nm]]) && !is.ordered(filtered_df[[nm]])) filtered_df[[nm]] <- droplevels(filtered_df[[nm]])
  rownames(filtered_df) <- NULL

  list(
    data = filtered_df,
    full_data = df,
    row_mask = row_mask,
    active_filters = active_count,
    filter_errors = filter_errors,
    meta = meta,
    aliases = aliases
  )
}

# Tests on ranks accept ordinal variables: the chosen columns become numbers that keep the order.
RANK_METHOD_COLUMNS <- list(mann_whitney = "outcomes", kruskal = "outcomes", wilcoxon = c("first", "second"), friedman = "variables")
rank_method_data <- function(data, method, parameters) {
  chosen <- unlist(parameters[RANK_METHOD_COLUMNS[[method]]], use.names = FALSE)
  chosen <- chosen[vapply(chosen, function(nm) is.ordered(data[[nm]]), logical(1))]
  worded <- chosen[!vapply(chosen, function(nm) levels_are_numbers(data[[nm]]), logical(1))]
  if (method %in% c("wilcoxon", "friedman") && length(worded)) {
    # Positions can be compared between columns only when all columns share one scale.
    all_columns <- unlist(parameters[RANK_METHOD_COLUMNS[[method]]], use.names = FALSE)
    scales <- lapply(all_columns, function(nm) levels(data[[nm]]))
    if (length(unique(scales)) > 1L) stop("ตัวแปรที่นำมาเทียบกันต้องมีระดับและลำดับเหมือนกันทุกตัว กรุณาตรวจ ‘ลำดับระดับค่า’ ในการตั้งค่าตัวแปร: ",
      paste(all_columns, collapse = ", "), call. = FALSE)
  }
  note <- vapply(worded, function(nm) paste0(nm, " เป็นตัวแปรเรียงลำดับ ตัวเลขในตารางคือลำดับของระดับ: ",
    paste0(seq_len(nlevels(data[[nm]])), " = ", levels(data[[nm]]), collapse = ", ")), "")
  for (nm in chosen) data[[nm]] <- rank_values(data[[nm]])
  list(data = data, note = unname(note))
}
