# Text encoding on computers where R's own ("native") encoding is not UTF-8.
#
# R uses UTF-8 on macOS and on Windows 10 version 1903 or later. On an older Windows it uses the
# system code page instead (874 on a Thai computer, 1252 on an English one). There,
#   * source() reads our UTF-8 files as if they were in that code page, which garbles all Thai;
#   * names (argument names, `backticked` names) must fit in the code page, so R turns any other
#     character into text such as "<U+2260>";
#   * read.csv(fileEncoding=) and write.csv(fileEncoding=) lose characters outside the code page,
#     and reading can stop at the first one.
# Everything below is a no-op, or gives the same result, where the native encoding is UTF-8.
# This file must stay plain ASCII: app.R loads it with an ordinary source().

native_is_utf8 <- function() isTRUE(l10n_info()[["UTF-8"]])

# "<U+2260>" back to the character it stands for; always returns UTF-8.
restore_utf8 <- function(text) {
  if (native_is_utf8() || !is.character(text)) return(text)
  attributes_kept <- attributes(text)
  text <- enc2utf8(text)
  affected <- which(!is.na(text) & grepl("<U+", text, fixed = TRUE))
  for (i in affected) {
    codes <- unique(regmatches(text[i], gregexpr("<U\\+[0-9A-Fa-f]{4,8}>", text[i]))[[1]])
    for (code in codes)
      text[i] <- gsub(code, intToUtf8(strtoi(substr(code, 4L, nchar(code) - 1L), 16L)), text[i], fixed = TRUE)
  }
  attributes(text) <- attributes_kept
  text
}
# Captured print()/dput() output: there R may also write a character as its octal code, e.g. "\\265".
restore_printed <- function(text) {
  if (native_is_utf8()) return(text)
  text <- enc2utf8(text)
  pattern <- "(?<!\\\\)(?:\\\\\\\\)*\\K\\\\[23][0-7]{2}"
  found <- gregexpr(pattern, text, perl = TRUE)
  regmatches(text, found) <- lapply(regmatches(text, found), function(codes) vapply(codes, function(code) {
    char <- iconv(rawToChar(as.raw(strtoi(substring(code, 2L), 8L))), "", "UTF-8")
    if (is.na(char)) code else char
  }, "", USE.NAMES = FALSE))
  restore_utf8(text)
}
restore_names <- function(x) {
  if (!native_is_utf8() && !is.null(names(x))) names(x) <- restore_utf8(names(x))
  x
}
# stop() and warning() pass their text through the code page.
conditionMessage <- function(c) restore_utf8(base::conditionMessage(c))
# Names and text of a whole analysis result (plain lists, data frames and matrices only).
restore_result <- function(x) {
  if (native_is_utf8()) return(x)
  if (is.character(x)) x <- restore_utf8(x)
  if (is.factor(x)) levels(x) <- restore_utf8(levels(x))
  if (is.matrix(x) && !is.null(dimnames(x))) dimnames(x) <- lapply(dimnames(x), restore_utf8)
  if (is.list(x) && (!is.object(x) || is.data.frame(x))) {
    x <- restore_names(x)
    for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- restore_result(x[[i]])
  }
  x
}

# The other way round, for names in code that is about to be parsed, `name` or "name" = value: written
# as plain ASCII "<U+0E01>". parse() would otherwise keep the UTF-8 bytes of the first kind and call
# them native, and on Windows turn some characters of the second kind into others (an arrow into ^Z).
escape_names <- function(text, quote_bare = FALSE) {
  text <- enc2utf8(paste(text, collapse = "\n"))
  escape <- function(token) {
    if (native_is_utf8()) return(token)
    chars <- utf8ToInt(token)
    paste(ifelse(chars < 128L, intToUtf8(chars, multiple = TRUE), sprintf(ifelse(chars > 65535L, "<U+%08X>", "<U+%04X>"), chars)), collapse = "")
  }
  # Strings and comments are matched too, so that backticks inside them are left alone.
  pattern <- "\"(?:[^\"\\\\]|\\\\.)*\"|'(?:[^'\\\\]|\\\\.)*'|#[^\n]*|`[^`]*`"
  if (quote_bare) pattern <- paste0(pattern, "|[\\p{L}.][\\p{L}\\p{M}\\p{N}._]*")
  found <- gregexpr(paste0("(?s)", pattern), text, perl = TRUE)
  ends <- found[[1L]] + attr(found[[1L]], "match.length")
  is_name <- grepl("^\\s*=(?!=)", substring(text, ends, ends + 20L), perl = TRUE)
  regmatches(text, found) <- lapply(regmatches(text, found), function(tokens) {
    for (i in which(grepl("[^\\x01-\\x7F]", tokens, perl = TRUE) & !grepl("^['#]", tokens))) {
      if (!startsWith(tokens[i], "\"")) tokens[i] <- escape(if (startsWith(tokens[i], "`")) tokens[i] else paste0("`", tokens[i], "`"))
      else if (is_name[i] && !grepl("[\\\\`]", tokens[i])) tokens[i] <- escape(paste0("`", substr(tokens[i], 2L, nchar(tokens[i]) - 1L), "`"))
    }
    tokens
  })
  text
}
# Then puts real names back into the parsed code: x$<name> becomes x[["name"]], and
# f(<name> = x) becomes restore_names(f(<name> = x)) when a name does not fit in the code page.
restore_code <- function(code) {
  damaged <- function(name) any(grepl("<U+", name, fixed = TRUE))
  # The real name if the code page has all its characters, otherwise the ASCII form.
  real <- function(name) {
    text <- restore_utf8(name)
    ifelse(suppressWarnings(enc2utf8(enc2native(text))) == text, text, name)
  }
  if (is.name(code)) return(if (damaged(as.character(code))) as.name(restore_utf8(as.character(code))) else code)
  if (!is.call(code) && !is.pairlist(code) && !is.expression(code)) return(code)
  if (is.call(code) && identical(code[[1L]], as.name("$")) && is.name(code[[3L]]) && damaged(as.character(code[[3L]])))
    return(call("[[", restore_code(code[[2L]]), restore_utf8(as.character(code[[3L]]))))
  for (i in seq_along(code)) if (!identical(code[[i]], quote(expr = )) && !is.null(code[[i]])) code[[i]] <- restore_code(code[[i]])
  if (damaged(names(code))) {
    names(code) <- real(names(code))
    if (is.call(code) && damaged(names(code))) code <- call("restore_names", code)
  }
  code
}
parse_utf8 <- function(text, quote_bare = FALSE) {
  # parse() warns about argument names outside the code page; restore_code() repairs those.
  restore_code(suppressWarnings(parse(text = escape_names(text, quote_bare), keep.source = FALSE, encoding = "UTF-8")))
}
# source() for this app's own files, which are always UTF-8.
source_utf8 <- function(file, envir = parent.frame()) {
  code <- if (native_is_utf8()) parse(file, keep.source = FALSE, encoding = "UTF-8")
    else parse_utf8(readLines(file, encoding = "UTF-8", warn = FALSE))
  value <- NULL
  for (expression in code) value <- eval(expression, envir)
  invisible(value)
}

# A formula typed by the user. Thai names are quoted first, since R does not accept all of them bare:
# none outside UTF-8, and on some computers none with a vowel above or below, even in UTF-8.
parse_formula_text <- function(text) parse_utf8(text, quote_bare = TRUE)

# Word tables: flextable loses column names outside the code page, so it gets plain keys and the
# real names as labels.
report_flextable <- function(data) {
  if (native_is_utf8()) return(flextable::flextable(data))
  labels <- names(data)
  names(data) <- paste0("column", seq_along(data))
  flextable::set_header_labels(flextable::flextable(data), values = stats::setNames(as.list(labels), names(data)))
}

# CSV files: convert the bytes to UTF-8 ourselves, then read without going through the code page.
read_csv_utf8 <- function(path, encoding = "UTF-8", ...) {
  if (native_is_utf8()) return(utils::read.csv(path, fileEncoding = encoding, ...))
  bytes <- readBin(path, "raw", file.size(path))
  if (identical(encoding, "UTF-8-BOM")) { bytes <- bytes[-(1:3)]; encoding <- "UTF-8" }
  if (encoding %in% c("UTF-16LE", "UTF-16BE") && length(bytes) >= 2L) bytes <- bytes[-(1:2)]
  if (!identical(encoding, "UTF-8")) {
    converted <- iconv(list(bytes), from = encoding, to = "UTF-8", toRaw = TRUE)[[1L]]
    # As a last resort keep the rest of the file and show the bad bytes, e.g. "<db>".
    if (is.null(converted)) converted <- charToRaw(iconv(list(bytes), from = encoding, to = "UTF-8", sub = "byte"))
    bytes <- converted
  }
  file <- tempfile("wijaikrub-csv-", fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeBin(bytes, file)
  utils::read.csv(file, encoding = "UTF-8", ...)
}
write_csv_utf8 <- function(data, file, ...) {
  if (native_is_utf8()) return(utils::write.csv(data, file, fileEncoding = "UTF-8", ...))
  data <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
  as_bytes <- function(x) { x <- enc2utf8(x); Encoding(x) <- "bytes"; x }
  text <- vapply(data, function(x) is.character(x) || is.factor(x), logical(1))
  quoted <- function(x) ifelse(is.na(x), NA_character_, paste0("\"", gsub("\"", "\"\"", enc2utf8(as.character(x)), fixed = TRUE), "\""))
  options <- list(...)
  columns <- lapply(seq_along(data), function(j) {
    x <- if (text[j]) quoted(data[[j]]) else {
      # Let write.csv format numbers, dates and logicals, exactly as elsewhere.
      lines <- utils::capture.output(utils::write.table(data[j], col.names = FALSE, row.names = FALSE, sep = ",", quote = FALSE))
      ifelse(is.na(data[[j]]), NA_character_, lines)
    }
    x[is.na(x)] <- options$na %||% "NA"
    x
  })
  lines <- c(paste(quoted(names(data)), collapse = ","), if (nrow(data)) do.call(paste, c(unname(columns), sep = ",")))
  writeLines(enc2utf8(lines), file, useBytes = TRUE)
}

# Shiny's renderText() prints the text and captures it, which goes through the code page.
if (!native_is_utf8()) renderText <- function(expr, env = parent.frame(), quoted = FALSE, sep = " ") {
  func <- shiny::installExprFunction(expr, "func", env, quoted, label = "renderText")
  shiny::createRenderFunction(func, function(value, session, name, ...) restore_utf8(paste(as.character(value), collapse = sep)),
    shiny::textOutput)
}

# These build column names from argument names, so they lose the same characters. Where that can
# happen, the app's code uses these versions, which put the names back.
if (!native_is_utf8()) for (name in c("data.frame", "as.data.frame", "cbind", "rbind")) local({
  original <- get(name, envir = baseenv())
  assign(name, function(...) {
    call <- sys.call()
    call[[1L]] <- original
    result <- eval(call, parent.frame())
    if (is.matrix(result) && !is.null(dimnames(result))) dimnames(result) <- lapply(dimnames(result), restore_utf8)
    restore_names(result)
  }, envir = parent.env(environment()))
})
