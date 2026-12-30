# Runs every analysis, export and file round trip and writes all text it produces as UTF-8.
# Run it once in a UTF-8 locale and once in another (e.g. code page 874): the outputs must be equal.
#   cd app; Rscript --vanilla ../tests/encoding.R OUTPUT_DIR
out <- commandArgs(TRUE)[1]; dir.create(out, showWarnings = FALSE, recursive = TRUE); out <- normalizePath(out)
invisible(Sys.setlocale("LC_COLLATE", "C"))
grDevices::pdf(NULL)   # no Rplots.pdf
# On Windows the code page can be chosen here, e.g. TEST_LOCALE=Thai_Thailand.874
if (nzchar(Sys.getenv("TEST_LOCALE"))) {
  Sys.setlocale("LC_CTYPE", Sys.getenv("TEST_LOCALE")); stopifnot(!l10n_info()[["UTF-8"]])
}
if (dir.exists(".local/R-library")) .libPaths(c(normalizePath(".local/R-library"), .libPaths()))
suppressPackageStartupMessages(library(shiny))
cat("native:", l10n_info()$codeset, "UTF-8:", l10n_info()[["UTF-8"]], "\n")
u <- function(text) { Encoding(text) <- "UTF-8"; text }   # this file is read as raw UTF-8 bytes
names_used <- suppressWarnings(all.names(parse("app.R", encoding = "UTF-8", keep.source = FALSE))); stopifnot(!any(grepl("[^ -~]", names_used, useBytes = TRUE)))
app <- new.env(parent = globalenv())
invisible(suppressWarnings(shiny:::sourceUTF8("app.R", app)))
code <- parse(text = readLines("../tests/encoding-cases.R", encoding = "UTF-8"), encoding = "UTF-8", keep.source = FALSE)
app$OUT <- out
app$put <- function(name, text) writeLines(enc2utf8(as.character(text)), file.path(out, paste0(name, ".txt")), useBytes = TRUE)
for (e in code) eval(e, app)
