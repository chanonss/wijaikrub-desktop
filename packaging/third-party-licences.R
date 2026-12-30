# Writes the licences of everything an installer contains, read from the packages themselves.
# Usage: Rscript packaging/third-party-licences.R <R-library> <out.txt> [macos|windows]
# Run from the repository root. Every R package found in the library, and every package the app needs,
# must end up in the file: the script stops if one is missing.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L) stop("usage: third-party-licences.R <R-library> <out.txt> [macos|windows]")
# Names such as Gábor Csárdi need a UTF-8 locale, also when a build shell has none.
for (loc in c("en_US.UTF-8", "C.UTF-8")) if (!isTRUE(l10n_info()[["UTF-8"]])) suppressWarnings(Sys.setlocale("LC_ALL", loc))
if (!isTRUE(l10n_info()[["UTF-8"]])) stop("A UTF-8 locale is needed")
lib <- normalizePath(args[1], mustWork = FALSE)
out_file <- args[2]
platform <- if (length(args) >= 3L) args[3] else if (.Platform$OS.type == "windows") "windows" else "macos"
.libPaths(c(if (dir.exists(lib)) lib, .libPaths()))
source(file.path("app", "R", "dependencies.R"))

read_utf8 <- function(path) {
  x <- readLines(path, warn = FALSE, encoding = "UTF-8")
  bad <- !validUTF8(x)
  x[bad] <- iconv(x[bad], "latin1", "UTF-8")
  sub("^\ufeff", "", x)
}
rule <- strrep("=", 78)
text <- character()
add <- function(...) text <<- c(text, ...)
heading <- function(title) add("", rule, title, rule, "")

in_library <- if (dir.exists(lib)) basename(dirname(Sys.glob(file.path(lib, "*", "DESCRIPTION")))) else character()
packages <- sort(union(in_library, about_dependency_closure()), method = "radix")

add("WijaiKrub: third-party software and licences",
  "",
  "WijaiKrub is free software under the GNU General Public License v3.0 (see LICENSE).",
  "This file lists the software it contains, with copyright holders and licence texts.",
  "Source code of WijaiKrub: https://github.com/chanonss/wijaikrub-desktop",
  "Source code of every R package: https://cran.r-project.org/src/contrib/ and, for older versions,",
  "https://cran.r-project.org/src/contrib/Archive/<package>/",
  "Source code of the libraries compiled into the R packages: https://github.com/R-macos/recipes (macOS)",
  "and https://cran.r-project.org/bin/windows/Rtools/ (Windows).",
  "", "Contents:", "  1. R packages", "  2. Libraries compiled into, or shipped inside, R packages",
  "  3. Icons, logo and desktop components", "  4. Standard licence texts")

heading(sprintf("1. R PACKAGES (%d)", length(packages)))
nested <- "^(LICEN[CS]E|COPYING|COPYRIGHTS?|NOTICE|AUTHORS|OFL|.*-AUTHORS)([.].*)?$"
for (pkg in packages) {
  d <- utils::packageDescription(pkg)
  if (!is.list(d)) stop("Package not found: ", pkg)
  people <- if (!is.null(d[["Authors@R"]])) tryCatch(eval(parse(text = d[["Authors@R"]])), error = function(e) NULL)
  holders <- if (inherits(people, "person") && length(people)) {
    is_cph <- vapply(seq_along(people), function(i) "cph" %in% people[i]$role, logical(1))
    if (!any(is_cph)) is_cph <- vapply(seq_along(people), function(i) any(c("aut", "cre") %in% people[i]$role), logical(1))
    format(people[is_cph], include = c("given", "family", "comment"))
  } else d[["Author"]]
  add(strrep("-", 78), sprintf("%s %s", pkg, d[["Version"]]),
    paste("Licence:", d[["License"]]),
    paste("Source: https://cran.r-project.org/package=", pkg, sep = ""),
    "Copyright holders / authors:", paste("  ", gsub("\\s*\n\\s*", " ", enc2utf8(as.character(holders)))))
  dir <- find.package(pkg)
  files <- sort(list.files(dir, recursive = TRUE, full.names = TRUE), method = "radix")
  files <- files[grepl(nested, basename(files), ignore.case = TRUE)]
  for (f in files) add("", paste0("[", pkg, "/", substring(f, nchar(dir) + 2L), "]"), read_utf8(f))
  add("")
}

heading("2. LIBRARIES COMPILED INTO, OR SHIPPED INSIDE, R PACKAGES")
note <- function(name, used_by, licence, file = NULL) {
  add(strrep("-", 78), name, paste("In:", used_by), paste("Licence:", licence))
  if (!is.null(file)) add("", read_utf8(file.path("packaging", "licences", file)))
  add("")
}
add("Portions of this software are copyright (c) The FreeType Project (https://freetype.org). All rights reserved.",
  "This software is based in part on the work of the Independent JPEG Group.", "")
note("Anti-Grain Geometry 2.4", "ragg", "permissive (AGG 2.4)", "AGG.txt")
note("FreeType", "ragg, systemfonts, textshaping, gdtools", "FreeType License", "FreeType.txt")
note("HarfBuzz", "textshaping", "Old MIT", "HarfBuzz.txt")
note("FriBidi, by Behdad Esfahbod, Dov Grobgeld and others", "textshaping", "LGPL-2.1 or later (text in section 4); source: https://github.com/fribidi/fribidi")
note("libpng", "ragg, systemfonts, textshaping, gdtools", "libpng License", "libpng.txt")
note("libjpeg-turbo", "ragg", "IJG, BSD-3-Clause and zlib", "libjpeg-turbo.txt")
note("libjpeg-turbo: README.ijg", "ragg", "IJG License", "libjpeg-IJG.txt")
note("libtiff", "ragg", "libtiff License", "libtiff.txt")
note("libwebp", "ragg", "BSD-3-Clause", "libwebp.txt")
note("Zstandard", "ragg", "BSD-3-Clause", "zstd.txt")
note("XZ Utils (liblzma)", "ragg", "0BSD", "xz.txt")
note("XZ Utils: COPYING.0BSD", "ragg", "0BSD", "xz-0BSD.txt")
note("zlib", "zip and image packages", "zlib License", "zlib.txt")
note("bzip2", "font packages", "bzip2 License", "bzip2.txt")
note("Brotli", "font packages", "MIT", "brotli.txt")
note("ICU", "stringi", "Unicode License V3", "ICU.txt")
note("libxml2", "xml2", "MIT", "libxml2.txt")
note("libuv", "httpuv, fs", "MIT", "libuv.txt")
note("libyaml", "yaml", "MIT", "libyaml.txt")
note("NNG", "nanonext", "MIT", "NNG.txt")
note("Mbed TLS, Copyright The Mbed TLS Contributors", "nanonext, zip", "Apache-2.0 (text in section 4)")
note("OpenSSL, Copyright The OpenSSL Project Authors", "openssl", "Apache-2.0 (text in section 4)")
note("LibSass", "sass", "MIT", "libsass.txt")
note("cmark", "commonmark", "BSD-2-Clause and MIT", "cmark.txt")
note("libxls", "readxl", "BSD-2-Clause", "libxls.txt")
note("libfswatch, Copyright Enrico M. Crisostomo", "watcher", "GPL-3.0 or later (text in LICENSE); source: https://github.com/emcrisostomo/fswatch")
note("Bootstrap", "shiny, bslib, rmarkdown", "MIT", "Bootstrap.txt")
note("jQuery", "shiny, jquerylib, crosstalk", "MIT", "jQuery.txt")
note("DataTables", "DT", "MIT", "DataTables.txt")
note("selectize.js, Copyright Brian Reavis and contributors", "shiny, DT, crosstalk", "Apache-2.0 (text in section 4)")
note("bootstrap-datepicker, Copyright Stefan Petre and Andrew Rowls", "shiny", "Apache-2.0 (text in section 4)")
note("ion.rangeSlider", "shiny, crosstalk", "MIT", "ionRangeSlider.txt")
note("Font Awesome Free", "fontawesome", "icons CC BY 4.0, fonts SIL OFL 1.1, code MIT", "FontAwesome.txt")
note("highlight.js", "shiny, rmarkdown", "BSD-3-Clause", "highlightjs.txt")

heading("3. ICONS, LOGO AND DESKTOP COMPONENTS")
note("Tabler Icons, Copyright (c) 2020-2026 Pawe\u0142 Kuna, https://tabler.io/icons", "app icons (some redrawn for WijaiKrub)", "MIT (text in section 4)")
note("Sarabun, https://github.com/cadsondemak/Sarabun", "the letter outline in the WijaiKrub logo", "SIL OFL 1.1", "Sarabun-OFL.txt")
if (platform == "windows") {
  note("Microsoft Edge WebView2 SDK", "the Windows launcher", "BSD-3-Clause", "WebView2.txt")
  note("R for Windows, Copyright The R Foundation and the R Core Team", "folder R of the installation",
    "GPL-2 | GPL-3; licences of its parts: R\\COPYING, R\\doc\\COPYRIGHTS and R\\share\\licenses; source: https://cran.r-project.org/src/base/")
  note("Inno Setup, Copyright Jordan Russell and Martijn Laan, https://jrsoftware.org", "the installer program", "Inno Setup License")
}

heading("4. STANDARD LICENCE TEXTS")
templates <- file.path(R.home("share"), "licenses")
for (id in c("MIT", "BSD_2_clause", "BSD_3_clause", "Apache-2.0", "LGPL-2.1", "GPL-2")) {
  x <- read_utf8(file.path(templates, id))
  cut <- grep("^\\*{20,}$", x)
  if (length(cut)) x <- x[-seq_len(cut[1])]
  add(strrep("-", 78), id, "", x, "")
}
add("The GNU General Public License v3.0 is in the file LICENSE.")

ok <- vapply(packages, function(p) any(startsWith(text, paste0(p, " ", utils::packageVersion(p)))) ||
  any(startsWith(text, paste(p, utils::packageDescription(p)[["Version"]]))), logical(1))
if (!all(ok)) stop("Missing from the licence file: ", paste(packages[!ok], collapse = ", "))
dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
con <- file(out_file, open = "wb")
writeLines(enc2utf8(c(paste0("\ufeff", text[1]), text[-1])), con, sep = "\n", useBytes = TRUE)
close(con)
message(sprintf("Licences of %d R packages written to %s", length(packages), out_file))
