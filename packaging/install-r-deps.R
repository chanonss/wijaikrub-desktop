# Cross-platform CRAN dependency installer for WijaiKrub (macOS & Windows).
# Usage: Rscript packaging/install-r-deps.R [target_lib_dir]

args <- commandArgs(trailingOnly = TRUE)
target_lib <- if (length(args) >= 1L) args[1] else file.path("app", ".local", "R-library")
dir.create(target_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(normalizePath(target_lib), .libPaths()))

dcf <- read.dcf(file.path("app", "DESCRIPTION"))
pkgs <- trimws(strsplit(dcf[1, "Imports"], ",", fixed = TRUE)[[1]])
pkgs <- pkgs[nzchar(pkgs)]

installed <- rownames(installed.packages(lib.loc = target_lib))
missing <- setdiff(pkgs, installed)

if (length(missing)) {
  message("Installing missing packages into ", target_lib, ": ", paste(missing, collapse = ", "))
  install.packages(missing, lib = target_lib, repos = "https://cloud.r-project.org")
} else {
  message("All required packages are already installed in ", target_lib)
}

ok <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
if (!all(ok)) {
  stop("Failed to load packages: ", paste(pkgs[!ok], collapse = ", "), call. = FALSE)
}
message("All ", length(pkgs), " WijaiKrub R packages verified.")
