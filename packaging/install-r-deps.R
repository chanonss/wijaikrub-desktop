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
  # Prebuilt packages only: compiling everything from source fails. A mirror can be unreachable from
  # the build machine, so use the first one whose package index loads.
  options(timeout = 300)
  mirrors <- c("https://cloud.r-project.org", "https://cran.r-project.org", "https://cran.rstudio.com")
  has_index <- function(repo) {
    index <- tryCatch(suppressWarnings(available.packages(contrib.url(repo, "binary"), ignore_repo_cache = TRUE)),
      error = function(e) NULL)
    ok <- !is.null(index) && all(missing %in% rownames(index))
    message(repo, if (ok) ": package index loaded" else ": package index not available")
    ok
  }
  repo <- Find(has_index, mirrors)
  if (is.null(repo)) stop("No CRAN mirror with prebuilt packages could be reached", call. = FALSE)
  install.packages(missing, lib = target_lib, repos = repo, type = "binary")
} else {
  message("All required packages are already installed in ", target_lib)
}

ok <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
if (!all(ok)) {
  stop("Failed to load packages: ", paste(pkgs[!ok], collapse = ", "), call. = FALSE)
}
message("All ", length(pkgs), " WijaiKrub R packages verified.")
