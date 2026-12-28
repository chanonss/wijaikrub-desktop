# One release number in DESCRIPTION plus a reproducible, automatic source build ID.
# Uses only app files, never uploaded datasets, paths, timestamps, or credentials.
app_version <- function(root = ".") {
  metadata <- read.dcf(file.path(root, "DESCRIPTION"))
  release <- unname(metadata[1, "Version"])
  files <- c("DESCRIPTION", "Dockerfile", "start-render.R", "start-container.sh", "app.R",
    paste0("R/", list.files(file.path(root, "R"), pattern = "\\.R$", recursive = TRUE)),
    paste0("www/", list.files(file.path(root, "www"), recursive = TRUE)))
  paths <- file.path(root, files)
  files <- sort(unique(files[file.exists(paths) & !dir.exists(paths)]))
  hashes <- unname(tools::md5sum(file.path(root, files)))
  if (anyNA(hashes)) stop("Cannot read application files for build identification.")
  manifest <- tempfile("wijaikrub-build-")
  on.exit(unlink(manifest), add = TRUE)
  writeLines(paste(files, hashes, sep = ":"), manifest, useBytes = TRUE)
  build <- substr(unname(tools::md5sum(manifest)), 1, 12)
  paste0(release, "+", build)
}
