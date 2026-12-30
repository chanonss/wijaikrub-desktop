# Every package the app needs, directly or through another package. The installers contain all of them.
about_dependency_closure <- function(roots = c("shiny", "DT", "readxl", "readODS", "epiDisplay", "agricolae",
                                               "officer", "flextable", "ggplot2", "ragg", "zip", "jsonlite")) {
  found <- character()
  queue <- roots
  while (length(queue)) {
    pkg <- queue[1]
    queue <- queue[-1]
    if (pkg %in% found) next
    d <- suppressWarnings(utils::packageDescription(pkg))
    if (!is.list(d) || identical(d[["Priority"]], "base") || identical(d[["Priority"]], "recommended")) next
    found <- c(found, pkg)
    needs <- unlist(strsplit(as.character(unlist(d[intersect(c("Depends", "Imports", "LinkingTo"), names(d))])), ","))
    needs <- trimws(sub("[(].*", "", needs))
    queue <- c(queue, setdiff(needs[nzchar(needs)], c("R", found)))
  }
  found
}
