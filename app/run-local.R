.local_lib <- file.path(getwd(), ".local", "R-library")
if (dir.exists(.local_lib)) .libPaths(c(.local_lib, .libPaths()))
shiny::runApp(".", host = "127.0.0.1", port = 3838, launch.browser = FALSE)
