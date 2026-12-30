# Entry point. Keep this file plain ASCII: Shiny reads it through the computer's own encoding, which
# damages other characters on older Windows. The app itself is in R/main.R (see R/encoding.R).
library(shiny)
source(file.path("R", "encoding.R"), local = TRUE)
source_utf8(file.path("R", "main.R"))
