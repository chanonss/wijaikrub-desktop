# The app: user interface and server. Loaded by app.R as UTF-8, like every file it loads itself.
source_utf8(file.path("R", "analysis.R"))
source_utf8(file.path("R", "effect_size.R"))
source_utf8(file.path("R", "penalty.R"))
source_utf8(file.path("R", "jar_tests.R"))
source_utf8(file.path("R", "twoway.R"))
source_utf8(file.path("R", "factorial.R"))
source_utf8(file.path("R", "correlation.R"))
source_utf8(file.path("R", "reliability.R"))
source_utf8(file.path("R", "pca.R"))
source_utf8(file.path("R", "crosstab.R"))
source_utf8(file.path("R", "nonparametric.R"))
source_utf8(file.path("R", "independent.R"))
source_utf8(file.path("R", "regression.R"))
source_utf8(file.path("R", "assumptions.R"))
source_utf8(file.path("R", "plots.R"))
source_utf8(file.path("R", "feed.R"))
source_utf8(file.path("R", "project.R"))
source_utf8(file.path("R", "report_pdf.R"))
source_utf8(file.path("R", "dependencies.R"))
source_utf8(file.path("R", "about.R"))
source_utf8(file.path("R", "workspace.R"))
source_utf8(file.path("R", "reproducibility.R"))
source_utf8(file.path("R", "variables.R"))
source_utf8(file.path("R", "examples.R"))

runtime_packages <- c("DT", "readxl", "readODS", "epiDisplay", "agricolae", "officer", "flextable")
missing_runtime_packages <- runtime_packages[
  !vapply(runtime_packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
]

READ_NA_STRINGS <- c("", "NA", "N/A", "null", "NULL")

# Markers users commonly type for "no data". They are interpreted as missing
# only inside columns that are otherwise numeric, so categorical answers such
# as "ไม่มี" keep their text.
NUMERIC_NA_MARKERS <- c("-", "--", ".", "na", "n/a", "n.a.", "null", "ไม่มี", "ไม่ระบุ", "ไม่มีข้อมูล")

THOUSANDS_PATTERN <- "^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$"

format_row_list <- function(rows, values, limit = 5) {
  shown <- seq_len(min(length(rows), limit))
  listed <- paste0("แถวที่ ", rows[shown], ": '", values[shown], "'", collapse = ", ")
  if (length(rows) > limit) {
    listed <- paste0(listed, " และอีก ", length(rows) - limit, " ตำแหน่ง")
  }
  listed
}

clean_imported_columns <- function(data) {
  warnings <- character()
  for (column_name in names(data)) {
    values <- data[[column_name]]
    if (all(is.na(values))) {
      warnings <- c(warnings, paste0(
        "คอลัมน์ '", column_name, "' ว่างทั้งคอลัมน์ (ไม่มีข้อมูลเลย)"
      ))
      next
    }
    if (!is.character(values)) next

    text <- trimws(values)
    text[!is.na(text) & !nzchar(text)] <- NA
    data[[column_name]] <- text

    marker_index <- !is.na(text) & tolower(text) %in% NUMERIC_NA_MARKERS
    parse_input <- text
    comma_index <- !is.na(parse_input) & grepl(THOUSANDS_PATTERN, parse_input)
    parse_input[comma_index] <- gsub(",", "", parse_input[comma_index], fixed = TRUE)
    parsed <- suppressWarnings(as.numeric(parse_input))
    numeric_index <- !is.na(parsed) & !marker_index
    typo_index <- !is.na(text) & !marker_index & is.na(parsed)
    numeric_count <- sum(numeric_index)
    typo_count <- sum(typo_index)
    if (!numeric_count) {
      if (any(marker_index) && !typo_count) {
        warnings <- c(warnings, paste0(
          "คอลัมน์ '", column_name, "' มีเฉพาะเครื่องหมายหรือคำที่มักใช้แทนค่าว่าง (เช่น '",
          text[which(marker_index)[1]],
          "') จึงไม่มีข้อมูลใช้วิเคราะห์ หากตั้งใจให้เป็นค่าสูญหาย กรุณาเว้นช่องว่างไว้แทน"
        ))
        next
      }
      symbol_free <- suppressWarnings(as.numeric(gsub("[%$฿€£, ]", "", text[typo_index])))
      symbol_count <- sum(!is.na(symbol_free))
      if (symbol_count && symbol_count >= sum(!is.na(text)) / 2) {
        warnings <- c(warnings, paste0(
          "คอลัมน์ '", column_name, "' เป็นตัวเลขปนสัญลักษณ์ (เช่น '",
          text[typo_index][!is.na(symbol_free)][1],
          "') จึงไม่ถูกจัดเป็นคอลัมน์ตัวเลข ",
          "หากต้องการนำไปวิเคราะห์เชิงตัวเลข กรุณาลบสัญลักษณ์ออกจากไฟล์แล้วอัปโหลดใหม่"
        ))
      }
      next
    }
    typo_share <- typo_count / (numeric_count + typo_count)
    if (typo_share > 0.2) {
      warnings <- c(warnings, paste0(
        "คอลัมน์ '", column_name, "' มีตัวเลข ", numeric_count,
        " ตำแหน่งปนกับข้อความ ", typo_count,
        " ตำแหน่ง จึงไม่ถูกจัดเป็นคอลัมน์ตัวเลข — ข้อความที่พบ: ",
        format_row_list(which(typo_index), text[typo_index]),
        " หากเป็นการพิมพ์ผิด กรุณาแก้ไขไฟล์แล้วอัปโหลดใหม่"
      ))
      next
    }

    converted <- parsed
    converted[marker_index] <- NA
    data[[column_name]] <- converted
    if (any(marker_index)) {
      warnings <- c(warnings, paste0(
        "คอลัมน์ '", column_name, "': ตีความเครื่องหมายแทนค่าว่างเป็นค่าสูญหาย ",
        sum(marker_index), " ตำแหน่ง — ",
        format_row_list(which(marker_index), text[marker_index])
      ))
    }
    if (any(comma_index)) {
      warnings <- c(warnings, paste0(
        "คอลัมน์ '", column_name, "': ตัดเครื่องหมายจุลภาคคั่นหลักพันออกจากตัวเลข ",
        sum(comma_index), " ตำแหน่ง (เช่น '", text[which(comma_index)[1]], "')"
      ))
    }
    if (any(typo_index)) {
      typo_message <- paste0(
        "คอลัมน์ '", column_name, "': พบค่าที่ไม่ใช่ตัวเลข ", typo_count,
        " ตำแหน่ง และแปลงเป็นค่าสูญหายแล้ว — ",
        format_row_list(which(typo_index), text[typo_index])
      )
      if (any(grepl("^[0-9]+,[0-9]+$", text[typo_index]))) {
        typo_message <- paste0(
          typo_message,
          " (หากใช้จุลภาคเป็นจุดทศนิยม กรุณาเปลี่ยนเป็นจุด เช่น '4,5' ให้พิมพ์เป็น 4.5)"
        )
      }
      warnings <- c(warnings, typo_message)
    }
  }

  # Inf/-Inf can arrive directly from read.csv ("Inf" cells) or from the
  # conversion above; no analysis here can use them, so they become missing.
  for (column_name in names(data)) {
    values <- data[[column_name]]
    if (!is.numeric(values)) next
    non_finite <- !is.na(values) & !is.finite(values)
    if (!any(non_finite)) next
    warnings <- c(warnings, paste0(
      "คอลัมน์ '", column_name, "': พบค่าอนันต์ ", sum(non_finite),
      " ตำแหน่ง และแปลงเป็นค่าสูญหายแล้ว — ",
      format_row_list(which(non_finite), values[non_finite])
    ))
    values[non_finite] <- NA
    data[[column_name]] <- values
  }
  list(data = data, warnings = warnings)
}

read_uploaded_data <- function(file_info) {
  extension <- tolower(tools::file_ext(file_info$name))
  if (!extension %in% c("csv", "xls", "xlsx", "ods")) {
    stop("รองรับเฉพาะไฟล์ CSV, XLS, XLSX และ ODS", call. = FALSE)
  }
  data <- tryCatch(
    switch(
      extension,
      csv = read_csv_utf8(
        file_info$datapath,
        check.names = FALSE,
        stringsAsFactors = FALSE,
        encoding = detect_csv_encoding(file_info$datapath),
        na.strings = READ_NA_STRINGS
      ),
      xls = readxl::read_excel(file_info$datapath, na = READ_NA_STRINGS),
      xlsx = readxl::read_excel(file_info$datapath, na = READ_NA_STRINGS),
      ods = readODS::read_ods(file_info$datapath, na = READ_NA_STRINGS)
    ),
    error = function(error) {
      if (grepl("no lines available", conditionMessage(error), fixed = TRUE)) {
        stop("ไฟล์ว่างเปล่า ไม่มีข้อมูลให้อ่าน กรุณาตรวจสอบไฟล์", call. = FALSE)
      }
      stop(
        "ไม่สามารถอ่านไฟล์ได้ ไฟล์อาจเสียหายหรือไม่ใช่ไฟล์ ",
        toupper(extension), " ที่ถูกต้อง",
        call. = FALSE
      )
    }
  )
  data <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)

  warnings <- character()
  column_names <- trimws(names(data))
  blank_names <- is.na(column_names) | !nzchar(column_names) | grepl("^\\.\\.\\.[0-9]+$", column_names)
  if (any(blank_names)) {
    column_names[blank_names] <- paste0("คอลัมน์ที่ ", which(blank_names))
    warnings <- c(warnings, paste0(
      "พบคอลัมน์ไม่มีชื่อหัวตาราง ", sum(blank_names), " คอลัมน์ จึงตั้งชื่อให้เป็น ",
      paste0("'", column_names[blank_names], "'", collapse = ", ")
    ))
  }
  unique_names <- make.unique(column_names, sep = "_")
  renamed <- unique_names != column_names
  if (any(renamed)) {
    warnings <- c(warnings, paste0(
      "พบชื่อคอลัมน์ซ้ำกัน จึงเปลี่ยนชื่อเป็น: ",
      paste0("'", column_names[renamed], "' → '", unique_names[renamed], "'", collapse = ", ")
    ))
  }
  names(data) <- unique_names

  if (!ncol(data)) stop("ไฟล์ไม่มีคอลัมน์ข้อมูล", call. = FALSE)
  if (!nrow(data)) {
    stop("ไฟล์ไม่มีแถวข้อมูล (อาจมีเฉพาะหัวตาราง) กรุณาตรวจสอบไฟล์", call. = FALSE)
  }

  cleaned <- clean_imported_columns(data)
  data <- cleaned$data
  attr(data, "import_warnings") <- c(warnings, cleaned$warnings)
  data
}

method_svg_icon <- function(icon_name) {
  shapes <- switch(
    icon_name,
    frequency = tagList(
      tags$path(d = "M4 20V13h4v7M10 20V8h4v12M16 20V4h4v16"),
      tags$path(d = "M3 20h18")
    ),
    one_sample = tagList(
      tags$circle(cx = "12", cy = "12", r = "8"),
      tags$circle(cx = "12", cy = "12", r = "3"),
      tags$path(d = "M12 2v3M12 19v3M2 12h3M19 12h3")
    ),
    independent = tagList(
      tags$circle(cx = "7", cy = "8", r = "3"),
      tags$circle(cx = "17", cy = "8", r = "3"),
      tags$path(d = "M2.5 20c.4-4 2-6 4.5-6s4.1 2 4.5 6M12.5 20c.4-4 2-6 4.5-6s4.1 2 4.5 6")
    ),
    paired = tagList(
      tags$circle(cx = "6", cy = "12", r = "3.5"),
      tags$circle(cx = "18", cy = "12", r = "3.5"),
      tags$path(d = "M9.5 10h5l-2-2M14.5 14h-5l2 2")
    ),
    anova = tagList(
      tags$path(d = "M3 20h18"),
      tags$rect(x = "4", y = "11", width = "4", height = "9", rx = "1"),
      tags$rect(x = "10", y = "6", width = "4", height = "14", rx = "1"),
      tags$rect(x = "16", y = "9", width = "4", height = "11", rx = "1"),
      tags$path(d = "M4 7h4M10 3h4M16 5h4")
    ),
    rcbd = tagList(
      lapply(c(3, 10, 17), function(x) {
        lapply(c(3, 10, 17), function(y) {
          tags$rect(x = x, y = y, width = "4", height = "4", rx = ".7")
        })
      })
    ),
    twoway = tagList(
      tags$path(d = "M3 20h18M3 4v16"),
      tags$path(d = "M5 16l5-7 5 3 5-7"),
      tags$path(d = "M5 10l5 5 5-2 5 5", `stroke-dasharray` = "2 2"),
      tags$circle(cx = "10", cy = "9", r = "1.2"), tags$circle(cx = "15", cy = "12", r = "1.2")
    ),
    penalty = tagList(
      tags$path(d = "M3 20h18M3 4v16"),
      tags$circle(cx = "8", cy = "9", r = "1.6"),
      tags$circle(cx = "15", cy = "14", r = "1.6"),
      tags$circle(cx = "18", cy = "6", r = "1.6"),
      tags$path(d = "M12 4v16M3 11h18", `stroke-dasharray` = "2 2")
    ),
    descriptive = tagList(
      tags$path(d = "M3 20h18M4 20v-7h3v7M9 20V9h3v11M14 20V5h3v15"),
      tags$circle(cx = "18", cy = "8", r = "3"),
      tags$path(d = "m20.2 10.2 2 2")
    )
  )

  tags$svg(
    class = "method-svg",
    viewBox = "0 0 24 24",
    fill = "none",
    stroke = "currentColor",
    `stroke-width` = "1.8",
    `stroke-linecap` = "round",
    `stroke-linejoin` = "round",
    `aria-hidden` = "true",
    focusable = "false",
    shapes
  )
}

method_button <- function(id, title, subtitle, icon_text, icon_name) {
  actionButton(
    id,
    label = tagList(
      span(class = "method-icon", icon_text),
      span(class = "method-copy", strong(title), tags$small(subtitle)),
      span(class = "method-glyph", method_svg_icon(icon_name))
    ),
    class = "method-card"
  )
}

external_logo_link <- function(href, label, image) {
  tags$a(
    href = href,
    target = "_blank",
    rel = "noopener noreferrer",
    class = "logo-link",
    `aria-label` = label,
    image
  )
}

# Change asset URLs when their contents change, so local previews cannot reuse
# an older cached stylesheet or script after an app restart.
asset_url <- function(name) {
  paste0(name, "?v=", unname(tools::md5sum(file.path("www", name))))
}

www_asset <- asset_url

ui <- fluidPage(
  tags$head(
    tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title("WijaiKrub — วิจัยครับ | วิเคราะห์สถิติสำหรับงานวิจัย"),
    tags$link(rel = "stylesheet", type = "text/css", href = asset_url("styles.css")),
    tags$script(src = asset_url("raw-results.js"), defer = NA),
    tags$script(src = asset_url("device-access.js"), defer = NA),
    tags$script(src = asset_url("connection.js"), defer = NA),
    tags$link(rel = "stylesheet", type = "text/css", href = asset_url("workspace.css")),
    tags$link(rel = "stylesheet", type = "text/css", href = asset_url("krub-glass.css")),
    tags$link(rel = "stylesheet", type = "text/css", href = asset_url("krub-solid.css")),
    tags$script(src = asset_url("workspace.js"), defer = NA),
    tags$script(src = asset_url("variable-picker.js"), defer = NA)
  ),
  div(class = "device-warning", role = "alert",
    div(class = "device-warning-card", h1("กรุณาใช้แท็บเล็ตหรือคอมพิวเตอร์"),
      p("WijaiKrub ไม่รองรับการใช้งานบนหน้าต่างขนาดเล็ก"),
      p("เปิดแอปบนแท็บเล็ตหรือคอมพิวเตอร์ที่มีหน้าต่างกว้างอย่างน้อย 768 พิกเซล"))),
  uiOutput("app_shell")
)

# Load selectize and its accessibility plugin before dynamic inputs
# are inserted. This also avoids an input-binding failure during method changes.
ui <- htmltools::attachDependencies(ui,
  htmltools::renderTags(selectInput("dependency-only", NULL, character()))$dependencies,
  append = TRUE)

analysis_server <- function(input, output, session, authorized = function() TRUE) {
  current_page <- reactiveVal("analysis")
  selected_method <- reactiveVal("")
  about_open <- reactiveVal(FALSE)
  output$about_visible <- reactive({
    req(authorized()); about_open() })
  outputOptions(output, "about_visible", suspendWhenHidden = FALSE)
  output$about_content <- renderUI({
    req(authorized()); about_page_ui() })
  observeEvent(input$show_about_home, {
    req(authorized()); about_open(TRUE) })
  observeEvent(input$show_about_analysis, {
    req(authorized()); about_open(TRUE) })
  observeEvent(input$close_about, {
    req(authorized()); about_open(FALSE) })
  observeEvent(input$close_about_top, {
    req(authorized()); about_open(FALSE) })
  upload_generation <- reactiveVal(0L)
  upload_input_id <- reactive({
    req(authorized())
    if (upload_generation() == 0L) "data_file" else paste0("data_file_", upload_generation())
  })
  # A project file can supply the data instead of the upload control (see "open project").
  project_data <- reactiveVal(NULL)
  current_file <- reactive({
    req(authorized())
    override <- project_data()
    if (!is.null(override)) return(override)
    input[[upload_input_id()]]
  })
  # Choosing a new file in the upload control replaces whatever a project supplied.
  observeEvent(input[[upload_input_id()]], project_data(NULL), ignoreInit = TRUE)

  # Jamovi-style Continuous Report Feed: completed analyses & plots stay pinned in order.
  report_feed <- reactiveVal(list())
  feed_next_id <- reactiveVal(1L)
  method_instance <- reactiveVal(0L)

  pin_current_result <- function() {
    res <- isolate(analysis_result())
    if (is.null(res)) return(invisible(FALSE))
    feed <- isolate(report_feed())
    nid <- isolate(feed_next_id())
    feed_next_id(nid + 1L)
    feed[[length(feed) + 1L]] <- feed_make_item(nid, res)
    report_feed(feed)
    invisible(TRUE)
  }

  choose_method <- function(method, pin_existing = TRUE) {
    removeNotification("analysis-reset")
    if (isTRUE(pin_existing)) pin_current_result()
    analysis_result(NULL)
    analysis_error(NULL)
    analysis_pending(NULL)
    updateTextInput(session, "caption", value = "")
    method_instance(isolate(method_instance()) + 1L)
    selected_method(method)
    current_page("analysis")
  }

  # Fill the controls that choose_method() is about to draw. Naming the instance keeps the browser from
  # filling the old controls, which often have the same ids and are replaced a moment later.
  restore_settings <- function(inputs) {
    session$sendCustomMessage("project-restore", list(inputs = inputs, instance = isolate(method_instance())))
  }

  observeEvent(input$choose_frequency, {
    req(authorized()); choose_method("frequency") })
  observeEvent(input$choose_one_sample, {
    req(authorized()); choose_method("one_sample") })
  observeEvent(input$choose_independent, {
    req(authorized()); choose_method("independent") })
  observeEvent(input$choose_paired, {
    req(authorized()); choose_method("paired") })
  observeEvent(input$choose_anova, {
    req(authorized()); choose_method("anova") })
  observeEvent(input$choose_rcbd, {
    req(authorized()); choose_method("rcbd") })
  observeEvent(input$choose_descriptive, {
    req(authorized()); choose_method("descriptive") })
  observeEvent(input$choose_penalty, {
    req(authorized()); choose_method("penalty") })
  observeEvent(input$choose_twoway, {
    req(authorized()); choose_method("twoway") })
  observeEvent(input$choose_factorial, {
    req(authorized()); choose_method("factorial") })
  observeEvent(input$choose_correlation, {
    req(authorized()); choose_method("correlation") })
  observeEvent(input$choose_reliability, {
    req(authorized()); choose_method("reliability") })
  observeEvent(input$choose_pca, {
    req(authorized()); choose_method("pca") })
  observeEvent(input$choose_crosstab, {
    req(authorized()); choose_method("crosstab") })
  observeEvent(input$choose_mann_whitney, {
    req(authorized()); choose_method("mann_whitney") })
  observeEvent(input$choose_wilcoxon, {
    req(authorized()); choose_method("wilcoxon") })
  observeEvent(input$choose_kruskal, {
    req(authorized()); choose_method("kruskal") })
  observeEvent(input$choose_friedman, {
    req(authorized()); choose_method("friedman") })
  observeEvent(input$choose_regression, {
    req(authorized()); choose_method("regression") })
  observeEvent(input$choose_plot_bar, {
    req(authorized()); choose_method("plot_bar") })
  observeEvent(input$choose_plot_box, {
    req(authorized()); choose_method("plot_box") })
  observeEvent(input$choose_plot_hist, {
    req(authorized()); choose_method("plot_hist") })
  observeEvent(input$choose_plot_scatter, {
    req(authorized()); choose_method("plot_scatter") })
  observeEvent(input$choose_plot_line, {
    req(authorized()); choose_method("plot_line") })
  observeEvent(input$back_home, {
    req(authorized())
    removeNotification("analysis-reset")
    current_page("analysis")
  })

  observeEvent(input$method, {
    req(authorized())
    req(input$method)
    selected_method(input$method)
  }, ignoreInit = TRUE)

  output$page <- renderUI({
    req(authorized())
    workspace_ui()
  })
  output$upload_controls <- renderUI({
    req(authorized())
    fileInput(upload_input_id(), "ชุดข้อมูล", accept = c(".csv", ".xls", ".xlsx", ".ods"),
      buttonLabel = "เลือกไฟล์", placeholder = "CSV / Excel / ODS")
  })
  output$selected_method_title <- renderUI({
    req(authorized())
    if (nzchar(selected_method())) tagList(span("วิธีวิเคราะห์"), strong(METHOD_LABELS[[selected_method()]]))
  })
  observe({
    req(authorized())
    session$sendCustomMessage("workspace-method", selected_method())
  })
  observeEvent(input$workspace_ready, {
    req(authorized())
    session$sendCustomMessage("workspace-method", selected_method())
  })

  data_prep <- reactiveVal(empty_data_prep())
  prep_undo_stack <- reactiveVal(list())
  push_prep <- function(next_prep) {
    stack <- prep_undo_stack()
    stack[[length(stack) + 1L]] <- data_prep()
    if (length(stack) > 30L) stack <- stack[-1L]
    prep_undo_stack(stack)
    data_prep(next_prep)
  }

  # Reset data-prep state and report feed whenever a new file is loaded.
  observeEvent(current_file(), {
    req(authorized())
    data_prep(current_file()$project_prep %||% empty_data_prep())
    prep_undo_stack(list())
    report_feed(list())
    readable <- tryCatch({ read_uploaded_data(current_file()); TRUE }, error = function(error) FALSE)
    if (readable) session$sendCustomMessage("workspace-uploaded", list(time = as.numeric(Sys.time())))
  }, ignoreInit = TRUE)

  raw_uploaded_data <- reactive({
    req(authorized())
    req(current_file())
    file_info <- current_file()
    if (!is.null(file_info$project_classes)) project_read_data(file_info$datapath, file_info$project_classes)
    else read_uploaded_data(file_info)
  })

  prepared_bundle <- reactive({
    req(authorized())
    apply_data_prep(raw_uploaded_data(), data_prep())
  })

  uploaded_data <- reactive({
    prepared_bundle()$data
  })

  # ---- Variables & Data Tab UI and Interactive Modals (jamovi-inspired) ----
  output$variables_panel <- renderUI({
    req(authorized())
    if (is.null(current_file())) {
      return(div(class = "setup-empty", "นำเข้าข้อมูลก่อนเพื่อดูและตั้งค่าตัวแปร"))
    }
    bundle <- tryCatch(prepared_bundle(), error = function(e) NULL)
    if (is.null(bundle)) return(NULL)
    df <- bundle$full_data
    meta <- bundle$meta
    n_total <- nrow(df)
    n_kept <- sum(bundle$row_mask)

    rows <- lapply(names(df), function(nm) {
      m <- meta[[nm]]
      vec <- df[[nm]]
      badge_cls <- switch(m$origin,
        computed = "krub-m-badge m-fx",
        transformed = "krub-m-badge m-fx",
        switch(m$measure,
          nominal = "krub-m-badge m-nom",
          ordinal = "krub-m-badge m-ord",
          continuous = "krub-m-badge m-con",
          "krub-m-badge m-nom"))
      badge_txt <- switch(m$origin,
        computed = "fx คำนวณ",
        transformed = "⇄ แปลงค่า",
        measure_type_label(m$measure))
      detail <- if (nzchar(m$description %||% "")) {
        m$description
      } else if (is.numeric(vec)) {
        rng <- range(vec, na.rm = TRUE)
        if (all(is.finite(rng))) paste0("ช่วง ", format_stat(rng[1], "other"), " – ", format_stat(rng[2], "other")) else "ตัวเลข"
      } else {
        lv <- unique(as.character(vec[!is.na(vec)]))
        paste0(length(lv), " ระดับ")
      }
      if (nzchar(m$missing %||% "")) detail <- paste0(detail, " · ค่าสูญหาย: ", m$missing)
      tags$tr(
        tags$td(strong(nm)),
        tags$td(span(class = badge_cls, badge_txt)),
        tags$td(class = "krub-var-detail", detail),
        tags$td(class = "krub-var-act",
          tags$button(type = "button", class = "btn btn-quiet krub-mini-btn",
            onclick = sprintf("Shiny.setInputValue('edit_var_clicked', %s, {priority:'event'})",
              jsonlite::toJSON(nm, auto_unbox = TRUE)),
            "ตั้งค่า"))
      )
    })

    tagList(
      div(class = "krub-var-toolbar",
        span(strong(length(names(df))), " ตัวแปร · ",
          if (bundle$active_filters > 0L)
            span(class = "krub-filter-chip", paste0("กรองแล้ว ", n_kept, " / ", n_total, " แถว"))
          else
            span(paste0(n_total, " แถว"))),
        div(class = "krub-var-actions",
          actionButton("var_panel_compute", "+ คำนวณ", class = "btn-quiet krub-mini-btn"),
          actionButton("var_panel_transform", "⇄ แปลงค่า", class = "btn-quiet krub-mini-btn"),
          actionButton("var_panel_filter", "กรองแถว", class = "btn-quiet krub-mini-btn"))
      ),
      if (length(bundle$filter_errors))
        div(class = "file-warning", strong("ข้อผิดพลาดในตัวกรอง"), p(paste(bundle$filter_errors, collapse = "; "))),
      div(class = "krub-var-table-wrap",
        tags$table(class = "krub-var-table",
          tags$thead(tags$tr(tags$th("ตัวแปร"), tags$th("ชนิด"), tags$th("รายละเอียด"), tags$th(""))),
          tags$tbody(rows)))
    )
  })

  # A pop-up over the open form when a name is taken. What was typed stays in the form.
  name_available <- function(field, name, except = NULL) {
    bundle <- prepared_bundle()
    problem <- variable_name_problem(name, data_prep(), bundle, except)
    if (!nzchar(problem)) return(TRUE)
    suggestion <- free_variable_name(name, reserved_variable_names(data_prep(), bundle))
    removeUI("#name-alert", immediate = TRUE)
    insertUI("#shiny-modal", "beforeEnd", immediate = TRUE, ui = div(id = "name-alert", class = "krub-name-alert", role = "alertdialog",
      `aria-modal` = "true", `aria-labelledby` = "name-alert-title", `aria-describedby` = "name-alert-text", `data-field` = field,
      div(class = "krub-name-alert-box",
        h3(id = "name-alert-title", paste0("ใช้ชื่อ ‘", name, "’ ไม่ได้")),
        p(id = "name-alert-text", problem),
        div(class = "krub-name-alert-actions",
          tags$button(type = "button", class = "btn btn-quiet", `data-name-alert` = suggestion, paste0("ใช้ชื่อ ‘", suggestion, "’ แทน")),
          tags$button(type = "button", class = "btn btn-primary", `data-name-alert` = "", "กลับไปแก้ชื่อ"))),
      tags$script("document.querySelector('#name-alert .btn-primary').focus()")))
    FALSE
  }

  show_var_setup_modal <- function(var_name = NULL) {
    bundle <- tryCatch(prepared_bundle(), error = function(e) NULL)
    req(bundle)
    cols <- names(bundle$full_data)
    if (!length(cols)) return()
    selected <- if (!is.null(var_name) && var_name %in% cols) var_name else cols[1]
    meta <- bundle$meta[[selected]]
    cfg <- variable_settings(data_prep(), bundle, selected)
    vec <- bundle$full_data[[selected]]
    cur_levels <- if (!is.numeric(vec)) paste(unique(as.character(if (is.factor(vec)) levels(vec) else vec[!is.na(vec)])), collapse = "\n") else ""

    showModal(modalDialog(
      title = paste0("ตั้งค่าตัวแปร — ", selected),
      easyClose = TRUE, size = "m",
      selectInput("vs_target", "เลือกตัวแปร", choices = cols, selected = selected, selectize = FALSE),
      div(class = "krub-modal-grid",
        textInput("vs_rename", "เปลี่ยนชื่อตัวแปร", value = selected),
        selectInput("vs_measure", "มาตราการวัด (Measure type)",
          choices = c("นามบัญญัติ (Nominal)" = "nominal", "เรียงลำดับ (Ordinal)" = "ordinal",
            "ต่อเนื่อง (Continuous)" = "continuous", "รหัสผู้ตอบ (ID)" = "id"),
          selected = meta$measure %||% "nominal", selectize = FALSE),
        selectInput("vs_dtype", "ชนิดข้อมูล (Data type)",
          choices = c("อัตโนมัติ (Auto)" = "auto", "ตัวเลข (Numeric)" = "numeric", "ข้อความ / หมวดหมู่ (Text)" = "text"),
          selected = cfg$dtype %||% "auto", selectize = FALSE),
        textInput("vs_missing", "รหัสค่าสูญหาย (คั่นด้วยจุลภาค)", value = cfg$missing %||% "", placeholder = "เช่น 99, 999, ไม่ระบุ")
      ),
      textInput("vs_desc", "คำอธิบายตัวแปร", value = cfg$description %||% "", width = "100%"),
      textAreaInput("vs_labels", "ป้ายชื่อค่า / เปลี่ยนรหัส (บรรทัดละ 1 คู่ เช่น 1 = ชาย)",
        value = cfg$labels %||% "", rows = 3, width = "100%", placeholder = "1 = ชาย\n2 = หญิง"),
      textAreaInput("vs_order", "ลำดับระดับค่า (บรรทัดละ 1 ระดับ สำหรับจัดเรียงในตาราง)",
        value = if (nzchar(cfg$level_order %||% "")) cfg$level_order else cur_levels, rows = 4, width = "100%"),
      footer = tagList(
        actionButton("vs_delete", "ลบตัวแปรนี้", class = "btn-quiet", style = "margin-right:auto; color:#DC2626;"),
        modalButton("ยกเลิก"),
        actionButton("vs_save", "บันทึกการตั้งค่า", class = "btn-primary")
      )
    ))
  }

  observeEvent(input$open_var_setup, { req(authorized(), current_file()); show_var_setup_modal() })
  observeEvent(input$edit_var_clicked, { req(authorized(), current_file()); show_var_setup_modal(input$edit_var_clicked) })
  observeEvent(input$vs_target, {
    req(authorized(), current_file(), input$vs_target)
    bundle <- tryCatch(prepared_bundle(), error = function(e) NULL)
    req(bundle, input$vs_target %in% names(bundle$full_data))
    sel <- input$vs_target
    meta <- bundle$meta[[sel]]
    cfg <- variable_settings(data_prep(), bundle, sel)
    vec <- bundle$full_data[[sel]]
    cur_levels <- if (!is.numeric(vec)) paste(unique(as.character(if (is.factor(vec)) levels(vec) else vec[!is.na(vec)])), collapse = "\n") else ""
    updateTextInput(session, "vs_rename", value = sel)
    updateSelectInput(session, "vs_measure", selected = meta$measure %||% "nominal")
    updateSelectInput(session, "vs_dtype", selected = cfg$dtype %||% "auto")
    updateTextInput(session, "vs_missing", value = cfg$missing %||% "")
    updateTextInput(session, "vs_desc", value = cfg$description %||% "")
    updateTextAreaInput(session, "vs_labels", value = cfg$labels %||% "")
    updateTextAreaInput(session, "vs_order", value = if (nzchar(cfg$level_order %||% "")) cfg$level_order else cur_levels)
  }, ignoreInit = TRUE)

  observeEvent(input$vs_save, {
    req(authorized(), current_file(), input$vs_target)
    bundle <- prepared_bundle()
    sel <- input$vs_target
    new_name <- trimws(input$vs_rename %||% "")
    if (!name_available("vs_rename", new_name, except = sel)) return()
    next_prep <- set_variable(data_prep(), bundle, sel, list(
      rename = new_name,
      measure = input$vs_measure %||% "nominal",
      dtype = input$vs_dtype %||% "auto",
      missing = trimws(input$vs_missing %||% ""),
      description = trimws(input$vs_desc %||% ""),
      labels = input$vs_labels %||% "",
      level_order = input$vs_order %||% ""
    ))
    push_prep(next_prep)
    removeModal()
    showNotification(paste0("บันทึกการตั้งค่าตัวแปร ", if (nzchar(new_name)) new_name else sel, " แล้ว"), type = "message", duration = 3)
  })

  observeEvent(input$vs_delete, {
    req(authorized(), current_file(), input$vs_target)
    push_prep(delete_variable(data_prep(), prepared_bundle(), input$vs_target))
    removeModal()
    showNotification(paste0("ลบตัวแปร ", input$vs_target, " แล้ว (กด 'เลิกทำ' เพื่อกู้คืน)"), type = "message", duration = 4)
  })

  # Compute Variable Modal
  show_compute_modal <- function() {
    bundle <- tryCatch(prepared_bundle(), error = function(e) NULL)
    req(bundle)
    cols <- names(bundle$full_data)
    showModal(modalDialog(
      title = "คำนวณตัวแปรใหม่ (Compute Variable)",
      easyClose = TRUE, size = "m",
      div(class = "krub-modal-grid",
        textInput("vc_name", "ชื่อตัวแปรใหม่", placeholder = "เช่น Q2_รวม"),
        selectInput("vc_preset", "สูตรลัด",
          choices = c("พิมพ์สูตรเอง" = "", "ค่าเฉลี่ย — MEAN(col1, col2)" = "MEAN",
            "ผลรวม — SUM(col1, col2)" = "SUM", "ส่วนเบี่ยงเบน — SD(col1, col2)" = "SD",
            "คะแนนมาตรฐาน — Z(col)" = "Z", "Log10 — LOG10(col)" = "LOG10"),
          selected = "", selectize = FALSE)
      ),
      textInput("vc_formula", "สูตรคำนวณ (Formula)", placeholder = "เช่น MEAN(Q2_1, Q2_2, Q2_3)", width = "100%"),
      textInput("vc_desc", "คำอธิบาย (ไม่บังคับ)", placeholder = "เช่น คะแนนเฉลี่ยความพึงพอใจรวม", width = "100%"),
      p(class = "file-hint", paste0("คอลัมน์ที่ใช้ได้: ", paste(utils::head(cols, 18), collapse = ", "),
        if (length(cols) > 18) " …" else "")),
      footer = tagList(modalButton("ยกเลิก"), actionButton("vc_apply", "สร้างตัวแปร", class = "btn-primary"))
    ))
  }
  observeEvent(input$open_var_compute, { req(authorized(), current_file()); show_compute_modal() })
  observeEvent(input$var_panel_compute, { req(authorized(), current_file()); show_compute_modal() })
  observeEvent(input$vc_preset, {
    if (nzchar(input$vc_preset %||% "")) updateTextInput(session, "vc_formula", value = paste0(input$vc_preset, "()"))
  }, ignoreInit = TRUE)
  observeEvent(input$vc_apply, {
    req(authorized(), current_file())
    nm <- trimws(input$vc_name %||% "")
    fm <- trimws(input$vc_formula %||% "")
    if (!nzchar(nm)) { showNotification("กรุณาตั้งชื่อตัวแปรใหม่", type = "error"); return() }
    if (!name_available("vc_name", nm)) return()
    ok <- tryCatch({ eval_compute_formula(prepared_bundle()$full_data, fm, prepared_bundle()$aliases); TRUE },
      error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 6); FALSE })
    if (!ok) return()
    next_prep <- data_prep()
    next_prep$computed[[length(next_prep$computed) + 1L]] <- list(name = nm, formula = fm, description = trimws(input$vc_desc %||% ""))
    push_prep(next_prep)
    removeModal()
    showNotification(paste0("สร้างตัวแปรคำนวณ ", nm, " เรียบร้อย"), type = "message", duration = 3)
  })

  # Transform / Recode Variable Modal
  show_transform_modal <- function() {
    bundle <- tryCatch(prepared_bundle(), error = function(e) NULL)
    req(bundle)
    cols <- names(bundle$full_data)
    showModal(modalDialog(
      title = "แปลงค่า / จัดกลุ่มตัวแปร (Transform / Recode)",
      easyClose = TRUE, size = "m",
      div(class = "krub-modal-grid",
        selectInput("vt_source", "ตัวแปรต้นทาง", choices = cols, selectize = FALSE),
        textInput("vt_name", "ชื่อตัวแปรใหม่", placeholder = "เช่น Q2_1_กลับด้าน หรือ กลุ่มอายุ")
      ),
      selectInput("vt_mode", "รูปแบบการแปลงค่า",
        choices = c(
          "กลับด้านคะแนน Likert 5 ระดับ (1→5, 2→4, 3→3, 4→2, 5→1)" = "reverse_5",
          "กลับด้านคะแนน 7 ระดับ (1→7, ..., 7→1)" = "reverse_7",
          "กลับด้านคะแนน 4 ระดับ (1→4, 2→3, 3→2, 4→1)" = "reverse_4",
          "แบ่งช่วงตัวเลขเป็นกลุ่ม (Binning)" = "bin",
          "จับคู่เปลี่ยนค่าเอง (Recode: ค่าเดิม = ค่าใหม่)" = "recode"
        ), selected = "reverse_5", selectize = FALSE, width = "100%"),
      conditionalPanel(condition = "input.vt_mode === 'bin'",
        textInput("vt_bin_spec", "จุดแบ่งช่วง (และป้ายชื่อหลัง | ไม่บังคับ)",
          placeholder = "เช่น 20, 30, 40 | ≤20 ปี, 21-30 ปี, 31-40 ปี, >40 ปี", width = "100%")),
      conditionalPanel(condition = "input.vt_mode === 'recode'",
        textAreaInput("vt_recode_spec", "กำหนดการจับคู่ (บรรทัดละ 1 คู่)",
          placeholder = "1 = น้อย\n2 = ปานกลาง\n3 = มาก", rows = 4, width = "100%")),
      footer = tagList(modalButton("ยกเลิก"), actionButton("vt_apply", "สร้างตัวแปรแปลงค่า", class = "btn-primary"))
    ))
  }
  observeEvent(input$open_var_transform, { req(authorized(), current_file()); show_transform_modal() })
  observeEvent(input$var_panel_transform, { req(authorized(), current_file()); show_transform_modal() })
  observeEvent(input$vt_apply, {
    req(authorized(), current_file())
    nm <- trimws(input$vt_name %||% "")
    src <- input$vt_source %||% ""
    md <- input$vt_mode %||% "reverse_5"
    sp <- if (identical(md, "bin")) input$vt_bin_spec %||% "" else if (identical(md, "recode")) input$vt_recode_spec %||% "" else ""
    if (!nzchar(nm)) { showNotification("กรุณาตั้งชื่อตัวแปรใหม่", type = "error"); return() }
    if (!name_available("vt_name", nm)) return()
    ok <- tryCatch({ eval_transform_column(prepared_bundle()$full_data[[src]], md, sp); TRUE },
      error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 6); FALSE })
    if (!ok) return()
    next_prep <- data_prep()
    next_prep$transforms[[length(next_prep$transforms) + 1L]] <- list(name = nm, source = src, mode = md, spec = sp, description = paste0("แปลงจาก ", src))
    push_prep(next_prep)
    removeModal()
    showNotification(paste0("สร้างตัวแปรแปลงค่า ", nm, " เรียบร้อย"), type = "message", duration = 3)
  })

  # Row Filter Modal
  show_filter_modal <- function() {
    bundle <- tryCatch(prepared_bundle(), error = function(e) NULL)
    req(bundle)
    flts <- data_prep()$filters
    existing_ui <- if (!length(flts)) {
      p(class = "file-hint", "ยังไม่มีเงื่อนไขกรองแถว — ใช้ข้อมูลทั้งหมด ", nrow(bundle$full_data), " แถว")
    } else {
      lapply(seq_along(flts), function(i) {
        f <- flts[[i]]
        div(class = "krub-filter-row",
          tags$code(f$expr),
          div(style = "display:flex; gap:6px;",
            tags$button(type = "button", class = "btn btn-quiet krub-mini-btn",
              onclick = sprintf("Shiny.setInputValue('toggle_filter_idx', %d, {priority:'event'})", i),
              if (isTRUE(f$active)) "ปิดชั่วคราว" else "เปิดใช้งาน"),
            tags$button(type = "button", class = "btn btn-quiet krub-mini-btn", style = "color:#DC2626;",
              onclick = sprintf("Shiny.setInputValue('delete_filter_idx', %d, {priority:'event'})", i),
              "ลบ"))
        )
      })
    }
    showModal(modalDialog(
      title = paste0("ตัวกรองแถวข้อมูล (ผ่าน ", sum(bundle$row_mask), " / ", nrow(bundle$full_data), " แถว)"),
      easyClose = TRUE, size = "m",
      existing_ui,
      tags$hr(),
      textInput("vf_expr", "เพิ่มเงื่อนไขกรองใหม่ (นิพจน์ R)", placeholder = "เช่น เพศ == 'หญิง' หรือ อายุ >= 20", width = "100%"),
      p(class = "file-hint", "ตัวอย่าง: เพศ == 'หญิง' · Q2_1 >= 3 · อายุ != '15-20 ปี' · สามารถใช้ & (และ) หรือ | (หรือ)"),
      footer = tagList(modalButton("ปิด"), actionButton("vf_add", "+ เพิ่มตัวกรอง", class = "btn-primary"))
    ))
  }
  observeEvent(input$open_row_filter, { req(authorized(), current_file()); show_filter_modal() })
  observeEvent(input$var_panel_filter, { req(authorized(), current_file()); show_filter_modal() })
  observeEvent(input$vf_add, {
    req(authorized(), current_file())
    expr_txt <- trimws(input$vf_expr %||% "")
    if (!nzchar(expr_txt)) { showNotification("กรุณากรอกเงื่อนไขกรอง", type = "error"); return() }
    df <- prepared_bundle()$full_data
    ok <- tryCatch({
      res <- eval(formula_expression(expr_txt), envir = compute_eval_env(df, prepared_bundle()$aliases))
      if (!is.logical(res) || length(res) != nrow(df)) stop("เงื่อนไขต้องให้ผลลัพธ์เป็น TRUE/FALSE")
      TRUE
    }, error = function(e) { showNotification(paste0("เงื่อนไขไม่ถูกต้อง: ", conditionMessage(e)), type = "error", duration = 6); FALSE })
    if (!ok) return()
    next_prep <- data_prep()
    next_prep$filters[[length(next_prep$filters) + 1L]] <- list(expr = expr_txt, active = TRUE)
    push_prep(next_prep)
    show_filter_modal()
  })
  observeEvent(input$toggle_filter_idx, {
    idx <- as.integer(input$toggle_filter_idx)
    next_prep <- data_prep()
    if (idx >= 1L && idx <= length(next_prep$filters)) {
      next_prep$filters[[idx]]$active <- !isTRUE(next_prep$filters[[idx]]$active)
      push_prep(next_prep)
      show_filter_modal()
    }
  })
  observeEvent(input$delete_filter_idx, {
    idx <- as.integer(input$delete_filter_idx)
    next_prep <- data_prep()
    if (idx >= 1L && idx <= length(next_prep$filters)) {
      next_prep$filters <- next_prep$filters[-idx]
      push_prep(next_prep)
      show_filter_modal()
    }
  })

  # Undo last variable/data prep change
  observeEvent(input$undo_data_prep, {
    req(authorized())
    stack <- prep_undo_stack()
    if (!length(stack)) {
      showNotification("ไม่มีรายการแก้ไขข้อมูลให้เลิกทำ", type = "message", duration = 2)
      return()
    }
    prev <- stack[[length(stack)]]
    prep_undo_stack(stack[-length(stack)])
    data_prep(prev)
    showNotification("เลิกทำการแก้ไขข้อมูลล่าสุดแล้ว", type = "message", duration = 2)
  })

  output$file_status <- renderUI({
    req(authorized())
    if (is.null(current_file())) return(div(class = "file-hint",
      p("เริ่มต้นโดยเลือก ‘นำเข้าข้อมูล’ จากแถบเมนูด้านบน"),
      span("รองรับ CSV, XLS, XLSX และ ODS")))
    tryCatch({
      data <- uploaded_data()
      import_warnings <- attr(data, "import_warnings")
      tagList(
        div(
          class = "file-ok",
          if (example_data_open()) span(class = "example-badge", "ข้อมูลตัวอย่าง"),
          strong(if (example_data_open()) sub("^ข้อมูลตัวอย่าง ", "", current_file()$name) else current_file()$name),
          span(paste(nrow(data), "แถว ·", ncol(data), "คอลัมน์"))
        ),
        if (length(import_warnings)) div(
          class = "file-warning",
          strong("ข้อสังเกตจากการนำเข้าข้อมูล"),
          tags$ul(lapply(import_warnings, tags$li)),
          tags$small("หมายเลขแถวนับเฉพาะแถวข้อมูล ไม่รวมแถวหัวตาราง")
        )
      )
    }, error = function(error) div(class = "file-error", conditionMessage(error)))
  })

  output$method_controls <- renderUI({
    req(authorized())
    method_instance()  # Re-render fresh controls when starting a new instance of the same method
    if (!nzchar(selected_method())) return(div(class = "setup-empty", "เลือกวิธีวิเคราะห์จากเมนู ‘วิเคราะห์’ หรือ ‘แผนภาพ’ ด้านบน"))
    if (is.null(current_file())) return(div(class = "setup-empty", "นำเข้าข้อมูลเพื่อเลือกตัวแปรและตั้งค่าการวิเคราะห์",
      div(class = "setup-example", span("หรือดูวิธีใช้ก่อน"), example_open_button(selected_method(), "ลองกับข้อมูลตัวอย่าง", "btn-quiet"))))
    data <- tryCatch(uploaded_data(), error = function(error) NULL)
    if (is.null(data)) return(NULL)
    columns <- names(data)
    numeric_columns <- columns[vapply(data, is.numeric, logical(1))]
    method <- selected_method()
    bundle <- prepared_bundle()
    if (method %in% names(RANK_METHOD_COLUMNS))
      numeric_columns <- columns[vapply(data, function(x) is.numeric(x) || is.ordered(x), logical(1))]
    # Numbers the user has set to nominal, ordinal or ID: say why they are not offered, and how to change that.
    raw <- raw_uploaded_data()
    set_aside <- setdiff(columns[vapply(columns, function(nm) {
      origin <- bundle$meta[[nm]]$orig_name
      !is.null(origin) && is.numeric(raw[[origin]]) && !is.numeric(data[[nm]])
    }, logical(1))], numeric_columns)

    numeric_hint <- if (length(set_aside)) {
      div(class = if (length(numeric_columns)) "file-hint" else "file-warning",
        paste0("ตัวแปรที่ตั้งชนิดเป็นกลุ่มหรืออันดับจะไม่อยู่ในช่องที่ต้องใช้ตัวเลข: ", paste(set_aside, collapse = ", "),
          " หากต้องการใช้ ให้เปลี่ยนมาตราการวัดเป็น ‘ต่อเนื่อง’ ในแท็บตัวแปร"))
    } else if (!length(numeric_columns) && !identical(method, "frequency")) {
      div(
        class = "file-warning",
        strong("ไม่พบคอลัมน์ตัวเลขในชุดข้อมูลนี้"),
        p(paste0(
          "วิธีวิเคราะห์นี้ต้องใช้ตัวแปรตัวเลข ",
          "โปรดดูข้อสังเกตจากการนำเข้าข้อมูลใต้ช่องอัปโหลด ",
          "แล้วแก้ไขไฟล์ให้คอลัมน์ตัวเลขไม่มีข้อความปน"
        ))
      )
    }

    controls <- switch(method,
      frequency = tagList(
        variable_picker(data, variable_target("frequency_vars", "ตัวแปรที่ต้องการนับ", columns, multiple = TRUE)),
        uiOutput("frequency_numeric_controls")),
      one_sample = tagList(numeric_hint,
        variable_picker(data, variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE)),
        tags$details(class = "krub-opt-box",
          tags$summary("การทดสอบและสมมติฐาน (Tests & Hypothesis)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "ค่าทดสอบ"),
                numericInput("mu", "ค่ามาตรฐาน (μ₀)", value = 0)),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "สมมติฐานทางเลือก"),
                radioButtons("alternative", NULL,
                  c("สองทาง (≠)" = "two.sided", "มากกว่า (>)" = "greater", "น้อยกว่า (<)" = "less")))))),
        assumption_control(),
        cohens_d_control()),
      independent = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("group", "ตัวแปรกลุ่ม (2 กลุ่ม)", columns)),
        independent_control()),
      paired = tagList(numeric_hint,
        variable_picker(data,
          variable_target("paired_first", "ตัวแปรครั้งที่ 1", numeric_columns),
          variable_target("paired_second", "ตัวแปรครั้งที่ 2", numeric_columns)),
        tags$details(class = "krub-opt-box",
          tags$summary("สมมติฐานทางเลือก (Hypothesis)"),
          div(class = "krub-opt-body",
            radioButtons("alternative", NULL,
              c("ครั้งที่ 1 ≠ ครั้งที่ 2" = "two.sided", "ครั้งที่ 1 > ครั้งที่ 2" = "greater", "ครั้งที่ 1 < ครั้งที่ 2" = "less")))),
        assumption_control(),
        cohens_d_control()),
      anova = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("treatment", "ตัวแปรต้น", columns)),
        assumption_control(levene = TRUE),
        posthoc_control()),
      rcbd = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("treatment", "ตัวแปรต้น", columns),
          variable_target("block", "ตัวแปรบล็อก", columns)),
        assumption_control(),
        posthoc_control()),
      twoway = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("twoway_a", "ปัจจัย A", columns),
          variable_target("twoway_b", "ปัจจัย B", columns),
          variable_target("twoway_block", "บล็อก (ไม่บังคับ)", columns)),
        posthoc_control()),
      factorial = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("factorial_factors", paste0("ปัจจัย (2–", FACTORIAL_MAX_FACTORS, " ปัจจัย)"), columns, multiple = TRUE),
          variable_target("factorial_block", "บล็อก (ไม่บังคับ)", columns)),
        tags$details(class = "krub-opt-box",
          tags$summary("ปฏิสัมพันธ์ในแบบจำลอง (Interactions)"),
          div(class = "krub-opt-body", uiOutput("factorial_interaction_controls"))),
        tags$details(class = "krub-opt-box",
          tags$summary("ผลของปัจจัยแยกตามระดับ (Simple effects)"),
          div(class = "krub-opt-body krub-circle-group",
            checkboxInput("factorial_simple", "ทดสอบ simple effect", FALSE),
            conditionalPanel(condition = "input.factorial_simple",
              div(class = "krub-sub-opts-nested",
                checkboxInput("factorial_simple_sig", "เฉพาะปฏิสัมพันธ์ที่มีนัยสำคัญ (p ≤ 0.05)", TRUE))),
            p(class = "file-hint", "ทดสอบผลของปัจจัยหนึ่ง ทีละระดับของปัจจัยอื่นที่มีปฏิสัมพันธ์กัน · ถ้าต้องการตัวอักษร a, b, c ในแต่ละระดับ ให้เลือกวิธีเปรียบเทียบด้านล่างด้วย"))),
        posthoc_control()),
      penalty = tagList(
        p(class = "file-hint", "ระบุคอลัมน์ให้ครบ: ความชอบโดยรวม (ตัวเลข) และคอลัมน์ JAR ที่ใช้สเกล 3 หรือ 5 ระดับ"),
        variable_picker(data,
          variable_target("penalty_panelist", "คอลัมน์ผู้บริโภค (รหัสผู้ตอบ)", columns),
          variable_target("penalty_product", "คอลัมน์ผลิตภัณฑ์", columns),
          variable_target("penalty_overall", "คอลัมน์ความชอบโดยรวม (ตัวเลข)", numeric_columns),
          variable_target("penalty_jar", "คอลัมน์ JAR · หลายตัวได้", numeric_columns, multiple = TRUE)),
        div(class = "krub-subgroup krub-circle-group",
          div(class = "krub-subgroup-title", "สเกล JAR ในไฟล์"),
          radioButtons("penalty_scale", NULL, c("3 ระดับ (1 น้อยไป · 2 พอดี · 3 มากไป)" = "3",
            "5 ระดับ (1–2 น้อยไป · 3 พอดี · 4–5 มากไป)" = "5"), selected = "3")),
        tags$details(class = "krub-opt-box",
          tags$summary("การทดสอบเพิ่มเติม (Additional Tests)"),
          div(class = "krub-opt-body krub-circle-group",
            checkboxInput("penalty_direction", "ควรปรับไปทางไหน: เทียบ “น้อยไป” กับ “มากไป” (Sign test)", FALSE),
            checkboxInput("penalty_between", "ผลิตภัณฑ์ไหนพอดีกว่า: เทียบสัดส่วน “พอดี” (Cochran's Q)", FALSE),
            conditionalPanel(condition = "input.penalty_between",
              div(class = "krub-sub-opts-nested",
                checkboxInput("penalty_pairwise", "เทียบรายคู่เมื่อ Q มีนัยสำคัญ (McNemar, ปรับค่า p แบบ Holm)", TRUE))),
            p(class = "file-hint", "Cochran's Q ใช้เมื่อผู้บริโภคคนเดียวกันชิมทุกผลิตภัณฑ์"))),
        tags$details(class = "krub-opt-box",
          tags$summary("เกณฑ์และแบบจำลอง (Thresholds & Model)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              numericInput("penalty_pct", "เกณฑ์สัดส่วนผู้บริโภค (%)", value = 20, min = 0, max = 100, step = 1),
              numericInput("penalty_drop", "เกณฑ์ Mean drop", value = 1, min = 0, step = 0.1),
              numericInput("penalty_alpha", "ระดับนัยสำคัญ (α)", value = 0.05, min = 0.001, max = 0.5, step = 0.01),
              selectInput("penalty_model", "แบบจำลอง", choices = PENALTY_MODELS, selected = "1", selectize = FALSE, width = "100%")),
            conditionalPanel(condition = "input.penalty_model === '1'",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "คำนวณ Mean drop จาก"),
                radioButtons("penalty_basis", NULL, c("ทุกผลิตภัณฑ์รวมกัน" = "pooled", "แยกแต่ละผลิตภัณฑ์" = "product"),
                  selected = "pooled"))))),
        tags$details(class = "krub-opt-box",
          tags$summary("ป้ายชื่อระดับ JAR (Attribute Labels)"),
          div(class = "krub-opt-body", uiOutput("penalty_label_controls"))),
        tags$details(class = "krub-opt-box",
          tags$summary("ขนาดและความละเอียดแผนภาพ (Plot Size)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              numericInput("penalty_plot_width", "ความกว้าง (นิ้ว)", value = 7, min = 3, max = 14, step = 0.5),
              numericInput("penalty_plot_height", "ความสูง (นิ้ว)", value = 5.2, min = 3, max = 12, step = 0.5),
              numericInput("penalty_plot_dpi", "ความละเอียด (dpi)", value = 200, min = 72, max = 600, step = 50)),
            p(class = "file-hint", "ใช้กับแผนภาพ mean drop ที่แสดง ไฟล์ PNG และรายงาน Word")))),
      descriptive = tagList(numeric_hint,
        radioButtons("descriptive_layout", NULL,
          c("แยกตามคอลัมน์ (Wide)" = "wide", "จัดกลุ่มตามหมวดหมู่ (Long)" = "long"), selected = "wide", inline = TRUE),
        variable_picker(data,
          conditionalPanel(condition = "input.descriptive_layout === 'wide'",
            variable_target("descriptive_variables", "ตัวแปรตัวเลข · หลายตัวได้", numeric_columns, multiple = TRUE)),
          conditionalPanel(condition = "input.descriptive_layout === 'long'",
            variable_target("descriptive_category", "ตัวแปรหมวดหมู่", columns),
            variable_target("descriptive_value", "คอลัมน์ค่าสังเกต", numeric_columns))),
        tags$details(class = "krub-opt-box",
          tags$summary(
            span("สถิติที่ต้องการ (Statistics)"),
            actionButton("descriptive_clear_all", "ล้างทั้งหมด", class = "btn-quiet krub-mini-btn",
              onclick = "event.stopPropagation();")),
          div(class = "krub-opt-body krub-circle-group",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "ขนาดตัวอย่างและความถี่"),
                checkboxGroupInput("desc_stat_sample", NULL,
                  choices = c("จำนวนข้อมูล (n)" = "n", "ความถี่และร้อยละ" = "frequency"),
                  selected = c("n"))),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "แนวโน้มเข้าสู่ส่วนกลาง"),
                checkboxGroupInput("desc_stat_center", NULL,
                  choices = c("ค่าเฉลี่ย (Mean)" = "mean", "มัธยฐาน (Median)" = "median"),
                  selected = c("mean"))),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "การกระจาย (Dispersion)"),
                checkboxGroupInput("desc_stat_disp", NULL,
                  choices = c("ส่วนเบี่ยงเบนมาตรฐาน (S.D.)" = "sd", "พิสัยระหว่างควอไทล์ (IQR)" = "iqr",
                    "ค่าต่ำสุด (Min)" = "min", "ค่าสูงสุด (Max)" = "max"),
                  selected = c("sd", "min", "max"))),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "การแจกแจง (Distribution)"),
                checkboxGroupInput("desc_stat_dist", NULL,
                  choices = c("ความเบ้ (Skewness)" = "skewness", "ความโด่งส่วนเกิน (Kurtosis)" = "kurtosis",
                    "การแจกแจงปกติ (Shapiro-Wilk)" = "shapiro"),
                  selected = character()))))),
        tags$details(class = "krub-opt-box",
          tags$summary("แผนภาพ (Plots)"),
          div(class = "krub-opt-body krub-circle-group",
            checkboxGroupInput("descriptive_visualizations", NULL,
              choices = c("ฮิสโตแกรม (Histogram)" = "histogram", "แผนภาพกล่อง (Boxplot)" = "boxplot", "Q-Q plot" = "qq"),
              selected = c("histogram", "boxplot"), inline = TRUE)))),
      correlation = tagList(numeric_hint,
        variable_picker(data,
          variable_target("corr_variables", "ตัวแปรที่ต้องการวิเคราะห์ (อย่างน้อย 2 ตัวแปร)", numeric_columns, multiple = TRUE)),
        tags$details(class = "krub-opt-box",
          tags$summary("สัมประสิทธิ์และตัวเลือกเพิ่มเติม (Coefficients & Options)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "ค่าสัมประสิทธิ์สหสัมพันธ์"),
                checkboxInput("corr_pearson", "Pearson's r", TRUE),
                checkboxInput("corr_spearman", "Spearman's rho", FALSE),
                checkboxInput("corr_kendall", "Kendall's tau-b", FALSE)),
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "ตัวเลือกเพิ่มเติม"),
                checkboxInput("corr_sig", "แสดงค่า p-value", TRUE),
                checkboxInput("corr_flag", "ทำเครื่องหมายนัยสำคัญ (*, **, ***)", FALSE),
                checkboxInput("corr_n", "แสดงจำนวนข้อมูล (N)", FALSE),
                checkboxInput("corr_ci", "ช่วงความเชื่อมั่น (CI)", FALSE),
                conditionalPanel(condition = "input.corr_ci",
                  div(style = "padding-left: 20px; max-width: 160px;",
                    numericInput("corr_ci_width", "ระดับความเชื่อมั่น (%)", value = 95, min = 50, max = 99.9, step = 1))))))),
        tags$details(class = "krub-opt-box",
          tags$summary("สมมติฐานและแผนภาพ (Hypothesis & Plot)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "สมมติฐาน (Hypothesis)"),
                radioButtons("corr_hypothesis", NULL,
                  c("มีความสัมพันธ์กัน (≠ 0)" = "corr",
                    "ความสัมพันธ์ทางบวก (> 0)" = "pos",
                    "ความสัมพันธ์ทางลบ (< 0)" = "neg"),
                  selected = "corr")),
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "แผนภาพ (Plot)"),
                checkboxInput("corr_plots", "แผนภาพเมทริกซ์สหสัมพันธ์", FALSE),
                conditionalPanel(condition = "input.corr_plots",
                  div(style = "padding-left: 20px;",
                    checkboxInput("corr_plot_dens", "เส้นความหนาแน่นแนวทแยง", FALSE),
                    checkboxInput("corr_plot_stats", "แสดงค่าสถิติบนแผนภาพ", FALSE)))))))),
      reliability = tagList(numeric_hint,
        variable_picker(data,
          variable_target("rel_items", "ข้อคำถามในแบบวัดเดียวกัน (อย่างน้อย 2 ข้อ)", numeric_columns, multiple = TRUE)),
        tags$details(class = "krub-opt-box",
          tags$summary("สถิติที่ต้องการ (Statistics)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "ทั้งฉบับ (Scale)"),
                checkboxInput("rel_alpha", "Cronbach's α", TRUE),
                checkboxInput("rel_omega", "McDonald's ω", FALSE),
                checkboxInput("rel_mean", "ค่าเฉลี่ย (Mean)", FALSE),
                checkboxInput("rel_sd", "ส่วนเบี่ยงเบนมาตรฐาน (S.D.)", FALSE)),
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "รายข้อ (Item)"),
                checkboxInput("rel_item_alpha", "Cronbach's α เมื่อตัดข้อนี้", FALSE),
                checkboxInput("rel_item_omega", "McDonald's ω เมื่อตัดข้อนี้", FALSE),
                checkboxInput("rel_item_mean", "ค่าเฉลี่ย (Mean)", FALSE),
                checkboxInput("rel_item_sd", "ส่วนเบี่ยงเบนมาตรฐาน (S.D.)", FALSE),
                checkboxInput("rel_item_rest", "สหสัมพันธ์กับข้ออื่นรวม (Item-rest)", FALSE))),
            div(class = "krub-subgroup krub-circle-group",
              div(class = "krub-subgroup-title", "แผนภาพ (Plot)"),
              checkboxInput("rel_heatmap", "แผนภาพสหสัมพันธ์ระหว่างข้อ (Correlation heatmap)", FALSE)))),
        tags$details(class = "krub-opt-box",
          tags$summary("ข้อที่ต้องกลับคะแนน (Reverse Scaled Items)"),
          div(class = "krub-opt-body",
            uiOutput("rel_reverse_controls"),
            div(class = "krub-subgrid",
              numericInput("rel_min", "คะแนนต่ำสุดของแบบวัด", value = NA, step = 1),
              numericInput("rel_max", "คะแนนสูงสุดของแบบวัด", value = NA, step = 1)),
            p(class = "file-hint", "เช่น แบบวัด 5 ระดับ ให้ใส่ 1 และ 5 · เว้นว่างเพื่อใช้ค่าต่ำสุดและสูงสุดที่พบในคำตอบ"))),
        tags$details(class = "krub-opt-box",
          tags$summary("บันทึกคะแนน (Save)"),
          div(class = "krub-opt-body",
            div(style = "display:flex; gap:8px; flex-wrap:wrap;",
              actionButton("rel_save_mean", "+ คะแนนเฉลี่ย (Mean score)", class = "btn-quiet krub-mini-btn"),
              actionButton("rel_save_sum", "+ คะแนนรวม (Sum score)", class = "btn-quiet krub-mini-btn")),
            p(class = "file-hint", "เพิ่มคะแนนของผู้ตอบแต่ละคนเป็นตัวแปรใหม่ในชุดข้อมูล (กลับคะแนนให้แล้ว) ผู้ที่ตอบไม่ครบทุกข้อจะเป็นค่าว่าง")))),
      pca = tagList(numeric_hint,
        variable_picker(data,
          variable_target("pca_variables", "ตัวแปรที่ต้องการรวมเป็นองค์ประกอบ (อย่างน้อย 3 ตัว)", numeric_columns, multiple = TRUE)),
        tags$details(class = "krub-opt-box",
          tags$summary("การหมุนแกนและจำนวนองค์ประกอบ (Rotation & Components)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "จำนวนองค์ประกอบ"),
                radioButtons("pca_number", NULL,
                  c("Parallel analysis (แนะนำ)" = "parallel", "Eigenvalue มากกว่าค่าที่กำหนด" = "eigen", "กำหนดจำนวนเอง" = "fixed"),
                  selected = "parallel"),
                conditionalPanel(condition = "input.pca_number === 'eigen'",
                  numericInput("pca_min_eigen", "Eigenvalue มากกว่า", value = 1, min = 0, step = 0.1)),
                conditionalPanel(condition = "input.pca_number === 'fixed'",
                  numericInput("pca_components", "จำนวนองค์ประกอบ", value = 2, min = 1, step = 1))),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "การหมุนแกน"),
                selectInput("pca_rotation", NULL, stats::setNames(names(PCA_ROTATIONS), PCA_ROTATIONS), selected = "varimax", selectize = FALSE),
                p(class = "file-hint", "Varimax และ Quartimax: องค์ประกอบไม่สัมพันธ์กัน · Promax และ Oblimin: สัมพันธ์กันได้"))))),
        tags$details(class = "krub-opt-box",
          tags$summary("ตรวจความเหมาะสมของข้อมูล (Assumption Checks)"),
          div(class = "krub-opt-body krub-circle-group",
            checkboxInput("pca_kmo", "ค่า KMO (ทั้งชุดและรายตัวแปร)", TRUE),
            checkboxInput("pca_bartlett", "Bartlett's test of sphericity", TRUE))),
        tags$details(class = "krub-opt-box",
          tags$summary("ตารางและแผนภาพ (Output)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "น้ำหนักองค์ประกอบ (Loadings)"),
                numericInput("pca_hide", "ซ่อนค่าที่ต่ำกว่า", value = 0.3, min = 0, max = 1, step = 0.05),
                checkboxInput("pca_sort", "เรียงตามขนาด", FALSE)),
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "ผลเพิ่มเติม"),
                checkboxInput("pca_summary", "สรุปองค์ประกอบ (% ความแปรปรวน)", TRUE),
                checkboxInput("pca_correlations", "สหสัมพันธ์ระหว่างองค์ประกอบ", FALSE),
                checkboxInput("pca_eigenvalues", "Eigenvalue เริ่มต้น", FALSE),
                checkboxInput("pca_scree", "Scree plot", FALSE),
                checkboxInput("pca_biplot", "Biplot", FALSE),
                conditionalPanel(condition = "input.pca_biplot",
                  selectInput("pca_biplot_label", "ป้ายชื่อใน biplot (ไม่บังคับ)", c("ไม่แสดง" = "", columns), selected = "", selectize = FALSE)))))),
        tags$details(class = "krub-opt-box",
          tags$summary("บันทึกคะแนน (Save)"),
          div(class = "krub-opt-body",
            div(style = "display:flex; gap:8px; flex-wrap:wrap;",
              actionButton("pca_save_scores", "+ คะแนนองค์ประกอบ (Component scores)", class = "btn-quiet krub-mini-btn")),
            p(class = "file-hint", "เพิ่มคะแนนของแต่ละองค์ประกอบเป็นตัวแปรใหม่ในชุดข้อมูล ใช้วิเคราะห์ต่อได้ เช่น ANOVA แถวที่ข้อมูลไม่ครบจะเป็นค่าว่าง")))),
      crosstab = tagList(
        variable_picker(data,
          variable_target("crosstab_row", "ตัวแปรแถว", columns),
          variable_target("crosstab_column", "ตัวแปรคอลัมน์", columns)),
        option_box("การทดสอบ (Tests)",
          div(class = "krub-subgrid",
            option_group("วิธีทดสอบ",
              checkboxInput("crosstab_chisq", "Pearson χ²", TRUE),
              checkboxInput("crosstab_corrected", "χ² ปรับค่าความต่อเนื่อง (ตาราง 2×2)", FALSE),
              checkboxInput("crosstab_fisher", "Fisher's exact test", TRUE)),
            option_group("ขนาดความสัมพันธ์", checkboxInput("crosstab_association", "Phi และ Cramér's V", TRUE)))),
        option_box("ค่าที่แสดงในตาราง (Cells)",
          div(class = "krub-subgrid",
            option_group("ความถี่",
              checkboxInput("crosstab_observed", "จำนวนที่นับได้", TRUE),
              checkboxInput("crosstab_expected", "จำนวนที่คาดหวัง (Expected)", FALSE)),
            option_group("ร้อยละ",
              checkboxInput("crosstab_percent_row", "ร้อยละตามแถว", TRUE),
              checkboxInput("crosstab_percent_column", "ร้อยละตามคอลัมน์", FALSE),
              checkboxInput("crosstab_percent_total", "ร้อยละของทั้งหมด", FALSE)))),
        option_box("แผนภาพ (Plot)", div(class = "krub-circle-group", checkboxInput("crosstab_bar", "แผนภูมิแท่ง", FALSE)))),
      mann_whitney = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("group", "ตัวแปรกลุ่ม (2 กลุ่ม)", columns)),
        nonparametric_control("Rank-biserial correlation (r)")),
      wilcoxon = tagList(numeric_hint,
        variable_picker(data,
          variable_target("paired_first", "ตัวแปรครั้งที่ 1", numeric_columns),
          variable_target("paired_second", "ตัวแปรครั้งที่ 2", numeric_columns)),
        nonparametric_control("Rank-biserial correlation (r)")),
      kruskal = tagList(numeric_hint,
        variable_picker(data,
          variable_target("outcomes", "ตัวแปรตาม · หลายตัวได้", numeric_columns, multiple = TRUE),
          variable_target("group", "ตัวแปรกลุ่ม (3 กลุ่มขึ้นไป)", columns)),
        nonparametric_control("Epsilon squared (ε²)", "kruskal_posthoc", KRUSKAL_POSTHOC)),
      friedman = tagList(numeric_hint,
        variable_picker(data,
          variable_target("friedman_variables", "ตัวแปรที่วัดซ้ำ (อย่างน้อย 3 ตัว)", numeric_columns, multiple = TRUE)),
        nonparametric_control("Kendall's W", "friedman_posthoc", FRIEDMAN_POSTHOC)),
      regression = tagList(numeric_hint,
        variable_picker(data,
          variable_target("regression_outcome", "ตัวแปรตาม (ตัวเลข)", numeric_columns),
          variable_target("regression_covariates", "ตัวแปรต้นที่เป็นตัวเลข · 1 ตัวขึ้นไป", numeric_columns, multiple = TRUE),
          variable_target("regression_factors", "ตัวแปรต้นที่เป็นกลุ่ม (ไม่บังคับ)", columns, multiple = TRUE)),
        option_box("สถิติที่แสดง (Statistics)",
          div(class = "krub-subgrid",
            option_group("ความพอดีของแบบจำลอง",
              checkboxInput("regression_fit", "R, R² และ R² ปรับแล้ว", TRUE),
              checkboxInput("regression_f_test", "ผลทดสอบ F ของแบบจำลอง", TRUE)),
            option_group("สัมประสิทธิ์",
              checkboxInput("regression_beta", "สัมประสิทธิ์มาตรฐาน (β)", TRUE),
              checkboxInput("regression_ci", "ช่วงความเชื่อมั่น 95%", FALSE),
              checkboxInput("regression_equation", "สมการถดถอย", TRUE)))),
        option_box("ตรวจข้อตกลงเบื้องต้น (Assumption Checks)",
          div(class = "krub-subgrid",
            option_group("ค่าสถิติ",
              checkboxInput("regression_vif", "VIF (ตัวแปรต้นซ้ำซ้อนกัน)", TRUE),
              checkboxInput("regression_shapiro", "Shapiro-Wilk ของค่าคลาดเคลื่อน", TRUE),
              checkboxInput("regression_durbin", "Durbin-Watson", FALSE)),
            option_group("แผนภาพ",
              checkboxInput("regression_residual_plot", "Residual plot", TRUE),
              checkboxInput("regression_qq_plot", "Q-Q plot", FALSE))))),
      plot_bar = tagList(
        radioButtons("plot_bar_mode", "รูปแบบข้อมูล (Variable type)",
          c("หมวดหมู่ (Categorical)" = "categorical", "ต่อเนื่อง (Continuous)" = "continuous", "ค่าที่สรุปแล้ว (Counts)" = "counts"),
          selected = "categorical", inline = TRUE),
        variable_picker(data,
          conditionalPanel(condition = "input.plot_bar_mode === 'categorical'",
            variable_target("plot_bar_catvar", "ตัวแปรหมวดหมู่ (Categorical)", columns),
            variable_target("plot_bar_catgroup", "ตัวแปรจัดกลุ่ม (ไม่บังคับ)", columns)),
          conditionalPanel(condition = "input.plot_bar_mode === 'continuous'",
            variable_target("plot_bar_convar", "ตัวแปรต่อเนื่อง (ตัวเลข)", numeric_columns),
            variable_target("plot_bar_congroup1", "ตัวแปรจัดกลุ่ม 1", columns),
            variable_target("plot_bar_congroup2", "ตัวแปรจัดกลุ่ม 2 (ไม่บังคับ)", columns)),
          conditionalPanel(condition = "input.plot_bar_mode === 'counts'",
            variable_target("plot_bar_counts", "คอลัมน์ค่า (Counts · ตัวเลข)", numeric_columns),
            variable_target("plot_bar_counts_labels", "คอลัมน์ป้ายชื่อ (Labels)", columns),
            variable_target("plot_bar_counts_group", "ตัวแปรจัดกลุ่ม (ไม่บังคับ)", columns))),
        tags$details(class = "krub-opt-box",
          tags$summary("ตั้งค่าแผนภูมิแท่ง (Bar Options)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "รูปแบบแท่ง"),
                numericInput("plot_bar_width", "ความกว้างแท่ง (Width)", value = 0.75, min = 0.1, max = 1, step = 0.05),
                selectInput("plot_bar_type", "การจัดวางกลุ่ม",
                  c("เคียงข้าง (Grouped)" = "grouped", "ซ้อนทับ (Stacked)" = "stacked"), selected = "grouped", selectize = FALSE),
                checkboxInput("plot_bar_value_labels", "แสดงตัวเลขบนแท่ง", FALSE),
                checkboxInput("plot_flip_axes", "สลับแกน X / Y (Flip axes)", FALSE)),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "แถบความคลาดเคลื่อน (Continuous)"),
                selectInput("plot_error_bars", "Error bars",
                  c("ไม่แสดง (None)" = "none", "ส่วนเบี่ยงเบนมาตรฐาน (S.D.)" = "sd",
                    "ความคลาดเคลื่อนมาตรฐาน (S.E.)" = "se", "ช่วงความเชื่อมั่น (CI)" = "ci"),
                  selected = "none", selectize = FALSE),
                conditionalPanel(condition = "input.plot_error_bars === 'ci'",
                  numericInput("plot_ci_width", "ระดับความเชื่อมั่น (%)", value = 95, min = 50, max = 99.9, step = 1)),
                conditionalPanel(condition = "input.plot_error_bars !== 'none'",
                  numericInput("plot_eb_width", "ความกว้างหัว Error bar", value = 0.15, min = 0.02, max = 0.8, step = 0.05),
                  numericInput("plot_eb_size", "ความหนาเส้น Error bar", value = 0.55, min = 0.2, max = 2.5, step = 0.1)))))),
        plot_shared_controls(has_x_range = FALSE)),
      plot_box = tagList(numeric_hint,
        variable_picker(data,
          variable_target("plot_box_var", "ตัวแปรต่อเนื่อง (ตัวเลข)", numeric_columns),
          variable_target("plot_box_group1", "ตัวแปรจัดกลุ่ม 1 (ไม่บังคับ)", columns),
          variable_target("plot_box_group2", "ตัวแปรจัดกลุ่ม 2 (ไม่บังคับ)", columns)),
        tags$details(class = "krub-opt-box",
          tags$summary("ตั้งค่าแผนภาพกล่อง (Box Options)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "การแสดงผล"),
                checkboxInput("plot_box_outliers", "แสดงค่าผิดปกติ (Outliers)", TRUE),
                checkboxInput("plot_box_notch", "แสดงรอยบากมัธยฐาน (Notch)", FALSE),
                checkboxInput("plot_flip_axes", "สลับแกน X / Y (Flip axes)", FALSE)),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "ขนาดกล่อง"),
                numericInput("plot_box_width", "ความกว้างกล่อง (Width)", value = 0.5, min = 0.1, max = 1, step = 0.05))))),
        plot_shared_controls(has_x_range = FALSE)),
      plot_hist = tagList(numeric_hint,
        variable_picker(data,
          variable_target("plot_hist_var", "ตัวแปรต่อเนื่อง (ตัวเลข)", numeric_columns),
          variable_target("plot_hist_group", "ตัวแปรจัดกลุ่ม (ไม่บังคับ)", columns)),
        tags$details(class = "krub-opt-box",
          tags$summary("ตั้งค่าฮิสโตแกรม (Histogram Options)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "ชั้นข้อมูลที่แสดง"),
                checkboxInput("plot_hist_bins", "แสดงแท่งฮิสโตแกรม (Bins)", TRUE),
                checkboxInput("plot_hist_line", "แสดงเส้นเชื่อมความถี่ (Freq poly)", FALSE),
                checkboxInput("plot_hist_density", "แสดงเส้นความหนาแน่น (Density)", FALSE),
                checkboxInput("plot_flip_axes", "สลับแกน X / Y (Flip axes)", FALSE)),
              div(class = "krub-subgroup",
                div(class = "krub-subgroup-title", "ความกว้างแท่งและความโปร่งแสง"),
                selectInput("plot_hist_bw_type", "ความกว้างช่วง (Bin width)",
                  c("อัตโนมัติ (Auto)" = "auto", "กำหนดเอง (Manual)" = "manual"), selected = "auto", selectize = FALSE),
                conditionalPanel(condition = "input.plot_hist_bw_type === 'manual'",
                  numericInput("plot_hist_bw", "ค่า Bin width", value = 0.5, min = 0.001, step = 0.1)),
                numericInput("plot_hist_bin_opacity", "ความทึบแท่ง (0–1)", value = 0.85, min = 0.05, max = 1, step = 0.05),
                numericInput("plot_hist_dens_opacity", "ความทึบพื้นที่ Density (0–1)", value = 0.25, min = 0, max = 1, step = 0.05))))),
        plot_shared_controls(has_x_range = TRUE)),
      plot_scatter = tagList(numeric_hint,
        variable_picker(data,
          variable_target("plot_scat_x", "แกน X (ตัวเลข)", numeric_columns),
          variable_target("plot_scat_y", "แกน Y (ตัวเลข)", numeric_columns),
          variable_target("plot_scat_group", "ตัวแปรจัดกลุ่ม (ไม่บังคับ)", columns)),
        tags$details(class = "krub-opt-box",
          tags$summary("ตั้งค่าแผนภาพการกระจาย (Scatter Options)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "จุดข้อมูล"),
                numericInput("plot_scat_point_size", "ขนาดจุด (Point size)", value = 2.2, min = 0.5, max = 8, step = 0.2),
                checkboxInput("plot_flip_axes", "สลับแกน X / Y (Flip axes)", FALSE)),
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "เส้นแนวโน้ม (Regression Line)"),
                checkboxInput("plot_scat_reg_line", "แสดงเส้นแนวโน้ม", FALSE),
                conditionalPanel(condition = "input.plot_scat_reg_line",
                  selectInput("plot_scat_line_method", "รูปแบบเส้น",
                    c("เส้นตรง (Linear)" = "linear", "เส้นโค้งเรียบ (Smooth)" = "smooth"), selected = "linear", selectize = FALSE),
                  checkboxInput("plot_scat_line_se", "แสดงแถบความเชื่อมั่น 95% (CI)", TRUE)))))),
        plot_shared_controls(has_x_range = TRUE)),
      plot_line = tagList(numeric_hint,
        radioButtons("plot_line_mode", "รูปแบบการแสดงข้อมูล (Data display)",
          c("ค่าสรุปตามกลุ่ม (Aggregated)" = "aggregated", "ข้อมูลรายจุด (Individual points)" = "individual"),
          selected = "aggregated", inline = TRUE),
        variable_picker(data,
          variable_target("plot_line_x", "แกน X", columns),
          variable_target("plot_line_y", "แกน Y (ตัวเลข)", numeric_columns),
          variable_target("plot_line_group", "ตัวแปรจัดกลุ่ม (ไม่บังคับ)", columns)),
        tags$details(class = "krub-opt-box",
          tags$summary("ตั้งค่ากราฟเส้น (Line Options)"),
          div(class = "krub-opt-body",
            div(class = "krub-subgrid",
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "เส้นและจุด"),
                checkboxInput("plot_line_show_line", "แสดงเส้นเชื่อม (Lines)", TRUE),
                checkboxInput("plot_line_show_point", "แสดงจุดข้อมูล (Points)", TRUE),
                numericInput("plot_line_size", "ความหนาเส้น", value = 0.9, min = 0.2, max = 3, step = 0.1),
                numericInput("plot_line_point_size", "ขนาดจุด", value = 2.4, min = 0.5, max = 8, step = 0.2),
                checkboxInput("plot_flip_axes", "สลับแกน X / Y (Flip axes)", FALSE)),
              div(class = "krub-subgroup krub-circle-group",
                div(class = "krub-subgroup-title", "การสรุปผลและการแยกกลุ่ม"),
                conditionalPanel(condition = "input.plot_line_mode === 'aggregated'",
                  selectInput("plot_line_agg", "ค่าสรุป (Aggregate)",
                    c("ค่าเฉลี่ย (Mean)" = "mean", "มัธยฐาน (Median)" = "median"), selected = "mean", selectize = FALSE),
                  selectInput("plot_error_bars", "Error bars",
                    c("ไม่แสดง (None)" = "none", "ส่วนเบี่ยงเบนมาตรฐาน (S.D.)" = "sd",
                      "ความคลาดเคลื่อนมาตรฐาน (S.E.)" = "se", "ช่วงความเชื่อมั่น (CI)" = "ci"),
                    selected = "none", selectize = FALSE),
                  conditionalPanel(condition = "input.plot_error_bars === 'ci'",
                    numericInput("plot_ci_width", "ระดับความเชื่อมั่น (%)", value = 95, min = 50, max = 99.9, step = 1))),
                checkboxInput("plot_line_diff_color", "แยกสีตามกลุ่ม", TRUE),
                checkboxInput("plot_line_diff_lty", "แยกชนิดเส้นตามกลุ่ม", FALSE),
                checkboxInput("plot_line_diff_shape", "แยกสัญลักษณ์จุดตามกลุ่ม", FALSE))))),
        plot_shared_controls(has_x_range = FALSE))
    )
    # Saved settings are applied only once the controls of this instance are on the page (see restoreInputs).
    tagList(span(hidden = NA, `data-controls-instance` = method_instance()), controls)
  })

  observeEvent(input$descriptive_clear_all, {
    req(authorized())
    updateCheckboxGroupInput(session, "desc_stat_sample", selected = character())
    updateCheckboxGroupInput(session, "desc_stat_center", selected = character())
    updateCheckboxGroupInput(session, "desc_stat_disp", selected = character())
    updateCheckboxGroupInput(session, "desc_stat_dist", selected = character())
    updateCheckboxGroupInput(session, "descriptive_visualizations", selected = character())
  })

  output$penalty_label_controls <- renderUI({
    req(authorized())
    if (is.null(current_file()) || selected_method() != "penalty") return(NULL)
    columns <- input$penalty_jar
    if (!length(columns)) return(NULL)
    div(class = "penalty-labels",
      strong("ชื่อระดับของแต่ละคอลัมน์ JAR (เว้นว่างเพื่อใช้ชื่ออัตโนมัติ)"),
      lapply(columns, function(column) div(class = "penalty-label-row",
        span(class = "penalty-label-name", column),
        textInput(penalty_input_id("low", column), NULL, placeholder = paste0(column, " (น้อยไป)"), width = "100%"),
        textInput(penalty_input_id("high", column), NULL, placeholder = paste0(column, " (มากไป)"), width = "100%"))),
      p(class = "variable-help", "ช่องซ้าย = รหัส 1 (น้อยเกินไป) · ช่องขวา = รหัส 3 (มากเกินไป) ใช้เป็นป้ายในตารางและแผนภาพ"))
  })

  # Keep the ticks while items are added or removed, but start clean when the list has been emptied.
  rel_previous_items <- character()
  output$rel_reverse_controls <- renderUI({
    req(authorized())
    items <- if (identical(selected_method(), "reliability")) input$rel_items
    kept <- intersect(isolate(input$rel_reverse), rel_previous_items)
    rel_previous_items <<- as.character(items)
    if (!length(items)) return(p(class = "file-hint", "เลือกข้อคำถามก่อน แล้วทำเครื่องหมายข้อที่เป็นข้อความเชิงลบ"))
    div(class = "krub-circle-group",
      checkboxGroupInput("rel_reverse", NULL, choices = items, selected = intersect(kept, items)))
  })
  outputOptions(output, "rel_reverse_controls", suspendWhenHidden = FALSE)

  save_reliability_score <- function(kind) {
    result <- analysis_result()
    if (is.null(result) || !identical(result$method, "reliability") || result_dirty()) {
      showNotification("เลือกข้อคำถามให้ครบและรอผลวิเคราะห์ก่อน แล้วจึงบันทึกคะแนน", type = "warning", duration = 4)
      return()
    }
    base <- if (identical(kind, "mean")) "คะแนนเฉลี่ย" else "คะแนนรวม"
    taken <- reserved_variable_names(data_prep(), prepared_bundle())
    name <- free_variable_name(base, taken)
    next_prep <- data_prep()
    next_prep$computed[[length(next_prep$computed) + 1L]] <- list(name = name,
      formula = reliability_score_formula(result, kind),
      description = paste0(base, " ", length(result$rel_items), " ข้อ: ", paste(result$rel_labels, collapse = ", ")))
    push_prep(next_prep)
    # New data redraws the controls, so put the current choices back once they are on the page.
    inputs <- project_inputs("reliability", result$parameters)
    session$onFlushed(function() session$sendCustomMessage("project-restore", list(inputs = inputs)), once = TRUE)
    showNotification(paste0("เพิ่มตัวแปร ", name, " แล้ว · ดูได้ที่แท็บ ‘ตัวแปรและข้อมูล’"), type = "message", duration = 5)
  }
  save_pca_scores <- function() {
    result <- analysis_result()
    if (is.null(result) || !identical(result$method, "pca") || result_dirty()) {
      showNotification("เลือกตัวแปรให้ครบและรอผลวิเคราะห์ก่อน แล้วจึงบันทึกคะแนน", type = "warning", duration = 4)
      return()
    }
    components <- seq_len(result$pca$components)
    taken <- reserved_variable_names(data_prep(), prepared_bundle())
    # One shared ending, so the scores of one run stay together: องค์ประกอบ_1, องค์ประกอบ_2 / องค์ประกอบ_1_ครั้งที่2, ...
    run <- 1L
    repeat {
      names <- paste0("องค์ประกอบ_", components, if (run > 1L) paste0("_ครั้งที่", run))
      if (!any(names %in% taken)) break
      run <- run + 1L
    }
    next_prep <- data_prep()
    for (j in components) next_prep$computed[[length(next_prep$computed) + 1L]] <- list(name = names[j],
      formula = pca_score_formula(result, j),
      description = paste0("คะแนนองค์ประกอบ ", j, " จาก PCA ", length(result$pca_variables), " ตัวแปร: ", paste(result$pca_variables, collapse = ", ")))
    push_prep(next_prep)
    inputs <- project_inputs("pca", result$parameters)
    session$onFlushed(function() session$sendCustomMessage("project-restore", list(inputs = inputs)), once = TRUE)
    showNotification(paste0("เพิ่มตัวแปร ", paste(names, collapse = ", "), " แล้ว · ดูได้ที่แท็บ ‘ตัวแปรและข้อมูล’"), type = "message", duration = 5)
  }
  observeEvent(input$pca_save_scores, { req(authorized()); save_pca_scores() }, ignoreInit = TRUE)
  observeEvent(input$rel_save_mean, { req(authorized()); save_reliability_score("mean") }, ignoreInit = TRUE)
  observeEvent(input$rel_save_sum, { req(authorized()); save_reliability_score("sum") }, ignoreInit = TRUE)

  # Interactions of the chosen factors: new ones start ticked, earlier choices are kept.
  factorial_shown <- character()
  factorial_ticked <- character()
  factorial_restore <- NULL
  output$factorial_interaction_controls <- renderUI({
    req(authorized())
    factors <- if (identical(selected_method(), "factorial")) as.character(input$factorial_factors)
    if (length(factors) < 2L || length(factors) > FACTORIAL_MAX_FACTORS) {
      factorial_shown <<- factorial_ticked <<- character()
      return(p(class = "file-hint", if (length(factors) < 2L) "เลือกปัจจัยอย่างน้อย 2 ปัจจัยก่อน" else
        paste0("เลือกปัจจัยได้ไม่เกิน ", FACTORIAL_MAX_FACTORS, " ปัจจัย")))
    }
    terms <- factorial_terms(factors)
    labels <- vapply(terms, factorial_label, "")
    if (identical(factorial_restore$factors, factors)) {
      ticked <- intersect(labels, factorial_restore$interactions)
      factorial_restore <<- NULL
    } else {
      ticked <- factorial_consistent(factors, labels, setdiff(labels, setdiff(factorial_shown, factorial_ticked)))
    }
    factorial_shown <<- labels
    factorial_ticked <<- ticked
    tagList(
      div(style = "display:flex; gap:8px; flex-wrap:wrap; margin-bottom:8px;",
        actionButton("factorial_all", "ทั้งหมด", class = "btn-quiet krub-mini-btn"),
        if (length(factors) > 2L) actionButton("factorial_pairs_only", "เฉพาะ 2 ปัจจัย", class = "btn-quiet krub-mini-btn"),
        actionButton("factorial_none", "ไม่มี", class = "btn-quiet krub-mini-btn")),
      div(class = "krub-circle-group",
        checkboxGroupInput("factorial_interactions", NULL, choices = labels, selected = ticked)),
      p(class = "file-hint", "เอาเครื่องหมายออกเพื่อตัดปฏิสัมพันธ์ที่ไม่ต้องการ · ปฏิสัมพันธ์ที่ใหญ่กว่าซึ่งมีรายการนั้นอยู่จะถูกตัดออกด้วย"))
  })
  outputOptions(output, "factorial_interaction_controls", suspendWhenHidden = FALSE)
  set_factorial_interactions <- function(labels) {
    factorial_ticked <<- labels
    updateCheckboxGroupInput(session, "factorial_interactions", selected = labels)
  }
  observeEvent(input$factorial_interactions, {
    req(authorized(), length(factorial_shown) > 0L)
    now <- intersect(factorial_shown, input$factorial_interactions)
    fixed <- factorial_consistent(as.character(input$factorial_factors), factorial_ticked, now)
    if (setequal(fixed, now)) factorial_ticked <<- now else set_factorial_interactions(fixed)
  }, ignoreInit = TRUE, ignoreNULL = FALSE, priority = 120)
  observeEvent(input$factorial_all, set_factorial_interactions(factorial_shown), ignoreInit = TRUE)
  observeEvent(input$factorial_none, set_factorial_interactions(character()), ignoreInit = TRUE)
  observeEvent(input$factorial_pairs_only, set_factorial_interactions(
    vapply(utils::combn(as.character(input$factorial_factors), 2L, simplify = FALSE), factorial_label, "")), ignoreInit = TRUE)
  remember_factorial_choice <- function(method, parameters) {
    factorial_restore <<- if (identical(method, "factorial"))
      list(factors = as.character(unlist(parameters$factors)), interactions = as.character(unlist(parameters$interactions)))
  }

  output$tt_group_names <- renderUI({
    req(authorized())
    if (is.null(current_file()) || selected_method() != "independent") return(NULL)
    data <- tryCatch(uploaded_data(), error = function(error) NULL)
    if (is.null(data)) return(NULL)
    independent_group_names(data, input$group)
  })
  output$frequency_numeric_controls <- renderUI({
    req(authorized())
    if (is.null(current_file()) || selected_method() != "frequency") return(NULL)
    data <- tryCatch(uploaded_data(), error = function(error) NULL)
    if (is.null(data)) return(NULL)
    candidates <- intersect(input$frequency_vars, names(data)[vapply(data, is.numeric, logical(1))])
    if (!length(candidates)) return(NULL)
    tagList(
      checkboxGroupInput("frequency_quantitative", "Mean และ S.D. ในผลลัพธ์จาก R (ไม่บังคับ)",
        choices = candidates, selected = character()),
      p(class = "file-hint", "เลือกเฉพาะตัวแปรเชิงปริมาณ ไม่ใช่ตัวเลขที่ใช้เป็นรหัสกลุ่ม")
    )
  })

  # The table exists only while a file is loaded, so a reset can never leave stale rows behind.
  output$preview_table <- renderUI({
    req(authorized())
    if (is.null(current_file())) return(NULL)
    DT::DTOutput("data_preview")
  })
  output$data_preview <- DT::renderDT({
    req(authorized())
    if (is.null(current_file())) return(NULL)
    input$preview_reset  # Re-rendering restores the original order and clears all filters.
    data <- uploaded_data()
    sheet <- data
    for (name in names(sheet)) {
      values <- sheet[[name]]
      if (is.character(values) && length(unique(values[!is.na(values)])) <= 30) sheet[[name]] <- factor(values)
    }
    sheet <- cbind(`#` = seq_len(nrow(sheet)), sheet)
    names(sheet)[1] <- "#"
    long <- nrow(sheet) > 2000
    letters_js <- DT::JS("function(settings){
      var api=this.api();
      var name=function(i){var s='';i=i+1;while(i>0){var m=(i-1)%26;s=String.fromCharCode(65+m)+s;i=Math.floor((i-1)/26);}return s;};
      $(api.table().container()).find('.dataTables_scrollHead thead tr:first-child th').each(function(i){
        if(i===0||$(this).find('.col-letter').length)return;
        $(this).prepend('<span class=\"col-letter\">'+name(i-1)+'</span>');
      });
    }")
    DT::datatable(
      sheet,
      rownames = FALSE,
      filter = list(position = "top", clear = FALSE),
      # Inline translations avoid asynchronous language loading during widget resize.
      options = list(
        paging = long, pageLength = 100, deferRender = TRUE,
        scrollX = TRUE, scrollY = "calc(100vh - 335px)", scrollCollapse = TRUE,
        order = list(), dom = "<'sheet-bar'if>tp", autoWidth = FALSE,
        columnDefs = list(
          list(targets = 0, className = "row-index dt-center", orderable = TRUE, searchable = FALSE, width = "46px"),
          list(targets = "_all", render = DT::JS("function(d,type){return (type==='display'&&d===null)?'':d;}"))
        ),
        initComplete = letters_js, drawCallback = letters_js,
        language = list(
          emptyTable = "ไม่มีข้อมูลในตาราง", zeroRecords = "ไม่พบข้อมูลที่ตรงกัน",
          info = "แสดง _START_ ถึง _END_ จาก _TOTAL_ แถว", infoEmpty = "แสดง 0 ถึง 0 จาก 0 แถว",
          infoFiltered = "(กรองจากทั้งหมด _MAX_ แถว)", loadingRecords = "กำลังโหลด...",
          processing = "กำลังประมวลผล...", search = "ค้นหา:", lengthMenu = "แสดง _MENU_ แถว",
          paginate = list(first = "หน้าแรก", previous = "ก่อนหน้า", `next` = "ถัดไป", last = "หน้าสุดท้าย")
        )
      ),
      class = "cell-border compact nowrap hover sheet-table"
    )
  })

  analysis_result <- reactiveVal(NULL)
  analysis_error <- reactiveVal(NULL)
  observeEvent(authorized(), {
    if (!authorized()) {
      selected_method("")
      analysis_result(NULL)
      analysis_error(NULL)
      upload_generation(isolate(upload_generation()) + 1L)
      current_page("analysis")
      about_open(FALSE)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$reset_analysis, {
    req(authorized())
    selected_method("")
    analysis_result(NULL)
    analysis_error(NULL)
    analysis_pending(NULL)
    report_feed(list())
    # A fresh upload binding also ignores any late completion of the old upload.
    # Only the upload binding changes; the workspace and panel sizes stay intact.
    project_data(NULL)
    updateTextInput(session, "caption", value = "")
    upload_generation(upload_generation() + 1L)
    showNotification(
      "พร้อมเริ่มการวิเคราะห์ใหม่ กรุณาอัปโหลดชุดข้อมูล",
      type = "message", id = "analysis-reset", duration = 3
    )
  }, ignoreInit = TRUE, priority = 300)

  run_selected_analysis <- function() {
    data <- uploaded_data()
    method <- selected_method()
    parameters <- analysis_parameters(method, input)
    require_analysis_variables(method, parameters)
    if (method %in% c("anova", "rcbd", "twoway", "factorial")) require_posthoc_selection(parameters$posthoc)
    ranked <- if (method %in% names(RANK_METHOD_COLUMNS)) rank_method_data(data, method, parameters)
    if (!is.null(ranked)) data <- ranked$data
    result <- restore_result(do.call(analysis_function(method), c(list(data = data), parameters)))
    if (length(ranked$note)) result$note <- paste(c(result$note, ranked$note), collapse = "\n")
    result$parameters <- parameters
    result$method <- method
    result$caption <- input$caption %||% ""
    result$input_data <- data
    # Every report (screen, Word, PDF, accumulated) prints the note, so the label follows the numbers.
    if (example_data_open()) result$note <- paste(c(EXAMPLE_LABEL, if (nzchar(result$note %||% "")) result$note), collapse = "\n")
    result$code <- analysis_recipe(method, parameters, result$caption, data)
    result
  }

  # Table decimal places (Edit > Decimal places). Held per session and remembered in the browser.
  digit_settings <- reactiveVal(WIJAIKRUB_DIGIT_DEFAULTS)
  digit_choices <- list(
    mean = c("อัตโนมัติ" = "auto", stats::setNames(as.character(0:6), 0:6)),
    sd = c("อัตโนมัติ" = "auto", stats::setNames(as.character(0:6), 0:6)),
    other = c("อัตโนมัติ" = "auto", stats::setNames(as.character(0:6), 0:6)),
    p = stats::setNames(as.character(2:6), 2:6),
    percent = stats::setNames(as.character(0:4), 0:4))
  digits_from_text <- function(values) {
    out <- WIJAIKRUB_DIGIT_DEFAULTS
    for (name in names(digit_choices)) {
      value <- values[[name]]
      if (is.character(value) && length(value) == 1L && value %in% digit_choices[[name]])
        out[[name]] <- if (identical(value, "auto")) NA_integer_ else as.integer(value)
    }
    out
  }
  digits_to_text <- function(settings) lapply(settings, function(v) if (is.na(v)) "auto" else as.character(v))
  observeEvent(input$digits_restore, {
    req(authorized(), is.list(input$digits_restore))
    digit_settings(digits_from_text(input$digits_restore))
  }, ignoreInit = TRUE)
  observeEvent(input$open_digits, {
    req(authorized())
    current <- digits_to_text(digit_settings())
    chooser <- function(name, label) selectInput(paste0("digits_", name), label,
      choices = digit_choices[[name]], selected = current[[name]], selectize = FALSE, width = "100%")
    showModal(modalDialog(title = "จำนวนตำแหน่งทศนิยมในตาราง",
      p(class = "digits-help", "กำหนดแยกตามชนิดของค่า ตารางรายงาน Word และ CSV จะใช้ค่าเดียวกัน ส่วนผลลัพธ์จาก R ไม่เปลี่ยน"),
      div(class = "digits-grid",
        chooser("mean", "ค่าเฉลี่ย (Mean)"), chooser("sd", "ส่วนเบี่ยงเบนมาตรฐาน (S.D.)"),
        chooser("other", "ค่าสถิติอื่น ๆ (median, min, max, …)"),
        chooser("p", "p-value"), chooser("percent", "ร้อยละ (%)")),
      uiOutput("digits_preview"),
      footer = tagList(modalButton("ยกเลิก"),
        actionButton("digits_reset", "คืนค่าเริ่มต้น", class = "btn-quiet"),
        actionButton("digits_apply", "ใช้ค่านี้", class = "btn-primary")), easyClose = TRUE))
  })
  digits_from_inputs <- reactive(digits_from_text(list(
    mean = input$digits_mean, sd = input$digits_sd, other = input$digits_other,
    p = input$digits_p, percent = input$digits_percent)))
  output$digits_preview <- renderUI({
    settings <- digits_from_inputs()
    samples <- list(
      list("ค่าเฉลี่ย (Mean)", 72.41372, "mean"), list("ส่วนเบี่ยงเบนมาตรฐาน (S.D.)", 8.35214, "sd"),
      list("ค่าสถิติอื่น ๆ (เช่น median)", 71.9, "other"), list("p-value", 0.03421, "p"),
      list("ร้อยละ (%)", 44.04, "percent"))
    shown <- with_display_digits(settings, vapply(samples, function(x) {
      switch(x[[3]],
        p = format_p(x[[2]]),
        percent = paste0(format_fixed(x[[2]], display_digits("percent")), "%"),
        format_stat(x[[2]], x[[3]]))
    }, character(1)))
    combined <- with_display_digits(settings, paste0(format_stat(72.41372, "mean"), " ± ", format_stat(8.35214, "sd")))
    div(class = "digits-preview",
      strong("ตัวอย่างการแสดงผล"),
      tags$table(class = "digits-sample",
        tags$thead(tags$tr(tags$th("ชนิดค่า"), tags$th("ค่าจริง"), tags$th("แสดงในตาราง"))),
        tags$tbody(
          lapply(seq_along(samples), function(i) tags$tr(
            tags$td(samples[[i]][[1]]), tags$td(class = "raw", samples[[i]][[2]]),
            tags$td(class = "shown", shown[i]))),
          tags$tr(class = "combined", tags$td("ค่าเฉลี่ย ± S.D. (ในเซลล์เดียว)"), tags$td(class = "raw", "72.41372 ± 8.35214"),
            tags$td(class = "shown", combined)))))
  })
  observeEvent(input$digits_reset, {
    for (id in c("mean", "sd", "other", "p", "percent")) {
      default <- WIJAIKRUB_DIGIT_DEFAULTS[[id]]
      updateSelectInput(session, paste0("digits_", id), selected = if (is.na(default)) "auto" else as.character(default))
    }
  })
  observeEvent(input$digits_apply, {
    req(authorized())
    settings <- digits_from_inputs()
    digit_settings(settings)
    session$sendCustomMessage("digits-save", digits_to_text(settings))
    removeModal()
  })

  analysis_pending <- reactiveVal(NULL)
  execute_analysis <- function() {
    analysis_result(NULL)
    analysis_error(NULL)
    analysis_pending(NULL)
    result <- tryCatch(
      {
        result <- with_display_digits(digit_settings(), {
          result <- run_selected_analysis()
          result$raw_text <- format_raw_report(result, selected_method(), input$caption %||% "")
          result
        })
        result$raw_technical <- raw_technical_info()
        result$raw_download <- paste(result$raw_text, "Technical details", result$raw_technical, sep = "\n\n")
        result
      },
      error = function(error) {
        analysis_error(conditionMessage(error))
        NULL
      }
    )
    if (!is.null(result)) analysis_result(result)
  }

  # Explicit trigger kept for programmatic use and tests; the interface runs automatically.
  observeEvent(input$run_analysis, {
    req(authorized(), nzchar(selected_method()))
    execute_analysis()
  }, ignoreInit = TRUE, priority = 100)

  # Re-run whenever a complete, valid set of choices changes. Incomplete choices are
  # not errors: the report area simply says what is still missing.
  auto_signature <- reactive({
    req(authorized(), nzchar(selected_method()), !is.null(current_file()))
    list(method = selected_method(), file = current_file()$datapath,
      parameters = analysis_parameters(selected_method(), input), digits = digit_settings())
  })
  auto_signature_settled <- debounce(auto_signature, 350)
  observeEvent(auto_signature_settled(), {
    req(authorized(), nzchar(selected_method()), !is.null(current_file()))
    method <- selected_method()
    missing_choice <- tryCatch({
      parameters <- analysis_parameters(method, input)
      require_analysis_variables(method, parameters)
      if (method %in% c("anova", "rcbd", "twoway", "factorial")) require_posthoc_selection(parameters$posthoc)
      NULL
    }, error = function(error) conditionMessage(error))
    if (!is.null(missing_choice)) {
      analysis_result(NULL)
      analysis_error(NULL)
      analysis_pending(missing_choice)
      return()
    }
    execute_analysis()
    # Not ignoreInit: a project opened right after starting the app has complete choices from the first event.
  }, priority = 90)

  observeEvent(input$caption, {
    result <- analysis_result()
    if (is.null(result)) return()
    caption <- input$caption %||% ""
    if (identical(result$caption, caption)) return()
    result$caption <- caption
    result$code <- analysis_recipe(result$method, result$parameters, caption, result$input_data)
    result$raw_text <- with_display_digits(digit_settings(), format_raw_report(result, result$method, caption))
    result$raw_download <- paste(result$raw_text, "Technical details", result$raw_technical, sep = "\n\n")
    analysis_result(result)
  }, ignoreInit = TRUE)

  observeEvent(list(selected_method(), current_file()), {
    req(authorized())
    analysis_result(NULL)
    analysis_error(NULL)
    analysis_pending(NULL)
    if (!is.null(current_file())) removeNotification("analysis-reset")
  }, ignoreInit = TRUE, priority = 200)

  output$file_pill_name <- renderText({
    if (is.null(current_file())) "ยังไม่ได้เปิดไฟล์" else current_file()$name
  })
  output$analysis_name <- renderText({
    req(authorized()); if (nzchar(selected_method())) METHOD_LABELS[[selected_method()]] else "" })

  observeEvent(input$pin_current_result, {
    req(authorized())
    if (isTRUE(pin_current_result())) {
      showNotification("เก็บผลลัพธ์ลงในรายงานสะสมแล้ว · สามารถเปลี่ยนตัวแปรเพื่อสร้างรายการถัดไปได้เลย",
        type = "message", duration = 3)
    }
  })

  observeEvent(input$feed_delete_id, {
    req(authorized())
    del_id <- as.integer(input$feed_delete_id)
    feed <- Filter(function(x) !identical(x$id, del_id), report_feed())
    report_feed(feed)
  })

  observeEvent(input$feed_clear_all, {
    req(authorized())
    report_feed(list())
    showNotification("ล้างรายงานสะสมทั้งหมดแล้ว", type = "message", duration = 2)
  })

  observeEvent(input$feed_edit_id, {
    req(authorized())
    edit_id <- as.integer(input$feed_edit_id)
    feed <- report_feed()
    idx <- which(vapply(feed, function(x) identical(x$id, edit_id), logical(1)))
    if (!length(idx)) return()
    item <- feed[[idx[1L]]]
    pin_current_result()
    remaining <- Filter(function(x) !identical(x$id, edit_id), isolate(report_feed()))
    report_feed(remaining)
    choose_method(item$method, pin_existing = FALSE)
    remember_factorial_choice(item$method, item$parameters)
    updateTextInput(session, "caption", value = item$caption %||% "")
    restore_settings(project_inputs(item$method, item$parameters, item$result$plot_size))
  })

  output$report_content <- renderUI({
    req(authorized())
    feed <- report_feed()
    error_message <- analysis_error()
    result <- analysis_result()

    feed_ui <- if (length(feed)) tagList(
      div(class = "krub-feed-bar",
        span(class = "krub-feed-summary", paste0("รายงานสะสม: ", length(feed), " รายการ")),
        actionButton("feed_clear_all", "ล้างรายงานสะสม", class = "btn-quiet krub-mini-btn")),
      lapply(seq_along(feed), function(i) feed_render_card_ui(feed[[i]], i))
    )

    if (!is.null(error_message)) {
      return(tagList(feed_ui, div(class = "analysis-error", strong("ไม่สามารถวิเคราะห์ได้"), p(error_message))))
    }
    if (is.null(result)) {
      if (length(feed)) {
        return(tagList(feed_ui,
          div(class = "krub-active-pending",
            strong("พร้อมสร้างรายการถัดไป"),
            p(analysis_pending() %||% "เลือกตัวแปรทางด้านซ้าย ผลลัพธ์จะปรากฏต่อท้ายรายการด้านบนโดยอัตโนมัติ"))))
      }
      return(div(
        class = "empty-state",
        div(class = "empty-orbit", "x̄"),
        h3("พร้อมวิเคราะห์เมื่อคุณพร้อม"),
        p("อัปโหลดข้อมูล เลือกวิธีวิเคราะห์หรือแผนภาพและตัวแปร ผลลัพธ์จะแสดงโดยอัตโนมัติ"),
        if (!is.null(analysis_pending())) p(class = "pending-hint", role = "status", analysis_pending())
      ))
    }
    histogram_height <- paste0(
      max(320, ceiling(max(1, length(result$plot_series)) / 2) * 260),
      "px"
    )
    boxplot_height <- paste0(max(320, length(result$plot_series) * 44 + 100), "px")
    active_card <- div(class = paste0("krub-active-card method-", result$method),
      div(class = "krub-active-head",
        div(class = "krub-feed-title-wrap",
          span(class = "krub-active-state", "กำลังทำ"),
          strong(class = "krub-active-badge", paste0("#", length(feed) + 1L, " ", METHOD_LABELS[[result$method]]))),
        actionButton("pin_current_result", tagList(ui_icon("pin"), "เก็บไว้ในรายงาน"), class = "btn-quiet krub-mini-btn krub-pin-btn")),
      # Standalone ggplot2 Plots (Bar, Box, Histogram, Scatter, Line) — plot first, summary table below
      if (isTRUE(result$is_standalone_plot)) div(
        class = "descriptive-plot penalty-plot",
        div(class = "penalty-plot-head", h3(METHOD_LABELS[[result$method]]),
          div(style = "display:flex; gap:8px;",
            downloadButton("standalone_plot_png", "บันทึกภาพ PNG", class = "btn-quiet"),
            downloadButton("standalone_plot_pdf", "บันทึกภาพ PDF", class = "btn-quiet"))),
        plotOutput("standalone_plot",
          width = paste0(round(result$plot_size$width * 96), "px"),
          height = paste0(round(result$plot_size$height * 96), "px"))
      ),
      # ANOVA results: one titled table per dependent variable (and per kind of table).
      if (!is.null(result$tables)) lapply(seq_along(result$tables), function(k) div(class = "report-table-block",
        h3(class = "secondary-table-title", paste0("ตารางที่ ", k, " ", result$tables[[k]]$title)),
        report_html_table(result$tables[[k]]$data))),
      if (is.null(result$tables)) DT::DTOutput("report_table"),
      if (is.null(result$tables) && !is.null(result$frequency_table)) tagList(
        h3(class = "secondary-table-title", result$frequency_title %||% "ตารางแจกแจงความถี่และร้อยละ"),
        DT::DTOutput("descriptive_frequency_table")
      ),
      if (nzchar(result$note)) div(class = "report-note", strong("หมายเหตุ "), HTML(gsub("\n", "<br>", result$note, fixed = TRUE))),
      if (!is.null(result$diagnostics)) div(class = "diagnostic-line", result$diagnostics),
      if (identical(result$method, "twoway")) tagList(
        h3(class = "secondary-table-title", "แผนภาพปฏิสัมพันธ์ (Interaction plot)"),
        lapply(seq_along(utils::head(result$outcomes, TWOWAY_MAX_PLOTS)), function(k) div(class = "descriptive-plot penalty-plot",
          div(class = "penalty-plot-head", h3(result$outcomes[k]),
            downloadButton(paste0("twoway_plot_png_", k), "บันทึกภาพ PNG", class = "btn-quiet")),
          plotOutput(paste0("twoway_plot_", k), width = "672px", height = "480px"))),
        if (length(result$outcomes) > TWOWAY_MAX_PLOTS)
          p(class = "diagnostic-line", paste("แสดงแผนภาพ", TWOWAY_MAX_PLOTS, "ตัวแปรแรกจากทั้งหมด", length(result$outcomes)))
      ),
      if (length(result$factorial_plots)) tagList(
        h3(class = "secondary-table-title", "แผนภาพปฏิสัมพันธ์ (Interaction plot)"),
        lapply(seq_along(result$factorial_plots), function(k) { plot <- result$factorial_plots[[k]]
          div(class = "descriptive-plot penalty-plot",
            div(class = "penalty-plot-head", h3(plot$title),
              downloadButton(paste0("factorial_plot_png_", k), "บันทึกภาพ PNG", class = "btn-quiet")),
            plotOutput(paste0("factorial_plot_", k), width = paste0(round(plot$width * 96), "px"),
              height = paste0(round(plot$height * 96), "px"))) })
      ),
      if (identical(result$method, "penalty")) tagList(
        h3(class = "secondary-table-title", "แผนภาพ Mean drop แยกตามผลิตภัณฑ์"),
        lapply(seq_along(utils::head(result$products, PENALTY_MAX_PLOTS)), function(k) div(class = "descriptive-plot penalty-plot",
          div(class = "penalty-plot-head", h3(result$products[k]),
            downloadButton(paste0("penalty_drop_png_", k), "บันทึกภาพ PNG", class = "btn-quiet")),
          plotOutput(paste0("penalty_drop_", k), width = paste0(round(penalty_size()$width * 96), "px"),
            height = paste0(round(penalty_size()$height * 96), "px")))),
        if (length(result$products) > PENALTY_MAX_PLOTS)
          p(class = "diagnostic-line", paste("แสดงแผนภาพ", PENALTY_MAX_PLOTS, "ผลิตภัณฑ์แรกจากทั้งหมด", length(result$products))),
        div(class = "descriptive-plot penalty-plot",
          div(class = "penalty-plot-head", h3("แผนภูมิแท่งซ้อน: ร้อยละของผู้บริโภคในแต่ละระดับ JAR"),
            downloadButton("penalty_stacked_png", "บันทึกภาพ PNG", class = "btn-quiet")),
          plotOutput("penalty_stacked", width = paste0(round(penalty_size()$width * 96), "px"),
            height = paste0(round(penalty_stacked_height(length(result$products), length(result$attributes)) * 96), "px")))
      ),
      if (identical(result$method, "correlation") && isTRUE(result$corr_plots)) div(
        class = "descriptive-plot penalty-plot",
        div(class = "penalty-plot-head", h3("แผนภาพเมทริกซ์สหสัมพันธ์ (Correlation matrix plot)"),
          downloadButton("correlation_plot_png", "บันทึกภาพ PNG", class = "btn-quiet")),
        plotOutput("correlation_plot",
          width = paste0(min(760, max(440, length(utils::head(result$corr_variables, CORR_MAX_PLOT_VARS)) * 135)), "px"),
          height = paste0(min(760, max(440, length(utils::head(result$corr_variables, CORR_MAX_PLOT_VARS)) * 135)), "px")),
        if (length(result$corr_variables) > CORR_MAX_PLOT_VARS)
          p(class = "diagnostic-line", paste("แสดงแผนภาพ", CORR_MAX_PLOT_VARS, "ตัวแปรแรกจากทั้งหมด", length(result$corr_variables)))
      ),
      lapply(result$pca_plots, function(plot) div(class = "descriptive-plot penalty-plot",
        div(class = "penalty-plot-head", h3(plot$title),
          downloadButton(paste0("pca_png_", plot$kind), "บันทึกภาพ PNG", class = "btn-quiet")),
        plotOutput(paste0("pca_plot_", plot$kind), width = paste0(round(plot$width * 96), "px"),
          height = paste0(round(plot$height * 96), "px")))),
      lapply(seq_along(result$report_plots), function(k) { plot <- result$report_plots[[k]]
        div(class = "descriptive-plot penalty-plot",
          div(class = "penalty-plot-head", h3(plot$title),
            downloadButton(paste0("report_plot_png_", k), "บันทึกภาพ PNG", class = "btn-quiet")),
          plotOutput(paste0("report_plot_", k), width = paste0(round(plot$width * 96), "px"),
            height = paste0(round(plot$height * 96), "px"))) }),
      if (has_reliability_heatmap(result)) div(
        class = "descriptive-plot penalty-plot",
        div(class = "penalty-plot-head", h3("แผนภาพสหสัมพันธ์ระหว่างข้อ (Correlation heatmap)"),
          downloadButton("reliability_plot_png", "บันทึกภาพ PNG", class = "btn-quiet")),
        plotOutput("reliability_plot", width = paste0(round(reliability_heatmap_size(result) * 96), "px"),
          height = paste0(round(reliability_heatmap_size(result) * 96), "px"))
      ),
      if ("histogram" %in% result$visualizations) div(
        class = "descriptive-plot",
        h3("ฮิสโตแกรม"),
        plotOutput("descriptive_histogram", height = histogram_height)
      ),
      if ("boxplot" %in% result$visualizations) div(
        class = "descriptive-plot",
        h3("แผนภาพกล่อง"),
        plotOutput("descriptive_boxplot", height = boxplot_height)
      )
    )
    tagList(feed_ui, active_card)
  })

  output$preview_empty <- renderUI({
    req(authorized())
    if (is.null(current_file())) div(class = "workspace-empty",
      span(class = "workspace-empty-mark", "▦"), h3("ยังไม่มีชุดข้อมูล"),
      p("เลือกนำเข้าข้อมูลจากแท็บไฟล์และข้อมูล"))
  })
  output$data_dimensions <- renderText({
    req(authorized())
    if (is.null(current_file())) return("Data")
    data <- tryCatch(uploaded_data(), error = function(e) NULL)
    if (is.null(data)) return("ตรวจสอบไฟล์")
    paste(nrow(data), "แถว ·", ncol(data), "คอลัมน์")
  })
  result_dirty <- reactive({
    req(authorized())
    result <- analysis_result()
    if (is.null(result)) return(FALSE)
    !identical(result$parameters, analysis_parameters(selected_method(), input))
  })
  output$result_status <- renderUI({
    req(authorized())
    if (!is.null(analysis_error())) return(span(class = "workspace-result-status error", "ตรวจสอบการตั้งค่า"))
    if (is.null(analysis_result())) return(span(class = "workspace-result-status", "รอวิเคราะห์"))
    if (result_dirty()) span(class = "workspace-result-status stale", "ตั้งค่าเปลี่ยนแล้ว · กำลังอัปเดตผล") else
      span(class = "workspace-result-status ready", "ผลวิเคราะห์ล่าสุด")
  })
  output$workspace_status <- renderText({
    req(authorized())
    if (!is.null(analysis_result())) return(if (result_dirty()) "แสดงผลจากการวิเคราะห์ครั้งก่อน" else "วิเคราะห์เรียบร้อย")
    if (is.null(current_file())) "พร้อมนำเข้าข้อมูล" else "พร้อมตั้งค่าการวิเคราะห์"
  })
  observe({
    req(authorized())
    # This also resends availability after reconnecting the workspace.
    input$workspace_ready
    session$sendCustomMessage("workspace-availability", list(
      data = !is.null(current_file()),
      method = nzchar(selected_method()),
      result = !is.null(analysis_result()) || length(report_feed()) > 0L))
  })
  output$r_content <- renderUI({
    req(authorized())
    result <- analysis_result()
    if (is.null(result)) return(div(class = "workspace-empty", span(class = "workspace-empty-mark", "R"),
      h3("โค้ดและผลลัพธ์จาก R"), p("จะแสดงหลังจากวิเคราะห์สำเร็จ พร้อมคัดลอกหรือดาวน์โหลด")))
    div(class = "r-inspector",
      tabsetPanel(id = "r_view", type = "tabs",
        tabPanel("R output", value = "output",
          div(id = "raw-results", class = "raw-results",
            div(class = "raw-actions",
              tags$button(type = "button", class = "btn raw-copy", "คัดลอกผลลัพธ์"),
              downloadButton("download_raw", ".txt", class = "raw-download"),
              span(class = "raw-copy-status", role = "status", `aria-live` = "polite")),
            tags$pre(id = "raw-r-output", class = "raw-console", tabindex = "0", result$raw_text),
            tags$details(class = "raw-technical", tags$summary("R และเวอร์ชันแพ็กเกจ"),
              tags$pre(id = "raw-r-technical", class = "raw-console", result$raw_technical)))),
        tabPanel("R code", value = "code",
          div(class = "raw-actions",
            tags$button(type = "button", class = "btn", `data-copy-code` = "true", "คัดลอกโค้ด"),
            downloadButton("download_code", ".R", class = "raw-download"),
            span(class = "code-copy-status", role = "status", `aria-live` = "polite")),
          p(class = "code-help", "โค้ดมีข้อมูลเป็นเวกเตอร์ R และรันได้ใน RStudio · ติดตั้งแพ็กเกจตามที่ระบุไว้ต้นโค้ด · ตรวจสอบข้อมูลก่อนแชร์"),
          tags$pre(id = "analysis-r-code", class = "raw-console", tabindex = "0", result$code))))
  })

  output$report_table <- DT::renderDT({
    req(authorized())
    result <- analysis_result()
    req(result)
    DT::datatable(
      result$table,
      rownames = FALSE,
      escape = TRUE,
      options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
        columnDefs = report_column_defs(result$table)),
      class = if (identical(result$method, "penalty")) "cell-border compact nowrap" else "cell-border compact"
    )
  })

  output$descriptive_frequency_table <- DT::renderDT({
    req(authorized())
    result <- analysis_result()
    req(result, !is.null(result$frequency_table))
    DT::datatable(
      result$frequency_table,
      rownames = FALSE,
      escape = TRUE,
      options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
        columnDefs = report_column_defs(result$frequency_table)),
      class = "cell-border compact"
    )
  })

  output$descriptive_histogram <- renderPlot({
    req(authorized())
    result <- analysis_result()
    req(result, "histogram" %in% result$visualizations)
    plot_descriptive_histograms(result$plot_series)
  }, res = 110)

  output$descriptive_boxplot <- renderPlot({
    req(authorized())
    result <- analysis_result()
    req(result, "boxplot" %in% result$visualizations)
    plot_descriptive_boxplot(result$plot_series)
  }, res = 110)

  output$correlation_plot <- renderPlot({
    req(authorized())
    result <- analysis_result()
    req(result, identical(result$method, "correlation"), isTRUE(result$corr_plots))
    plot_correlation_matrix(result)
  }, res = 110)

  output$correlation_plot_png <- downloadHandler(
    filename = function() paste0("WijaiKrub-correlation-matrix-", Sys.Date(), ".png"),
    content = function(file) {
      req(authorized())
      result <- analysis_result()
      req(result, identical(result$method, "correlation"), isTRUE(result$corr_plots))
      penalty_png(file, 7, 7, function() plot_correlation_matrix(result), res = 200)
    }
  )

  for (plot_kind in c("scree", "biplot")) local({
    kind <- plot_kind
    pca_plot <- function() {
      result <- analysis_result()
      found <- Filter(function(plot) identical(plot$kind, kind), result$pca_plots)
      req(authorized(), length(found) == 1L)
      found[[1L]]
    }
    output[[paste0("pca_plot_", kind)]] <- renderPlot(draw_pca_plot(pca_plot()), res = 96)
    output[[paste0("pca_png_", kind)]] <- downloadHandler(
      filename = function() paste0("WijaiKrub-pca-", kind, "-", Sys.Date(), ".png"),
      content = function(file) pca_plot_png(pca_plot(), file))
  })
  for (index in seq_len(2L * REPORT_MAX_PLOTS)) local({  # the independent t-test can have two per variable
    k <- index
    report_plot <- function() {
      result <- analysis_result()
      req(authorized(), result, k <= length(result$report_plots))
      result$report_plots[[k]]
    }
    output[[paste0("report_plot_", k)]] <- renderPlot(draw_report_plot(report_plot()), res = 96)
    output[[paste0("report_plot_png_", k)]] <- downloadHandler(
      filename = function() paste0("WijaiKrub-", analysis_result()$method, "-", report_plot()$file, "-", Sys.Date(), ".png"),
      content = function(file) report_plot_png(report_plot(), file))
    outputOptions(output, paste0("report_plot_png_", k), suspendWhenHidden = FALSE)
  })
  output$reliability_plot <- renderPlot({
    req(authorized())
    result <- analysis_result()
    req(result, has_reliability_heatmap(result))
    draw_reliability_heatmap(result)
  }, res = 96)
  output$reliability_plot_png <- downloadHandler(
    filename = function() paste0("WijaiKrub-reliability-heatmap-", Sys.Date(), ".png"),
    content = function(file) {
      req(authorized())
      result <- analysis_result()
      req(result, has_reliability_heatmap(result))
      reliability_heatmap_png(result, file)
    }
  )

  output$standalone_plot <- renderPlot({
    req(authorized())
    result <- analysis_result()
    req(result, isTRUE(result$is_standalone_plot), !is.null(result$gg_plot))
    print(result$gg_plot)
  }, res = 110)

  output$standalone_plot_png <- downloadHandler(
    filename = function() paste0("WijaiKrub-", analysis_result()$method %||% "plot", "-", Sys.Date(), ".png"),
    content = function(file) {
      req(authorized())
      result <- analysis_result()
      req(result, isTRUE(result$is_standalone_plot), !is.null(result$gg_plot))
      sz <- result$plot_size %||% list(width = 7, height = 5, dpi = 300)
      write_gg_png(result$gg_plot, file, width = sz$width, height = sz$height, dpi = sz$dpi)
    }
  )

  output$standalone_plot_pdf <- downloadHandler(
    filename = function() paste0("WijaiKrub-", analysis_result()$method %||% "plot", "-", Sys.Date(), ".pdf"),
    content = function(file) {
      req(authorized())
      result <- analysis_result()
      req(result, isTRUE(result$is_standalone_plot), !is.null(result$gg_plot))
      sz <- result$plot_size %||% list(width = 7, height = 5)
      write_gg_pdf(result$gg_plot, file, width = sz$width, height = sz$height)
    }
  )

  penalty_size <- reactive(penalty_plot_size(input$penalty_plot_width, input$penalty_plot_height, input$penalty_plot_dpi))
  # Penalty plots: a fixed pool of outputs, one per product, shown only when the result has them.
  penalty_result <- function() {
    result <- analysis_result()
    req(authorized(), result, identical(result$method, "penalty"))
    result
  }
  for (index in seq_len(PENALTY_MAX_PLOTS)) local({
    k <- index
    output[[paste0("penalty_drop_", k)]] <- renderPlot({
      result <- penalty_result(); req(k <= length(result$products))
      plot_penalty_drop(result$penalty_numeric, result$products[k], result$pct_threshold, result$drop_threshold)
    }, res = 96)
    output[[paste0("penalty_drop_png_", k)]] <- downloadHandler(
      filename = function() paste0("mean-drop-", gsub("[^A-Za-z0-9ก-๙_.-]+", "_",
        analysis_result()$products[k] %||% k), ".png"),
      content = function(file) {
        result <- penalty_result(); req(k <= length(result$products))
        size <- penalty_size()
        penalty_png(file, size$width, size$height, function() plot_penalty_drop(result$penalty_numeric,
          result$products[k], result$pct_threshold, result$drop_threshold), res = size$dpi)
      })
  })
  twoway_result <- function() {
    result <- analysis_result()
    req(authorized(), result, identical(result$method, "twoway"))
    result
  }
  for (index in seq_len(TWOWAY_MAX_PLOTS)) local({
    k <- index
    output[[paste0("twoway_plot_", k)]] <- renderPlot({
      result <- twoway_result(); req(k <= length(result$outcomes))
      outcome <- result$outcomes[k]
      plot_twoway_interaction(result$twoway[[outcome]]$cells, outcome, result$factor_a, result$factor_b)
    }, res = 96)
    output[[paste0("twoway_plot_png_", k)]] <- downloadHandler(
      filename = function() paste0("interaction-", gsub("[^A-Za-z0-9ก-๙_.-]+", "_",
        analysis_result()$outcomes[k] %||% k), ".png"),
      content = function(file) {
        result <- twoway_result(); req(k <= length(result$outcomes))
        outcome <- result$outcomes[k]
        penalty_png(file, 7, 5, function() plot_twoway_interaction(result$twoway[[outcome]]$cells, outcome,
          result$factor_a, result$factor_b), res = 200)
      })
    outputOptions(output, paste0("twoway_plot_png_", k), suspendWhenHidden = FALSE)
  })
  factorial_plot <- function(k) {
    result <- analysis_result()
    req(authorized(), result, k <= length(result$factorial_plots))
    result$factorial_plots[[k]]
  }
  for (index in seq_len(FACTORIAL_MAX_PLOTS)) local({
    k <- index
    output[[paste0("factorial_plot_", k)]] <- renderPlot(draw_factorial_plot(factorial_plot(k)), res = 96)
    output[[paste0("factorial_plot_png_", k)]] <- downloadHandler(
      filename = function() paste0("interaction-", gsub("[^A-Za-z0-9ก-๙_.-]+", "_", factorial_plot(k)$title), ".png"),
      content = function(file) factorial_plot_png(factorial_plot(k), file))
    outputOptions(output, paste0("factorial_plot_png_", k), suspendWhenHidden = FALSE)
  })
  output$penalty_stacked <- renderPlot({
    result <- penalty_result()
    plot_penalty_stacked(result$frequency_numeric, result$products, result$attributes)
  }, res = 96)
  output$penalty_stacked_png <- downloadHandler(
    filename = function() "stacked-bar-jar.png",
    content = function(file) {
      result <- penalty_result()
      size <- penalty_size()
      penalty_png(file, size$width, penalty_stacked_height(length(result$products), length(result$attributes)),
        function() plot_penalty_stacked(result$frequency_numeric, result$products, result$attributes), res = size$dpi)
    })

  output$methodology_text <- renderUI({
    req(authorized())
    method <- selected_method()
    if (!nzchar(method)) return(NULL)
    # These describe the options really used once there is a result.
    result <- if (method %in% c("pca", "penalty", "independent")) analysis_result()
    text <- if (identical(result$method, method)) result$methodology else METHODOLOGY[[method]]
    div(class = "methodology-copy", p(text))
  })

  output$download_raw <- downloadHandler(
    filename = function() paste0("WijaiKrub-R-results-", Sys.Date(), ".txt"),
    contentType = "text/plain; charset=utf-8",
    content = function(file) {
      req(authorized())
      result <- analysis_result()
      req(result)
      writeLines(enc2utf8(result$raw_download), file, useBytes = TRUE)
    }
  )

  output$download_docx <- downloadHandler(
    filename = function() paste0("WijaiKrub-report-", Sys.Date(), ".docx"),
    content = function(file) {
      req(authorized())
      feed_results <- lapply(report_feed(), function(item) item$result)
      cur <- analysis_result()
      if (!is.null(cur)) {
        if (identical(cur$method, "penalty")) cur$plot_size <- penalty_size()
        feed_results[[length(feed_results) + 1L]] <- cur
      }
      req(length(feed_results) > 0L)
      write_docx_feed(feed_results, file)
    }
  )
  output$download_data <- downloadHandler(
    filename = function() "WijaiKrub-data.csv",
    content = function(file) {
      req(authorized(), current_file())
      write_csv_utf8(uploaded_data(), file, row.names = FALSE, na = "")
      if (csv_loses_settings(prepared_bundle())) showNotification(tagList(strong("ไฟล์ .csv เก็บเฉพาะค่าข้อมูล"),
        p("ไม่เก็บชนิดตัวแปร (Nominal, Ordinal) และลำดับของระดับ ถ้าต้องการเปิดมาทำต่อ ให้บันทึกเป็นโครงการ (.wijai) ด้วย")),
        type = "warning", duration = 12, id = "csv-settings")
    }
  )
  output$download_code <- downloadHandler(
    filename = function() "WijaiKrub-analysis.R",
    content = function(file) {
      req(authorized(), analysis_result())
      writeLines(enc2utf8(analysis_result()$code), file, useBytes = TRUE)
    }
  )
  output$download_bundle <- downloadHandler(
    filename = function() paste0("WijaiKrub-analysis-", Sys.Date(), ".zip"),
    contentType = "application/zip",
    content = function(file) {
      req(authorized(), analysis_result())
      write_analysis_bundle(analysis_result(), file)
    }
  )

  # ---- Projects, templates and the PDF report (all saved to / opened from the user's computer) ----
  current_snapshot <- function(with_data) {
    method <- selected_method()
    # A project can hold just the data and the variable settings, before any method is chosen.
    if (!with_data) req(nzchar(method))
    parameters <- if (nzchar(method)) analysis_parameters(method, input) else list()
    size <- if (identical(method, "penalty")) penalty_size() else NULL
    saved <- if (with_data) project_data_to_save(raw_uploaded_data(), data_prep())
    list(data = saved$data, snapshot = project_snapshot(method, parameters, input$caption %||% "", digits_to_text(digit_settings()), size,
      data = saved$data, data_name = if (with_data) current_file()$name else NULL, prep = saved$prep))
  }
  output$download_project <- downloadHandler(
    filename = function() paste0("WijaiKrub-project-", format(Sys.Date(), "%Y%m%d"), ".wijai"),
    contentType = "application/octet-stream",
    content = function(file) {
      req(authorized(), current_file())
      saved <- current_snapshot(TRUE)
      project_write(file, saved$snapshot, saved$data)
    })
  output$download_template <- downloadHandler(
    filename = function() paste0("WijaiKrub-template-", selected_method(), ".wijai-template"),
    contentType = "application/json",
    content = function(file) {
      req(authorized())
      project_write(file, current_snapshot(FALSE)$snapshot, NULL)
    })
  output$download_pdf <- downloadHandler(
    filename = function() paste0("WijaiKrub-report-", format(Sys.Date(), "%Y%m%d"), ".pdf"),
    contentType = "application/pdf",
    content = function(file) {
      req(authorized())
      result <- analysis_result()
      req(result)
      if (identical(result$method, "penalty")) result$plot_size <- penalty_size()
      write_pdf_report(result, result$caption %||% "", file,
        settings = project_describe_parameters(result$parameters))
    })

  observeEvent(input$project_file, {
    req(authorized())
    info <- input$project_file
    tryCatch({
      opened <- project_read(info$datapath)
      meta <- opened$meta
      if (!is.null(opened$data_path)) {
        data <- project_read_data(opened$data_path, meta$columns)
        if (!nrow(data) || !ncol(data)) stop("ไฟล์โครงการไม่มีข้อมูล", call. = FALSE)
        # Settings that do not fit the data must stop the opening here, before anything on screen changes.
        apply_data_prep(data, meta$prep)
        data_prep(meta$prep)
        project_data(list(project_prep = meta$prep, name = meta$data_name, size = file.size(opened$data_path), type = "text/csv",
          datapath = opened$data_path, project_classes = meta$columns))
      } else {
        if (is.null(current_file())) stop("แม่แบบนี้ใช้กับชุดข้อมูลที่นำเข้าแล้ว กรุณานำเข้าข้อมูลก่อน", call. = FALSE)
        missing_columns <- project_missing_columns(meta$method, meta$parameters, names(uploaded_data()))
        if (length(missing_columns)) stop("ชุดข้อมูลปัจจุบันไม่มีคอลัมน์ที่แม่แบบระบุ: ",
          paste(missing_columns, collapse = ", "), call. = FALSE)
      }
      if (length(meta$digits)) digit_settings(digits_from_text(meta$digits))
      choose_method(meta$method)
      if (!nzchar(meta$method)) {
        updateTextInput(session, "caption", value = meta$caption)
        showNotification("เปิดโครงการแล้ว เลือกวิธีวิเคราะห์ได้เลย", type = "message", duration = 5)
        return()
      }
      remember_factorial_choice(meta$method, meta$parameters)
      updateTextInput(session, "caption", value = meta$caption)
      restore_settings(project_inputs(meta$method, meta$parameters, if (length(meta$plot_size)) meta$plot_size))
      showNotification(paste0("เปิด", if (is.null(opened$data_path)) "แม่แบบ" else "โครงการ", "แล้ว: ",
        METHOD_LABELS[[meta$method]]), type = "message", duration = 5)
    }, error = function(error) showNotification(conditionMessage(error), type = "error", duration = 10))
  })

  # ---- Examples with an interpretation ----
  example_data_open <- function() is_example_name(current_file()$name)
  example_ready <- reactiveVal("")      # the example that has been shown with its own settings
  example_opening <- reactiveVal("")    # the example whose settings are being filled in
  example_edited <- function() !identical(data_prep(), empty_data_prep())

  fill_example <- function(method) {
    example <- EXAMPLE_SETTINGS[[method]]
    example_ready("")
    example_opening(method)
    choose_method(method, pin_existing = FALSE)
    remember_factorial_choice(method, example$parameters)
    updateTextInput(session, "caption", value = example$caption)
    restore_settings(project_inputs(method, example$parameters))
  }
  open_example <- function(method) {
    removeModal()
    # A copy under a new name, so that opening the same example again also counts as new data.
    data_prep(empty_data_prep())
    copy <- tempfile("example-", fileext = ".csv")
    file.copy(example_path(method), copy)
    project_data(list(name = example_file_name(method), size = file.size(copy), type = "text/csv", datapath = copy))
    fill_example(method)
    session$sendCustomMessage("example-opened", list())
  }
  known_example <- function(method) length(method) == 1L && method %in% names(EXAMPLE_SETTINGS)

  observeEvent(input$open_examples, {
    req(authorized())
    showModal(modalDialog(title = "ตัวอย่างพร้อมคำแปลผล", example_gallery(selected_method()), size = "l", easyClose = TRUE,
      footer = modalButton("ปิด")))
  })
  observeEvent(input$open_example, {
    req(authorized(), known_example(input$open_example))
    method <- input$open_example
    # Only an example that was not edited, with nothing kept in the report, is replaced without asking.
    if (is.null(current_file()) || (example_data_open() && !example_edited() && !length(report_feed()))) return(open_example(method))
    showModal(modalDialog(title = "แทนที่ข้อมูลที่เปิดอยู่?",
      p("ตัวอย่างนี้จะแทนที่ ", strong(current_file()$name), " และล้างผลวิเคราะห์กับรายงานสะสมในหน้านี้"),
      p("ไฟล์ต้นฉบับในเครื่องของคุณไม่เปลี่ยน ถ้าต้องการเก็บงานไว้ ให้กดยกเลิกแล้วบันทึกโครงการก่อน"),
      footer = tagList(modalButton("ยกเลิก"),
        tags$button(type = "button", class = "btn btn-primary", `data-confirm-example` = method, "เปิดตัวอย่าง"))))
  })
  observeEvent(input$confirm_example, {
    req(authorized(), known_example(input$confirm_example))
    open_example(input$confirm_example)
  })
  observeEvent(input$restore_example, {
    req(authorized(), known_example(input$restore_example))
    method <- input$restore_example
    if (!identical(current_file()$name, example_file_name(method))) return()
    if (example_edited()) push_prep(empty_data_prep())
    fill_example(method)
  })
  observeEvent(current_file(), if (!example_data_open()) { example_ready(""); example_opening("") }, ignoreNULL = FALSE)

  example_state <- reactive({
    method <- selected_method()
    if (!identical(current_file()$name, example_file_name(method))) return("other")
    result <- analysis_result()
    if (!is.null(result) && identical(result$method, method) && !example_edited() &&
        example_matches(method, result$parameters, names(result$input_data))) return("match")
    if (identical(example_opening(), method)) "opening" else if (identical(example_ready(), method)) "changed" else "other"
  })
  observe({
    req(nzchar(selected_method()))
    if (identical(example_state(), "match")) { example_ready(selected_method()); example_opening("") }
  })
  output$guide_content <- renderUI({
    req(authorized())
    if (!nzchar(selected_method())) return(div(class = "setup-empty",
      "เลือกวิธีวิเคราะห์เพื่อดูวิธีอ่านผล หรือเปิดตัวอย่างที่มีข้อมูลและคำแปลผลพร้อมใช้",
      div(class = "setup-example", tags$button(type = "button", class = "btn btn-quiet", `data-quick-click` = "open_examples", "ดูตัวอย่างทั้งหมด"))))
    example_guide(selected_method(), example_state(), !identical(digit_settings(), WIJAIKRUB_DIGIT_DEFAULTS))
  })

  # Keep lightweight status outputs current while panes or menus are hidden.
  for (id in c("upload_controls", "analysis_name", "selected_method_title", "file_status",
               "workspace_status", "result_status", "data_dimensions",
               "preview_empty", "preview_table", "report_content", "r_content", "guide_content")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
  # Download links live in drop-down menus that are hidden until opened. Shiny skips hidden outputs,
  # so without this they would never receive their URL and the menu items would do nothing.
  for (id in c("download_data", "download_docx", "download_pdf", "download_bundle", "download_project",
               "download_template", "download_raw", "download_code")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

}

server <- function(input, output, session) {
  device_allowed <- reactive(isTRUE(input$device_allowed))
  output$app_shell <- renderUI({
    req(device_allowed())
    tagList(
      conditionalPanel(condition = "!output.about_visible", uiOutput("page")),
      conditionalPanel(condition = "output.about_visible", uiOutput("about_content"))
    )
  })
  analysis_server(input, output, session, authorized = device_allowed)
}

shinyApp(ui, server)
