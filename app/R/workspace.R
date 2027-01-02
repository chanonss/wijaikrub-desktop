# Stable workspace shell. Data bindings live in nested outputs so changing a
# method or tab never destroys the upload control or the two-column layout.
# SPSS-style menu bar: top-level drop-down menus with icon + label items.
# Element ids (choose_*, download_*, reset_analysis, show_about_analysis) are
# unchanged so server logic and exports keep working.
# Flaticon UIcons (Regular Straight), shipped as www/icons/<name>.svg and drawn as a CSS mask
# so they follow the text colour in every theme.
ui_icon <- function(name) span(class = "ui-icon", `aria-hidden` = "true", style = sprintf("--icon:url(icons/%s.svg)", name))
menu_label <- function(glyph, label, key = NULL) {
  tagList(span(class = "menu-glyph", `aria-hidden` = "true", ui_icon(glyph)),
    span(class = "menu-text", label),
    if (!is.null(key)) span(class = "menu-key", key))
}
menu_action <- function(id, label, glyph, ...) {
  actionButton(id, label = menu_label(glyph, label), class = "menu-item", role = "menuitem", ...)
}
menu_download <- function(id, label, glyph) {
  downloadButton(id, label = menu_label(glyph, label), class = "menu-item", role = "menuitem", icon = NULL)
}
menu_method <- function(id, label) {
  actionButton(paste0("choose_", id),
    tagList(span(class = "menu-glyph", `aria-hidden` = "true", method_svg_icon(id)),
      span(class = "menu-text", label), span(class = "menu-check", `aria-hidden` = "true", ui_icon("check"))),
    class = "menu-item ribbon-method", role = "menuitemradio", `data-method` = id)
}
# A radio-style item whose checked state is driven by workspace.js through the given data attribute.
menu_choice <- function(attribute, value, label, glyph, checked = FALSE) {
  args <- list(type = "button", class = "menu-item", role = "menuitemradio",
    `aria-checked` = if (checked) "true" else "false")
  args[[attribute]] <- value
  do.call(tags$button, c(args, list(tagList(
    span(class = "menu-glyph", `aria-hidden` = "true", ui_icon(glyph)), span(class = "menu-text", label),
    span(class = "menu-check", `aria-hidden` = "true", ui_icon("check"))))))
}
menu_submenu <- function(label, glyph, ...) {
  div(class = "menu-sub",
    tags$button(type = "button", class = "menu-item menu-has-sub", role = "menuitem",
      `aria-haspopup` = "true", `aria-expanded` = "false",
      menu_label(glyph, label), span(class = "menu-arrow", `aria-hidden` = "true", ui_icon("angle-small-right"))),
    div(class = "menu-panel menu-submenu", role = "menu", hidden = NA, ...))
}
menu_top <- function(id, label, glyph, ...) {
  div(class = "menu", `data-menu` = id,
    tags$button(id = paste0("menu-", id, "-trigger"), type = "button", class = "menu-trigger",
      role = "menuitem", `aria-haspopup` = "true", `aria-expanded` = "false",
      span(class = "menu-glyph", `aria-hidden` = "true", ui_icon(glyph)), span(label)),
    div(class = "menu-panel", role = "menu", `aria-labelledby` = paste0("menu-", id, "-trigger"), hidden = NA, ...))
}
# Numbers line up on the right so rows can be compared; wording stays on the left.
# A column counts as numeric when every filled cell is a number, "mean ± S.D.",
# a p-value such as "< 0.001*", a pair of degrees of freedom "4, 235", or a letter grouping (a, ab). The first column names the rows.
REPORT_NUMBER_PATTERN <- paste0(
  "^(?:[<>\u2264\u2265]?\\s*[-+\u2212]?[0-9][0-9.,]*\\s*%?(?:,\\s[0-9]+)?",
  "(?:\\s*\u00b1\\s*[0-9][0-9.,]*)?(?:\\s*\\([0-9][0-9.,]*%?\\))?",
  "\\s*(?:ns|\u207f\u02e2|[a-h\u1d43\u1d47\u1d9c\u1d48\u1d49\u1da0\u1d4d\u02b0]{1,8})?\\s*[*]*|[a-h]{1,8})$")
report_numeric_columns <- function(data) {
  vapply(seq_along(data), function(index) {
    if (index == 1L) return(FALSE)
    if (identical(names(data)[index], "กลุ่ม")) return(TRUE)  # letter groups beyond "h" too
    values <- trimws(as.character(data[[index]]))
    values <- values[!is.na(values) & nzchar(values)]
    # A dash marks a cell that has no number (the diagonal of a matrix), not wording.
    dash <- values %in% c("-", "\u2013", "\u2014")
    length(values) > 0L && all(dash | grepl(REPORT_NUMBER_PATTERN, values, perl = TRUE))
  }, logical(1))
}
report_column_defs <- function(data) {
  numeric <- report_numeric_columns(data)
  Filter(function(def) length(def$targets) > 0L, list(
    list(className = "dt-right", targets = as.list(which(numeric) - 1L)),
    list(className = "dt-left", targets = as.list(which(!numeric) - 1L))))
}
# A plain HTML table (no sorting needed) for reports made of several small tables.
report_html_table <- function(data) {
  numeric <- report_numeric_columns(data)
  cell_class <- function(index) if (numeric[index]) "num"
  header <- tags$tr(lapply(seq_along(data), function(index) tags$th(class = cell_class(index), names(data)[index])))
  rows <- lapply(seq_len(nrow(data)), function(i) tags$tr(lapply(seq_along(data), function(index) {
    tags$td(class = cell_class(index), as.character(data[[index]][i]))
  })))
  div(class = "report-html-wrap", tags$table(class = "report-html-table", tags$thead(header), tags$tbody(rows)))
}
# Give one panel the whole window (the other is hidden); the same button restores it.
focus_button <- function(side) {
  tags$button(type = "button", class = "pane-focus", `data-focus` = side, `aria-pressed` = "false",
    title = "ขยายแผงนี้เต็มพื้นที่", `aria-label` = "ขยายแผงนี้เต็มพื้นที่", ui_icon("expand"))
}
# Grouped dropdown button inside a ribbon capsule with unique icon + "∨" chevron
capsule_group_menu <- function(id, label, glyph, hue, ...) {
  div(class = "menu krub-drop", `data-menu` = paste0("group-", id),
    tags$button(id = paste0("menu-group-", id, "-trigger"), type = "button",
      class = "menu-trigger krub-cap-btn", role = "menuitem", `aria-haspopup` = "true", `aria-expanded` = "false",
      span(class = paste("krub-cap-icon", hue), `aria-hidden` = "true", ui_icon(glyph)),
      span(label),
      span(class = "krub-chevron", `aria-hidden` = "true", "\u2228")),
    div(class = "menu-panel krub-drop-panel", role = "menu", hidden = NA, ...))
}
# Submenu method item with its own unique Tabler icon
drop_method <- function(id, label, glyph, hue) {
  actionButton(paste0("choose_", id),
    tagList(
      span(class = paste("menu-glyph", hue), `aria-hidden` = "true", ui_icon(glyph)),
      span(class = "menu-text", label),
      span(class = "menu-check", `aria-hidden` = "true", ui_icon("check"))),
    class = "menu-item ribbon-method", role = "menuitemradio", `data-method` = id)
}
workspace_ui <- function() {
  div(id = "analysis-workspace", class = "analysis-workspace",
    # ROW 1: KrubOffice One-Bar Top Chrome (40px, Light only)
    tags$header(class = "krub-one-bar",
      div(class = "krub-bar-left",
        tags$nav(class = "menubar krub-file-nav", role = "menubar", `aria-label` = "เมนูไฟล์",
          menu_top("file", "ไฟล์", "file",
            tags$button(type = "button", class = "menu-item", role = "menuitem", `data-workspace-import` = "true",
              menu_label("upload", "นำเข้าข้อมูล…")),
            tags$button(type = "button", class = "menu-item", role = "menuitem", `data-project-open` = "true",
              menu_label("folder", "เปิดโครงการหรือแม่แบบ…")),
            tags$button(type = "button", class = "menu-item", role = "menuitem", `data-quick-click` = "open_examples",
              menu_label("book-alt", "เปิดตัวอย่าง…")),
            menu_download("download_project", "บันทึกโครงการ (.wijai)", "save"),
            menu_download("download_template", "บันทึกการตั้งค่าเป็นแม่แบบ", "layers"),
            div(class = "menu-sep", role = "separator"),
            menu_action("show_about_analysis", "เกี่ยวกับ WijaiKrub", "info"))),
        tags$button(type = "button", class = "krub-icon-btn krub-hue-blue", `data-quick-click` = "download_project", title = "บันทึกโครงการ (.wijai)", `aria-label` = "บันทึกโครงการ", ui_icon("save")),
        tags$button(type = "button", class = "krub-icon-btn", `data-quick-click` = "reset_analysis", title = "เริ่มใหม่", `aria-label` = "เริ่มใหม่", ui_icon("refresh"))),
      tags$nav(class = "krub-tab-strip", role = "tablist", `aria-label` = "แถบเครื่องมือหลัก",
        tags$button(type = "button", class = "krub-tab", role = "tab", `aria-selected` = "false", `data-ribbon-tab` = "home",
          span(class = "krub-tab-num", "1"), span("หน้าแรก")),
        tags$button(type = "button", class = "krub-tab", role = "tab", `aria-selected` = "false", `data-ribbon-tab` = "variables",
          span(class = "krub-tab-num", "2"), span("ตัวแปรและข้อมูล")),
        tags$button(type = "button", class = "krub-tab is-active", role = "tab", `aria-selected` = "true", `data-ribbon-tab` = "analyze",
          span(class = "krub-tab-num", "3"), span("วิเคราะห์")),
        tags$button(type = "button", class = "krub-tab", role = "tab", `aria-selected` = "false", `data-ribbon-tab` = "plots",
          span(class = "krub-tab-num", "4"), span("แผนภาพ")),
        tags$button(type = "button", class = "krub-tab", role = "tab", `aria-selected` = "false", `data-ribbon-tab` = "export",
          span(class = "krub-tab-num", "5"), span("ส่งออก")),
        tags$button(type = "button", class = "krub-tab", role = "tab", `aria-selected` = "false", `data-ribbon-tab` = "view",
          span(class = "krub-tab-num", "6"), span("มุมมอง"))),
      # The open file sits in the middle of the free space, as in the other KrubOffice apps.
      div(class = "krub-bar-middle",
        div(class = "krub-file-pill", title = "ไฟล์ข้อมูลที่เปิดอยู่",
          span(class = "krub-pill-dot"),
          textOutput("file_pill_name", inline = TRUE))),
      div(class = "krub-bar-right",
        tags$button(type = "button", class = "krub-icon-btn", `data-focus` = "right", title = "ซ่อน/แสดงแผงด้านซ้าย", `aria-label` = "ซ่อน/แสดงแผงด้านซ้าย", ui_icon("layout-fluid")),
        tags$img(class = "krub-app-mark", src = www_asset("wijaikrub-mark.png"), alt = "WijaiKrub", title = "WijaiKrub — วิจัยครับ"))),

    # ROW 2: One-Line Floating Capsule Ribbon (52px, switches per numbered tab)
    tags$section(class = "krub-capsule-ribbon", `aria-label` = "แถบเครื่องมือ",
      # TAB 1: หน้าแรก
      div(class = "krub-capsule", `data-ribbon-group` = "home", hidden = NA,
        tags$button(type = "button", class = "krub-cap-btn", `data-workspace-import` = "true",
          span(class = "krub-cap-icon krub-hue-blue", ui_icon("upload")), span("นำเข้าข้อมูล")),
        tags$button(type = "button", class = "krub-cap-btn", `data-project-open` = "true",
          span(class = "krub-cap-icon krub-hue-gold", ui_icon("folder")), span("เปิดโครงการ")),
        tags$button(type = "button", class = "krub-cap-btn", `data-quick-click` = "download_project",
          span(class = "krub-cap-icon krub-hue-blue", ui_icon("save")), span("บันทึก .wijai")),
        actionButton("open_examples",
          tagList(span(class = "krub-cap-icon krub-hue-green", ui_icon("book-alt")), span("ตัวอย่าง")),
          class = "krub-cap-btn")),
      div(class = "krub-capsule", `data-ribbon-group` = "home", hidden = NA,
        actionButton("open_digits",
          tagList(span(class = "krub-cap-icon krub-hue-purple", ui_icon("calculator")), span("ตำแหน่งทศนิยม…")),
          class = "krub-cap-btn"),
        actionButton("reset_analysis",
          tagList(span(class = "krub-cap-icon krub-hue-red", ui_icon("refresh")), span("เริ่มใหม่")),
          class = "krub-cap-btn")),
      div(class = "krub-capsule", `data-ribbon-group` = "home", hidden = NA,
        tags$button(type = "button", class = "krub-cap-btn", `data-quick-click` = "download_docx",
          span(class = "krub-cap-icon krub-hue-blue", ui_icon("document-signed")), span("รายงาน Word")),
        tags$button(type = "button", class = "krub-cap-btn", `data-quick-click` = "download_pdf",
          span(class = "krub-cap-icon krub-hue-red", ui_icon("document")), span("รายงาน PDF"))),

      # TAB 2: ตัวแปรและข้อมูล (jamovi-inspired Variables & Data tools)
      div(class = "krub-capsule", `data-ribbon-group` = "variables", hidden = NA,
        actionButton("open_var_setup",
          tagList(span(class = "krub-cap-icon krub-hue-purple", ui_icon("settings-sliders")), span("ตั้งค่าตัวแปร")),
          class = "krub-cap-btn", `data-open-left-tab` = "variables"),
        actionButton("open_var_compute",
          tagList(span(class = "krub-cap-icon krub-hue-blue", ui_icon("calculator")), span("คำนวณตัวแปร")),
          class = "krub-cap-btn"),
        actionButton("open_var_transform",
          tagList(span(class = "krub-cap-icon krub-hue-teal", ui_icon("m-paired")), span("แปลงค่า / จัดกลุ่ม")),
          class = "krub-cap-btn")),
      div(class = "krub-capsule", `data-ribbon-group` = "variables", hidden = NA,
        actionButton("open_row_filter",
          tagList(span(class = "krub-cap-icon krub-hue-orange", ui_icon("filter")), span("ตัวกรองแถว")),
          class = "krub-cap-btn"),
        tags$button(type = "button", class = "krub-cap-btn", `data-open-left-tab` = "variables",
          span(class = "krub-cap-icon krub-hue-purple", ui_icon("list")), span("รายการตัวแปร")),
        tags$button(type = "button", class = "krub-cap-btn", `data-open-left-tab` = "preview",
          span(class = "krub-cap-icon krub-hue-green", ui_icon("grid")), span("ตารางข้อมูล"))),
      div(class = "krub-capsule", `data-ribbon-group` = "variables", hidden = NA,
        actionButton("undo_data_prep",
          tagList(span(class = "krub-cap-icon", ui_icon("undo")), span("เลิกทำ")),
          class = "krub-cap-btn"),
        tags$button(type = "button", class = "krub-cap-btn", `data-quick-click` = "download_data",
          span(class = "krub-cap-icon krub-hue-blue", ui_icon("download")), span("บันทึก .csv"))),

      # TAB 3: วิเคราะห์ (grouped method icons with ∨ submenu chevron; unique Tabler icon per method)
      div(class = "krub-capsule", `data-ribbon-group` = "analyze",
        capsule_group_menu("desc", "สถิติเชิงพรรณนา", "stats", "krub-hue-teal",
          drop_method("descriptive", "Descriptives", "m-descriptive", "krub-hue-teal"),
          drop_method("frequency", "Frequencies", "m-frequency", "krub-hue-green")),
        capsule_group_menu("ttest", "t-tests", "scale", "krub-hue-blue",
          drop_method("one_sample", "One-sample t-test", "m-one-sample", "krub-hue-blue"),
          drop_method("independent", "Independent t-test", "m-independent", "krub-hue-blue"),
          drop_method("paired", "Paired t-test", "m-paired", "krub-hue-blue")),
        capsule_group_menu("anova", "ANOVA", "chart-tree", "krub-hue-purple",
          drop_method("anova", "One-way ANOVA", "m-anova", "krub-hue-purple"),
          drop_method("rcbd", "RCBD ANOVA", "m-rcbd", "krub-hue-purple"),
          drop_method("twoway", "Two-way (Factorial)", "m-twoway", "krub-hue-purple"),
          drop_method("factorial", "Factorial ANOVA (หลายปัจจัย)", "m-factorial", "krub-hue-purple")),
        capsule_group_menu("nonparametric", "นอนพาราเมตริก", "m-frequency", "krub-hue-blue",
          drop_method("mann_whitney", "Mann-Whitney U · 2 กลุ่มอิสระ", "m-independent", "krub-hue-blue"),
          drop_method("wilcoxon", "Wilcoxon signed-rank · วัดซ้ำ 2 ครั้ง", "m-paired", "krub-hue-blue"),
          drop_method("kruskal", "Kruskal-Wallis · 3 กลุ่มขึ้นไป", "m-anova", "krub-hue-blue"),
          drop_method("friedman", "Friedman · วัดซ้ำ 3 ครั้งขึ้นไป", "m-rcbd", "krub-hue-blue")),
        capsule_group_menu("crosstab", "ไคสแควร์", "grid", "krub-hue-green",
          drop_method("crosstab", "ตารางไขว้และไคสแควร์ (Crosstabs, χ², Fisher's exact)", "grid", "krub-hue-green")),
        capsule_group_menu("corr", "สหสัมพันธ์และถดถอย", "m-correlation", "krub-hue-rose",
          drop_method("correlation", "Correlation Matrix", "m-correlation", "krub-hue-rose"),
          drop_method("regression", "Linear Regression (ถดถอยเชิงเส้น)", "m-plot-scatter", "krub-hue-rose")),
        capsule_group_menu("scale", "ความเชื่อมั่น", "m-reliability", "krub-hue-gold",
          drop_method("reliability", "Reliability (Cronbach's α)", "m-reliability", "krub-hue-gold")),
        capsule_group_menu("components", "องค์ประกอบ", "m-pca", "krub-hue-green",
          drop_method("pca", "Principal Component Analysis (PCA)", "m-pca", "krub-hue-green")),
        capsule_group_menu("sensory", "วิเคราะห์ทางประสาทสัมผัส", "layers", "krub-hue-orange",
          drop_method("penalty", "Penalty analysis (JAR)", "m-penalty", "krub-hue-orange"))),

      # TAB 4: แผนภาพ (jamovi Plots tab: Bar, Box, Histogram, Scatter, Line)
      div(class = "krub-capsule", `data-ribbon-group` = "plots", hidden = NA,
        actionButton("choose_plot_bar",
          tagList(span(class = "krub-cap-icon krub-hue-rose", ui_icon("m-plot-bar")), span("Bar Plot")),
          class = "krub-cap-btn ribbon-method", `data-method` = "plot_bar"),
        actionButton("choose_plot_box",
          tagList(span(class = "krub-cap-icon krub-hue-green", ui_icon("m-plot-box")), span("Box Plot")),
          class = "krub-cap-btn ribbon-method", `data-method` = "plot_box"),
        actionButton("choose_plot_hist",
          tagList(span(class = "krub-cap-icon krub-hue-orange", ui_icon("m-plot-hist")), span("Histogram")),
          class = "krub-cap-btn ribbon-method", `data-method` = "plot_hist"),
        actionButton("choose_plot_scatter",
          tagList(span(class = "krub-cap-icon krub-hue-purple", ui_icon("m-plot-scatter")), span("Scatter Plot")),
          class = "krub-cap-btn ribbon-method", `data-method` = "plot_scatter"),
        actionButton("choose_plot_line",
          tagList(span(class = "krub-cap-icon krub-hue-blue", ui_icon("m-plot-line")), span("Line Plot")),
          class = "krub-cap-btn ribbon-method", `data-method` = "plot_line")),

      # TAB 5: ส่งออก
      div(class = "krub-capsule", `data-ribbon-group` = "export", hidden = NA,
        downloadButton("download_docx",
          tagList(span(class = "krub-cap-icon krub-hue-blue", ui_icon("document-signed")), span("รายงาน Word (.docx)")),
          class = "krub-cap-btn", icon = NULL),
        downloadButton("download_pdf",
          tagList(span(class = "krub-cap-icon krub-hue-red", ui_icon("document")), span("รายงาน PDF")),
          class = "krub-cap-btn", icon = NULL)),
      div(class = "krub-capsule", `data-ribbon-group` = "export", hidden = NA,
        downloadButton("download_data",
          tagList(span(class = "krub-cap-icon krub-hue-teal", ui_icon("download")), span("บันทึกข้อมูล .csv")),
          class = "krub-cap-btn", icon = NULL),
        downloadButton("download_bundle",
          tagList(span(class = "krub-cap-icon krub-hue-gold", ui_icon("folder")), span("ชุดวิเคราะห์ (.zip)")),
          class = "krub-cap-btn", icon = NULL)),

      # TAB 4: มุมมอง
      div(class = "krub-capsule", `data-ribbon-group` = "view", hidden = NA,
        tags$button(type = "button", class = "krub-cap-btn", `data-focus` = "right",
          span(class = "krub-cap-icon krub-hue-purple", ui_icon("layout-fluid")), span("ซ่อน/แสดงแผงซ้าย")),
        tags$button(type = "button", class = "krub-cap-btn", `data-focus` = "left",
          span(class = "krub-cap-icon krub-hue-blue", ui_icon("expand")), span("ขยายแผงซ้าย")),
        tags$button(type = "button", class = "krub-cap-btn", `data-reset-layout` = "true",
          span(class = "krub-cap-icon krub-hue-teal", ui_icon("compress-alt")), span("คืนความกว้าง 50/50"))),
      div(class = "krub-capsule", `data-ribbon-group` = "view", hidden = NA,
        tags$button(type = "button", class = "krub-cap-btn", role = "menuitemcheckbox", `aria-checked` = "true", `data-pref` = "autoPreview",
          span(class = "krub-cap-icon krub-hue-green", ui_icon("check")), span("เปิดแผงข้อมูลหลังนำเข้า")))),
    div(class = "workspace-panes", id = "workspace-panes",
      div(class = "workspace-column", id = "workspace-left",
        div(class = "workspace-panel-tabs", role = "tablist", `aria-label` = "แผงซ้าย",
          tags$button(id = "workspace-settings-tab", type = "button", class = "workspace-panel-tab is-active",
            role = "tab", `data-workspace-tab` = "settings", `data-workspace-side` = "left",
            `aria-selected` = "true", `aria-controls` = "settings-pane",
            span(class = "krub-tab-icon krub-hue-purple", `aria-hidden` = "true", ui_icon("settings-sliders")),
            span("ตั้งค่าการวิเคราะห์")),
          tags$button(id = "workspace-variables-tab", type = "button", class = "workspace-panel-tab",
            role = "tab", `data-workspace-tab` = "variables", `data-workspace-side` = "left",
            `aria-selected` = "false", `aria-controls` = "variables-pane",
            span(class = "krub-tab-icon krub-hue-purple", `aria-hidden` = "true", ui_icon("list")),
            span("ตัวแปร")),
          tags$button(id = "workspace-preview-tab", type = "button", class = "workspace-panel-tab",
            role = "tab", `data-workspace-tab` = "preview", `data-workspace-side` = "left",
            `aria-selected` = "false", `aria-controls` = "preview-pane",
            span(class = "krub-tab-icon krub-hue-teal", `aria-hidden` = "true", ui_icon("grid")),
            span("ข้อมูล")),
          focus_button("left")),
        tags$section(class = "workspace-pane settings-pane", id = "settings-pane", role = "tabpanel",
          `aria-labelledby` = "workspace-settings-tab",
          div(class = "workspace-pane-body settings-body",
            div(style = "display:none", `aria-hidden` = "true", uiOutput("upload_controls")),
            div(class = "krub-settings-head",
              div(class = "settings-method-title", uiOutput("selected_method_title")),
              uiOutput("file_status")),
            uiOutput("method_controls"),
            div(class = "krub-privacy-foot", role = "note",
              "ประมวลผลบนเครื่องของคุณ 100% · ไม่มีการส่งข้อมูลออกนอกเครื่อง")),
          ),
        tags$section(class = "workspace-pane variables-pane", id = "variables-pane", role = "tabpanel",
          `aria-labelledby` = "workspace-variables-tab", hidden = NA,
          div(class = "workspace-pane-body variables-body",
            div(class = "krub-var-layout", uiOutput("variables_panel", class = "krub-var-side"), uiOutput("variable_settings", class = "krub-var-settings")))),
        tags$section(class = "workspace-pane preview-pane", id = "preview-pane", role = "tabpanel",
          `aria-labelledby` = "workspace-preview-tab", hidden = NA,
          div(class = "workspace-pane-body preview-body",
            div(class = "workspace-tab-context", textOutput("data_dimensions", inline = TRUE),
              actionButton("preview_reset", "ล้างการเรียงและตัวกรอง", class = "btn-quiet preview-reset")),
            uiOutput("preview_empty"), uiOutput("preview_table")))),
      tags$div(class = "pane-divider vertical", role = "separator", tabindex = "0", `aria-label` = "ปรับความกว้างแผงซ้ายและขวา",
        `aria-orientation` = "vertical", `aria-valuemin` = "30", `aria-valuemax` = "70", `aria-valuenow` = "50",
        `aria-controls` = "workspace-left workspace-right", `data-split` = "columns"),
      div(class = "workspace-column", id = "workspace-right",
        div(class = "workspace-panel-tabs", role = "tablist", `aria-label` = "แผงขวา",
          tags$button(id = "workspace-report-tab", type = "button", class = "workspace-panel-tab is-active",
            role = "tab", `data-workspace-tab` = "report", `data-workspace-side` = "right",
            `aria-selected` = "true", `aria-controls` = "report-pane",
            span(class = "krub-tab-icon krub-hue-purple", `aria-hidden` = "true", ui_icon("document")),
            span("รายงาน")),
          tags$button(id = "workspace-r-tab", type = "button", class = "workspace-panel-tab",
            role = "tab", `data-workspace-tab` = "r", `data-workspace-side` = "right",
            `aria-selected` = "false", `aria-controls` = "r-pane",
            span(class = "krub-tab-icon krub-hue-blue", `aria-hidden` = "true", ui_icon("code")),
            span("R code & output")),
          tags$button(id = "workspace-guide-tab", type = "button", class = "workspace-panel-tab",
            role = "tab", `data-workspace-tab` = "guide", `data-workspace-side` = "right",
            `aria-selected` = "false", `aria-controls` = "guide-pane",
            span(class = "krub-tab-icon krub-hue-green", `aria-hidden` = "true", ui_icon("book-alt")),
            span("การแปลผล")),
          focus_button("right")),
        tags$section(class = "workspace-pane report-pane", id = "report-pane", role = "tabpanel",
          `aria-labelledby` = "workspace-report-tab",
          div(class = "workspace-pane-body report-body",
            div(class = "workspace-tab-context", uiOutput("result_status", inline = TRUE)),
            div(class = "report-caption-editor",
              strong("ตารางที่ 1"),
              tags$label(`for` = "caption", class = "sr-only", "ชื่อตาราง"),
              textInput("caption", NULL, placeholder = "กรอกชื่อตาราง"),
              tags$button(id = "caption-edit-toggle", type = "button", class = "btn caption-edit-toggle",
                `aria-controls` = "caption", `aria-label` = "ยืนยันชื่อตาราง", "Done")),
            uiOutput("report_content"),
            tags$section(class = "workspace-methodology", `aria-labelledby` = "methodology-heading",
              h3(id = "methodology-heading", "ข้อความสำหรับระเบียบวิธีวิจัย"), uiOutput("methodology_text")))),
        tags$section(class = "workspace-pane r-pane", id = "r-pane", role = "tabpanel",
          `aria-labelledby` = "workspace-r-tab", hidden = NA,
          div(class = "workspace-pane-body r-body", uiOutput("r_content"))),
        tags$section(class = "workspace-pane guide-pane", id = "guide-pane", role = "tabpanel",
          `aria-labelledby` = "workspace-guide-tab", hidden = NA,
          div(class = "workspace-pane-body guide-body", uiOutput("guide_content"))))),
    # Receives a project/template chosen via File > Open (kept after the data upload control in the DOM).
    div(style = "display:none", `aria-hidden` = "true",
      fileInput("project_file", "โครงการ", accept = c(".wijai", ".wijai-template", ".zip", ".json"))),
    tags$footer(class = "workspace-statusbar", span("WijaiKrub — วิจัยครับ", span(class = "workspace-version", paste("เวอร์ชัน", HET_ANALYTICS_DISPLAY_VERSION)),
        if (APP_IS_BETA) tags$a(class = "workspace-beta", href = "https://bugs.kruboffice.app", target = "_blank", rel = "noopener noreferrer", "รุ่นทดสอบ: แจ้งปัญหา")),
      span("ลากเส้นกลางเพื่อปรับความกว้าง · ใช้ปุ่มลูกศรเมื่อเลือกเส้นแบ่ง"), textOutput("workspace_status", inline = TRUE)))
}

# Native Shiny select inputs hold the values; the visible assignment boxes are
# controlled by variable-picker.js. This keeps normal Shiny reset/binding behavior.
variable_target <- function(id, label, choices, multiple = FALSE) {
  div(class = "variable-target", `data-multiple` = if (multiple) "true" else "false",
    `data-choices` = as.character(jsonlite::toJSON(unname(choices), auto_unbox = FALSE)),
    tags$button(type = "button", class = "variable-assign", `aria-label` = paste("เพิ่ม", label), "→"),
    div(class = "variable-target-content",
      tags$label(id = paste0(id, "-label"), class = "variable-label", label),
      div(class = "variable-values", role = "group", `aria-labelledby` = paste0(id, "-label")),
      div(class = "variable-binding", `aria-hidden` = "true",
        selectInput(id, NULL, choices = character(), selected = character(), multiple = multiple, selectize = FALSE))
    ))
}
variable_type_icon <- function(numeric) {
  if (numeric) {
    tags$svg(class = "variable-type-icon numeric", viewBox = "0 0 24 24", fill = "none",
      stroke = "currentColor", `stroke-width` = "1.8", `stroke-linecap` = "round",
      `stroke-linejoin` = "round", `aria-hidden` = "true",
      tags$path(d = "M3 16.5 16.5 3 21 7.5 7.5 21 3 16.5Z"),
      tags$path(d = "m11 8.5 2 2 M8.5 11l2 2 M6 13.5l2 2"))
  } else {
    tags$svg(class = "variable-type-icon text", viewBox = "0 0 24 24", fill = "none",
      stroke = "currentColor", `stroke-width` = "1.8", `stroke-linecap` = "round",
      `stroke-linejoin` = "round", `aria-hidden` = "true",
      tags$path(d = "M11 3H4a1 1 0 0 0-1 1v7l10 10a2 2 0 0 0 2.8 0l5.2-5.2a2 2 0 0 0 0-2.8L11 3Z"),
      tags$circle(cx = "7.5", cy = "7.5", r = "1"))
  }
}
variable_picker <- function(data, ...) {
  div(class = "variable-picker",
    div(class = "variable-assignment",
      div(class = "variable-source-column",
        span(id = "available-variables-label", class = "variable-label", "ตัวแปรในข้อมูล"),
        div(class = "variable-source", role = "group", `aria-labelledby` = "available-variables-label",
          lapply(names(data), function(name) {
            numeric <- is.numeric(data[[name]])
            tags$button(type = "button", class = "variable-option", `data-variable` = name,
              `aria-pressed` = "false",
              `aria-label` = paste(name, if (numeric) "ข้อมูลตัวเลข" else "ข้อมูลข้อความ"),
              variable_type_icon(numeric), span(name))
          }))),
      div(class = "variable-targets", ...)),
    div(class = "variable-type-legend", role = "note",
      span(variable_type_icon(TRUE), "ตัวเลข"), span(variable_type_icon(FALSE), "ข้อความ"),
      tags$button(type = "button", class = "variable-clear-all", title = "ล้างตัวแปรทั้งหมดที่เลือกไว้",
        `aria-label` = "ล้างตัวแปรทั้งหมดที่เลือกไว้",
        tags$svg(viewBox = "0 0 24 24", fill = "none", stroke = "currentColor", `stroke-width` = "1.8",
          `stroke-linecap` = "round", `stroke-linejoin` = "round", `aria-hidden` = "true",
          tags$path(d = "M3 6h18 M8 6V4h8v2 M6 6l1 14h10l1-14 M10 10v6 M14 10v6")),
        span("ล้างทั้งหมด"))),
    p(class = "variable-help", role = "status", "เลือกตัวแปรทางซ้าย แล้วกดลูกศรเพื่อเพิ่ม (กดซ้ำเพื่อเพิ่มตัวถัดไป) · กด × เพื่อนำออก"))
}
alternative_control <- function() {
  radioButtons("alternative", "สมมติฐานทางเลือก",
    c("สองทาง (≠)" = "two.sided", "มากกว่า (>)" = "greater", "น้อยกว่า (<)" = "less"))
}
option_box <- function(title, ...) tags$details(class = "krub-opt-box", tags$summary(title), div(class = "krub-opt-body", ...))
option_group <- function(title, ...) div(class = "krub-subgroup krub-circle-group", div(class = "krub-subgroup-title", title), ...)
cohens_d_control <- function() option_box("ขนาดอิทธิพล (Effect size)",
  div(class = "krub-circle-group",
    checkboxInput("es_d", "Cohen's d", FALSE),
    conditionalPanel(condition = "input.es_d", div(class = "krub-sub-opts-nested",
      checkboxInput("es_d_label", "แสดงความหมาย (เล็ก / ปานกลาง / ใหญ่)", TRUE)))))
# Off by default, like the effect sizes: a report changes only when the user asks for it.
assumption_control <- function(levene = FALSE) option_box("ตรวจข้อตกลงเบื้องต้น (Assumption checks)",
  div(class = "krub-circle-group",
    checkboxInput("as_shapiro", "การแจกแจงปกติ (Shapiro-Wilk)", FALSE),
    if (levene) checkboxInput("as_levene", "ความแปรปรวนเท่ากัน (Levene)", FALSE),
    checkboxInput("as_qq", "Q-Q plot", FALSE)))
nonparametric_control <- function(effect, posthoc_id = NULL, choices = NULL) tagList(
  if (!is.null(posthoc_id)) option_box("การเปรียบเทียบรายคู่ (Post Hoc)",
    div(class = "krub-subgrid",
      div(class = "krub-subgroup", div(class = "krub-subgroup-title", "วิธีเปรียบเทียบ"),
        radioButtons(posthoc_id, NULL, stats::setNames(names(choices), choices), selected = "none")),
      div(class = "krub-subgroup", div(class = "krub-subgroup-title", "รูปแบบตารางผลลัพธ์"),
        conditionalPanel(condition = sprintf("input.%s && input.%s !== 'none'", posthoc_id, posthoc_id),
          div(class = "krub-circle-group",
            checkboxInput("np_pairs", "ตารางเปรียบเทียบรายคู่", TRUE),
            checkboxInput("np_letters", "ตารางกลุ่มอักษร (a, b, c)", FALSE))),
        conditionalPanel(condition = sprintf("!input.%s || input.%s === 'none'", posthoc_id, posthoc_id),
          p(class = "file-hint", style = "margin:2px 0 0;", "เลือกวิธีเปรียบเทียบทางซ้ายเพื่อเปิดตารางผลลัพธ์"))))),
  option_box("สถิติที่แสดง (Statistics)",
    div(class = "krub-subgrid",
      option_group("สรุปแต่ละกลุ่ม",
        checkboxInput("np_median", "มัธยฐานและ IQR", TRUE),
        checkboxInput("np_mean_rank", "อันดับเฉลี่ย (Mean rank)", TRUE)),
      option_group("ขนาดอิทธิพล", checkboxInput("np_effect", effect, TRUE)))),
  option_box("แผนภาพ (Plot)", div(class = "krub-circle-group", checkboxInput("np_boxplot", "แผนภาพกล่อง", FALSE))))
posthoc_control <- function() {
  tagList(
    tags$details(class = "krub-opt-box",
      tags$summary("การเปรียบเทียบค่าเฉลี่ยรายคู่ (Post Hoc)"),
      div(class = "krub-opt-body",
        div(class = "krub-subgrid",
          div(class = "krub-subgroup",
            div(class = "krub-subgroup-title", "วิธีเปรียบเทียบ"),
            radioButtons("posthoc", NULL,
              c("ไม่เปรียบเทียบ" = "none", "Duncan (DMRT)" = "DMRT", "LSD" = "LSD", "Tukey HSD" = "HSD"),
              selected = "none")),
          div(class = "krub-subgroup",
            div(class = "krub-subgroup-title", "รูปแบบตารางผลลัพธ์"),
            conditionalPanel(condition = "input.posthoc && input.posthoc !== 'none'",
              div(class = "krub-circle-group",
                checkboxInput("anova_posthoc_cld", "ตารางกลุ่มอักษร (a, b, c)", FALSE),
                conditionalPanel(condition = "input.anova_posthoc_cld",
                  div(class = "krub-sub-opts-nested",
                    checkboxInput("anova_require_sig", "แสดงอักษรเฉพาะเมื่อ F มีนัยสำคัญ (p ≤ 0.05)", TRUE),
                    checkboxInput("anova_posthoc_desc", "แสดง N และ S.D. ในตารางกลุ่มอักษร", TRUE))),
                checkboxInput("anova_posthoc_matrix", "ตารางเมทริกซ์เปรียบเทียบรายคู่", FALSE))),
            conditionalPanel(condition = "!input.posthoc || input.posthoc === 'none'",
              p(class = "file-hint", style = "margin:2px 0 0;", "เลือกวิธีเปรียบเทียบทางซ้ายเพื่อเปิดตารางผลลัพธ์")))))),
    option_box("ขนาดอิทธิพล (Effect size)",
      div(class = "krub-circle-group",
        checkboxInput("es_eta", "Eta squared (η²)", FALSE),
        checkboxInput("es_partial_eta", "Partial eta squared (η²p) · สำหรับหลายปัจจัย", FALSE),
        checkboxInput("es_omega", "Omega squared (ω²)", FALSE))),
    tags$details(class = "krub-opt-box",
      tags$summary("ตารางเพิ่มเติมและรายงาน (ไม่บังคับ)"),
      div(class = "krub-opt-body krub-circle-group",
        checkboxInput("anova_report_table", "ตารางสถิติเชิงพรรณนา / รายงาน (Mean ± S.D. พร้อมอักษรกำกับ)", FALSE),
        p(class = "file-hint", "ค่าเริ่มต้นจะแสดงเฉพาะตาราง ANOVA · ติ๊กเลือกเมื่อต้องการตาราง Mean ± S.D. เพิ่มเติมในรายงานและไฟล์ Word/PDF")))
  )
}

# ---- Variable settings panel ----
measure_icon <- function(measure) {
  shape <- switch(measure,
    ordinal = '<path d="M3 25v-6h7v-6h7V7h8v18z"/>',
    continuous = '<path d="M3 19h22M5 15v8M14 15v8M23 15v8M18 11v8"/><circle cx="18" cy="8" r="3"/>',
    id = '<path d="M3 6h22v16H3z"/><circle cx="9" cy="12" r="2.5"/><path d="M6 18h6M16 11h6M16 16h6"/>',
    '<circle cx="8" cy="9" r="4"/><path d="M18 4h7v8h-7zM14 16l6 9H8z"/>')
  HTML(paste0('<svg class="krub-measure-icon" viewBox="0 0 28 28" aria-hidden="true">', shape, '</svg>'))
}
VARIABLE_LEVELS_SHOWN <- 40L
variable_settings_panel <- function(name, bundle, prep, raw, all_levels = FALSE, saved = FALSE) {
  cfg <- variable_settings(prep, bundle, name)
  meta <- bundle$meta[[name]]
  measure <- meta$measure
  values <- variable_source(prep, bundle, raw, name)
  lost <- if (identical(measure, "continuous")) not_numbers(drop_missing(values, cfg$missing)) else 0L
  field <- function(id, kind, label, value, ...) div(class = "krub-vs-field", tags$label(`for` = id, label),
    tags$input(id = id, type = "text", class = "form-control", value = value, `data-var-field` = kind, `data-saved` = value, autocomplete = "off", ...))
  types <- lapply(names(MEASURE_TYPES), function(type) {
    words <- MEASURE_TYPES[[type]]
    tags$button(type = "button", id = paste0("vs_type_", type), class = "krub-vs-type", `data-var-measure` = type,
      `aria-pressed` = if (identical(type, measure)) "true" else "false",
      measure_icon(type), strong(paste0(words[1], " (", words[2], ")")), tags$small(words[3]))
  })
  levels_ui <- if (measure %in% c("nominal", "ordinal")) {
    rows <- variable_levels(values, cfg)
    n <- nrow(rows)
    if (n > VARIABLE_LEVELS_SHOWN && !all_levels) div(class = "krub-vs-many",
      p(paste0("มีค่าต่างกัน ", n, " ค่า ซึ่งมากสำหรับการแบ่งกลุ่ม ตัวแปรนี้อาจเป็นตัวเลขที่วัดได้หรือรหัส")),
      tags$button(type = "button", class = "btn btn-quiet krub-mini-btn", `data-var-all` = "", "แสดงทุกค่า"))
    else if (n) tagList(
      h4(if (measure == "ordinal") "เรียงจากน้อยไปมาก" else "กลุ่มในตัวแปรนี้"),
      div(class = "krub-vs-level krub-vs-level-head", `aria-hidden` = "true", span(), span("ค่าในไฟล์"), span("ป้ายชื่อที่แสดง")),
      lapply(seq_len(n), function(i) {
        value <- rows$value[i]
        fixed <- grepl("=", value, fixed = TRUE)
        div(class = "krub-vs-level", `data-level` = value,
          span(class = "krub-vs-number", i),
          span(class = "krub-vs-value", value, if (!rows$present[i]) tags$small("ไม่มีในข้อมูล")),
          tags$input(id = paste0("vs_label_", i), type = "text", class = "form-control", value = rows$label[i], placeholder = value,
            `data-var-field` = "label", `data-saved` = rows$label[i], `aria-label` = paste("ป้ายชื่อของ", value), autocomplete = "off",
            disabled = if (fixed) NA, title = if (fixed) "ตั้งป้ายชื่อให้ค่าที่มีเครื่องหมาย = ไม่ได้"),
          tags$button(type = "button", id = paste0("vs_up_", i), class = "krub-vs-move", `data-var-move` = "up",
            `aria-label` = paste("เลื่อน", value, "ขึ้น"), disabled = if (i == 1L) NA, "↑"),
          tags$button(type = "button", id = paste0("vs_down_", i), class = "krub-vs-move", `data-var-move` = "down",
            `aria-label` = paste("เลื่อน", value, "ลง"), disabled = if (i == n) NA, "↓"))
      }),
      p(class = "krub-vs-hint", "ตารางและกราฟจะเรียงตามนี้ ค่าที่ใช้ป้ายชื่อเดียวกันจะรวมเป็นกลุ่มเดียว"))
  }
  div(class = "krub-vs", id = "variable-form", `data-variable` = name,
    `data-taken` = as.character(jsonlite::toJSON(reserved_variable_names(prep, bundle, except = name))),
    div(class = "krub-vs-head", h3(id = "vs_title", name),
      span(id = "vs_status", role = "status", if (saved) "บันทึกแล้ว" else "บันทึกให้ทันที")),
    div(class = "krub-vs-body",
      field("vs_name", "name", "ชื่อตัวแปร", name, `aria-describedby` = "vs_name_problem"),
      p(id = "vs_name_problem", class = "krub-vs-warning", role = "alert", hidden = NA),
      if (!is.null(meta$formula)) p(class = "krub-vs-hint", paste("สูตร:", meta$formula)),
      h4(id = "vs_type_title", "ตัวแปรนี้เป็นข้อมูลแบบไหน"),
      div(class = "krub-vs-types", role = "group", `aria-labelledby` = "vs_type_title", types),
      if (lost) p(class = "krub-vs-warning", paste0("มี ", lost, " คำตอบที่ไม่ใช่ตัวเลข จะถูกนับเป็นไม่ได้ตอบ ถ้าไม่ถูกต้องให้เลือกชนิดอื่น")),
      levels_ui,
      tags$details(class = "krub-opt-box krub-vs-more", id = "vs_more", tags$summary("ตั้งค่าเพิ่มเติม"),
        div(field("vs_missing", "missing", "ค่าที่ถือว่าไม่ได้ตอบ (คั่นด้วยจุลภาค)", cfg$missing %||% "", placeholder = "เช่น 99, ไม่ระบุ"),
          field("vs_description", "description", "คำอธิบาย", cfg$description %||% "", placeholder = "เช่น คำถามข้อ 1 ในแบบสอบถาม"),
          tags$button(type = "button", class = "btn btn-quiet krub-vs-delete", `data-var-delete` = "", "ลบตัวแปรนี้"))))
  )
}
