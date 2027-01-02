# Volunteers who advise on the statistical methods and reports, in the order they joined.
# To credit another person, add one line here; the About page lists everyone.
STATISTICAL_ADVISORS <- c(
  "ปาณิก เสนาฤทธิไกร"
)

# Complete live metadata for R and every R package used by WijaiKrub.
about_package_info <- function() {
  purposes <- c(
    stats = "ประมวลผลและวิเคราะห์ทางสถิติพื้นฐาน (t-test, ANOVA)",
    utils = "อ่านข้อมูล CSV และจัดการไฟล์",
    graphics = "สร้างฮิสโตแกรม แผนภาพกล่อง และแผนภาพทางสถิติ",
    shiny = "ระบบส่วนติดต่อผู้ใช้และการโต้ตอบแบบเรียลไทม์",
    DT = "แสดงตารางข้อมูลและตัวกรองแบบโต้ตอบ",
    readxl = "อ่านไฟล์ข้อมูล Microsoft Excel (.xls, .xlsx)",
    readODS = "อ่านไฟล์ข้อมูล OpenDocument Spreadsheet (.ods)",
    epiDisplay = "วิเคราะห์ตารางแจกแจงความถี่และร้อยละ",
    agricolae = "เปรียบเทียบค่าเฉลี่ยหลัง ANOVA (DMRT, LSD, HSD)",
    officer = "สร้างและส่งออกรายงาน Microsoft Word (.docx)",
    flextable = "จัดรูปแบบตารางวิชาการในเอกสาร Word",
    ggplot2 = "สร้างแผนภาพทางสถิติ (Bar, Box, Histogram, Scatter, Line)",
    ragg = "เรนเดอร์ข้อความภาษาไทยและกราฟความละเอียดสูงสำหรับ PDF/PNG",
    zip = "บีบอัดและอ่านไฟล์โครงการ (.wijai) และชุดไฟล์วิเคราะห์ (.zip)",
    jsonlite = "อ่านและบันทึกการตั้งค่าโครงการและแม่แบบ (JSON)"
  )
  data.frame(
    Package = names(purposes),
    Purpose = unname(purposes),
    Version = vapply(names(purposes), function(pkg) {
      if (!requireNamespace(pkg, quietly = TRUE)) return("ไม่ได้ติดตั้ง")
      as.character(utils::packageVersion(pkg))
    }, ""),
    License = vapply(names(purposes), function(pkg) {
      if (!requireNamespace(pkg, quietly = TRUE)) return("-")
      lic <- utils::packageDescription(pkg, fields = "License")
      if (is.na(lic) || !nzchar(lic)) "-" else lic
    }, ""),
    stringsAsFactors = FALSE
  )
}

# Packages used through the ones in about_package_info(), with their own version and licence.
about_other_packages <- function(listed) {
  pkgs <- setdiff(about_dependency_closure(), listed)
  pkgs <- pkgs[order(tolower(pkgs))]
  field <- function(name) vapply(pkgs, function(pkg) {
    x <- utils::packageDescription(pkg)[[name]]
    if (is.null(x) || is.na(x)) "-" else as.character(x)
  }, "", USE.NAMES = FALSE)
  data.frame(Package = pkgs, Version = field("Version"), License = field("License"), stringsAsFactors = FALSE)
}

about_page_ui <- function() {
  packages <- about_package_info()
  others <- about_other_packages(packages$Package)
  # Written by packaging/third-party-licences.R when an installer or app is built.
  has_licence_texts <- file.exists(file.path("www", "third-party-licences.txt"))
  platform_label <- paste0(Sys.info()[["sysname"]], " (", Sys.info()[["machine"]], ")")

  div(class = "krub-about-backdrop",
    div(class = "krub-about-dialog", role = "dialog", `aria-modal` = "true", `aria-labelledby` = "krub-about-title",
      # Title bar
      div(class = "krub-about-titlebar",
        span("เกี่ยวกับ WijaiKrub"),
        actionButton("close_about_top", "×", class = "krub-about-x", title = "ปิด", `aria-label` = "ปิดหน้าต่างเกี่ยวกับ")
      ),

      # Centered App Identity Header (KrubOffice about.rs style)
      div(class = "krub-about-hero",
        tags$img(class = "krub-about-logo", src = www_asset("wijaikrub-mark.png"), alt = "WijaiKrub"),
        h1(id = "krub-about-title", "วิจัยครับ (WijaiKrub)"),
        p(class = "krub-about-tagline", "โปรแกรมวิเคราะห์สถิติสำหรับงานวิจัย ในชุด KrubOffice"),
        span(class = "krub-about-ver-pill", paste0("เวอร์ชัน ", HET_ANALYTICS_DISPLAY_VERSION))
      ),

      # KrubOffice warm-gold segmented control (3 tabs)
      div(class = "krub-about-seg", role = "tablist", `aria-label` = "หมวดหมู่ข้อมูลเกี่ยวกับโปรแกรม",
        tags$button(type = "button", class = "krub-about-tab is-active", role = "tab",
          `aria-selected` = "true", `data-about-tab` = "overview",
          span(class = "krub-tab-icon", `aria-hidden` = "true", ui_icon("info")),
          span("เกี่ยวกับ")),
        tags$button(type = "button", class = "krub-about-tab", role = "tab",
          `aria-selected` = "false", `data-about-tab` = "packages",
          span(class = "krub-tab-icon", `aria-hidden` = "true", ui_icon("code")),
          span("R และแพ็กเกจ")),
        tags$button(type = "button", class = "krub-about-tab", role = "tab",
          `aria-selected` = "false", `data-about-tab` = "licences",
          span(class = "krub-tab-icon", `aria-hidden` = "true", ui_icon("document")),
          span("ลิขสิทธิ์และเครดิต"))
      ),

      # Tab Body
      div(class = "krub-about-body",
        # Tab 1: Overview
        div(class = "krub-about-pane", `data-about-pane` = "overview",
          tags$dl(class = "krub-about-kv",
            tags$dt("เวอร์ชัน"), tags$dd(HET_ANALYTICS_VERSION),
            tags$dt("แพลตฟอร์ม"), tags$dd(platform_label),
            tags$dt("เครื่องมือประมวลผล"), tags$dd(R.version.string),
            tags$dt("ชุดโปรแกรม"), tags$dd("KrubOffice Desktop"),
            tags$dt("ผู้พัฒนา"), tags$dd("ชานนท์ สาระสุข")
          ),
          div(class = "krub-about-section",
            h2("ที่ปรึกษาด้านสถิติ (Statistical Advisors)"),
            p("ขอขอบคุณผู้ที่อาสาช่วยตรวจทานวิธีการทางสถิติและรายงานผลของวิจัยครับ"),
            tags$ul(lapply(STATISTICAL_ADVISORS, tags$li))
          ),
          div(class = "krub-about-section",
            h2("การวิเคราะห์ที่รองรับ"),
            tags$ul(
              tags$li("สถิติเชิงพรรณนาและตารางแจกแจงความถี่ (Descriptives, Frequencies)"),
              tags$li("การทดสอบค่าที (One-sample, Independent-sample และ Paired-sample t-test)"),
              tags$li("การวิเคราะห์ความแปรปรวน One-way, RCBD, Two-way และ Factorial ANOVA ตั้งแต่ 2 ปัจจัยขึ้นไป (Type III SS)"),
              tags$li("การเปรียบเทียบค่าเฉลี่ยรายคู่ด้วย DMRT, LSD และ Tukey HSD"),
              tags$li("ตรวจข้อตกลงเบื้องต้นของ t-test และ ANOVA (Shapiro-Wilk, Levene และ Q-Q plot)"),
              tags$li("ขนาดอิทธิพล (Cohen's d, η², η²p และ ω²)"),
              tags$li("สถิตินอนพาราเมตริก (Mann-Whitney U, Wilcoxon signed-rank, Kruskal-Wallis และ Friedman พร้อมเปรียบเทียบรายคู่)"),
              tags$li("ตารางไขว้และไคสแควร์ (Crosstabs, Pearson χ², Fisher's exact test, Phi และ Cramér's V)"),
              tags$li("การถดถอยเชิงเส้น (Linear Regression: ตัวแปรต้นตัวเลขและกลุ่ม, β, VIF, Shapiro-Wilk, Durbin-Watson และแผนภาพ)"),
              tags$li("เมทริกซ์สหสัมพันธ์ (Correlation Matrix: Pearson's r, Spearman's rho, Kendall's tau-b พร้อมแผนภาพ)"),
              tags$li("ความเชื่อมั่นของแบบวัด (Reliability: Cronbach's α, McDonald's ω, สถิติรายข้อ, ข้อกลับคะแนน และแผนภาพสหสัมพันธ์ระหว่างข้อ)"),
              tags$li("การวิเคราะห์องค์ประกอบหลัก (PCA: หมุนแกน 4 แบบ, parallel analysis, KMO, Bartlett's test, scree plot, biplot และบันทึกคะแนนองค์ประกอบ)"),
              tags$li("แท็บแผนภาพอิสระ (Bar Plot, Box Plot, Histogram, Scatter Plot, Line Plot) ส่งออก PNG 300 dpi และ PDF เวกเตอร์"),
              tags$li("Penalty analysis จากข้อมูล Just-About-Right (JAR) สเกล 3 หรือ 5 ระดับ พร้อม Sign test, Cochran's Q, แผนภาพ mean drop และแผนภูมิแท่งซ้อน"),
              tags$li("ส่งออกรายงาน Word (.docx), PDF, ข้อมูล CSV, สคริปต์ R แบบทำงานอิสระ และไฟล์โครงการ (.wijai)")
            )
          ),
          div(class = "krub-about-section",
            h2("ความเป็นส่วนตัวและข้อควรทราบ"),
            p("การประมวลผลทั้งหมดเกิดขึ้นบนเครื่องคอมพิวเตอร์ของคุณโดยตรง ไม่มีข้อมูลใดถูกส่งออกไปยังเซิร์ฟเวอร์ภายนอก ผู้ใช้ควรตรวจสอบความถูกต้องของข้อมูลและข้อตกลงเบื้องต้นของวิธีทางสถิติก่อนนำผลลัพธ์ไปเผยแพร่")
          )
        ),

        # Tab 2: R & Packages
        div(class = "krub-about-pane", `data-about-pane` = "packages", hidden = NA,
          p(class = "krub-about-note",
            "WijaiKrub ใช้ ", strong("R Statistical Computing Environment"), " (", R.version.string, ") ",
            "และแพ็กเกจโอเพนซอร์สจาก CRAN แพ็กเกจที่โปรแกรมเรียกใช้โดยตรงมีดังนี้:"),
          div(class = "krub-about-table-wrap",
            tags$table(class = "krub-about-table",
              tags$thead(tags$tr(
                tags$th("แพ็กเกจ"), tags$th("หน้าที่"), tags$th("เวอร์ชัน"), tags$th("สัญญาอนุญาต")
              )),
              tags$tbody(lapply(seq_len(nrow(packages)), function(i) tags$tr(
                tags$td(tags$code(packages$Package[i])),
                tags$td(packages$Purpose[i]),
                tags$td(class = "num", packages$Version[i]),
                tags$td(class = "lic", packages$License[i])
              )))
            )
          ),
          tags$details(class = "krub-opt-box krub-about-more",
            tags$summary(sprintf("แพ็กเกจอื่นที่ใช้ร่วมกัน (%d รายการ)", nrow(others))),
            div(class = "krub-about-scroll",
              tags$table(class = "krub-about-table",
                tags$thead(tags$tr(tags$th("แพ็กเกจ"), tags$th("เวอร์ชัน"), tags$th("สัญญาอนุญาต"))),
                tags$tbody(lapply(seq_len(nrow(others)), function(i) tags$tr(
                  tags$td(tags$a(href = paste0("https://cran.r-project.org/package=", others$Package[i]),
                    target = "_blank", rel = "noopener noreferrer", tags$code(others$Package[i]))),
                  tags$td(class = "num", others$Version[i]),
                  tags$td(class = "lic", others$License[i])
                )))
              )
            )
          )
        ),

        # Tab 3: Licences & Credits
        div(class = "krub-about-pane", `data-about-pane` = "licences", hidden = NA,
          div(class = "krub-about-section",
            h2("สัญญาอนุญาตซอฟต์แวร์ (โอเพนซอร์ส)"),
            p(strong("WijaiKrub (วิจัยครับ)"), " เป็นซอฟต์แวร์โอเพนซอร์สที่เปิดให้ใช้งานฟรี ไม่มีค่าใช้จ่าย เผยแพร่ภายใต้สัญญาอนุญาต ",
              strong("GNU General Public License v3.0 (GPL-3.0)"),
              " ผู้ใช้สามารถใช้งาน ศึกษา ดัดแปลง และแจกจ่ายต่อได้อย่างอิสระภายใต้เงื่อนไขของ GPL-3.0"),
            p("ซอร์สโค้ดและเอกสารสัญญาอนุญาตฉบับเต็ม: ",
              tags$a(href = "https://github.com/chanonss/wijaikrub-desktop", target = "_blank", rel = "noopener noreferrer",
                "github.com/chanonss/wijaikrub-desktop"),
              " (ไฟล์ ", tags$code("LICENSE"), ", ", tags$code("THIRD-PARTY-NOTICES.md"), ", ", tags$code("THIRD-PARTY-LICENSES.txt"), " และ ", tags$code("USER-AGREEMENT.md"), " แนบมาพร้อมชุดติดตั้งโปรแกรม)")
          ),
          div(class = "krub-about-section",
            h2("ข้อตกลงการใช้งานและข้อจำกัดความรับผิด"),
            p("โปรแกรมนี้ให้บริการฟรีตามสภาพที่เป็นอยู่ (\"AS IS\") โดยไม่มีการรับประกันใด ๆ ตามมาตรา 15–16 ของสัญญาอนุญาต GNU GPL-3.0 การประมวลผลข้อมูลทั้งหมดเกิดขึ้นบนเครื่องของผู้ใช้โดยตรงไม่มีการส่งข้อมูลออกภายนอก ผู้ใช้มีหน้าที่ตรวจสอบความถูกต้องของข้อมูลและข้อตกลงเบื้องต้นของวิธีทางสถิติก่อนนำผลลัพธ์ไปใช้อ้างอิงหรือเผยแพร่ (ดูรายละเอียดฉบับเต็มใน ",
              tags$code("USER-AGREEMENT.md"), ")")
          ),
          div(class = "krub-about-section",
            h2("ไอคอนและโลโก้"),
            p("Icons: ", tags$a(href = "https://tabler.io/icons", target = "_blank", rel = "noopener noreferrer",
              "Tabler Icons"), " by Paweł Kuna — ใช้งานภายใต้สัญญาอนุญาต MIT License (ปรับสีตามระบบสีของ KrubOffice และบางไอคอนวาดขึ้นใหม่สำหรับวิจัยครับ)"),
            p("ตัวอักษร ว ในโลโก้มาจากฟอนต์ ", tags$a(href = "https://github.com/cadsondemak/Sarabun", target = "_blank",
              rel = "noopener noreferrer", "Sarabun"), " © 2018 The Sarabun Project Authors — SIL Open Font License 1.1")
          ),
          div(class = "krub-about-section",
            h2("ภาษา R และโค้ดวิเคราะห์ทางสถิติ"),
            p("ประมวลผลด้วย ", tags$a(href = "https://www.r-project.org/", target = "_blank", rel = "noopener noreferrer",
              "R: A Language and Environment for Statistical Computing"),
              " (The R Foundation for Statistical Computing, GNU GPL-2 / GPL-3) ร่วมกับแพ็กเกจ ",
              tags$code("shiny"), ", ", tags$code("DT"), ", ", tags$code("readxl"), ", ", tags$code("readODS"), ", ",
              tags$code("epiDisplay"), ", ", tags$code("agricolae"), ", ", tags$code("officer"), ", ",
              tags$code("flextable"), ", ", tags$code("ragg"), ", ", tags$code("zip"), " และ ", tags$code("jsonlite"),
              " ตามสัญญาอนุญาตโอเพนซอร์สของแต่ละแพ็กเกจ (ดูรายละเอียดในแท็บ \"R และแพ็กเกจ\")"),
            p("สคริปต์ R ที่ส่งออกจากโปรแกรมเรียกใช้ฟังก์ชันมาตรฐานของ R และแพ็กเกจ CRAN โดยตรง ผู้ใช้สามารถนำไปรันซ้ำและตรวจสอบความถูกต้องใน RStudio ได้อย่างอิสระ")
          ),
          div(class = "krub-about-section",
            h2("ส่วนประกอบอื่นที่มากับโปรแกรม"),
            tags$ul(
              tags$li("ไลบรารีภายในแพ็กเกจ R: FreeType, HarfBuzz, FriBidi, libpng, libjpeg-turbo, libtiff, libwebp, ICU, OpenSSL, libxml2, libuv, Mbed TLS, Bootstrap, jQuery, DataTables และอื่น ๆ"),
              tags$li("ฟอนต์ภายในแพ็กเกจ R: Liberation, Bitstream Vera, Symbola, STIX Two Math และ Font Awesome Free"),
              if (.Platform$OS.type == "windows") tags$li("Microsoft Edge WebView2 SDK (BSD-3-Clause) และ R สำหรับ Windows (GPL-2 | GPL-3)")
            ),
            p("Portions of this software are copyright © The FreeType Project (freetype.org). This software is based in part on the work of the Independent JPEG Group."),
            if (has_licence_texts) tags$details(class = "krub-opt-box krub-about-more",
              tags$summary("ข้อความสัญญาอนุญาตฉบับเต็มของทุกส่วนประกอบ"),
              tags$iframe(class = "krub-about-licence-text", src = www_asset("third-party-licences.txt"),
                loading = "lazy", title = "ข้อความสัญญาอนุญาตฉบับเต็ม"))
          ),
          div(class = "krub-about-section",
            h2("ระบบออกแบบและลิขสิทธิ์"),
            p("ระบบส่วนติดต่อผู้ใช้ตามแนวทาง KrubOffice Liquid Glass (krub-ui) และฟอนต์ระบบของ macOS"),
            p("© 2569 ชานนท์ สาระสุข · WijaiKrub (KrubOffice) · สัญญาอนุญาต GNU GPL-3.0")
          )
        )
      ),

      # Footer with single app-colored Close button (KrubOffice about.rs style)
      div(class = "krub-about-footer",
        actionButton("close_about", "ปิด", class = "krub-about-close")
      )
    )
  )
}
