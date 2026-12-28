# WijaiKrub (วิจัยครับ)

โปรแกรมวิเคราะห์สถิติภาษาไทยบนเดสก์ท็อปในชุด **KrubOffice** — ประมวลผลด้วย R บนเครื่องของผู้ใช้ 100%

## Features (v0.1.0)
- **KrubOffice Liquid Glass UI (Light-only)** with **Tabler Icons** and native macOS system typography
- **Variables & Data (`② ตัวแปรและข้อมูล`):** Variable Setup (rename, measure type, data type, custom missing values, value labels, explicit level ordering), Compute Variable (`MEAN`, `SUM`, `SD`, `Z`, `LOG10`, custom R formulas), Transform / Recode (4/5/7-point Likert reverse-scoring, numeric binning, custom recode), Row Filters, and Undo
- **Statistical Analyses (`③ วิเคราะห์`):**
  - Descriptives (4 categorized sub-groups + Histogram / Boxplot) & Frequencies
  - One-sample, Independent-sample (Welch / Student's), and Paired-sample t-tests
  - One-way, RCBD, and Two-way (Factorial, Type III SS) ANOVA with DMRT / LSD / Tukey HSD, optional CLD letter table, pairwise p-value matrix, and optional Mean ± S.D. report table
  - Penalty analysis (JAR) with mean-drop and stacked-bar charts
- **Exports (`④ ส่งออก`):** Microsoft Word (`.docx`), Thai PDF (`ragg`), CSV, standalone RStudio script (`.R`), analysis bundle (`.zip`), and WijaiKrub project/template files (`.wijai`)

## Local Development (macOS)

1. Install R 4.2+ from https://cran.r-project.org
2. Install required CRAN packages into `app/.local/R-library`:
   ```bash
   Rscript packaging/install-r-deps.R
   ```
3. Build and sign the local macOS app bundle:
   ```bash
   packaging/macos/local-app.sh
   open build/WijaiKrub.app
   ```

## Planned Installers (macOS & Windows)
- **macOS (`.dmg`):** Native Swift `Cocoa` + `WKWebView` launcher (`macos/WijaiKrubDesktop.swift`) bundling `app/` and R library.
- **Windows (`.exe`):** Native WebView2 launcher + portable R runtime packaged with Inno Setup.

## Credits
- **R** (The R Foundation for Statistical Computing, GNU GPL-2 / GPL-3) and CRAN packages (`shiny`, `DT`, `readxl`, `readODS`, `epiDisplay`, `agricolae`, `officer`, `flextable`, `ragg`, `zip`, `jsonlite`)
- **Tabler Icons** by Paweł Kuna (MIT License)
- **KrubOffice UI (`krub-ui`)** Liquid Glass design system
