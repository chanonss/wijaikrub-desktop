# Changelog

## 0.1.0 (Initial Desktop Release)

### Desktop App & Branding
- Built native macOS desktop app (`WijaiKrub.app`) using Swift `Cocoa` + `WKWebView` with bundled local R Shiny execution, native `NSOpenPanel` upload, native `NSSavePanel` downloads, and clean R subprocess lifecycle.
- Created WijaiKrub purple "ว" icon (`WijaiKrub.icns`, `wijaikrub-1024.png`, `wijaikrub-mark.png`).
- Full KrubOffice branding (`WijaiKrub — วิจัยครับ`), `.wijai` project files, and KrubOffice-style About dialog with full R/CRAN and Tabler Icons (Paweł Kuna, MIT) attribution.

### KrubOffice Liquid Glass UI & Tabler Icons
- Adopted KrubOffice Light-only Liquid Glass design language with native macOS system typography.
- Left-aligned 2-row numbered-tab ribbon (`① หน้าแรก`, `② ตัวแปรและข้อมูล`, `③ วิเคราะห์`, `④ ส่งออก`, `⑤ มุมมอง`) with floating capsules and Tabler semantic icon hues.
- Grouped Analyze ribbon buttons with `∨` submenus and unique Tabler icons for all 9 statistical methods.
- Reorganized all analysis settings panels into jamovi-style collapsible sections (`CollapseBox`) with 2-column sub-groups and circular selectors.

### Statistical & Data Preparation Enhancements
- Added **Variables & Data (`② ตัวแปรและข้อมูล`)** engine (`R/variables.R`): Variable Setup (rename, measure/data type, custom missing values, value labels, level ordering), Compute Variable (`MEAN`, `SUM`, `SD`, `Z`, `LOG10`, custom R formulas), Transform / Recode (4/5/7-point Likert reverse-scoring, numeric binning, custom recode), Row Filters, and Undo stack.
- Updated ANOVA (One-way, RCBD, Two-way) to show the ANOVA table only by default (jDMRT style), with optional CLD letter table, optional pairwise `p-value` matrix (`*` for `p ≤ 0.05` + footnote), and optional Mean ± S.D. report table.
- Renamed `ตัวแปรสิ่งทดลอง` to `ตัวแปรต้น` across UI, tables, and methodology text.
