# Changelog

## 0.2.0-beta.3

### Variables
- The settings of a variable open beside the list instead of in a window over it, and every change is saved at once. The measure type is chosen from four buttons with an explanation and examples; levels are put in order with up and down buttons and labelled in a field each, without typing "1 = ชาย". A name that is taken is pointed out while it is typed.
- Groups with labels keep the order of their codes in tables. Worded labels no longer empty a variable that is set to continuous.
- A name that is already taken now opens a pop-up, with a free name to use instead. Before, renaming to a taken name was ignored without a word, and a computed or transformed variable replaced the existing column.
- Renaming a variable keeps the formulas, transforms and filters that use it. Computed and transformed variables can be renamed and given a measure type too, and deleting one frees its name.
- Project files (.wijai) keep the variable settings: measure types, level order, labels, missing values, formulas and filters. Columns deleted in the app are left out of the file unless a formula or filter needs them. A project can be saved before a method is chosen. Projects with variable settings need this version or later to open.
- Saving as .csv says so when measure types or level order would be lost, because a .csv file has no place for them.
- Mann-Whitney, Wilcoxon, Kruskal-Wallis and Friedman accept ordinal variables. Worded levels are ranked in their set order, and the note says which number stands for which level.
- Ordinal levels that are numbers sort as numbers (2 before 10).
- Formulas and filters accept calculation functions only, so a project file from someone else cannot run other code.
- `tests/variables.R` checks all of this.

### About page
- New section **ที่ปรึกษาด้านสถิติ (Statistical Advisors)** thanks the volunteers who help check the statistical methods and reports. Names are listed in `STATISTICAL_ADVISORS` in `app/R/about.R`.

## 0.2.0-beta.2

### Independent t-test options
- Student's t, Welch's t and Mann-Whitney U can be ticked together (Welch's is ticked at first). Optional JZS Bayes factor for Student's t, with an adjustable prior.
- Optional mean difference and effect size (Cohen's d, rank biserial r), each with a confidence interval at a chosen level, descriptive statistics, and a plot of the means with 95% confidence intervals.
- Missing values: left out analysis by analysis (as before) or listwise. The page shows which group is 1 and which is 2.
- The report has one table per question: means, descriptives, tests, mean difference, effect size, assumption checks.
- Projects and templates saved by earlier versions open with the same single test as before. `tests/independent.R` checks the numbers against plain R.

## 0.2.0-beta.1

### Beta builds
- A version with `-beta` in `app/DESCRIPTION` builds **WijaiKrub Beta**: its own name, icon (BETA band), installation folder and settings, so it can be used beside the normal app. Publishing it on GitHub marks it as a pre-release and leaves the latest normal version in place.
- The status bar of a beta has a link to the bug report form.
- Windows: links to websites open in your own browser instead of a small window of the app.

### Examples with an interpretation
- New **ตัวอย่าง** button on the หน้าแรก tab (also File > เปิดตัวอย่าง…): one worked example in Thai for each of the 24 methods, chosen by research question. Opening one loads made-up data, fills in the settings and runs the analysis. "ลองกับข้อมูลตัวอย่าง" does the same from a method's settings while no data is open.
- New **การแปลผล** tab beside the report: research question, whether the method fits, each value and what it means, a paragraph to copy, and cautions. It says so when the example's settings or data were changed (one click puts them back) and when your own data is open.
- Opening an example asks before it replaces your data. Reports made from example data say so on screen and in Word and PDF.
- `tests/examples.R` checks every number in the texts against the app's results and runs before a release is built.
- Fixed: opening a project or editing an accumulated result could leave some settings at their defaults, when the method shown before it used settings of the same name, or when the data tab opened by itself.

### Assumption checks
- t-tests, one-way ANOVA and RCBD: optional Shapiro-Wilk test and Q-Q plot, plus Levene's test (median-centred) for the independent t-test and one-way ANOVA. Checked values: the variable itself (one sample), the differences (paired) or the model residuals.
- Descriptive statistics: optional Shapiro-Wilk test and Q-Q plot, per variable or per category.
- The note names a nonparametric alternative when normality is rejected, and says when the data are too few (below 20), many (300 or more) or over the 5,000 limit of Shapiro-Wilk.
- Included in Word, PDF, R script, project files and templates. `tests/assumptions.R` checks the numbers against plain R.
- Fixed: Levene's test in the two-way and factorial ANOVA always gave p < 0.001 when every combination had exactly two replicates, so the report wrongly warned about the assumptions. It now needs at least three replicates in every combination and says so otherwise.
- Fixed: opening a project or template of descriptive statistics restored the default statistics instead of the saved ones.

### Penalty analysis (JAR)
- 5-point JAR scales: choose "5 ระดับ" and codes 1–2 / 3 / 4–5 are collapsed to too little / just right / too much. 3 points stays the default.
- Optional exact sign test of "too little" against "too much" within each product, showing which way to adjust.
- Optional Cochran's Q test of the percentage of "just right" between products tasted by the same consumers, with exact McNemar pairwise tests (Holm). Consumers without an answer for every product are left out and counted in the report; small data sets and two products use the exact p-value.
- Mean drop can be computed within each product (model 1) instead of from all products together.
- Included in Word, PDF, R script, project files and templates. `tests/jar.R` checks the numbers against independent R functions.
- PDF reports no longer leave a table title alone at the bottom of a page.

### Windows
- The window opens at its intended size on screens set to 125%, 150% and higher. Before, it was too small there and the menu icons were hidden.

## 0.1.1

### Chi-square, nonparametric tests, linear regression and effect sizes
- New **ไคสแควร์** menu: contingency tables with observed and expected counts and percentages, Pearson chi-square, continuity correction (2×2), Fisher's exact test, phi and Cramér's V, optional bar chart.
- New **นอนพาราเมตริก** menu: Mann-Whitney U, Wilcoxon signed-rank, Kruskal-Wallis (pairwise comparison with Dunn-Bonferroni or DSCF) and Friedman (Durbin-Conover), with medians, IQR, mean ranks, effect sizes, letter groups and box plots.
- New **Linear Regression**: numeric and categorical predictors entered together, R², F, standardised coefficients, confidence intervals, equation, VIF, Shapiro-Wilk, Durbin-Watson, residual and Q-Q plots.
- Optional effect sizes: Cohen's d in the t-tests; η², η²p and ω² in every ANOVA table. The independent t-test report now also shows t, df and the p-value.
- All of these are included in Word, PDF, CSV, R script, project files and templates.

### Factorial ANOVA
- New **Factorial ANOVA** in the ANOVA menu: two to six factors, main effects and any set of interactions, optional block, Type III sums of squares.
- Pairwise comparison (DMRT, LSD, Tukey HSD) of the significant effects, using adjusted means when the design is unbalanced. Simple effects: each factor of an interaction tested and compared at every level of the others. Interaction plots with one panel per level of a third factor. Included in Word, PDF, CSV, R script, project files and templates.

### Principal component analysis
- New **องค์ประกอบ** menu in the Analyze tab: component loadings and uniqueness with Varimax, Quartimax, Promax, Oblimin or no rotation; number of components by parallel analysis, eigenvalue or a fixed number; KMO, Bartlett's test, component summary, component correlations, initial eigenvalues, scree plot and biplot. Included in Word, PDF, CSV, R script, project files and templates. No new R package.
- Component scores can be added to the dataset as computed variables.

### Reliability analysis
- New **ความเชื่อมั่น** menu in the Analyze tab: Cronbach's α, McDonald's ω, scale and item mean / S.D., α and ω if an item is dropped, item-rest correlation, reverse-scored items (with the scale's own minimum and maximum), and an inter-item correlation heatmap. Included in Word, PDF, CSV, R script, project files and templates.
- Mean and sum scores can be added to the dataset as computed variables.

### Fixes
- The whole interface no longer slides and springs back when scrolling past an edge with a trackpad or touch screen; only the panels scroll.
- Thai text is no longer garbled on Windows versions before 10 (1903), where R uses the computer's own code page instead of UTF-8. Imported CSV files, project files, Word/PDF/CSV exports and formulas are covered too. `tests/encoding.R` compares every analysis in both situations.
- Installing over 0.1.0 on Windows removes its old program files first, so no Microsoft .NET files or old packages stay behind.
- Computed variables and row filters accept Thai column names typed without backticks.
- A project opened right after starting the app now shows its results at once; before, they appeared only after changing a setting.
- A computed variable based on a transformed variable no longer disappears from the dataset.
- Settings templates for analyses such as ANOVA and Correlation Matrix can be opened again: option values were mistaken for missing columns.

### Solid-line workspace
- Replaced the floating glass panels with docked, square panels drawn in solid lines. The numbered tabs, ribbon capsules, icons and gold selection keep their shapes.
- One light top bar as in the other KrubOffice apps: File, numbered tabs, the open file in the middle, purple on the active tab. In the Mac app it is also the title bar and holds the window buttons.
- Wide result tables scroll inside their own frame with the first column fixed; the rest of the report stays in place.
- Results kept in the report carry a gold pin and the time they were kept; the analysis in progress has a purple heading and frame.
- Numeric columns in result tables are now right-aligned; multi-select options use square check boxes.
- Option sections start collapsed in every analysis and plot; click a heading to open it.
- Option sections open and close with a short animation (none when the system asks for reduced motion).
- The word on the File button stays visible while its menu is open.

### Licences and credits
- The About page and the installers now list every bundled R package, library and font, with the full licence texts (`THIRD-PARTY-LICENSES.txt`, generated when the app is built).
- The Windows launcher uses the .NET Framework 4.8 that is part of Windows, so the installer no longer contains Microsoft's .NET files.

### Significance marker
- The * now sits on the test statistic (F in ANOVA tables, t in the one-sample t-test, mean drop in penalty analysis) instead of the p-value, on screen and in exports. The calculated values are unchanged.
- The one-sample t-test table now shows the t value, and the ANOVA note always explains the *.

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
