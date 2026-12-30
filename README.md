<div align="center">

<img src="docs/images/icon.png" width="128" alt="ไอคอนวิจัยครับ">

# วิจัยครับ (WijaiKrub)

**โปรแกรมวิเคราะห์สถิติสำหรับงานวิจัย ใช้ภาษาไทย ไม่ต้องเขียนโค้ด**

ใช้ฟรี · โอเพนซอร์ส · ทำงานบนเครื่องของคุณ ไม่ส่งข้อมูลวิจัยออกไปที่อื่น

[เว็บไซต์](https://kruboffice.app/wijaikrub) · [ดาวน์โหลด](https://github.com/chanonss/wijaikrub-desktop/releases/latest) · [สิ่งที่เปลี่ยนในแต่ละรุ่น](CHANGELOG.md)

<img src="docs/images/anova.png" width="900" alt="หน้าจอวิจัยครับ เลือกตัวแปรทางซ้าย เห็นผล One-way ANOVA และ DMRT ทางขวา">

</div>

<!-- release-status -->
> **รุ่น 0.1.1 กำลังเตรียมเผยแพร่** ภาพและรายการในหน้านี้เป็นของรุ่น 0.1.1 ส่วนรุ่นที่ดาวน์โหลดได้ตอนนี้คือ 0.1.0 ซึ่งยังไม่มีรายการที่เขียนว่า **ใหม่**
<!-- /release-status -->

## สถิติที่รองรับ

| | กลุ่ม | วิธีวิเคราะห์ |
|:-:|---|---|
| <img src="docs/images/methods/stats.svg" width="28" alt=""> | **สถิติเชิงพรรณนา** | ค่าเฉลี่ย, S.D., ความถี่ และร้อยละ |
| <img src="docs/images/methods/scale.svg" width="28" alt=""> | **t-tests** | One-sample, Independent, Paired · ขนาดอิทธิพล Cohen's d (**ใหม่**) |
| <img src="docs/images/methods/chart-tree.svg" width="28" alt=""> | **ANOVA** | One-way, RCBD, Two-way, Factorial 2 ถึง 6 ปัจจัย (**ใหม่**) · เปรียบเทียบรายคู่ด้วย DMRT, LSD, Tukey HSD · ขนาดอิทธิพล η², η²p, ω² (**ใหม่**) |
| <img src="docs/images/methods/m-frequency.svg" width="28" alt=""> | **นอนพาราเมตริก** (**ใหม่**) | Mann-Whitney U, Wilcoxon signed-rank, Kruskal-Wallis, Friedman พร้อมเปรียบเทียบรายคู่ |
| <img src="docs/images/methods/grid.svg" width="28" alt=""> | **ไคสแควร์** (**ใหม่**) | ตารางไขว้, Pearson chi-square, Fisher's exact test, Phi, Cramér's V |
| <img src="docs/images/methods/m-correlation.svg" width="28" alt=""> | **สหสัมพันธ์และถดถอย** | Pearson, Spearman, Kendall · Linear Regression พร้อม VIF และการตรวจข้อตกลงเบื้องต้น (**ใหม่**) |
| <img src="docs/images/methods/m-reliability.svg" width="28" alt=""> | **ความเชื่อมั่น** (**ใหม่**) | Cronbach's α, McDonald's ω และค่าเมื่อตัดข้อคำถามออก |
| <img src="docs/images/methods/m-pca.svg" width="28" alt=""> | **องค์ประกอบ** (**ใหม่**) | PCA, การหมุนแกน, KMO, Bartlett's test, scree plot, biplot |
| <img src="docs/images/methods/layers.svg" width="28" alt=""> | **ประสาทสัมผัส** | Penalty analysis (JAR) |
| <img src="docs/images/methods/m-plot-bar.svg" width="28" alt=""> | **แผนภาพ** | Bar, Box, Histogram, Scatter, Line |

**ใหม่** หมายถึงเพิ่มในรุ่น 0.1.1

## หน้าตาโปรแกรม

เลือกตัวแปรทางซ้าย ผลขึ้นทางขวาทันที แล้วเก็บหลายผลไว้ในรายงานเดียวได้

| Linear Regression | Box Plot |
|---|---|
| <img src="docs/images/regression.png" alt="ผล Linear Regression พร้อมสมการและการตรวจข้อตกลงเบื้องต้น"> | <img src="docs/images/plot-box.png" alt="แผนภาพกล่องเทียบความชอบรวมของ 4 สูตร"> |

ภาพทั้งหมดใช้ข้อมูลสมมติ

## ทำอะไรได้อีก

- **นำเข้าข้อมูล** จาก `.csv`, `.xls`, `.xlsx` และ `.ods`
- **เตรียมข้อมูล** คำนวณตัวแปรใหม่ แปลงรหัส กลับคะแนน Likert และกรองแถว
- **ส่งออกรายงาน** เป็น Word, PDF, CSV และโค้ด R
- **ส่งออกแผนภาพ** เป็น PNG 300 dpi และ PDF
- **บันทึกงาน** เป็นไฟล์โครงการ `.wijai` แล้วกลับมาทำต่อได้

## ดาวน์โหลดและติดตั้ง

ดาวน์โหลดจากหน้า [Releases](https://github.com/chanonss/wijaikrub-desktop/releases/latest)

| ระบบ | ไฟล์ | ก่อนติดตั้ง |
|---|---|---|
| Windows 64 บิต | `.exe` | ไม่ต้องติดตั้ง R แยก ถ้า Windows ขึ้นคำเตือน ให้กด **More info** แล้วกด **Run anyway** |
| macOS 14 ขึ้นไป ชิป Apple | `.dmg` | ติดตั้ง [R 4.6](https://cran.r-project.org/bin/macosx/) ก่อน รุ่นอื่นใช้ไม่ได้ |

วิจัยครับยังเป็นรุ่นอัลฟา ก่อนใช้ผลในงานจริง ควรตรวจเทียบกับโปรแกรมที่ใช้อยู่ด้วย พบปัญหาหรืออยากให้เพิ่มอะไร แจ้งได้ที่ [Issues](https://github.com/chanonss/wijaikrub-desktop/issues)

## English

WijaiKrub is a free, open-source desktop app for research statistics with a Thai interface. It runs R on your own computer, needs no coding, and exports to Word, PDF, CSV and R code. It is part of [KrubOffice](https://kruboffice.app) and is currently an alpha.

## สัญญาอนุญาต

- ซอฟต์แวร์: [GNU GPL-3.0](LICENSE)
- เครดิตซอฟต์แวร์และแพ็กเกจที่ใช้: [THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md)
- ข้อตกลงการใช้งาน (ไทย / English): [USER-AGREEMENT.md](USER-AGREEMENT.md)
