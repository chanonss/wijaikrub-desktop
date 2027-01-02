# ข้อตกลงการใช้งานโปรแกรม WijaiKrub (วิจัยครับ)
# WijaiKrub User Agreement & Terms of Use

**เวอร์ชันเอกสาร:** 0.2.0-beta.2 · **สัญญาอนุญาต:** GNU General Public License v3.0 (GPL-3.0)  
**ซอร์สโค้ดเปิดเผยสาธารณะ:** https://github.com/chanonss/wijaikrub-desktop

---

## ภาษาไทย

### 1. สิทธิ์การใช้งานฟรีและโอเพนซอร์ส
**WijaiKrub (วิจัยครับ)** เป็นซอฟต์แวร์โอเพนซอร์สที่เผยแพร่ให้ใช้งาน**ฟรี ไม่มีค่าใช้จ่าย** ภายใต้สัญญาอนุญาต **GNU General Public License เวอร์ชัน 3.0 (GPL-3.0)** (ดูข้อความฉบับเต็มในไฟล์ `LICENSE`)  
ผู้ใช้สามารถดาวน์โหลด ติดตั้ง ใช้งานเพื่อการศึกษา การวิจัย หรือการใช้งานทั่วไป รวมถึงศึกษา ดัดแปลง และเผยแพร่ซอร์สโค้ดต่อได้ภายใต้เงื่อนไขของ GPL-3.0 โดยต้องคงประกาศลิขสิทธิ์และเผยแพร่ซอร์สโค้ดที่ดัดแปลงภายใต้สัญญาอนุญาตเดียวกัน

### 2. ความเป็นส่วนตัวและการประมวลผลข้อมูล
- การนำเข้าข้อมูล การจัดการตัวแปร และการคำนวณทางสถิติทั้งหมดใน WijaiKrub **ทำงานบนเครื่องคอมพิวเตอร์ของผู้ใช้โดยตรง (100% Local)**
- โปรแกรม**ไม่มีการเก็บรวบรวม ส่งต่อ หรือจัดเก็บ**ชุดข้อมูล ผลการวิเคราะห์ หรือข้อมูลส่วนบุคคลของผู้ใช้ไปยังเซิร์ฟเวอร์ภายนอก
- ผู้ใช้มีหน้าที่รับผิดชอบในการเก็บรักษาและคุ้มครองข้อมูลส่วนบุคคล (เช่น ข้อมูลผู้ตอบแบบสอบถาม) ในไฟล์ที่ผู้ใช้บันทึกหรือส่งออก (`.wijai`, `.csv`, `.docx`, `.pdf`, `.R`, `.zip`) ด้วยตนเอง

### 3. ความรับผิดชอบทางวิชาการและการตรวจสอบผลลัพธ์
- WijaiKrub เป็นเครื่องมือช่วยคำนวณและจัดทำตารางรายงานทางสถิติโดยใช้โปรแกรม **R** และแพ็กเกจมาตรฐานจาก CRAN
- **ผู้ใช้มีหน้าที่ตรวจสอบความถูกต้องของข้อมูลดิบ การเลือกวิธีวิเคราะห์ให้เหมาะสมกับแบบแผนการวิจัย ข้อตกลงเบื้องต้นทางสถิติ (Assumptions) รวมถึงตรวจทานตารางรายงานและข้อความระเบียบวิธีวิจัยทุกครั้งก่อนนำไปใช้เผยแพร่หรืออ้างอิง**
- โปรแกรมมีแท็บ **R code & output** และไฟล์สคริปต์ `.R` แบบทำงานอิสระ เพื่อให้ผู้ใช้และผู้ทรงคุณวุฒิสามารถตรวจสอบและทำซ้ำผลการคำนวณใน RStudio ได้อย่างโปร่งใส

### 4. การไม่รับประกันและข้อจำกัดความรับผิด (ตาม GPL-3.0 ข้อ 15–16)
โปรแกรมนี้เผยแพร่ **"ตามสภาพที่เป็นอยู่" (AS IS)** โดยไม่มีการรับประกันใดๆ ไม่ว่าโดยชัดแจ้งหรือโดยนัย รวมถึงแต่ไม่จำกัดเพียงความเหมาะสมสำหรับวัตถุประสงค์เฉพาะ ผู้พัฒนาและผู้มีส่วนร่วมไม่ต้องรับผิดต่อความเสียหายใดๆ ที่อาจเกิดขึ้นจากการใช้งานหรือการนำผลลัพธ์จากโปรแกรมไปใช้

---

## English

### 1. Free & Open-Source License
**WijaiKrub** is free, open-source software released to the public at **no charge** under the **GNU General Public License, Version 3.0 (GPL-3.0)** (see `LICENSE` for the full text). You are free to use, study, modify, and redistribute this software and its source code in accordance with the terms of the GPL-3.0.

### 2. Privacy & Local-Only Processing
- All data import, variable preparation, and statistical computation run **100% locally on your computer** using R.
- WijaiKrub does **not** collect, transmit, or store your datasets, analysis results, or personal data on any external server.
- You are solely responsible for safeguarding any respondent or sensitive data contained in files you save or export (`.wijai`, `.csv`, `.docx`, `.pdf`, `.R`, `.zip`).

### 3. Statistical & Academic Responsibility
- WijaiKrub assists with statistical computation and report formatting using **R** and CRAN packages.
- **You remain responsible for verifying your input data, selecting appropriate statistical methods, checking statistical assumptions, and reviewing all generated tables, plots, and methodology text prior to publication or decision-making.**
- Standalone reproducible R scripts are provided in the **R code & output** tab for independent verification.

### 4. Disclaimer of Warranty & Limitation of Liability (GPL-3.0 Sections 15–16)
This program is distributed in the hope that it will be useful, but **WITHOUT ANY WARRANTY**; without even the implied warranty of **MERCHANTABILITY** or **FITNESS FOR A PARTICULAR PURPOSE**. See the GNU General Public License (`LICENSE`) for full details. In no event shall the authors or copyright holders be liable for any damages arising from the use of this software.
