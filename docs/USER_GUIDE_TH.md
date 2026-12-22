# คู่มือผู้ใช้ RDstat (ภาษาไทย) — ทีละแผนการทดลอง

คู่มือนี้อธิบายวิธีเตรียมข้อมูล ขั้นตอนการกดใช้งานในแอป และวิธีอ่านผลลัพธ์สำหรับแต่ละแผนการทดลอง โดยใช้ไฟล์ตัวอย่าง `example_*.csv` ที่มีอยู่ในแอปเป็นโจทย์ประกอบ

---

## สารบัญ

1. [หลักการเตรียมข้อมูลทั่วไป (อ่านก่อนเริ่ม)](#1-หลักการเตรียมข้อมูลทั่วไป)
2. [CRD 1 ปัจจัย (`example_crd.csv`)](#2-crd-1-ปัจจัย)
3. [CRD 2 ปัจจัย (`example_crd2.csv`)](#3-crd-2-ปัจจัย)
4. [RCBD 1 ปัจจัย (`example_rcbd.csv`)](#4-rcbd-1-ปัจจัย)
5. [RCBD 2 ปัจจัย (`example_rcbd2.csv`)](#5-rcbd-2-ปัจจัย)
6. [Split plot ใน CRD (`example_splitcrd.csv`)](#6-split-plot-ใน-crd)
7. [Split plot ใน RCBD (`example_split.csv`)](#7-split-plot-ใน-rcbd)
8. [Combined analysis ใน CRD (`example_comb_crd.csv`)](#8-combined-analysis-ใน-crd)
9. [Combined analysis ใน RCBD (`example_comb_rcbd.csv`)](#9-combined-analysis-ใน-rcbd)
10. [Repeated measures ใน CRD (`example_rep_crd.csv`)](#10-repeated-measures-ใน-crd)
11. [Repeated measures ใน RCBD (`example_rep_rcbd.csv`)](#11-repeated-measures-ใน-rcbd)
12. [การวิเคราะห์อื่น ๆ ในแอป (t-test, Correlation, Regression)](#12-การวิเคราะห์อื่น-ๆ-ในแอป)
13. [วิเคราะห์หลายลักษณะพร้อมกัน (`example_rcbd_traits.csv`)](#13-วิเคราะห์หลายลักษณะพร้อมกัน)

---

## 1. หลักการเตรียมข้อมูลทั่วไป

* **จัดตารางแบบยาว (Long format):** หนึ่งแถวคือ 1 แปลง/กระถาง/หน่วยทดลอง และคอลัมน์ซ้ำ (Rep/Block) ให้อยู่ในคอลัมน์เดียว ไม่ใช่แยกเป็นคอลัมน์ `Rep1 | Rep2 | Rep3` (หากอัปโหลดแบบ wide format แอปจะขึ้นปุ่มเตือนให้กดแปลงเป็น long format ได้)
* **แถวแรกเป็นชื่อคอลัมน์:** รองรับทั้ง `.csv`, `.tsv`, `.txt`, `.xlsx`, `.xls` ชื่อคอลัมน์และชื่อกรรมวิธีเป็นภาษาไทยได้ (รองรับทั้ง UTF-8, UTF-8 BOM, UTF-16 และ TIS-620/Windows-874 จาก Excel)
* **ค่าที่หายไป (Missing):** ปล่อยว่าง หรือใส่ `NA`, `n/a`, `-`, `--`, `.` ได้ แอปรองรับการประมาณค่าที่หายไปเฉพาะ **RCBD** (ไม่เกิน 10% ของจำนวนแปลง) ส่วน Split plot, Combined RCBD และ Repeated measures ต้องมีข้อมูลครบทุกแปลง
* **ป้ายชื่อต้องสะกดตรงกัน:** ตัวพิมพ์เล็ก-ใหญ่ (`N2` กับ `n2`) หรือช่องว่างที่ต่างกันอาจถูกนับเป็นคนละระดับ แอปจะลบช่องว่างหัวท้ายให้อัตโนมัติและเตือนในกล่อง `Data checks` หากพบตัวพิมพ์เล็ก-ใหญ่ต่างกัน

---

## 2. CRD 1 ปัจจัย

**โจทย์ตัวอย่าง:** `example_crd.csv` (การทดลองเปรียบเทียบสารกำจัดแมลง 7 ชนิด ๆ ละ 4 ซ้ำ วัดผลผลิตข้าว)

### การเตรียมข้อมูล
ต้องมีอย่างน้อย 2 คอลัมน์: **คอลัมน์กรรมวิธี** และ **คอลัมน์ค่าที่วัด (ตัวเลข)** (ไม่มีคอลัมน์บล็อก)

```csv
"Insecticide","GrainYield"
"Dol-Mix (1kg)",2537
"Dol-Mix (1kg)",2069
"Dol-Mix (1kg)",2104
"Dol-Mix (1kg)",1797
"Dol-Mix (2kg)",3366
```

* จำนวนซ้ำของแต่ละกรรมวิธีไม่จำเป็นต้องเท่ากัน (unbalanced CRD วิเคราะห์ได้)

### ต้องกดอะไร
1. ไปที่แท็บ **Compare treatments**
2. หัวข้อ **1 Experimental design**: เลือก **Completely randomized (CRD)**
3. หัวข้อ **Analysis**: คงค่าเริ่มต้น **Standard ANOVA** (หรือเลือก Welch's ANOVA / Trimmed means / Rank-based ตามความเหมาะสม)
4. หัวข้อ **2 Data**: เลือก **Built-in example** แล้วเลือก `One factor: insecticides (7 x 4 reps)` (หรือเลือก **Upload file** เพื่ออัปโหลดไฟล์ของตนเอง)
5. หัวข้อ **3 Variables**:
   * `Response variable (numeric)` = `GrainYield`
   * `Treatment factor(s): one or two` = `Insecticide`
6. *(ตัวเลือกเสริมใน Advanced options)*: เลือกการแปลงข้อมูล (`transform`), วิธีเปรียบเทียบค่าเฉลี่ย (`pw`: ค่าเริ่มต้น `Automatic` จะใช้ Tukey HSD เพราะมี 7 ระดับ > 5), ระดับนัยสำคัญ (`alpha = 0.05`)
7. กดปุ่ม **Run analysis**

### วิธีอ่านผล
1. **สรุปผลภาษาไทย / APA-style report:** ดูบรรทัดสรุปด้านบนสุดว่ากรรมวิธีมีผลต่อผลผลิตอย่างมีนัยสำคัญทางสถิติหรือไม่ (`p < 0.05`)
2. **ตาราง Analysis of variance:** ดูแถว `Insecticide` ค่า `F` และ `Pr(>F)` หาก `< 0.05` แสดงว่ามีอย่างน้อย 1 คู่ที่ต่างกันอย่างมีนัยสำคัญ
3. **ตารางค่าเฉลี่ยและอักษรจัดกลุ่ม (Means / Publication layout):**
   * กรรมวิธีที่มี**ตัวอักษรเหมือนกัน** (เช่น `a` กับ `ab`) ถือว่า**ไม่แตกต่างกันทางสถิติ**
   * ดูค่า `CV (%)` เพื่อประเมินความแปรปรวนของการทดลอง และดู `SE(m)`, `SED`, `LSD` สำหรับนำไปใส่ในตารางตีพิมพ์
4. **ไฟจราจรตรวจสอบข้อตกลงเบื้องต้น (ด้านบนผลลัพธ์ และแท็บ Outliers & assumptions):**
   * หากขึ้น **ไฟแดง** (เช่น พบค่าผิดปกติ หรือความแปรปรวนไม่เท่ากัน) แอปจะเสนอปุ่มสลับวิธี เช่น **Kruskal-Wallis** (เปรียบเทียบอันดับ/มัธยฐาน), **Welch's ANOVA** (เมื่อความแปรปรวนไม่เท่ากัน) หรือ **Trimmed means** (ตัดปลาย 20%) ให้เลือกตามวัตถุประสงค์การรายงาน

---

## 3. CRD 2 ปัจจัย

**โจทย์ตัวอย่าง:** `example_crd2.csv` (การทดลอง 2 ปัจจัย: ชนิดอาหารเสริม `supp` 2 ระดับ × ขนาดยา `dose` 3 ระดับ วัดความยาว `len`)

### การเตรียมข้อมูล
ต้องมี **คอลัมน์ปัจจัย A**, **คอลัมน์ปัจจัย B** และ **คอลัมน์ตัวแปรตอบสนอง** โดยต้องมีข้อมูลครบทุกคู่ผสมของ `A × B` (ไม่ว่างเปล่าทั้งคู่ผสม)

```csv
"supp","dose","len"
"VC",0.5,4.2
"VC",0.5,11.5
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Completely randomized (CRD)**
2. **2 Data**: เลือก `Two factors: tooth growth (supp x dose)`
3. **3 Variables**:
   * `Response variable (numeric)` = `len`
   * `Treatment factor(s): one or two` = เลือกทั้ง `supp` และ `dose` *(หมายเหตุ: เมื่อเลือก 2 ปัจจัย ระบบจะจำกัด Analysis ให้ใช้ได้เฉพาะ Standard ANOVA)*
4. กด **Run analysis**

### วิธีอ่านผล
1. **ดูแถวปฏิสัมพันธ์ (`supp:dose`) ในตาราง ANOVA ก่อนเสมอ:**
   * **ถ้าปฏิสัมพันธ์มีนัยสำคัญ (`p < 0.05`):** ผลของปัจจัยหนึ่งขึ้นกับระดับของอีกปัจจัย แอปจะ**ซ่อนอักษรจัดกลุ่มของผลหลัก** และแสดงตาราง **Simple effects** (เปรียบเทียบ `supp` ภายในแต่ละระดับของ `dose` และเปรียบเทียบ `dose` ภายในแต่ละระดับของ `supp`) พร้อมตารางค่าเฉลี่ยแบบ 2 มิติ (`Cell means`) และกราฟเส้นปฏิสัมพันธ์
   * **ถ้าปฏิสัมพันธ์ไม่มีนัยสำคัญ (`p ≥ 0.05`):** จึงค่อยดูผลหลัก (`supp` และ `dose`) แยกทีละตัว
2. **ข้อควรระวังเมื่อจำนวนซ้ำไม่เท่ากัน:** แอปคำนวณแบบ Type I SS (Sequential) ดังนั้นลำดับการเลือกปัจจัยในช่อง `Treatment factor(s)` อาจทำให้ผลรวมกำลังสองของปัจจัยที่ 2 เปลี่ยนเล็กน้อยหากจำนวนซ้ำไม่เท่ากัน

---

## 4. RCBD 1 ปัจจัย

**โจทย์ตัวอย่าง:** `example_rcbd.csv` (ผลผลิตข้าวจากอัตราปุ๋ยไนโตรเจน 6 ระดับ ใน 3 บล็อก)

### การเตรียมข้อมูล
ต้องมี 3 คอลัมน์: **คอลัมน์บล็อก (`Rep`)**, **คอลัมน์กรรมวิธี (`Nitrogen`)**, และ **คอลัมน์ผลผลิต (`Yield`)**

```csv
"Rep","Nitrogen","Yield"
"1","0",3944
"2","0",5314
"3","0",3660
"1","60",6502
...
```

* ทุกกรรมวิธีต้องปรากฏในทุกบล็อก (บล็อกละ 1 แปลง)
* หากมีค่าหายไปโดยบังเอิญไม่เกิน 10% ของแปลงทั้งหมด แอปจะประมาณค่าด้วยวิธีของ Yates (1933) และลด `df` ของ Error ลงให้อัตโนมัติ

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Randomized complete block (RCBD)**
2. **2 Data**: เลือก `One factor: rice yield vs nitrogen`
3. **3 Variables**:
   * `Response variable (numeric)` = `Yield`
   * `Treatment factor(s): one or two` = `Nitrogen`
   * `Block / replication` = `Rep`
4. กด **Run analysis**

### วิธีอ่านผล
1. **แถว `Rep` (Block) ในตาราง ANOVA:** ถ้ามีนัยสำคัญ แปลว่าการจัดบล็อกช่วยแยกความแปรปรวนของพื้นที่ออกจาก Error ได้สำเร็จ (ไม่จำเป็นต้องเปรียบเทียบค่าเฉลี่ยระหว่างบล็อก)
2. **แถว `Nitrogen`:** ถ้า `p < 0.05` ให้ดูตารางค่าเฉลี่ยและอักษรจัดกลุ่ม (หากมี 6 ระดับและตั้ง `pw = Automatic` แอปจะใช้ Tukey HSD)
3. **CV (%):** สำหรับงานทดลองข้าว/พืชไร่ในแปลง โดยทั่วไปนิยมดูให้ไม่สูงผิดปกติ (เช่น ไม่เกิน 15–20%)
4. **กรณีข้อมูลไม่ผ่านข้อตกลงเบื้องต้น:** RCBD ไม่รองรับ Welch หรือ Trimmed means หากต้องการวิธีไม่อิงพารามิเตอร์ให้เลือก **Rank-based (Friedman test)** หรือลองแปลงข้อมูลใน `Advanced options`

---

## 5. RCBD 2 ปัจจัย

**โจทย์ตัวอย่าง:** `example_rcbd2.csv` (ปุ๋ยไนโตรเจน 6 ระดับ × พันธุ์ข้าว 3 พันธุ์ ใน 3 บล็อก)

### การเตรียมข้อมูล
ต้องมี **คอลัมน์บล็อก (`Rep`)**, **ปัจจัยที่ 1 (`Nitrogen`)**, **ปัจจัยที่ 2 (`Variety`)** และ **ผลผลิต (`Yield`)** ครบทุกคู่ `Rep × Nitrogen × Variety`

```csv
"Rep","Nitrogen","Variety","Yield"
"1","0","C4-63",3464
"2","0","C4-63",2944
"3","0","C4-63",3142
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Randomized complete block (RCBD)**
2. **2 Data**: เลือก `Two factors: nitrogen x variety`
3. **3 Variables**:
   * `Response variable (numeric)` = `Yield`
   * `Treatment factor(s): one or two` = `Nitrogen` และ `Variety`
   * `Block / replication` = `Rep`
4. กด **Run analysis**

### วิธีอ่านผล
* อ่านแถวปฏิสัมพันธ์ `Nitrogen:Variety` ก่อนเช่นเดียวกับ CRD 2 ปัจจัย
* หากปฏิสัมพันธ์มีนัยสำคัญ ให้แปลผลจากตาราง **Simple effects** (`Nitrogen within Variety` และ `Variety within Nitrogen`) แทนค่าเฉลี่ยรวมของผลหลัก

---

## 6. Split plot ใน CRD

**โจทย์ตัวอย่าง:** `example_splitcrd.csv` (แปลงหลัก: การให้น้ำ `Irrigation`, แปลงย่อย: พันธุ์ข้าว `Variety`, ซ้ำของแปลงหลัก: `Rep`)

### การเตรียมข้อมูล
* แผนนี้**ไม่มีบล็อก** คอลัมน์ `Rep` คือ **หมายเลขซ้ำของแปลงหลักภายในแต่ละระดับของปัจจัยแปลงหลัก** (เช่น 1, 2, 3, ...)
* ข้อมูลต้อง**ครบและสมดุล** (ห้ามมีค่าที่หายไป ทุกชุด `Rep × Irrigation × Variety` ต้องมี 1 แถวพอดี)

```csv
"Irrigation","Rep","Variety","Yield"
"Flooded",1,"RD41",5557
"Flooded",1,"RD47",5706
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Split plot in CRD**
2. **2 Data**: เลือก `Rice: irrigation (main plot) x variety (sub plot), simulated`
3. **3 Variables**:
   * `Response variable (numeric)` = `Yield`
   * `Main-plot factor` = `Irrigation`
   * `Sub-plot factor` = `Variety`
   * `Replication: main-plot number within each main-plot level` = `Rep`
4. กด **Run analysis**

### วิธีอ่านผล
* **ตาราง ANOVA แบ่งเป็น 2 ระดับ:**
  * **Error(a)** ใช้ทดสอบปัจจัยแปลงหลัก (`Irrigation`)
  * **Error(b)** ใช้ทดสอบปัจจัยแปลงย่อย (`Variety`) และปฏิสัมพันธ์ (`Irrigation:Variety`)
* **CV(a) และ CV(b):** แสดงแยกกัน 2 ค่า โดย `CV(a)` (ระดับแปลงหลัก) มักสูงกว่า `CV(b)` (ระดับแปลงย่อย)
* หากปฏิสัมพันธ์มีนัยสำคัญ:
  * เปรียบเทียบ **ปัจจัยแปลงย่อยภายในปัจจัยแปลงหลัก (`Variety within Irrigation`)** ใช้ `Error(b)`
  * เปรียบเทียบ **ปัจจัยแปลงหลักภายในปัจจัยแปลงย่อย (`Irrigation within Variety`)** แอปจะคำนวณ error term ผสมระหว่าง `Error(a)` กับ `Error(b)` และประมาณ `df` ด้วยวิธี Satterthwaite ให้อัตโนมัติ

---

## 7. Split plot ใน RCBD

**โจทย์ตัวอย่าง:** `example_split.csv` (บล็อก `Rep`, แปลงหลัก: `Nitrogen`, แปลงย่อย: `Variety`, ผลผลิต `Yield`)

### การเตรียมข้อมูล
* คอลัมน์ `Rep` คือ **บล็อก** ที่จัดกลุ่มแปลงหลัก (ทุกบล็อกมีทุกระดับของปัจจัยแปลงหลัก และทุกแปลงหลักมีทุกระดับของปัจจัยแปลงย่อย)
* ข้อมูลต้อง**ครบและสมดุล** ห้ามมีค่าที่หายไป

```csv
Rep,Nitrogen,Variety,Yield
1,0,C4-63,3464
2,0,C4-63,2944
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Split plot in RCBD**
2. **2 Data**: เลือก `Rice: nitrogen (main plot) x variety (sub plot)`
3. **3 Variables**:
   * `Response variable (numeric)` = `Yield`
   * `Main-plot factor` = `Nitrogen`
   * `Sub-plot factor` = `Variety`
   * `Block: group of main plots holding every main-plot level` = `Rep`
4. กด **Run analysis**

### วิธีอ่านผล
* **Error(a)** คือ `Rep × Nitrogen` ใช้ทดสอบ `Rep` และ `Nitrogen`
* **Error(b)** ใช้ทดสอบ `Variety` และ `Nitrogen:Variety`
* การอ่าน `CV(a)`, `CV(b)` และ Simple effects เหมือน Split plot ใน CRD ทุกประการ

---

## 8. Combined analysis ใน CRD

**โจทย์ตัวอย่าง:** `example_comb_crd.csv` (ทดลองพันธุ์ข้าว 4 พันธุ์ `Variety` ในกระถาง `Pot` ซ้ำกันใน 3 สถานที่ `Site`)

### การเตรียมข้อมูล
* ใช้กับ **1 ปัจจัยกรรมวิธี** ที่ทำซ้ำใน **ตั้งแต่ 2 สภาพแวดล้อมขึ้นไป** (สถานที่ / ฤดู / ปี)
* ทุกกรรมวิธีต้องปรากฏในทุกสภาพแวดล้อม

```csv
"Site","Variety","Pot","Tillers"
"Phitsanulok","RD41",1,35.1
"Phitsanulok","RD41",2,31.6
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Combined over sites / seasons: CRD**
2. **2 Data**: เลือก `Pot trial: tillers of four varieties at three sites, simulated`
3. **3 Variables**:
   * `Response variable (numeric)` = `Tillers`
   * `Treatment factor (one)` = `Variety`
   * `Environment: site, season or year` = `Site`
4. กด **Run analysis**

### วิธีอ่านผล
1. **ตรวจ Bartlett's test เป็นอันดับแรก (ตารางสรุปรายสภาพแวดล้อมและข้อความเตือน):**
   * ถ้า `p ≥ 0.05` แสดงว่าความแปรปรวนของ error ในแต่ละสถานที่ใกล้เคียงกัน สามารถรวมวิเคราะห์ (pooled error) ได้
   * ถ้า `p < 0.05` แสดงว่าความแปรปรวนของ error ต่างกัน การใช้ pooled error อาจไม่เหมาะสม ควรดูผลแยกรายสถานที่ประกอบหรือลองแปลงข้อมูล
2. **ดูปฏิสัมพันธ์ `Variety:Site`:**
   * ถ้ามีนัยสำคัญ แสดงว่าอันดับหรือความต่างของพันธุ์เปลี่ยนไปตามสถานที่ ไม่ควรสรุปจากค่าเฉลี่ยรวมอย่างเดียว ให้ดูตาราง Simple effects (`Variety within Site`) เพื่อแนะนำพันธุ์ตามพื้นที่
   * *(หมายเหตุ: แอปถือว่า Environment เป็น fixed effect ตามแนวทางโปรแกรม STAR จึงทดสอบกรรมวิธีด้วย pooled error)*

---

## 9. Combined analysis ใน RCBD

**โจทย์ตัวอย่าง:** `example_comb_rcbd.csv` (อัตราปุ๋ยไนโตรเจน 5 ระดับ ทดลองแบบ RCBD ใน 2 ฤดูกาล `Dry` และ `Wet`)

### การเตรียมข้อมูล
* ต้องมี **คอลัมน์สภาพแวดล้อม (`Season`)**, **บล็อก (`Rep`)**, **กรรมวิธี (`NitrogenRate`)** และ **ผลผลิต (`GrainYield`)**
* ข้อมูลต้อง**ครบและสมดุล** ในทุก `Season × Rep × NitrogenRate`

```csv
"Season","Rep","NitrogenRate","GrainYield"
"Dry","I","0",4.891
"Dry","I","60",6.009
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Combined over sites / seasons: RCBD**
2. **2 Data**: เลือก `Rice: nitrogen rates in the dry and wet seasons (Gomez & Gomez)`
3. **3 Variables**:
   * `Response variable (numeric)` = `GrainYield`
   * `Treatment factor (one)` = `NitrogenRate`
   * `Environment: site, season or year` = `Season`
   * `Block / replication within each environment` = `Rep`
4. กด **Run analysis**

### วิธีอ่านผล
* ในตาราง ANOVA: `Season` ทดสอบกับ `Rep within Season` ส่วน `Rep within Season`, `NitrogenRate` และ `NitrogenRate:Season` ทดสอบกับ `Error` (pooled error) ตามวิธีของ STAR
* ตรวจผล **Bartlett's test** และตาราง **By environment** (ใน Excel จะแยกชีตให้แต่ละสภาพแวดล้อมด้วย) เพื่อดูว่าแต่ละฤดูให้ผลสอดคล้องกันหรือไม่

---

## 10. Repeated measures ใน CRD

**โจทย์ตัวอย่าง:** `example_rep_crd.csv` (วัดความสูงต้นไม้ในกระถาง `Pot` ที่ได้รับปุ๋ย `Fertilizer` ต่างกัน ณ วันที่ `D30`, `D60`, `D90`, `D120`)

### การเตรียมข้อมูล
* ต้องมี **คอลัมน์กรรมวิธี (`Fertilizer`)**, **คอลัมน์หมายเลขแปลง/กระถาง (`Pot`)**, **คอลัมน์เวลา (`Day`)**, และ **คอลัมน์ค่าที่วัด (`Height`)**
* ทุกแปลง/กระถางต้องมีข้อมูล**ครบทุกเวลา** (ห้ามมีค่าที่หายไป)
* แอปจะเรียงลำดับเวลาตามตัวเลขในป้ายชื่อให้อัตโนมัติ (เช่น `D30` ก่อน `D120` ไม่ใช่เรียงตามตัวอักษร `D120` ก่อน `D30`)

```csv
"Fertilizer","Pot","Day","Height"
"Compost",1,"D30",49.3
"Compost",1,"D60",65.9
...
```

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Repeated measures over time: CRD**
2. **2 Data**: เลือก `Pot trial: plant height of four fertilizers at 30-120 days, simulated`
3. **3 Variables**:
   * `Response variable (numeric)` = `Height`
   * `Treatment factor (between plots)` = `Fertilizer`
   * `Time: when each plot was measured` = `Day`
   * `Plot: plot (pot) number within each treatment` = `Pot`
4. กด **Run analysis**

### วิธีอ่านผล
1. **ดูผล Sphericity (Mauchly's test) ในการ์ดถัดจากตาราง ANOVA:**
   * ตาราง ANOVA แสดงค่า `p` แบบยังไม่ปรับ แต่**การตัดสินนัยสำคัญ อักษรจัดกลุ่ม และ APA report** จะใช้ค่า `p` ที่ปรับแล้วเมื่อ Mauchly's test มีนัยสำคัญ (`p < 0.05`)
   * แอปใช้ตัวคูณปรับองศาอิสระ **Greenhouse-Geisser** (หรือ **Huynh-Feldt** เมื่อ GG epsilon > 0.75) หากวัดเพียง 2 เวลา ไม่ต้องปรับ
2. **ดูปฏิสัมพันธ์ `Fertilizer:Day`:** ถ้ามีนัยสำคัญ แสดงว่าแนวโน้มความสูงตามเวลาของปุ๋ยแต่ละชนิดต่างกัน ให้ดูกราฟและเปรียบเทียบปุ๋ยในแต่ละวัน (`Fertilizer within Day`)

---

## 11. Repeated measures ใน RCBD

**โจทย์ตัวอย่าง:** `example_rep_rcbd.csv` (วัดความสูงต้นไม้ในแปลงที่มีบล็อก `Block` ได้รับปุ๋ย `Fertilizer` วัดซ้ำที่ `D30`–`D120`)

### การเตรียมข้อมูล
* เหมือน Repeated measures ใน CRD แต่เปลี่ยนจากหมายเลขกระถางเป็น **คอลัมน์บล็อก (`Block`)** โดยแต่ละ `Block × Fertilizer` คือ 1 แปลงที่ถูกวัดซ้ำทุกเวลา
* ข้อมูลต้องครบทุกเวลา ห้ามมีค่าที่หายไป

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Repeated measures over time: RCBD**
2. **2 Data**: เลือก `Plant height of four fertilizers at 30, 60, 90 and 120 days, simulated`
3. **3 Variables**:
   * `Response variable (numeric)` = `Height`
   * `Treatment factor (between plots)` = `Fertilizer`
   * `Time: when each plot was measured` = `Day`
   * `Block: group of plots holding every treatment` = `Block`
4. กด **Run analysis**

### วิธีอ่านผล
* อ่านเหมือน Repeated measures ใน CRD โดย `Error(a)` คือ `Block × Fertilizer` (ใช้ทดสอบ `Block` และ `Fertilizer`) และ `Error(b)` ใช้ทดสอบ `Day` กับ `Fertilizer:Day` ควบคู่กับผลการปรับแก้ Sphericity

---

## 12. การวิเคราะห์อื่น ๆ ในแอป

นอกจากแท็บ `Compare treatments` แล้ว แอปยังมีอีก 3 แท็บสำหรับวิเคราะห์ข้อมูลเฉพาะทาง:

| แท็บ | ไฟล์ตัวอย่าง | การเตรียมข้อมูลและการกด | วิธีอ่านผล |
| :--- | :--- | :--- | :--- |
| **Two groups** (`t-test`) | `example_sleep.csv` (`Patient`, `Drug1`, `Drug2`) | เลือกประเภทการทดสอบ (`Paired` สำหรับวัดซ้ำหน่วยเดียวกัน, `Independent` สำหรับ 2 กลุ่มอิสระ, `One sample` สำหรับเทียบค่าคงที่) แล้วเลือกคอลัมน์ตัวแปร | ดู `t`, `df`, `p-value`, ช่วงความเชื่อมั่น 95% ของผลต่าง และ `Cohen's d` (0.2 เล็ก, 0.5 ปานกลาง, 0.8 ใหญ่) แอปแสดงทั้ง Student's t, Welch's t และ Wilcoxon ให้เลือก |
| **Correlation** | `example_rice.csv` (`PP`, `PH`, `NGL`, `Yield`) หรือ `example_cars.csv` | เลือกตัวแปรตัวเลขอย่างน้อย 2 ตัว เลือกวิธี (`Pearson`, `Spearman`, `Kendall`) และวิธีปรับ `p` เมื่อทดสอบหลายคู่ | ดูค่า `r` (-1 ถึง +1) และ `p-value` ในเมทริกซ์สหสัมพันธ์ พร้อมกราฟ Scatter plot (จำไว้ว่าสหสัมพันธ์ไม่ได้แปลว่าเป็นเหตุและผล) |
| **Regression** | `example_seeding.csv` (`SeedingRate`, `GrainYield`) หรือ `example_rice.csv` | เลือกตัวแปรตาม (`y`), ตัวแปรอิสระ (`x` 1 ตัวสำหรับเส้นตรง/พหุนาม หรือหลายตัวสำหรับพหุคูณ) และกรอกค่า `x` ที่ต้องการทำนาย | ดู `F`, `p-value` ของโมเดล, `R²` / `Adjusted R²`, ค่าสัมประสิทธิ์ `b`, ค่า `VIF` (> 10 แสดงว่าตัวแปรอิสระซ้ำซ้อนกัน) และจุดสูงสุด/ต่ำสุดสำหรับสมการกำลังสอง |

---

## 13. วิเคราะห์หลายลักษณะพร้อมกัน

**โจทย์ตัวอย่าง:** `example_rcbd_traits.csv` (RCBD 4 กรรมวิธี 4 ซ้ำ วัด 3 ลักษณะ คือ `YLD`, `PHT` และ `PAN`)

งานทดลองส่วนใหญ่วัดหลายลักษณะในแปลงเดียวกัน แท็บ **All traits** รวมผลของทุกลักษณะไว้ในตารางเดียว ไม่ต้องกด Run ทีละลักษณะแล้วคัดลอกมาต่อกันเอง

### การเตรียมข้อมูล
* หนึ่งแถวต่อหนึ่งแปลงเหมือนเดิม แต่ละลักษณะแยกเป็นคอลัมน์ของตัวเอง เช่น `REP | TRT | YLD | PHT | PAN`

### ต้องกดอะไร
1. แท็บ **Compare treatments** → **Randomized complete block (RCBD)**
2. **2 Data**: เลือก `Several traits: YLD, PHT and PAN of four treatments`
3. กด **Run analysis** แล้วเปิดแท็บ **All traits**
4. เพิ่มหรือลบลักษณะในช่อง `Traits (numeric columns) to analyse` ตอนแรกแอปเลือกให้ไม่เกิน 10 ลักษณะ
5. กด **Copy table** หรือ **Download Excel**

### วิธีอ่านผล
* ตัวอักษรใช้เทียบค่าเฉลี่ยในคอลัมน์เดียวกันเท่านั้น ถ้าคอลัมน์ไหนไม่มีตัวอักษร แปลว่า F test ของลักษณะนั้นไม่มีนัยสำคัญ หรือปฏิสัมพันธ์มีนัยสำคัญ
* แถว `Assumptions` สรุปผลตรวจข้อตกลงเบื้องต้น: `ok` ผ่าน, `mild` คลาดเคลื่อนเล็กน้อยแต่ยังใช้ได้, `check` ต้องตรวจก่อนรายงาน โดยเลือกลักษณะนั้นเป็น `Response variable` กด Run แล้วดูแท็บ **Outliers & assumptions**
* ตารางนี้ใช้ ANOVA แบบมาตรฐานเสมอ แม้เลือก Welch หรือ Kruskal-Wallis ไว้ในแท็บ Results
* ถ้าลักษณะไหนวิเคราะห์ไม่ได้ เช่น ค่าหายเกิน 10% แอปจะบอกเหตุผลไว้เหนือตาราง ส่วนลักษณะอื่นยังแสดงตามปกติ
