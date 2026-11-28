# Thai wording of the messages the analysis code (star/star_*.R) gives in English: data checks, layout problems and the
# reasons an analysis stops. The engine keeps English (its tests, the R scripts and the Word / Excel reports use it);
# the screen shows the Thai text with the English original beneath it. Each entry is a perl regex matched anywhere in the
# message and its replacement, so a message built from several sentences is translated sentence by sentence and one
# without a pattern stays in English. Keep a pattern in step with its message when the engine's wording changes
# (test_server.R checks that every message the layout tests raise translates fully).
msg_th_rules <- c(
  # ---- reading the file ----
  "The file is empty\\." = "ไฟล์ว่างเปล่า",
  "The file needs a header row, at least two columns and one data row\\." = "ไฟล์ต้องมีแถวชื่อคอลัมน์ อย่างน้อย 2 คอลัมน์ และข้อมูลอย่างน้อย 1 แถว",
  "Column names must be non-empty and unique\\." = "ชื่อคอลัมน์ต้องไม่ว่างและไม่ซ้ำกัน",
  "Column (\\d+(?:, \\d+)*) has no name\\." = "คอลัมน์ที่ \\1 ไม่มีชื่อ",
  "The name (.+?) is used more than once\\." = "ชื่อ \\1 ถูกใช้กับมากกว่าหนึ่งคอลัมน์",
  "Repeated the label of (\\d+) merged cells? on every row (?:they|it) covers? \\((\\d+) cells? filled in\\)\\." =
    "เติมป้ายชื่อของเซลล์ที่ผสาน (merge) \\1 กลุ่มลงในทุกแถวที่เซลล์นั้นครอบคลุม (เติม \\2 เซลล์)",
  "Column (.+?): each label was typed once for (\\d+) rows \\(cells merged in Excel\\?\\), so it was repeated on the (\\d+) blank rows below it\\." =
    "คอลัมน์ \\1: ป้ายชื่อพิมพ์ไว้ครั้งเดียวต่อ \\2 แถว (อาจผสานเซลล์ใน Excel) จึงเติมลงในแถวว่างด้านล่าง \\3 แถว",
  "Skipped (\\d+) lines? above the column names: (.*)\\.$" = "ข้ามข้อความ \\1 บรรทัดที่อยู่เหนือชื่อคอลัมน์: \\2",
  "Left out (\\d+) columns? without a name holding only notes: (.*)\\.$" = "ไม่นำ \\1 คอลัมน์ที่ไม่มีชื่อและมีแต่หมายเหตุมาวิเคราะห์: \\2",
  "Skipped (\\d+) summary rows? below the data: (.*)\\.$" = "ข้ามแถวสรุป \\1 แถวที่อยู่ใต้ข้อมูล: \\2",

  # ---- the response and the label columns ----
  "The data set has no rows\\." = "ข้อมูลไม่มีแถวเลย",
  "The response '([^']*)' contains no numbers\\. Choose a numeric column\\." = "คอลัมน์ผลตอบสนอง '\\1' ไม่มีค่าที่เป็นตัวเลข โปรดเลือกคอลัมน์ที่เป็นตัวเลข",
  "The response '([^']*)' is mostly text \\((\\d+) of (\\d+) entries are not numbers, e\\.g\\. (.*?)\\)\\. Choose a numeric column\\." =
    "คอลัมน์ผลตอบสนอง '\\1' ส่วนใหญ่เป็นข้อความ (\\2 จาก \\3 ค่าไม่ใช่ตัวเลข เช่น \\4) โปรดเลือกคอลัมน์ที่เป็นตัวเลข",
  "Response '([^']*)': (\\d+) text value\\(s\\) were read as numbers \\(e\\.g\\. (.*?)\\)\\.(?= |$)" = "ผลตอบสนอง '\\1': อ่านค่าที่เก็บเป็นข้อความให้เป็นตัวเลข \\2 ค่า (เช่น \\3)",
  "Response '([^']*)': (\\d+) value\\(s\\) are not numbers and were treated as missing \\(e\\.g\\. (.*?), row (\\d+)\\)\\." =
    "ผลตอบสนอง '\\1': มี \\2 ค่าที่ไม่ใช่ตัวเลข จึงถือเป็นค่าที่หายไป (เช่น \\3 แถวที่ \\4)",
  "The treatment combinations have unequal numbers of plots, so the main effects use type II sums of squares: each factor is adjusted for the other, so the order of the factors does not matter, and the sums of squares do not add up to the total\\." =
    "แต่ละชุดกรรมวิธีมีจำนวนแปลงไม่เท่ากัน อิทธิพลหลักจึงใช้ผลบวกกำลังสองแบบ type II คือแต่ละปัจจัยถูกปรับด้วยอีกปัจจัยหนึ่ง ลำดับของปัจจัยจึงไม่มีผล และผลบวกกำลังสองของแต่ละแถวรวมกันไม่เท่ากับผลรวมทั้งหมด",
  "Response '([^']*)' has negative values or a mean of zero or less, so its CV is not meaningful\\." =
    "ผลตอบสนอง '\\1' มีค่าติดลบหรือค่าเฉลี่ยไม่เกินศูนย์ ค่า CV จึงไม่มีความหมาย",
  "Response '([^']*)': (\\d+) infinite value\\(s\\) were treated as missing\\." = "ผลตอบสนอง '\\1': ค่าอนันต์ \\2 ค่าถือเป็นค่าที่หายไป",
  "Column '([^']*)': extra spaces were removed from (\\d+) label\\(s\\)\\." = "คอลัมน์ '\\1': ลบช่องว่างที่เกินออกจากป้ายชื่อ \\2 ค่า",
  "Column '([^']*)': labels that differ only in upper/lower case are treated as different levels \\((.*?)\\)\\. Check for typing errors\\." =
    "คอลัมน์ '\\1': ป้ายชื่อที่ต่างกันแค่ตัวพิมพ์ใหญ่/เล็กถูกนับเป็นคนละระดับ (\\2) โปรดตรวจว่าพิมพ์ผิดหรือไม่",
  "Column '([^']*)': (\\d+) row\\(s\\) have no label\\." = "คอลัมน์ '\\1': มี \\2 แถวที่ไม่มีป้ายชื่อ",
  "(\\d+) row\\(s\\) with a missing treatment or block label were removed \\(row (.*?)\\)\\.(?= |$)" = "ตัดแถวที่ไม่มีชื่อกรรมวิธีหรือบล็อกออก \\1 แถว (แถวที่ \\2)",
  "No rows are left after removing rows with missing treatment or block labels\\." = "ไม่เหลือข้อมูลหลังตัดแถวที่ไม่มีชื่อกรรมวิธีหรือบล็อกออก",
  "Response '([^']*)' has (\\d+) missing value\\(s\\) out of (\\d+) rows\\." = "ผลตอบสนอง '\\1' มีค่าที่หายไป \\2 ค่า จากทั้งหมด \\3 แถว",
  "The response '([^']*)' needs at least 3 non-missing values\\." = "ผลตอบสนอง '\\1' ต้องมีค่าที่ไม่ว่างอย่างน้อย 3 ค่า",
  "The response '([^']*)' is constant; there is nothing to analyse\\." = "ผลตอบสนอง '\\1' มีค่าเท่ากันทุกแถว จึงไม่มีอะไรให้วิเคราะห์",
  "The factor '([^']*)' needs at least two levels \\(it has (\\d+)\\)\\." = "ปัจจัย '\\1' ต้องมีอย่างน้อย 2 ระดับ (ตอนนี้มี \\2 ระดับ)",
  "The factor '([^']*)' has a different level on every row \\((\\d+) levels\\); it looks like an ID or a continuous measurement, not a treatment\\." =
    "ปัจจัย '\\1' มีค่าไม่ซ้ำกันเลยทุกแถว (\\2 ระดับ) ดูเหมือนเป็นรหัสหรือค่าที่วัดได้ ไม่ใช่กรรมวิธี",
  "If it is the treatment, each treatment has a single plot: an analysis of variance needs replicated plots\\." =
    "ถ้าคอลัมน์นี้เป็นกรรมวิธีจริง แสดงว่าแต่ละกรรมวิธีมีแปลงเดียว การวิเคราะห์ความแปรปรวนต้องมีแปลงซ้ำ",
  "Column '([^']*)' has (\\d+) levels for (\\d+) rows; check that this is a treatment factor\\." = "คอลัมน์ '\\1' มี \\2 ระดับจากข้อมูล \\3 แถว โปรดตรวจว่าเป็นคอลัมน์กรรมวิธีจริง",
  "The block column '([^']*)' needs at least two levels\\." = "คอลัมน์บล็อก '\\1' ต้องมีอย่างน้อย 2 ระดับ",
  "(\\d+) of (\\d+) rows are used in the analysis\\." = "ใช้ข้อมูลในการวิเคราะห์ \\1 จาก \\2 แถว",

  # ---- analysis of variance ----
  "Choose at least one treatment factor\\." = "โปรดเลือกปัจจัยกรรมวิธีอย่างน้อย 1 ปัจจัย",
  "Only one or two treatment factors are supported so far\\." = "ขณะนี้รองรับปัจจัยกรรมวิธีได้ 1 หรือ 2 ปัจจัยเท่านั้น",
  "An RCBD analysis needs a block column\\." = "การวิเคราะห์ RCBD ต้องมีคอลัมน์บล็อก",
  "Some treatment combinations have no observations; the design must be complete\\." = "บางชุดกรรมวิธีไม่มีข้อมูลเลย แผนการทดลองต้องมีครบทุกชุด",
  "The (\\d+) row\\(s\\) with a missing response were left out of the analysis\\." = "ไม่นำ \\1 แถวที่ไม่มีค่าผลตอบสนองมาวิเคราะห์",
  "(\\d+) missing response value\\(s\\) were estimated by least squares \\(Yates' missing-plot method: the values predicted by lm\\(\\) fitted to the observed data\\); the error degrees of freedom are reduced by (\\d+)\\." =
    "ประมาณค่าแปลงที่หาย \\1 ค่าด้วยวิธีกำลังสองน้อยสุด (วิธีของ Yates: ค่าทำนายจาก lm() ที่ฟิตกับข้อมูลที่มีอยู่) และลดองศาอิสระของความคลาดเคลื่อนลง \\2",
  "There are no error degrees of freedom: each treatment needs more than one plot \\(replication\\) to test differences\\." =
    "ไม่มีองศาอิสระของความคลาดเคลื่อน แต่ละกรรมวิธีต้องมีมากกว่า 1 แปลง (ซ้ำ) จึงจะทดสอบความแตกต่างได้",
  "The error variance is zero: every plot equals the mean of its treatment, so F and P cannot be computed\\. Check that the response column holds the plot values and not treatment means repeated on each row\\." =
    "ความแปรปรวนของความคลาดเคลื่อนเป็นศูนย์ ทุกแปลงมีค่าเท่ากับค่าเฉลี่ยของกรรมวิธีพอดี จึงคำนวณ F และ P ไม่ได้ โปรดตรวจว่าคอลัมน์ผลตอบสนองเป็นค่ารายแปลง ไม่ใช่ค่าเฉลี่ยของกรรมวิธีที่ใส่ซ้ำทุกแถว",
  "(\\d+) treatment\\(s\\) have a single observation \\((.*?)\\); their means have no replication and the comparisons involving them are weak\\." =
    "มี \\1 กรรมวิธีที่มีข้อมูลเพียงค่าเดียว (\\2) ค่าเฉลี่ยของกรรมวิธีนั้นจึงไม่มีซ้ำ และการเปรียบเทียบที่เกี่ยวข้องมีความน่าเชื่อถือต่ำ",
  "The data are unbalanced: an RCBD needs one plot per treatment in each block\\." = "ข้อมูลไม่สมดุล: RCBD ต้องมีกรรมวิธีละ 1 แปลงในทุกบล็อก",
  "Too many missing values: (\\d+) of (\\d+) plots \\(more than 10%\\) have no response\\. Missing values can be estimated for up to 10% of the plots\\." =
    "ค่าที่หายไปมากเกินไป: \\1 จาก \\2 แปลง (เกิน 10%) ไม่มีค่าผลตอบสนอง ซึ่งประมาณค่าแทนได้ไม่เกิน 10% ของจำนวนแปลง",
  "(\\d+) of them have no row in the data\\." = "ในจำนวนนี้มี \\1 แปลงที่ไม่มีแถวอยู่ในข้อมูลเลย",
  "The layout is not complete: an RCBD needs every treatment in every block\\." = "ผังข้อมูลไม่ครบ: RCBD ต้องมีครบทุกกรรมวิธีในทุกบล็อก",
  " ?\\(Plots with no row are treated as missing, and at most 10% can be estimated; here (\\d+) of (\\d+)\\.\\)" =
    " (แปลงที่ไม่มีแถวในข้อมูลจะถือเป็นค่าที่หายไป ซึ่งประมาณค่าแทนได้ไม่เกิน 10% ในข้อมูลนี้มี \\1 จาก \\2 แปลง)",
  "The missing values cannot be estimated: a treatment or block has too few observed plots\\." = "ประมาณค่าที่หายไปไม่ได้ เพราะบางกรรมวิธีหรือบล็อกมีแปลงที่มีข้อมูลน้อยเกินไป",

  # ---- layout problems (.star_layout_problem) ----
  "(\\d+) combination\\(s\\) have no row: (.*?)\\.(?= |$)" = "มี \\1 ชุดที่ไม่มีข้อมูล: \\2",
  "(\\d+) combination\\(s\\) have more than one row: (.*?)\\.(?= |$)" = "มี \\1 ชุดที่มีข้อมูลมากกว่า 1 แถว: \\2",
  "; and (\\d+) more" = "; และอีก \\1 ชุด",
  "In ([^,]+?), (.+?) appear\\(s\\) with only some levels of (.+?): check these labels for a typing error\\." =
    "ในคอลัมน์ \\1 ป้ายชื่อ \\2 พบเพียงในบางระดับของ \\3 โปรดตรวจว่าพิมพ์ชื่อผิดหรือไม่",
  "No level of (.+?) appears with every level of (.+?): check that the right columns are chosen \\(in a complete layout every block holds every treatment\\)\\." =
    "ไม่มีระดับใดของ \\1 ที่พบครบกับทุกระดับของ \\2 โปรดตรวจว่าเลือกคอลัมน์ถูกต้อง (ในแผนที่สมบูรณ์ ทุกบล็อกต้องมีครบทุกกรรมวิธี)",
  "In ([^,]+?), (.+?) differ only in upper/lower case and are read as different labels\\." =
    "ในคอลัมน์ \\1 ป้ายชื่อ \\2 ต่างกันแค่ตัวพิมพ์ใหญ่/เล็ก จึงถูกนับเป็นคนละระดับ",
  "' and '" = "' กับ '",

  # ---- split plot ----
  "A split-plot analysis needs exactly one main-plot factor and one sub-plot factor\\." = "การวิเคราะห์ split plot ต้องมีปัจจัยแปลงหลัก 1 ปัจจัย และปัจจัยแปลงย่อย 1 ปัจจัย",
  "A split plot in CRD needs a replication column \\(the number of each main plot within its level of the main-plot factor\\)\\." =
    "split plot ใน CRD ต้องมีคอลัมน์ซ้ำ (หมายเลขของแปลงหลักแต่ละแปลงภายในระดับของปัจจัยแปลงหลัก)",
  "A split-plot analysis needs a block \\(replication\\) column\\." = "การวิเคราะห์ split plot ต้องมีคอลัมน์บล็อก (ซ้ำ)",
  "The response has (\\d+) missing value\\(s\\); the split-plot analysis needs a complete, balanced layout\\. Remove or fill them in and try again\\." =
    "ผลตอบสนองมีค่าที่หายไป \\1 ค่า การวิเคราะห์ split plot ต้องมีข้อมูลครบและสมดุล โปรดตัดแถวนั้นออกหรือเติมค่าแล้วลองใหม่",
  "The layout is not complete and balanced: each (.+?) combination must appear exactly once\\." = "ผังข้อมูลไม่ครบหรือไม่สมดุล: แต่ละชุด \\1 ต้องมีข้อมูลพอดี 1 แถว",
  "Could not fit this split-plot model\\." = "ฟิตโมเดล split plot นี้ไม่ได้",

  # ---- combined analysis ----
  "A combined analysis needs exactly one treatment factor\\." = "การวิเคราะห์รวมต้องมีปัจจัยกรรมวิธี 1 ปัจจัยพอดี",
  "A combined analysis needs an environment column \\(site, season or year\\)\\." = "การวิเคราะห์รวมต้องมีคอลัมน์สภาพแวดล้อม (สถานที่ ฤดู หรือปี)",
  "A combined RCBD analysis needs a block \\(replication\\) column\\." = "การวิเคราะห์รวมแบบ RCBD ต้องมีคอลัมน์บล็อก (ซ้ำ)",
  "The environment column '([^']*)' needs at least two levels\\." = "คอลัมน์สภาพแวดล้อม '\\1' ต้องมีอย่างน้อย 2 ระดับ",
  "With only (\\d+) environments the treatment is tested with (\\d+) error degrees of freedom \\(the (.+?) x (.+?) interaction\\), so the test has little power; random environments need more sites or years\\." =
    "มีสภาพแวดล้อมเพียง \\1 แห่ง/ครั้ง การทดสอบกรรมวิธีจึงมีองศาอิสระของความคลาดเคลื่อนเพียง \\2 (จากปฏิสัมพันธ์ \\3 × \\4) อำนาจการทดสอบต่ำ การถือว่าสภาพแวดล้อมเป็นอิทธิพลสุ่มควรมีหลายสถานที่หรือหลายปี",
  "Every treatment must appear in every environment\\." = "ทุกกรรมวิธีต้องมีข้อมูลในทุกสภาพแวดล้อม",
  "Some are missing \\(a missing yield also counts\\); estimate or remove them and try again\\." = "บางชุดขาดหายไป (ค่าผลผลิตที่ว่างก็นับด้วย) โปรดประมาณค่าหรือตัดออกแล้วลองใหม่",
  "Could not fit the combined model\\." = "ฟิตโมเดลการวิเคราะห์รวมไม่ได้",

  # ---- repeated measures ----
  "A repeated-measures analysis needs exactly one treatment factor and one time factor\\." = "การวิเคราะห์วัดซ้ำต้องมีปัจจัยกรรมวิธี 1 ปัจจัย และปัจจัยเวลา 1 ปัจจัย",
  "A repeated-measures analysis in CRD needs a plot column \\(the number of each plot within its treatment: 1, 2, 3, \\.\\.\\.\\)\\." =
    "การวิเคราะห์วัดซ้ำใน CRD ต้องมีคอลัมน์แปลง (หมายเลขแปลงภายในแต่ละกรรมวิธี: 1, 2, 3, ...)",
  "A repeated-measures analysis in RCBD needs a block \\(replication\\) column\\." = "การวิเคราะห์วัดซ้ำใน RCBD ต้องมีคอลัมน์บล็อก (ซ้ำ)",
  "The response has (\\d+) missing value\\(s\\); the repeated-measures analysis needs every plot measured at every time\\. Remove the plots with missing values or fill them in and try again\\." =
    "ผลตอบสนองมีค่าที่หายไป \\1 ค่า การวิเคราะห์วัดซ้ำต้องมีข้อมูลของทุกแปลงในทุกครั้งที่วัด โปรดตัดแปลงที่มีค่าที่หายไปออกหรือเติมค่าแล้วลองใหม่",
  "The time factor needs at least two times\\." = "ปัจจัยเวลาต้องมีอย่างน้อย 2 ครั้ง",
  "The layout is not complete: each plot \\((.+?)\\) must have exactly one value at each level of (.+?)\\.(?= |$)" = "ผังข้อมูลไม่ครบ: แต่ละแปลง (\\1) ต้องมีค่าพอดี 1 ค่าในแต่ละระดับของ \\2",

  # ---- shared column checks ----
  "Column '([^']*)' not found\\." = "ไม่พบคอลัมน์ '\\1'",
  "(.+?) must be different columns\\." = "\\1 ต้องเป็นคนละคอลัมน์กัน",

  # ---- t test ----
  "A paired t test needs two numeric columns \\(the two measurements on each unit\\)\\." = "paired t-test ต้องมีคอลัมน์ตัวเลข 2 คอลัมน์ (ค่าที่วัด 2 ครั้งจากหน่วยเดียวกัน)",
  "(\\d+) row\\(s\\) without both '([^']*)' and '([^']*)' were left out \\(e\\.g\\. row (\\d+)\\)\\." = "ไม่นำ \\1 แถวที่ไม่มีค่าครบทั้ง '\\2' และ '\\3' มาวิเคราะห์ (เช่น แถวที่ \\4)",
  "A paired t test needs at least two complete pairs\\." = "paired t-test ต้องมีข้อมูลครบคู่อย่างน้อย 2 คู่",
  "All differences are equal, so the paired t test cannot be computed\\." = "ผลต่างทุกคู่เท่ากัน จึงคำนวณ paired t-test ไม่ได้",
  "An independent t test needs a numeric response and a group column\\." = "independent t-test ต้องมีคอลัมน์ผลตอบสนองที่เป็นตัวเลข และคอลัมน์กลุ่ม",
  "The group column '([^']*)' has (\\d+) groups; choose the two to compare \\(or use analysis of variance for more than two\\)\\." =
    "คอลัมน์กลุ่ม '\\1' มี \\2 กลุ่ม โปรดเลือก 2 กลุ่มที่จะเปรียบเทียบ (ถ้ามากกว่า 2 กลุ่มให้ใช้การวิเคราะห์ความแปรปรวน)",
  "Choose exactly two different groups to compare\\." = "โปรดเลือก 2 กลุ่มที่ต่างกันเพื่อเปรียบเทียบ",
  "Group '([^']*)' is not in the column '([^']*)'\\." = "ไม่พบกลุ่ม '\\1' ในคอลัมน์ '\\2'",
  "(\\d+) row\\(s\\) without a value of '([^']*)' were left out \\(e\\.g\\. row (\\d+)\\)\\." = "ไม่นำ \\1 แถวที่ไม่มีค่าของ '\\2' มาวิเคราะห์ (เช่น แถวที่ \\3)",
  "Only groups '([^']*)' and '([^']*)' of '([^']*)' are compared; the other (\\d+) group\\(s\\) were left out\\." =
    "เปรียบเทียบเฉพาะกลุ่ม '\\1' และ '\\2' ของ '\\3' ส่วนอีก \\4 กลุ่มไม่ได้นำมาวิเคราะห์",
  "(\\d+) row\\(s\\) without a group were left out\\." = "ไม่นำ \\1 แถวที่ไม่มีกลุ่มมาวิเคราะห์",
  "Each group needs at least two observations\\." = "แต่ละกลุ่มต้องมีข้อมูลอย่างน้อย 2 ค่า",
  "Both groups are constant, so the t test cannot be computed\\." = "ทั้งสองกลุ่มมีค่าเท่ากันทุกตัว จึงคำนวณ t-test ไม่ได้",
  "A one-sample t test needs a numeric response\\." = "one-sample t-test ต้องมีคอลัมน์ผลตอบสนองที่เป็นตัวเลข",
  "The test value must be a single number\\." = "ค่าที่ใช้ทดสอบต้องเป็นตัวเลขเพียงค่าเดียว",
  "A one-sample t test needs at least two observations\\." = "one-sample t-test ต้องมีข้อมูลอย่างน้อย 2 ค่า",
  "All values are equal, so the t test cannot be computed\\." = "ทุกค่าเท่ากัน จึงคำนวณ t-test ไม่ได้",

  # ---- correlation ----
  "The variable '([^']*)' contains no numbers\\." = "ตัวแปร '\\1' ไม่มีค่าที่เป็นตัวเลข",
  "The variable '([^']*)' is mostly text \\(e\\.g\\. (.*?)\\); choose a numeric column\\." = "ตัวแปร '\\1' ส่วนใหญ่เป็นข้อความ (เช่น \\2) โปรดเลือกคอลัมน์ที่เป็นตัวเลข",
  "Variable '([^']*)': (\\d+) value\\(s\\) are not numbers and were treated as missing \\(e\\.g\\. (.*?), row (\\d+)\\)\\." =
    "ตัวแปร '\\1': มี \\2 ค่าที่ไม่ใช่ตัวเลข จึงถือเป็นค่าที่หายไป (เช่น \\3 แถวที่ \\4)",
  "Variable '([^']*)': (\\d+) infinite value\\(s\\) were treated as missing\\." = "ตัวแปร '\\1': ค่าอนันต์ \\2 ค่าถือเป็นค่าที่หายไป",
  "Choose at least two variables\\." = "โปรดเลือกตัวแปรอย่างน้อย 2 ตัว",
  "The variable '([^']*)' is constant \\(or has fewer than two values\\); it cannot be correlated\\." = "ตัวแปร '\\1' มีค่าเท่ากันทุกแถว (หรือมีน้อยกว่า 2 ค่า) จึงหาสหสัมพันธ์ไม่ได้",
  "Some pairs have fewer than 10 observations; correlations from so few points are unreliable\\." = "บางคู่มีข้อมูลน้อยกว่า 10 ค่า สหสัมพันธ์ที่คำนวณจากข้อมูลน้อยขนาดนี้เชื่อถือได้ต่ำ",
  "Some correlations could not be computed \\(fewer than 3 complete pairs\\)\\." = "บางคู่คำนวณสหสัมพันธ์ไม่ได้ (มีข้อมูลครบคู่น้อยกว่า 3 คู่)",
  "Rows with a missing value are left out pair by pair, so N differs between pairs\\." = "แถวที่มีค่าที่หายไปถูกตัดออกทีละคู่ จำนวนข้อมูล (N) ของแต่ละคู่จึงไม่เท่ากัน",

  # ---- regression ----
  "Choose at least one predictor\\." = "โปรดเลือกตัวแปรอิสระอย่างน้อย 1 ตัว",
  "A polynomial \\(degree > 1\\) needs exactly one predictor\\." = "สมการพหุนาม (กำลังมากกว่า 1) ต้องมีตัวแปรอิสระเพียง 1 ตัว",
  "(\\d+) of (\\d+) rows have a missing value and were left out \\(row (.*?)\\)\\.(?= |$)" = "ตัด \\1 จาก \\2 แถวที่มีค่าที่หายไปออก (แถวที่ \\3)",
  "Too few complete rows \\((\\d+)\\) for a model with (\\d+) predictor term\\(s\\); at least (\\d+) are needed\\." =
    "ข้อมูลที่ครบมีเพียง \\1 แถว น้อยเกินไปสำหรับโมเดลที่มี \\2 พจน์ ต้องมีอย่างน้อย \\3 แถว",
  "The variable '([^']*)' is constant; it cannot be used in a regression\\." = "ตัวแปร '\\1' มีค่าเท่ากันทุกแถว จึงใช้ในการถดถอยไม่ได้",
  "The predictors are perfectly collinear \\((.*?) add no information\\); remove one of them\\." = "ตัวแปรอิสระสัมพันธ์กันสมบูรณ์ (\\1 ไม่ได้เพิ่มข้อมูลใหม่) โปรดตัดตัวใดตัวหนึ่งออก",
  "Variance inflation factor above 10 for (.*?): these predictors are strongly correlated with the others, so their individual estimates are unstable\\." =
    "ค่า VIF เกิน 10 สำหรับ \\1 ตัวแปรเหล่านี้สัมพันธ์กับตัวแปรอื่นสูงมาก ค่าประมาณของแต่ละตัวจึงไม่เสถียร",
  "Only (\\d+) rows for (\\d+) predictor term\\(s\\); fewer than 10 rows per term makes the estimates unreliable\\." =
    "มีข้อมูลเพียง \\1 แถวสำหรับ \\2 พจน์ น้อยกว่า 10 แถวต่อพจน์ ค่าประมาณจึงเชื่อถือได้ต่ำ",

  # ---- rank-based tests, trimmed means, Welch ----
  "The rank-based test needs exactly one treatment factor\\." = "การทดสอบแบบอันดับต้องมีปัจจัยกรรมวิธี 1 ปัจจัยพอดี",
  "The treatment needs at least two levels\\." = "กรรมวิธีต้องมีอย่างน้อย 2 ระดับ",
  "The Friedman test needs exactly one observation of each treatment in each block\\." = "Friedman test ต้องมีข้อมูลกรรมวิธีละ 1 ค่าพอดีในทุกบล็อก",
  "The trimmed-means comparison needs exactly one treatment factor\\." = "การเปรียบเทียบค่าเฉลี่ยตัดปลายต้องมีปัจจัยกรรมวิธี 1 ปัจจัยพอดี",
  "Too few observations per treatment for trimmed means \\(at least 3 are needed\\)\\." = "ข้อมูลต่อกรรมวิธีน้อยเกินไปสำหรับค่าเฉลี่ยตัดปลาย (ต้องมีอย่างน้อย 3 ค่า)",
  "Too few observations for trimmed means \\(at least 3 per group\\)\\." = "ข้อมูลน้อยเกินไปสำหรับค่าเฉลี่ยตัดปลาย (ต้องมีอย่างน้อยกลุ่มละ 3 ค่า)",
  "Too few observations for trimmed means \\(at least 3\\)\\." = "ข้อมูลน้อยเกินไปสำหรับค่าเฉลี่ยตัดปลาย (ต้องมีอย่างน้อย 3 ค่า)",
  "Welch's ANOVA needs exactly one treatment factor\\." = "Welch's ANOVA ต้องมีปัจจัยกรรมวิธี 1 ปัจจัยพอดี",
  "Welch's ANOVA needs at least two observations of every treatment\\." = "Welch's ANOVA ต้องมีข้อมูลอย่างน้อย 2 ค่าในทุกกรรมวิธี",

  # ---- prefixes the screens put before an engine message ----
  "^Welch's ANOVA could not be run: " = "วิเคราะห์ Welch's ANOVA ไม่ได้: ",
  "^The trimmed-means comparison could not be run: " = "เปรียบเทียบค่าเฉลี่ยตัดปลายไม่ได้: ",
  "^The rank-based test could not be run: " = "ทดสอบแบบอันดับไม่ได้: ",
  "^The trimmed-means test could not be run: " = "ทดสอบค่าเฉลี่ยตัดปลายไม่ได้: "
)

# the Thai wording of one message; the message itself when no pattern applies
msg_th <- function(msg) {
  out <- msg
  for (i in seq_along(msg_th_rules)) out <- gsub(names(msg_th_rules)[i], msg_th_rules[[i]], out, perl = TRUE)
  out
}
# a message for the screen: the Thai wording, with the English original in small grey text when they differ
msg_ui <- function(msg) {
  if (!is.character(msg) || length(msg) != 1) return(msg) # already a tag
  th <- msg_th(msg)
  if (identical(th, msg)) return(msg)
  tagList(th, div(class = "small text-muted mt-1", lang = "en", msg))
}
