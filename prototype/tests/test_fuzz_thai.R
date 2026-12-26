# Files as Thai researchers type them. Every case is a clean trial written in a messy way, so the right answer is known:
# each analysis must give the results of the clean file, or say what is wrong (a note or a stop). Wrong and silent fails.
# Covers all the designs, the t test, correlation and regression. Run from anywhere: Rscript prototype/tests/test_fuzz_thai.R
# (or three at a time: test_fuzz_thai.R 1/3, 2/3, 3/3)
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
app_dir <- file.path(here, "..", "app")
for (f in list.files(file.path(app_dir, "star"), "^star_.*[.]R$", full.names = TRUE)) source(f)
th_digits <- function(x) chartr("0123456789", "\u0e50\u0e51\u0e52\u0e53\u0e54\u0e55\u0e56\u0e57\u0e58\u0e59", x)
tis620 <- function(txt) { cp <- utf8ToInt(enc2utf8(txt)); as.raw(ifelse(cp >= 0x0E01 & cp <= 0x0E5B, cp - 0x0E01 + 0xA1, ifelse(cp < 128, cp, 63))) }

# ---- the clean trials ----
set.seed(77)
eff <- function(f, s = 1.5) (as.integer(factor(f)) - 1) * s
trt <- c("ปุ๋ยน้ำ", "แกลบ", "มูลวัว", "ควบคุม")
g <- function(...) expand.grid(..., stringsAsFactors = FALSE)
y2 <- function(m, s = 0.5) sprintf("%.2f", m + rnorm(length(m), 0, s))
D <- list()
d <- g(`ซ้ำ` = 1:4, `กรรมวิธี` = trt); d$`ผลผลิต` <- y2(20 + eff(d[[2]]) + eff(d[[1]], 0.6)); D$rcbd <- d
D$crd <- d
d <- g(`ซ้ำ` = 1:3, `น้ำ` = c("ให้น้ำ", "งดน้ำ"), `พันธุ์` = c("กข6", "กข15", "ดอกมะลิ")); d$`ผลผลิต` <- y2(20 + eff(d[[2]]) + eff(d[[3]]) + eff(d[[1]], 0.6)); D$split <- d
d <- g(`ซ้ำ` = 1:3, `กรรมวิธี` = trt[1:3], `อายุ` = c("30 วัน", "60 วัน", "90 วัน")); d$`ความสูง` <- y2(20 + eff(d[[2]]) + eff(d[[3]], 8) + eff(d[[1]], 0.6)); D$rep <- d
d <- g(`ซ้ำ` = 1:3, `กรรมวิธี` = trt[1:3], `สถานที่` = c("ขอนแก่น", "เชียงใหม่")); d$`ผลผลิต` <- y2(20 + eff(d[[2]]) + eff(d[[3]], 3) + eff(d[[1]], 0.6)); D$comb <- d
d <- g(`ซ้ำ` = 1:7, `กลุ่ม` = c("ฉีดพ่น", "ไม่ฉีดพ่น")); d$`น้ำหนัก` <- y2(20 + eff(d[[2]])); D$tt <- d
d <- data.frame(`แปลง` = 1:12, `ปุ๋ย` = seq(5, 60, 5)); d$`ผลผลิต` <- y2(20 + 0.3 * d[[2]], 1); d$`ความสูง` <- y2(50 + 0.8 * d[[2]], 3); D$reg <- d

run <- list(
  rcbd = function(x) star_aov(x, names(x)[3], names(x)[2], names(x)[1], design = "RCBD"),
  crd = function(x) star_aov(x, names(x)[3], names(x)[2], design = "CRD"),
  split = function(x) star_splitplot(x, names(x)[4], names(x)[2], names(x)[3], names(x)[1], design = "SplitRCBD"),
  rep = function(x) star_repeated(x, names(x)[4], names(x)[2], names(x)[3], names(x)[1], design = "RepRCBD"),
  comb = function(x) star_combined(x, names(x)[4], names(x)[2], names(x)[3], names(x)[1], design = "RCBD"),
  tt = function(x) star_ttest(x, "independent", names(x)[3], names(x)[2]),
  reg = function(x) { r <- star_regression(x, names(x)[3], names(x)[2]); r$cor <- star_correlation(x, names(x)[2:4]); r })
numbers <- function(r) unname(unlist(c(r$anova[-1], if (is.data.frame(r[["test"]])) r[["test"]][c("t", "P")], lapply(r$means, function(m) sort(m$Mean)), r$coefficients[c("Estimate", "P")])))
labels_of <- function(r) sort(unname(unlist(lapply(r$means, function(m) as.character(m$Treatment)))))

# ---- how it is typed ----
q <- function(x) ifelse(grepl("[,\"\n]", x), paste0("\"", gsub("\"", "\"\"", x), "\""), x)
lines_of <- function(d, sep = ",") c(paste(q(names(d)), collapse = sep), do.call(paste, c(lapply(d, function(v) q(as.character(v))), sep = sep)))
utf8 <- function(l, bom = FALSE, eol = "\n", ext = ".csv") { f <- tempfile(fileext = ext); writeBin(c(if (bom) as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(paste0(paste(l, collapse = eol), eol)))), f); f }
resp <- function(d) names(d)[if (names(d)[1] == "แปลง") 3 else ncol(d)]
edit <- function(d, f) { d[[resp(d)]] <- f(d[[resp(d)]]); d }
labs <- function(d) if (names(d)[1] == "แปลง") integer() else seq(2, ncol(d) - 1)
relab <- function(d, f) { for (i in labs(d)) d[[i]] <- f(d[[i]]); d }
some <- function(x, f, i = c(2, 5)) { x[i] <- f(x[i]); x }
merged <- function(d) { if (!length(labs(d))) return(d); d <- d[do.call(order, d[setdiff(seq_along(d), 1)][seq_along(labs(d))]), ]; for (i in rev(labs(d))) { k <- do.call(paste, d[labs(d)[seq_len(match(i, labs(d)))]]); d[[i]][duplicated(k)] <- "" }; d }
xlsx <- function(sheets, header = TRUE) { f <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(sheets, f, col_names = header); f }
num <- function(d) { d[[resp(d)]] <- as.numeric(d[[resp(d)]]); d }
as_rows <- function(d) { m <- rbind(names(d), as.matrix(format(d, trim = TRUE))); as.data.frame(m) }
cases <- list(
  `Thai digits everywhere` = function(d) utf8(lines_of(edit(d, th_digits))),
  `Thai digits in some cells` = function(d) utf8(lines_of(edit(d, function(x) some(x, th_digits)))),
  `Thai digits in the replication` = function(d) { d[[1]] <- th_digits(d[[1]]); utf8(lines_of(d)) },
  `decimal commas, quoted` = function(d) utf8(lines_of(edit(d, function(x) sub(".", ",", x, fixed = TRUE)))),
  `decimal commas, semicolons` = function(d) utf8(lines_of(edit(d, function(x) sub(".", ",", x, fixed = TRUE)), ";")),
  `unit after every value` = function(d) utf8(lines_of(edit(d, function(x) paste(x, "กก./ไร่")))),
  `unit after some values` = function(d) utf8(lines_of(edit(d, function(x) some(x, function(z) paste0(z, " กก."))))),
  `spaces and no-break spaces` = function(d) utf8(lines_of(relab(edit(d, function(x) paste0("\u00a0", x, " ")), function(x) some(x, function(z) paste0(z, " \u00a0"))))),
  `zero-width characters in labels` = function(d) utf8(lines_of(relab(d, function(x) some(x, function(z) paste0("\u200b", z))))),
  `decomposed sara am, double sara e` = function(d) utf8(lines_of(relab(d, function(x) some(x, function(z) gsub("\u0e49\u0e33", "\u0e4d\u0e49\u0e32", gsub("\u0e41", "\u0e40\u0e40", z)), seq(1, length(x), 2))))),
  `tone mark before nikhahit` = function(d) utf8(lines_of(relab(d, function(x) some(x, function(z) gsub("\u0e49\u0e33", "\u0e49\u0e4d\u0e32", z), seq(1, length(x), 2))))),
  `Windows-874 file` = function(d) { f <- tempfile(fileext = ".csv"); writeBin(tis620(paste(lines_of(d), collapse = "\r\n")), f); f },
  `UTF-16 Unicode text from Excel` = function(d) { f <- tempfile(fileext = ".txt"); cp <- utf8ToInt(paste(lines_of(d, "\t"), collapse = "\r\n")); writeBin(as.raw(c(0xFF, 0xFE, rbind(cp %% 256, cp %/% 256))), f); f },
  `BOM and Windows line ends` = function(d) utf8(lines_of(d), TRUE, "\r\n"),
  `title lines above` = function(d) utf8(c("การทดลองปุ๋ยในข้าว ปี 2568,,", "ผู้บันทึก: สมชาย,,", "", lines_of(d))),
  `summary rows below` = function(d) { k <- ncol(d) - 1; utf8(c(lines_of(d), paste0("ค่าเฉลี่ย", strrep(",", k), "22.1"), paste0("รวม", strrep(",", k), "353.6"), paste0("CV (%)", strrep(",", k), "4.2"), paste0("F-test", strrep(",", k), "**"))) },
  `remark lines below` = function(d) utf8(c(lines_of(d), "", "หมายเหตุ: แปลงที่ 3 น้ำท่วม", "ที่มา: งานวิจัย 2568")),
  `blank rows and columns` = function(d) { l <- paste0(lines_of(d), ",,"); utf8(c(l[1:5], strrep(",", ncol(d) + 1), l[-(1:5)], strrep(",", ncol(d) + 1), "")) },
  `remarks beside some rows` = function(d) { l <- lines_of(d); l[4] <- paste0(l[4], ",แปลงน้ำท่วม"); utf8(l) },
  `units in a second header row` = function(d) { l <- lines_of(d); utf8(c(l[1], paste0(strrep(",", ncol(d) - 1), "(กก./ไร่)"), l[-1])) },
  `header repeated in the middle` = function(d) { l <- lines_of(d); utf8(c(l[1:7], l[1], l[-(1:7)])) },
  `labels typed once (merged cells)` = function(d) utf8(lines_of(merged(d))),
  `rows in random order` = function(d) utf8(lines_of(d[sample(nrow(d)), ])),
  `inch marks in the labels` = function(d) { d <- relab(d, function(x) paste0(x, " 6\"")); utf8(c(paste(names(d), collapse = ","), do.call(paste, c(lapply(d, as.character), sep = ",")))) },
  `letters stuck to numbers` = function(d) utf8(lines_of(edit(d, function(x) paste0(x, rep(c("a", "ab", "b"), length.out = length(x)))))),
  `a dash for a missing value` = function(d) utf8(lines_of(edit(d, function(x) some(x, function(z) "-", 3)))),
  `a word for a missing value` = function(d) utf8(lines_of(edit(d, function(x) some(x, function(z) "ต้นตาย", 3)))),
  `letter O for zero` = function(d) utf8(lines_of(edit(d, function(x) some(x, function(z) sub("0", "O", sub("[.].", ".0", z)), 3)))),
  `two points in a number` = function(d) utf8(lines_of(edit(d, function(x) some(x, function(z) sub(".", "..", z, fixed = TRUE), 3)))),
  `one value 10 times too large` = function(d) utf8(lines_of(edit(d, function(x) some(x, function(z) as.character(as.numeric(z) * 100), 3)))),
  `xlsx: numbers` = function(d) xlsx(num(d)),
  `xlsx: numbers stored as text` = function(d) xlsx(d),
  `xlsx: title, blank row, merged labels` = function(d) { m <- as_rows(merged(d)); m[m == ""] <- NA; t <- m[NA, ][1:2, ]; t[1, 1] <- "ตารางบันทึกข้อมูล ปี 2568"; xlsx(rbind(t, m), FALSE) },
  `xlsx: other sheets with data` = function(d) xlsx(list(`ข้อมูล` = num(d), `สรุป` = data.frame(a = 1:3, b = 4:6))),
  `year in the labels (2567/2568)` = function(d) { i <- utils::tail(labs(d), 1); if (length(i)) d[[i]] <- paste0(d[[i]], " 1/2568"); utf8(lines_of(d)) },
  `duplicated last row` = function(d) { l <- lines_of(d); utf8(c(l, l[length(l)])) }
)
# cases whose data are not those of the clean file: a different result is right, a silent one is not
changed <- c("a dash for a missing value", "a word for a missing value", "letter O for zero", "two points in a number", "one value 10 times too large", "duplicated last row", "remark lines below")
# a t test cannot tell a copied or mistyped value from a real one: nothing to warn about beyond its normality test
quiet_ok <- c("one value 10 times too large | tt", "duplicated last row | tt")
relabelled <- c("inch marks in the labels", "year in the labels (2567/2568)")

internal <- "subscript|undefined columns|argument is of|TRUE/FALSE|not found|non-numeric|object of type|replacement has|contrasts can|NA/NaN|incorrect number|invalid '"
report <- character(); bad <- character()
shard <- as.integer(strsplit(c(commandArgs(TRUE), "1/1")[1], "/")[[1]])   # e.g. 1/3: every third way of typing
for (cn in names(cases)[seq_along(cases) %% shard[2] == shard[1] %% shard[2]]) for (dn in names(D)) {
  set.seed(1)
  key <- paste(cn, "|", dn); clean <- run[[dn]](D[[dn]])
  got <- tryCatch({ x <- star_read_table(cases[[cn]](D[[dn]])); r <- run[[dn]](x); r$read <- attr(x, "notes"); r }, error = function(e) e)
  if (inherits(got, "error")) {
    m <- conditionMessage(got); report <- c(report, paste(key, "| STOP:", m))
    if (!is.null(conditionCall(got)) || grepl(internal, m)) bad <- c(bad, paste(key, "| unclear error:", m))
    else if (!cn %in% changed) bad <- c(bad, paste(key, "| refused:", m))
    next
  }
  notes <- c(got$read, got$data_notes, got$diagnostics$messages); a <- numbers(got); b <- numbers(clean)
  same <- length(a) == length(b) && isTRUE(all.equal(a, b, tolerance = 1e-8)) && (cn %in% relabelled || identical(labels_of(got), labels_of(clean)))
  report <- c(report, paste(key, "|", if (same) "same" else "DIFFERENT", "|", paste(notes, collapse = " // ")))
  if (!same && !cn %in% changed) bad <- c(bad, paste(key, "| wrong result"))
  if (!same && cn %in% changed && !length(notes) && !key %in% quiet_ok) bad <- c(bad, paste(key, "| changed without a word"))
}
writeLines(enc2utf8(report), file.path(here, if (shard[2] > 1) sprintf("fuzz_thai_report_%d.txt", shard[1]) else "fuzz_thai_report.txt"), useBytes = TRUE)
if (length(bad)) { writeLines(enc2utf8(bad), stdout(), useBytes = TRUE); stop(length(bad), " of ", length(report), " cases failed", call. = FALSE) }
cat("ok   ", length(report), "cases (", length(cases), "ways of typing x", length(D), "analyses ): the clean results, or a clear message\n")
