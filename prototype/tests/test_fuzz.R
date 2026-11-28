# Fuzz test generator and runner for RDstat (feeds weird CSVs into testServer)
# Run from anywhere: Rscript prototype/tests/test_fuzz.R

here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
app_dir <- normalizePath(file.path(here, "..", "app"))
fuzz_dir <- file.path(here, "fuzz_data")
dir.create(fuzz_dir, showWarnings = FALSE, recursive = TRUE)
# Clean old fuzz files
unlink(list.files(fuzz_dir, full.names = TRUE))

write_raw <- function(name, raw_bytes) {
  p <- file.path(fuzz_dir, name)
  writeBin(raw_bytes, p)
  p
}
write_utf8 <- function(name, text, bom = FALSE) {
  b <- charToRaw(enc2utf8(paste(text, collapse = "\n")))
  if (bom) b <- c(as.raw(c(0xEF, 0xBB, 0xBF)), b)
  write_raw(name, b)
}
# Encode UTF-8 string to TIS-620 / Windows-874 bytes for Thai characters
utf8_to_tis620 <- function(txt) {
  cp <- utf8ToInt(enc2utf8(txt))
  b <- integer(length(cp))
  for (i in seq_along(cp)) {
    if (cp[i] < 128L) b[i] <- cp[i]
    else if (cp[i] >= 0x0E01L && cp[i] <= 0x0E5BL) b[i] <- cp[i] - 0x0E01L + 0xA1L
    else b[i] <- 63L # '?'
  }
  as.raw(b)
}

# Helper to build a valid 3x4 RCBD base
base_rcbd <- function() {
  expand.grid(Rep = 1:3, Trt = c("T1", "T2", "T3", "T4"), stringsAsFactors = FALSE) |>
    transform(Yield = c(10.1, 10.5, 10.2, 12.0, 12.4, 11.9, 14.1, 14.5, 13.9, 11.1, 11.4, 11.0))
}
df_to_lines <- function(df, sep = ",") {
  hdr <- paste(names(df), collapse = sep)
  rows <- apply(df, 1, function(r) paste(r, collapse = sep))
  c(hdr, rows)
}

# ---- 1. File-level & encoding fuzz cases ----
write_raw("01_empty_0bytes.csv", raw(0))
write_utf8("02_whitespace_only.csv", c("   ", "\t  ", ""))
write_utf8("03_header_only.csv", "Rep,Trt,Yield")
write_utf8("04_one_column.csv", c("Yield", "10", "12", "14"))
write_utf8("05_duplicate_colnames.csv", c("Rep,Trt,Trt", "1,A,10", "2,A,12", "1,B,14", "2,B,16"))
write_utf8("06_empty_colname.csv", c("Rep,,Yield", "1,A,10", "2,A,12", "1,B,14", "2,B,16"))
write_utf8("07_utf8_bom.csv", df_to_lines(base_rcbd()), bom = TRUE)
write_utf8("08_thai_cols_utf8.csv", c(
  "ซ้ำ,กรรมวิธี,ผลผลิต",
  "1,พันธุ์ ก,4500", "2,พันธุ์ ก,4600", "3,พันธุ์ ก,4550",
  "1,พันธุ์ ข,5100", "2,พันธุ์ ข,5260", "3,พันธุ์ ข,5120"
))
write_raw("09_thai_tis620.csv", utf8_to_tis620(paste(c(
  "ซ้ำ,กรรมวิธี,ผลผลิต",
  "1,ก,10.1", "2,ก,10.5", "3,ก,10.2",
  "1,ข,12.0", "2,ข,12.4", "3,ข,11.9"
), collapse = "\n")))
# UTF-16LE with BOM
u16_txt <- paste(c("Rep,Trt,Yield", "1,A,10", "2,A,11", "3,A,12", "1,B,15", "2,B,17", "3,B,16"), collapse = "\r\n")
u16_cp <- utf8ToInt(u16_txt)
u16_raw <- as.raw(c(0xFF, 0xFE, as.vector(rbind(u16_cp %% 256L, u16_cp %/% 256L))))
write_raw("10_utf16le_bom.csv", u16_raw)

# ---- 2. Delimiters & decimal commas ----
write_utf8("11_semicolon_decimal_comma.csv", c(
  "Rep;Trt;Yield",
  "1;A;10,1", "2;A;10,5", "3;A;10,2",
  "1;B;12,0", "2;B;12,4", "3;B;11,9"
))
write_utf8("12_tab_delimited.csv", df_to_lines(base_rcbd(), sep = "\t"))
write_utf8("13_pipe_delimited.csv", df_to_lines(base_rcbd(), sep = "|"))
write_utf8("14_quoted_decimal_comma_in_csv.csv", c(
  "Rep,Trt,Yield",
  '1,A,"10,1"', '2,A,"10,5"', '3,A,"10,2"',
  '1,B,"12,0"', '2,B,"12,4"', '3,B,"11,9"'
))
write_utf8("15_thousands_separator.csv", c(
  "Rep,Trt,Yield",
  '1,A,"1,250.5"', '2,A,"1,300.0"', '3,A,"1,280.2"',
  '1,B,"1,500.5"', '2,B,"1,520.0"', '3,B,"1,490.8"'
))
write_utf8("16_euro_thousands_comma_dec.csv", c(
  "Rep;Trt;Yield",
  "1;A;1.250,5", "2;A;1.300,0", "3;A;1.280,2",
  "1;B;1.500,5", "2;B;1.520,0", "3;B;1.490,8"
))
write_utf8("17_units_in_numbers.csv", c(
  "Rep,Trt,Yield",
  "1,A,10.1 kg", "2,A,10.5kg", "3,A,10.2 kg",
  "1,B,12.0 kg", "2,B,12.4%", "3,B,$11.9"
))
write_utf8("18_thai_units_in_numbers.csv", c(
  "Rep,Trt,Yield",
  "1,A,10.1 กก.", "2,A,10.5 กก.", "3,A,10.2 กก.",
  "1,B,12.0 กก.", "2,B,12.4 กก.", "3,B,11.9 กก."
))

# ---- 3. Extra title rows, summary rows, notes, merged-like blanks ----
write_utf8("19_title_lines_above.csv", c(
  "Experiment: Rice Yield Trial 2026,,",
  "Location: Chiang Mai,,",
  ",,,",
  df_to_lines(base_rcbd())
))
write_utf8("20_summary_rows_below.csv", c(
  df_to_lines(base_rcbd()),
  "Mean,,12.0",
  "CV,,4.5"
))
write_utf8("21_thai_summary_row_below.csv", c(
  df_to_lines(base_rcbd()),
  "เฉลี่ย,,12.0",
  "รวม,,144.0"
))
write_utf8("22_notes_col_unnamed.csv", c(
  "Rep,Trt,Yield,",
  "1,A,10.1,damaged", "2,A,10.5,", "3,A,10.2,",
  "1,B,12.0,", "2,B,12.4,ok", "3,B,11.9,"
))
write_utf8("23_merged_like_blanks.csv", c(
  "Trt,Rep,Yield",
  "A,1,10.1", ",2,10.5", ",3,10.2",
  "B,1,12.0", ",2,12.4", ",3,11.9"
))
write_utf8("24_ragged_rows_short.csv", c(
  "Rep,Trt,Yield",
  "1,A,10.1", "2,A", "3,A,10.2",
  "1,B,12.0", "2,B,12.4", "3,B,11.9"
))
write_utf8("25_ragged_rows_long.csv", c(
  "Rep,Trt,Yield",
  "1,A,10.1", "2,A,10.5,extra1,extra2", "3,A,10.2",
  "1,B,12.0", "2,B,12.4", "3,B,11.9"
))

# ---- 4. Missing values & text mixed in numeric columns ----
d <- base_rcbd(); d$Yield[1] <- NA
write_utf8("26_one_missing_rcbd.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1:2] <- NA # 2/12 = 16.7% > 10%
write_utf8("27_two_missing_rcbd_gt10pct.csv", df_to_lines(d))
d <- base_rcbd(); d <- d[-1, ] # 1 absent row (8.3% <= 10%)
write_utf8("28_one_absent_row_rcbd.csv", df_to_lines(d))
d <- base_rcbd(); d <- d[-(1:2), ] # 2 absent rows (>10%)
write_utf8("29_two_absent_rows_rcbd.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[d$Trt == "T1"] <- NA # whole treatment missing
write_utf8("30_whole_trt_missing.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[d$Rep == 1] <- NA # whole block missing
write_utf8("31_whole_block_missing.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[c(1, 5)] <- c("n/a", "missing")
write_utf8("32_na_strings_mixed.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1] <- "bad_text"
write_utf8("33_one_text_in_numeric.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1:7] <- "bad_text" # > 50% text
write_utf8("34_mostly_text_in_numeric.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield <- "text" # all text
write_utf8("35_all_text_in_numeric.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1:2] <- c("Inf", "-Inf")
write_utf8("36_inf_values.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1:2] <- c("-", "--")
write_utf8("37_dash_as_missing.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1] <- "."
write_utf8("38_dot_as_missing.csv", df_to_lines(d))
d <- base_rcbd(); d$Trt[1] <- ""
write_utf8("39_missing_trt_label.csv", df_to_lines(d))
d <- base_rcbd(); d$Rep[1] <- ""
write_utf8("40_missing_block_label.csv", df_to_lines(d))

# ---- 5. Duplicates, unbalanced, label typos, whitespace ----
d <- rbind(base_rcbd(), base_rcbd()[1, ])
write_utf8("41_duplicate_plot_rcbd.csv", df_to_lines(d))
d <- base_rcbd(); d$Trt[1] <- "t1"
write_utf8("42_case_mismatch_trt.csv", df_to_lines(d))
d <- base_rcbd(); d$Trt[1] <- "T1 "
write_utf8("43_trailing_space_trt.csv", df_to_lines(d))
d <- base_rcbd(); d$Trt[1] <- paste0("T1", intToUtf8(160))
write_utf8("44_nbsp_in_label.csv", df_to_lines(d))
d <- base_rcbd(); d$Trt[1] <- paste0("T1", intToUtf8(8203))
write_utf8("45_zwsp_in_label.csv", df_to_lines(d))
# Unbalanced CRD with 1 observation in one treatment
write_utf8("46_unbalanced_crd_n1.csv", c(
  "Trt,Yield",
  "A,10", "A,11", "A,9", "A,12",
  "B,14", "B,15", "B,13", "B,16",
  "C,11"
))

# ---- 6. Degenerate designs: single block, single treatment, constant, zero variance ----
write_utf8("47_single_block.csv", c(
  "Rep,Trt,Yield",
  "1,A,10.1", "1,B,12.0", "1,C,14.1", "1,D,11.1"
))
write_utf8("48_single_treatment.csv", c(
  "Rep,Trt,Yield",
  "1,A,10.1", "2,A,10.5", "3,A,10.2"
))
write_utf8("49_single_row.csv", c("Rep,Trt,Yield", "1,A,10.1"))
write_utf8("50_two_rows_only.csv", c("Rep,Trt,Yield", "1,A,10.1", "1,B,12.0"))
d <- base_rcbd(); d$Yield <- 42
write_utf8("51_constant_response.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield <- rep(c(10, 20, 30, 40), each = 3)
write_utf8("52_zero_error_variance.csv", df_to_lines(d))
write_utf8("53_id_column_as_trt.csv", c(
  "PlotID,Yield",
  "P1,10", "P2,12", "P3,14", "P4,11", "P5,13", "P6,15"
))
write_utf8("54_no_replication_crd.csv", c(
  "Trt,Yield",
  "A,10", "B,12", "C,14", "D,11"
))

# ---- 7. Extreme numbers, special characters, negative/transform edge cases ----
d <- base_rcbd(); d$Yield <- d$Yield * -1
write_utf8("55_all_negative.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield[1] <- -2
write_utf8("56_one_negative_for_log.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield <- c(0, 50, 100, 105, 20, 30, 40, 60, 70, 80, 90, 95)
write_utf8("57_over_100_for_arcsin.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield <- d$Yield * 1e12
write_utf8("58_huge_numbers.csv", df_to_lines(d))
d <- base_rcbd(); d$Yield <- d$Yield * 1e-9
write_utf8("59_tiny_numbers.csv", df_to_lines(d))
write_utf8("60_special_chars_in_colnames.csv", c(
  "Rep (#),Trt (%),Yield (kg/ha)",
  "1,A,10.1", "2,A,10.5", "3,A,10.2",
  "1,B,12.0", "2,B,12.4", "3,B,11.9"
))
write_utf8("61_quotes_and_commas_in_labels.csv", c(
  "Rep,Trt,Yield",
  '1,"A, 1",10.1', '2,"A, 1",10.5', '3,"A, 1",10.2',
  '1,"B ""2""",12.0', '2,"B ""2""",12.4', '3,"B ""2""",11.9'
))
write_utf8("62_wide_format_data.csv", c(
  "Trt,Rep1,Rep2,Rep3",
  "A,10.1,10.5,10.2",
  "B,12.0,12.4,11.9",
  "C,14.1,14.5,13.9"
))
write_utf8("63_numeric_trt_labels.csv", c(
  "Rep,Rate,Yield",
  "1,0,10.1", "2,0,10.5", "3,0,10.2",
  "1,100,12.0", "2,100,12.4", "3,100,11.9"
))
write_utf8("64_zero_grand_mean.csv", c(
  "Rep,Trt,Yield",
  "1,A,-1", "2,A,-2", "3,A,-3",
  "1,B,1", "2,B,2", "3,B,3"
))
write_utf8("65_swapped_blk_trt_cols.csv", c(
  "Rep,Trt,Yield",
  "1,1,10.1", "2,1,10.5", "3,1,10.2",
  "1,1,12.0", "2,1,12.4", "3,1,11.9"
))

fuzz_files <- sort(list.files(fuzz_dir, full.names = TRUE))
cat(sprintf("Generated %d fuzz CSV files in %s\n", length(fuzz_files), fuzz_dir))

# ---- Run each fuzz file through Shiny testServer ----
setwd(app_dir)
suppressMessages(library(shiny))
app <- source("app.R")$value

results <- data.frame(
  file = character(),
  design = character(),
  status = character(),
  notes_count = integer(),
  message = character(),
  stringsAsFactors = FALSE
)

shiny::testServer(app, {
  go_n <- 0L
  for (f in fuzz_files) {
    bn <- basename(f)
    des <- if (grepl("crd|no_replication|id_column", bn)) "CRD" else "RCBD"
    tr <- if (grepl("for_log", bn)) "log" else if (grepl("for_arcsin", bn)) "arcsin" else "none"
    st <- "UNKNOWN"
    nc <- 0L
    msg <- ""
    tryCatch({
      session$setInputs(
        src = "up",
        design = des,
        aov_method = "anova",
        transform = tr,
        pw = "auto",
        alpha = "0.05",
        file = list(datapath = f, name = bn, size = file.info(f)$size, type = "text/csv")
      )
      rd <- tryCatch(raw_dat(), error = function(e) structure(list(message = conditionMessage(e)), class = "read_err"))
      if (inherits(rd, "read_err")) {
        st <- "READ_ERROR"
        # the app shows the reason in a notification and stops with req(); read the file again for the reason
        msg <- tryCatch({ star_read_table(f, bn); rd$message }, error = function(e) conditionMessage(e))
      } else {
        r_notes <- attr(rd, "notes") %||% character()
        nm <- names(rd)
        resp <- tail(nm, 1)
        trt <- if (length(nm) >= 2) nm[2] else nm[1]
        blk <- nm[1]
        if (length(nm) >= 2) {
          num <- numeric_cols(rd)
          resp <- if (length(num)) tail(num, 1) else tail(nm, 1)
          g <- guess_roles(rd, resp)
          trt <- g$trt[1]
          blk <- g$blk
        }
        go_n <- go_n + 1L
        session$setInputs(resp = resp, trt = trt, blk = blk, go_aov = go_n)
        r <- res()
        if (inherits(r, "star_error")) {
          st <- "ANALYSIS_ERROR"
          msg <- r$message
        } else {
          ui_res <- output$results_ui
          all_notes <- unique(c(r_notes, r$data_notes %||% character()))
          nc <- length(all_notes)
          if (nc > 0) {
            st <- "OK_WITH_NOTES"
            msg <- paste(all_notes, collapse = " | ")
          } else {
            st <- "OK_SILENT"
            msg <- sprintf("F = %s, CV = %s", paste(round(r$effects$F, 2), collapse = "/"), round(r$cv, 2))
          }
        }
      }
    }, shiny.silent.error = function(e) {
      st <<- "READ_ERROR_SHINY_REQ"
      msg <<- "Stopped cleanly via req(FALSE) (showNotification)"
    }, error = function(e) {
      st <<- "CRASH"
      msg <<- conditionMessage(e)
    })
    results <<- rbind(results, data.frame(file = bn, design = des, status = st, notes_count = nc, message = msg, stringsAsFactors = FALSE))
  }
})

report_path <- file.path(here, "fuzz_report.txt")
con <- file(report_path, open = "wt", encoding = "UTF-8")
writeLines(sprintf("RDstat Fuzz Test Report (%d files)", nrow(results)), con)
writeLines(paste(rep("=", 70), collapse = ""), con)
tab <- table(results$status)
for (nm in names(tab)) writeLines(sprintf("  %-22s: %d", nm, tab[[nm]]), con)
writeLines("", con)
for (i in seq_len(nrow(results))) {
  r <- results[i, ]
  writeLines(sprintf("[%s] %s (%s) [notes=%d]: %s", r$status, r$file, r$design, r$notes_count, r$message), con)
}
close(con)

cat("\nSummary:\n")
print(table(results$status))
cat("\nCRASHES:\n")
print(results[results$status == "CRASH", c("file", "message")])
cat("\nOK_SILENT (no error and no data_notes):\n")
print(results[results$status == "OK_SILENT", c("file", "design", "message")])
cat("\nFull report saved to:", report_path, "\n")
