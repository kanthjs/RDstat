# Messy files found by prototype/tests/test_fuzz.R: each must read and analyse, or stop with a message that says why.
csv <- function(...) { f <- tempfile(fileext = ".csv"); writeLines(enc2utf8(c(...)), f, useBytes = TRUE); f }
rcbd <- data.frame(Rep = rep(1:3, 4), Trt = rep(c("T1", "T2", "T3", "T4"), each = 3),
                   Yield = c(10.1, 10.5, 10.2, 12.0, 12.4, 11.9, 14.1, 14.5, 13.9, 11.1, 11.4, 11.0))

test_that("column names with spaces, brackets or Thai letters can be analysed", {
  d <- setNames(rcbd, c("Rep (#)", "Trt (%)", "Yield (kg/ha)"))
  r <- star_aov(d, "Yield (kg/ha)", "Trt (%)", "Rep (#)", design = "RCBD")
  expect_equal(r$anova$DF[1:3], c(2, 3, 6))
  d <- setNames(rcbd, c("ซ้ำ", "กรรมวิธี", "ผลผลิต"))
  expect_s3_class(star_aov(d, names(d)[3], names(d)[2], names(d)[1], design = "RCBD"), "star_aov")
})

test_that("plain numbers stored as text are not reported as converted; decimal commas and units are", {
  d <- rcbd; d$Yield <- sprintf("%.1f", d$Yield) # "12.0"
  expect_false(any(grepl("read as numbers", star_aov(d, "Yield", "Trt", "Rep", design = "RCBD")$data_notes)))
  d$Yield <- sub(".", ",", d$Yield, fixed = TRUE)
  expect_true(any(grepl("12 text value\\(s\\) were read as numbers", star_aov(d, "Yield", "Trt", "Rep", design = "RCBD")$data_notes)))
  d$Yield <- paste(rcbd$Yield, "กก.") # 10.1 กก.
  r <- star_aov(d, "Yield", "Trt", "Rep", design = "RCBD")
  expect_equal(r$grand_mean, mean(rcbd$Yield))
})

test_that("a header with one blank name is read as the header and stops naming the column", {
  expect_error(star_read_table(csv("Rep,,Yield", "1,A,10", "2,A,12", "1,B,14", "2,B,16")), "Column 2 has no name")
  expect_error(star_read_table(csv("Rep,Trt,Trt", "1,A,10", "2,A,12", "1,B,14", "2,B,16")), "The name 'Trt' is used more than once")
  # a title line above the table is still skipped
  d <- star_read_table(csv("Rice trial 2026,,", "Rep,Trt,Yield", "1,A,10", "2,A,12", "1,B,14", "2,B,16"))
  expect_equal(names(d), c("Rep", "Trt", "Yield"))
})

test_that("negative values or a mean of zero or less are noted: the CV is not meaningful", {
  d <- rcbd; d$Yield <- d$Yield - 12
  expect_true(any(grepl("CV is not meaningful", star_aov(d, "Yield", "Trt", "Rep", design = "RCBD")$data_notes)))
  expect_false(any(grepl("CV is not meaningful", star_aov(rcbd, "Yield", "Trt", "Rep", design = "RCBD")$data_notes)))
})

test_that("a single block and an unreplicated CRD stop with the real reason", {
  expect_error(star_aov(rcbd[rcbd$Rep == 1, ], "Yield", "Trt", "Rep", design = "RCBD"), "block column 'Rep' needs at least two levels")
  expect_error(star_aov(rcbd[rcbd$Rep == 1, ], "Yield", "Trt", design = "CRD"), "each treatment has a single plot")
})

test_that("an unbalanced two-factor CRD uses type II sums of squares, so the order of the factors does not matter", {
  d <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2", "b3"), rep = 1:3)
  d$y <- c(10.2, 12.1, 11.3, 13.4, 12.2, 14.6, 10.8, 12.5, 11.1, 13.0, 12.9, 14.1, 10.1, 12.8, 11.7, 13.3, 12.4, 14.9)
  note <- "main effects use type II sums of squares"
  bal <- star_aov(d, "y", c("A", "B"), design = "CRD")
  expect_false(any(grepl(note, fixed = TRUE, bal$data_notes)))
  expect_equal(bal$anova$SS, summary(aov(y ~ A * B, d))[[1]][["Sum Sq"]][1:4] |> c(sum((d$y - mean(d$y))^2)))
  u <- d[-c(1, 8), ]
  ab <- star_aov(u, "y", c("A", "B"), design = "CRD"); ba <- star_aov(u, "y", c("B", "A"), design = "CRD")
  expect_true(any(grepl(note, fixed = TRUE, ab$data_notes)))
  expect_equal(ab$anova$P[1:2], rev(ba$anova$P[1:2]))
  # SS(A | B), SS(B | A) from the model comparisons
  full <- deviance(lm(y ~ A + B, u))
  expect_equal(ab$anova$SS[1:2], c(deviance(lm(y ~ B, u)) - full, deviance(lm(y ~ A, u)) - full))
  expect_equal(ab$anova$SS[5], sum((u$y - mean(u$y))^2))
})

test_that("numbers: decimal commas, Thai digits, minus signs and thousands are read by the look of the whole column", {
  expect_equal(star_parse_number(c("0,125", "0,250", "1,375")), c(0.125, 0.25, 1.375))
  expect_equal(star_parse_number(c("3,125", "2,75", "3,5")), c(3.125, 2.75, 3.5))
  expect_equal(star_parse_number(c("1,250", "12,300")), c(1250, 12300))
  expect_equal(star_parse_number(c("1.250", "1.250,5")), c(1250, 1250.5))
  expect_equal(star_parse_number(c("\u0e51\u0e52.\u0e55", "\u22123.5", "0x1A")), c(12.5, -3.5, NA))
})

test_that("variety names such as CV1 are not summary rows, and a stray quote does not swallow rows", {
  d <- star_read_table(csv("Trt,Rep,Y", "CV1,1,5.1", "CV1,2,5.3", "SE2,1,6.1", "SE2,2,6.4", "Max3,1,7", "Max3,2,7.2"))
  expect_equal(nrow(d), 6)
  d <- star_read_table(csv("Trt,Rep,Y", "pot 6\" tall,1,5.1", "pot 6\" tall,2,5.3", "B,1,6.1", "B,2,6.4"))
  expect_equal(nrow(d), 4)
})

test_that("labels that look the same are one treatment", {
  d <- data.frame(T = c("\u0e41\u0e15\u0e07", "\u0e40\u0e40\u0e15\u0e07", "\u0e41\u0e15\u0e07\u200b", "B", "B ", "B"), y = c(1, 2, 3, 5, 6, 7.5))
  r <- star_aov(d, "y", "T", design = "CRD")
  expect_equal(r$means$T$N, c(3, 3))
})

test_that("times written as D-30, D-60 and 'Week  2' are in time order", {
  l <- expand.grid(plot = 1:6, day = c("D-90", "D-30", "D-60"), stringsAsFactors = FALSE); l$trt <- rep(c("a", "b"), each = 3)[l$plot]
  set.seed(1); l$y <- 10 + rnorm(6)[l$plot] + rnorm(18, sd = 0.3)
  r <- star_repeated(l, "y", "trt", "day", block = "plot", design = "RepCRD")
  expect_equal(r$means$day$Treatment, c("D-30", "D-60", "D-90"))
})

test_that("means of unbalanced factors are adjusted: the plain averages would reverse the order", {
  d <- data.frame(A = rep(c("a1", "a2"), each = 6), B = c("b1", "b1", "b1", "b1", "b1", "b2", "b1", "b2", "b2", "b2", "b2", "b2"))
  set.seed(3); d$y <- 10 + 3 * (d$A == "a1") + 8 * (d$B == "b2") + rnorm(12, sd = 0.4)
  r <- star_aov(d, "y", c("A", "B"), design = "CRD")
  raw <- tapply(d$y, d$A, mean)
  expect_true(raw[["a1"]] < raw[["a2"]])
  expect_true(r$means$A$Mean[1] > r$means$A$Mean[2])
  expect_equal(r$means$A$Mean[1] - r$means$A$Mean[2], -unname(coef(lm(y ~ A + B, d))[2]))
})

test_that("an incomplete layout names the cells also when a column name has a space or Thai vowels", {
  for (nm in c("Rep No", "\u0e0b\u0e49\u0e33")) {
    d <- stats::setNames(rcbd, c(nm, "Trt", "Yield"))
    expect_error(star_aov(rbind(d, d[12, ]), "Yield", "Trt", nm, design = "RCBD"), "more than one row")
    expect_equal(star_aov(d[-12, ], "Yield", "Trt", nm, design = "RCBD")$anova$DF[3], 5) # an absent row is a missing plot
  }
})

test_that("column names repeated among the rows are skipped, and group labels are cleaned in the t test", {
  d <- star_read_table(csv("G,Y", "a,1", "a,2", "G,Y", "b ,3", "b,4.5", "\u00a0b,5"))
  expect_equal(nrow(d), 5)
  expect_equal(star_ttest(d, "independent", "Y", "G")$groups$N[1:2], c(2, 3))
})

test_that("in CRD, plots numbered through the whole trial give the same results as plots numbered within each treatment", {
  l <- expand.grid(k = 1:4, trt = c("a", "b", "c"), day = c(30, 60, 90)); l$pot <- l$k + 4 * (as.integer(l$trt) - 1)
  set.seed(2); l$y <- 10 + rnorm(12)[l$pot] + rnorm(36, sd = 0.4)
  a <- star_repeated(l, "y", "trt", "day", block = "k", design = "RepCRD"); b <- star_repeated(l, "y", "trt", "day", block = "pot", design = "RepCRD")
  expect_equal(a$anova, b$anova); expect_equal(a$sphericity$gg, b$sphericity$gg)
  expect_match(b$data_notes, "run through the whole trial", all = FALSE)
  a <- star_splitplot(l, "y", "trt", "day", block = "k", design = "SplitCRD"); b <- star_splitplot(l, "y", "trt", "day", block = "pot", design = "SplitCRD")
  expect_equal(a$anova, b$anova)
  expect_error(star_splitplot(l, "y", "trt", "day", block = "pot", design = "SplitRCBD"), "not complete")
})

test_that("data on any other sheet of a workbook is named, also beyond the tenth", {
  skip_if_not_installed("writexl"); skip_if_not_installed("readxl")
  d <- data.frame(Trt = rep(c("a", "b"), 3), Y = c(1, 2, 1.5, 2.5, 1.2, 2.2)); empty <- data.frame()
  note <- function(with_data) {
    sheets <- c(list(S1 = d), setNames(lapply(2:14, function(i) if (i %in% with_data) d else empty), paste0("S", 2:14)))
    f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f)); writexl::write_xlsx(sheets, f)
    star_other_sheets(f)
  }
  expect_match(note(14), "also has data on: S14.", fixed = TRUE)
  expect_match(note(c(2, 13)), "also has data on: S2, S13.", fixed = TRUE)
  expect_length(note(integer()), 0)
})
