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
