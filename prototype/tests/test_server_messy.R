# Headless tests of messy files, unequal replication and random environments. Kept apart from test_server.R so the two run
# side by side. Run from anywhere: Rscript prototype/tests/test_server_messy.R
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
helpers_file <- file.path(here, "server_helpers.R")
setwd(file.path(here, "..", "app"))
suppressMessages(library(shiny))
app <- source("app.R")$value
check <- function(cond, msg) if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE) else cat("ok  ", msg, "\n")

testServer(app, {
  source(helpers_file, local = environment())
  session$setInputs(src = "up", alpha = "0.05", pw = "auto")
  put <- function(txt, name = "data.csv") { f <- tempfile(fileext = ".csv"); writeLines(enc2utf8(txt), f, useBytes = TRUE)
    file.copy(f, file.path(tempdir(), name), overwrite = TRUE)  # the generated scripts read the file by its name
    list(datapath = f, name = name, size = file.size(f), type = "text/csv") }
  put_df <- function(d, name = "data.csv") put(c(paste(names(d), collapse = ","), do.call(paste, c(lapply(d, as.character), sep = ","))), name)
  untranslated <- function(x) Filter(function(z) grepl("[A-Za-z]+ [a-z]{2,} [a-z]{2,}", sub("central limit theorem", "", z, fixed = TRUE)), vapply(x, msg_th, ""))
  thai_ok <- function(x, msg) { left <- untranslated(x); check(length(x) > 0 && !length(left), paste(msg, "| in Thai", if (length(left)) paste("| left:", left[[1]]) else "")) }
  em <- function(e) tryCatch({ force(e); "" }, error = conditionMessage)
  html <- function(x) paste(as.character(x$html), collapse = "")

  # ---- unequal replication: letters agree with the p values, means are adjusted, and the script gives the same ----
  set.seed(11)
  one <- data.frame(Trt = rep(c("A", "B", "C", "D"), c(3, 8, 4, 6))); one$Y <- round(10 + c(A = 0, B = 1, C = 1.6, D = 3)[one$Trt] + rnorm(21), 2)
  session$setInputs(design = "CRD", file = put_df(one)); session$setInputs(resp = "Y", trt = "Trt")
  for (pw in c("LSD", "HSD", "duncan")) { run(pw = pw); aov_script_check(paste("unequal replication, one factor,", pw)) }
  two <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2", "b3"), r = 1:5)
  two$Y <- round(10 + 3 * (two$A == "a1") + 4 * as.integer(two$B) + rnorm(30, sd = 0.8), 2)
  two <- two[!(two$A == "a1" & two$B == "b3" & two$r > 1) & !(two$A == "a2" & two$B == "b1" & two$r > 2), ]
  session$setInputs(file = put_df(two[c("A", "B", "Y")])); session$setInputs(resp = "Y", trt = c("A", "B")); run(pw = "LSD")
  r <- ok(); fit <- lm(Y ~ factor(A) + factor(B), two)
  check(isTRUE(r$adjusted) && isTRUE(all.equal(diff(r$means$A$Mean), unname(coef(fit)[2]))), "Unbalanced two factors: the difference of the means is the model's (adjusted means)")
  check(isTRUE(all.equal(unname(precision_of(r, "A")["sed"]), attr(r$means$A, "sed"))), "Unbalanced two factors: SED belongs to the adjusted means")
  for (pw in c("LSD", "HSD")) { run(pw = pw); aov_script_check(paste("unbalanced two factors, adjusted means,", pw)) }
  thai_ok(ok()$data_notes, "Unbalanced two factors: notes")
  two$Y <- two$Y + 6 * (two$A == "a1" & two$B == "b2")
  session$setInputs(file = put_df(two[c("A", "B", "Y")], "inter.csv")); session$setInputs(resp = "Y", trt = c("A", "B")); run(pw = "LSD")
  check(ok()$interaction_significant, "Unbalanced two factors: interaction case"); aov_script_check("unbalanced two factors with interaction")

  # RCBD with a missing plot
  rb <- expand.grid(Trt = paste0("T", 1:4), Rep = 1:4); rb$Y <- round(10 + 2 * rb$Rep + c(0, 1, 1.5, 3)[as.integer(rb$Trt)] + rnorm(16, sd = 0.5), 2); rb$Y[4] <- NA
  session$setInputs(design = "RCBD", file = put_df(rb, "miss.csv")); session$setInputs(resp = "Y", trt = "Trt", blk = "Rep")
  run(pw = "LSD"); r <- ok(); fr <- lm(Y ~ Trt + factor(Rep), rb)
  check(isTRUE(r$adjusted) && isTRUE(all.equal(r$means$Trt$Mean - r$means$Trt$Mean[1], unname(c(0, coef(fr)[2:4])))) && !script_aov_supported(r),
        "RCBD with a missing plot: adjusted means, and no script is offered"); thai_ok(ok()$data_notes, "RCBD with a missing plot: notes")

  # ---- combined analysis: unequal plots, one environment without replication, random environments ----
  cb <- expand.grid(Trt = c("V1", "V2", "V3"), Site = c("S1", "S2", "S3", "S4"), r = 1:3)
  cb$Y <- round(20 + as.integer(cb$Trt) * 1.5 + as.integer(cb$Site) + rnorm(36, sd = 0.7), 2)
  cu <- cb[!(cb$Site == "S1" & cb$r > 1) & !(cb$Trt == "V3" & cb$Site == "S2" & cb$r > 1), ]
  session$setInputs(design = "CombCRD", file = put_df(cu, "comb.csv")); session$setInputs(resp = "Y", trt = "Trt", env = "Site")
  run(pw = "LSD", env_effect = "fixed")
  check(!inherits(res(), "star_error") && identical(ok()$ss_type, "II"), "Combined CRD, unequal plots: type II")
  aov_script_check("combined CRD, unequal plots and a site without replication"); thai_ok(ok()$data_notes, "Combined CRD, unequal plots: notes")
  run(env_effect = "random"); aov_script_check("combined CRD, unequal plots, random sites")
  cb$Y <- cb$Y + 5 * as.integer(cb$Trt) + ifelse(cb$Trt == "V2" & cb$Site == "S3", 4, 0)
  session$setInputs(file = put_df(cb, "rand.csv")); session$setInputs(resp = "Y", trt = "Trt", env = "Site"); run(env_effect = "random")
  r <- ok()
  check(r$interaction_significant && r$effects$Significant[r$effects$Effect == "Trt"] && identical(tables()$means$Trt$Group, r$means$Trt$Group),
        "Random sites with interaction: the screen keeps the treatment letters")
  check(grepl("the Trt x Site interaction for Trt", agronomy_note(r), fixed = TRUE), "Random sites: the note names the error used for the treatment")
  session$setInputs(env_effect = "fixed")

  # ---- a corrected file with the same name makes the old result stale ----
  session$setInputs(design = "CRD", file = put_df(one, "same.csv")); session$setInputs(resp = "Y", trt = "Trt"); run(pw = "LSD")
  check(!aov_stale(), "Same name: fresh after a run")
  one2 <- one; one2$Y[1] <- 99; session$setInputs(file = put_df(one2, "same.csv"))
  check(aov_stale(), "Same name: a corrected file is noticed")

  # ---- files as typed by hand: the script reads them as the app does ----
  messy <- c("กรรมวิธี,ผลผลิต", "แตงกวา,๑๐.๕ กก.", "เเตงกวา,10.7 กก.", "แตงกวา,\"10,9\"", "น้ำ,12.5", "น\u0e4d\u0e49า,12.9", "น้ำ\u200b,13.1", "CV1,15.2", "CV1,\"15,8\"", "CV1,15.5")
  session$setInputs(file = put(messy, "thai.csv")); session$setInputs(resp = "ผลผลิต", trt = "กรรมวิธี"); run(pw = "LSD")
  r <- ok()
  check(nrow(r$means[[1]]) == 3 && all(r$means[[1]]$N == 3) && isTRUE(all.equal(r$grand_mean, mean(c(10.5, 10.7, 10.9, 12.5, 12.9, 13.1, 15.2, 15.8, 15.5)))),
        "Typed by hand: Thai digits, units, look-alike vowels, invisible characters and the variety CV1 are read")
  aov_script_check("Thai file typed by hand"); thai_ok(r$data_notes, "Typed by hand: notes")
  session$setInputs(file = put(c("T,Y", "a,10 kg", "a,11 kg", "b,12000 g", "b,13 kg"), "units.csv")); session$setInputs(resp = "Y", trt = "T"); run(pw = "LSD")
  check(any(grepl("different units", ok()$data_notes)), "Mixed units: warned"); thai_ok(ok()$data_notes, "Mixed units: note")

  session$setInputs(file = put(c("T,Y", "a,10.1a", "a,11ab", "b,12b", "b,13b"), "letters.csv")); session$setInputs(resp = "Y", trt = "T"); run(pw = "LSD")
  check(any(grepl("letters follow the numbers", ok()$data_notes)), "Letters stuck to numbers: warned as a table of means"); thai_ok(ok()$data_notes, "Letters stuck to numbers: note")
  gap <- data.frame(T = rep(c("a", "b"), each = 6), D = rep(1:3, 4), P = rep(c(1, 2), each = 3), y = c(1:11, "dead"))
  gm <- c(em(star_repeated(gap, "y", "T", "D", "P", design = "RepCRD")), em(star_splitplot(gap, "y", "T", "D", "P", design = "SplitCRD")))
  check(all(grepl("row 12: 'dead'", gm)), "Split plot and repeated measures: the message says which row is missing"); thai_ok(gm, "Missing rows")

  # ---- pots numbered through the whole trial ----
  pots <- expand.grid(pot = 1:12, day = c(30, 60, 90)); pots$trt <- rep(c("N0", "N1", "N2"), each = 4)[pots$pot]; pots$Y <- round(10 + rnorm(12)[pots$pot] + pots$day / 10 + rnorm(36, sd = 0.4), 2)
  session$setInputs(design = "RepCRD", file = put_df(pots, "pots.csv")); session$setInputs(resp = "Y", trt_main = "trt", trt_sub = "day", blk = "pot"); run(pw = "LSD")
  check(!inherits(res(), "star_error") && grepl("circle-check", html(output$split_check)), "Pots numbered 1-12: analysed, and the check on the screen agrees")
  aov_script_check("repeated measures, pots numbered through the trial"); thai_ok(ok()$data_notes, "Pots numbered 1-12: note")

  # ---- one-sided tests are worded with a direction in Thai ----
  d <- data.frame(g = rep(c("x", "y"), each = 6), v = c(5.1, 5.3, 5.2, 5.6, 5.4, 5.5, 4.1, 4.3, 4.6, 4.2, 4.4, 4.5))
  up <- thai_summary_tt(star_ttest(d, "independent", "v", "g", alternative = "greater")); lo <- thai_summary_tt(star_ttest(d, "independent", "v", "g", alternative = "less"))
  check(grepl("สูงกว่า y", up) && !grepl("ไม่สูงกว่า", up) && grepl("ไม่ต่ำกว่า y", lo) && !grepl("แตกต่าง", paste(up, lo)), "One-sided t test: higher or lower, not only different")

  # ---- advice on the method and the assumption checks are in Thai ----
  set.seed(9); adv <- character()
  for (i in 1:40) {
    k <- c(3, 6, 16, 35)[i %% 4 + 1]; b <- i %% 2 == 0
    x <- data.frame(T = rep(c("a", "b", "c"), each = k), B = rep(seq_len(k), 3))
    x$y <- switch(i %% 5 + 1, exp(rnorm(3 * k)), rnorm(3 * k, 50, rep(c(1, 1.6, 6), each = k)), rnorm(3 * k, 50), rnorm(3 * k, 50) + c(30, rep(0, 3 * k - 1)), rt(3 * k, 4) + 20)
    if (!b && i %% 3 == 0) x <- x[-(1:min(2, k - 2)), ]
    r <- star_aov(x, "y", "T", if (b) "B", design = if (b) "RCBD" else "CRD"); rc <- star_recommend_aov(r)
    tt <- star_recommend_tt(star_ttest(x[x$T != "c", ], "independent", "y", "T", var_equal = i %% 3 != 0))
    adv <- c(adv, r$diagnostics$messages, rc$observed, rc$advice, tt$observed, tt$advice, unlist(lapply(c(rc$options, tt$options), `[[`, "goal")),
             star_regression(data.frame(p = x$B, q = x$y), "q", "p")$diagnostics$messages)
  }
  thai_ok(unique(adv), paste("Advice and assumption checks:", length(unique(adv)), "messages"))

  # ---- Run pressed too early says what is missing, instead of an empty screen ----
  session$setInputs(corr_src = "up", go_corr = 1); check(grepl("ยังไม่ได้วิเคราะห์", html(output$corr_msg)), "Correlation: Run without a file says so")
  session$setInputs(reg_src = "ex", reg_example = "cars_multi", reg_resp = "mpg", reg_pred = NULL, go_reg = 1); check(grepl("ยังไม่ได้วิเคราะห์", html(output$reg_msg)), "Regression: Run without a predictor says so")
  session$setInputs(design = "CRD", file = put_df(one)); session$setInputs(resp = "Y", trt = NULL); run(); check(grepl("ยังไม่ได้วิเคราะห์", html(output$aov_msg)), "ANOVA: Run without a treatment says so")

  # ---- stops with a reason, in Thai too ----
  flat <- data.frame(T = rep(c("a", "b", "c"), each = 6), y = c(rep(5, 6), 1:6, 3:8))
  msgs <- c(em(star_welch(flat, "y", "T")), em(star_trimmed(flat, "y", "T")), em(star_tt_trimmed(star_ttest(data.frame(v = c(1, rep(5, 8), 9)), "one", "v", mu = 0))),
            em(star_correlation(data.frame(a = c(1, 2, NA, NA), b = c(NA, NA, 3, 4)), c("a", "b"))))
  check(all(nzchar(msgs)) && !any(grepl("TRUE/FALSE|argument is of length", msgs)), "Constant groups and empty pairs stop with a reason"); thai_ok(msgs, "Constant groups and empty pairs")
  rg <- star_regression(data.frame(x = 1:8, y = 2 * (1:8) + 1), "y", "x"); check(any(grepl("fits the data perfectly", rg$data_notes)), "Regression: a perfect fit is noted")
  thai_ok(rg$data_notes, "Regression, perfect fit")
})
