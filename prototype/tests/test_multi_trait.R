# Test of the "All traits" tab: every column must equal the analysis of that trait on its own.
# Run from anywhere: Rscript prototype/tests/test_multi_trait.R
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
setwd(file.path(here, "..", "app"))
suppressMessages(library(shiny))
app <- source("app.R")$value
check <- function(cond, msg) if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE) else cat("ok  ", msg, "\n")

testServer(app, {
  n <- 0
  run <- function(...) { session$setInputs(...); n <<- n + 1; session$setInputs(go_aov = n) }
  html <- function(x) paste(as.character(x$html), collapse = "")
  upload <- function(d) { f <- tempfile(fileext = ".csv"); write.csv(d, f, row.names = FALSE, na = "", fileEncoding = "UTF-8"); session$setInputs(src = "up", file = list(name = basename(f), datapath = f)) }
  # each trait run through the Run button, compared with its column in the table and its rows in the Excel sheets
  same_as_single <- function(traits, label) {
    session$setInputs(mt_traits = traits)
    mt <- mt_tables()
    for (y in traits) {
      run(resp = y); r <- ok(); tb <- tables()
      for (f in r$factors) {
        x <- mt$tables[[f]]; m <- r$means[[f]]; i <- match(m$Treatment, x[[f]])
        cell <- strsplit(x[[y]][i], " ", fixed = TRUE)
        L <- mt$means_long[mt$means_long$Trait == y & mt$means_long$Factor == f, ]
        letters_same <- if (tb$letters[[f]]) identical(vapply(cell, function(z) z[2], ""), m$Group) && identical(L$Group, m$Group) else all(lengths(cell) == 1) && all(L$Group == "")
        a <- tb$agronomy[[f]]; val <- function(lab) a[[2]][a[[1]] == lab]
        foot <- function(lab) x[[y]][x[[f]] == lab]
        rounds_same <- all(abs(as.numeric(gsub(",", "", vapply(cell, function(z) z[1], ""))) - m$Mean) <= 0.005 + 1e-9)
        check(letters_same && rounds_same && isTRUE(all.equal(L$Mean, m$Mean)) && isTRUE(all.equal(L$SE, m$SE)) && isTRUE(all.equal(L$LSD[1], precision_of(r, f)[["lsd"]])) &&
              identical(foot(paste0("F test (", f, ")")), val(paste0("F test (", f, ")"))) && identical(foot(if (is.null(r$cv_a)) "CV (%)" else "CV (%) (a) / (b)"), gsub(" \\([ab]\\)", "", val("CV (%)"))),
              sprintf("%s: %s by %s equals the single analysis", label, y, f))
      }
      ft <- mt$f_tests[mt$f_tests$Trait == y, ]
      check(isTRUE(all.equal(ft$P, r$effects$P)) && isTRUE(all.equal(ft$F, r$effects$F)), sprintf("%s: F tests of %s", label, y))
    }
    mt
  }
  # a second and third trait added to a data set: one with another ranking, one small in size
  add_traits <- function(d, y, seed) { set.seed(seed); v <- d[[y]]; d$`น้ำหนัก (g)` <- round(rev(v) / mean(v) * 20 + rnorm(nrow(d)), 2); d$Nitrogen_pct <- round(v / mean(v) * 0.03 + rnorm(nrow(d), 0, 0.001), 5); d }

  # ---- the built-in example, RCBD ----
  session$setInputs(src = "ex", alpha = "0.05", pw = "auto", transform = "none", design = "RCBD", example = "rcbd_traits", trt = "TRT", blk = "REP")
  run(resp = "YLD")
  check(identical(trait_choices(run_data(), run_settings()), c("YLD", "PHT", "PAN")) && grepl("Traits", html(output$mt_picker)), "Example: the traits are offered, not the treatment or block")
  mt <- same_as_single(c("YLD", "PHT", "PAN"), "RCBD")
  check(identical(names(mt$tables$TRT), c("TRT", "YLD", "PHT", "PAN")) && !length(mt$errors), "RCBD: one column per trait")
  ui <- html(output$mt_results); check(grepl("Means of TRT for each trait", ui) && grepl("Assumptions", ui), "RCBD: table on the screen")
  f <- output$dl_mt_xlsx
  check(identical(readxl::excel_sheets(f), c("Table for report", "Means", "F tests", "Info")) && nrow(readxl::read_excel(f, "Means")) == 12, "RCBD: Excel file")
  run(transform = "log", resp = "YLD"); session$setInputs(mt_traits = c("YLD", "PHT"))
  check(isTRUE(all.equal(mt_tables()$f_tests$P[2 * 1 - 1], ok()$effects$P[1])) && grepl("log(y + 1)", multi_trait_note(mt_tables(), run_settings()), fixed = TRUE) &&
        "Mean (original unit)" %in% names(mt_tables()$means_long), "Transformation: applied to every trait and named in the note")
  run(transform = "none")

  # ---- CRD with one factor; another method chosen; settings changed without a new run ----
  crd <- add_traits(read.csv("example_crd.csv"), "GrainYield", 1)
  upload(crd); session$setInputs(design = "CRD", trt = "Insecticide")
  run(resp = "GrainYield"); mt <- same_as_single(c("GrainYield", "น้ำหนัก (g)", "Nitrogen_pct"), "CRD")
  check(all(grepl("^0[.][0-9]{3,}", mt$tables$Insecticide$Nitrogen_pct[1:7])), "Small values get more decimals")
  session$setInputs(aov_method = "rank"); check(grepl("standard ANOVA", html(output$mt_results)), "Rank-based chosen: the tab says it uses the standard ANOVA")
  session$setInputs(aov_method = "anova")
  before <- mt_tables(); session$setInputs(alpha = "0.01"); check(identical(before, mt_tables()), "Settings changed without Run: the table stays with the last run")
  session$setInputs(alpha = "0.05")

  # ---- two factors, split plot, combined, repeated measures ----
  two <- function(file, design, y, label, ...) { d <- add_traits(read.csv(file), y, 2); upload(d); session$setInputs(design = design, ...); run(resp = y); same_as_single(c(y, "น้ำหนัก (g)"), label) }
  mt <- two("example_rcbd2.csv", "RCBD", "Yield", "RCBD, two factors", trt = c("Nitrogen", "Variety"), blk = "Rep")
  check(length(mt$tables) == 2 && nrow(mt$cells) == nrow(unique(run_data()[c("Nitrogen", "Variety")])) && "Yield" %in% mt$interaction && grepl("Nitrogen: HSD; Variety: LSD test", multi_trait_note(mt, run_settings()), fixed = TRUE) && grepl("Cell means of each trait", html(output$mt_results)),
        "Two factors: a table per factor, cell means, and the traits with an interaction named")
  mt <- two("example_split.csv", "SplitRCBD", "Yield", "Split plot", trt_main = "Nitrogen", trt_sub = "Variety", blk = "Rep")
  check(any(grepl("/", mt$tables$Variety$Yield, fixed = TRUE)), "Split plot: CV(a) and CV(b)")
  two("example_comb_rcbd.csv", "CombRCBD", "GrainYield", "Combined", trt = "NitrogenRate", env = "Season", blk = "Rep", env_effect = "fixed")
  two("example_rep_crd.csv", "RepCRD", "Height", "Repeated measures", trt_main = "Fertilizer", trt_sub = "Day", blk = "Pot")

  # ---- unequal replication: adjusted means, and letters from the p value of each pair ----
  two_unbalanced <- function(file, drop, design, y, label, ...) {
    d <- add_traits(read.csv(file), y, 3)[-drop, ]; upload(d); session$setInputs(design = design, ...); run(resp = y)
    mt <- same_as_single(c(y, "น้ำหนัก (g)"), label)
    check(isTRUE(ok()$adjusted) && y %in% mt$adjusted && grepl("are adjusted (least-squares means)", multi_trait_note(mt, run_settings()), fixed = TRUE), paste0(label, ": the note says the means are adjusted"))
  }
  two_unbalanced("example_crd2.csv", c(1:6, 25, 41:43), "CRD", "len", "Unbalanced CRD, two factors", trt = c("supp", "dose"))
  for (e in c("fixed", "random")) two_unbalanced("example_comb_crd.csv", c(1, 2, 7, 20, 33), "CombCRD", "Tillers", paste("Unbalanced combined CRD,", e), trt = "Variety", env = "Site", env_effect = e)

  # ---- a trait with a missing plot, one that is constant and one with too many missing values ----
  d <- read.csv("example_rcbd_traits.csv"); d$PHT[3] <- NA; d$Constant <- 5; d$Gaps <- d$PAN; d$Gaps[1:6] <- NA
  upload(d); session$setInputs(design = "RCBD", trt = "TRT", blk = "REP"); run(resp = "YLD")
  mt <- same_as_single(c("YLD", "PHT"), "Missing plot")
  check(identical(mt$adjusted, "PHT"), "Missing plot: only the trait with the gap has adjusted means")
  session$setInputs(mt_traits = c("YLD", "PHT", "Constant", "Gaps")); mt <- mt_tables(); ui <- html(output$mt_results)
  check(identical(mt$traits, c("YLD", "PHT")) && identical(names(mt$errors), c("Constant", "Gaps")) && grepl("constant", mt$errors[["Constant"]]) && grepl("missing", mt$errors[["Gaps"]]) &&
        grepl("Constant", ui) && grepl("Means of TRT", ui) && "PHT" %in% names(mt$notes), "Traits that cannot be analysed are named with the reason; the others are kept")
  check("Not analysed" %in% names(mt_sheets()), "Excel lists the traits that were not analysed")
  session$setInputs(mt_traits = c("Constant", "Gaps")); check(grepl("Constant", html(output$mt_results)) && !grepl("Means of", html(output$mt_results)), "Only failing traits: messages, no table")
  session$setInputs(mt_traits = character()); check(grepl("alert-info", html(output$mt_results)), "No trait chosen: a hint")

  # ---- the ticked traits: kept from run to run, back to the defaults when the data have other columns ----
  ticked <- function() { h <- html(output$mt_picker); o <- regmatches(h, gregexpr("<option[^>]*selected[^>]*>", h))[[1]]; sub('.*value="([^"]*)".*', "\\1", o) }
  d <- read.csv("example_rcbd_traits.csv"); one <- d[c("REP", "TRT", "YLD")]
  upload(one); run(resp = "YLD"); check(identical(ticked(), "YLD"), "Picker: the only trait is ticked"); session$setInputs(mt_traits = "YLD")
  upload(d); run(resp = "YLD"); check(setequal(ticked(), c("YLD", "PHT", "PAN")), "Picker: a file with more traits starts with all of them, not the earlier choice")
  session$setInputs(mt_traits = c("YLD", "PAN")); run(pw = "HSD"); check(setequal(ticked(), c("YLD", "PAN")), "Picker: the choice is kept when the same data are run again")
  session$setInputs(pw = "auto")

  # ---- which columns are ticked at first ----
  d <- data.frame(Plot = 1:12, Order = 1:12, Var = rep(c("a", "b", "c"), 4), Block = rep(1:4, each = 3), Tillers = c(9, 8, 7, 9, 9, 6, 8, 7, 7, 9, 8, 6), Yield = 1:12 + 0.5)
  s <- list(trt = "Var", blk = "Block")
  check(identical(trait_defaults(d, trait_choices(d, s), "Yield"), c("Yield", "Tillers")), "Plot numbers are offered but not ticked; counts are ticked")
  many <- as.data.frame(matrix(rnorm(12 * 30), 12)); check(length(trait_defaults(many, names(many), "V20")) == 10 && trait_defaults(many, names(many), "V20")[1] == "V20", "At most 10 traits are ticked, the response first")

  # ---- significance marks follow the chosen level, like the letters ----
  check(identical(sig_mark(c(0.005, 0.03, 0.07, NA), 0.05), c("**", "*", "ns", "")) && identical(sig_mark(0.07, 0.10), "*") && identical(sig_mark(0.03, 0.01), "ns"), "Marks: * at the chosen level")
  x <- c(-1, -0.5, 0, 0.5, 1); d <- data.frame(T = rep(c("a", "b", "c"), each = 5), y = c(x, x + 0.6, x + 1.2)); r <- star_aov(d, "y", "T", design = "CRD", alpha = 0.10)
  p <- r$effects$P; check(p > 0.05 && p < 0.10 && letters_shown(r, "T"), sprintf("Marks: a case with p = %.3f and letters at alpha 0.10", p))
  a <- agronomy_display(r, "T", means_display(r$means$T, "T", TRUE)); check(grepl("[0-9][*]$", a$Mean[a$T == "F test (T)"]) && grepl("* at p < 0.1,", agronomy_note(r), fixed = TRUE), "Marks: * beside the letters, and the note gives the level")

  # ---- random environments: the letters of the treatment stay when the interaction is significant ----
  set.seed(4); d <- expand.grid(Rep = 1:3, Trt = c("a", "b", "c"), Site = paste0("s", 1:6)); eff <- c(a = 0, b = 5, c = 10)
  gx <- matrix(rnorm(18, 0, 1.5), 3, dimnames = list(names(eff), levels(d$Site))); d$y <- 50 + eff[as.character(d$Trt)] + gx[cbind(as.character(d$Trt), as.character(d$Site))] + rnorm(nrow(d), 0, 0.4)
  upload(d); session$setInputs(design = "CombRCBD", trt = "Trt", env = "Site", blk = "Rep", env_effect = "random"); run(resp = "y")
  check(ok()$interaction_significant && tables()$letters$Trt && "Group" %in% names(tables()$means$Trt) && !tables()$letters$Site, "Random environments: treatment letters on the screen despite the interaction")
})
