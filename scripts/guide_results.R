# Writes the results of the built-in examples into docs/USER_GUIDE_TH.md, between the marks
# <!-- results:NAME --> and <!-- /results -->, so that the numbers in the guide are those of the app.
#   Rscript scripts/guide_results.R          update the guide after a change of the results
#   Rscript scripts/guide_results.R --check  stop if the guide no longer matches (run in CI)
root <- normalizePath(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), ".."), "/")
guide <- file.path(root, "docs", "USER_GUIDE_TH.md")
setwd(file.path(root, "prototype", "app"))
suppressMessages(library(shiny))
invisible(source("app.R")) # the app's own functions and wording

md <- function(d) c(paste0("| ", paste(gsub("|", "\\|", names(d), fixed = TRUE), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(d))),
                    do.call(paste, c(lapply(d, function(v) { v <- as.character(v); v[is.na(v)] <- ""; gsub("|", "\\|", v, fixed = TRUE) }), sep = " | ")) |> (\(x) paste0("| ", x, " |"))())
block <- function(...) c("**ผลที่ควรได้จากตัวอย่างนี้** (ค่าเริ่มต้นของแอป)", "", ...)
aov_block <- function(design, key) {
  s <- example_setup[[key]]; d <- read.csv(s$file)
  r <- if (is_rep(design)) star_repeated(d, s$resp, s$trt[1], s$trt[2], s$blk, design = design)
       else if (is_split(design)) star_splitplot(d, s$resp, s$trt[1], s$trt[2], s$blk, design = design)
       else if (is_comb(design)) star_combined(d, s$resp, s$trt, s$env, s$blk, design = sub("^Comb", "", design))
       else star_aov(d, s$resp, s$trt, s$blk, design = design)
  shown <- if (r$interaction_significant %in% TRUE) {
    sm <- r$simple[[1]]; at <- attr(sm, "at")
    first <- sm[sm[[at]] == sm[[at]][1], ]
    c(sprintf("ปฏิสัมพันธ์มีนัยสำคัญ จึงอ่านตาราง simple effects เช่น `%s` ที่ %s = %s:", names(r$simple)[1], at, first[[at]][1]), "",
      md(data.frame(stats::setNames(list(first[[attr(sm, "compare")]]), attr(sm, "compare")), Mean = fmt_n(first$Mean), Group = first$Group, check.names = FALSE)))
  } else unlist(lapply(r$factors, function(f) c(sprintf("ค่าเฉลี่ยของ `%s`:", f), "",
      md(data.frame(stats::setNames(list(r$means[[f]]$Treatment), f), Mean = fmt_n(r$means[[f]]$Mean), N = r$means[[f]]$N,
                    Group = ifelse(is.na(r$means[[f]]$Group), "-", r$means[[f]]$Group), check.names = FALSE)), if (f != tail(r$factors, 1)) "")))
  block(md(anova_display(r$anova)), "", shown, "", paste0("> **สรุปผลที่แอปเขียนให้:** ", thai_summary_aov(r)))
}
tt_block <- function(key) {
  s <- tt_setup[[key]]; d <- read.csv(s$file)
  r <- switch(s$type, independent = star_ttest(d, "independent", s$resp, s$group, levels = s$levels), paired = star_ttest(d, "paired", x = s$x, y = s$y), one = star_ttest(d, "one", s$resp, mu = s$mu))
  block(md(tt_test_display(r)), "", paste0("> **สรุปผลที่แอปเขียนให้:** ", thai_summary_tt(r)))
}
results <- list(
  crd1 = function() aov_block("CRD", "crd1"), crd2 = function() aov_block("CRD", "crd2"),
  rcbd1 = function() aov_block("RCBD", "rcbd1"), rcbd2 = function() aov_block("RCBD", "rcbd2"),
  splitcrd1 = function() aov_block("SplitCRD", "splitcrd1"), split1 = function() aov_block("SplitRCBD", "split1"),
  comb_crd1 = function() aov_block("CombCRD", "comb_crd1"), comb_rcbd1 = function() aov_block("CombRCBD", "comb_rcbd1"),
  rep_crd1 = function() aov_block("RepCRD", "rep_crd1"), rep_rcbd1 = function() aov_block("RepRCBD", "rep_rcbd1"),
  traits = function() {
    s <- example_setup$rcbd_traits; d <- read.csv(s$file)
    o <- list(design = "RCBD", transform = "none", trt = s$trt, blk = s$blk, test = "auto", alpha = 0.05)
    ys <- trait_defaults(d, trait_choices(d, o), s$resp)
    block(md(multi_trait_tables(lapply(setNames(ys, ys), function(y) fit_design(d, y, o)))$tables[[s$trt]]))
  },
  tt_tooth = function() tt_block("tooth"), tt_sleep = function() tt_block("sleep"), tt_rice = function() tt_block("rice"),
  corr = function() { r <- star_correlation(read.csv("example_rice.csv"), c("PP", "PH", "NGL", "Yield")); block(md(corr_matrix_display(r)), "", paste0("> **สรุปผลที่แอปเขียนให้:** ", thai_summary_corr(r))) },
  reg = function() { r <- star_regression(read.csv("example_seeding.csv"), "GrainYield", "SeedingRate", degree = 2)
    block(paste0("สมการ: `", r$equation, "`"), "", md(reg_coef_display(r)), "", paste0("> **สรุปผลที่แอปเขียนให้:** ", thai_summary_reg(r))) }
)
txt <- readLines(guide, encoding = "UTF-8", warn = FALSE); old <- txt
for (k in names(results)) {
  a <- which(txt == sprintf("<!-- results:%s -->", k)); b <- which(txt == "<!-- /results -->"); b <- b[b > a[1]][1]
  if (length(a) != 1 || is.na(b)) stop("No marks for '", k, "' in the guide.")
  txt <- c(txt[seq_len(a)], enc2utf8(unlist(results[[k]]())), txt[b:length(txt)])
}
# The same text, but for one unit in the last decimal: a value halfway between two roundings (1,626,827.875) goes up on one
# computer and down on another. Whole numbers (degrees of freedom), letters and words must be identical.
same_line <- function(x, y) {
  if (identical(x, y)) return(TRUE)
  dec <- "[0-9][0-9,]*[.][0-9]+"
  if (!identical(gsub(dec, "#", x), gsub(dec, "#", y))) return(FALSE)
  a <- regmatches(x, gregexpr(dec, x))[[1]]; b <- regmatches(y, gregexpr(dec, y))[[1]]
  places <- function(v) nchar(sub(".*[.]", "", v)); num <- function(v) as.numeric(gsub(",", "", v))
  all(places(a) == places(b)) && all(abs(num(a) - num(b)) < 1.5 * 10^-places(a))
}
if ("--check" %in% commandArgs(TRUE)) {
  if (length(txt) != length(old) || !all(mapply(same_line, txt, old))) {
    cat("In the guide, not from the app:", setdiff(old, txt), "From the app, not in the guide:", setdiff(txt, old), sep = "\n  ")
    stop("The results in docs/USER_GUIDE_TH.md are not those of the app: run Rscript scripts/guide_results.R", call. = FALSE)
  }
  cat("ok   the results in the Thai guide are those of the app\n")
} else { writeLines(txt, guide, useBytes = TRUE); cat("updated", length(results), "examples in", guide, "\n") }
