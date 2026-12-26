# The same analysis of variance for several responses (traits) of one trial, put side by side in one table per factor:
# a trial usually measures many traits on the same plots, and reports give them as columns. Each trait goes through
# fit_design(), the function behind the Run button, so a column here equals running that trait on its own.

# numeric columns that can be traits: not the columns the design uses
trait_choices <- function(d, s) setdiff(numeric_cols(d), c(s$trt, s$trt_main, s$trt_sub, s$blk, s$env))
# those ticked at first: not the columns that number or name plots (by their name, or 1, 2, ..., k equally often each),
# the response of the run first, and at most `max_n` so that a file with many columns does not start a long calculation
trait_defaults <- function(d, choices, resp, max_n = 10) {
  id_name <- "^(rep(lication)?s?|blocks?|blk|plot|pot|plant|sample|entry|row|col(umn)?|range|id|no|num(ber)?|obs|year|site|season|day|ซ้ำ|บล็อ[กค]|แปลง|กระถาง|ต้น|ลำดับ|ปี|ฤดู)(ที่)?[ ._-]*(id|no|number|#)?[.]?$"
  is_id <- vapply(choices, function(cc) {
    if (grepl(id_name, trimws(cc), ignore.case = TRUE, perl = TRUE)) return(TRUE)
    n <- table(star_parse_number(d[[cc]])); v <- as.numeric(names(n))
    length(v) >= 2 && all(v == seq_along(v)) && length(unique(as.integer(n))) == 1
  }, NA)
  utils::head(unique(c(intersect(resp, choices), choices[!is_id])), max_n)
}
# decimals for one trait: 2 as on the Results tab, more when the standard error of the mean would show as 0.0x
trait_digits <- function(sem) {
  sem <- sem[is.finite(sem) & sem > 0]
  if (!length(sem)) return(2)
  max(2, min(5, 1 - floor(log10(min(sem)))))
}
# the worst light of the assumption checks of one result, in words; main plots (split plot, repeated measures) included
trait_check <- function(r) {
  if (is.null(r$diagnostics)) return("-")
  l <- tryCatch(star_assumption_lights(r)$Light, error = function(e) NULL)
  if (isFALSE(r$diagnostics$main_plot$ok)) l <- c(l, "red")
  l <- l[!is.na(l)]
  if (!length(l)) "-" else if ("red" %in% l) "check" else if ("yellow" %in% l) "mild" else "ok"
}

# `fits` is a named list of fit_design() results, one per trait. Returns the traits that were analysed, the message of
# each one that could not be, a display table per factor, the cell means of two factors, and numeric tables for Excel.
multi_trait_tables <- function(fits) {
  bad <- vapply(fits, inherits, NA, "star_error")
  out <- list(errors = vapply(fits[bad], function(r) r$message, ""), traits = names(fits)[!bad],
              notes = Filter(length, lapply(fits[!bad], function(r) r$data_notes)))
  fits <- fits[!bad]
  if (!length(fits)) return(out)
  r1 <- fits[[1]]
  fs <- r1$factors
  digits <- vapply(fits, function(r) trait_digits(vapply(fs, function(f) precision_of(r, f)[["sem"]], 0)), 0)
  # levels in the order of the first trait; a level that only another trait has (all missing in the first) is added
  levels_of <- function(f) unique(unlist(lapply(fits, function(r) as.character(r$means[[f]]$Treatment))))
  f_test <- function(r, effect) {
    e <- r$effects[r$effects$Effect == effect, ]
    if (nrow(e) && !is.na(e$F)) paste0(fmt_n(e$F), sig_mark(e$P, r$alpha)) else "-"
  }
  inter <- if (length(fs) == 2) paste(fs, collapse = ":")
  footer_labels <- function(f) c(paste0("F test (", f, ")"), if (!is.null(inter)) paste0("F test (", paste(fs, collapse = " x "), ")"),
                                 "Grand mean", if (is.null(r1$cv_a)) "CV (%)" else "CV (%) (a) / (b)", "SE(m)", sprintf("LSD (%s)", r1$alpha), "Assumptions")
  out$tables <- lapply(setNames(fs, fs), function(f) {
    lv <- levels_of(f)
    tb <- data.frame(c(lv, footer_labels(f)), stringsAsFactors = FALSE)
    names(tb) <- f
    for (y in names(fits)) {
      r <- fits[[y]]; m <- r$means[[f]]; i <- match(lv, m$Treatment); dg <- digits[[y]]; pr <- precision_of(r, f)
      mean_txt <- ifelse(is.na(i), "-", fmt_n(m$Mean[i], dg))
      if (letters_shown(r, f)) mean_txt <- trimws(paste(mean_txt, ifelse(is.na(m$Group[i]), "", m$Group[i])))
      tb[[y]] <- c(mean_txt, f_test(r, f), if (!is.null(inter)) f_test(r, inter), fmt_n(r$grand_mean, dg),
                   if (is.null(r$cv_a)) sprintf("%.1f", r$cv) else sprintf("%.1f / %.1f", r$cv_a, r$cv_b),
                   fmt_n(pr[["sem"]], dg), fmt_n(pr[["lsd"]], dg), trait_check(r))
    }
    tb
  })
  out$adjusted <- names(fits)[vapply(fits, function(r) isTRUE(r$adjusted), NA)]
  out$interaction <- names(fits)[vapply(fits, function(r) isTRUE(r$interaction_significant), NA)]
  if (length(fs) == 2) {
    key <- function(cl) paste(cl[[fs[1]]], cl[[fs[2]]], sep = "\r")
    all_cells <- unique(do.call(rbind, lapply(fits, function(r) data.frame(a = as.character(r$cells[[fs[1]]]), b = as.character(r$cells[[fs[2]]]), stringsAsFactors = FALSE))))
    cells <- setNames(data.frame(all_cells$a, all_cells$b, stringsAsFactors = FALSE), fs)
    for (y in names(fits)) {
      cl <- fits[[y]]$cells; v <- cl$Mean[match(key(cells), key(cl))]
      cells[[y]] <- ifelse(is.na(v), "-", fmt_n(v, digits[[y]]))
    }
    out$cells <- cells
  }
  out$tests <- lapply(setNames(fs, fs), function(f) unique(vapply(fits, function(r) unname(r$tests_used[[f]]), "")))
  # numbers for Excel, unrounded
  back <- if (!is.null(r1$transform)) transforms[[r1$transform]]$back
  out$means_long <- do.call(rbind, lapply(names(fits), function(y) do.call(rbind, lapply(fs, function(f) {
    r <- fits[[y]]; m <- r$means[[f]]; pr <- precision_of(r, f)
    x <- data.frame(Trait = y, Factor = f, Level = as.character(m$Treatment), Mean = m$Mean, N = m$N, SE = m$SE,
                    Group = if (letters_shown(r, f)) m$Group else "", `SE(m)` = pr[["sem"]], SED = pr[["sed"]], LSD = pr[["lsd"]],
                    check.names = FALSE, stringsAsFactors = FALSE)
    if (!is.null(back)) x$`Mean (original unit)` <- back(m$Mean)
    x
  }))))
  out$f_tests <- do.call(rbind, lapply(names(fits), function(y) {
    r <- fits[[y]]; e <- r$effects
    data.frame(Trait = y, Effect = e$Effect, DF = e$DF, F = e$F, P = e$P, Significant = ifelse(e$Significant, "yes", "no"),
               `Grand mean` = r$grand_mean, `CV (%)` = r$cv, `CV(a) (%)` = r$cv_a %||% NA_real_, Assumptions = trait_check(r),
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  out
}
# what the letters and the last rows of the tables mean
multi_trait_note <- function(mt, s) paste0(
  "Means with the same letter within a column are not significantly different (", paste(vapply(names(mt$tests), function(f) paste0(if (length(mt$tests) > 1) paste0(f, ": "), paste(mt$tests[[f]], collapse = " / ")), ""), collapse = "; "), " test, alpha = ", format(s$alpha),
  "). A column without letters has no significant F test for the factor", if (length(mt$tables) == 2) ", or a significant interaction" else "", ". ", sig_mark_note(s$alpha),
  " Assumptions: ok = met, mild = a small departure the analysis tolerates, check = a clear departure or an outlier.",
  if (length(mt$adjusted)) sprintf(" The means of %s are adjusted (least-squares means), and their SE(m) and LSD are averages over the treatments.", paste(mt$adjusted, collapse = ", ")) else "",
  if (s$transform != "none") sprintf(" All traits were transformed as %s; the means are on the transformed scale.", transforms[[s$transform]]$label) else "")

multi_trait_ui <- function() div(
  div(class = "get-box", lang = "th",
      p(strong("ใช้เมื่อ: "), "วัดหลายลักษณะในแปลงเดียวกัน เช่น ผลผลิต ความสูง น้ำหนัก 1,000 เมล็ด แล้วต้องการตารางเดียวสำหรับรายงาน"),
      p(strong("วิธีใช้: "), "กด Run analysis ก่อน 1 ครั้ง จากนั้นเลือกลักษณะด้านล่าง แอปจะวิเคราะห์ทุกลักษณะด้วยแผนการทดลองและตัวเลือกเดียวกับที่กด Run"),
      p(strong("ข้อควรระวัง: "), "ช่อง Assumptions ที่ขึ้นว่า check ให้เลือกลักษณะนั้นเป็น Response variable แล้วดูแท็บ Outliers & assumptions ก่อนนำไปรายงาน")),
  uiOutput("mt_picker"),
  uiOutput("mt_results"))
