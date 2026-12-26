# Helpers of the headless app tests; sourced inside testServer(), where they see the app's reactives
n <- 0
run <- function(...) { n <<- n + 1; session$setInputs(..., go_aov = n) }
run_script <- function(txt) { e <- new.env(); old <- setwd(tempdir()); on.exit(setwd(old)); invisible(capture.output(eval(parse(text = txt), e))); e }   # in another folder: the script must not need the app files
# the R code offered on the ANOVA screen, run on its own, must give the same table, means, letters and simple effects
aov_script_check <- function(label) {
  r <- ok(); e <- run_script(aov_script())
  pv <- if (!is.null(r$by_env)) NULL else if (identical(r$ss_type, "II")) e$tab[["Pr(>F)"]] else if (inherits(e$fit, "aovlist")) unlist(lapply(summary(e$fit), function(s) s[[1]][["Pr(>F)"]])) else summary(e$fit)[[1]][["Pr(>F)"]]
  same_table <- if (is.null(r$by_env)) (isTRUE(all.equal(unname(pv[!is.na(pv)]), r$anova$P[!is.na(r$anova$P)])) && (if (!is.null(e$cv_a)) isTRUE(all.equal(c(e$cv_a, e$cv_b), c(r$cv_a, r$cv_b))) else isTRUE(all.equal(e$cv, r$cv)))) else {
    ai <- function(src) r$anova$P[r$anova$Source == src]; tr <- r$treatment
    p_env <- if (!is.null(e$p_env)) unname(e$p_env) else e$tab[["Pr(>F)"]][e$i_env]
    isTRUE(all.equal(e$tab[["Pr(>F)"]][c(e$i_trt, e$i_int)], c(ai(tr), ai(paste(tr, r$env, sep = ":"))))) && isTRUE(all.equal(p_env, ai(r$env))) && isTRUE(all.equal(e$cv, r$cv)) &&
      isTRUE(all.equal(e$by_env$ErrorMS, r$by_env$ErrorMS)) && isTRUE(all.equal(e$by_env$ErrorDF, r$by_env$ErrorDF)) && isTRUE(all.equal(e$by_env$P, r$by_env$P)) && isTRUE(all.equal(unname(e$bartlett_p), r$bartlett$p))
  }
  same_means <- all(vapply(r$factors, function(f) { m <- r$means[[f]]; g <- trimws(e$cmp[[f]]$groups[m$Treatment, "groups"])
    isTRUE(all.equal(unname(e$cmp[[f]]$means[m$Treatment, 1]), m$Mean)) && (r$interaction_significant || identical(unname(g), m$Group)) }, NA))
  same_simple <- all(vapply(names(r$simple), function(nm) { sm <- r$simple[[nm]]; cf <- attr(sm, "compare"); af <- attr(sm, "at")
    all(vapply(seq_len(nrow(sm)), function(i) { x <- e$simple[[paste(cf, "within", af, "=", sm[[af]][i])]]
      identical(trimws(x$groups[sm[[cf]][i], "groups"]), sm$Group[i]) }, NA)) }, NA))
  check(same_table && same_means && same_simple, paste("ANOVA script reproduces the app:", label))
}
