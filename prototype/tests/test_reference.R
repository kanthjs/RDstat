# Checks the app's analyses against independent software: other R packages, or base R fitted another way. The tests in
# test_server.R compare with the original STAR program (R 2.15.1) and with the R code the app writes; this file covers
# what those cannot: the tests this app computes itself (Games-Howell, Dunn, trimmed means) and the error strata of the
# split plot, and unequal numbers of plots: type II sums of squares (car), adjusted means and letters (emmeans). A reference package that is not installed is skipped with a note, so the file runs anywhere; CI installs
# them. Run from anywhere: Rscript prototype/tests/test_reference.R
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
app_dir <- file.path(here, "..", "app")
for (f in list.files(file.path(app_dir, "star"), "^star_.*[.]R$", full.names = TRUE)) source(f)
check <- function(cond, msg) if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE) else cat("ok  ", msg, "\n")
skipped <- character()
have <- function(pkg) { ok <- requireNamespace(pkg, quietly = TRUE); if (!ok) skipped <<- c(skipped, pkg); ok }
same <- function(a, b, tol = 1e-6) isTRUE(all.equal(unname(as.numeric(a)), unname(as.numeric(b)), tolerance = tol))

crd <- read.csv(file.path(app_dir, "example_crd.csv"), stringsAsFactors = FALSE)   # Gomez & Gomez insecticide trial
crd$Insecticide <- factor(crd$Insecticide, levels = unique(crd$Insecticide))
sp <- read.csv(file.path(app_dir, "example_split.csv"), stringsAsFactors = FALSE)  # Gomez & Gomez nitrogen x variety
pairs_of <- function(lv) { p <- utils::combn(length(lv), 2); paste(lv[p[1, ]], "-", lv[p[2, ]]) }

# ---- Welch's ANOVA and Games-Howell (rstatix) ----
w <- star_welch(crd, "GrainYield", "Insecticide")
ref <- stats::oneway.test(GrainYield ~ Insecticide, crd, var.equal = FALSE)
check(same(w$statistic, ref$statistic) && same(w$df2, ref$parameter[2]) && same(w$p, ref$p.value), "Welch's ANOVA: F, df and p equal stats::oneway.test()")
if (have("rstatix")) {
  gh <- as.data.frame(rstatix::games_howell_test(crd, GrainYield ~ Insecticide))
  key <- paste(gh$group1, "-", gh$group2)
  i <- match(w$pairs$Comparison, key)
  check(!anyNA(i) && same(abs(w$pairs$Difference), abs(gh$estimate[i])) && same(w$pairs$P, gh$p.adj[i], tol = 1e-3),
        "Games-Howell: differences and p values equal rstatix::games_howell_test()")
}

# ---- Kruskal-Wallis and Dunn's test (dunn.test) ----
np <- star_nonparametric(crd, "GrainYield", "Insecticide", posthoc = "dunn_holm")
kw <- stats::kruskal.test(GrainYield ~ Insecticide, crd)
check(same(np$statistic, kw$statistic) && same(np$p, kw$p.value), "Kruskal-Wallis: H and p equal stats::kruskal.test()")
if (have("dunn.test")) {
  dt <- NULL; invisible(utils::capture.output(dt <- dunn.test::dunn.test(crd$GrainYield, crd$Insecticide, method = "none", altp = TRUE, kw = FALSE, table = FALSE)))
  # dunn.test labels pairs "B - A" in its own order; compare the unordered pair. Its Holm column skips the step-down's
  # running maximum, so the adjustment is checked against p.adjust() of its unadjusted p values instead.
  key <- vapply(strsplit(dt$comparisons, " - ", fixed = TRUE), function(z) paste(sort(z), collapse = "|"), "")
  mine <- vapply(strsplit(np$pairs$Comparison, " - ", fixed = TRUE), function(z) paste(sort(z), collapse = "|"), "")
  i <- match(mine, key)
  check(!anyNA(i) && same(abs(np$pairs$z), abs(dt$Z[i])) && same(np$pairs$P.adj, stats::p.adjust(dt$altP[i], "holm")),
        "Dunn's test (Holm): z and p equal dunn.test::dunn.test(), adjusted with p.adjust(\"holm\")")
}

# ---- trimmed means: Wilcox's one-way test and Yuen's test (WRS2) ----
tm <- star_trimmed(crd, "GrainYield", "Insecticide", B = 200)
if (have("WRS2")) {
  t1 <- WRS2::t1way(GrainYield ~ Insecticide, data = crd, tr = 0.2)
  check(same(tm$statistic, t1$test) && same(tm$df2, t1$df2) && same(tm$p, t1$p.value), "Trimmed-means ANOVA: F, df and p equal WRS2::t1way()")
  lv <- levels(crd$Insecticide)
  ok <- all(vapply(seq_len(nrow(tm$pairs)), function(j) {
    ab <- strsplit(tm$pairs$Comparison[j], " - ", fixed = TRUE)[[1]]
    sub <- droplevels(crd[crd$Insecticide %in% ab, ]); sub$Insecticide <- factor(sub$Insecticide, levels = ab)
    y <- WRS2::yuen(GrainYield ~ Insecticide, data = sub, tr = 0.2)
    same(abs(tm$pairs$t[j]), abs(y$test)) && same(tm$pairs$DF[j], y$df) && same(tm$pairs$P[j], y$p.value)
  }, NA))
  check(ok, "Yuen's test: t, df and p of every pair equal WRS2::yuen()")
}

# ---- split plot in RCBD: the two error strata fitted as aov(Error()) ----
r <- star_splitplot(sp, "Yield", "Nitrogen", "Variety", block = "Rep", design = "SplitRCBD")
spf <- sp; for (k in c("Rep", "Nitrogen", "Variety")) spf[[k]] <- factor(spf[[k]])
s <- summary(stats::aov(Yield ~ Nitrogen * Variety + Error(Rep / Nitrogen), data = spf))
whole <- s[["Error: Rep:Nitrogen"]][[1]]; within <- s[["Error: Within"]][[1]]
fv <- function(tab, src) tab[["F value"]][trimws(rownames(tab)) == src]
check(same(r$anova$F[r$anova$Source == "Nitrogen"], fv(whole, "Nitrogen")) && same(r$anova$F[r$anova$Source == "Variety"], fv(within, "Variety")) &&
        same(r$anova$F[r$anova$Source == "Nitrogen:Variety"], fv(within, "Nitrogen:Variety")),
      "Split plot RCBD: F of main plot, sub plot and interaction equal aov() with Error(Rep / Nitrogen)")
# (not compared with nlme::lme(): here Error(a) MS is below Error(b) MS, so REML sets the main-plot variance to zero and
# pools the two errors; the ANOVA of Gomez & Gomez keeps them apart, as aov(Error()) does)

# ---- RCBD with a missing plot: Yates's estimate equals the value that minimises the error sum of squares ----
rc <- subset(sp, Variety == unique(sp$Variety)[1])[c("Rep", "Nitrogen", "Yield")]
miss <- rc; miss$Yield[2] <- NA
r <- star_aov(miss, "Yield", "Nitrogen", block = "Rep", design = "RCBD")
sse <- function(v) { z <- miss; z$Yield[2] <- v; z$Rep <- factor(z$Rep); z$Nitrogen <- factor(z$Nitrogen); sum(stats::resid(stats::lm(Yield ~ Rep + Nitrogen, z))^2) }
opt <- stats::optimize(sse, range(rc$Yield) + c(-1, 1) * diff(range(rc$Yield)))
check(same(r$anova$SS[r$anova$Source == "Error"], opt$objective, tol = 1e-5) && r$anova$DF[r$anova$Source == "Error"] == (3 - 1) * (length(unique(rc$Nitrogen)) - 1) - 1,
      "RCBD missing plot: error SS is the minimum over the missing value (Yates), with one error df less")

# ---- unbalanced two-factor CRD: type II sums of squares (car) ----
tg <- ToothGrowth[-c(1, 2, 15, 33, 47), ]; tg$dose <- factor(tg$dose)
r <- star_aov(tg, "len", c("supp", "dose"), design = "CRD")
if (have("car")) {
  ref <- car::Anova(stats::lm(len ~ supp * dose, tg), type = 2)
  check(same(r$anova$SS[1:4], ref[["Sum Sq"]]) && same(r$anova$F[1:3], ref[["F value"]][1:3]) && same(r$anova$P[1:3], ref[["Pr(>F)"]][1:3]),
        "Unbalanced CRD with two factors: SS, F and p equal car::Anova(type = 2)")
}

# ---- unequal numbers of plots: adjusted means and p values of the pairs (emmeans), type II over environments (car) ----
# The letters must say what the p values say: two means share a letter exactly when p >= alpha.
agree <- function(m, p) { # m: means table with Group; p: matrix of p values named by treatment
  g <- strsplit(m$Group, ""); names(g) <- m$Treatment
  all(vapply(utils::combn(m$Treatment, 2, simplify = FALSE), function(ab) (length(intersect(g[[ab[1]]], g[[ab[2]]])) > 0) == (p[ab[1], ab[2]] >= 0.05), NA))
}
emm_p <- function(em, adjust) { x <- as.data.frame(pairs(em, adjust = adjust)); lv <- as.character(as.data.frame(em)[[1]])
  p <- matrix(1, length(lv), length(lv), dimnames = list(lv, lv)); ij <- utils::combn(length(lv), 2)
  p[t(ij)] <- x$p.value; p[t(ij)[, 2:1]] <- x$p.value; p }
if (have("emmeans") && have("car")) {
  set.seed(2026); bad <- c(one = 0, two = 0, rcbd = 0, comb = 0); lettered <- bad
  note <- function(k, r, f, em, adjust, adjusted = TRUE) {
    m <- r$means[[f]]; e <- as.data.frame(em); i <- match(m$Treatment, as.character(e[[1]]))
    if (!same(m$Mean, e$emmean[i]) || (adjusted && !same(m$SE, e$SE[i]))) bad[[k]] <<- bad[[k]] + 1
    if (!anyNA(m$Group)) { lettered[[k]] <<- lettered[[k]] + 1; if (!agree(m, emm_p(em, adjust))) bad[[k]] <<- bad[[k]] + 1 }
  }
  for (i in 1:12) for (tst in c("LSD", "HSD")) {
    adj <- if (tst == "LSD") "none" else "tukey"
    d <- data.frame(T = factor(rep(LETTERS[1:5], sample(2:9, 5, TRUE)))); d$y <- rnorm(5, 0, 1.6)[d$T] + rnorm(nrow(d), 10)
    r <- star_aov(d, "y", "T", design = "CRD", test = tst); note("one", r, "T", emmeans::emmeans(lm(y ~ T, d), "T"), adj, FALSE)
    d <- expand.grid(A = factor(1:3), B = factor(1:4), k = 1:4); d <- d[-sample(24:48, 9), ]; d$y <- rnorm(3, 0, 1.5)[d$A] + rnorm(4, 0, 1.5)[d$B] + rnorm(nrow(d), 10)
    r <- star_aov(d, "y", c("A", "B"), design = "CRD", test = tst); full <- lm(y ~ A * B, d); add <- lm(y ~ A + B, d)
    # the error of the full model, as in the table: emmeans gets its sigma and df
    use <- function(f) { g <- emmeans::ref_grid(add); g@V <- g@V * sigma(full)^2 / sigma(add)^2; df <- df.residual(full); g@dffun <- function(k, dfargs) dfargs$df; g@dfargs <- list(df = df); emmeans::emmeans(g, f) }
    for (f in c("A", "B")) note("two", r, f, use(f), adj)
    r <- star_combined(d, "y", "A", "B", design = "CRD", test = tst); ref <- car::Anova(full, type = 2)
    if (!same(sort(r$anova$F[1:2]), sort(ref[["F value"]][1:2]))) bad[["comb"]] <- bad[["comb"]] + 1
    for (f in c("A", "B")) note("comb", r, f, use(f), adj)
    d <- expand.grid(T = factor(1:6), R = factor(1:4)); d$y <- rnorm(6, 0, 1.6)[d$T] + rnorm(4, 0, 2)[d$R] + rnorm(24, 10); d$y[sample(24, 2)] <- NA
    r <- star_aov(d, "y", "T", "R", design = "RCBD", test = tst); note("rcbd", r, "T", emmeans::emmeans(lm(y ~ T + R, d), "T"), adj)
  }
  check(all(lettered >= 5), "Unequal plots: enough data sets with letters to compare")
  check(bad[["one"]] == 0, "Unequal replication, CRD: letters agree with the p values of emmeans (LSD, Tukey-Kramer)")
  check(bad[["two"]] == 0, "Unbalanced two-factor CRD: adjusted means, SE and letters equal emmeans")
  check(bad[["rcbd"]] == 0, "RCBD with missing plots: adjusted means, SE and letters equal emmeans")
  check(bad[["comb"]] == 0, "Combined CRD with unequal plots: F equals car::Anova(type = 2); adjusted means and letters equal emmeans")
}

# ---- random environments: the treatment against the interaction, as aov() with Error(Env:Treatment) ----
set.seed(4); d <- expand.grid(T = factor(1:4), E = factor(1:5), k = 1:3); d$y <- rnorm(4)[d$T] + rnorm(5)[d$E] + rnorm(20, 0, 0.8)[interaction(d$T, d$E)] + rnorm(60, 10)
r <- star_combined(d, "y", "T", "E", design = "CRD", env_effect = "random")
s <- summary(suppressWarnings(stats::aov(y ~ E + T + Error(E:T), d)))[["Error: E:T"]][[1]]
check(same(r$anova$F[r$anova$Source == "T"], fv(s, "T")), "Combined CRD, random environments: F of the treatment equals aov() with Error(E:T)")

# ---- repeated measures: Greenhouse-Geisser, Huynh-Feldt and Mauchly (anova.mlm, mauchly.test) ----
set.seed(5); w <- matrix(rnorm(60), 15) %*% chol(0.5^abs(outer(1:4, 1:4, "-"))) + 10; g <- factor(rep(1:3, each = 5)); w <- w + outer(as.integer(g), 1:4) * 0.4
l <- data.frame(plot = rep(1:15, 4), trt = rep(g, 4), time = rep(1:4, each = 15), y = as.vector(w))
r <- star_repeated(l, "y", "trt", "time", block = "plot", design = "RepCRD")
fit <- stats::lm(w ~ g); a <- stats::anova(fit, X = ~1, test = "Spherical"); mt <- stats::mauchly.test(fit, X = ~1)
check(same(r$anova$F[r$anova$Source == "time"], a["(Intercept)", "F"]) && same(r$sphericity$mauchly$W, mt$statistic) && same(r$sphericity$mauchly$p, mt$p.value),
      "Repeated measures: F of time and Mauchly's W and p equal anova.mlm() and mauchly.test()")

# ---- ties in rank tests, unequal variances and one-sided t tests, regression and correlation against base R ----
set.seed(6); ok <- c(kw = TRUE, fr = TRUE, tt = TRUE, reg = TRUE)
for (i in 1:15) {
  d <- expand.grid(T = factor(1:4), B = factor(1:6)); d$y <- sample(1:4, 24, TRUE)
  k <- star_nonparametric(d, "y", "T"); q <- stats::kruskal.test(y ~ T, d); ok["kw"] <- ok["kw"] && same(k$statistic, q$statistic) && same(k$p, q$p.value)
  k <- star_nonparametric(d, "y", "T", block = "B"); q <- stats::friedman.test(y ~ T | B, d); ok["fr"] <- ok["fr"] && same(k$statistic, q$statistic) && same(k$p, q$p.value)
  z <- data.frame(g = rep(c("a", "b"), c(5, 9)), y = rnorm(14, 10, rep(c(1, 3), c(5, 9)))); alt <- c("two.sided", "less", "greater")[i %% 3 + 1]
x <- star_ttest(z, "independent", "y", "g", alternative = alt)$test; p <- lapply(c(TRUE, FALSE), function(v) stats::t.test(y ~ g, z, var.equal = v, alternative = alt))
  ok["tt"] <- ok["tt"] && same(x$P, vapply(p, function(v) v$p.value, 0)) && same(x$DF, vapply(p, function(v) unname(v$parameter), 0))
  m <- mtcars[sample(32, 20), ]; x <- star_regression(m, "mpg", c("wt", "hp"))$coefficients; ok["reg"] <- ok["reg"] && same(as.matrix(x[2:5]), summary(stats::lm(mpg ~ wt + hp, m))$coefficients)
}
check(ok["kw"] && ok["fr"], "Rank tests with many ties: Kruskal-Wallis and Friedman equal base R")
check(ok["tt"], "t tests with unequal variances and sizes, one- and two-sided: p equals t.test()")
check(ok["reg"], "Multiple regression: estimates, SE, t and p equal lm()")

if (length(skipped)) cat("\nskipped (package not installed):", paste(unique(skipped), collapse = ", "), "\n")
cat("\nAll reference checks passed.\n")
