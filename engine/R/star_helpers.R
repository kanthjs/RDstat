## Internal helpers shared by star_aov() and star_splitplot().
## Note: zzz_compat.R masks data.frame() with stringsAsFactors = TRUE, so every call here sets it explicitly.

.star_check_columns <- function(data, cols, what) {
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols)) stop("Column '", missing_cols[1], "' not found.", call. = FALSE)
  if (anyDuplicated(cols)) stop(what, " must be different columns.", call. = FALSE)
  invisible(TRUE)
}

# LSD for few levels, Tukey otherwise, unless the user chose a test
.star_test_for <- function(test, n_levels) {
  if (test != "auto") test else if (n_levels <= 5) "LSD" else "HSD"
}

# One mean-separation test on a set of observations (agricolae), returned as a tidy data frame.
# `model_se = TRUE` replaces the per-group SE with the model-based sqrt(mse / n).
.star_compare_means <- function(y, tr, test, dfe, mse, alpha, model_se = FALSE) {
  tr <- droplevels(tr)
  unequal <- length(unique(table(tr[!is.na(y)]))) > 1
  cmp <- switch(test,
    LSD = agricolae::LSD.test(y, tr, dfe, mse, alpha, console = FALSE),
    bonferroni = agricolae::LSD.test(y, tr, dfe, mse, alpha, p.adj = "bonferroni", console = FALSE),
    HSD = agricolae::HSD.test(y, tr, dfe, mse, alpha, unbalanced = unequal, console = FALSE),
    duncan = agricolae::duncan.test(y, tr, dfe, mse, alpha, console = FALSE),
    SNK = agricolae::SNK.test(y, tr, dfe, mse, alpha, console = FALSE),
    scheffe = agricolae::scheffe.test(y, tr, dfe, mse, Fc = NA_real_, alpha = alpha, console = FALSE),
    stop("Unknown mean comparison test: ", test, call. = FALSE))
  m <- cmp$means
  if (unequal && test %in% c("LSD", "bonferroni", "HSD", "scheffe")) {
    # with unequal replication agricolae's letters can contradict its own p values (two means that differ share a
    # letter), so the letters are made from the p value of every pair
    lv <- rownames(m)
    se <- sqrt(mse * outer(1 / m$r, 1 / m$r, "+"))
    cmp$groups[lv, "groups"] <- .star_letters(lv, m$y, .star_pair_p(m$y, se, test, dfe), alpha)
  }
  out <- data.frame(
    Treatment = rownames(m), Mean = m$y, N = m$r, SE = m$std / sqrt(m$r),
    Group = trimws(as.character(cmp$groups[rownames(m), "groups"])), stringsAsFactors = FALSE)
  out <- out[match(levels(tr), out$Treatment), ]
  if (model_se) out$SE <- sqrt(mse / out$N)
  rownames(out) <- NULL
  out
}

# p value of every pair of means `m`, given the matrix `se` of the standard errors of their differences. LSD: t test;
# Bonferroni: t test times the number of pairs; HSD: studentized range (Tukey-Kramer); Scheffe: F. Duncan and SNK use the
# studentized range for the number of means the pair spans, and a pair inside a span that does not differ does not differ.
.star_pair_p <- function(m, se, test, dfe) {
  k <- length(m)
  t <- abs(outer(m, m, "-")) / se
  p <- switch(test,
    LSD = 2 * stats::pt(-t, dfe),
    bonferroni = pmin(1, k * (k - 1) / 2 * 2 * stats::pt(-t, dfe)),
    HSD = stats::ptukey(t * sqrt(2), k, dfe, lower.tail = FALSE),
    scheffe = stats::pf(t^2 / (k - 1), k - 1, dfe, lower.tail = FALSE),
    {
      rk <- rank(m, ties.method = "first")
      span <- abs(outer(rk, rk, "-")) + 1
      p0 <- matrix(1, k, k)
      up <- span > 1
      p0[up] <- stats::ptukey(t[up] * sqrt(2), span[up], dfe, lower.tail = FALSE)
      if (test == "duncan") p0[up] <- 1 - (1 - p0[up])^(1 / (span[up] - 1))
      o <- order(rk); q <- p0[o, o, drop = FALSE]
      if (k > 2) for (w in (k - 2):1) for (i in seq_len(k - w)) { # widest span first
        j <- i + w
        q[i, j] <- max(q[i, j], if (i > 1) q[i - 1, j], if (j < k) q[i, j + 1])
        q[j, i] <- q[i, j]
      }
      p0[o, o] <- q
      p0
    })
  p <- matrix(p, k, k)
  diag(p) <- 1
  p
}

# Letters from a matrix of pairwise p values (rows and columns in the order of `lv`), highest value first: two means
# share a letter exactly when their p value is at least alpha. The means that do not differ usually form runs of the
# ordered means, one letter each; when they do not (unequal replication or variances) the letters are found with the
# insert-and-absorb algorithm (Piepho 2004).
.star_letters <- function(lv, values, p, alpha) {
  o <- order(values, decreasing = TRUE)
  k <- length(o)
  same <- !(p[o, o, drop = FALSE] < alpha)
  same[is.na(same)] <- TRUE
  same <- same & t(same)
  diag(same) <- TRUE
  last <- vapply(seq_len(k), function(i) { j <- i; while (j < k && all(same[i:(j + 1), i:(j + 1)])) j <- j + 1; j }, 0)
  keep <- last > cummax(c(0, last[-k]))
  cols <- vapply(which(keep), function(i) seq_len(k) >= i & seq_len(k) <= last[i], logical(k))
  cols <- matrix(cols, nrow = k)
  if (any(same & tcrossprod(cols + 0) == 0)) {
    cols <- matrix(TRUE, k, 1)
    for (i in seq_len(k - 1)) for (j in (i + 1):k) {
      if (same[i, j]) next
      for (h in rev(which(cols[i, ] & cols[j, ]))) {
        a <- b <- cols[, h]; a[i] <- FALSE; b[j] <- FALSE
        cols <- cols[, -h, drop = FALSE]
        for (new in list(a, b)) if (!any(colSums(cols & new) == sum(new))) cols <- cbind(cols, new, deparse.level = 0)
      }
    }
    pos <- apply(cols, 2, function(z) sum(which(z)[1] * (k + 1), max(which(z))))
    cols <- cols[, order(pos), drop = FALSE]
  }
  sym <- c(letters, LETTERS, 1:9, c(".", "+", "-", "*", "/", "#", "$", "%", "&", "^", "[", "]", ":", "@", ";", "_", "?", "!", "=", "|"))
  sym <- rep_len(sym, ncol(cols))
  stats::setNames(apply(cols, 1, function(z) paste(sym[z], collapse = ""))[match(seq_len(k), o)], lv)
}

# Adjusted (least-squares) means of `cmp_f` from the linear model `fit`, and their comparison. Every level is averaged
# over the same combinations of the other factors and blocks, each counted equally, so a treatment gains nothing from
# the blocks it is missing from or from the levels of the other factor it was tried with more often. `at` (a named list
# of one level) restricts the average to that level of another factor; `d` holds the observed rows only. The attribute
# "sed" is the average standard error of a difference.
.star_adjusted_means <- function(fit, d, y, cmp_f, test, dfe, mse, alpha, at = NULL) {
  tt <- stats::delete.response(stats::terms(fit))
  grid <- expand.grid(c(fit$xlevels, list(stringsAsFactors = FALSE)))
  names(grid) <- gsub("`", "", names(fit$xlevels), fixed = TRUE)
  for (nm in names(at)) grid <- grid[grid[[nm]] == at[[nm]], , drop = FALSE]
  xlev <- fit$xlevels; names(xlev) <- gsub("`", "", names(xlev), fixed = TRUE)
  X <- stats::model.matrix(tt, stats::model.frame(tt, grid, xlev = xlev), contrasts.arg = fit$contrasts)
  lv <- levels(droplevels(d[[cmp_f]]))
  L <- t(vapply(lv, function(z) colMeans(X[grid[[cmp_f]] == z, , drop = FALSE]), numeric(ncol(X))))
  m <- as.numeric(L %*% stats::coef(fit))
  V <- mse * L %*% summary(fit)$cov.unscaled %*% t(L)
  se <- sqrt(pmax(outer(diag(V), diag(V), "+") - 2 * V, 0))
  use <- !is.na(y)
  for (nm in names(at)) use <- use & d[[nm]] == at[[nm]]
  g <- .star_letters(lv, m, .star_pair_p(m, se, test, dfe), alpha)
  structure(data.frame(Treatment = lv, Mean = m, N = as.integer(table(factor(d[[cmp_f]][use], levels = lv))), SE = sqrt(diag(V)),
                       Group = unname(g), row.names = NULL, stringsAsFactors = FALSE), sed = mean(se[upper.tri(se)]))
}

# Mean, n and SE for every combination of two factors (first factor varies slowest)
.star_cell_means <- function(y, d, f1, f2) {
  ok <- !is.na(y)
  groups <- interaction(d[[f1]], d[[f2]], lex.order = TRUE)
  v <- split(y[ok], groups[ok])
  cells <- expand.grid(b = levels(d[[f2]]), a = levels(d[[f1]]), stringsAsFactors = FALSE)[, 2:1]
  names(cells) <- c(f1, f2)
  cells$Mean <- vapply(v, mean, 0, USE.NAMES = FALSE)
  cells$N <- lengths(v, use.names = FALSE)
  cells$SE <- vapply(v, stats::sd, 0, USE.NAMES = FALSE) / sqrt(cells$N)
  cells
}

# Compare `cmp_f` within each level of `at_f`; `dfe` / `mse` give the error term used.
.star_simple_effect <- function(y, d, cmp_f, at_f, test, dfe, mse, alpha, model_se = FALSE) {
  sm <- do.call(rbind, lapply(levels(d[[at_f]]), \(lv) {
    idx <- d[[at_f]] == lv & !is.na(y)
    m <- .star_compare_means(y[idx], droplevels(d[[cmp_f]][idx]), test, dfe, mse, alpha, model_se)
    out <- data.frame(lv, m, stringsAsFactors = FALSE)
    names(out)[1:2] <- c(at_f, cmp_f)
    out
  }))
  rownames(sm) <- NULL
  structure(sm, compare = cmp_f, at = at_f, test = test)
}

# Overall means of each factor. `dfe` / `mse` are named by factor (the error term used for that factor).
# Letters are dropped when the interaction is significant (main effects are then not compared).
.star_main_means <- function(y, d, factors, test, dfe, mse, alpha, interaction_sig, model_se = FALSE) {
  tests <- vapply(factors, \(f) .star_test_for(test, nlevels(d[[f]])), "")
  ok <- !is.na(y)
  means <- Map(\(f, tst) {
    m <- .star_compare_means(y[ok], d[[f]][ok], tst, dfe[[f]], mse[[f]], alpha, model_se)
    if (interaction_sig) m$Group <- NA_character_
    m
  }, factors, tests)
  list(means = means, tests = tests)
}

# The same from adjusted means (.star_adjusted_means) of the model `fit`
.star_main_adjusted <- function(fit, d, y, factors, tests, dfe, mse, alpha, interaction_sig) {
  out <- lapply(stats::setNames(factors, factors), \(f) {
    m <- .star_adjusted_means(fit, d, y, f, tests[[f]], dfe[[f]], mse[[f]], alpha)
    if (interaction_sig) m$Group <- NA_character_
    m
  })
  out
}

# Simple effects of a two-factor layout: each factor compared within every level of the other (with `adj_fit`, from the
# adjusted means of that model).
.star_simple_effects <- function(y, d, factors, test, dfe, mse, alpha, model_se = FALSE, adj_fit = NULL) {
  out <- Map(\(cmp_f, at_f) {
    tst <- .star_test_for(test, nlevels(d[[cmp_f]]))
    if (!is.null(adj_fit)) {
      sm <- do.call(rbind, lapply(levels(d[[at_f]]), \(lv) {
        m <- .star_adjusted_means(adj_fit, d, y, cmp_f, tst, dfe[[cmp_f]], mse[[cmp_f]], alpha, at = stats::setNames(list(lv), at_f))
        stats::setNames(data.frame(lv, m, stringsAsFactors = FALSE), c(at_f, cmp_f, names(m)[-1]))
      }))
      return(structure(sm, compare = cmp_f, at = at_f, test = tst))
    }
    .star_simple_effect(y, d, cmp_f, at_f, tst, dfe[[cmp_f]], mse[[cmp_f]], alpha, model_se)
  }, factors, rev(factors))
  names(out) <- paste(factors, "within", rev(factors))
  out
}

.star_best <- function(m) {
  sprintf("%s (%s)", m$Treatment[which.max(m$Mean)], format(round(max(m$Mean), 2), nsmall = 2))
}

.star_stat <- function(anova, nm) {
  i <- anova$Source == nm
  sprintf("F = %.2f, p %s", anova$F[i], .star_fmt_p(anova$P[i]))
}
