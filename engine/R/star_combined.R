## New API (not part of the original STAR): structured results for a combined analysis of variance of one treatment
## factor tested in several environments (sites, seasons or years), as STAR's combAOVTest does it.
##   design = "RCBD": y ~ Env + Rep(Env) + T + T:Env. Env is tested against Rep within Env; Rep within Env, T and
##                    T:Env against the pooled error.
##   design = "CRD" : y ~ Env + T + T:Env, every effect tested against the pooled error.
## Environments are fixed effects by default (as in STAR). With env_effect = "random" (sites or years seen as a sample of
## the environments the results should hold for; McIntosh 1983) the treatment is tested against the T x Env
## interaction instead of the pooled error, and its means are compared with that mean square and df. Mean separation follows STAR: with a significant T x Env interaction
## the treatments are compared within each environment and the environments within each treatment (pooled error);
## otherwise the significant main effects are compared (T with the pooled error, Env with Rep within Env in an RCBD).
## Each environment is also analysed on its own, and the error variances of the environments are compared with
## Bartlett's test (Gomez & Gomez, 1984, chapter 8): the pooled error is valid only when they are homogeneous.
## The layout must be complete; an RCBD must also be balanced (each environment x block x treatment exactly once).

star_combined <- function(data, response, treatment, env, block = NULL, design = c("RCBD", "CRD"),
                          test = c("auto", "LSD", "HSD", "duncan", "SNK", "scheffe", "bonferroni"), alpha = 0.05,
                          env_effect = c("fixed", "random")) {
  design <- match.arg(design)
  env_effect <- match.arg(env_effect)
  random <- env_effect == "random"
  test <- match.arg(test)
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  if (length(treatment) != 1) stop("A combined analysis needs exactly one treatment factor.", call. = FALSE)
  if (length(env) != 1 || !nzchar(env)) stop("A combined analysis needs an environment column (site, season or year).", call. = FALSE)
  if (design == "RCBD" && (is.null(block) || !nzchar(block))) stop("A combined RCBD analysis needs a block (replication) column.", call. = FALSE)
  if (design == "CRD") block <- NULL
  .star_check_columns(data, c(response, treatment, env, block), "Response, treatment, environment and block")
  factors <- c(treatment, env)
  d <- star_prepare_data(data, response, factors, block)
  data_notes <- attr(d, "notes")
  if (nlevels(d[[env]]) < 2) stop("The environment column '", env, "' needs at least two levels.", call. = FALSE)
  if (anyNA(d[[response]])) {
    data_notes <- c(data_notes, sprintf("The %d row(s) with a missing response were left out of the analysis.", sum(is.na(d[[response]]))))
    d <- d[!is.na(d[[response]]), , drop = FALSE]
  }
  if (any(table(d[c(env, treatment)]) == 0)) stop("Every treatment must appear in every environment. ", .star_layout_problem(unique(d[c(env, treatment)]), c(env, treatment)), call. = FALSE)
  if (design == "RCBD" && any(table(d[c(env, block, treatment)]) != 1)) {
    stop("The layout is not complete and balanced: each environment x block x treatment combination must appear exactly once.",
         if (any(table(d[c(env, block, treatment)]) == 0)) " Some are missing (a missing yield also counts); estimate or remove them and try again." else "",
         " ", .star_layout_problem(d, c(env, block, treatment)), call. = FALSE)
  }
  y <- d[[response]]
  if (nrow(d) == nlevels(d[[env]]) * nlevels(d[[treatment]])) {
    stop("There are no error degrees of freedom: each treatment needs more than one plot (replication) to test differences.", call. = FALSE)
  }

  bt <- \(x) paste0("`", x, "`")
  rhs <- c(bt(env), if (design == "RCBD") paste0(bt(env), ":", bt(block)), bt(treatment), paste0(bt(treatment), ":", bt(env)))
  fit <- stats::aov(stats::as.formula(paste(bt(response), "~", paste(rhs, collapse = " + "))), data = d)
  s <- summary(fit)[[1]]
  nm <- gsub("`", "", trimws(rownames(s)), fixed = TRUE)
  get <- \(src) s[match(src, nm), ]
  rep_lab <- if (design == "RCBD") paste(block, "within", env)
  inter_name <- paste(treatment, env, sep = ":")
  src_fit <- c(env, if (design == "RCBD") paste(env, block, sep = ":"), treatment, paste(treatment, env, sep = ":"), "Residuals")
  if (anyNA(match(src_fit, nm))) {
    # aov names an interaction after the order of the factors in the data; try the other order
    src_fit <- c(env, if (design == "RCBD") paste(block, env, sep = ":"), treatment, paste(env, treatment, sep = ":"), "Residuals")
    if (design == "RCBD" && is.na(match(src_fit[2], nm))) src_fit[2] <- paste(env, block, sep = ":")
    if (anyNA(match(src_fit, nm))) stop("Could not fit the combined model.", call. = FALSE)
  }
  tab <- get(src_fit)
  anova <- data.frame(
    Source = c(env, rep_lab, treatment, inter_name, "Error"), DF = tab$Df, SS = tab$`Sum Sq`, MS = tab$`Mean Sq`,
    F = tab$`F value`, P = tab$`Pr(>F)`, row.names = NULL, stringsAsFactors = FALSE
  )
  anova$F[nrow(anova)] <- anova$P[nrow(anova)] <- NA_real_
  err <- anova[nrow(anova), ]
  .star_check_error(err$SS, y)
  # CRD with unequal numbers of plots: type II sums of squares for the environment and the treatment, as in star_aov()
  type2 <- design == "CRD" && length(unique(as.integer(table(d[c(env, treatment)])))) > 1
  if (type2) {
    dev <- \(terms) stats::deviance(stats::lm(stats::as.formula(paste(bt(response), "~", paste(bt(terms), collapse = " + "))), data = d))
    additive <- dev(c(env, treatment))
    i <- match(c(env, treatment), anova$Source)
    anova$SS[i] <- c(dev(treatment) - additive, dev(env) - additive)
    anova$MS[i] <- anova$SS[i] / anova$DF[i]
    anova$F[i] <- anova$MS[i] / err$MS
    anova$P[i] <- stats::pf(anova$F[i], anova$DF[i], err$DF, lower.tail = FALSE)
    data_notes <- c(data_notes, "The treatment combinations have unequal numbers of plots, so the main effects use type II sums of squares: each factor is adjusted for the other, so the order of the factors does not matter, and the sums of squares do not add up to the total.",
                    "The means of each factor are adjusted for the other factor (least-squares means), like the F tests; the plain averages would mix the two effects. The cell means are plain averages.")
  }
  if (design == "RCBD") {
    rep_row <- anova[anova$Source == rep_lab, ]
    anova$F[1] <- anova$MS[1] / rep_row$MS
    anova$P[1] <- stats::pf(anova$F[1], anova$DF[1], rep_row$DF, lower.tail = FALSE)
  } else {
    rep_row <- err
  }
  int_row <- anova[anova$Source == inter_name, ]
  if (random) {
    # random environments: E[MS(T)] contains the T x Env variance, so T is tested against MS(T x Env)
    i_t <- match(treatment, anova$Source)
    anova$F[i_t] <- anova$MS[i_t] / int_row$MS
    anova$P[i_t] <- stats::pf(anova$F[i_t], anova$DF[i_t], int_row$DF, lower.tail = FALSE)
  }
  trt_err <- if (random) int_row else err
  if (random && nlevels(d[[env]]) <= 3) {
    data_notes <- c(data_notes, sprintf("With only %d environments the treatment is tested with %d error degrees of freedom (the %s x %s interaction), so the test has little power; random environments need more sites or years.",
                                        nlevels(d[[env]]), int_row$DF, treatment, env))
  }
  anova <- rbind(anova, data.frame(Source = "Total", DF = sum(anova$DF), SS = sum((y - mean(y))^2), MS = NA_real_,
                                   F = NA_real_, P = NA_real_, stringsAsFactors = FALSE))

  effects <- anova[match(c(treatment, env, inter_name), anova$Source), c("Source", "DF", "F", "P")]
  names(effects)[1] <- "Effect"
  effects$Significant <- !is.na(effects$P) & effects$P < alpha
  den_ss <- c(trt_err$SS, rep_row$SS, err$SS)
  ss <- anova$SS[match(effects$Effect, anova$Source)]
  effects$PartialEta2 <- ss / (ss + den_ss)
  effects$ErrDF <- c(trt_err$DF, rep_row$DF, err$DF)
  rownames(effects) <- NULL

  grand_mean <- mean(y)
  cv <- 100 * sqrt(err$MS) / grand_mean
  interaction_sig <- isTRUE(effects$Significant[3])
  dfe <- setNames(c(trt_err$DF, rep_row$DF), factors)
  mse <- setNames(c(trt_err$MS, rep_row$MS), factors)
  mm <- .star_main_means(y, d, factors, test, dfe, mse, alpha, interaction_sig)
  means <- mm$means
  # with random environments the treatment means over the environments are what is compared, interaction or not
  if (random) means[[treatment]] <- .star_main_means(y, d, treatment, test, dfe, mse, alpha, FALSE)$means[[treatment]]
  tests_used <- mm$tests
  if (type2) {
    add_fit <- stats::lm(stats::as.formula(paste(bt(response), "~", bt(env), "+", bt(treatment))), data = d)
    means <- .star_main_adjusted(add_fit, d, y, factors, tests_used, dfe, mse, alpha, interaction_sig)
    if (random) means[[treatment]] <- .star_main_adjusted(add_fit, d, y, treatment, tests_used, dfe, mse, alpha, FALSE)[[treatment]]
  }
  cells <- .star_cell_means(y, d, treatment, env)
  # simple effects use the pooled error for both factors, as STAR does
  simple <- if (interaction_sig) .star_simple_effects(y, d, factors, test, setNames(rep(err$DF, 2), factors), setNames(rep(err$MS, 2), factors), alpha)

  by_env <- .star_combined_by_env(d, response, treatment, env, block, design, alpha)
  bartlett <- .star_bartlett(d, response, treatment, env, block, by_env$ErrorMS)

  diagnostics <- tryCatch({
    dd <- d
    if (design == "RCBD") dd$.block_in_env <- interaction(dd[[env]], dd[[block]], drop = TRUE)
    star_diagnostics(dd, response, factors, if (design == "RCBD") ".block_in_env", alpha)
  }, error = \(e) NULL)

  summary_text <- paste(
    if (random) .star_combined_random_summary(anova, effects, means, treatment, env, response, interaction_sig, tests_used, alpha, cv)
    else .star_aov_summary(anova, effects, means, factors, response, interaction_sig, tests_used, alpha, cv),
    .star_bartlett_text(bartlett, alpha)
  )
  apa <- .star_apa(effects, err, response)
  d <- d[, c(response, treatment, env, block)]

  structure(
    list(
      anova = anova, effects = effects, means = means, cells = cells, simple = simple,
      grand_mean = grand_mean, cv = cv, test = test, tests_used = tests_used,
      alpha = alpha, design = paste0("Comb", design), response = response, treatment = treatment, factors = factors,
      env = env, block = block, p_treatment = effects$P[1], significant = effects$Significant[1],
      interaction_significant = interaction_sig, by_env = by_env, bartlett = bartlett,
      error_terms = setNames(c(if (random) inter_name else "Error", if (design == "RCBD") rep_lab else "Error"), factors),
      env_effect = env_effect, ss_type = if (type2) "II" else "I", adjusted = type2,
      summary = summary_text, apa = apa, data_notes = data_notes, diagnostics = diagnostics, data = d
    ),
    class = "star_aov"
  )
}

# summary when the environments are random: the treatment is judged over the environments (against T x Env), and a
# significant interaction says how much its effect varies between them
.star_combined_random_summary <- function(anova, effects, means, treatment, env, response, interaction_sig, tests_used, alpha, cv) {
  stat <- \(nm) .star_stat(anova, nm)
  inter <- paste(treatment, env, sep = ":")
  c1 <- sprintf("%s is treated as random, so %s is tested against the %s x %s interaction.", env, treatment, treatment, env)
  c2 <- if (effects$Significant[1]) {
    sprintf("%s has a significant effect over the environments (%s); the highest mean is %s (%s test).", treatment, stat(treatment), .star_best(means[[treatment]]), tests_used[[treatment]])
  } else {
    sprintf("%s has no significant effect over the environments (%s).", treatment, stat(treatment))
  }
  c3 <- if (interaction_sig) {
    sprintf("The %s x %s interaction is significant (%s): the treatment differences change from one environment to another; see the comparisons within each environment.", treatment, env, stat(inter))
  } else {
    sprintf("The %s x %s interaction is not significant (%s).", treatment, env, stat(inter))
  }
  paste(c1, c2, c3, sprintf("CV = %.1f%%.", cv))
}

# the analysis of each environment on its own: mean, CV, error mean square and the F test of the treatments
.star_combined_by_env <- function(d, response, treatment, env, block, design, alpha) {
  rows <- lapply(levels(d[[env]]), \(lv) {
    sub <- droplevels(d[d[[env]] == lv, , drop = FALSE])
    fit <- stats::aov(.star_aov_formula(response, treatment, block), data = sub)
    s <- summary(fit)[[1]]
    i <- match(treatment, gsub("`", "", trimws(rownames(s)), fixed = TRUE))
    e <- nrow(s)
    m <- mean(sub[[response]])
    # an environment with one plot per treatment has no error of its own: only its mean can be given
    if (stats::df.residual(fit) < 1) {
      return(data.frame(Environment = lv, N = nrow(sub), Mean = m, CV = NA_real_, ErrorMS = NA_real_, ErrorDF = 0, F = NA_real_, P = NA_real_, stringsAsFactors = FALSE))
    }
    data.frame(
      Environment = lv, N = nrow(sub), Mean = m, CV = 100 * sqrt(s$`Mean Sq`[e]) / m,
      ErrorMS = s$`Mean Sq`[e], ErrorDF = s$Df[e], F = s$`F value`[i], P = s$`Pr(>F)`[i],
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out$Significant <- !is.na(out$P) & out$P < alpha
  names(out)[1] <- env
  out
}

# Bartlett's test of homogeneity of the error variances of the environments: stats::bartlett.test() on the model
# fitted to each environment uses each one's error mean square and error df (Gomez & Gomez, 1984, chapter 8)
.star_bartlett <- function(d, response, treatment, env, block, ms) {
  ok <- is.finite(ms) & ms > 0
  none <- list(statistic = NA_real_, df = NA_real_, p = NA_real_, ratio = NA_real_)
  if (sum(ok) < 2) {
    return(none)
  }
  envs <- levels(d[[env]])[ok]
  fits <- lapply(envs, \(lv) stats::lm(.star_aov_formula(response, treatment, block), data = droplevels(d[d[[env]] == lv, , drop = FALSE])))
  bt <- tryCatch(stats::bartlett.test(fits), error = \(e) NULL)
  if (is.null(bt)) {
    return(none)
  }
  list(statistic = unname(bt$statistic), df = unname(bt$parameter), p = bt$p.value, ratio = max(ms[ok]) / min(ms[ok]))
}

.star_bartlett_text <- function(b, alpha) {
  if (is.na(b$p)) {
    return("")
  }
  if (b$p < alpha) {
    sprintf("The error variances of the environments differ (Bartlett chi-square = %.2f, df = %d, p %s; largest / smallest = %.1f), so the pooled error may not be valid: consider analysing each environment separately, or a transformation.",
            b$statistic, b$df, .star_fmt_p(b$p), b$ratio)
  } else {
    sprintf("The error variances of the environments are homogeneous (Bartlett p %s), so they can be pooled.", .star_fmt_p(b$p))
  }
}

