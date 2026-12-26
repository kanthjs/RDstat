## New API (not part of the original STAR): structured results for a split-plot experiment. The main-plot factor is
## applied to whole plots, the sub-plot factor to parts of each whole plot (A = main plot, B = sub plot).
##   design = "SplitRCBD": whole plots in complete blocks.   model: Rep + A*B + Error(Rep:A); Error(a) tests Rep and A.
##   design = "SplitCRD" : whole plots assigned to A completely at random; `block` then numbers the replicate whole
##                         plots of each A level.            model: A*B + Error(Rep:A); Error(a) = Rep within A tests A.
##   Error(b) tests B and A:B in both.
## Mean separation follows STAR: with a significant interaction, B is compared within each level of A (Error(b)) and
## A within each level of B (pooled error of (a) and (b), Satterthwaite df); otherwise the significant main effects
## are compared (A with Error(a), B with Error(b)). The design must be complete and balanced (one observation per
## block (replication) x main x sub combination).

# In CRD the plots may be numbered through the whole trial (pots 1 to 15) instead of from 1 within each level of the
# treatment. When every number belongs to one level only, the plots are identified just as well: number them within it.
.star_plots_within <- function(d, block, main) {
  b <- as.character(d[[block]]); m <- as.character(d[[main]])
  u <- unique(data.frame(b = b, m = m, stringsAsFactors = FALSE)); u <- u[!is.na(u$b) & !is.na(u$m), ]
  if (length(unique(u$m)) < 2 || anyDuplicated(u$b)) return(d)
  u$k <- stats::ave(seq_len(nrow(u)), u$m, FUN = seq_along)
  d[[block]] <- factor(u$k[match(b, u$b)])
  attr(d, "renumbered") <- sprintf("The numbers in '%s' run through the whole trial, so they were counted from 1 within each %s; the results are the same.", block, main)
  d
}

star_splitplot <- function(data, response, main, sub, block,
                           test = c("auto", "LSD", "HSD", "duncan", "SNK", "scheffe", "bonferroni"), alpha = 0.05,
                           design = c("SplitRCBD", "SplitCRD"), within_p = NULL) {
  # within_p (internal, used by star_repeated()): p values that replace those of the sub-plot factor and the
  # interaction when deciding significance (sphericity-corrected p values of a repeated-measures analysis)
  test <- match.arg(test)
  design <- match.arg(design)
  crd <- design == "SplitCRD"
  if (!is.data.frame(data)) stop("'data' must be a data frame.")
  if (length(main) != 1 || length(sub) != 1) stop("A split-plot analysis needs exactly one main-plot factor and one sub-plot factor.")
  if (is.null(block) || !nzchar(block)) {
    stop(if (crd) "A split plot in CRD needs a replication column (the number of each main plot within its level of the main-plot factor)."
         else "A split-plot analysis needs a block (replication) column.", call. = FALSE)
  }
  cols <- c(response, main, sub, block)
  .star_check_columns(data, cols, paste("Response, main-plot factor, sub-plot factor and", if (crd) "replication" else "block"))
  factors <- c(main, sub)
  d <- star_prepare_data(data, response, factors, block)
  data_notes <- attr(d, "notes")
  if (crd) {
    d <- .star_plots_within(d, block, main)
    data_notes <- c(data_notes, attr(d, "renumbered"))
  }
  if (any(is.na(d[[response]]))) {
    stop("The response has ", sum(is.na(d[[response]])), " missing value(s) (", .star_missing_where(data[[response]]), "); the split-plot analysis needs a complete, balanced layout. Remove or fill them in and try again.", call. = FALSE)
  }
  cnt <- table(d[[block]], d[[main]], d[[sub]])
  if (any(cnt != 1)) {
    stop("The layout is not complete and balanced: each ", if (crd) "replication" else "block", " x ", main, " x ", sub, " combination must appear exactly once. ",
         .star_layout_problem(d, c(block, main, sub)), call. = FALSE)
  }

  # whole-plot unit = block (replication) x main-plot level
  d$.wp <- interaction(d[[block]], d[[main]], drop = TRUE)
  fm <- stats::as.formula(if (crd) sprintf("`%s` ~ `%s` * `%s` + Error(.wp)", response, main, sub)
                          else sprintf("`%s` ~ `%s` + `%s` * `%s` + Error(.wp)", response, block, main, sub))
  fit <- stats::aov(fm, data = d)
  st <- summary(fit)
  sa <- st[[1]][[1]]
  sb <- st[[2]][[1]]
  if (nrow(sa) != (if (crd) 2 else 3) || nrow(sb) != 3) stop("Could not fit this split-plot model.", call. = FALSE)
  inter_name <- paste(main, sub, sep = ":")
  rows <- function(s, nm) {
    data.frame(
      Source = nm, DF = s[["Df"]], SS = s[["Sum Sq"]], MS = s[["Mean Sq"]],
      F = s[["F value"]], P = s[["Pr(>F)"]], stringsAsFactors = FALSE
    )
  }
  a_tab <- rows(sa, c(if (!crd) block, main, "Error(a)"))
  b_tab <- rows(sb, c(sub, inter_name, "Error(b)"))
  anova <- rbind(a_tab, b_tab)
  anova <- rbind(anova, data.frame(
    Source = "Total", DF = sum(anova$DF), SS = sum(anova$SS), MS = NA_real_,
    F = NA_real_, P = NA_real_, stringsAsFactors = FALSE
  ))
  rownames(anova) <- NULL
  err_a <- a_tab[nrow(a_tab), ]
  err_b <- b_tab[3, ]
  .star_check_error(min(err_a$SS, err_b$SS), d[[response]])

  effects <- anova[match(c(main, sub, inter_name), anova$Source), c("Source", "DF", "F", "P")]
  names(effects)[1] <- "Effect"
  if (!is.null(within_p)) effects$P[match(names(within_p), effects$Effect)] <- unname(within_p)
  effects$Significant <- !is.na(effects$P) & effects$P < alpha
  den <- list(err_a, err_b, err_b)
  effects$ErrDF <- vapply(den, \(e) as.numeric(e$DF), 0)
  ss <- anova$SS[match(effects$Effect, anova$Source)]
  effects$PartialEta2 <- ss / (ss + vapply(den, \(e) e$SS, 0))
  rownames(effects) <- NULL

  y <- d[[response]]
  grand_mean <- mean(y)
  cv_a <- 100 * sqrt(err_a$MS) / grand_mean
  cv_b <- 100 * sqrt(err_b$MS) / grand_mean
  nb <- nlevels(d[[sub]])
  pooled_ms <- (err_a$MS + (nb - 1) * err_b$MS) / nb
  pooled_df <- floor((err_a$MS + (nb - 1) * err_b$MS)^2 / (err_a$MS^2 / err_a$DF + ((nb - 1) * err_b$MS)^2 / err_b$DF))

  interaction_sig <- isTRUE(effects$Significant[3])
  means_err <- setNames(list(err_a, err_b), factors)
  mm <- .star_main_means(
    y, d, factors, test, lapply(means_err, `[[`, "DF"), lapply(means_err, `[[`, "MS"),
    alpha, interaction_sig,
    model_se = TRUE
  )
  means <- mm$means
  tests_used <- mm$tests
  cells <- .star_cell_means(y, d, main, sub)

  # sub within main uses Error(b); main within sub uses the pooled error
  simple <- if (interaction_sig) {
    .star_simple_effects(
      y, d, factors, test,
      setNames(list(pooled_df, err_b$DF), factors), setNames(list(pooled_ms, err_b$MS), factors),
      alpha,
      model_se = TRUE
    )
  }

  d <- d[, c(response, main, sub, block)]
  diagnostics <- tryCatch(star_splitplot_diagnostics(d, response, main, sub, block, design, alpha), error = \(e) NULL)

  summary_text <- .star_split_summary(anova, effects, means, factors, response, interaction_sig, tests_used, alpha, cv_a, cv_b)
  apa <- .star_apa(effects, err_b, response)

  structure(
    list(
      anova = anova, effects = effects, means = means, cells = cells, simple = simple,
      grand_mean = grand_mean, cv = cv_b, cv_a = cv_a, cv_b = cv_b, test = test, tests_used = tests_used,
      alpha = alpha, design = design, response = response, treatment = main, factors = factors,
      main = main, sub = sub, block = block, p_treatment = effects$P[1], significant = effects$Significant[1],
      interaction_significant = interaction_sig, summary = summary_text, apa = apa,
      data_notes = data_notes, diagnostics = diagnostics, data = d
    ),
    class = "star_aov"
  )
}

.star_split_summary <- function(anova, effects, means, factors, response, interaction_sig, tests_used, alpha, cv_a, cv_b) {
  stat <- \(nm) .star_stat(anova, nm)
  best <- \(f) .star_best(means[[f]])
  cv_txt <- sprintf("CV(a) = %.1f%% (main plots), CV(b) = %.1f%% (sub plots).", cv_a, cv_b)
  inter <- paste(factors, collapse = ":")
  parts <- if (interaction_sig) {
    sprintf(
      "The %s x %s interaction is significant (%s), so the effect of each factor depends on the level of the other; compare means within levels (simple effects) rather than overall means.",
      factors[1], factors[2], stat(inter)
    )
  } else {
    c(
      sprintf("The %s x %s interaction is not significant (%s).", factors[1], factors[2], stat(inter)),
      vapply(factors, function(f) {
        if (effects$Significant[effects$Effect == f]) {
          sprintf(
            "%s (%s plot) has a significant main effect (%s); the highest mean is %s (%s test).", f,
            if (f == factors[1]) "main" else "sub", stat(f), best(f), tests_used[[f]]
          )
        } else {
          sprintf("%s (%s plot) has no significant main effect (%s).", f, if (f == factors[1]) "main" else "sub", stat(f))
        }
      }, "")
    )
  }
  paste(c(parts, cv_txt), collapse = " ")
}
