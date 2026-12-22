examples <- list(
  CRD = c("One factor: insecticides (7 x 4 reps)" = "crd1", "Two factors: tooth growth (supp x dose)" = "crd2"),
  RCBD = c("One factor: rice yield vs nitrogen" = "rcbd1", "Two factors: nitrogen x variety" = "rcbd2",
           "Several traits: YLD, PHT and PAN of four treatments" = "rcbd_traits"),
  SplitCRD = c("Rice: irrigation (main plot) x variety (sub plot), simulated" = "splitcrd1"),
  SplitRCBD = c("Rice: nitrogen (main plot) x variety (sub plot)" = "split1"),
  CombRCBD = c("Rice: nitrogen rates in the dry and wet seasons (Gomez & Gomez)" = "comb_rcbd1"),
  CombCRD = c("Pot trial: tillers of four varieties at three sites, simulated" = "comb_crd1"),
  RepRCBD = c("Plant height of four fertilizers at 30, 60, 90 and 120 days, simulated" = "rep_rcbd1"),
  RepCRD = c("Pot trial: plant height of four fertilizers at 30-120 days, simulated" = "rep_crd1"))
example_setup <- list(
  crd1 = list(file = "example_crd.csv", resp = "GrainYield", trt = "Insecticide", blk = NULL),
  crd2 = list(file = "example_crd2.csv", resp = "len", trt = c("supp", "dose"), blk = NULL),
  rcbd1 = list(file = "example_rcbd.csv", resp = "Yield", trt = "Nitrogen", blk = "Rep"),
  rcbd2 = list(file = "example_rcbd2.csv", resp = "Yield", trt = c("Nitrogen", "Variety"), blk = "Rep"),
  rcbd_traits = list(file = "example_rcbd_traits.csv", resp = "YLD", trt = "TRT", blk = "REP"),
  splitcrd1 = list(file = "example_splitcrd.csv", resp = "Yield", trt = c("Irrigation", "Variety"), blk = "Rep"),
  split1 = list(file = "example_split.csv", resp = "Yield", trt = c("Nitrogen", "Variety"), blk = "Rep"),
  comb_rcbd1 = list(file = "example_comb_rcbd.csv", resp = "GrainYield", trt = "NitrogenRate", env = "Season", blk = "Rep"),
  comb_crd1 = list(file = "example_comb_crd.csv", resp = "Tillers", trt = "Variety", env = "Site", blk = NULL),
  rep_rcbd1 = list(file = "example_rep_rcbd.csv", resp = "Height", trt = c("Fertilizer", "Day"), blk = "Block"),
  rep_crd1 = list(file = "example_rep_crd.csv", resp = "Height", trt = c("Fertilizer", "Day"), blk = "Pot"))
# repeated measures over time are analysed as a split plot in time (treatment = main plot, time = sub plot), so they
# share the split-plot screens; is_rep() picks out the places where the wording or the tests differ
is_rep <- function(design) design %in% c("RepCRD", "RepRCBD")
is_split <- function(design) design %in% c("SplitCRD", "SplitRCBD", "RepCRD", "RepRCBD")
is_comb <- function(design) design %in% c("CombCRD", "CombRCBD")
needs_block <- function(design) !design %in% c("CRD", "CombCRD")
# one analysis of variance of one response with the settings `s` (see aov_settings in server_aov.R): the function that
# the design needs, on the transformed response when a transformation is chosen. A star_error when it cannot be run.
fit_design <- function(d, resp, s) tryCatch({
  td <- transform_response(d, resp, s$transform)
  r <- if (is_rep(s$design)) star_repeated(td$data, td$resp, s$trt_main, s$trt_sub, s$blk, test = s$test, alpha = s$alpha, design = s$design)
       else if (is_split(s$design)) star_splitplot(td$data, td$resp, s$trt_main, s$trt_sub, s$blk, test = s$test, alpha = s$alpha, design = s$design)
       else if (is_comb(s$design)) star_combined(td$data, td$resp, s$trt, s$env, s$blk, design = sub("^Comb", "", s$design),
                                                 test = s$test, alpha = s$alpha, env_effect = s$env_effect)
       else star_aov(td$data, td$resp, s$trt, s$blk, design = s$design, test = s$test, alpha = s$alpha)
  if (s$transform != "none") { r$transform <- s$transform; r$original_response <- resp }
  r
}, error = function(e) structure(list(message = conditionMessage(e)), class = "star_error"))
# letters are given only after a significant F test of the factor, and not when the factors interact; the treatment over
# random environments is tested against the interaction, so its letters stay
letters_shown <- function(r, f) isTRUE(r$effects$Significant[r$effects$Effect == f]) &&
  (!isTRUE(r$interaction_significant) || (identical(r$env_effect, "random") && identical(f, r$treatment)))
