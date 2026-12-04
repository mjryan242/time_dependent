# =====================================================================================
# 06_ext1_inflation.R  --  Extension 1: does state-dependence rise with inflation?
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Reframed in DG terms: as inflation rises, does the time-dependence (Haz) block LOSE predictive
# share while the state blocks (Agg + Micro) GAIN, and does the increase-hazard shape FLATTEN
# (the menu-cost signature: price changes triggered by the state, not by elapsed time)?
#
# Three complementary tools, all resting on the decomposition engine in 05:
#   (A) decompose WITHIN inflation regimes          -> does the Haz share fall as inflation rises?
#   (B) a single MNL interacting inflation with the  -> are the interaction terms significant?
#       Haz and Micro blocks (cluster-bootstrap SEs)
#   (C) hazard-shape flattening across regimes       -> do the duration spikes attenuate?
#
# CAVEAT built into the plan: inflation is a within-quarter aggregate, so "high inflation" picks
# out particular historical periods -> collinear with era (Extension 2). Read jointly; the joint
# model lives in 07_ext2_time.R (ext_joint_interaction).
#
# Depends on 01-05 and nnet.
# =====================================================================================

#' Add an inflation-regime factor to the design.
#'
#' @param design design matrix from build_design().
#' @param infl_var the inflation column (default "cpi_yoy").
#' @param breaks   either numeric interior cut points (default c(3, 7): low = <3, mid = [3,7),
#'                 high = >=7 percent) or the string "tertiles"/"quantiles" to cut at empirical terciles.
#' @param labels   regime labels (must be length(breaks)+1 when breaks is numeric).
#' @return design with an ordered factor column `infl_regime`.
add_inflation_regime <- function(design, infl_var = "cpi_yoy",
                                 breaks = c(3, 7), labels = c("low", "mid", "high")) {
  x <- design[[infl_var]]
  if (is.character(breaks) && breaks[1] %in% c("tertiles", "quantiles")) {
    # terciles on DISTINCT waves (not spell-rows), so the partition is not weighted by how many
    # risk-set rows each quarter contributes.
    xq <- if ("Survey" %in% names(design)) x[!duplicated(design$Survey)] else x
    qs <- unname(stats::quantile(xq, probs = c(1/3, 2/3), na.rm = TRUE))
    cuts <- c(-Inf, qs, Inf); labels <- c("low", "mid", "high")
  } else {
    cuts <- c(-Inf, breaks, Inf)
  }
  if (anyDuplicated(cuts))
    stop("add_inflation_regime: cut points are not distinct (too few distinct inflation values ",
         "for the requested regimes).")
  # right = FALSE: an observation exactly on a break joins the HIGHER regime, so with breaks c(3, 7)
  # the value 3 is "mid" and 7 is "high", matching the documented <3 / [3,7) / >=7 partition.
  design$infl_regime <- cut(x, breaks = cuts, labels = labels, right = FALSE, ordered_result = TRUE)
  design
}

#' (A) Time-vs-state decomposition within inflation regimes.
#' @return the decompose_by_group() table, one row per populated regime (ordered low -> high).
ext1_regime_decomposition <- function(design, blocks, infl_var = "cpi_yoy",
                                      breaks = c(3, 7), metric = "adj_count_r2", min_n = 200L) {
  d <- add_inflation_regime(design, infl_var = infl_var, breaks = breaks)
  tab <- decompose_by_group(d, blocks, group = "infl_regime", metric = metric, min_n = min_n)
  ord <- c("low", "mid", "high")
  tab[order(match(tab$group, ord)), , drop = FALSE]
}

#' Build an interaction formula: all blocks + moderator main effect + moderator x (Haz, Micro) terms.
#'
#' @param blocks variable blocks.
#' @param moderator column name interacted with the hazard/state blocks (continuous or factor).
#' @param which   which blocks to interact with the moderator (default Haz and Micro).
#' @return a formula.
interaction_formula <- function(blocks, moderator, which = c("Haz", "Micro"),
                                response = "outcome_f") {
  main <- unlist(blocks[c("Agg", "Haz", "Micro")], use.names = FALSE)
  mod_terms <- unlist(blocks[which], use.names = FALSE)
  inter <- paste(moderator, mod_terms, sep = ":")
  terms <- unique(c(main, moderator, inter))
  stats::reformulate(terms, response = response)
}

#' (B) Single MNL with inflation interacted with the Haz and Micro blocks.
#'
#' Significant negative moderator x Haz terms (hazard matters less at high inflation) and positive
#' moderator x Micro terms (state matters more) are the Extension-1 result. Pair with
#' cluster_bootstrap_se() for inference.
#' @return a multinom fit from fit_mlogit().
ext1_interaction_model <- function(design, blocks, moderator = "cpi_yoy",
                                   which = c("Haz", "Micro")) {
  fit_mlogit(design, interaction_formula(blocks, moderator, which = which))
}

#' Spikiness of a hazard profile: amplitude of the duration curve per spell direction.
#'
#' Flatter curves (smaller amplitude) at high inflation = weaker time-dependence.
#' @param profile output of hazard_profile().
#' @return data.frame: spell_dir, mean_haz, sd_haz, range_haz.
hazard_spikiness <- function(profile) {
  do.call(rbind, lapply(split(profile, profile$spell_dir), function(g) {
    data.frame(spell_dir = g$spell_dir[1],
               mean_haz = mean(g$haz), sd_haz = stats::sd(g$haz),
               range_haz = diff(range(g$haz)), stringsAsFactors = FALSE)
  }))
}

#' (C) Hazard-shape flattening across inflation regimes.
#'
#' Fits the full model within each regime, reads off the hazard profile, and returns its spikiness.
#' A falling sd_haz / range_haz from low to high inflation is the menu-cost signature.
#' @return data.frame: regime, spell_dir, mean_haz, sd_haz, range_haz, n.
ext1_hazard_by_regime <- function(design, blocks, infl_var = "cpi_yoy",
                                  breaks = c(3, 7), min_n = 200L) {
  d <- add_inflation_regime(design, infl_var = infl_var, breaks = breaks)
  g <- d$infl_regime
  levs <- levels(droplevels(g[!is.na(g)]))
  out <- lapply(levs, function(l) {
    sub <- d[!is.na(g) & g == l, , drop = FALSE]
    if (nrow(sub) < min_n) return(NULL)
    fit <- fit_mlogit(sub, dg_formula(blocks, c("Agg", "Haz", "Micro")))
    sp <- hazard_spikiness(hazard_profile(fit))
    sp$regime <- l; sp$n <- nrow(sub); sp
  })
  res <- do.call(rbind, out)
  res[order(match(res$regime, c("low", "mid", "high")), res$spell_dir),
      c("regime", "spell_dir", "mean_haz", "sd_haz", "range_haz", "n"), drop = FALSE]
}
