# =====================================================================================
# 07_ext2_time.R  --  Extension 2: has state-dependence risen through time?
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Reframed in DG terms: over the decades, has the state share (Agg + Micro) risen and the
# time-dependence (Haz) share fallen -- and have the hazard functions flattened? This is the
# comparative-advantage result, given the QSBO's ~60-year span and the BRS structural break.
#
# Tools (all on the 05 decomposition engine), mirroring Extension 1 but over calendar time:
#   (A) decompose WITHIN eras (decade bands, or the BRS pre/post-2011Q4 "Recent" split)
#   (B) a single MNL interacting a time trend / era with the Haz and Micro blocks
#   (C) THE JOINT MODEL: inflation AND era both interacted with Haz/Micro in one specification, so
#       the two extensions are separated rather than confounded. Identification comes from NZ's
#       2021-23 high-inflation episode -- high inflation in a RECENT era -- which breaks the
#       inflation/era collinearity the single-extension designs cannot.
#
# Depends on 01-06 and nnet.
# =====================================================================================

# --- calendar mapping (for real data; synthetic tests use wave bands directly) -----------------
#' Map a Survey wave to a calendar year (approx), anchored at a known wave.
#' Default anchor: wave 261 = 2026 Q2 (from the QSBO extract).
wave_to_year <- function(wave, anchor_wave = 261L, anchor_year = 2026L, anchor_q = 2L) {
  q_index <- (anchor_year * 4 + (anchor_q - 1)) + (wave - anchor_wave)   # quarters since year 0
  q_index %/% 4L
}

#' Add a calendar `year` column to the design (uses wave_to_year).
add_calendar <- function(design, var = "Survey", ...) {
  design$year <- wave_to_year(design[[var]], ...)
  design
}

#' Add an era factor by cutting Survey waves at interior break points.
#' @param breaks interior wave cut points; @param labels length(breaks)+1 era names.
add_era <- function(design, breaks, labels = NULL, var = "Survey") {
  cuts <- c(-Inf, breaks, Inf)
  if (is.null(labels)) labels <- paste0("era", seq_len(length(breaks) + 1L))
  design$era <- cut(design[[var]], breaks = cuts, labels = labels, ordered_result = TRUE)
  design
}

#' Add the BRS-style pre/post "Recent" dummy at a break wave (e.g. 2011Q4).
#' @return design with ordered factor `recent` (levels "pre","post").
add_recent <- function(design, break_wave, var = "Survey") {
  design$recent <- factor(ifelse(design[[var]] >= break_wave, "post", "pre"),
                          levels = c("pre", "post"), ordered = TRUE)
  design
}

#' A centred linear time trend (in quarters), for interaction models.
add_trend <- function(design, var = "Survey") {
  design$trend <- as.numeric(design[[var]]) - mean(as.numeric(design[[var]]), na.rm = TRUE)
  design
}

#' (A) Time-vs-state decomposition within eras (or any time grouping already on the design).
#' @param group grouping column: "era" (after add_era) or "recent" (after add_recent).
ext2_era_decomposition <- function(design, blocks, group = "era",
                                   metric = "change_count_r2", min_n = 200L) {
  decompose_by_group(design, blocks, group = group, metric = metric, min_n = min_n)
}

#' (B) Single MNL interacting a time moderator (trend / era / recent) with the Haz and Micro blocks.
#' Uses interaction_formula() from 06. Pair with cluster_bootstrap_se() for inference.
ext2_interaction_model <- function(design, blocks, moderator = "trend",
                                   which = c("Haz", "Micro")) {
  fit_mlogit(design, interaction_formula(blocks, moderator, which = which))
}

#' (C) JOINT model: inflation AND a time moderator both interacted with the Haz/Micro blocks.
#'
#' terms = all blocks + infl_var + time_var + infl_var x (Haz,Micro) + time_var x (Haz,Micro).
#' Lets Extension 1 (inflation) and Extension 2 (time) load separately; identified by the recent
#' high-inflation episode. Pair with cluster_bootstrap_se().
#' @param infl_var continuous inflation column (default "cpi_yoy").
#' @param time_var time moderator already on the design ("trend", "recent", or "era").
#' @return a multinom fit from fit_mlogit().
ext_joint_interaction <- function(design, blocks, infl_var = "cpi_yoy", time_var = "trend",
                                  which = c("Haz", "Micro")) {
  main <- unlist(blocks[c("Agg", "Haz", "Micro")], use.names = FALSE)
  mod_terms <- unlist(blocks[which], use.names = FALSE)
  inter_infl <- paste(infl_var, mod_terms, sep = ":")
  inter_time <- paste(time_var, mod_terms, sep = ":")
  terms <- unique(c(main, infl_var, time_var, inter_infl, inter_time))
  fit_mlogit(design, stats::reformulate(terms, response = "outcome_f"))
}
