# =====================================================================================
# 03_state_macro_vars.R  --  Micro (firm-state) and Agg (macro) regressor blocks
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Adds the two non-hazard variable blocks of the DG multinomial logit to the spell risk-set
# produced by 02_spells_hazards.R:
#
#   MICRO block (firm's current state, from its own qualitative responses):
#     cost_up / cost_dn      input-cost direction          (<-> DG input costs)
#     dsales_up / dsales_dn  domestic-demand direction     (<-> DG orders)
#     pexp_up / pexp_dn      expected selling-price direction (<-> DG Exprice; BRS note this is
#                                                               collected but unused -- used here)
#   AGG block (common macro state in the quarter, merged by Survey and lagged):
#     cpi_yoy, cpi_qoq_ann, gdp_qoq_ann and their lags     (<-> DG PPI inflation / production)
#     uncertainty            cross-sectional expectation dispersion (Bachmann-style), per quarter
#
# Each directional response is split into an "up" and a "down" dummy (base = "same"/"no change"),
# matching DG's treatment of qualitative regressors. N/A (code 4) -> both dummies 0.
#
# Depends on 01_build_panel.R (QSBO_* constants). Pure base R.
# =====================================================================================

# code == QSBO_UP -> 1 else 0 (N/A and NA both give 0)
.is_up <- function(x) as.integer(!is.na(x) & x == QSBO_UP)
.is_dn <- function(x) as.integer(!is.na(x) & x == QSBO_DOWN)

#' Add the Micro (firm-state) dummy block to a spells data.frame.
#'
#' @param spells output of build_spells() (carries pexp, cost, dsales).
#' @return spells with added 0/1 columns: cost_up, cost_dn, dsales_up, dsales_dn, pexp_up, pexp_dn.
add_micro_vars <- function(spells) {
  spells$cost_up   <- .is_up(spells$cost)
  spells$cost_dn   <- .is_dn(spells$cost)
  spells$dsales_up <- .is_up(spells$dsales)
  spells$dsales_dn <- .is_dn(spells$dsales)
  spells$pexp_up   <- .is_up(spells$pexp)
  spells$pexp_dn   <- .is_dn(spells$pexp)
  spells
}

#' Read a quarterly macro series keyed by Survey wave.
#'
#' @param path CSV with a `Survey` column and one column per macro series.
#' @return data.frame sorted by Survey.
read_macro <- function(path) {
  m <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8")
  names(m)[1] <- sub("^﻿", "", names(m)[1])
  if (!"Survey" %in% names(m)) stop("macro file has no 'Survey' column")
  m$Survey <- as.integer(m$Survey)
  m[order(m$Survey), , drop = FALSE]
}

#' Quarterly cross-sectional expectation dispersion (Bachmann-style uncertainty proxy).
#'
#' For each Survey wave, from the expected selling-price direction across firms present that
#' quarter: f_up, f_dn = shares expecting up / down; dispersion = sqrt(f_up + f_dn - (f_up - f_dn)^2),
#' the standard qualitative-balance-statistic dispersion (0 when all agree, larger when split).
#'
#' @param panel the long panel (read_qsbo_panel output); uses pexp if present, else price.
#' @return data.frame: Survey, uncertainty.
compute_uncertainty <- function(panel) {
  resp <- if ("pexp" %in% names(panel)) panel$pexp else panel$price
  ok <- !is.na(resp) & resp %in% c(QSBO_UP, QSBO_SAME, QSBO_DOWN)
  d <- data.frame(Survey = panel$Survey[ok], resp = resp[ok])
  out <- do.call(rbind, lapply(split(d$resp, d$Survey), function(r) {
    f_up <- mean(r == QSBO_UP); f_dn <- mean(r == QSBO_DOWN)
    data.frame(uncertainty = sqrt(max(0, f_up + f_dn - (f_up - f_dn)^2)))
  }))
  data.frame(Survey = as.integer(rownames(out)), uncertainty = out$uncertainty,
             row.names = NULL)
}

#' Merge the Agg (macro) block onto spells and build lags.
#'
#' Lags are taken along the macro series by wave (lag of k quarters = series at Survey - k), so
#' publication-timing lags are well defined even for firm-quarters that themselves have gaps.
#'
#' @param spells output of add_micro_vars() / build_spells().
#' @param macro  read_macro() output.
#' @param vars   macro columns to use (default: all non-Survey columns).
#' @param lags   integer vector of lag lengths in quarters to add (default 1).
#' @return spells with the macro columns and `<var>_lag<k>` columns merged in by Survey.
add_macro_vars <- function(spells, macro, vars = setdiff(names(macro), "Survey"), lags = 1L) {
  stopifnot(all(vars %in% names(macro)))
  base <- macro[, c("Survey", vars), drop = FALSE]
  out <- merge(spells, base, by = "Survey", all.x = TRUE, sort = FALSE)
  for (k in lags) {
    lagged <- macro[, c("Survey", vars), drop = FALSE]
    lagged$Survey <- lagged$Survey + k                     # value at (Survey - k) attaches to Survey
    names(lagged)[-1] <- paste0(vars, "_lag", k)
    out <- merge(out, lagged, by = "Survey", all.x = TRUE, sort = FALSE)
  }
  out <- out[order(out$sector, out$CompanyID, out$Survey), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' One-call assembly of the estimation-ready design matrix.
#'
#' @param spells output of build_spells().
#' @param panel  the long panel (for the uncertainty proxy); if NULL, uncertainty is skipped.
#' @param macro  read_macro() output; if NULL, the Agg block is skipped.
#' @param tau_max duration cap (passed to make_hazard_dummies).
#' @param macro_lags lag lengths to build for the macro block.
#' @return spells with Micro dummies, hazard dummies (dur_up/dur_dn, outcome_f), and the Agg block.
build_design <- function(spells, panel = NULL, macro = NULL, tau_max = 16L, macro_lags = 1L) {
  d <- add_micro_vars(spells)
  d <- make_hazard_dummies(d, tau_max = tau_max)
  if (!is.null(macro)) {
    if (!is.null(panel)) {
      unc <- compute_uncertainty(panel)
      macro <- merge(macro, unc, by = "Survey", all.x = TRUE, sort = FALSE)
    }
    d <- add_macro_vars(d, macro, lags = macro_lags)
  }
  d
}

# Convenience: the canonical variable sets for the four DG specifications (see 04_estimate_mlogit.R).
dg_var_blocks <- function(macro_vars = c("cpi_yoy", "cpi_qoq_ann", "gdp_qoq_ann"),
                          macro_lags = 1L, use_uncertainty = TRUE) {
  agg <- macro_vars
  if (macro_lags > 0L) agg <- c(agg, paste0(rep(macro_vars, each = length(macro_lags)),
                                            "_lag", macro_lags))
  if (use_uncertainty) agg <- c(agg, "uncertainty")
  list(
    Agg   = agg,
    Haz   = c("dur_up", "dur_dn"),
    Micro = c("cost_up", "cost_dn", "dsales_up", "dsales_dn", "pexp_up", "pexp_dn")
  )
}
