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

# Direction dummies from a qualitative response code. A VALID code (up/same/down) gives 1/0; a
# missing or N/A (code 4) or otherwise invalid code gives NA, so a non-response is NOT silently
# treated as reported "no change" (it is dropped by complete.cases when the Micro block is used).
.valid <- function(x) !is.na(x) & x %in% c(QSBO_UP, QSBO_SAME, QSBO_DOWN)
.is_up <- function(x) ifelse(.valid(x), as.integer(x == QSBO_UP),   NA_integer_)
.is_dn <- function(x) ifelse(.valid(x), as.integer(x == QSBO_DOWN), NA_integer_)

#' Add the Micro (firm-state) dummy block to a spells data.frame.
#'
#' Note on timing: DG lag price expectations by 1 month. At quarterly frequency a 1-month lag falls
#' within the same wave, so the expected-price dummies (pexp_*) are kept CONTEMPORANEOUS -- they are
#' the firm's own current-wave qualitative response. Cost and demand directions are likewise the
#' firm's current-wave responses.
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
  if (any(is.na(m$Survey))) stop("macro file has missing/non-integer Survey values")
  if (anyDuplicated(m$Survey))
    stop(sprintf("macro file has duplicate Survey wave(s): %s",
                 paste(utils::head(unique(m$Survey[duplicated(m$Survey)]), 5L), collapse = ", ")))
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

#' DG-style publication lags for the macro block, expressed in QUARTERS.
#'
#' DG (monthly data) lag aggregate inflation by 2 months and aggregate production by 3 months (and
#' price expectations by 1 month -- a Micro variable, see note in add_micro_vars). At quarterly
#' frequency the most recent published vintage available when a QSBO wave is fielded is the previous
#' quarter, so the nearest analogue is a 1-quarter lag for both inflation and production, with the
#' contemporaneous value (lag 0) also available. Returns a named list suitable for the `lags`/
#' `macro_lags` arguments of add_macro_vars() and dg_var_blocks().
#'
#' @param macro_vars the macro columns the spec will use.
#' @return named list mapping each var to an integer vector of lag lengths (quarters).
dg_macro_lags <- function(macro_vars = c("cpi_yoy", "cpi_qoq_ann", "gdp_qoq_ann", "gdp_yoy")) {
  stats::setNames(lapply(macro_vars, function(v) if (grepl("^gdp", v)) 1L else c(0L, 1L)), macro_vars)
}

#' Merge the Agg (macro) block onto spells and build lags.
#'
#' Lags are taken along the macro series by wave (lag of k quarters = series at Survey - k), so
#' publication-timing lags are well defined even for firm-quarters that themselves have gaps.
#'
#' @param spells output of add_micro_vars() / build_spells().
#' @param macro  read_macro() output.
#' @param vars   macro columns to use (default: all non-Survey columns).
#' @param lags   lag lengths in quarters. Either an integer vector applied to EVERY var (back-
#'   compatible; default 1), or a NAMED LIST mapping var -> integer vector of lags for
#'   variable-specific publication lags (see dg_macro_lags()). Lag 0 is a no-op (the contemporaneous
#'   value is already merged).
#' @return spells with the macro columns and `<var>_lag<k>` columns merged in by Survey.
add_macro_vars <- function(spells, macro, vars = setdiff(names(macro), "Survey"), lags = 1L) {
  stopifnot(all(vars %in% names(macro)))
  if (anyDuplicated(macro$Survey))               # a duplicate macro wave would multiply spell rows
    stop("add_macro_vars: macro has duplicate Survey keys; de-duplicate before merging.")
  n_in <- nrow(spells)
  lag_spec <- if (is.list(lags)) lags else stats::setNames(rep(list(lags), length(vars)), vars)
  base <- macro[, c("Survey", vars), drop = FALSE]
  out <- merge(spells, base, by = "Survey", all.x = TRUE, sort = FALSE)
  for (v in intersect(names(lag_spec), vars)) {
    for (k in lag_spec[[v]]) {
      if (is.na(k) || k == 0L) next                        # contemporaneous already merged
      lagged <- macro[, c("Survey", v), drop = FALSE]
      lagged$Survey <- lagged$Survey + k                   # value at (Survey - k) attaches to Survey
      names(lagged)[2] <- paste0(v, "_lag", k)
      out <- merge(out, lagged, by = "Survey", all.x = TRUE, sort = FALSE)
    }
  }
  out <- out[order(out$sector, out$CompanyID, out$Survey), , drop = FALSE]
  rownames(out) <- NULL
  if (nrow(out) != n_in)                          # merges must never add or drop firm-quarter rows
    stop(sprintf("add_macro_vars: row count changed %d -> %d (check macro key uniqueness).",
                 n_in, nrow(out)))
  out
}

#' Cumulative inflation since the firm's last price change (DG robustness, Appendix Table 5).
#'
#' DG (and Berardi et al. 2015; Fougere et al. 2007) use inflation accumulated since the last
#' firm-specific price change as a single variable that fuses duration and inflation. Our DG
#' replication instead separates the two (hazard block vs Agg block), but this provides the DG
#' robustness variable and is directly relevant to Extension 1. For each risk-set row it sums the
#' per-quarter inflation over the waves strictly after the current spell started up to the current
#' wave, using `spell_start` (the wave of the last change) and `Survey`.
#'
#' @param design design matrix from build_design() (must carry `spell_start` and `Survey`).
#' @param macro  read_macro() output with the inflation column.
#' @param infl_var inflation column to accumulate (default "cpi_qoq_ann").
#' @param annualised if TRUE, `infl_var` is an annualised rate and is divided by 4 to a per-quarter
#'   rate before cumulating.
#' @return design with an added numeric column `infl_cum`.
add_cumulative_inflation <- function(design, macro, infl_var = "cpi_qoq_ann", annualised = TRUE) {
  stopifnot(infl_var %in% names(macro), all(c("spell_start", "Survey") %in% names(design)))
  m <- macro[order(macro$Survey), , drop = FALSE]
  per_q <- m[[infl_var]] / (if (annualised) 4 else 1)
  idx <- cumsum(per_q)                                     # cumulative inflation index up to each wave
  names(idx) <- as.character(m$Survey)
  look <- function(w) as.numeric(idx[as.character(w)])
  design$infl_cum <- look(design$Survey) - look(design$spell_start)
  design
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
# The Agg block mirrors DG's four aggregate series: inflation MoM-analogue (cpi_qoq_ann) and YoY
# (cpi_yoy), and production MoM-analogue (gdp_qoq_ann) and YoY (gdp_yoy), plus lags and the
# uncertainty proxy. `macro_lags` is either an integer vector (same lags for every var) or a named
# list per var (see dg_macro_lags()); the lag column names it generates must match add_macro_vars().
dg_var_blocks <- function(macro_vars = c("cpi_yoy", "cpi_qoq_ann", "gdp_qoq_ann", "gdp_yoy"),
                          macro_lags = 1L, use_uncertainty = TRUE) {
  agg <- macro_vars
  lag_spec <- if (is.list(macro_lags)) macro_lags
              else stats::setNames(rep(list(macro_lags), length(macro_vars)), macro_vars)
  for (v in macro_vars) {
    ks <- lag_spec[[v]]
    ks <- ks[!is.na(ks) & ks > 0L]
    if (length(ks)) agg <- c(agg, paste0(v, "_lag", ks))
  }
  if (use_uncertainty) agg <- c(agg, "uncertainty")
  list(
    Agg   = agg,
    Haz   = "haz_dur",   # single identified direction-by-duration factor (see make_hazard_dummies)
    Micro = c("cost_up", "cost_dn", "dsales_up", "dsales_dn", "pexp_up", "pexp_dn")
  )
}
