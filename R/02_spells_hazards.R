# =====================================================================================
# 02_spells_hazards.R  --  price-spell clocks and Dixon-Grimme hazard dummies
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Turns the run-split panel (01_build_panel.R) into the DG risk-set: one row per firm-quarter
# that sits INSIDE an observed spell, carrying the elapsed duration since the last price change
# and the direction that change had. This is the flow-sample / uncensored-spell construction
# of PROJECT_PLAN section 6.9.
#
# Key rules (all unit-tested in tests/testthat/test-02-spells-hazards.R):
#   * Two clocks, one spell direction. A spell is "up" if the last observed change was a rise,
#     "down" if it was a cut. tau = quarters since that change (>= 1).
#   * Flow sample. A firm-quarter is usable only once a change has been observed EARLIER in the
#     same run. Each run's opening partial spell is dropped. We never reset tau to 1 at the start
#     of a run/id -- that would be the initial-conditions error that biases toward short durations.
#   * N/A price (code 4) inside a present run is treated as "same" (DG's isolated-missing rule),
#     controlled by na_as_same.
#   * Censoring. A spell is uncensored (spell_ended = TRUE) if it ends with an observed change
#     within its run; right-censored (FALSE) if the run ends first. All rows are kept for the
#     multinomial logit; the uncensored subset is for the DG hazard pictures.
#   * Duration capping. tau_capped = min(tau, tau_max); the top category pools longer spells.
#
# The four DG hazard families come from crossing spell direction with the outcome equation of a
# multinomial logit (base outcome = "same"):
#        dur_up dummies in the UP   equation = H1 (up after up)
#        dur_dn dummies in the UP   equation = H2 (up after down)
#        dur_dn dummies in the DOWN equation = H3 (down after down)
#        dur_up dummies in the DOWN equation = H4 (down after up)
# make_hazard_dummies() builds dur_up / dur_dn ready to drop into the model formula.
#
# Depends on 01_build_panel.R (QSBO_* constants). Pure base R.
# =====================================================================================

.dir_label <- function(code) {
  c("up", "same", "down", "na")[match(code, c(QSBO_UP, QSBO_SAME, QSBO_DOWN, QSBO_NA))]
}

# Forward walk over ONE run. `wave` and `price` are ordered ascending (consecutive within a run).
# Returns integer/char vectors describing the usable risk-set rows, with `row` indexing back into
# the run's input order; or NULL if the run yields no usable rows.
.process_run <- function(wave, price, tau_max, na_as_same) {
  n <- length(wave)
  eff <- price
  eff[is.na(eff)] <- QSBO_NA                         # a literal NA is treated as the N/A code
  is_na <- eff == QSBO_NA
  if (na_as_same && n > 0L) {
    # DG's isolated-missing rule: a SINGLE N/A bounded by present responses on both sides is
    # absorbed as "no change". A consecutive block of N/As, or an N/A at a run edge, is NOT
    # absorbed -- it breaks the clock below, so no duration is counted across an unresolved gap.
    prev_missing <- c(TRUE,  is_na[-n])               # out-of-run neighbours count as missing
    next_missing <- c(is_na[-1], TRUE)
    eff[is_na & !prev_missing & !next_missing] <- QSBO_SAME
  }

  row <- integer(n); spell <- character(n); tau <- integer(n)
  outc <- integer(n); sstart <- integer(n)
  k <- 0L
  last_dir <- NA_character_; last_wave <- NA_integer_; spell_start <- NA_integer_

  for (i in seq_len(n)) {
    w <- wave[i]; o <- eff[i]
    if (o == QSBO_NA) {                 # unresolved missing: break the clock, never bridge it
      last_dir <- NA_character_; last_wave <- NA_integer_; spell_start <- NA_integer_
      next
    }
    if (!is.na(last_dir)) {
      k <- k + 1L
      row[k] <- i; spell[k] <- last_dir; tau[k] <- w - last_wave
      outc[k] <- o; sstart[k] <- spell_start
    }
    if (o == QSBO_UP || o == QSBO_DOWN) {           # update clock AFTER recording
      last_dir    <- if (o == QSBO_UP) "up" else "down"
      last_wave   <- w
      spell_start <- w
    }
  }
  if (k == 0L) return(NULL)
  idx <- seq_len(k)
  # spell is uncensored iff some row with that spell_start ends in an observed change.
  ended_starts <- unique(sstart[idx][outc[idx] %in% c(QSBO_UP, QSBO_DOWN)])
  list(row = row[idx], spell_dir = spell[idx], tau = tau[idx],
       outcome = outc[idx], spell_start = sstart[idx],
       spell_ended = sstart[idx] %in% ended_starts)
}

#' Build the DG risk-set (price spells + durations) from a run-split panel.
#'
#' @param panel      output of assign_runs() (must contain a `firm_run` column).
#' @param tau_max    duration cap in quarters (default 16 ~ 4 years); longer spells pool at the top.
#' @param na_as_same treat N/A price (code 4) as no change (default TRUE, the DG rule).
#' @return data.frame, one row per usable firm-quarter, with: sector, CompanyID, firm_run, Survey,
#'         spell_dir ("up"/"down"), spell_start (wave), tau, tau_capped, outcome ("up"/"same"/"down"),
#'         spell_id, spell_ended (logical), and the carried-through state columns
#'         (Weight, cost, dsales, District, Region, Employees, subind) for the estimation stage.
build_spells <- function(panel, tau_max = 16L, na_as_same = TRUE) {
  if (!"firm_run" %in% names(panel))
    stop("panel has no 'firm_run' column -- run assign_runs() first.")
  if (nrow(panel) == 0L) return(.empty_spells())

  panel <- panel[order(panel$firm_run, panel$Survey), , drop = FALSE]
  groups <- split(seq_len(nrow(panel)), panel$firm_run)

  pieces <- lapply(groups, function(ix) {
    g <- panel[ix, , drop = FALSE]
    res <- .process_run(g$Survey, g$price, tau_max = tau_max, na_as_same = na_as_same)
    if (is.null(res)) return(NULL)
    src <- g[res$row, , drop = FALSE]        # original rows that produced each risk-set row
    data.frame(
      sector      = src$sector,
      CompanyID   = src$CompanyID,
      firm        = paste(src$sector, src$CompanyID, sep = ":"),  # whole-firm key (clustering)
      firm_run    = src$firm_run,
      Survey      = src$Survey,
      spell_dir   = res$spell_dir,
      spell_start = res$spell_start,
      tau         = res$tau,
      tau_capped  = pmin(res$tau, tau_max),
      outcome     = .dir_label(res$outcome),
      spell_id    = paste(src$firm_run, res$spell_start, sep = "#"),
      spell_ended = res$spell_ended,
      Weight      = src$Weight,
      pexp        = src$pexp,
      cost        = src$cost,
      dsales      = src$dsales,
      District    = src$District,
      Region      = src$Region,
      Employees   = src$Employees,
      subind      = src$subind,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, pieces)
  if (is.null(out)) return(.empty_spells())
  out <- out[order(out$sector, out$CompanyID, out$Survey), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.empty_spells <- function() {
  data.frame(sector = character(0), CompanyID = integer(0), firm = character(0),
             firm_run = character(0),
             Survey = integer(0), spell_dir = character(0), spell_start = integer(0),
             tau = integer(0), tau_capped = integer(0), outcome = character(0),
             spell_id = character(0), spell_ended = logical(0), Weight = numeric(0),
             pexp = integer(0), cost = integer(0), dsales = integer(0), District = character(0),
             Region = character(0), Employees = integer(0), subind = character(0),
             stringsAsFactors = FALSE)
}

#' Add DG hazard-dummy factors to a spells data.frame.
#'
#' Creates `dur_up` and `dur_dn`: factors whose levels are the capped durations ("1".."tau_max")
#' for up-spells and down-spells respectively, and "none" otherwise. Dropping both into a
#' multinomial-logit formula (base outcome = "same") yields the four DG hazard families via the
#' equation x factor crossing documented at the top of this file.
#'
#' @param spells output of build_spells().
#' @param tau_max duration cap (should match build_spells(); durations above it are re-pooled here,
#'   so a smaller value does not silently map later durations to missing factor levels).
#' @return spells with: dur_up, dur_dn (reference "none", kept for the empirical hazard table and
#'         back-compatibility); `haz_dur`, the identified single direction-by-duration factor used
#'         in estimation; and the ordered factor `outcome_f` (levels up/same/down, base "same").
make_hazard_dummies <- function(spells, tau_max = 16L) {
  tc <- pmin(spells$tau_capped, tau_max)             # re-cap so tau_max < build cap stays coherent
  lv <- c("none", as.character(seq_len(tau_max)))
  up_val <- ifelse(spells$spell_dir == "up",   as.character(tc), "none")
  dn_val <- ifelse(spells$spell_dir == "down", as.character(tc), "none")
  # drop duration levels with no observations so multinom does not fit all-zero dummy columns;
  # keep "none" as the reference whenever it is present.
  mk <- function(v) {
    f <- droplevels(factor(v, levels = lv))
    if ("none" %in% levels(f)) f <- stats::relevel(f, ref = "none")
    f
  }
  spells$dur_up <- mk(up_val)
  spells$dur_dn <- mk(dn_val)
  # IDENTIFIED hazard parameterisation. dur_up + dur_dn as two factors are exactly collinear with
  # the intercept: every risk-set row is in exactly one spell direction, so across the two factors
  # exactly one non-"none" dummy is active and the dummies sum to 1. multinom then returns
  # non-identified individual hazard coefficients (and the moderator interactions inherit the
  # aliasing). A single direction-by-duration factor with one POPULATED reference cell restores an
  # identified baseline; predicted probabilities -- hence Count R2 / Shapley / the hazard figures --
  # are unchanged, only the coefficients become interpretable. See the H1-H4 mapping at the top.
  cell <- ifelse(spells$spell_dir == "up", paste0("up", tc), paste0("dn", tc))
  hz <- factor(cell)
  if (nlevels(hz) > 1L) {
    ref <- names(which.max(table(hz)))               # most populated cell = stable baseline
    hz <- stats::relevel(hz, ref = ref)
  }
  spells$haz_dur <- hz
  spells$outcome_f <- stats::relevel(factor(spells$outcome, levels = c("up", "same", "down")),
                                     ref = "same")
  spells
}

#' Convenience: the empirical hazard table (uncensored spells only), for the DG-style plots.
#'
#' @param spells output of build_spells().
#' @param uncensored_only restrict to spells that end in an observed change (default TRUE).
#' @return data.frame: spell_dir, tau, n_at_risk, n_up, n_down, haz_up, haz_down
#'         (haz_up = share of the risk set at that (spell_dir, tau) whose outcome is "up", etc.).
hazard_table <- function(spells, uncensored_only = TRUE) {
  s <- if (uncensored_only) spells[spells$spell_ended, , drop = FALSE] else spells
  if (nrow(s) == 0L)
    return(data.frame(spell_dir = character(0), tau = integer(0), n_at_risk = integer(0),
                      n_up = integer(0), n_down = integer(0),
                      haz_up = numeric(0), haz_down = numeric(0)))
  key <- interaction(s$spell_dir, s$tau_capped, drop = TRUE, lex.order = TRUE)
  agg <- do.call(rbind, lapply(split(seq_len(nrow(s)), key), function(ix) {
    g <- s[ix, , drop = FALSE]
    data.frame(spell_dir = g$spell_dir[1], tau = g$tau_capped[1],
               n_at_risk = nrow(g),
               n_up   = sum(g$outcome == "up"),
               n_down = sum(g$outcome == "down"),
               stringsAsFactors = FALSE)
  }))
  agg$haz_up   <- agg$n_up   / agg$n_at_risk
  agg$haz_down <- agg$n_down / agg$n_at_risk
  agg <- agg[order(agg$spell_dir, agg$tau), , drop = FALSE]
  rownames(agg) <- NULL
  agg
}
