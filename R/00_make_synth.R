# =====================================================================================
# 00_make_synth.R  --  random synthetic QSBO-shaped panel (for estimation smoke/perf tests)
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Generates a fabricated panel with the same columns as read_qsbo_panel(), plus a macro series.
# Prices are simulated with BOTH a time-dependence channel (hazard rising with duration) and a
# state channel (cost / demand), so the DG model has signal and the four specifications converge.
# Fabricated only -- never the real data. Deterministic given `seed`.
# =====================================================================================

#' @param n_firms number of firms.
#' @param n_waves number of consecutive quarters.
#' @param seed    RNG seed.
#' @param p_gap   per-firm-quarter probability of a missing wave (panel rotation / non-response).
#' @return list(panel = long data.frame, macro = quarterly macro data.frame).
make_synth_panel <- function(n_firms = 200L, n_waves = 40L, seed = 42L, p_gap = 0.08) {
  set.seed(seed)
  sectors <- c("MB", "Merchants", "Services")
  rows <- vector("list", n_firms)
  for (i in seq_len(n_firms)) {
    sec <- sample(sectors, 1)
    district <- sample(1:12, 1)
    emp <- sample(1:6, 1); sub <- sample(10:20, 1)
    since <- 0L; last_dir <- 0L   # 0 none, 1 up, 3 down
    waves <- integer(0); price <- integer(0); pexp <- integer(0)
    cost <- integer(0); dsales <- integer(0)
    for (w in seq_len(n_waves)) {
      if (stats::runif(1) < p_gap) { since <- since + 1L; next }  # missing wave
      c_dir <- sample(c(1L, 2L, 3L), 1, prob = c(0.25, 0.5, 0.25))   # cost direction
      d_dir <- sample(c(1L, 2L, 3L), 1, prob = c(0.3, 0.45, 0.25))   # demand direction
      # hazard: P(change) rises with time since last change; state: cost/demand up push toward a rise
      haz   <- stats::plogis(-2.2 + 0.35 * since)
      push  <- 0.9 * (c_dir == 1L) + 0.5 * (d_dir == 1L) - 0.9 * (c_dir == 3L) - 0.5 * (d_dir == 3L)
      p_up  <- stats::plogis(-0.3 + 2.5 * haz + push)
      p_dn  <- stats::plogis(-0.3 + 2.5 * haz - push)
      u <- stats::runif(1)
      pr <- if (u < p_up * 0.5) 1L else if (u > 1 - p_dn * 0.5) 3L else 2L
      waves <- c(waves, w); price <- c(price, pr)
      pexp  <- c(pexp, sample(c(1L, 2L, 3L), 1, prob = c(0.3, 0.4, 0.3)))
      cost  <- c(cost, c_dir); dsales <- c(dsales, d_dir)
      if (pr %in% c(1L, 3L)) { since <- 0L; last_dir <- pr } else since <- since + 1L
    }
    if (length(waves) == 0L) next
    rows[[i]] <- data.frame(
      sector = sec, CompanyID = 1000L + i, Survey = waves, Weight = 1,
      price = price, pexp = pexp, cost = cost, dsales = dsales,
      District = as.character(district), Region = as.character(1 + (district > 6)),
      Employees = emp, subind = as.character(sub), stringsAsFactors = FALSE)
  }
  panel <- do.call(rbind, rows)
  panel <- panel[order(panel$sector, panel$CompanyID, panel$Survey), , drop = FALSE]
  rownames(panel) <- NULL

  macro <- data.frame(
    Survey = seq_len(n_waves),
    cpi_yoy      = round(2 + sin(seq_len(n_waves) / 6) + stats::runif(n_waves, -0.3, 0.3), 2),
    cpi_qoq_ann  = round(pmax(0, 2 + cos(seq_len(n_waves) / 5) + stats::runif(n_waves, -0.5, 0.5)), 2),
    gdp_qoq_ann  = round(stats::rnorm(n_waves, 0.5, 1), 2),
    gdp_yoy      = round(1 + sin(seq_len(n_waves) / 7) + stats::runif(n_waves, -0.3, 0.3), 2))
  list(panel = panel, macro = macro)
}
