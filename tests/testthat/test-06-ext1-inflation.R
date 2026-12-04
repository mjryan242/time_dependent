# Extension 1: state-dependence vs inflation. Uses the random synthetic design; inflation regimes
# are cut at terciles so all three are populated (the synthetic macro has a narrow range).

set.seed(31)
syn   <- make_synth_panel(n_firms = 130L, n_waves = 30L, seed = 31L)
pan_e <- assign_runs(syn$panel, split_on_district = TRUE)
spl_e <- build_spells(pan_e, tau_max = 16L)
des_e <- build_design(spl_e, panel = pan_e, macro = syn$macro, tau_max = 16L, macro_lags = 1L)
blk   <- dg_var_blocks()

test_that("inflation regime is an ordered 3-level factor, all levels populated at terciles", {
  d <- add_inflation_regime(des_e, breaks = "tertiles")
  expect_true(is.ordered(d$infl_regime))
  expect_setequal(levels(d$infl_regime), c("low", "mid", "high"))
  expect_true(all(table(d$infl_regime) > 0))
})

test_that("ext1 regime decomposition returns a share per regime, ordered low->high", {
  tab <- ext1_regime_decomposition(des_e, blk, breaks = "tertiles", min_n = 100L)
  expect_true(nrow(tab) >= 2L)
  expect_equal(tab$group, tab$group[order(match(tab$group, c("low","mid","high")))])
  expect_true(all(c("Haz_share", "state_share") %in% names(tab)))
  expect_true(all(is.finite(tab$change_count_r2)))
})

test_that("interaction formula adds moderator x (Haz, Micro) terms only", {
  fo <- interaction_formula(blk, "cpi_yoy")
  lab <- attr(terms(fo), "term.labels")
  expect_true(any(grepl("^cpi_yoy:haz_dur$", lab)))  # inflation x hazard (single identified factor)
  expect_true(any(grepl("^cpi_yoy:cost_up$", lab)))  # inflation x micro
  expect_false(any(grepl("cpi_yoy:cpi_qoq_ann", lab)))  # not interacted with Agg
})

test_that("inflation-regime cut points place a boundary value in the higher regime", {
  d <- data.frame(cpi_yoy = c(2, 3, 5, 7, 9), Survey = 1:5)
  r <- add_inflation_regime(d, breaks = c(3, 7))
  expect_equal(as.character(r$infl_regime), c("low", "mid", "mid", "high", "high"))
})

test_that("ext1 interaction model fits as a multinom with the interaction terms", {
  fit <- ext1_interaction_model(des_e, blk, moderator = "cpi_yoy")
  expect_s3_class(fit, "multinom")
  expect_true(any(grepl("cpi_yoy:", colnames(coef(fit)))))
})

test_that("hazard spikiness and by-regime flattening summaries are well-formed", {
  fit <- fit_mlogit(des_e, dg_formula(blk, c("Agg","Haz","Micro")))
  sp <- hazard_spikiness(hazard_profile(fit))
  expect_true(all(sp$sd_haz >= 0 & sp$range_haz >= 0))
  byreg <- ext1_hazard_by_regime(des_e, blk, breaks = "tertiles", min_n = 100L)
  expect_true(all(c("regime", "spell_dir", "sd_haz") %in% names(byreg)))
  expect_true(all(byreg$sd_haz >= 0))
})
