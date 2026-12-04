# Extension 2: state-dependence over time, and the joint inflation+time model.

set.seed(41)
syn   <- make_synth_panel(n_firms = 130L, n_waves = 30L, seed = 41L)
pan_t <- assign_runs(syn$panel, split_on_district = TRUE)
spl_t <- build_spells(pan_t, tau_max = 16L)
des_t <- build_design(spl_t, panel = pan_t, macro = syn$macro, tau_max = 16L, macro_lags = 1L)
blk   <- dg_var_blocks()

test_that("wave_to_year is anchored at wave 261 = 2026", {
  expect_equal(wave_to_year(261L), 2026L)
  expect_equal(wave_to_year(257L), 2025L)   # four quarters earlier
  expect_equal(wave_to_year(261L - 40L), 2016L)
})

test_that("era, recent and trend columns are constructed correctly", {
  d <- add_era(des_t, breaks = c(10, 20), labels = c("e1", "e2", "e3"))
  expect_true(is.ordered(d$era))
  expect_setequal(levels(d$era), c("e1", "e2", "e3"))
  d <- add_recent(d, break_wave = 16L)
  expect_setequal(levels(d$recent), c("pre", "post"))
  expect_true(all(d$recent[d$Survey >= 16] == "post"))
  d <- add_trend(d)
  expect_equal(mean(d$trend), 0, tolerance = 1e-8)
})

test_that("ext2 era decomposition returns a share per era", {
  d <- add_era(des_t, breaks = c(10, 20), labels = c("e1", "e2", "e3"))
  tab <- ext2_era_decomposition(d, blk, group = "era", min_n = 100L)
  expect_true(nrow(tab) >= 2L)
  expect_true(all(c("Haz_share", "state_share", "change_count_r2") %in% names(tab)))
})

# NB: R's terms() reorders interaction labels by first appearance, so an interaction of a
# late-added moderator reads "<block_term>:trend", not "trend:<block_term>". Check order-robustly.
test_that("ext2 trend-interaction model fits", {
  d <- add_trend(des_t)
  fit <- ext2_interaction_model(d, blk, moderator = "trend")
  expect_s3_class(fit, "multinom")
  cn <- colnames(coef(fit))
  expect_true(any(grepl("trend", cn) & grepl(":", cn)))   # a trend interaction exists
})

test_that("joint inflation+time model carries BOTH interaction sets", {
  d <- add_trend(des_t)
  fit <- ext_joint_interaction(d, blk, infl_var = "cpi_yoy", time_var = "trend")
  expect_s3_class(fit, "multinom")
  cn <- colnames(coef(fit))
  expect_true(any(grepl("cpi_yoy", cn) & grepl(":", cn)))  # inflation x blocks
  expect_true(any(grepl("trend", cn)   & grepl(":", cn)))  # time x blocks -> separable
})
