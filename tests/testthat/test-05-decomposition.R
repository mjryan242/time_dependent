# Time-vs-state attribution and hazard-shape outputs. Uses the random synthetic design.

set.seed(21)
syn   <- make_synth_panel(n_firms = 160L, n_waves = 32L, seed = 21L)
pan_d <- assign_runs(syn$panel, split_on_district = TRUE)
spl_d <- build_spells(pan_d, tau_max = 16L)
des_d <- build_design(spl_d, panel = pan_d, macro = syn$macro, tau_max = 16L, macro_lags = 1L)
blk   <- dg_var_blocks()

test_that("all-subsets table covers the 8 block combinations", {
  tab <- block_subsets_table(des_d, blk)
  expect_equal(nrow(tab), 8L)
  expect_equal(tab$change_count_r2[tab$blocks == "(constant)"], 0)   # constant predicts no changes
  # constant-only Count R2 == share of the modal (no-change) outcome ON THE COMMON ELIGIBLE SAMPLE
  elig <- dg_eligible(des_d, blk)
  expect_equal(tab$count_r2[tab$blocks == "(constant)"],
               mean(elig$outcome_f == "same"), tolerance = 1e-8)
  # the full model is at least as predictive of changes as any single block
  full <- tab$change_count_r2[tab$blocks == "Agg+Haz+Micro"]
  singles <- tab$change_count_r2[tab$k == 1]
  expect_true(all(full >= singles - 1e-8))
})

test_that("every block subset is scored on one common eligible sample", {
  tab <- block_subsets_table(des_d, blk)
  expect_equal(length(unique(tab$n)), 1L)                    # constant..full share one sample
  expect_equal(unique(tab$n), nrow(dg_eligible(des_d, blk)))
})

test_that("Shapley contributions sum to the full-minus-constant gain", {
  sh <- shapley_decomposition(des_d, blk, metric = "change_count_r2")
  expect_named(sh$shapley, c("Agg", "Haz", "Micro"))
  expect_equal(sum(sh$shapley), sh$total, tolerance = 1e-8)
  expect_true(all(is.finite(sh$shapley)))
})

test_that("Adjusted Count R2 is the default metric, appears in the table, and the Shapley sums to it", {
  sh <- shapley_decomposition(des_d, blk)                 # default metric
  expect_equal(sh$metric, "adj_count_r2")
  expect_equal(sum(sh$shapley), sh$total, tolerance = 1e-8)
  tab <- block_subsets_table(des_d, blk)
  expect_true("adj_count_r2" %in% names(tab))
  # constant-only model predicts the mode, so its Adjusted Count R2 is 0 and equals the Shapley base
  expect_equal(tab$adj_count_r2[tab$blocks == "(constant)"], 0, tolerance = 1e-8)
  full_adj <- tab$adj_count_r2[tab$blocks == "Agg+Haz+Micro"]
  expect_equal(sh$total, full_adj, tolerance = 1e-8)
})

test_that("added-last attribution returns one finite value per block", {
  al <- added_last_decomposition(des_d, blk)
  expect_named(al, c("Agg", "Haz", "Micro"))
  expect_true(all(is.finite(al)))
})

test_that("decomposition_report bundles table + both attributions", {
  rep <- decomposition_report(des_d, blk)
  expect_true(all(c("table", "shapley", "added_last") %in% names(rep)))
  expect_equal(nrow(rep$table), 8L)
})

test_that("hazard_profile returns valid probabilities for both spell directions", {
  fit <- fit_mlogit(des_d, dg_formula(blk, c("Agg", "Haz", "Micro")))
  hp <- hazard_profile(fit)
  expect_true(all(c("up", "down") %in% hp$spell_dir))
  probs <- hp[, c("p_up", "p_same", "p_down")]
  expect_true(all(probs >= 0 & probs <= 1))
  expect_true(all(abs(rowSums(probs) - 1) < 1e-8))
  expect_setequal(unique(hp$family_haz), c("H1", "H3"))
})

test_that("figures write non-empty files", {
  fit <- fit_mlogit(des_d, dg_formula(blk, c("Agg", "Haz", "Micro")))
  hp <- hazard_profile(fit)
  f1 <- tempfile(fileext = ".pdf"); f2 <- tempfile(fileext = ".png")
  plot_hazard_functions(hp, file = f1)
  sh <- shapley_decomposition(des_d, blk)
  plot_decomposition(sh$shapley, file = f2)
  expect_gt(file.info(f1)$size, 0)
  expect_gt(file.info(f2)$size, 0)
})
