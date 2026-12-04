# Estimation plumbing for the four DG specifications. Uses the random synthetic panel so the
# model has genuine state/time variation; checks that fits converge, probabilities are valid,
# marginal effects and clustered SEs are well-shaped, and the nesting is as DG specify.

# Build a modest estimation design once for this file.
set.seed(7)
syn   <- make_synth_panel(n_firms = 150L, n_waves = 30L, seed = 7L)
pan_s <- assign_runs(syn$panel, split_on_district = TRUE)
spl_s <- build_spells(pan_s, tau_max = 16L)
des_s <- build_design(spl_s, panel = pan_s, macro = syn$macro, tau_max = 16L, macro_lags = 1L)
blk   <- dg_var_blocks()

test_that("the synthetic design yields a usable estimation sample", {
  expect_gt(nrow(des_s), 500L)
  expect_setequal(levels(des_s$outcome_f), c("same", "up", "down"))
  expect_equal(levels(des_s$outcome_f)[1], "same")   # base outcome
})

test_that("dg_spec_formulas encodes the four nested specs", {
  fos <- dg_spec_formulas(blk)
  expect_named(fos, c("S1_Agg", "S2_Agg_Haz", "S3_Agg_Micro", "S4_Full"))
  lab <- function(f) attr(terms(f), "term.labels")
  hz  <- function(f) "haz_dur" %in% lab(f)
  expect_false(hz(fos$S1_Agg))                                # no hazards in S1
  expect_true(hz(fos$S2_Agg_Haz))                             # hazards in S2
  expect_false(hz(fos$S3_Agg_Micro))                          # no hazards in S3
  expect_true("cost_up" %in% lab(fos$S4_Full) && hz(fos$S4_Full))  # both in full
})

test_that("a single multinom fit produces valid probabilities", {
  fit <- fit_mlogit(des_s, dg_spec_formulas(blk)$S4_Full)
  expect_s3_class(fit, "multinom")
  p <- predict(fit, newdata = attr(fit, "model_data"), type = "probs")
  expect_equal(ncol(p), 3L)
  expect_true(all(abs(rowSums(p) - 1) < 1e-8))
})

test_that("run_dg_specs returns all four fits and a comparison table", {
  res <- run_dg_specs(des_s, blk, bootstrap_B = 0L)
  expect_length(res$fits, 4L)
  expect_equal(nrow(res$summary), 4L)
  expect_true(all(res$summary$count_r2 >= 0 & res$summary$count_r2 <= 1))
  expect_true("adj_count_r2" %in% names(res$summary))
  expect_true(all(res$summary$adj_count_r2 <= 1 + 1e-9, na.rm = TRUE))
  expect_true(all(res$summary$change_count_r2 >= 0 & res$summary$change_count_r2 <= 1, na.rm = TRUE))
  # adding blocks cannot worsen in-sample log-likelihood: full >= agg-only
  ll <- setNames(res$summary$logLik, res$summary$spec)
  expect_gte(ll["S4_Full"], ll["S1_Agg"] - 1e-6)
})

test_that("average marginal effects sum to ~0, refuse factors, and hold a feasible state", {
  fit <- fit_mlogit(des_s, dg_spec_formulas(blk)$S4_Full)
  ame <- avg_marginal_effect(fit, "cost_up")   # cost_dn is held at 0 (feasible move from 'same')
  expect_equal(nrow(ame), 3L)
  expect_lt(abs(sum(ame)), 1e-6)     # probabilities shift between outcomes, netting to zero
  expect_error(avg_marginal_effect(fit, "haz_dur"), "hazard")   # factor var is refused
})

test_that("count_r2 handles a binary-outcome fit (regime missing a class)", {
  d2 <- des_s[des_s$outcome_f %in% c("same", "up"), , drop = FALSE]
  d2$outcome_f <- droplevels(d2$outcome_f)
  fit <- fit_mlogit(d2, outcome_f ~ cost_up + cost_dn)
  r <- count_r2(fit)                 # must not error on multinom's vector predict output
  expect_true(is.finite(r$count_r2) && r$count_r2 >= 0 && r$count_r2 <= 1)
})

test_that("fits record convergence status", {
  fit <- fit_mlogit(des_s, dg_spec_formulas(blk)$S2_Agg_Haz)
  expect_true(isTRUE(attr(fit, "converged")))
})

test_that("firm cluster bootstrap returns finite positive SEs aligned to the coefficients", {
  fit <- fit_mlogit(des_s, dg_spec_formulas(blk)$S2_Agg_Haz)
  se  <- cluster_bootstrap_se(fit, B = 25L, seed = 3L)
  expect_equal(nrow(se), length(flat_coef(fit)))
  expect_true(all(is.finite(se$se)))
  expect_true(all(se$se > 0))
})

test_that("Adjusted Count R2 is ~0 for the constant-only model and defined for the full model", {
  r0 <- count_r2(fit_mlogit(des_s, outcome_f ~ 1))         # predicts the mode -> adjusted ~ 0
  expect_equal(r0$adj_count_r2, 0, tolerance = 1e-8)
  rF <- count_r2(fit_mlogit(des_s, dg_spec_formulas(blk)$S4_Full))
  expect_true(is.finite(rF$adj_count_r2))
  expect_lte(rF$adj_count_r2, 1 + 1e-9)
})

test_that("binary probit robustness fits for the change / up / down outcomes", {
  fo <- dg_spec_formulas(blk)$S3_Agg_Micro
  for (ty in c("change", "up", "down")) {
    pf <- suppressWarnings(fit_probit(des_s, fo, type = ty))
    expect_s3_class(pf, "glm")
    expect_equal(attr(pf, "ptype"), ty)
    pr <- suppressWarnings(stats::predict(pf, type = "response"))
    expect_true(all(pr >= 0 & pr <= 1))
    expect_setequal(sort(unique(attr(pf, "model_data")$.y)), c(0L, 1L))
  }
})

test_that("ordered-probit hook degrades gracefully when oglmx is absent", {
  if (requireNamespace("oglmx", quietly = TRUE)) {
    expect_s3_class(fit_oprobit(des_s, dg_spec_formulas(blk)$S3_Agg_Micro), "oglmx")
  } else {
    expect_message(out <- fit_oprobit(des_s, dg_spec_formulas(blk)$S3_Agg_Micro), "oglmx")
    expect_null(out)
  }
})
