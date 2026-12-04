# Micro + Agg block construction. The small fixtures carry: cost = price, pexp = price,
# dsales = DOWN for firm 102 else SAME. Macro is deterministic (see make_fixtures.py::macro_value).

test_that("micro dummies map directional responses correctly", {
  m <- add_micro_vars(spells)
  # firm 101, wave 5: price up -> cost up (fixture sets cost = price)
  r <- m[m$CompanyID == 101 & m$Survey == 5, ]
  expect_equal(r$cost_up, 1L); expect_equal(r$cost_dn, 0L)
  # firm 101, wave 2: price same -> cost dummies both 0
  r2 <- m[m$CompanyID == 101 & m$Survey == 2, ]
  expect_equal(r2$cost_up, 0L); expect_equal(r2$cost_dn, 0L)
  # firm 102 reports falling demand throughout
  f102 <- m[m$CompanyID == 102, ]
  expect_true(all(f102$dsales_dn == 1L))
  expect_true(all(f102$dsales_up == 0L))
})

test_that("up and down dummies are mutually exclusive and never both 1", {
  m <- add_micro_vars(spells)
  expect_true(all(m$cost_up + m$cost_dn <= 1L))
  expect_true(all(m$dsales_up + m$dsales_dn <= 1L))
  expect_true(all(m$pexp_up + m$pexp_dn <= 1L))
})

test_that("macro merge and lag attach the right quarter's values", {
  d <- add_macro_vars(add_micro_vars(spells), macro, lags = 1L)
  r <- d[d$CompanyID == 101 & d$Survey == 5, ]
  # macro_value('cpi_yoy', 5) = 2 + (5 %% 12)*0.5 = 4.5 ; lag1 = wave 4 = 4.0
  expect_equal(r$cpi_yoy, 4.5)
  expect_equal(r$cpi_yoy_lag1, 4.0)
  # gdp at wave 5 = (5 %% 5) - 2 = -2 ; lag1 = wave 4 = (4 %% 5) - 2 = 2
  expect_equal(r$gdp_qoq_ann, -2.0)
  expect_equal(r$gdp_qoq_ann_lag1, 2.0)
})

test_that("uncertainty proxy is a per-quarter value in [0,1]", {
  u <- compute_uncertainty(panel)
  expect_true(all(u$uncertainty >= 0 & u$uncertainty <= 1))
  expect_equal(anyDuplicated(u$Survey), 0L)   # one row per wave
})

test_that("build_design assembles micro + hazard + macro without dropping spell rows", {
  expect_equal(nrow(design), nrow(spells))
  expect_true(all(c("cost_up", "dur_up", "cpi_yoy", "cpi_yoy_lag1", "outcome_f") %in% names(design)))
})

test_that("dg_var_blocks lists the expected terms", {
  b <- dg_var_blocks()
  expect_true(all(c("dur_up", "dur_dn") %in% b$Haz))
  expect_true("uncertainty" %in% b$Agg)
  expect_true(all(c("cost_up", "pexp_dn") %in% b$Micro))
  expect_true("cpi_yoy_lag1" %in% b$Agg)
})
