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

test_that("up and down dummies are mutually exclusive, and N/A responses become NA not neutral", {
  m <- add_micro_vars(spells)
  expect_true(all(m$cost_up + m$cost_dn <= 1L, na.rm = TRUE))
  expect_true(all(m$dsales_up + m$dsales_dn <= 1L, na.rm = TRUE))
  expect_true(all(m$pexp_up + m$pexp_dn <= 1L, na.rm = TRUE))
  # firm 106 reports N/A cost (code 4) at wave 3 -> the dummies are NA (missing), not 0/0 ("same")
  r <- m[m$CompanyID == 106 & m$Survey == 3, ]
  expect_true(is.na(r$cost_up) && is.na(r$cost_dn))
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
  expect_true(all(c("cost_up", "haz_dur", "cpi_yoy", "cpi_yoy_lag1", "outcome_f") %in% names(design)))
})

test_that("dg_var_blocks lists the expected terms", {
  b <- dg_var_blocks()
  expect_equal(b$Haz, "haz_dur")               # single identified direction-by-duration factor
  expect_true("uncertainty" %in% b$Agg)
  expect_true(all(c("cost_up", "pexp_dn") %in% b$Micro))
  expect_true("cpi_yoy_lag1" %in% b$Agg)
})

test_that("macro joins reject duplicate wave keys", {
  dup <- rbind(macro, macro[1, , drop = FALSE])
  expect_error(add_macro_vars(add_micro_vars(spells), dup), "duplicate")
})

test_that("the Agg block carries production YoY (DG's four-series macro block)", {
  # DG use inflation MoM+YoY and production MoM+YoY; gdp_yoy is the production-YoY analogue.
  expect_true(all(c("gdp_yoy", "gdp_yoy_lag1") %in% names(design)))
  b <- dg_var_blocks()
  expect_true(all(c("cpi_yoy", "cpi_qoq_ann", "gdp_qoq_ann", "gdp_yoy") %in% b$Agg))
  expect_true("gdp_yoy_lag1" %in% b$Agg)
})

test_that("per-variable macro lags build variable-specific lag columns and matching block names", {
  spec <- list(cpi_yoy = c(0L, 1L), gdp_qoq_ann = 2L)    # cpi: contemp + lag1 ; gdp: lag2 only
  d <- add_macro_vars(add_micro_vars(spells), macro,
                      vars = c("cpi_yoy", "gdp_qoq_ann"), lags = spec)
  expect_true("cpi_yoy_lag1" %in% names(d))
  expect_false("cpi_yoy_lag2" %in% names(d))
  expect_true("gdp_qoq_ann_lag2" %in% names(d))
  expect_false("gdp_qoq_ann_lag1" %in% names(d))
  b <- dg_var_blocks(macro_vars = c("cpi_yoy", "gdp_qoq_ann"), macro_lags = spec)
  expect_true(all(c("cpi_yoy", "cpi_yoy_lag1", "gdp_qoq_ann", "gdp_qoq_ann_lag2") %in% b$Agg))
  expect_false("gdp_qoq_ann_lag1" %in% b$Agg)
})

test_that("cumulative inflation accumulates since the last price change", {
  d <- add_cumulative_inflation(design, macro, infl_var = "cpi_qoq_ann", annualised = TRUE)
  expect_true("infl_cum" %in% names(d))
  ic <- d$infl_cum[!is.na(d$infl_cum)]
  expect_true(all(is.finite(ic)))
  expect_true(all(ic >= -1e-9))        # synthetic inflation is non-negative, so cumulation is too
  expect_gt(max(ic), 0)                # some rows have accumulated inflation over their spell
})
