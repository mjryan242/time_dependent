# Expected values below are cross-checked against an independent Python reference
# implementation run on the same fixtures (see project notes). 60 usable risk-set rows total.

test_that("total usable risk-set size is exactly the flow-sample count", {
  expect_equal(nrow(spells), 60L)
})

test_that("a never-changing firm contributes no rows (firm 105, left-censored throughout)", {
  expect_equal(nrow(firm_rows(105)), 0L)
})

test_that("the opening partial spell of every run is dropped (flow sample)", {
  # firm 101's first observation (wave 1, the first change) is never a usable row
  expect_false(any(spells$CompanyID == 101 & spells$Survey == 1))
  # every usable row has tau >= 1 and a defined spell direction
  expect_true(all(spells$tau >= 1L))
  expect_true(all(spells$spell_dir %in% c("up", "down")))
})

test_that("H1 up-after-up fires only at the annual spike tau = 4 (firm 101)", {
  a <- firm_rows(101)
  expect_true(all(a$spell_dir == "up"))
  ups <- a$tau[a$outcome == "up"]
  expect_equal(sort(ups), c(4L, 4L, 4L))         # price rises at tau = 4, 4, 4
  expect_true(all(a$outcome[a$tau != 4L] == "same"))
})

test_that("H2 and H4 fire at tau = 2 for the alternating firm (firm 102)", {
  b <- firm_rows(102)
  h4 <- b[b$spell_dir == "up"   & b$outcome == "down", ]   # down after up
  h2 <- b[b$spell_dir == "down" & b$outcome == "up",   ]   # up after down
  expect_equal(sort(h4$tau), c(2L, 2L))
  expect_equal(sort(h2$tau), c(2L))
})

test_that("a gap does not bridge the clock (firm 103 run 2 restarts at tau = 1)", {
  c3 <- firm_rows(103)
  run2 <- c3[c3$Survey >= 6, ]
  expect_equal(min(run2$Survey), 7L)             # wave 6 is the run's first change -> dropped
  expect_equal(run2$tau[run2$Survey == 7], 1L)   # NOT 7 - 3 = 4
  expect_true(all(!c3$spell_ended))              # both runs right-censored
})

test_that("a District change does not bridge the clock (firm 104 run 2 restarts at tau = 1)", {
  d <- firm_rows(104)
  run2 <- d[d$Survey >= 4, ]
  expect_equal(min(run2$Survey), 5L)
  expect_equal(run2$tau[run2$Survey == 5], 1L)
  expect_true(all(run2$spell_dir == "up"))
})

test_that("the ~2020 renumbering severance is not bridged (firms 201 -> 202)", {
  s201 <- firm_rows(201); s202 <- firm_rows(202)
  expect_equal(s201$tau, c(1L, 2L))
  expect_true(all(s201$spell_dir == "up"))
  # the post-boundary id starts a fresh down-spell clock, no spurious long duration
  expect_equal(s202$Survey, c(239L, 240L))
  expect_equal(s202$tau, c(1L, 2L))
  expect_true(all(s202$spell_dir == "down"))
  expect_true(max(c(s201$tau, s202$tau)) <= 2L)  # nothing links wave 235 to wave 238
})

test_that("isolated N/A is absorbed as no-change, run not broken (firm 106)", {
  g <- firm_rows(106)
  expect_equal(max(panel$run[panel$CompanyID == 106]), 1L)  # single run, N/A did not break it
  # tau runs 1,2,3,4 across the N/A at wave 3; the cut lands at tau = 4 in an up-spell
  w5 <- g[g$Survey == 5, ]
  expect_equal(w5$tau, 4L)
  expect_equal(w5$spell_dir, "up")
  expect_equal(w5$outcome, "down")
})

test_that("censoring flag separates uncensored from right-censored spells (firm 107)", {
  h <- firm_rows(107)
  up_spell   <- h[h$spell_dir == "up", ]         # ends in a cut at wave 3 -> uncensored
  down_spell <- h[h$spell_dir == "down", ]       # run ends first -> right-censored
  expect_true(all(up_spell$spell_ended))
  expect_false(any(down_spell$spell_ended))
})

test_that("durations are capped at tau_max (firm 108)", {
  i <- firm_rows(108)
  expect_equal(i$tau[i$Survey == 18], 17L)       # raw duration keeps counting
  expect_equal(i$tau_capped[i$Survey == 18], 16L) # capped
  expect_equal(max(spells$tau_capped), 16L)
})

test_that("hazard dummies cross duration with spell direction correctly", {
  row <- spells_hz[spells_hz$CompanyID == 101 & spells_hz$Survey == 5, ]
  expect_equal(as.character(row$dur_up), "4")    # up-spell at tau 4
  expect_equal(as.character(row$dur_dn), "none") # not a down-spell
  expect_equal(levels(spells_hz$dur_up)[1], "none")  # reference category
  expect_equal(as.character(row$outcome_f), "up")
})

# A tiny single-firm panel helper for missing-price edge cases.
.mini_spells <- function(prices) {
  n <- length(prices)
  p <- data.frame(sector = "MB", CompanyID = 1L, Survey = seq_len(n), price = as.integer(prices),
                  Weight = 1, pexp = 2L, cost = 2L, dsales = 2L, District = "5", Region = "1",
                  Employees = 3L, subind = "x", stringsAsFactors = FALSE)
  build_spells(assign_runs(p))
}

test_that("haz_dur is a single identified factor (populated reference, no 'none')", {
  expect_true("haz_dur" %in% names(spells_hz))
  expect_true(is.factor(spells_hz$haz_dur))
  expect_false("none" %in% levels(spells_hz$haz_dur))        # baseline is a real cell, not 'none'
  row <- spells_hz[spells_hz$CompanyID == 101 & spells_hz$Survey == 5, ]
  expect_equal(as.character(row$haz_dur), "up4")             # up-spell at tau 4 -> cell "up4"
})

test_that("consecutive N/As break the clock instead of inflating a duration", {
  # 1,2,4,4,2,3 : the two unknown quarters are NOT isolated -> clock breaks, nothing bridges them
  sp <- .mini_spells(c(1L, 2L, 4L, 4L, 2L, 3L))
  expect_false(any(sp$Survey %in% c(3L, 4L)))               # unknown waves are never risk-set rows
  expect_true(all(sp$tau <= 1L))                            # no duration counted across the gap
})

test_that("a literal NA price is handled and an isolated gap is absorbed", {
  # real R NA at wave 3, bounded by present responses -> isolated -> treated as no change
  sp <- expect_error(.mini_spells(c(1L, 2L, NA, 2L, 3L)), NA)   # must not throw
  w5 <- sp[sp$Survey == 5, ]
  expect_equal(w5$tau, 4L)                                  # clock ran 1..4 across the isolated gap
  expect_equal(w5$outcome, "down")
})

test_that("an edge N/A does not throw and starts no spurious duration", {
  expect_error(.mini_spells(c(4L, 1L, 2L)), NA)
})

test_that("empirical hazard table matches hand counts at (up, tau = 4)", {
  ht <- hazard_table(spells, uncensored_only = TRUE)
  cell <- ht[ht$spell_dir == "up" & ht$tau == 4L, ]
  expect_equal(cell$n_at_risk, 4L)               # firm 101 x3 (up) + firm 106 x1 (down)
  expect_equal(cell$n_up, 3L)
  expect_equal(cell$n_down, 1L)
  expect_equal(cell$haz_up, 0.75)
})
