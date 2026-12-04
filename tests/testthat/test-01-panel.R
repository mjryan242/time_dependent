test_that("sentinel ids are dropped on read", {
  mb <- read_qsbo_sector(file.path(fixture_dir, "synth_MB.csv"), "MB")
  expect_false(any(mb$CompanyID %in% QSBO_SENTINEL_IDS))
  expect_false(9999L %in% mb$CompanyID)
})

test_that("panel stacks all three sectors with standardised columns", {
  expect_true(all(c("sector", "CompanyID", "Survey", "price", "District",
                    "subind") %in% names(panel_raw)))
  expect_setequal(unique(panel_raw$sector), c("MB", "Merchants", "Services"))
  # 60 MB rows incl. sentinel -> 59 after drop; 12 Merchants; 6 Services
  expect_equal(nrow(panel_raw), 59L + 12L + 6L)
})

test_that("a genuine gap starts a new run (firm 103)", {
  r <- panel$run[panel$CompanyID == 103]
  expect_equal(max(r), 2L)                       # two runs
  w <- panel$Survey[panel$CompanyID == 103]
  # run boundary falls between wave 3 and wave 6
  expect_equal(panel$run[panel$CompanyID == 103 & panel$Survey == 3], 1L)
  expect_equal(panel$run[panel$CompanyID == 103 & panel$Survey == 6], 2L)
})

test_that("a District change starts a new run even with consecutive waves (firm 104)", {
  sub <- panel[panel$CompanyID == 104, , drop = FALSE]
  expect_equal(max(sub$run), 2L)
  expect_equal(sub$run[sub$Survey == 3], 1L)     # District 5
  expect_equal(sub$run[sub$Survey == 4], 2L)     # District 9 -> split
})

test_that("a clean consecutive history is a single run (firm 101)", {
  expect_equal(max(panel$run[panel$CompanyID == 101]), 1L)
})

test_that("renumbered ids 201/202 are distinct firms, one run each", {
  expect_equal(max(panel$run[panel$CompanyID == 201]), 1L)
  expect_equal(max(panel$run[panel$CompanyID == 202]), 1L)
  expect_false(any(panel$firm_run[panel$CompanyID == 201] %in%
                     panel$firm_run[panel$CompanyID == 202]))
})
