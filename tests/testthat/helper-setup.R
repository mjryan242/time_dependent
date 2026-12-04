# Loaded automatically by testthat before the test files.
# Sources the pipeline and builds the spell table once from the synthetic fixtures.

root <- testthat::test_path("..", "..")
source(file.path(root, "R", "00_make_synth.R"))
source(file.path(root, "R", "01_build_panel.R"))
source(file.path(root, "R", "02_spells_hazards.R"))
source(file.path(root, "R", "03_state_macro_vars.R"))
source(file.path(root, "R", "04_estimate_mlogit.R"))
source(file.path(root, "R", "05_decomposition.R"))
source(file.path(root, "R", "06_ext1_inflation.R"))
source(file.path(root, "R", "07_ext2_time.R"))

fixture_dir <- testthat::test_path("..", "fixtures")
synth_files  <- c(MB        = "synth_MB.csv",
                  Merchants = "synth_Merchants.csv",
                  Services  = "synth_Services.csv")

panel_raw <- read_qsbo_panel(fixture_dir, files = synth_files)
panel     <- assign_runs(panel_raw, split_on_district = TRUE)
spells    <- build_spells(panel, tau_max = 16L)
spells_hz <- make_hazard_dummies(spells, tau_max = 16L)

macro  <- read_macro(file.path(fixture_dir, "synth_macro.csv"))
design <- build_design(spells, panel = panel, macro = macro, tau_max = 16L, macro_lags = 1L)

# helper: pull one firm's spell rows ordered by wave
firm_rows <- function(id, sec = NULL) {
  s <- spells[spells$CompanyID == id, , drop = FALSE]
  if (!is.null(sec)) s <- s[s$sector == sec, , drop = FALSE]
  s[order(s$Survey), , drop = FALSE]
}
