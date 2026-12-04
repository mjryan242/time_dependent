# Entry point for the spell/hazard unit tests.
# Run from the project root (State_time_dependent/) with:
#   Rscript tests/testthat.R
# or interactively:
#   testthat::test_dir("tests/testthat")

library(testthat)
testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)
