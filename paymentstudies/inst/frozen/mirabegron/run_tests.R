# From this folder: Rscript run_tests.R
source("load_functions.R")
testthat::test_dir("tests/testthat", env = globalenv(), stop_on_failure = TRUE)
