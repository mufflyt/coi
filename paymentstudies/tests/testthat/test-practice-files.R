testthat::test_that("the same seed gives the same doctors, and another one doesn't", {
  needs_duckdb()
  lists <- lapply(c(5, 5, 6), \(random_seed) readLines(create_practice_files(
    "mirabegron", tempfile("practice"), 600, random_seed, FALSE)$reference_path))
  testthat::expect_identical(lists[[1]], lists[[2]])
  testthat::expect_false(identical(lists[[1]], lists[[3]]))
})
testthat::test_that("a folder in use and too few doctors are refused", {
  used <- tempfile("used")
  dir.create(used)
  file.create(file.path(used, "mine.txt"))
  testthat::expect_error(create_practice_files("mirabegron", used, verbose = FALSE),
                         "new or empty")
  testthat::expect_error(create_practice_files("mirabegron", tempfile(), 100,
                                               verbose = FALSE))
})
