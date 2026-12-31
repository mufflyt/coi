testthat::test_that("the numbers on the figures are the study's own", {
  drawn <- create_imvexxy_figures(NULL, tempfile("figures"), 50, FALSE)
  figures <- drawn$figures
  testthat::expect_equal(round(figures$main_answer$data$share, 1), c(4.4, 1.4))
  testthat::expect_equal(round(100 * figures$checks$data$difference, 1),
                         c(3.0, 2.2, 0.1, 0.3, 1.9))
  testthat::expect_equal(nrow(figures$years_around$data), 10)
  testthat::expect_false(anyNA(figures$years_around$data$share))
  testthat::expect_equal(nrow(drawn$files), 6)
  testthat::expect_true(all(file.size(drawn$files$path) > 1000))
})
testthat::test_that("a missing folder or table is named", {
  testthat::expect_error(create_imvexxy_figures("none", tempdir(), 50, FALSE),
                         "input_folder")
  empty <- tempfile("empty")
  dir.create(empty)
  testthat::expect_error(create_imvexxy_figures(empty, tempdir(), 50, FALSE),
                         "estimates.csv")
})
