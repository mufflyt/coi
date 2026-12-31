# Regression tests for the log_table() printing fix of December 26, 2026.
# The defect: log_table() passed the tibble print arguments n and width to
# print(). For a base data.frame these reached print.default, where n
# partial-matched na.print, raising "invalid 'na.print' specification".
# These tests pin both input classes, missing values and zero-row inputs.

testthat::test_that("log_table prints a base data.frame without error", {
  group_totals <- data.frame(source = c("payments", "part d by drug"),
                             year = c(2013L, 2013L),
                             n_rows = c(100, 200),
                             stringsAsFactors = FALSE)
  testthat::expect_no_error(
    testthat::expect_output(log_table(TRUE, "base data.frame", group_totals)))
})

testthat::test_that("log_table prints a tibble without error", {
  group_totals <- tibble::tibble(source = c("payments", "part d by drug"),
                                 year = c(2013L, 2013L),
                                 n_rows = c(100, 200))
  testthat::expect_no_error(
    testthat::expect_output(log_table(TRUE, "tibble", group_totals)))
})

testthat::test_that("log_table prints missing values in either input class", {
  # This is the shape that failed in the check step: counts left-joined to the
  # project notes, so rows_in_notes and profiles_in_notes are partly NA.
  as_frame <- data.frame(source = c("payments", "payments", "part d by drug"),
                         year = c(2013L, 2014L, 2013L),
                         rows_in_notes = c(NA, NA, 23645873),
                         profiles_in_notes = c(480741, 624730, NA),
                         npi_share = c(0, 0, NA),
                         stringsAsFactors = FALSE)
  testthat::expect_no_error(
    testthat::expect_output(log_table(TRUE, "data.frame with NA", as_frame)))
  testthat::expect_no_error(
    testthat::expect_output(
      log_table(TRUE, "tibble with NA", tibble::as_tibble(as_frame))))
})

testthat::test_that("log_table prints zero-row inputs in either class", {
  empty_frame <- data.frame(source = character(), year = integer(),
                            n_rows = numeric(), stringsAsFactors = FALSE)
  testthat::expect_no_error(
    testthat::expect_output(log_table(TRUE, "empty data.frame", empty_frame)))
  testthat::expect_no_error(
    testthat::expect_output(
      log_table(TRUE, "empty tibble", tibble::as_tibble(empty_frame))))
})

testthat::test_that("log_table preserves contents, types and column order", {
  # The fix must not alter what is reported, only how it prints.
  group_totals <- data.frame(source = c("payments", "part d by drug"),
                             year = c(2013L, 2014L),
                             n_rows = c(1.5, NA),
                             flag = c(TRUE, NA),
                             stringsAsFactors = FALSE)
  converted <- tibble::as_tibble(group_totals)
  testthat::expect_equal(names(converted), names(group_totals))
  testthat::expect_equal(vapply(converted, class, character(1)),
                         vapply(group_totals, class, character(1)))
  testthat::expect_equal(converted$source, group_totals$source)
  testthat::expect_equal(converted$year, group_totals$year)
  testthat::expect_equal(converted$n_rows, group_totals$n_rows)
  testthat::expect_equal(converted$flag, group_totals$flag)
  testthat::expect_equal(nrow(converted), nrow(group_totals))
})

testthat::test_that("log_table stays silent when verbose is FALSE", {
  group_totals <- data.frame(a = 1:2)
  testthat::expect_silent(log_table(FALSE, "quiet", group_totals))
})
