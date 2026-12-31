# Figure 4 in plain numbers, on the package's own tables and on invented ones.
hidden_counts <- readr::read_csv(find_table("hidden_counts.csv"),
                                 show_col_types = FALSE)
payment_versions <- readr::read_csv(find_table("payment_versions.csv"),
                                    show_col_types = FALSE)

testthat::test_that("the additional prescriptions are the saved ones", {
  extra <- prepare_additional(hidden_counts)
  testthat::expect_equal(extra$when, c("before", "after"))
  testthat::expect_equal(round(extra$fewest, 1), c(0.3, 3.3))
  testthat::expect_equal(round(extra$most, 1), c(0.5, 4.3))
  testthat::expect_equal(extra$in_words, c("Less than 1 more", "About 3 to 4 more"))
  testthat::expect_error(prepare_additional(hidden_counts[1, ]), "both readings")
})

testthat::test_that("the shares out of 100 are the adjusted ones, before and after", {
  shares <- prepare_shares(payment_versions)
  testthat::expect_equal(shares$in_words, c("14", "10", "27", "14"))
  testthat::expect_equal(shares$group, rep(c("Paid", "Not paid"), 2))
})

testthat::test_that("words fit a number that falls or stays the same", {
  testthat::expect_equal(say_additional(c(-2.6, 0.9, 2.1), c(-1.2, 2.2, 2.4)),
                         c("About 1 to 3 fewer", "About 1 to 2 more", "About 2 more"))
})

testthat::test_that("hall of shame: no odds ratio or interval in the figure", {
  # Tyler, December 29, 2026: both are "extremely hard to explain to a clinical audience".
  made <- create_additional_prescriptions(
    hidden_counts, payment_versions, file.path(tempfile("extra_"), "figure"),
    resolution_dpi = 72, verbose = FALSE)
  testthat::expect_true(all(file.size(made$files) > 1000))
  testthat::expect_false(any(grepl("odds|ratio|95%|confidence|\\bCI\\b", made$words,
                                   ignore.case = TRUE)))
  testthat::expect_error(create_additional_prescriptions(1, payment_versions), "data frame")
})

testthat::test_that("bad tables stop with a plain message", {
  testthat::expect_error(create_additional_prescriptions(
    hidden_counts["part"], payment_versions, verbose = FALSE), "lack these columns")
  testthat::expect_error(create_additional_prescriptions(
    hidden_counts, dplyr::mutate(payment_versions, chance_paid = 27),
    verbose = FALSE), "proportions")
})
