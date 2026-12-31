yearly_shares <- readr::read_csv(find_table("yearly_shares.csv"), show_col_types = FALSE)
yearly_differences <- readr::read_csv(find_table("yearly_differences.csv"),
                                      show_col_types = FALSE)
time_stem <- \() file.path(tempfile("time_"), "figure_3")
draw_quietly <- \(shares = yearly_shares, differences = yearly_differences, ...) {
  create_prescribing_over_time(shares, differences, time_stem(), resolution_dpi = 72,
                               verbose = FALSE, ...)
}

testthat::test_that("the panels hold the tables' numbers and are lettered A to C", {
  made <- draw_quietly()
  testthat::expect_equal(sort(made$parts$shares$data$percentage), sort(100 * c(
    yearly_shares$paid_share, yearly_shares$comparison_share)))
  estimated <- dplyr::filter(made$parts$differences$data, grepl("^B", panel))
  testthat::expect_equal(estimated$difference, 100 * yearly_differences$difference)
  testthat::expect_equal(substr(unique(made$parts$differences$data$panel), 1, 2),
                         c("B.", "C."))
})

testthat::test_that("the words follow the numbers", {
  testthat::expect_match(describe_start(yearly_shares)$label, "11.2% in both")
  apart <- dplyr::mutate(yearly_shares, paid_share = paid_share + 0.05)
  testthat::expect_length(describe_start(apart)$label, 2)
  testthat::expect_match(describe_before(yearly_differences), "already opening")
  level <- dplyr::mutate(yearly_differences,
                         high = ifelse(event_year == -2, 0.02, high))
  testthat::expect_equal(describe_before(level), "Before any payment")
})

testthat::test_that("the axis grows with the numbers", {
  testthat::expect_equal(share_top(c(0.11, 0.37)), 43)
  testthat::expect_equal(share_top(0.62), 73)
  limits <- difference_limits(lengthen_points(yearly_differences))
  testthat::expect_equal(limits, c(-9.5, 16))
  high <- dplyr::mutate(yearly_differences, joint_high = joint_high + 0.2)
  testthat::expect_gt(difference_limits(lengthen_points(high))[2], 30)
})

# With verbose = FALSE, a check written inside a message was once never run.
testthat::test_that("hall of shame: group sizes that disagree stop the figure", {
  wrong_sizes <- dplyr::mutate(yearly_shares, paid_physicians = paid_physicians + 1)
  testthat::expect_error(draw_quietly(shares = wrong_sizes), "sizes")
})

testthat::test_that("hall of shame: percentages given as 0 to 100 stop the figure", {
  points <- dplyr::mutate(yearly_differences, difference = 100 * difference)
  testthat::expect_error(draw_quietly(differences = points), "proportions")
  testthat::expect_error(draw_quietly(shares = dplyr::mutate(
    yearly_shares, paid_share = 100 * paid_share)), "proportions")
  testthat::expect_error(draw_quietly(shares = yearly_shares["event_year"]), "lacks")
})
