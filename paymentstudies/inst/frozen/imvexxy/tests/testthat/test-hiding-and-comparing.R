# Small groups, several drugs side by side, and the figures.
testthat::test_that("hall of shame: a single hidden group can't be worked out", {
  # 100 in all, with 60, 30 and 7, gives the 7 away unless a second one is hidden.
  testthat::expect_equal(hide_counts_in_set(c(60, 33, 7)), c("60", "hidden", "1 to 10"))
  testthat::expect_equal(hide_counts_in_set(c(60, 5, 7)), c("60", "1 to 10", "1 to 10"))
  testthat::expect_equal(hide_counts_in_set(c(60, 0, 40)), c("60", "0", "40"))
  testthat::expect_equal(hide_flow_counts(c(500, 495, 300, 300, 120, 290)),
    c("500", "within 10 of the step above", "300", "300", "120", "290"))
})

testthat::test_that("hidden shares take the unadjusted difference with them", {
  rows <- tibble::tibble(paid_doctors = c(100, 100), comparison_doctors = 1000,
    paid_before = c(0.05, 0.5), paid_after = 0.6, comparison_before = 0.2,
    comparison_after = 0.3, crude_difference = 0.4, difference = 0.4)
  hidden <- hide_small_shares(rows)
  testthat::expect_equal(is.na(hidden$paid_before), c(TRUE, FALSE))
  testthat::expect_equal(is.na(hidden$crude_difference), c(TRUE, FALSE))
  testthat::expect_equal(hidden$difference, c(0.4, 0.4))
})

save_study <- function(difference, low, high, p_value, paid_doctors = 500, trend = 0.001,
                       note = "") {
  table_folder <- tempfile("tables")
  dir.create(table_folder)
  readr::write_csv(tibble::tibble(
    analysis = c("Main analysis", "Earlier trend"), paid_doctors = paid_doctors,
    comparison_doctors = 2000, paid_before = c(0.2, 0.19), paid_after = c(0.3, 0.2),
    comparison_before = 0.2, comparison_after = 0.2, crude_difference = 0.1,
    difference = c(difference, trend), low = c(low, trend - 0.01),
    high = c(high, trend + 0.01), p_value = c(p_value, 0.9), note = c(note, "")),
    file.path(table_folder, "estimates.csv"))
  table_folder
}

testthat::test_that("p values are corrected for every drug that was tried", {
  folders <- c(First = save_study(0.10, 0.05, 0.15, 0.004),
               Second = save_study(0.04, 0.001, 0.08, 0.04),
               Third = save_study(NA, NA, NA, NA, 12, note = "too few"))
  saved_path <- file.path(tempfile("compared"), "three.csv")
  compared <- compare_drugs(folders, comparison_path = saved_path, verbose = FALSE)
  testthat::expect_equal(compared$p_holm, c(0.012, 0.08, NA))
  testthat::expect_match(compared$reading[1], "followed by a difference of 10.0 points")
  testthat::expect_match(compared$reading[2], "No clear difference once the number")
  testthat::expect_equal(compared$reading[3], "No estimate: too few.")
  testthat::expect_true(file.exists(saved_path))
  testthat::expect_equal(compare_drugs(folders[1:2], n_drugs_tried = 5,
                                       verbose = FALSE)$p_holm, c(0.02, 0.16))
  testthat::expect_error(compare_drugs(folders, n_drugs_tried = 2), "smaller")
  testthat::expect_error(compare_drugs(unname(folders)), "Name each")
  testthat::expect_error(compare_drugs(c(None = tempfile())), "No finished study")
})

testthat::test_that("the figures come from the tables, and gaps are skipped", {
  testthat::skip_if_not_installed("ggplot2")
  table_folder <- save_study(0.10, 0.05, 0.15, 0.004)
  figure_folder <- tempfile("figures")
  testthat::expect_message(drawn <- draw_drug_figures(
    table_folder, "Gemtesa", figure_folder, resolution_dpi = 72), "Skipped year_by_year")
  testthat::expect_named(drawn$figures, "every_estimate")
  testthat::expect_setequal(basename(drawn$files),
                            c("every_estimate.png", "every_estimate.pdf"))
  testthat::expect_true(all(file.size(drawn$files) > 1000))
  plain <- draw_drug_figures(table_folder, "Gemtesa", figure_folder, "every_estimate",
                             show_titles = FALSE, resolution_dpi = 72, verbose = FALSE)
  testthat::expect_null(plain$figures$every_estimate$labels$title)
  testthat::expect_error(draw_drug_figures(tempfile(), "Gemtesa"), "full step")
  testthat::expect_error(draw_drug_figures(table_folder, "Gemtesa",
                                           which_figures = "pie"), "can be")
})
