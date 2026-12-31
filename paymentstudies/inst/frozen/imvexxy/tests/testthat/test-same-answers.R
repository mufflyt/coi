# The new functions give the locked mirabegron study's answers on the same invented
# doctors. The tables in locked_answers/ came from the locked code itself, through
# tests/make_locked_answers.R.
locked_table <- function(...) {
  readr::read_csv(testthat::test_path("locked_answers", paste0(file.path(...), ".csv")),
                  show_col_types = FALSE)
}
new_table <- function(study_folder, table_name) {
  readr::read_csv(file.path(study_folder, "tables", paste0(table_name, ".csv")),
                  show_col_types = FALSE)
}
# Every row and column of the locked table must be in the new one with the same value.
# leave_out names columns the new tables hide more often than the locked ones.
expect_same <- function(new_rows, locked_rows, by, leave_out = character()) {
  in_both <- setdiff(names(locked_rows), c(by, leave_out))
  testthat::expect_true(all(in_both %in% names(new_rows)))
  row_key <- \(rows) do.call(paste, c(lapply(rows[by], as.character), sep = " | "))
  place <- match(row_key(locked_rows), row_key(new_rows))
  testthat::expect_false(anyNA(place))
  testthat::expect_equal(as.data.frame(lapply(new_rows[place, in_both], as.vector)),
                         as.data.frame(lapply(locked_rows[in_both], as.vector)),
                         tolerance = 1e-8)
}
shares <- c("paid_before", "paid_after", "comparison_before", "comparison_after",
            "crude_difference")

toy_files <- make_drug_world()
study_folder <- tempfile("mirabegron")
mirabegron <- run_toy(toy_files, ready_made_drug("mirabegron", verbose = FALSE), "full",
                      study_folder)

testthat::test_that("mirabegron: the main analysis is the locked one", {
  new_rows <- new_table(study_folder, "estimates")
  locked_rows <- locked_table("tables", "estimates")
  testthat::expect_equal(new_rows$analysis, locked_rows$analysis)
  expect_same(new_rows, locked_rows, "analysis", shares)
  shown <- !is.na(new_rows$paid_after)
  testthat::expect_true(sum(shown) >= 6)
  testthat::expect_equal(new_rows$paid_after[shown], locked_rows$paid_after[shown])
  expect_same(new_table(study_folder, "yearly_groups"),
              locked_table("tables", "yearly_groups"), "comparison_id")
  testthat::expect_equal(new_table(study_folder, "study_flow"),
                         locked_table("tables", "study_flow"), ignore_attr = TRUE)
  testthat::expect_equal(mirabegron$reading$reading[1],
                         locked_table("tables", "reading")$reading)
  expect_same(mirabegron$checks, locked_table("tables", "checks_full"), "check")
})

testthat::test_that("mirabegron: Addendum 1 is the same", {
  # The new table hides one more group when a hidden one could be worked out.
  locked_rows <- locked_table("tables_added", "added_estimates")
  new_rows <- new_table(study_folder, "added_estimates")
  expect_same(new_rows, locked_rows, c("question", "analysis"),
              c("crude_difference", "paid_doctors"))
  shown <- new_rows$paid_doctors[match(
    paste(locked_rows$question, locked_rows$analysis),
    paste(new_rows$question, new_rows$analysis))]
  same <- shown == locked_rows$paid_doctors | shown == "hidden"
  testthat::expect_true(all(same))
  expect_same(new_table(study_folder, "table_1"), locked_table("tables_added", "table_1"),
              "characteristic")
  expect_same(new_table(study_folder, "drift_bounds"),
              locked_table("tables_added", "drift_bounds"), c("assumption", "drift_size"))
  testthat::expect_equal(new_table(study_folder, "relative_size"),
                         locked_table("tables_added", "relative_size"),
                         ignore_attr = TRUE, tolerance = 1e-8)
  testthat::expect_equal(new_table(study_folder, "payment_year_average"),
                         locked_table("tables_added", "payment_year_average"),
                         ignore_attr = TRUE, tolerance = 1e-8)
  testthat::expect_equal(new_table(study_folder, "missing_early"),
                         locked_table("tables_added", "missing_early"),
                         ignore_attr = TRUE)
})

testthat::test_that("mirabegron: Addendum 2 is the same", {
  expect_same(new_table(study_folder, "contact_estimates"),
              locked_table("tables_second", "contact_estimates"), "analysis",
              "crude_difference")
  expect_same(new_table(study_folder, "contact_balance"),
              locked_table("tables_second", "contact_balance"), "characteristic")
  expect_same(new_table(study_folder, "contact_drift_bounds"),
              locked_table("tables_second", "contact_drift_bounds"),
              c("version", "assumption", "drift_size"))
  expect_same(new_table(study_folder, "timing_estimates"),
              locked_table("tables_second", "timing_estimates"), "analysis",
              "crude_difference")
  expect_same(new_table(study_folder, "trend_removed"),
              locked_table("tables_second", "trend_removed"), c("version", "event_year"))
})

testthat::test_that("mirabegron: Addendum 3 is the same", {
  expect_same(new_table(study_folder, "dose_slopes"),
              locked_table("tables_third", "dose_slopes"),
              c("dose", "group", "part", "outcome"))
  expect_same(new_table(study_folder, "dose_bands"),
              locked_table("tables_third", "dose_bands"), c("dose", "group", "band"))
  expect_same(new_table(study_folder, "dose_against_unpaid"),
              locked_table("tables_third", "dose_against_unpaid"),
              c("dose", "group", "outcome", "band"))
  expect_same(new_table(study_folder, "dose_reading"),
              locked_table("tables_third", "dose_reading"), "question")
})

testthat::test_that("mirabegron: parts 1 and 2 of Addendum 4 are the same", {
  expect_same(new_table(study_folder, "hidden_counts"),
              locked_table("tables_fourth", "hidden_counts"), c("part", "analysis"))
  expect_same(new_table(study_folder, "long_trend"),
              locked_table("tables_fourth", "long_trend"), "event_year")
  expect_same(new_table(study_folder, "long_trend_bounds"),
              locked_table("tables_fourth", "long_trend_bounds"),
              c("assumption", "drift_size"))
  expect_same(new_table(study_folder, "long_trend_summary"),
              locked_table("tables_fourth", "long_trend_summary"), "analysis")
  locked_reading <- locked_table("tables_fourth", "fourth_reading")
  testthat::expect_true(all(
    locked_reading$reading[locked_reading$part %in%
                             c("1. Earlier trend", "2. Hidden counts")] %in%
      mirabegron$reading$reading))
})

testthat::test_that("the plan's five other drugs match part 3 of Addendum 4", {
  planned <- c(solifenacin = "Vesicare", vibegron = "Gemtesa", ospemifene = "Osphena",
               prasterone = "Intrarosa", "vaginal estrogens" = "Vaginal estrogens")
  locked_rows <- locked_table("tables_fourth", "other_drugs")
  compared <- purrr::imap(planned, \(locked_name, drug_name) {
    drug <- ready_made_drug(drug_name, last_year = if (drug_name == "vibegron") 2024 else
      2022, verbose = FALSE)
    study <- run_toy(toy_files, drug, "full", analyses = "main",
                     rules = quick_rules(smallest_prescribers = 1))
    locked_row <- locked_rows[locked_rows$analysis == locked_name, ]
    main <- study$estimates[1, ]
    trend <- study$estimates[2, ]
    testthat::expect_equal(as.character(main$paid_doctors),
                           as.character(locked_row$paid_doctors))
    testthat::expect_equal(c(main$difference, main$low, main$high, main$p_value),
      c(locked_row$difference, locked_row$low, locked_row$high, locked_row$p_value),
      tolerance = 1e-8)
    testthat::expect_equal(c(trend$difference, trend$low, trend$high),
      c(locked_row$trend, locked_row$trend_low, locked_row$trend_high), tolerance = 1e-8)
    main$difference
  })
  # At least four of the five were really estimated, and Gemtesa's gain was found.
  testthat::expect_true(sum(!is.na(unlist(compared))) >= 4)
  testthat::expect_gt(compared$vibegron, 0.5)
})
