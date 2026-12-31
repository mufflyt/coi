# Whole runs on invented doctors, for drugs that could break the study.
toy_files <- make_drug_world(700, random_seed = 4)
every_word <- function(folder) {
  paste(purrr::map_chr(list.files(folder, "[.]csv$", full.names = TRUE),
                       readr::read_file), collapse = "\n")
}
gemtesa <- ready_made_drug("vibegron", last_year = 2024, verbose = FALSE)

testthat::test_that("a drug launched in 2021 runs from check to full", {
  study_folder <- tempfile("gemtesa")
  fingerprints <- tools::md5sum(unlist(toy_files[c("payments", "partd", "later")]))
  look <- run_toy(toy_files, gemtesa, "check", study_folder)
  testthat::expect_named(look, c("names_found", "payments_by_year", "claims_by_year"))
  testthat::expect_true("gemtesa" %in% look$names_found$product_name)
  testthat::expect_equal(sum(look$payments_by_year$doctors_paid[
    look$payments_by_year$year < 2021]), 0)
  testthat::expect_false(file.exists(file.path(study_folder, "tables", "estimates.csv")))

  trial <- run_toy(toy_files, gemtesa, "trial", file.path(study_folder, "trial"),
                   rules = quick_rules(trial_doctors = 300))
  testthat::expect_named(trial, "checks")
  testthat::expect_false(dir.exists(file.path(study_folder, "trial", "tables")))

  full <- run_toy(toy_files, gemtesa, "full", study_folder)
  testthat::expect_gt(full$estimates$difference[1], 0.5)
  # No year before the launch is ever shown as if the drug could be prescribed.
  around <- full$added_estimates[startsWith(full$added_estimates$question, "Figure 1"), ]
  testthat::expect_true(all(is.na(around$difference[around$analysis == "-3"]) |
                              around$paid_doctors[around$analysis == "-3"] <
                                full$estimates$paid_doctors[1]))
  testthat::expect_match(full$estimates$note[full$estimates$analysis ==
                                               "4 Before the pandemic"], "before 2019")
  testthat::expect_match(full$reading$reading[full$reading$part ==
                                                "Longer earlier trend"], "four years back")
  testthat::expect_equal(tools::md5sum(unlist(toy_files[c("payments", "partd", "later")])),
                         fingerprints)
  tables <- file.path(study_folder, "tables")
  testthat::expect_false(grepl("\\b1[0-9]{9}\\b", every_word(tables)))
  # Nothing in its tables speaks of another drug's name as if it were this one.
  readings <- readr::read_file(file.path(tables, "study_flow.csv"))
  testthat::expect_match(readings, "Gemtesa payment in 2021 to 2023")

  # Every figure draws from a real run's own tables.
  testthat::skip_if_not_installed("ggplot2")
  drawn <- draw_drug_figures(tables, "Gemtesa", resolution_dpi = 40, verbose = FALSE)
  testthat::expect_named(drawn$figures, c("year_by_year", "yearly_difference",
                                          "every_estimate", "study_flow"))
  testthat::expect_true(all(file.exists(drawn$files)))
})

testthat::test_that("hall of shame: a launch-year drug has no flat trend to show off", {
  only_2021 <- ready_made_drug("vibegron", last_year = 2022, verbose = FALSE)
  study <- run_toy(toy_files, only_2021, "full", analyses = "all",
                   rules = quick_rules(smallest_paid_group = 20, smallest_subgroup = 20,
                                       smallest_prescribers = 5))
  testthat::expect_true(is.na(study$estimates$difference[2]))
  testthat::expect_match(study$estimates$note[2], "two years before")
  testthat::expect_match(study$reading$reading[1], "earlier trend can't be checked")
  testthat::expect_match(study$drift_bounds$assumption[1], "two years before")
})
