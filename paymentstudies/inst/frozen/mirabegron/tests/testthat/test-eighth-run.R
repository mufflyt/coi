# Addendum 8 from start to finish, on invented doctors in files laid out like the real
# ones.
settings <- study_settings()
settings$bootstrap_samples <- 6

eighth_files <- function() {
  invented <- simulate_study_records(1200, true_gain = 0.15, random_seed = 9)
  everyone <- invented$doctor_traits$npi
  paid <- invented$payment_months
  toy_payments <- dplyr::bind_rows(
    dplyr::mutate(toy_payment(paid$npi, paid$payment_month, "MYRBETRIQ"),
                  nature = "Food and Beverage"),
    dplyr::mutate(toy_payment(paid$npi[1:30], "2024-04-02", "MYRBETRIQ", "Myrbetriq"),
                  nature = "Education"),
    dplyr::mutate(toy_payment(paid$npi[1:4], "2024-05-02", "MYRBETRIQ"),
                  nature = "Consulting Fee"),
    dplyr::mutate(toy_payment(everyone[301:600], sprintf("%d-04-02", rep(2015:2017, 100)),
                              "Vesicare"), nature = "Food and Beverage"),
    dplyr::mutate(toy_payment(everyone[1:900], "2016-04-02", "Osteoporosis pamphlet"),
                  nature = "Education"),
    dplyr::mutate(toy_payment(everyone[1:300], "2013-04-02", "Prolia"),
                  nature = "Food and Beverage"))
  myrbetriq <- dplyr::filter(invented$doctor_years, .data$myrbetriq_claims > 0)
  states <- stats::setNames(rep(c("CO", "TX", "FL", "NY"), 300), everyone)
  all_years <- tidyr::expand_grid(npi = everyone, service_year = 2013:2022)
  toy_claims <- dplyr::bind_rows(
    toy_claim(all_years$npi, all_years$service_year, "Oxybutynin Chloride", 30),
    toy_claim(myrbetriq$npi, myrbetriq$service_year, "Mirabegron", 15))
  toy_claims$state <- unname(states[toy_claims$npi])
  toy_reference <- tibble::tibble(npi = everyone, subspecialty = "Generalist",
    gender = ifelse(everyone %in% everyone[seq(1, 1200, 5)], NA,
                    invented$doctor_traits$gender),
    vesicare_2019_files = as.numeric(everyone %in% everyone[301:600]))
  c(build_toy_files(toy_payments, toy_claims, toy_reference),
    list(n_paid = nrow(paid)))
}

run_eighth <- \(toy_files, step, table_folder, locked_path = "none.csv",
                food_years = 2013:2024) run_eighth_addendum(
  step = step, reference_path = toy_files$reference, link_paths = character(),
  payment_class_path = toy_class_path(), districts_path = testthat::test_path(
    "..", "..", "inputs", "acog_districts_complete.csv"),
  locked_path = locked_path, table_folder = table_folder, food_years = food_years,
  settings = settings, trial_doctors = 400,
  database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
  open_connection = connect_for_tests, verbose = FALSE)

testthat::test_that("the eighth addendum runs behind its lock", {
  skip_without_duckdb()
  toy_files <- eighth_files()
  main_folder <- tempfile("tables")
  eighth_folder <- tempfile("tables_eighth")
  sources <- c(toy_files$payments, toy_files$partd)
  fingerprints <- tools::md5sum(sources)
  run_myrbetriq_study(
    step = "full", reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = main_folder,
    settings = settings, database_paths = c(payments = toy_files$payments,
                                            partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
  locked_path <- file.path(main_folder, "estimates.csv")
  locked <- readr::read_csv(locked_path, show_col_types = FALSE)

  testthat::expect_named(run_eighth(toy_files, "trial", eighth_folder), "checks")
  testthat::expect_false(dir.exists(eighth_folder))
  full <- run_eighth(toy_files, "full", eighth_folder, locked_path)
  testthat::expect_setequal(list.files(eighth_folder), paste0(
    c("prescribing_plot", "payment_versions", "claims_ratio", "payments_by_year",
      "payment_quarters", "medians"), ".csv"))

  # The payment is the top row, and the whole group is the main analysis's own.
  testthat::expect_equal(full$prescribing_plot$characteristic[1], "Payment for Myrbetriq")
  testthat::expect_equal(full$prescribing_plot$level[1], "Yes")
  everyone <- full$payment_versions[grepl("nobody", full$payment_versions$version), ]
  testthat::expect_equal(as.numeric(everyone$paid_doctors[1]), locked$paid_doctors[1])
  testthat::expect_equal(everyone$paid_percent[everyone$outcome == "At least 11 claims"],
                         round(100 * locked$paid_after[1], 1))
  in_quarters <- full$payment_quarters
  testthat::expect_equal(sum(as.numeric(in_quarters$paid_doctors[1:4])),
                         locked$paid_doctors[1])
  # Every food and beverage payment is counted once. Consulting and education aren't.
  by_year <- full$payments_by_year
  in_plan <- by_year[by_year$payment_year %in% 2015:2021, ]
  testthat::expect_equal(sum(as.numeric(in_plan$first_payments)) +
                           sum(as.numeric(in_plan$later_payments)), toy_files$n_paid)
  testthat::expect_false(2024 %in% by_year$payment_year)
  testthat::expect_true(all(by_year$payment_median == 15))
  # Counts of paid doctors by district never leave the run.
  testthat::expect_false(any(grepl("paid", names(full$prescribing_plot))))

  testthat::expect_equal(tools::md5sum(sources), fingerprints)
  testthat::expect_equal(readr::read_csv(locked_path, show_col_types = FALSE), locked)
  written_text <- purrr::map_chr(list.files(eighth_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))
  readr::write_csv(dplyr::mutate(locked, difference = .data$difference + 0.01),
                   locked_path)
  testthat::expect_error(run_eighth(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
  testthat::expect_error(run_eighth(toy_files, "trial", tempfile(),
                                    food_years = 2013:2025), "is missing")
})
