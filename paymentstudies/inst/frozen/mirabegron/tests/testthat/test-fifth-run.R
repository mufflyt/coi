# Addendum 5 from start to finish, on invented doctors in files laid out like the
# real ones, with some first payments in 2022 and 2023.
settings <- study_settings()
settings$bootstrap_samples <- 6

fifth_files <- function() {
  invented <- simulate_study_records(1200, true_gain = 0.15, random_seed = 9)
  everyone <- invented$doctor_traits$npi
  # Every fourth doctor never paid before 2022 is first paid in 2022 or 2023.
  not_paid <- setdiff(everyone, invented$payment_months$npi)
  newly_paid <- not_paid[seq(1, length(not_paid), 4)]
  new_years <- rep(2022:2023, length.out = length(newly_paid))
  toy_payments <- dplyr::bind_rows(
    toy_payment(invented$payment_months$npi, invented$payment_months$payment_month,
                "MYRBETRIQ"),
    toy_payment(newly_paid, sprintf("%d-04-02", new_years), "MYRBETRIQ"),
    toy_payment(everyone[301:600], sprintf("%d-04-02", rep(2015:2017, 100)), "Vesicare"),
    toy_payment(everyone[1:900], "2016-04-02", "Osteoporosis pamphlet"),
    toy_payment(everyone[1:300], "2013-04-02", "Prolia"))
  toy_payments$nature <- "Food and Beverage"
  myrbetriq <- dplyr::filter(invented$doctor_years, .data$myrbetriq_claims > 0)
  still_2022 <- myrbetriq$npi[myrbetriq$service_year == 2022]
  starters <- newly_paid[!newly_paid %in% still_2022]
  start_year <- new_years[!newly_paid %in% still_2022] + 1
  all_years <- tidyr::expand_grid(npi = everyone, service_year = 2013:2024)
  toy_claims <- dplyr::bind_rows(
    toy_claim(all_years$npi, all_years$service_year, "Oxybutynin Chloride", 30),
    toy_claim(myrbetriq$npi, myrbetriq$service_year, "Mirabegron", 15),
    toy_claim(rep(still_2022, 2), rep(2023:2024, each = length(still_2022)),
              "Mirabegron", 15),
    toy_claim(starters, start_year, "Mirabegron", 15))
  toy_reference <- tibble::tibble(npi = everyone, subspecialty = "Generalist",
    gender = invented$doctor_traits$gender,
    vesicare_2019_files = as.numeric(everyone %in% everyone[301:600]))
  toy_files <- build_toy_files(toy_payments, toy_claims, toy_reference)
  toy_files$later <- build_later_file(dplyr::filter(toy_claims, .data$service_year > 2022))
  toy_files$newly_paid <- newly_paid
  toy_files
}

run_fifth <- function(toy_files, step, table_folder, locked_path = "none.csv",
                      with_later = TRUE) {
  run_fifth_addendum(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(),
    other_drugs_path = testthat::test_path("..", "..", "inputs", "other_drugs.csv"),
    locked_path = locked_path, table_folder = table_folder, settings = settings,
    smallest_subgroup = 50, trial_doctors = 400,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd,
                       if (with_later) c(partd_later = toy_files$later)),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the fifth addendum runs behind both locks", {
  skip_without_duckdb()
  toy_files <- fifth_files()
  main_folder <- tempfile("tables")
  fifth_folder <- tempfile("tables_fifth")
  sources <- c(toy_files$payments, toy_files$partd, toy_files$later)
  fingerprints <- tools::md5sum(sources)
  run_myrbetriq_study(
    step = "full", reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = main_folder,
    settings = settings, database_paths = c(payments = toy_files$payments,
                                            partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
  locked_path <- file.path(main_folder, "estimates.csv")
  locked <- readr::read_csv(locked_path, show_col_types = FALSE)
  locked_paid <- as.numeric(locked$paid_doctors[1])

  testthat::expect_named(run_fifth(toy_files, "trial", fifth_folder), "checks")
  testthat::expect_false(dir.exists(fifth_folder))

  full <- run_fifth(toy_files, "full", fifth_folder, locked_path)
  testthat::expect_setequal(list.files(fifth_folder), paste0(
    c("update_estimates", "update_long_trend", "update_long_trend_bounds",
      "update_long_trend_summary", "update_by_year", "fifth_reading"), ".csv"))
  estimates <- full$estimates
  new_paid <- as.numeric(estimates$paid_doctors[estimates$part == "2. New years alone" &
                                                  estimates$estimate == "Difference"])
  testthat::expect_equal(new_paid, length(toy_files$newly_paid))
  testthat::expect_equal(as.numeric(estimates$paid_doctors[1]), locked_paid + new_paid)
  # Everyone first paid in 2022 or 2023 prescribes the year after.
  testthat::expect_equal(estimates$paid_after[estimates$part == "2. New years alone" &
                                                estimates$estimate == "Difference"], 1)
  testthat::expect_equal(full$by_year$event_year, rep(-3:3, 2))
  testthat::expect_equal(full$long_trend$event_year, -4:1)
  testthat::expect_equal(nrow(full$reading), 3)

  # The sources and the locked tables are as they were, and no doctor is written out.
  testthat::expect_equal(tools::md5sum(sources), fingerprints)
  testthat::expect_equal(readr::read_csv(locked_path, show_col_types = FALSE), locked)
  written_text <- purrr::map_chr(list.files(fifth_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))

  readr::write_csv(dplyr::mutate(locked, difference = .data$difference + 0.01),
                   locked_path)
  testthat::expect_error(run_fifth(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
})

testthat::test_that("without both later files nothing runs", {
  skip_without_duckdb()
  toy_files <- fifth_files()
  testthat::expect_error(run_fifth(toy_files, "trial", tempfile(), with_later = FALSE),
                         "needs the 2023 and the 2024")
  one_year <- toy_files
  one_year$later <- write_toy_database(stats::setNames(list(tibble::tibble(
    Prscrbr_NPI = "1000000001", Prscrbr_State_Abrvtn = "CO", Prscrbr_Type = "x",
    Brnd_Name = "x", Gnrc_Name = "x", Tot_Clms = 12)), toy_partd_table_name(2023)))
  testthat::expect_error(run_fifth(one_year, "trial", tempfile()),
                         "needs the 2023 and the 2024")
})
