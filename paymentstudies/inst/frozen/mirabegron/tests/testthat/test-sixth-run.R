# Addendum 6 from start to finish, on invented doctors in files laid out like the
# real ones. Some doctors are OBGYNs only by the list, and some change specialty.
settings <- study_settings()
settings$bootstrap_samples <- 6

sixth_files <- function() {
  invented <- simulate_study_records(1200, true_gain = 0.15, random_seed = 9)
  everyone <- invented$doctor_traits$npi
  by_list_only <- everyone[seq(1, 1200, 6)]
  change_later <- everyone[seq(2, 1200, 6)]
  not_paid <- setdiff(everyone, invented$payment_months$npi)
  newly_paid <- not_paid[seq(1, length(not_paid), 3)]
  toy_payments <- dplyr::bind_rows(
    toy_payment(invented$payment_months$npi, invented$payment_months$payment_month,
                "MYRBETRIQ"),
    toy_payment(newly_paid, "2022-04-02", "MYRBETRIQ"),
    toy_payment(everyone[301:600], sprintf("%d-04-02", rep(2015:2017, 100)), "Vesicare"),
    toy_payment(everyone[1:900], "2016-04-02", "Osteoporosis pamphlet"),
    toy_payment(everyone[1:300], "2013-04-02", "Prolia"))
  toy_payments$nature <- "Food and Beverage"
  myrbetriq <- dplyr::filter(invented$doctor_years, .data$myrbetriq_claims > 0)
  still_2022 <- myrbetriq$npi[myrbetriq$service_year == 2022]
  all_years <- tidyr::expand_grid(npi = everyone, service_year = 2013:2024)
  toy_claims <- dplyr::bind_rows(
    toy_claim(all_years$npi, all_years$service_year, "Oxybutynin Chloride", 30),
    toy_claim(myrbetriq$npi, myrbetriq$service_year, "Mirabegron", 15),
    toy_claim(rep(still_2022, 2), rep(2023:2024, each = length(still_2022)),
              "Mirabegron", 15)) |>
    dplyr::mutate(medicare_type = dplyr::case_when(
      .data$npi %in% by_list_only ~ "Urology",
      .data$npi %in% change_later & .data$service_year >= 2018 ~ "Internal Medicine",
      .default = .data$medicare_type))
  toy_reference <- tibble::tibble(npi = everyone,
    subspecialty = ifelse(everyone %in% by_list_only,
                          "Female Pelvic Medicine and Reconstructive Surgery",
                          "Generalist"),
    gender = invented$doctor_traits$gender,
    vesicare_2019_files = as.numeric(everyone %in% everyone[301:600]))
  toy_files <- build_toy_files(toy_payments, toy_claims, toy_reference)
  toy_files$later <- build_later_file(dplyr::filter(toy_claims, .data$service_year > 2022))
  paid_in_plan <- invented$payment_months$npi
  toy_files$n_paid <- c(list = sum(paid_in_plan %in% by_list_only),
                        change = sum(paid_in_plan %in% change_later),
                        new_by_medicare = sum(!newly_paid %in% by_list_only))
  toy_files
}

run_sixth <- function(toy_files, step, table_folder, locked_path = "none.csv",
                      with_later = TRUE) {
  run_sixth_addendum(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(),
    other_drugs_path = testthat::test_path("..", "..", "inputs", "other_drugs.csv"),
    locked_path = locked_path, table_folder = table_folder, settings = settings,
    smallest_subgroup = 50, trial_doctors = 400,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd,
                       if (with_later) c(partd_later = toy_files$later)),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the sixth addendum runs behind its locks", {
  skip_without_duckdb()
  toy_files <- sixth_files()
  main_folder <- tempfile("tables")
  sixth_folder <- tempfile("tables_sixth")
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

  testthat::expect_named(run_sixth(toy_files, "trial", sixth_folder), "checks")
  testthat::expect_false(dir.exists(sixth_folder))

  full <- run_sixth(toy_files, "full", sixth_folder, locked_path)
  testthat::expect_setequal(list.files(sixth_folder), paste0(
    c("definition_origins", "definition_estimates", "sixth_reading"), ".csv"))

  # Exactly the doctors who are on the list alone are gone, and nobody else.
  n_paid <- toy_files$n_paid
  paid_shown <- as.numeric(full$estimates$paid_doctors[
    full$estimates$estimate == "Difference"])
  by_medicare <- locked_paid - n_paid[["list"]]
  testthat::expect_equal(paid_shown[1:3], c(by_medicare, by_medicare,
                                            by_medicare - n_paid[["change"]]))
  testthat::expect_equal(paid_shown[4], by_medicare + n_paid[["new_by_medicare"]])
  testthat::expect_equal(full$origins$all_doctors[1], as.character(locked_paid))
  testthat::expect_equal(full$origins$list_only[1:2],
                         rep(as.character(n_paid[["list"]]), 2))
  testthat::expect_equal(full$origins$medicare_specialty[2], "0")
  testthat::expect_equal(nrow(full$reading), 5)

  # The sources and the locked tables are as they were, and no doctor is written out.
  testthat::expect_equal(tools::md5sum(sources), fingerprints)
  testthat::expect_equal(readr::read_csv(locked_path, show_col_types = FALSE), locked)
  written_text <- purrr::map_chr(list.files(sixth_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))

  readr::write_csv(dplyr::mutate(locked, difference = .data$difference + 0.01),
                   locked_path)
  testthat::expect_error(run_sixth(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
  testthat::expect_error(run_sixth(toy_files, "trial", tempfile(), with_later = FALSE),
                         "needs the 2023 and the 2024")
})
