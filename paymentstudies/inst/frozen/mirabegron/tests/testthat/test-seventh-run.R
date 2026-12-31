# Addendum 7 from start to finish, on invented doctors in files laid out like the real
# ones.
settings <- study_settings()
settings$bootstrap_samples <- 6

seventh_files <- function() {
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

run_seventh <- \(toy_files, step, table_folder, locked_path = "none.csv",
                 payment_type_years = 2013:2024) run_seventh_addendum(
  step = step, reference_path = toy_files$reference, link_paths = character(),
  payment_class_path = toy_class_path(),
  districts_path = testthat::test_path("..", "..", "inputs", "acog_districts.csv"),
  locked_path = locked_path, table_folder = table_folder,
  payment_type_years = payment_type_years, settings = settings, trial_doctors = 400,
  database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
  open_connection = connect_for_tests, verbose = FALSE)

testthat::test_that("the seventh addendum runs behind its lock", {
  skip_without_duckdb()
  toy_files <- seventh_files()
  main_folder <- tempfile("tables")
  seventh_folder <- tempfile("tables_seventh")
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

  testthat::expect_named(run_seventh(toy_files, "trial", seventh_folder), "checks")
  testthat::expect_false(dir.exists(seventh_folder))
  full <- run_seventh(toy_files, "full", seventh_folder, locked_path)
  testthat::expect_setequal(list.files(seventh_folder), paste0(
    c("payment_characteristics", "missing_traits", "payment_types"), ".csv"))

  # Every payment of the plan's years is there, and the later year is added.
  food <- full$payment_types[full$payment_types$payment_type == "food and beverage" &
                               full$payment_types$payment_year %in% 2015:2021, ]
  testthat::expect_equal(sum(as.numeric(food$payments)), toy_files$n_paid)
  in_2024 <- full$payment_types[full$payment_types$payment_year == 2024, ]
  testthat::expect_equal(in_2024$payments[in_2024$payment_type == "education"], "30")
  testthat::expect_equal(in_2024$dollars[in_2024$payment_type == "education"], 450)
  testthat::expect_equal(in_2024$doctors[in_2024$payment_type == "all other types"],
                         "1 to 10")

  # Districts, not regions, and nobody is grouped as having no gender.
  shown <- full$characteristics
  testthat::expect_equal(shown$level[shown$characteristic == "ACOG district"],
                         paste("District", c("II", "VIII", "XI", "XII")))
  testthat::expect_setequal(shown$level[shown$characteristic == "Gender"],
                            c("Female", "Male"))
  counted <- as.numeric(shown$paid_count[shown$characteristic == "Gender"])
  unlisted <- as.numeric(full$missing$paid[full$missing$trait == "gender"])
  testthat::expect_equal(sum(counted) + unlisted, as.numeric(locked$paid_doctors[1]))
  testthat::expect_equal(shown$level[shown$characteristic == "Subspecialty"], "General")

  testthat::expect_equal(tools::md5sum(sources), fingerprints)
  testthat::expect_equal(readr::read_csv(locked_path, show_col_types = FALSE), locked)
  written_text <- purrr::map_chr(list.files(seventh_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))
  readr::write_csv(dplyr::mutate(locked, difference = .data$difference + 0.01),
                   locked_path)
  testthat::expect_error(run_seventh(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
  testthat::expect_error(run_seventh(toy_files, "trial", tempfile(),
                                     payment_type_years = 2013:2025), "is missing")
})
