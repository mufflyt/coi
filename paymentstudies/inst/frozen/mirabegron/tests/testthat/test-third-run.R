# Addendum 3 from start to finish, on invented doctors in files laid out like the
# real ones. Prescribing after the payment rises with the dollars.
settings <- study_settings()
settings$bootstrap_samples <- 6
bands_file <- testthat::test_path("..", "..", "inputs", "dollar_bands.csv")

third_files <- function() {
  invented <- simulate_study_records(1200, true_gain = 0, random_seed = 9)
  everyone <- invented$doctor_traits
  first_payments <- invented$payment_months |>
    dplyr::mutate(n_more = as.integer(substr(.data$npi, 10, 10)) %% 4)
  # Zero to three more payments in the same year as the first, all $15.
  more_payments <- first_payments[rep(seq_len(nrow(first_payments)),
                                      first_payments$n_more), ]
  toy_payments <- dplyr::bind_rows(
    toy_payment(first_payments$npi, first_payments$payment_month, "MYRBETRIQ"),
    toy_payment(more_payments$npi, more_payments$payment_month + 3, "Myrbetriq"),
    toy_payment(everyone$npi[1:900], "2016-03-04", "Osphena", "Vesicare"),
    toy_payment(everyone$npi[1:300], "2013-09-04", "Osphena"))
  toy_payments$nature <- "Food and Beverage"
  dose_claims <- first_payments |>
    dplyr::reframe(toy_claim(.data$npi, as.integer(format(.data$payment_month, "%Y")) + 1,
                             "Mirabegron", 10 * .data$n_more)) |>
    dplyr::filter(.data$claims > 0, .data$service_year <= 2022)
  toy_claims <- dplyr::bind_rows(
    toy_claim(invented$doctor_years$npi, invented$doctor_years$service_year,
              "Oxybutynin Chloride", invented$doctor_years$bladder_claims),
    toy_claim(invented$doctor_years$npi, invented$doctor_years$service_year,
              "Nitrofurantoin Mcr", 12), dose_claims,
    # A steady Myrbetriq prescriber in every year for some unpaid doctors.
    toy_claim(rep(setdiff(everyone$npi, first_payments$npi)[1:60], each = 10),
              rep(2013:2022, 60), "Mirabegron", 20))
  toy_reference <- dplyr::transmute(everyone, .data$npi, subspecialty = "Generalist",
    .data$gender, vesicare_2019_files = as.numeric(dplyr::row_number() <= 900))
  build_toy_files(toy_payments, toy_claims, toy_reference)
}

run_third <- function(toy_files, step, table_folder, locked_path = "none.csv") {
  run_third_addendum(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), bands_path = bands_file,
    locked_path = locked_path, table_folder = table_folder, settings = settings,
    smallest_subgroup = 50, trial_doctors = 400,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the third addendum runs behind the lock and finds the dose response", {
  skip_without_duckdb()
  toy_files <- third_files()
  main_folder <- tempfile("tables")
  third_folder <- tempfile("tables_third")
  fingerprints <- tools::md5sum(c(toy_files$payments, toy_files$partd))
  run_myrbetriq_study(
    step = "full", reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = main_folder,
    settings = settings, database_paths = c(payments = toy_files$payments,
                                            partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
  locked_path <- file.path(main_folder, "estimates.csv")
  locked <- readr::read_csv(locked_path, show_col_types = FALSE)

  testthat::expect_named(run_third(toy_files, "trial", third_folder), "checks")
  testthat::expect_false(dir.exists(third_folder))

  full <- run_third(toy_files, "full", third_folder, locked_path)
  testthat::expect_setequal(list.files(third_folder), paste0(
    c("dose_slopes", "dose_bands", "dose_against_unpaid", "dose_reading"), ".csv"))
  lead <- dplyr::filter(full$slopes, .data$group == dose_group_names()[1],
                        .data$part == "For each doubling")
  testthat::expect_true(all(lead$low[lead$outcome == "Claims, hidden counts as 0"] > 0))
  # Ten more claims for each payment, which hidden counts of 10 claims only blur.
  payments <- dplyr::filter(full$bands, .data$dose == "Payments",
                            .data$group == dose_group_names()[1])
  testthat::expect_equal(payments$band, c("one", "two", "three or more"))
  testthat::expect_true(all(diff(payments$more_claims_hidden_0) > 0))
  # Every group holds the main analysis's paid doctors or fewer.
  testthat::expect_true(all(as.numeric(full$slopes$doctors) <= locked$paid_doctors[1]))
  dollars <- dplyr::filter(full$bands, .data$dose == "Dollars",
                           .data$group == dose_group_names()[2])
  testthat::expect_equal(sum(as.numeric(dollars$doctors)),
                         max(as.numeric(full$slopes$doctors)))
  testthat::expect_equal(nrow(full$reading), 6)
  testthat::expect_equal(tools::md5sum(c(toy_files$payments, toy_files$partd)),
                         fingerprints)
  written_text <- purrr::map_chr(list.files(third_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))

  readr::write_csv(dplyr::mutate(locked, difference = .data$difference + 0.01),
                   locked_path)
  testthat::expect_error(run_third(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
})
