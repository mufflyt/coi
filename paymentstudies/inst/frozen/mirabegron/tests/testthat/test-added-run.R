# Addendum 1 from start to finish, on invented doctors in files laid out like the
# real ones.
settings <- study_settings()
settings$bootstrap_samples <- 8

added_files <- function(nature = "Food and Beverage") {
  invented <- simulate_study_records(600, true_gain = 0.3, random_seed = 7)
  first_payments <- invented$payment_months
  everyone <- invented$doctor_traits
  second_year <- first_payments$npi[1:60]
  toy_payments <- dplyr::bind_rows(
    toy_payment(first_payments$npi, first_payments$payment_month, "MYRBETRIQ"),
    toy_payment(second_year, first_payments$payment_month[1:60] + 20, "MYRBETRIQ"),
    toy_payment(everyone$npi[1:400], "2016-03-04", "Osphena", "Vesicare"),
    toy_payment(everyone$npi[1:200], "2013-09-04", "Osphena"))
  toy_claims <- dplyr::bind_rows(
    toy_claim(invented$doctor_years$npi, invented$doctor_years$service_year,
              "Oxybutynin Chloride", invented$doctor_years$bladder_claims),
    toy_claim(everyone$npi[1:150], 2016, "Nitrofurantoin Monohyd/M-Cryst", 14),
    invented$doctor_years |>
      dplyr::filter(.data$myrbetriq_claims > 0) |>
      dplyr::reframe(toy_claim(.data$npi, .data$service_year, "Mirabegron", 30)))
  toy_reference <- dplyr::transmute(everyone, .data$npi,
    subspecialty = dplyr::if_else(.data$subspecialty == "General", "Generalist",
      "Female Pelvic Medicine & Reconstructive Surgery"), .data$gender,
    vesicare_2019_files = as.numeric(dplyr::row_number() <= 400))
  toy_payments$nature <- nature
  toy_payments$nature[toy_payments$npi %in% second_year] <- "Consulting Fee"
  build_toy_files(toy_payments, toy_claims, toy_reference)
}

run_added <- function(toy_files, step, table_folder, locked_path = "none.csv",
                      trial_doctors = 300) {
  run_added_analyses(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), locked_path = locked_path,
    table_folder = table_folder, settings = settings, smallest_subgroup = 50,
    trial_doctors = trial_doctors,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the added analyses run, behind the lock, and hide what they must", {
  skip_without_duckdb()
  toy_files <- added_files()
  main_folder <- tempfile("tables")
  added_folder <- tempfile("tables_added")
  fingerprints <- tools::md5sum(c(toy_files$payments, toy_files$partd))
  run_myrbetriq_study(
    step = "full", reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = main_folder,
    settings = settings, database_paths = c(payments = toy_files$payments,
                                            partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
  locked_path <- file.path(main_folder, "estimates.csv")

  trial <- run_added(toy_files, "trial", added_folder)
  testthat::expect_named(trial, "checks")
  testthat::expect_false(dir.exists(added_folder))
  # A trial with hardly any paid doctor still finishes.
  testthat::expect_named(run_added(toy_files, "trial", added_folder,
                                   trial_doctors = 4), "checks")

  full <- run_added(toy_files, "full", added_folder, locked_path)
  testthat::expect_setequal(list.files(added_folder), paste0(
    c("table_1", "added_estimates", "drift_bounds", "relative_size",
      "payment_year_average", "missing_early"), ".csv"))
  figure <- dplyr::filter(full$estimates, stringr::str_detect(.data$question, "^Figure 1"))
  locked <- readr::read_csv(locked_path, show_col_types = FALSE)
  testthat::expect_equal(figure$difference[figure$analysis == "1"], locked$difference[1],
                         tolerance = 1e-8)
  testthat::expect_equal(figure$difference[figure$analysis == "-2"],
                         -locked$difference[2], tolerance = 1e-8)
  types <- dplyr::filter(full$estimates, .data$question == "Payment type")
  testthat::expect_true(all(c("Meals only", "Any speaking or consulting") %in%
                              types$analysis))
  testthat::expect_equal(sum(types$paid_doctors), locked$paid_doctors[1])
  # Fewer than 50 paid doctors: a count and nothing else.
  small <- dplyr::filter(full$estimates, .data$paid_doctors < 50)
  testthat::expect_true(all(is.na(small$difference)))
  testthat::expect_equal(tools::md5sum(c(toy_files$payments, toy_files$partd)),
                         fingerprints)
  written_text <- purrr::map_chr(list.files(added_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))
})

testthat::test_that("a different main result stops the added analyses", {
  skip_without_duckdb()
  locked_path <- tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(analysis = "Main analysis", paid_doctors = 1,
    comparison_doctors = 1, difference = 0.5), locked_path)
  table_folder <- tempfile("tables_added")
  testthat::expect_error(run_added(added_files(), "full", table_folder, locked_path),
                         "differs")
  testthat::expect_false(dir.exists(table_folder))
})

testthat::test_that("bad inputs are refused", {
  testthat::expect_error(run_added_analyses(step = "check"))
  testthat::expect_error(run_added_analyses(step = "full", locked_path = "nowhere.csv"))
})
