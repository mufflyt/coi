# The whole program, start to finish, on 600 invented doctors in files laid out
# like the real ones.
settings <- study_settings()
settings$bootstrap_samples <- 25

study_files <- function() {
  invented <- simulate_study_records(600, true_gain = 0.3, random_seed = 7)
  first_payments <- invented$payment_months
  everyone <- invented$doctor_traits
  toy_payments <- dplyr::bind_rows(
    toy_payment(first_payments$npi, first_payments$payment_month, "MYRBETRIQ"),
    toy_payment(everyone$npi[1:400], "2016-03-04", "Osphena", "Vesicare"),
    toy_payment(everyone$npi[1:200], "2013-09-04", "Osphena"))
  toy_claims <- dplyr::bind_rows(
    toy_claim(invented$doctor_years$npi, invented$doctor_years$service_year,
              "Oxybutynin Chloride", invented$doctor_years$bladder_claims),
    invented$doctor_years |>
      dplyr::filter(.data$myrbetriq_claims > 0) |>
      dplyr::reframe(toy_claim(.data$npi, .data$service_year, "Mirabegron", 15)))
  toy_reference <- dplyr::transmute(everyone, .data$npi,
    subspecialty = dplyr::if_else(.data$subspecialty == "General", "Generalist",
      "Female Pelvic Medicine & Reconstructive Surgery"), .data$gender,
    vesicare_2019_files = as.numeric(dplyr::row_number() <= 400))
  build_toy_files(toy_payments, toy_claims, toy_reference)
}

run_toy_study <- function(toy_files, step, table_folder, verbose = FALSE) {
  run_myrbetriq_study(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = table_folder, settings = settings,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = verbose)
}

testthat::test_that("check, trial and full steps run from start to finish", {
  skip_without_duckdb()
  toy_files <- study_files()
  table_folder <- tempfile("tables")
  fingerprints <- tools::md5sum(c(toy_files$payments, toy_files$partd))

  run_toy_study(toy_files, "check", table_folder)
  testthat::expect_equal(list.files(table_folder), c("file_check.csv", "source_counts.csv"))
  source_counts <- readr::read_csv(file.path(table_folder, "source_counts.csv"),
                                   show_col_types = FALSE)
  testthat::expect_equal(source_counts$npi_share[1:4], c(0, 0, 1, 1))

  trial <- run_toy_study(toy_files, "trial", table_folder)
  testthat::expect_named(trial, "checks")
  testthat::expect_false(file.exists(file.path(table_folder, "estimates.csv")))

  full <- run_toy_study(toy_files, "full", table_folder)
  testthat::expect_true(all(full$checks$passed))
  testthat::expect_equal(nrow(full$estimates), 8)
  # The files give the same answer as the records they were made from.
  from_records <- simulate_study_records(600, true_gain = 0.3, random_seed = 7) |>
    stack_comparisons(yearly_comparisons(settings$payment_years), settings)
  testthat::expect_equal(full$estimates$difference[1],
    adjusted_difference(from_records, rep(1, nrow(from_records))), tolerance = 0.1)
  testthat::expect_true(all(diff(full$flow$doctors[1:3]) <= 0))
  testthat::expect_equal(sum(full$yearly_groups$paid_doctors), full$flow$doctors[5])

  # The source files are byte for byte as they were.
  testthat::expect_equal(tools::md5sum(c(toy_files$payments, toy_files$partd)),
                         fingerprints)
  # No table holds an NPI.
  written_text <- purrr::map_chr(list.files(table_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))
})

testthat::test_that("a failed check stops the full run before any estimate", {
  skip_without_duckdb()
  toy_files <- study_files()
  reference <- readr::read_csv(toy_files$reference, col_types = "cccd")
  too_many <- dplyr::bind_rows(reference, tibble::tibble(
    npi = sprintf("2%09d", 1:2000), subspecialty = "Generalist", gender = "F",
    vesicare_2019_files = 0))
  readr::write_csv(too_many, toy_files$reference)
  table_folder <- tempfile("tables")
  testthat::expect_error(run_toy_study(toy_files, "full", table_folder), "Share paid")
  testthat::expect_true(file.exists(file.path(table_folder, "checks_full.csv")))
  testthat::expect_false(file.exists(file.path(table_folder, "estimates.csv")))
})

testthat::test_that("bad inputs are refused with a reason", {
  testthat::expect_error(run_myrbetriq_study(step = "everything"))
  testthat::expect_error(run_myrbetriq_study(reference_path = "nowhere.csv"))
  testthat::expect_error(resolve_duckdb("no_such.duckdb", "NoSuchDrive*"))
})

testthat::test_that("logging goes to the console only", {
  testthat::expect_message(log_step(TRUE, "hello"), "hello")
  testthat::expect_silent(log_step(FALSE, "hello"))
})
