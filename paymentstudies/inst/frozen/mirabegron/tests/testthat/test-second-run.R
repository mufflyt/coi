# Addendum 2 from start to finish, on invented doctors in files laid out like the
# real ones.
settings <- study_settings()
settings$bootstrap_samples <- 8

second_files <- function() {
  invented <- simulate_study_records(600, true_gain = 0.3, random_seed = 7)
  first_payments <- invented$payment_months
  everyone <- invented$doctor_traits
  toy_payments <- dplyr::bind_rows(
    toy_payment(first_payments$npi, first_payments$payment_month, "MYRBETRIQ"),
    purrr::map(2014:2020, \(contact_year) toy_payment(
      everyone$npi[seq(1, 600, by = 2)], sprintf("%d-04-02", contact_year), "Osphena")) |>
      purrr::list_rbind(),
    purrr::map(2014:2020, \(contact_year) toy_payment(
      everyone$npi[seq(1, 600, by = 5)], sprintf("%d-05-02", contact_year),
      "Vesicare")) |> purrr::list_rbind())
  toy_payments$nature <- "Food and Beverage"
  toy_claims <- dplyr::bind_rows(
    toy_claim(invented$doctor_years$npi, invented$doctor_years$service_year,
              "Oxybutynin Chloride", invented$doctor_years$bladder_claims),
    invented$doctor_years |>
      dplyr::filter(.data$myrbetriq_claims > 0) |>
      dplyr::reframe(toy_claim(.data$npi, .data$service_year, "Mirabegron", 30)))
  toy_reference <- dplyr::transmute(everyone, .data$npi,
    subspecialty = dplyr::if_else(.data$subspecialty == "General", "Generalist",
      "Female Pelvic Medicine & Reconstructive Surgery"), .data$gender,
    vesicare_2019_files = as.numeric(.data$npi %in% everyone$npi[seq(1, 600, by = 5)]))
  build_toy_files(toy_payments, toy_claims, toy_reference)
}

run_second <- function(toy_files, step, table_folder, locked_path = "none.csv",
                       trial_doctors = 300) {
  run_second_addendum(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), locked_path = locked_path,
    table_folder = table_folder, settings = settings, smallest_subgroup = 50,
    trial_doctors = trial_doctors,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the second addendum runs, behind the lock, and hides what it must", {
  skip_without_duckdb()
  toy_files <- second_files()
  main_folder <- tempfile("tables")
  second_folder <- tempfile("tables_second")
  fingerprints <- tools::md5sum(c(toy_files$payments, toy_files$partd))
  run_myrbetriq_study(
    step = "full", reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = main_folder,
    settings = settings, database_paths = c(payments = toy_files$payments,
                                            partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
  locked_path <- file.path(main_folder, "estimates.csv")
  locked <- readr::read_csv(locked_path, show_col_types = FALSE)

  testthat::expect_named(run_second(toy_files, "trial", second_folder), "checks")
  testthat::expect_false(dir.exists(second_folder))
  testthat::expect_named(run_second(toy_files, "trial", second_folder,
                                    trial_doctors = 4), "checks")

  full <- run_second(toy_files, "full", second_folder, locked_path)
  testthat::expect_setequal(list.files(second_folder), paste0(
    c("contact_estimates", "contact_balance", "contact_drift_bounds",
      "timing_estimates", "trend_removed"), ".csv"))
  main_row <- dplyr::filter(full$contact, .data$analysis == "1a Adjusted: main")
  testthat::expect_equal(main_row$paid_doctors, locked$paid_doctors[1])
  year_after <- dplyr::filter(full$timing, stringr::str_detect(.data$analysis, "^2b"))
  testthat::expect_equal(year_after$early_doctors + year_after$late_doctors,
                         locked$paid_doctors[1])
  figure <- dplyr::filter(full$trend_removed, .data$version == "3a All payment years")
  testthat::expect_equal(figure$difference[figure$event_year == 1],
                         locked$difference[1], tolerance = 1e-8)
  testthat::expect_equal(figure$event_year, -3:3)
  testthat::expect_true(all(figure$joint_low <= figure$difference &
                              figure$joint_high >= figure$difference))
  testthat::expect_equal(tools::md5sum(c(toy_files$payments, toy_files$partd)),
                         fingerprints)
  written_text <- purrr::map_chr(list.files(second_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))
})

testthat::test_that("a different main result stops the second addendum", {
  skip_without_duckdb()
  locked_path <- tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(analysis = "Main analysis", paid_doctors = 1,
    comparison_doctors = 1, difference = 0.5), locked_path)
  table_folder <- tempfile("tables_second")
  testthat::expect_error(run_second(second_files(), "full", table_folder, locked_path),
                         "differs")
  testthat::expect_false(dir.exists(table_folder))
})

testthat::test_that("bad inputs to the second addendum are refused", {
  testthat::expect_error(run_second_addendum(step = "check"))
  testthat::expect_error(run_second_addendum(step = "full", locked_path = "nowhere.csv"))
})
