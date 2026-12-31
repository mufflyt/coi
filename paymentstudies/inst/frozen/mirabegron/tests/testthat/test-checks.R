settings <- study_settings()

passing_records <- function() {
  list_npis <- sprintf("1%09d", 1:100)
  list(
    doctor_years = dplyr::bind_rows(purrr::map(list_npis,
      \(npi) toy_doctor_years(npi, prescribes_in = 2013:2022))),
    payment_months = tidyr::expand_grid(npi = list_npis[1:60], program_year = 2013:2022) |>
      dplyr::transmute(.data$npi, payment_month = as.Date(paste0(.data$program_year, "-09-01")),
                       n_payments = 1, n_myrbetriq = 1, n_vesicare = 1, n_other = 0),
    reference_doctors = tibble::tibble(npi = list_npis,
      vesicare_2019_files = rep(c(1, 0), c(50, 50))),
    link_summary = tibble::tibble(profiles = 100, linked = 95, conflicting = 0,
                                  repeated = 0))
}
failed <- function(records) {
  checks <- run_stop_checks(records, settings, verbose = FALSE)
  checks$check[!checks$passed]
}

testthat::test_that("good records pass every check", {
  testthat::expect_length(failed(passing_records()), 0)
})

testthat::test_that("hall of shame: the 2022 paid share stops the run", {
  records <- passing_records()
  records$payment_months <- dplyr::filter(records$payment_months,
    .data$npi %in% records$reference_doctors$npi[1:12])
  testthat::expect_true("Share paid" %in% failed(records))
  testthat::expect_error(stop_if_failed(run_stop_checks(records, settings, FALSE)),
                         "Share paid")
})

testthat::test_that("duplicates, weak links and lost doctors stop the run", {
  duplicated_years <- passing_records()
  duplicated_years$doctor_years <- dplyr::bind_rows(duplicated_years$doctor_years,
                                                    duplicated_years$doctor_years[1, ])
  testthat::expect_true("Duplicates" %in% failed(duplicated_years))
  weak_link <- passing_records()
  weak_link$link_summary$linked <- 78
  testthat::expect_true("Link" %in% failed(weak_link))
  lost_vesicare <- passing_records()
  lost_vesicare$payment_months$n_vesicare <- 0
  testthat::expect_true("Agreement" %in% failed(lost_vesicare))
  no_claims <- passing_records()
  no_claims$doctor_years$myrbetriq_claims[no_claims$doctor_years$service_year == 2016] <- 0
  testthat::expect_true("Both sides" %in% failed(no_claims))
})

testthat::test_that("small groups are hidden in the written tables", {
  counts <- tibble::tibble(paid_doctors = c(5, 11, 0), comparison_doctors = c(900, 10, 50))
  hidden <- hide_small_counts(counts, c("paid_doctors", "comparison_doctors"))
  testthat::expect_equal(hidden$paid_doctors, c("1 to 10", "11", "0"))
  testthat::expect_equal(hidden$comparison_doctors, c("900", "1 to 10", "50"))
})
