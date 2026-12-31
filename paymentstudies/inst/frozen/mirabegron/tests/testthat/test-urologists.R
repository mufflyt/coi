# The urologist count on invented doctors. Written before the functions.
settings <- study_settings()

# Doctors with files for 2013 to 2024. first_paid is NA for a doctor never paid.
counting_records <- function(first_paid, bladder = TRUE, last_year = 2024) {
  doctors <- tibble::tibble(
    npi = sprintf("1%09d", seq_along(first_paid)), first_paid = first_paid,
    bladder = rep_len(bladder, length(first_paid)),
    last_year = rep_len(last_year, length(first_paid)))
  doctor_years <- tidyr::expand_grid(npi = doctors$npi, service_year = 2013:2024) |>
    dplyr::left_join(doctors, by = "npi") |>
    dplyr::filter(.data$service_year <= .data$last_year) |>
    dplyr::transmute(.data$npi, .data$service_year, total_claims = 300,
                     bladder_claims = ifelse(.data$bladder, 20, 0))
  list(doctor_years = doctor_years,
       payment_months = doctors |>
         dplyr::filter(!is.na(.data$first_paid)) |>
         dplyr::transmute(.data$npi,
           payment_month = as.Date(sprintf("%d-09-01", .data$first_paid)),
           n_payments = 1, n_myrbetriq = 1),
       doctor_traits = tibble::tibble(npi = doctors$npi, subspecialty = "Urology",
                                      gender = "Unknown", region = "All"))
}

counted_steps <- \(doctors) tibble::tibble(step = letters[1:9], doctors = doctors)

testthat::test_that("each step loses the right doctors", {
  records <- counting_records(
    first_paid = c(rep(2013, 30), rep(2014, 25), rep(2016, 40), rep(2023, 15),
                   rep(NA, 60), rep(NA, 20)),
    bladder = c(rep(TRUE, 170), rep(FALSE, 20)))
  counted <- count_doctors(records, settings)
  steps <- stats::setNames(counted$steps$doctors, counted$steps$step)
  testthat::expect_equal(unname(steps), c(190, 170, 55, 115, 40, 15, 60, 40, 75))
  testthat::expect_equal(names(steps)[3], "Paid about Myrbetriq by December 2014")
  testthat::expect_equal(counted$paid_through_2021, 40)
  testthat::expect_equal(counted$comparison_through_2021, 75)
  by_year <- counted$by_year
  testthat::expect_equal(by_year$payment_year, 2015:2023)
  testthat::expect_equal(by_year$paid_doctors, c(0, 40, rep(0, 6), 15))
  # Those first paid in 2016 are a comparison for nobody: the 2015 comparison must
  # stay unpaid through 2016. Those first paid in 2023 are one until 2021.
  testthat::expect_equal(by_year$comparison_doctors, c(rep(75, 7), 60, 60))
})

testthat::test_that("a doctor who stops isn't counted as newly paid and active", {
  records <- counting_records(c(rep(2016, 30), rep(NA, 50)),
                              last_year = c(rep(2016, 12), rep(2024, 68)))
  counted <- count_doctors(records, settings)
  testthat::expect_equal(counted$paid_through_2021, 18)
  testthat::expect_equal(counted$steps$doctors[5], 30)
})

testthat::test_that("the count never touches prescribing of the studied drug", {
  records <- counting_records(c(rep(2016, 30), rep(NA, 50)))
  testthat::expect_false("myrbetriq_claims" %in% names(records$doctor_years))
  counted <- count_doctors(records, settings)
  every_name <- c(names(counted$steps), names(counted$by_year))
  testthat::expect_setequal(every_name, c("step", "doctors", "payment_year",
                                          "paid_doctors", "comparison_doctors"))
  # The same count comes out whatever anybody prescribed.
  records$doctor_years$myrbetriq_claims <- 99
  testthat::expect_equal(count_doctors(records, settings), counted)
})

testthat::test_that("the counts match the main analysis's own group sizes", {
  records <- simulate_study_records(1500)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  records$doctor_years <- dplyr::filter(records$doctor_years, .data$service_year <= 2022)
  counted <- count_doctors(records, settings, payment_years = 2015:2021)
  testthat::expect_equal(counted$paid_through_2021,
                         dplyr::n_distinct(main_stack$npi[main_stack$paid]))
  testthat::expect_equal(counted$comparison_through_2021,
                         dplyr::n_distinct(main_stack$npi[!main_stack$paid]))
})

testthat::test_that("the count is read by the rule fixed before it ran", {
  testthat::expect_match(read_urologist_count(0.85, 900, 900),
                         "^Can't be used: too few")
  testthat::expect_match(read_urologist_count(0.95, 150, 900), "^Pilot at most")
  testthat::expect_match(read_urologist_count(0.95, 900, 150), "^Too few unpaid")
  testthat::expect_match(read_urologist_count(0.95, 200, 200), "^Enough doctors to plan")
  testthat::expect_match(read_urologist_count(NA, 900, 900), "^Can't be used")
})

testthat::test_that("hall of shame: small groups can't be read or worked out", {
  # One small year alone could be found from the total, so another year goes too.
  by_year <- tibble::tibble(payment_year = 2015:2023,
    paid_doctors = c(300, 200, 90, 40, 30, 20, 7, 25, 18),
    comparison_doctors = c(900, 800, 700, 600, 500, 400, 300, 200, 9))
  hidden <- hide_year_counts(by_year)
  testthat::expect_equal(hidden$paid_doctors[7], "hidden")
  testthat::expect_equal(hidden$paid_doctors[6], "hidden")
  testthat::expect_equal(hidden$paid_doctors[1:5], c("300", "200", "90", "40", "30"))
  testthat::expect_equal(hidden$paid_doctors[8:9], c("25", "18"))
  testthat::expect_equal(hidden$comparison_doctors[9], "1 to 10")
  # Two small years hide each other only if they add up to more than 10.
  by_year$paid_doctors[5:7] <- c(30, 3, 2)
  hidden <- hide_year_counts(by_year)
  testthat::expect_equal(hidden$paid_doctors[5:7], rep("hidden", 3))
  # In the pair of new years, one small year takes the other with it.
  by_year$paid_doctors <- c(300, 200, 90, 40, 30, 20, 15, 25, 4)
  hidden <- hide_year_counts(by_year)
  testthat::expect_equal(hidden$paid_doctors[7:9], c("15", "hidden", "hidden"))
  # A zero is shown, and nothing is hidden without a reason.
  by_year$paid_doctors <- c(300, 200, 90, 40, 30, 20, 15, 25, 0)
  testthat::expect_equal(hide_year_counts(by_year)$paid_doctors[9], "0")

})

testthat::test_that("hall of shame: a small step can't be found by subtraction", {
  all_steps <- counted_steps(c(900, 850, 400, 450, 200, 50, 200, 180, 240))
  testthat::expect_equal(hide_step_counts(all_steps)$doctors,
                         as.character(all_steps$doctors))
  # Six without a bladder drug: the second step would give them away.
  hidden <- hide_step_counts(counted_steps(c(856, 850, 400, 450, 200, 50, 200, 180, 240)))
  testthat::expect_equal(hidden$doctors[2], "hidden, close to another group")
  # Five first paid in 2022 to 2024 follow from the steps around them.
  hidden <- hide_step_counts(counted_steps(c(900, 850, 400, 450, 200, 5, 245, 180, 240)))
  testthat::expect_equal(hidden$doctors[5:7], c("hidden", "hidden", "245"))
  # Four who stopped practicing follow from steps 5 and 8.
  hidden <- hide_step_counts(counted_steps(c(900, 850, 400, 450, 200, 50, 200, 196, 240)))
  testthat::expect_equal(hidden$doctors[8], "hidden, close to another group")
  # Few paid early: the two steps that add up, and one of the three below, are hidden.
  hidden <- hide_step_counts(counted_steps(c(900, 850, 8, 842, 400, 50, 392, 350, 500)))
  testthat::expect_equal(hidden$doctors[3:4], c("hidden", "hidden"))
  testthat::expect_true(any(hidden$doctors[5:7] == "hidden"))
})
