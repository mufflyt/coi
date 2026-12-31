# Earlier contact with industry and timing. Ported from the locked study's tests.
settings <- build_settings(ready_made_drug("mirabegron", verbose = FALSE), study_rules(bootstrap_samples = 40))
second_records <- function(doctor_years, payments, contact = NULL) {
  if (is.null(contact)) contact <- toy_contact("nobody", 2017, 1)
  list(doctor_years = doctor_years, payment_months = payments, contact_years = contact,
       doctor_traits = tibble::tibble(npi = unique(doctor_years$npi),
         subspecialty = "General", gender = "F", region = "West"))
}
toy_contact <- function(npi, contact_year, n_contact, n_related = 0) tibble::tibble(
  npi = npi, contact_year = contact_year, n_contact = n_contact, n_related = n_related)
first_paid <- function(npi, payment_month) tibble::tibble(
  npi = npi, payment_month = as.Date(payment_month), n_payments = 1,
  n_drug = 1, n_related = 0, n_other = 0)

testthat::test_that("contact is read in the year before the payment year", {
  records <- second_records(
    dplyr::bind_rows(purrr::map(c("paid", "unpaid", "none"), toy_doctor_years)),
    first_paid("paid", "2018-03-01"),
    dplyr::bind_rows(toy_contact("paid", 2016:2018, c(9, 3, 8), c(1, 0, 1)),
                     toy_contact("unpaid", 2017, 4, 2)))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings) |>
    add_contact(records)
  testthat::expect_equal(nrow(stacked), 3)
  by_npi <- \(npi) as.list(stacked[stacked$npi == npi, ])
  testthat::expect_equal(by_npi("paid")$log_contact, log1p(3))
  testthat::expect_equal(by_npi("paid")$any_related, 0)
  testthat::expect_equal(by_npi("unpaid")$any_related, 1)
  testthat::expect_equal(c(by_npi("none")$any_contact, by_npi("none")$log_contact), c(0, 0))
  testthat::expect_setequal(keep_in_contact(stacked)$npi, c("paid", "unpaid"))
  # The earlier-trend check uses the same year's contact, so the same groups.
  earlier <- stack_comparisons(records, shift_to_earlier(yearly_comparisons(2018)),
                               settings) |> add_contact(records)
  testthat::expect_equal(earlier$log_contact, stacked$log_contact)
})

testthat::test_that("a doctor seen in two contact rows for one year is an error", {
  records <- second_records(toy_doctor_years("paid"), first_paid("paid", "2018-03-01"),
                            toy_contact(c("paid", "paid"), 2017, 1))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  testthat::expect_error(add_contact(stacked, records))
})

testthat::test_that("the contact adjustment removes a gap made by contact alone", {
  set.seed(6)
  n_doctors <- 8000
  stacked <- tibble::tibble(
    npi = as.character(seq_len(n_doctors)), comparison_id = "2018",
    n_contact = stats::rpois(n_doctors, stats::rexp(n_doctors, 0.3)),
    any_contact = as.numeric(.data$n_contact > 0), log_contact = log1p(.data$n_contact),
    any_related = stats::rbinom(n_doctors, 1, 0.1),
    paid = stats::runif(n_doctors) <
      stats::plogis(-2 + 0.8 * .data$log_contact + 0.5 * .data$any_related),
    before = 0,
    after = stats::rbinom(n_doctors, 1, 0.05 + 0.10 * .data$log_contact +
                            0.10 * .data$any_related),
    change = .data$after, subspecialty = "General", gender = "F", region = "West",
    log_class_claims = 1, log_total_claims = 1)
  weights <- rep(1, n_doctors)
  plain <- dplyr::select(stacked, -dplyr::any_of(contact_columns()))
  testthat::expect_gt(adjusted_difference(plain, weights), 0.035)
  testthat::expect_lt(abs(adjusted_difference(stacked, weights)), 0.025)
  in_contact <- keep_in_contact(stacked)
  testthat::expect_lt(abs(adjusted_difference(in_contact, rep(1, nrow(in_contact)))), 0.03)

  balance <- balance_contact(stacked, "Vesicare")
  testthat::expect_equal(nrow(balance), 3)
  testthat::expect_true(all(balance$difference_before > 0.1))
  testthat::expect_true(all(abs(balance$difference_added) < 0.05))
  # The plan's five factors don't vary here, so they can't help.
  testthat::expect_equal(balance$difference_plan, balance$difference_before,
                         tolerance = 1e-6)
  # Hiding: a share that stands for 1 to 10 doctors goes, with its differences.
  few <- hide_contact_balance(dplyr::mutate(balance, paid_count = c(500, 500, 4)))
  testthat::expect_equal(is.na(few$paid), c(FALSE, FALSE, TRUE))
  testthat::expect_equal(is.na(few$difference_added), c(FALSE, FALSE, TRUE))
})

testthat::test_that("the contact columns don't change the main analysis", {
  records <- simulate_study_records(500, 0.1, 9)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  testthat::expect_false(any(contact_columns() %in% colnames(build_design(main_stack))))
})

testthat::test_that("early means January to June, among paid doctors only", {
  paid_in <- c(jan = "2018-01-01", jun = "2018-06-01", jul = "2018-07-01",
               dec = "2018-12-01")
  records <- second_records(
    dplyr::bind_rows(purrr::map(c(names(paid_in), "never"), toy_doctor_years)),
    first_paid(names(paid_in), paid_in))
  timing <- stack_early_and_late(records, event_comparisons(settings, 0, 2018), settings)
  testthat::expect_setequal(timing$npi, names(paid_in))
  testthat::expect_setequal(timing$npi[timing$paid], c("jan", "jun"))
  # A payment before the clean period starts doesn't count, and a second payment
  # doesn't move the first.
  records$payment_months <- dplyr::bind_rows(records$payment_months,
                                             first_paid("dec", "2019-01-01"))
  testthat::expect_equal(stack_early_and_late(records, event_comparisons(settings, 0, 2018),
                                              settings)$paid, timing$paid)
})
