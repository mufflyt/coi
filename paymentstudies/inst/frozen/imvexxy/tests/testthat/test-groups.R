# Who is compared with whom. Ported from the locked study's tests.
settings <- build_settings(ready_made_drug("mirabegron", verbose = FALSE), study_rules())

records_for <- function(doctor_years, payments) {
  list(doctor_years = doctor_years,
       payment_months = payments,
       doctor_traits = tibble::tibble(npi = unique(doctor_years$npi),
         subspecialty = "General", gender = "F", region = "West"))
}
paid_in <- function(npi, payment_month, n_drug = 1, n_other = 0) {
  tibble::tibble(npi = npi, payment_month = as.Date(payment_month), n_payments = 1,
                 n_drug = n_drug, n_related = 0, n_other = n_other)
}

testthat::test_that("the rules and mirabegron's years match plan version 1.0", {
  testthat::expect_equal(settings$payment_years, 2015:2021)
  testthat::expect_equal(settings$last_read_year, 2022)
  testthat::expect_equal(settings$years_with_claims, 2013:2022)
  testthat::expect_equal(settings$clean_months, as.Date(c("2013-08-01", "2014-12-01")))
  testthat::expect_equal(settings$bootstrap_samples, 1000)
  testthat::expect_equal(settings$random_seed, 20261225)
  testthat::expect_equal(settings$smallest_paid_group, 200)
  testthat::expect_equal(long_payment_years(settings), 2017:2021)
  testthat::expect_named(year_groups(2015:2021), c("2015", "2016", "2017", "2018 to 2021"))
})

testthat::test_that("a 2018 payment is read in 2019 against 2017", {
  comparisons <- yearly_comparisons(settings$payment_years)
  payment_2018 <- dplyr::filter(comparisons, .data$payment_year == 2018)
  testthat::expect_equal(payment_2018$base_year, 2017)
  testthat::expect_equal(payment_2018$outcome_year, 2019)
  testthat::expect_equal(max(comparisons$outcome_year), 2022)
})

testthat::test_that("change is outcome year minus base year, payment year ignored", {
  records <- records_for(
    dplyr::bind_rows(toy_doctor_years("paid", prescribes_in = c(2018, 2019)),
                     toy_doctor_years("unpaid")),
    paid_in("paid", "2018-03-01"))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  testthat::expect_equal(stacked$change[stacked$paid], 1)
  testthat::expect_equal(stacked$change[!stacked$paid], 0)
})

testthat::test_that("comparison doctors are unpaid through the outcome year", {
  records <- records_for(
    dplyr::bind_rows(purrr::map(c("a2018", "b2019", "c2020", "never"),
                                toy_doctor_years)),
    dplyr::bind_rows(paid_in("a2018", "2018-03-01"), paid_in("b2019", "2019-11-01"),
                     paid_in("c2020", "2020-01-01")))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  testthat::expect_equal(stacked$npi[stacked$paid], "a2018")
  testthat::expect_setequal(stacked$npi[!stacked$paid], c("c2020", "never"))
})

testthat::test_that("doctors paid in the clean period are on neither side", {
  records <- records_for(
    dplyr::bind_rows(purrr::map(c("early", "new", "never"), toy_doctor_years)),
    dplyr::bind_rows(paid_in("early", "2014-12-01"), paid_in("early", "2018-02-01"),
                     paid_in("new", "2018-02-01")))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  testthat::expect_setequal(stacked$npi, c("new", "never"))
})

testthat::test_that("doctors must be active in all three years", {
  records <- records_for(
    dplyr::bind_rows(toy_doctor_years("new"), toy_doctor_years("never"),
                     toy_doctor_years("retired", years = 2013:2018),
                     toy_doctor_years("gap", years = c(2013:2017, 2019:2022))),
    paid_in("new", "2018-02-01"))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  testthat::expect_setequal(stacked$npi, c("new", "never"))
  kept <- stack_comparisons(records, yearly_comparisons(2018), settings,
                            keep_stopped = TRUE)
  testthat::expect_setequal(kept$npi, c("new", "never", "retired"))
})

testthat::test_that("the study group needs a class drug row in 2013 or 2014", {
  no_class <- toy_doctor_years("none") |>
    dplyr::mutate(class_claims = dplyr::if_else(.data$service_year <= 2014, 0, 20))
  records <- records_for(dplyr::bind_rows(toy_doctor_years("new"),
                                          toy_doctor_years("never"), no_class),
                         paid_in("new", "2018-02-01"))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  testthat::expect_setequal(stacked$npi, c("new", "never"))
  everyone <- stack_comparisons(records, yearly_comparisons(2018), settings,
                                need_class_drug = FALSE)
  testthat::expect_setequal(everyone$npi, c("new", "never", "none"))
})

testthat::test_that("the twelve-month check uses quarter 1 and quarter 4 only", {
  comparisons <- twelve_month_comparisons(settings$payment_years)
  early <- dplyr::filter(comparisons, .data$payment_year == 2018,
                         .data$first_month == 1)
  late <- dplyr::filter(comparisons, .data$payment_year == 2018,
                        .data$first_month == 10)
  testthat::expect_equal(c(early$last_month, early$outcome_year), c(3, 2018))
  testthat::expect_equal(c(late$last_month, late$outcome_year), c(12, 2019))
  records <- records_for(
    dplyr::bind_rows(purrr::map(c("jan", "jun", "dec", "never"), toy_doctor_years)),
    dplyr::bind_rows(paid_in("jan", "2018-01-01"), paid_in("jun", "2018-06-01"),
                     paid_in("dec", "2018-12-01")))
  stacked <- stack_comparisons(
    records, dplyr::filter(comparisons, .data$payment_year == 2018), settings)
  testthat::expect_setequal(stacked$npi[stacked$paid], c("jan", "dec"))
})

testthat::test_that("the false test leaves out anyone paid about the drug", {
  records <- records_for(
    dplyr::bind_rows(purrr::map(c("other", "both", "never"), toy_doctor_years)),
    dplyr::bind_rows(paid_in("other", "2018-02-01", 0, 1),
                     paid_in("both", "2018-02-01", 1, 1)))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings,
                               exposure = "n_other")
  testthat::expect_equal(stacked$npi[stacked$paid], "other")
  testthat::expect_equal(stacked$npi[!stacked$paid], "never")
})

testthat::test_that("no doctor appears twice in one yearly group", {
  records <- simulate_study_records(300)
  stacked <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  testthat::expect_equal(anyDuplicated(stacked[c("npi", "comparison_id")]), 0)
  paid_rows <- dplyr::filter(stacked, .data$paid)
  testthat::expect_equal(anyDuplicated(paid_rows$npi), 0)
})

testthat::test_that("years outside the drug's life are never compared", {
  gemtesa <- build_settings(ready_made_drug("vibegron", last_year = 2024,
                                            verbose = FALSE), study_rules())
  testthat::expect_equal(event_comparisons(gemtesa, -2)$payment_year, 2022:2023)
  testthat::expect_equal(event_comparisons(gemtesa, -3)$payment_year, 2023)
  testthat::expect_equal(event_comparisons(gemtesa, 3)$payment_year, 2021)
  testthat::expect_length(long_payment_years(gemtesa), 0)
  testthat::expect_named(list_drift_comparisons(gemtesa),
                         c("main", "last_drift", "first_drift"))
  vesicare <- build_settings(ready_made_drug("solifenacin", verbose = FALSE),
                             study_rules())
  # Its generic came in 2019, so 2018 is the last year read around the payment.
  testthat::expect_equal(event_comparisons(vesicare, 3)$payment_year, 2015)
})

testthat::test_that("doctors paid about the related drug can be left out", {
  payments <- dplyr::bind_rows(paid_in("new", "2018-02-01"), paid_in("both", "2018-02-01"),
                               dplyr::mutate(paid_in("both", "2017-02-01", 0),
                                             n_related = 1))
  records <- records_for(dplyr::bind_rows(purrr::map(c("new", "both", "never"),
                                                     toy_doctor_years)), payments)
  kept <- stack_comparisons(records, yearly_comparisons(2018), settings,
                            leave_out_paid = "n_related")
  testthat::expect_setequal(kept$npi, c("new", "never"))
})
