# Tests for Addendum 2 of December 26, 2026. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 40))
second_records <- function(doctor_years, payments, contact = NULL) {
  if (is.null(contact)) contact <- toy_contact("nobody", 2017, 1)
  list(doctor_years = doctor_years, payment_months = payments, contact_years = contact,
       doctor_traits = tibble::tibble(npi = unique(doctor_years$npi),
         subspecialty = "General", gender = "F", region = "West"))
}
toy_contact <- function(npi, contact_year, n_contact, n_vesicare = 0) tibble::tibble(
  npi = npi, contact_year = contact_year, n_contact = n_contact, n_vesicare = n_vesicare)
first_paid <- function(npi, payment_month) tibble::tibble(
  npi = npi, payment_month = as.Date(payment_month), n_payments = 1,
  n_myrbetriq = 1, n_vesicare = 0, n_other = 0)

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
  testthat::expect_equal(by_npi("paid")$any_vesicare, 0)
  testthat::expect_equal(by_npi("unpaid")$any_vesicare, 1)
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
    any_vesicare = stats::rbinom(n_doctors, 1, 0.1),
    paid = stats::runif(n_doctors) <
      stats::plogis(-2 + 0.8 * .data$log_contact + 0.5 * .data$any_vesicare),
    before = 0,
    after = stats::rbinom(n_doctors, 1, 0.05 + 0.10 * .data$log_contact +
                            0.10 * .data$any_vesicare),
    change = .data$after, subspecialty = "General", gender = "F", region = "West",
    log_bladder_claims = 1, log_total_claims = 1)
  weights <- rep(1, n_doctors)
  plain <- dplyr::select(stacked, -dplyr::any_of(contact_columns()))
  testthat::expect_gt(adjusted_difference(plain, weights), 0.035)
  testthat::expect_lt(abs(adjusted_difference(stacked, weights)), 0.025)
  in_contact <- keep_in_contact(stacked)
  testthat::expect_lt(abs(adjusted_difference(in_contact, rep(1, nrow(in_contact)))), 0.03)

  balance <- balance_contact(stacked)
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
  timing <- stack_early_and_late(records, event_comparisons(2018, 0), settings)
  testthat::expect_setequal(timing$npi, names(paid_in))
  testthat::expect_setequal(timing$npi[timing$paid], c("jan", "jun"))
  # A payment before the clean period starts doesn't count, and a second payment
  # doesn't move the first.
  records$payment_months <- dplyr::bind_rows(records$payment_months,
                                             first_paid("dec", "2019-01-01"))
  testthat::expect_equal(stack_early_and_late(records, event_comparisons(2018, 0),
                                              settings)$paid, timing$paid)
})

testthat::test_that("timing sees a rise that follows the payment, not a steady climb", {
  set.seed(8)
  n_doctors <- 6000
  doctors <- tibble::tibble(npi = sprintf("d%05d", seq_len(n_doctors)),
    first_year = sample(2015:2021, n_doctors, TRUE),
    first_month = sample(1:12, n_doctors, TRUE), taste = stats::runif(n_doctors))
  invent <- \(gain_a_month, climb_a_year) second_records(
    tidyr::expand_grid(npi = doctors$npi, service_year = 2013:2022) |>
      dplyr::left_join(doctors, by = "npi") |>
      dplyr::mutate(
        months_since = pmin(pmax((.data$service_year - .data$first_year) * 12 +
                                   12 - .data$first_month, 0), 12),
        chance = 0.1 + climb_a_year * (.data$service_year - 2013) +
          gain_a_month * .data$months_since,
        total_claims = 100, bladder_claims = 20, state = "CO",
        myrbetriq_claims = dplyr::if_else(.data$taste < .data$chance, 15, 0)),
    first_paid(doctors$npi, sprintf("%d-%02d-01", doctors$first_year,
                                    doctors$first_month)))
  gap_in <- \(records, comparisons) {
    timing <- stack_early_and_late(records, comparisons, settings)
    adjusted_difference(timing, rep(1, nrow(timing)))
  }
  follows <- invent(0.02, 0)
  # Six more months at 2 points a month.
  testthat::expect_equal(gap_in(follows, event_comparisons(2015:2021, 0)), 0.12,
                         tolerance = 0.2)
  testthat::expect_lt(abs(gap_in(follows, yearly_comparisons(2015:2021))), 0.03)
  climbs <- invent(0, 0.03)
  testthat::expect_lt(abs(gap_in(climbs, event_comparisons(2015:2021, 0))), 0.02)
})

testthat::test_that("a straight earlier trend is removed, and a break stays", {
  event_years <- c(-3, -2, 0, 1, 2, 3)
  straight <- 0.02 * (event_years + 1)
  broken <- straight + 0.05 * (event_years >= 0)
  together_of <- \(values) list(
    point = stats::setNames(values, event_years),
    draws = matrix(values, 5, 6, byrow = TRUE, dimnames = list(NULL, event_years)))
  flat <- remove_earlier_trend(together_of(straight))
  testthat::expect_equal(flat$yearly_drift, 0.02)
  testthat::expect_equal(flat$rows$difference_removed, rep(0, 7), tolerance = 1e-12)
  kept <- remove_earlier_trend(together_of(broken))
  testthat::expect_equal(kept$rows$difference_removed[kept$rows$event_year >= 0],
                         rep(0.05, 4))
  testthat::expect_equal(kept$rows$event_year, -3:3)
  testthat::expect_equal(kept$rows$difference[kept$rows$event_year == -1], 0)
})

testthat::test_that("the line's own uncertainty widens later years the most", {
  set.seed(3)
  event_years <- c(-3, -2, 0, 1, 2, 3)
  together <- list(point = stats::setNames(rep(0, 6), event_years),
    draws = matrix(stats::rnorm(6 * 4000, 0, 0.01), 4000, 6,
                   dimnames = list(NULL, event_years)))
  rows <- remove_earlier_trend(together)$rows
  widths <- (rows$high_removed - rows$low_removed)[rows$event_year >= 0]
  testthat::expect_true(all(diff(widths) > 0))
  testthat::expect_true(all((rows$high_removed - rows$low_removed >=
                               rows$high - rows$low - 0.003)[rows$event_year >= 0]))
})

testthat::test_that("the joint band holds every year at once about 95% of the time", {
  # Hall of shame: six separate 95% intervals all hold together far less often.
  set.seed(4)
  shared <- stats::rnorm(20000)
  draws <- vapply(1:6, \(year) 0.01 * year * (0.6 * shared + 0.8 * stats::rnorm(20000)),
                  numeric(20000))
  point <- rep(0, 6)
  band <- joint_band(point, draws)
  holds <- \(low, high) mean(apply(t(draws) >= low & t(draws) <= high, 2, all))
  testthat::expect_equal(holds(band$low, band$high), 0.95, tolerance = 0.005)
  separate <- apply(draws, 2, stats::quantile, c(0.025, 0.975))
  testthat::expect_lt(holds(separate[1, ], separate[2, ]), 0.85)
  testthat::expect_true(all(band$low < separate[1, ] & band$high > separate[2, ]))
  # Wider where a year is less certain, and centered on the estimate.
  testthat::expect_true(all(diff(band$high - band$low) > 0))
  shifted <- joint_band(point + 1, draws + 1)
  testthat::expect_equal(shifted$low, band$low + 1)
})

testthat::test_that("the joint band copes with too few draws and never moves an estimate", {
  two_draws <- joint_band(c(0, 0), matrix(c(0.1, -0.1, 0.2, -0.2), 2))
  testthat::expect_true(all(is.finite(c(two_draws$low, two_draws$high))))
  nothing <- joint_band(c(NA_real_, NA_real_), matrix(NA_real_, 2, 2))
  testthat::expect_true(all(is.na(c(nothing$low, nothing$high))))
  flat <- joint_band(c(1, 1), matrix(1, 5, 2))
  testthat::expect_equal(c(flat$low, flat$high), rep(1, 4))
  event_years <- c(-3, -2, 0, 1, 2, 3)
  set.seed(5)
  together <- list(point = stats::setNames(event_years / 100, event_years),
    draws = matrix(stats::rnorm(6 * 500, rep(event_years / 100, each = 500), 0.01), 500,
                   dimnames = list(NULL, event_years)))
  rows <- remove_earlier_trend(together)$rows
  testthat::expect_equal(rows$difference[rows$event_year != -1], event_years / 100)
  other <- rows$event_year != -1
  testthat::expect_true(all((rows$joint_low < rows$low & rows$joint_high > rows$high)[other]))
  testthat::expect_true(all((rows$joint_low_removed < rows$low_removed)[other]))
  testthat::expect_equal(unlist(rows[!other, c("joint_low", "joint_high_removed")],
                                use.names = FALSE), c(0, 0))
})

testthat::test_that("the fitted line is least squares through the year before", {
  # Hall of shame: fitting the two early points alone ignores the anchor at zero.
  together <- list(point = c(`-3` = -0.046, `-2` = -0.021, `0` = 0.055),
    draws = matrix(c(-0.046, -0.021, 0.055), 3, 3, byrow = TRUE,
                   dimnames = list(NULL, c("-3", "-2", "0"))))
  anchored <- stats::lm(gap ~ 0 + steps, data.frame(gap = c(-0.046, -0.021),
                                                    steps = c(-2, -1)))
  testthat::expect_equal(remove_earlier_trend(together)$yearly_drift,
                         unname(stats::coef(anchored)))
})

testthat::test_that("contact counts from the database: each payment once, never Myrbetriq", {
  skip_without_duckdb()
  settings$bootstrap_samples <- 2
  toy_files <- build_toy_files(
    dplyr::bind_rows(
      toy_payment("1000000001", c("2016-02-01", "2016-05-01"), "Osphena", "Vesicare"),
      toy_payment("1000000001", "2016-06-01", "Myrbetriq", "Vesicare"),
      toy_payment("1000000001", "2017-06-01", "Intrarosa"),
      toy_payment("1000000002", "2016-02-01", NA_character_),
      toy_payment("1000000002", "2016-03-01", "Toviaz")),
    toy_claim(rep(c("1000000001", "1000000002"), each = 10), rep(2013:2022, 2),
              "Oxybutynin Chloride"),
    tibble::tibble(npi = c("1000000001", "1000000002"), subspecialty = "Generalist",
                   gender = "Female", vesicare_2019_files = 0))
  connection <- connect_for_tests(c(payments = toy_files$payments, partd = toy_files$partd))
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
  sources <- describe_sources(connection, settings, FALSE)
  load_study_records(connection, sources, toy_files$reference, character(),
                     toy_class_path(), settings, NULL, FALSE)
  contact <- load_contact_years(connection, FALSE)
  testthat::expect_equal(contact$n_contact[contact$npi == "1000000001"], c(2, 1))
  testthat::expect_equal(contact$n_vesicare[contact$npi == "1000000001"], c(2, 0))
  # A payment that names no product isn't contact about a product.
  testthat::expect_equal(contact$n_contact[contact$npi == "1000000002"], 1)
  testthat::expect_equal(anyDuplicated(contact[c("npi", "contact_year")]), 0)
})
