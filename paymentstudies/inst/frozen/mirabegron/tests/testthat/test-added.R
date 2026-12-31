# Tests for Addendum 1 of December 26, 2026. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 40))
records_for_added <- function(doctor_years, payments) {
  list(doctor_years = doctor_years, payment_months = payments,
       doctor_traits = tibble::tibble(npi = unique(doctor_years$npi),
         subspecialty = "General", gender = "F", region = "West"))
}
paid_on <- function(npi, payment_month) tibble::tibble(
  npi = npi, payment_month = as.Date(payment_month), n_payments = 1,
  n_myrbetriq = 1, n_vesicare = 0, n_other = 0)
main_stack_of <- function(records) stack_comparisons(
  records, yearly_comparisons(2015:2021), settings)

testthat::test_that("event years keep only payment years the files can show", {
  testthat::expect_equal(event_comparisons(2015:2021, -3)$payment_year, 2016:2021)
  testthat::expect_equal(event_comparisons(2015:2021, -2)$payment_year, 2015:2021)
  testthat::expect_equal(event_comparisons(2015:2021, 2)$payment_year, 2015:2020)
  testthat::expect_equal(event_comparisons(2015:2021, 3)$payment_year, 2015:2019)
  three_after <- event_comparisons(2018, 3)
  testthat::expect_equal(three_after$unpaid_through, 2021)
  testthat::expect_equal(c(three_after$active_from, three_after$active_through),
                         c(2017, 2021))
  three_before <- event_comparisons(2018, -3)
  testthat::expect_equal(c(three_before$base_year, three_before$outcome_year), c(2017, 2015))
  testthat::expect_equal(c(three_before$active_from, three_before$active_through),
                         c(2015, 2019))
  testthat::expect_equal(as.data.frame(event_comparisons(2015:2021, 1)),
                         as.data.frame(yearly_comparisons(2015:2021)))
})

testthat::test_that("two years before is the earlier trend with its sign turned", {
  records <- simulate_study_records(600, 0.1, 4)
  earlier <- stack_comparisons(records, yearly_comparisons(2015:2021, -2, -1), settings)
  turned <- stack_comparisons(records, event_comparisons(2015:2021, -2), settings)
  testthat::expect_equal(adjusted_difference(turned, rep(1, nrow(turned))),
                         -adjusted_difference(earlier, rep(1, nrow(earlier))),
                         tolerance = 1e-8)
})

testthat::test_that("only later-paid doctors stay as comparisons when asked", {
  records <- records_for_added(
    dplyr::bind_rows(purrr::map(c("a2018", "c2021", "never"), toy_doctor_years)),
    dplyr::bind_rows(paid_on("a2018", "2018-03-01"), paid_on("c2021", "2021-01-01")))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings)
  later <- keep_later_paid(stacked, records, settings)
  testthat::expect_setequal(later$npi, c("a2018", "c2021"))
  testthat::expect_equal(later$npi[!later$paid], "c2021")
})

testthat::test_that("history is read one and two years before the payment", {
  records <- records_for_added(
    dplyr::bind_rows(toy_doctor_years("paid", prescribes_in = c(2016, 2019)),
                     toy_doctor_years("unpaid", prescribes_in = 2017),
                     toy_doctor_years("late start", years = 2017:2022) |>
                       dplyr::bind_rows(toy_doctor_years("late start", years = 2013:2014))),
    paid_on("paid", "2018-03-01"))
  with_history <- stack_comparisons(records, yearly_comparisons(2018), settings) |>
    add_history(records)
  testthat::expect_setequal(with_history$npi, c("paid", "unpaid"))
  paid_row <- dplyr::filter(with_history, .data$paid)
  testthat::expect_equal(c(paid_row$seen_one_before, paid_row$seen_two_before), c(0, 1))
  unpaid_row <- dplyr::filter(with_history, !.data$paid)
  testthat::expect_equal(unpaid_row$log_claims_before, log1p(15))
  testthat::expect_true(all(c("seen_one_before", "seen_two_before") %in%
    colnames(build_design(dplyr::bind_rows(with_history, with_history)))))
  testthat::expect_equal(nrow(keep_new_starters(with_history)), 0)
})

testthat::test_that("the history adjustment removes a gap made by history alone", {
  # Paid doctors are chosen for not prescribing before, and nothing follows the
  # payment. The change score alone shows a gap from settling back to normal.
  set.seed(5)
  n_doctors <- 6000
  stacked <- tibble::tibble(
    npi = as.character(seq_len(n_doctors)), comparison_id = "2018",
    seen_two_before = stats::rbinom(n_doctors, 1, 0.3),
    seen_one_before = stats::rbinom(n_doctors, 1, 0.1 + 0.4 * .data$seen_two_before),
    paid = stats::runif(n_doctors) < ifelse(.data$seen_one_before == 1, 0.1, 0.4),
    after = stats::rbinom(n_doctors, 1, 0.1 + 0.3 * .data$seen_one_before),
    before = .data$seen_one_before, change = .data$after - .data$before,
    log_claims_before = .data$seen_one_before * 3, subspecialty = "General",
    gender = "F", region = "West", log_bladder_claims = 1, log_total_claims = 1)
  weights <- rep(1, n_doctors)
  without <- dplyr::select(stacked, -"seen_one_before", -"seen_two_before",
                           -"log_claims_before")
  testthat::expect_gt(abs(adjusted_difference(without, weights)), 0.05)
  testthat::expect_lt(abs(adjusted_difference(stacked, weights)), 0.025)
})

testthat::test_that("a higher cutoff and other outcomes read the right column", {
  doctor_years <- toy_doctor_years("paid", prescribes_in = 2019) |>
    dplyr::mutate(myrbetriq_claims = dplyr::if_else(.data$service_year == 2019, 30, 0),
                  bladder_claims = .data$myrbetriq_claims +
                    dplyr::if_else(.data$service_year >= 2019, 0, 20),
                  nitrofurantoin_claims = dplyr::if_else(.data$service_year == 2019, 12, 0))
  testthat::expect_equal(which(claims_at_least(25)(doctor_years)), 7)
  testthat::expect_equal(sum(claims_at_least(50)(doctor_years)), 0)
  testthat::expect_equal(sum(sees_other_bladder_drug(doctor_years)), 6)
  testthat::expect_equal(which(sees_nitrofurantoin(doctor_years)), 7)
})

testthat::test_that("the default outcome gives exactly the main analysis", {
  records <- simulate_study_records(500, 0.1, 9)
  testthat::expect_equal(
    main_stack_of(records),
    stack_comparisons(records, yearly_comparisons(2015:2021), settings,
                      measure = sees_myrbetriq))
})

testthat::test_that("share of the class handles hidden and empty counts", {
  doctor_years <- tibble::tibble(myrbetriq_claims = c(20, 0, 0), bladder_claims = c(40, 30, 0))
  testthat::expect_equal(share_of_class(0)(doctor_years), c(0.5, 0, NA))
  testthat::expect_equal(share_of_class(10)(doctor_years), c(0.5, 0.25, NA))
  records <- records_for_added(
    dplyr::bind_rows(toy_doctor_years("paid", prescribes_in = 2019),
                     toy_doctor_years("unpaid"),
                     dplyr::mutate(toy_doctor_years("no class"), bladder_claims =
                       dplyr::if_else(.data$service_year == 2019, 0, 20))),
    paid_on("paid", "2018-03-01"))
  stacked <- stack_comparisons(records, yearly_comparisons(2018), settings,
                               measure = share_of_class(0))
  testthat::expect_setequal(stacked$npi, c("paid", "unpaid"))
  testthat::expect_equal(stacked$change[stacked$paid], 0.75)
})

testthat::test_that("the earlier trend moves with each sensitivity analysis", {
  shifted <- shift_to_earlier(twelve_month_comparisons(2018))
  testthat::expect_equal(shifted$base_year, c(2016, 2016))
  testthat::expect_equal(shifted$outcome_year, c(2017, 2017))
  testthat::expect_equal(shifted$active_from, c(2016, 2016))
  testthat::expect_equal(shifted$first_month, c(10, 1))
  testthat::expect_equal(as.data.frame(shift_to_earlier(yearly_comparisons(2015:2021))),
                         as.data.frame(yearly_comparisons(2015:2021, -2, -1)))
})

testthat::test_that("quarters join where values tie", {
  testthat::expect_equal(nlevels(cut_into_quarters(1:100)), 4)
  tied <- cut_into_quarters(c(rep(1, 60), rep(2, 20), 3:22))
  testthat::expect_equal(nlevels(tied), 3)
  testthat::expect_equal(sum(is.na(tied)), 0)
  testthat::expect_match(levels(tied)[1], "^up to")
  testthat::expect_equal(nlevels(cut_into_quarters(rep(5, 20))), 1)
})

testthat::test_that("drift bounds widen, and find where the result gives way", {
  set.seed(2)
  together <- list(point = c(main = 0.10, last_drift = 0.02, first_drift = -0.01),
    draws = cbind(main = stats::rnorm(4000, 0.10, 0.01),
                  last_drift = stats::rnorm(4000, 0.02, 0.002),
                  first_drift = stats::rnorm(4000, -0.01, 0.002)))
  bounds <- bound_drift(together, c(0, 1, 2))
  main_row <- dplyr::filter(bounds, .data$drift_size == 0)
  testthat::expect_equal(c(main_row$low, main_row$high), c(0.08, 0.12), tolerance = 0.03)
  one <- dplyr::filter(bounds, .data$drift_size == 1)
  testthat::expect_equal(c(one$smallest, one$largest), c(0.06, 0.14), tolerance = 1e-8)
  testthat::expect_true(one$low < one$smallest && one$high > one$largest)
  breaking <- dplyr::filter(bounds, .data$assumption == "Smallest drift that reaches zero")
  testthat::expect_gt(breaking$drift_size, 1.5)
  testthat::expect_lt(breaking$drift_size, 2.5)
  continued <- dplyr::filter(bounds, .data$assumption == "Last yearly drift continues")
  testthat::expect_equal(continued$smallest, 0.06, tolerance = 1e-8)
})

testthat::test_that("bounds say so when zero is inside from the start", {
  together <- list(point = c(main = 0, last_drift = 0.01, first_drift = 0.01),
    draws = cbind(main = seq(-0.1, 0.1, length.out = 200), last_drift = 0.01,
                  first_drift = 0.01))
  bounds <- bound_drift(together, 1)
  testthat::expect_equal(
    bounds$drift_size[bounds$assumption == "Smallest drift that reaches zero"], 0)
})

testthat::test_that("one draw of doctors is shared by every stack", {
  records <- simulate_study_records(500, 0.1, 2)
  main_stack <- main_stack_of(records)
  together <- estimate_together(list(a = main_stack, b = main_stack), settings)
  testthat::expect_equal(together$draws[, "a"], together$draws[, "b"])
  testthat::expect_equal(together$point[["a"]],
                         adjusted_difference(main_stack, rep(1, nrow(main_stack))))
})

testthat::test_that("small groups get a count and no estimate", {
  stacked <- main_stack_of(simulate_study_records(400, 0.1, 2))
  few <- stacked[!stacked$paid | cumsum(stacked$paid) <= 20, ]
  row <- estimate_if_enough(few, "few", settings, FALSE)
  testthat::expect_equal(row$paid_doctors, 20)
  testthat::expect_true(all(is.na(row[c("paid_before", "difference", "low", "high")])))
  testthat::expect_false(is.na(estimate_if_enough(stacked, "all", settings,
                                                  FALSE)$difference))
})

testthat::test_that("a share that stands for 1 to 10 doctors is hidden", {
  row <- tibble::tibble(paid_doctors = 100, comparison_doctors = 1000, paid_before = 0.05,
                        paid_after = 0.30, comparison_before = 0, comparison_after = 0.2)
  hidden <- hide_small_shares(row)
  testthat::expect_true(is.na(hidden$paid_before))
  testthat::expect_equal(hidden$paid_after, 0.30)
  testthat::expect_equal(hidden$comparison_before, 0)
})

testthat::test_that("Table 1 weights balance what the adjustment uses", {
  records <- simulate_study_records(3000, 0.1, 8)
  table_1 <- build_table_1(main_stack_of(records), records, settings)
  claims_row <- dplyr::filter(table_1, .data$characteristic == "Bladder drug claims, median")
  testthat::expect_gt(claims_row$difference_before, 0.3)
  testthat::expect_lt(abs(claims_row$difference_after), 0.05)
  gender_rows <- dplyr::filter(table_1, stringr::str_detect(.data$characteristic, "^Gender"))
  testthat::expect_equal(sum(gender_rows$paid), 1, tolerance = 1e-8)
  testthat::expect_true(all(abs(table_1$difference_after) < 0.1))
})

testthat::test_that("relative size is after divided by expected after", {
  stacked <- main_stack_of(simulate_study_records(1500, 0.15, 3))
  relative <- relative_size(stacked, settings)
  difference <- adjusted_difference(stacked, rep(1, nrow(stacked)))
  after <- mean(stacked$after[stacked$paid])
  testthat::expect_equal(relative$ratio, after / (after - difference))
  testthat::expect_true(relative$low < relative$ratio && relative$ratio < relative$high)
})

testthat::test_that("the lock on the main result stops a run that differs", {
  locked_file <- tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(analysis = "Main analysis", paid_doctors = "1128",
    comparison_doctors = "3490", difference = 0.1027415583009616), locked_file)
  same <- tibble::tibble(paid_doctors = 1128, comparison_doctors = 3490,
                         difference = 0.1027415583009616)
  testthat::expect_true(confirm_main_result(same, locked_file))
  testthat::expect_error(
    confirm_main_result(dplyr::mutate(same, difference = 0.1028), locked_file), "differs")
  testthat::expect_error(
    confirm_main_result(dplyr::mutate(same, paid_doctors = 1127), locked_file), "differs")
})

testthat::test_that("later-paid comparisons and separate years find a known answer", {
  gaps <- purrr::map(1:4, \(random_seed) {
    records <- simulate_study_records(4000, 0.10, random_seed)
    main_stack <- main_stack_of(records)
    later <- keep_later_paid(main_stack, records, settings)
    year_stacks <- purrr::map(year_groups(), \(years_kept)
      main_stack[main_stack$comparison_id %in% years_kept, ])
    c(later = adjusted_difference(later, rep(1, nrow(later))),
      years = average_payment_years(year_stacks, settings)$difference)
  }) |> purrr::reduce(`+`) / 4
  testthat::expect_lt(abs(gaps[["later"]] - 0.10), 0.025)
  testthat::expect_lt(abs(gaps[["years"]] - 0.10), 0.015)
})

testthat::test_that("hall of shame: rounding noise isn't read as a difference", {
  # On December 26, 2026 a Mac gave a trait that was the same for every invented
  # doctor a standardized difference of -1.58. The spread was rounding noise of
  # about 1e-15, not exactly zero, so noise was divided by noise.
  is_paid <- rep(c(TRUE, FALSE), each = 50)
  even_weights <- rep(1, 100)
  noisy <- log1p(300) + ifelse(is_paid, 1, 3) * .Machine$double.eps * (1:100 %% 7)
  testthat::expect_gt(length(unique(noisy)), 1)
  testthat::expect_equal(standardized_gap(noisy, is_paid, even_weights, even_weights), 0)
  real_gap <- standardized_gap(c(rep(0:1, 25), rep(1:2, 25)), is_paid, even_weights,
                               even_weights)
  testthat::expect_equal(real_gap, -2)
})

testthat::test_that("doctors with no 2013 or 2014 row are counted for each version", {
  # The plan gives such a doctor zero early claims. That can happen only in the
  # version with all active OBGYNs, since the main group needs an early bladder drug.
  records <- records_for_added(
    dplyr::bind_rows(purrr::map(c("paid", "unpaid"), toy_doctor_years),
                     toy_doctor_years("newcomer", years = 2015:2022)),
    paid_on("paid", "2018-03-01"))
  counted <- count_missing_early(records, settings)
  testthat::expect_equal(counted$doctors, c(2, 3))
  testthat::expect_equal(counted$no_early_row, c(0, 1))
})
