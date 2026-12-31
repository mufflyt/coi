# Addendum 5 on invented doctors. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 8))

# First payments through 2023 and prescribing through 2024. The chance to prescribe
# jumps by gain_early after a payment before 2022 and by gain_late after a later one.
late_records <- function(n_doctors, gain_early, gain_late, yearly_drift = 0,
                         random_seed = 5) {
  set.seed(random_seed)
  doctors <- tibble::tibble(
    npi = sprintf("1%09d", seq_len(n_doctors)),
    first_year = ifelse(seq_len(n_doctors) %% 2 == 0, sample(2015:2023, n_doctors, TRUE),
                        NA_integer_),
    taste = stats::runif(n_doctors))
  doctor_years <- tidyr::expand_grid(npi = doctors$npi, service_year = 2013:2024) |>
    dplyr::left_join(doctors, by = "npi") |>
    dplyr::mutate(
      gain = ifelse(.data$first_year >= 2022, gain_late, gain_early),
      chance = 0.3 + ifelse(is.na(.data$first_year), 0,
        yearly_drift * (.data$service_year - .data$first_year) +
          .data$gain * (.data$service_year > .data$first_year)),
      myrbetriq_claims = ifelse(.data$taste < .data$chance, 15, 0),
      total_claims = 300, bladder_claims = 20 + .data$myrbetriq_claims, state = "CO")
  list(doctor_years = dplyr::select(doctor_years, "npi", "service_year", "total_claims",
                                    "bladder_claims", "myrbetriq_claims", "state"),
       payment_months = doctors |>
         dplyr::filter(!is.na(.data$first_year)) |>
         dplyr::transmute(.data$npi,
           payment_month = as.Date(sprintf("%d-05-01", .data$first_year)),
           n_payments = 1, n_myrbetriq = 1, n_vesicare = 0, n_other = 0),
       doctor_traits = dplyr::transmute(doctors, .data$npi, subspecialty = "General",
                                        gender = "F", region = "West"))
}

testthat::test_that("only the last years move in the update's settings", {
  updated <- update_settings(study_settings())
  testthat::expect_equal(updated$payment_years, 2015:2023)
  testthat::expect_equal(updated$last_outcome_year, 2024)
  testthat::expect_equal(updated$data_years, 2013:2024)
  same <- setdiff(names(updated), c("payment_years", "last_outcome_year", "data_years"))
  testthat::expect_equal(updated[same], study_settings()[same])
  testthat::expect_equal(new_payment_years(), 2022:2023)
  # The plan's own settings aren't touched.
  testthat::expect_equal(study_settings()$payment_years, 2015:2021)
  testthat::expect_equal(long_payment_years(), 2017:2021)
})

testthat::test_that("the second lock passes on the same doctors and stops on any change", {
  records <- late_records(600, 0.2, 0.2)
  early_records <- records
  early_records$doctor_years <- dplyr::filter(records$doctor_years,
                                              .data$service_year <= 2022)
  early_records$payment_months <- dplyr::filter(records$payment_months,
                                                .data$payment_month < "2023-01-01")
  main_stack <- stack_comparisons(early_records, yearly_comparisons(2015:2021), settings)
  testthat::expect_true(confirm_second_lock(records, main_stack, settings))
  # The order of the rows doesn't matter.
  turned <- main_stack[rev(seq_len(nrow(main_stack))), ]
  testthat::expect_true(confirm_second_lock(records, turned, settings))
  changed <- records
  paid_npi <- main_stack$npi[main_stack$paid][1]
  theirs <- changed$doctor_years$npi == paid_npi
  changed$doctor_years$myrbetriq_claims[theirs] <-
    15 - changed$doctor_years$myrbetriq_claims[theirs]
  testthat::expect_error(confirm_second_lock(changed, main_stack, settings),
                         "Nothing more was run")
  gone <- records
  gone$doctor_years <- dplyr::filter(records$doctor_years, .data$npi != paid_npi)
  testthat::expect_error(confirm_second_lock(gone, main_stack, settings),
                         "Nothing more was run")
})

testthat::test_that("each part uses the payment years the addendum gives it", {
  records <- late_records(1000, 0.2, 0.2)
  estimates <- estimate_update(records, settings, 50, FALSE)
  testthat::expect_equal(nrow(estimates), 6)
  first_paid <- as.integer(format(records$payment_months$payment_month, "%Y"))
  row <- \(part_name, kind) dplyr::filter(estimates, .data$part == part_name,
                                          .data$estimate == kind)
  testthat::expect_equal(row("1. Updated main analysis", "Difference")$paid_doctors,
                         length(first_paid))
  testthat::expect_equal(row("2. New years alone", "Difference")$paid_doctors,
                         sum(first_paid %in% 2022:2023))
  testthat::expect_equal(row("1. Updated main analysis", "Difference")$difference, 0.2,
                         tolerance = 0.25)
  testthat::expect_equal(row("1. Updated main analysis", "Earlier trend")$difference, 0,
                         tolerance = 1e-6)
  # Later-paid doctors are fewer than all comparison doctors, and paid ones the same.
  later <- row("5. Later-paid comparison", "Difference")
  testthat::expect_equal(later$paid_doctors, length(first_paid))
  testthat::expect_true(later$comparison_doctors <
    row("1. Updated main analysis", "Difference")$comparison_doctors)
})

testthat::test_that("the new years are read alone, so an old gain can't show in them", {
  estimates <- estimate_update(late_records(1400, 0.4, 0), settings, 50, FALSE)
  difference_in <- \(part_name) estimates$difference[
    estimates$part == part_name & estimates$estimate == "Difference"]
  testthat::expect_true(difference_in("1. Updated main analysis") > 0.2)
  testthat::expect_true(abs(difference_in("2. New years alone")) < 1e-6)
})

testthat::test_that("the new years are read by the rules fixed in the addendum", {
  made_up <- \(paid_doctors, difference, low, high) tibble::tibble(
    paid_doctors = paid_doctors, difference = difference, low = low, high = high)
  flat <- made_up(300, 0.001, -0.02, 0.02)
  steep <- made_up(300, 0.04, 0.02, 0.06)
  testthat::expect_equal(read_new_years(made_up(40, NA, NA, NA), flat, 200),
                         "Too few doctors for an estimate.")
  same_way <- read_new_years(made_up(300, 0.1, 0.05, 0.15), flat, 200)
  testthat::expect_match(same_way, "This is an association")
  testthat::expect_match(same_way, "The new years point the same way\\.$")
  testthat::expect_match(read_new_years(made_up(120, 0.1, -0.05, 0.25), flat, 200),
    "^Pilot estimate only.*neither confirm nor rule out the earlier result\\.$")
  testthat::expect_match(read_new_years(made_up(300, -0.1, -0.15, -0.05), flat, 200),
                         "The new years point the other way\\.$")
  testthat::expect_match(read_new_years(made_up(300, 0.1, 0.05, 0.15), steep, 200),
                         "^Descriptive only")
  # A pilot estimate must not hide an earlier trend.
  testthat::expect_match(read_new_years(made_up(120, 0.1, 0.05, 0.15), steep, 200),
    "^Pilot estimate only.*already changing differently before the payment")
})

testthat::test_that("Part 3 takes 2023 payments, and the old part is unchanged", {
  records <- late_records(1000, 0.2, 0.2)
  updated <- estimate_long_trend(records, settings, 50, long_update_years())
  old <- estimate_long_trend(records, settings, 50)
  testthat::expect_equal(long_update_years(), 2017:2023)
  testthat::expect_true(updated$paid_doctors > old$paid_doctors)
  first_paid <- as.integer(format(records$payment_months$payment_month, "%Y"))
  testthat::expect_equal(old$paid_doctors, sum(first_paid %in% 2017:2021))
  testthat::expect_equal(updated$paid_doctors, sum(first_paid %in% 2017:2023))
  later_paid <- estimate_later_paid(records, settings, 50, long_update_years())
  testthat::expect_equal(later_paid$analysis[1], "First paid 2017 to 2023, main analysis")
  testthat::expect_equal(estimate_later_paid(records, settings, 50)$analysis[1],
                         "First paid 2017 to 2021, main analysis")
})

testthat::test_that("Part 4 reads the new files and its second version has seven full points", {
  comparisons <- event_comparisons(2016:2021, 3, last_year = 2024)
  testthat::expect_equal(comparisons$payment_year, 2016:2021)
  testthat::expect_equal(max(comparisons$outcome_year), 2024)
  testthat::expect_equal(event_comparisons(2016:2021, -3, last_year = 2024)$payment_year,
                         2016:2021)
  records <- late_records(1000, 0.2, 0.2)
  by_year <- estimate_trend_removed(records, settings, 50, update_versions(), 2024)
  testthat::expect_equal(unique(by_year$version),
    c("4a First payments from 2015 to 2023", "4b First payments from 2016 to 2021"))
  testthat::expect_equal(by_year$event_year, rep(-3:3, 2))
  testthat::expect_true(all(by_year$joint_low <= by_year$difference))
  old <- estimate_trend_removed(records, settings, 50)
  testthat::expect_match(old$version[1], "^3a All payment years")
})

testthat::test_that("hall of shame: no number gives away a group of 1 to 10 doctors", {
  testthat::expect_equal(hide_near_any(c(1150, 1135, 1128, 8), 1128),
    c("1150", "hidden, close to another group", "1128", "1 to 10"))
  testthat::expect_equal(hide_near_any(400, c(372, 395)), "hidden, close to another group")
  testthat::expect_equal(hide_near_any(c(NA, 20), 100), c(NA, "20"))
  estimates <- tibble::tibble(
    part = rep(c("1. Updated main analysis", "2. New years alone",
                 "5. Later-paid comparison"), each = 2),
    estimate = rep(c("Difference", "Earlier trend"), 3),
    paid_doctors = c(1135, 1135, 7, 7, 1135, 1135),
    comparison_doctors = c(3600, 3500, 2000, 1900, 900, 800),
    paid_before = 0.2, paid_after = 0.3, comparison_before = 0.1, comparison_after = 0.2,
    crude_difference = 0.1, difference = 0.1, low = 0, high = 0.2)
  main_groups <- list(paid = 1128, comparison = 3490, later_paid = 500,
                      paid_before = 196, paid_after = 366)
  hidden <- hide_update(estimates, main_groups)
  # Seven new doctors: neither that count nor the total that would reveal it.
  testthat::expect_equal(hidden$paid_doctors[3], "1 to 10")
  testthat::expect_equal(hidden$paid_doctors[1], "hidden, close to another group")
  # Shares only for Parts 1 and 2, sizes never for an earlier trend.
  testthat::expect_true(all(is.na(hidden$paid_before[c(2, 4, 5, 6)])))
  testthat::expect_true(all(is.na(hidden$paid_doctors[c(2, 4, 6)])))
  testthat::expect_true(all(is.na(hidden$comparison_doctors[c(2, 4, 6)])))
  testthat::expect_false("crude_difference" %in% names(hidden))
  # 60 new doctors, 8 of whom prescribed before: the total's share gives that away.
  estimates$paid_doctors <- c(1188, 1188, 60, 60, 1188, 1188)
  estimates$paid_before <- c((196 + 8) / 1188, 0, 8 / 60, 0, 0, 0)
  estimates$paid_after <- c((366 + 20) / 1188, 0, 20 / 60, 0, 0, 0)
  hidden <- hide_update(estimates, main_groups)
  testthat::expect_equal(hidden$paid_doctors[c(1, 3)], c("1188", "60"))
  testthat::expect_true(all(is.na(hidden$paid_before[c(1, 3)])))
  testthat::expect_equal(hidden$paid_after[c(1, 3)], c(386 / 1188, 20 / 60))
})

testthat::test_that("the long trend's size can't give away who dropped out", {
  long_trend <- list(paid_doctors = 425, comparison_doctors = 2700,
    points = tibble::tibble(event_year = -4:1, difference = 0.01),
    early_band = tibble::tibble(event_year = -4:-2, low = -0.1, high = 0.1),
    slope = tibble::tibble(yearly_change = 0.01, low = 0, high = 0.02))
  later_paid <- tibble::tibble(
    analysis = c("First paid 2017 to 2023, main analysis",
                 "First paid 2017 to 2023, earlier trend",
                 "Active in every year, main analysis"),
    paid_doctors = c(450, 450, 425), comparison_doctors = c(3500, 3400, 2700),
    paid_before = 0.2, paid_after = 0.3, comparison_before = 0.1, comparison_after = 0.2,
    crude_difference = 0.1, difference = 0.1, low = 0, high = 0.2)
  # 390 and 372 were reported before. 60 are new, and 53 of them stay: 7 drop out.
  earlier <- list(all = 390, active = 372, comparison = 2649)
  hidden <- summarise_long_update(long_trend, later_paid, earlier)
  active_rows <- startsWith(hidden$analysis, "Active in every year, ") &
    !grepl("joint band", hidden$analysis)
  testthat::expect_true(all(hidden$paid_doctors[active_rows] ==
                              "hidden, close to another group"))
  testthat::expect_equal(hidden$paid_doctors[1], "450")
  testthat::expect_true(is.na(hidden$paid_doctors[2]))
  testthat::expect_false(any(c("paid_before", "comparison_after") %in% names(hidden)))
  # With 23 dropping out, the size can be shown.
  long_trend$paid_doctors <- later_paid$paid_doctors[3] <- 409
  shown <- summarise_long_update(long_trend, later_paid, earlier)
  testthat::expect_equal(shown$paid_doctors[3], "409")
})
