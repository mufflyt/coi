# Addendum 3 on invented doctors with a known dose response.
settings <- study_settings()
settings$bootstrap_samples <- 60
bands_file <- testthat::test_path("..", "..", "inputs", "dollar_bands.csv")

invent_dose_doctors <- function(n_doctors = 1500, more_per_doubling = 2,
                                month_effect = 0, random_seed = 3) {
  set.seed(random_seed)
  month <- sample(1:12, n_doctors, TRUE)
  log_volume <- stats::rnorm(n_doctors)
  dollars <- round(2^(3.5 + 0.4 * log_volume - 0.08 * month +
                        stats::rnorm(n_doctors)), 2)
  # leaning can fall below zero. Claims can't, which flattens their slope.
  leaning <- 8 + more_per_doubling * (log2(pmax(dollars, 1)) - 3) + 2 * log_volume +
    month_effect * month + stats::rnorm(n_doctors, sd = 6)
  true_claims <- round(pmax(0, leaning))
  tibble::tibble(
    npi = sprintf("1%09d", seq_len(n_doctors)),
    comparison_id = as.character(sample(2015:2021, n_doctors, TRUE)),
    subspecialty = sample(c("General", "Urogynecology"), n_doctors, TRUE),
    gender = sample(c("F", "M"), n_doctors, TRUE),
    region = sample(c("South", "West"), n_doctors, TRUE),
    log_bladder_claims = log_volume, log_total_claims = stats::rnorm(n_doctors),
    seen_one_before = 0, seen_two_before = 0, seen_both_before = 0,
    log_claims_before = 0, first_payment_month = month, dollars = dollars,
    n_payments = pmax(1, stats::rpois(n_doctors, dollars / 15)),
    log_dollars = log2(pmax(dollars, 1)), log_payments = log2(.data$n_payments),
    leaning = leaning, true_claims = true_claims,
    myrbetriq_after = dplyr::if_else(true_claims <= 10, 0, true_claims),
    myrbetriq_one_before = 0, myrbetriq_two_before = 0,
    nitrofurantoin_after = stats::rpois(n_doctors, 12),
    nitrofurantoin_one_before = stats::rpois(n_doctors, 12),
    other_bladder_after = stats::rpois(n_doctors, 30),
    other_bladder_one_before = stats::rpois(n_doctors, 30),
    paid_again = stats::runif(n_doctors) < 0.4)
}

testthat::test_that("the slope recovers a known rise and none when there is none", {
  rising <- invent_dose_doctors()
  slope_for <- \(doctors, claims) estimate_slopes(
    doctors, "log_dollars", cbind(claims = claims), settings)
  found <- slope_for(rising, rising$leaning)
  testthat::expect_equal(found$estimate, 2, tolerance = 0.25)
  testthat::expect_true(found$low < 2 && found$high > 2 && found$low > 0)
  flat <- invent_dose_doctors(more_per_doubling = 0)
  none <- slope_for(flat, flat$leaning)
  testthat::expect_true(none$low < 0 && none$high > 0)
})

testthat::test_that("the slope matches lm() and holds the first payment's month constant", {
  doctors <- invent_dose_doctors(month_effect = 1.5)
  found <- estimate_slopes(doctors, "log_dollars",
                           cbind(claims = doctors$leaning), settings)
  by_lm <- stats::lm(leaning ~ log_dollars + first_payment_month + comparison_id +
                       subspecialty + gender + region + log_bladder_claims +
                       log_total_claims, doctors)
  testthat::expect_equal(found$estimate, unname(stats::coef(by_lm)["log_dollars"]))
  without_month <- stats::lm(leaning ~ log_dollars + log_bladder_claims, doctors)
  testthat::expect_true(abs(found$estimate - 2) <
                          abs(stats::coef(without_month)["log_dollars"] - 2))
})

testthat::test_that("the widest limits hold for any way of filling hidden counts", {
  doctors <- invent_dose_doctors(400)
  hidden <- doctors$myrbetriq_after == 0
  design <- build_dose_design(doctors)
  ones <- rep(1, nrow(doctors))
  left_over <- unexplained_dose(doctors$log_dollars, design, ones)
  slopes <- slope_of(left_over, ones, claims_outcomes(doctors$myrbetriq_after),
                     hidden, doctors$myrbetriq_after)
  set.seed(1)
  filled <- replicate(200, {
    claims <- doctors$myrbetriq_after
    claims[hidden] <- sample(0:10, sum(hidden), TRUE)
    slope_of(left_over, ones, cbind(claims))
  })
  testthat::expect_true(all(filled > slopes["lowest"] & filled < slopes["highest"]))
  true_slope <- slope_of(left_over, ones, cbind(doctors$true_claims))
  testthat::expect_true(true_slope >= slopes["lowest"] &&
                          true_slope <= slopes["highest"])
  # The limits are reached, not only safe.
  worst <- ifelse(hidden & left_over > 0, 10, doctors$myrbetriq_after)
  testthat::expect_equal(unname(slope_of(left_over, ones, cbind(worst))),
                         unname(slopes["highest"]))
  # Between them lie the two fixed readings.
  testthat::expect_true(all(slopes[1:2] >= slopes["lowest"] &
                              slopes[1:2] <= slopes["highest"]))
})

testthat::test_that("with nothing hidden the widest limits close up", {
  doctors <- invent_dose_doctors(300)
  claims <- doctors$true_claims + 11
  found <- estimate_slopes(doctors, "log_dollars", claims_outcomes(claims), settings,
                           hidden = claims == 0, visible = claims)
  widest <- found[found$outcome == "Claims, widest limits for hidden counts", ]
  testthat::expect_equal(widest$lowest_estimate, found$estimate[1])
  testthat::expect_equal(widest$highest_estimate, found$estimate[1])
})

testthat::test_that("dollar bands follow the Docs for Dollars cut points", {
  band <- band_dollars(c(0.5, 25, 25.01, 50, 50.01, 100, 100.01, 26000), bands_file)
  testthat::expect_equal(as.integer(band), c(1, 1, 2, 2, 3, 3, 4, 4))
  testthat::expect_equal(levels(band), c("$25 or less", "more than $25 to $50",
                                         "more than $50 to $100", "more than $100"))
  testthat::expect_equal(as.character(band_payments(c(1, 2, 3, 40))),
                         c("one", "two", "three or more", "three or more"))
})

testthat::test_that("a band with too few doctors joins the one below it", {
  doses <- factor(rep(c("a", "b", "c", "d"), c(100, 60, 30, 25)),
                  levels = c("a", "b", "c", "d"))
  joined <- join_small_bands(doses, 50)
  testthat::expect_equal(levels(joined), c("a", "b", "c, or d"))
  testthat::expect_equal(as.numeric(table(joined[as.character(doses)])),
                         c(100, 60, 55))
  small_first <- join_small_bands(factor(rep(c("a", "b"), c(10, 90))), 50)
  testthat::expect_equal(levels(small_first), "a, or b")
  testthat::expect_equal(levels(join_small_bands(doses, 1)), c("a", "b", "c", "d"))
})

testthat::test_that("bands rise with the dose and start at zero", {
  doctors <- invent_dose_doctors()
  dollar_band <- band_dollars(doctors$dollars, bands_file)
  joined <- join_small_bands(dollar_band, 50)
  bands <- compare_bands(doctors, unname(joined[as.character(dollar_band)]), settings)
  testthat::expect_true(all(bands$doctors >= 50))
  testthat::expect_equal(sum(bands$doctors), nrow(doctors))
  testthat::expect_equal(bands$more_claims_hidden_0[1], 0)
  testthat::expect_true(all(diff(bands$more_claims_hidden_0) > 0))
  testthat::expect_true(all(bands$low_claims_hidden_0 <= bands$more_claims_hidden_0 &
                              bands$high_claims_hidden_0 >= bands$more_claims_hidden_0))
  one_band <- compare_bands(doctors, factor(rep("all", nrow(doctors))), settings)
  testthat::expect_equal(nrow(one_band), 1)
})

testthat::test_that("hall of shame: one hidden share is never given away by the total", {
  bands <- tibble::tibble(band = c("a", "b", "c"), doctors = c(500, 100, 60),
    seen_year_before = 0, paid_again_next_year = c(0.5, 0.5, 0.5),
    share_at_least_11 = c(0.2, 0.25, 0.1), mean_claims_hidden_0 = c(5, 6, 2),
    mean_claims_hidden_10 = c(9, 9, 8))
  hidden <- hide_band_shares(bands)
  testthat::expect_equal(is.na(hidden$share_at_least_11), c(FALSE, TRUE, TRUE))
  testthat::expect_equal(is.na(hidden$mean_claims_hidden_0), c(FALSE, TRUE, TRUE))
  testthat::expect_false(anyNA(hidden$paid_again_next_year))
  testthat::expect_equal(hidden$seen_year_before, c(0, 0, 0))
  counts <- hide_dose_counts(tibble::tibble(dose = "Dollars", group = "g",
                                            doctors = c(893, 893, 888)))
  testthat::expect_equal(counts$doctors, c("893", "893", "hidden"))
})

testthat::test_that("the reading rule gives each of its answers", {
  make_slopes <- \(lead_low, lead_high, as_ten = 1, eleven = 0.03, trend_low = -1,
                   nitrofurantoin_low = -1) tibble::tribble(
    ~group, ~part, ~outcome, ~estimate, ~low, ~high,
    dose_group_names()[1], "For each doubling", "Claims, hidden counts as 0",
      (lead_low + lead_high) / 2, lead_low, lead_high,
    dose_group_names()[1], "For each doubling", "Claims, hidden counts as 10",
      as_ten, 0, 2,
    dose_group_names()[1], "For each doubling", "At least 11 claims", eleven, 0, 1,
    dose_group_names()[1], "For each doubling",
      "Claims, widest limits for hidden counts", NA, -3, 4,
    dose_group_names()[2], "Check: earlier trend", "Claims, hidden counts as 0", 0,
      trend_low, 2,
    dose_group_names()[1], "Check: other drugs", "Nitrofurantoin claims", 0,
      nitrofurantoin_low, 2) |> dplyr::mutate(dose = "Dollars")
  make_bands <- \(steps) tibble::tibble(dose = "Dollars",
                                        group = dose_group_names()[1],
                                        more_claims_hidden_0 = steps)
  answer <- \(...) utils::tail(read_dose_answer(...)$reading, 1)
  rising <- make_bands(c(0, 1, 2, 3))
  testthat::expect_equal(answer(make_slopes(0.5, 2), rising),
                         "consistent with a dose response")
  testthat::expect_equal(answer(make_slopes(-0.5, 2), rising), "no clear dose response")
  testthat::expect_equal(answer(make_slopes(0.5, 2), make_bands(c(0, 2, 1, 3))), "mixed")
  testthat::expect_equal(answer(make_slopes(0.5, 2), make_bands(0)), "mixed")
  testthat::expect_equal(answer(make_slopes(0.5, 2, as_ten = -0.1), rising), "mixed")
  testthat::expect_equal(answer(make_slopes(0.5, 2, trend_low = 0.1), rising), "mixed")
  testthat::expect_equal(answer(make_slopes(0.5, 2, nitrofurantoin_low = 0.1), rising),
                         "mixed")
  testthat::expect_equal(answer(make_slopes(-2, -0.5), rising), "mixed")
  testthat::expect_equal(read_dose_answer(make_slopes(0.5, 2), rising)$reading[5], "no")
})
