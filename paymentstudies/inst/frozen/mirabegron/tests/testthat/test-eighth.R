# Addendum 8 on invented doctors. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 8))
complete_districts <- readr::read_csv(
  testthat::test_path("..", "..", "inputs", "acog_districts_complete.csv"),
  show_col_types = FALSE) |>
  dplyr::transmute(state = .data$State_Abbreviations,
                   district = .data$ACOG_District_of_medical_school)

# Doctors whose claims are drawn whole, then hidden at 10 or fewer. A payment multiplies
# the expected claims of the next year by true_ratio.
eighth_records <- function(n_doctors = 1500, true_ratio = 1, random_seed = 4,
                           dispersion = 0.6) {
  records <- simulate_study_records(n_doctors, true_gain = 0, random_seed = random_seed)
  npis <- records$doctor_traits$npi
  set.seed(random_seed + 100)
  usual <- stats::setNames(exp(stats::rnorm(n_doctors, 1.6, 0.5)), npis)
  first_year <- stats::setNames(
    as.integer(format(records$payment_months$payment_month, "%Y")),
    records$payment_months$npi)
  years <- records$doctor_years
  paid_before <- years$service_year > first_year[years$npi]
  expected <- usual[years$npi] * ifelse(paid_before %in% TRUE, true_ratio, 1)
  claims <- stats::rnbinom(nrow(years), size = dispersion, mu = expected)
  records$doctor_years$myrbetriq_claims <- ifelse(claims <= 10, 0, claims)
  # Bladder drug claims stay as they were. Adding the invented Myrbetriq claims to them
  # would make them a mix of what drives payment and what is measured here.
  state_of <- stats::setNames(sample(complete_districts$state, n_doctors, TRUE), npis)
  records$doctor_years$state <- unname(state_of[years$npi])
  records$doctor_traits$gender[seq(1, n_doctors, 7)] <- "Unknown"
  records$payment_months <- dplyr::bind_rows(records$payment_months, tibble::tibble(
    npi = npis[seq(1, n_doctors, 3)], payment_month = as.Date("2014-03-01"),
    n_payments = 1, n_myrbetriq = 0, n_vesicare = 0, n_other = 1))
  records
}
describe_toy <- \(records, comparisons = yearly_comparisons(2015:2021)) {
  describe_prescribing(records, comparisons, complete_districts, settings)
}

testthat::test_that("hall of shame: every state has an ACOG district", {
  # The old project's list left out AK, DE, ID, ME, MT and WY.
  testthat::expect_true(all(c(datasets::state.abb, "DC", "PR") %in%
                              complete_districts$state))
  testthat::expect_equal(nrow(complete_districts), 52)
  testthat::expect_false(any(duplicated(complete_districts$state)))
  found <- stats::setNames(complete_districts$district, complete_districts$state)
  testthat::expect_equal(unname(found[c("AK", "DE", "ID", "ME", "MT", "WY")]),
    paste("District", c("VIII", "III", "VIII", "I", "VIII", "VIII")))
  old <- readr::read_csv(testthat::test_path("..", "..", "inputs", "acog_districts.csv"),
                         show_col_types = FALSE)
  testthat::expect_equal(unname(found[old$State_Abbreviations]),
                         old$ACOG_District_of_medical_school)
})

testthat::test_that("prescribing more is 11 or more, and more than the year before", {
  before <- c(0, 0, 20, 20, 20, 0)
  after <- c(15, 0, 21, 20, 0, 11)
  testthat::expect_equal(prescribes_more(before, after),
                         c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))
  testthat::expect_error(prescribes_more(c(5, 0), c(15, 0)), "hidden")
})

testthat::test_that("the rows are the main analysis's own, with its own outcome", {
  records <- eighth_records(600)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  described <- describe_toy(records)
  testthat::expect_equal(described[c("npi", "comparison_id", "paid")],
                         main_stack[c("npi", "comparison_id", "paid")])
  testthat::expect_equal(described$at_least_11, main_stack$after)
  testthat::expect_equal(described$seen_before == "Yes", main_stack$before)
  one <- described[which(described$claims_before > 0)[1], ]
  yearly <- records$doctor_years
  testthat::expect_equal(one$claims_before, yearly$myrbetriq_claims[
    yearly$npi == one$npi & yearly$service_year == as.integer(one$comparison_id) - 1])
  testthat::expect_equal(one$claims_doublings, log2(one$claims_before / 11))
})

testthat::test_that("the odds ratios match glm, and the chances match its predictions", {
  records <- eighth_records(1500, true_ratio = 2)
  described <- describe_toy(records)
  answer <- estimate_prescribing(described, "more", settings)
  listed <- described[stats::complete.cases(described[c("gender", "district")]), ]
  by_glm <- stats::glm(more ~ comparison_id + paid + gender + subspecialty + district +
    bladder_doublings + total_doublings + seen_before + claims_doublings + early_other,
    data = listed, family = stats::binomial())
  by_hand <- exp(unname(stats::coef(by_glm)["paidTRUE"]))
  payment <- answer$traits[answer$traits$characteristic == "Payment for Myrbetriq" &
                             answer$traits$level %in% "Yes", ]
  testthat::expect_equal(payment$odds_ratio, by_hand, tolerance = 1e-5)
  testthat::expect_false(payment$is_reference)
  among_paid <- listed[listed$paid, ]
  with_payment <- mean(stats::predict(by_glm, among_paid, type = "response"))
  without <- mean(stats::predict(by_glm, dplyr::mutate(among_paid, paid = FALSE),
                                 type = "response"))
  testthat::expect_equal(answer$payment$chance_paid, with_payment, tolerance = 1e-5)
  testthat::expect_equal(answer$payment$chance_unpaid, without, tolerance = 1e-5)
  testthat::expect_equal(answer$payment$difference, with_payment - without,
                         tolerance = 1e-5)
  testthat::expect_equal(answer$payment$chance_ratio, with_payment / without,
                         tolerance = 1e-5)
  # The payment row is on top, and "No" is what the others are compared with.
  testthat::expect_equal(answer$traits$characteristic[1:2],
                         rep("Payment for Myrbetriq", 2))
  # The fitted chance for the paid is what they did.
  testthat::expect_equal(with_payment, mean(among_paid$more), tolerance = 1e-5)
})

testthat::test_that("a payment that does something is found, and one that doesn't isn't", {
  few <- utils::modifyList(settings, list(bootstrap_samples = 60))
  working <- estimate_prescribing(describe_toy(eighth_records(2500, 2.5)), "more", few)
  testthat::expect_gt(working$payment$low, 1)
  idle <- purrr::map_dbl(1:12, \(seed) log(estimate_prescribing(
    describe_toy(eighth_records(1500, 1, seed)), "more",
    utils::modifyList(settings, list(bootstrap_samples = 2)))$payment$odds_ratio))
  testthat::expect_lt(abs(mean(idle)), 0.15)
  # One year earlier there is nothing to find, even when the payment works.
  earlier <- estimate_prescribing(describe_toy(eighth_records(2500, 2.5),
    shift_to_earlier(yearly_comparisons(2015:2021))), "more", few)
  testthat::expect_true(earlier$payment$low < 1 && earlier$payment$high > 1)
})

testthat::test_that("a doctor's rows move together, and the seven versions differ", {
  records <- eighth_records(900, 2)
  versions <- estimate_payment_versions(records, complete_districts, settings, FALSE)
  testthat::expect_equal(length(unique(versions$version)), 7)
  testthat::expect_equal(nrow(versions), 14)
  testthat::expect_true(all(versions$low <= versions$odds_ratio &
                              versions$odds_ratio <= versions$high))
  # With a hidden count before, "more" and "11 or more" are the same thing.
  started <- versions[grepl("hidden count", versions$version), ]
  testthat::expect_equal(started$odds_ratio[1], started$odds_ratio[2])
  # Unlisted gender kept as a group leaves nobody out, so its counts are exact.
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  everyone <- versions[grepl("nobody left out", versions$version), ]
  testthat::expect_equal(everyone$paid_doctors[1],
                         as.character(sum(main_stack$paid)))
  others <- versions[!grepl("nobody left out", versions$version), ]
  testthat::expect_true(all(grepl("^about [0-9]*0$", others$paid_doctors)))
})

# The censored negative binomial ------------------------------------------------------

draw_claims <- function(n_rows = 6000, log_ratio = log(1.5), dispersion = 0.5,
                        random_seed = 3) {
  set.seed(random_seed)
  paid <- stats::rbinom(n_rows, 1, 0.3)
  volume <- stats::rnorm(n_rows)
  claims <- stats::rnbinom(n_rows, size = dispersion,
                           mu = exp(2 + log_ratio * paid + 0.5 * volume))
  list(design = cbind(intercept = 1, paid = paid, volume = volume), claims = claims,
       shown = ifelse(claims <= 10, 0, claims))
}

testthat::test_that("the hidden counts' part of the likelihood is the chance of 0 to 10", {
  eta <- log(c(0.5, 4, 30, 300))
  parts <- claims_likelihood(eta, rep(0, 4), dispersion = 0.7)
  testthat::expect_equal(parts$log_likelihood,
                         log(purrr::map_dbl(exp(eta), \(mu)
                           sum(stats::dnbinom(0:10, size = 0.7, mu = mu)))))
  nudge <- 1e-5
  by_steps <- (claims_likelihood(eta + nudge, rep(0, 4), 0.7)$log_likelihood -
                 claims_likelihood(eta - nudge, rep(0, 4), 0.7)$log_likelihood) /
    (2 * nudge)
  testthat::expect_equal(parts$slope, by_steps, tolerance = 1e-5)
  visible <- claims_likelihood(eta, c(11, 12, 40, 500), 0.7)
  testthat::expect_equal(visible$log_likelihood,
    stats::dnbinom(c(11, 12, 40, 500), size = 0.7, mu = exp(eta), log = TRUE))
})

testthat::test_that("the claims model finds the best fit, and a weight is a repeated row", {
  drawn <- draw_claims(1500)
  ones <- rep(1, 1500)
  fitted <- fit_censored_claims(drawn$design, drawn$shown, ones)
  testthat::expect_true(fitted$settled)
  total <- \(values) -sum(claims_likelihood(drop(drawn$design %*% values[1:3]),
                                            drawn$shown, exp(values[4]))$log_likelihood)
  best <- stats::optim(c(2, 0, 0, 0), total, method = "BFGS",
                       control = list(maxit = 500, reltol = 1e-12))
  testthat::expect_equal(unname(fitted$coefficients), best$par[1:3], tolerance = 1e-3)
  testthat::expect_equal(log(fitted$dispersion), best$par[4], tolerance = 1e-3)
  counts <- rep(c(0, 1, 2), 500)
  again <- rep(seq_len(1500), counts)
  testthat::expect_equal(
    fit_censored_claims(drawn$design, drawn$shown, counts)$coefficients,
    fit_censored_claims(drawn$design[again, ], drawn$shown[again],
                        rep(1, length(again)))$coefficients, tolerance = 1e-5)
})

testthat::test_that("it recovers a known ratio with heavy prescribers and hidden counts", {
  found <- purrr::map(1:12, \(seed) {
    drawn <- draw_claims(random_seed = seed)
    zeros <- fit_censored_claims(drawn$design, drawn$claims, rep(1, 6000),
                                 largest_hidden = 0)
    c(censored = unname(fit_censored_claims(drawn$design, drawn$shown,
                                            rep(1, 6000))$coefficients["paid"]),
      whole = unname(zeros$coefficients["paid"]))
  })
  found <- do.call(rbind, found)
  testthat::expect_equal(mean(found[, "censored"]), log(1.5), tolerance = 0.1)
  testthat::expect_equal(mean(found[, "whole"]), log(1.5), tolerance = 0.1)
  drawn <- draw_claims()
  testthat::expect_gt(mean(drawn$shown == 0), 0.6)
  testthat::expect_gt(max(drawn$claims), 100)
  # Hall of shame: reading a hidden count as zero makes the ratio too large.
  as_zero <- purrr::map_dbl(1:4, \(seed) {
    drawn <- draw_claims(random_seed = seed)
    unname(fit_censored_claims(drawn$design, drawn$shown, rep(1, 6000),
                               largest_hidden = 0)$coefficients["paid"])
  })
  testthat::expect_gt(mean(as_zero), log(1.5) * 1.15)
})

testthat::test_that("hall of shame: a rare group with no visible claims still settles", {
  drawn <- draw_claims(2000)
  rare <- as.numeric(seq_len(2000) %in% 1:6)
  drawn$shown[1:6] <- 0
  fitted <- fit_censored_claims(cbind(drawn$design, rare = rare), drawn$shown,
                                rep(1, 2000))
  testthat::expect_true(fitted$settled)
  without <- fit_censored_claims(drawn$design[-(1:6), ], drawn$shown[-(1:6)],
                                 rep(1, 1994))
  testthat::expect_equal(fitted$coefficients[["paid"]], without$coefficients[["paid"]],
                         tolerance = 0.02)
})

testthat::test_that("the claims table says whether the model is stable and fits", {
  described <- describe_toy(eighth_records(2500, 2))
  few <- utils::modifyList(settings, list(bootstrap_samples = 20))
  claims <- estimate_claims_ratio(described, "Year after the payment", few)
  testthat::expect_gt(claims$low, 1)
  testthat::expect_lt(claims$low, 2)
  testthat::expect_gt(claims$high, 1.6)
  testthat::expect_equal(claims$share_settled, 1)
  testthat::expect_equal(claims$verdict, "stable, fits")
  # Two kinds of doctor, most of them never and a few of them always: a poor fit.
  odd <- described
  odd$claims_after <- ifelse(seq_len(nrow(odd)) %% 5 == 0, 60, 0)
  testthat::expect_match(estimate_claims_ratio(odd, "Odd", few)$verdict, "poor fit")
  testthat::expect_equal(judge_claims(0.90, 1, 2, 0.001), "unstable, fits")
  testthat::expect_equal(judge_claims(1, 0.5, 6, 0.03), "unstable, poor fit")
})

# Quarters, first payments and medians -------------------------------------------------

testthat::test_that("the quarters split the paid doctors, and fading is seen when built in", {
  records <- simulate_study_records(3000, true_gain = 0, random_seed = 6)
  months <- records$payment_months
  late <- months$npi[format(months$payment_month, "%m") %in% c("10", "11", "12")]
  first_year <- stats::setNames(as.integer(format(months$payment_month, "%Y")),
                                months$npi)
  years <- records$doctor_years
  boosted <- years$npi %in% late & years$service_year == first_year[years$npi] + 1 &
    seq_len(nrow(years)) %% 2 == 0
  records$doctor_years$myrbetriq_claims[boosted %in% TRUE] <- 15
  few <- utils::modifyList(settings, list(bootstrap_samples = 30))
  quarters <- estimate_quarters(records, few, FALSE)
  testthat::expect_equal(nrow(quarters), 15)
  after <- quarters[quarters$reading == "Year after the payment", ]
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), few)
  testthat::expect_equal(sum(as.numeric(after$paid_doctors[1:4])), sum(main_stack$paid))
  in_first <- find_first_payments(months, "n_myrbetriq", few$clean_months)
  first_quarter <- in_first$npi[in_first$first_payment_month <= 3]
  testthat::expect_equal(after$difference[1], adjusted_difference(
    keep_paid_group(main_stack, first_quarter),
    rep(1, nrow(keep_paid_group(main_stack, first_quarter)))))
  contrast <- after[after$quarter == "October to December minus January to March", ]
  testthat::expect_equal(contrast$difference, after$difference[4] - after$difference[1])
  testthat::expect_gt(contrast$low, 0)
  same_year <- quarters[quarters$reading == "Payment year", ]
  testthat::expect_lt(abs(same_year$difference[5]), 0.1)
})

testthat::test_that("first and later payments add up, one first for each doctor", {
  payment <- \(npi, date, dollars, type = "food and beverage") tibble::tibble(
    npi = npi, payment_date = as.Date(date), payment_type = type, dollars = dollars)
  many <- sprintf("1%09d", 1:40)
  payments <- dplyr::bind_rows(
    payment(many, "2015-02-01", 1:40),
    # Two on the same first day: one is the first and the other is a later one.
    payment(many[1:12], "2015-02-01", 100),
    payment(many[1:30], "2016-05-01", 20),
    payment(sprintf("2%09d", 1:15), "2016-06-01", 30),
    payment(many[1:5], "2014-01-01", 900, "consulting fee"),
    payment(sprintf("2%09d", 1:15), "2017-06-01", 30),
    payment("3000000000", "2017-06-02", 30))
  by_year <- count_first_and_later(payments)
  testthat::expect_equal(by_year$payment_year, 2015:2017)
  testthat::expect_equal(by_year$first_payments, c(40, 15, 1))
  testthat::expect_equal(by_year$later_payments, c(12, 30, 15))
  testthat::expect_equal(by_year$doctors, c(40, 45, 16))
  testthat::expect_equal(by_year$payment_median[2], 20)
  testthat::expect_equal(by_year$per_doctor_median, c(1, 1, 1))
  testthat::expect_equal(by_year$per_doctor_upper[1], 2)
  shown <- hide_first_and_later(by_year)
  testthat::expect_equal(shown$first_payments, c("40", "15", "not shown"))
  # Hall of shame: the other half and the total would give the hidden one away.
  testthat::expect_equal(shown$later_payments, c("12", "30", "not shown"))
})

testthat::test_that("medians come with quartiles, and visible claims with their share", {
  testthat::expect_equal(unlist(find_quartiles(1:9)),
                         c(lower = 3, median = 5, upper = 7))
  weighted <- find_quartiles(c(1, 2, 3), c(1, 1, 8))
  testthat::expect_equal(weighted$median, 3)
  records <- eighth_records(1200)
  records$payment_details <- records$payment_months |>
    dplyr::filter(.data$n_myrbetriq > 0) |>
    dplyr::transmute(.data$npi, payment_year = as.integer(format(.data$payment_month, "%Y")),
                     n_payments = 2, dollars = 17)
  described <- describe_toy(records)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  medians <- list_medians(described, main_stack, records)
  row <- \(measure, group) medians[medians$measure == measure & medians$group == group, ]
  seen <- described$claims_after[described$paid & described$claims_after > 0]
  shown <- row("Myrbetriq claims the year after, where 11 or more", "Newly paid")
  testthat::expect_equal(shown$median, sort(seen)[ceiling(length(seen) / 2)])
  testthat::expect_equal(shown$share_visible,
                         mean(described$claims_after[described$paid] > 0))
  testthat::expect_equal(row("Dollars in the first calendar year", "Newly paid")$median, 17)
  bladder <- row("Bladder drug claims a year, 2013 and 2014", "Newly paid")
  table_1 <- build_table_1(main_stack, records, settings)
  testthat::expect_equal(bladder$median,
    table_1$paid[table_1$characteristic == "Bladder drug claims, median"])
  adjusted <- row("Bladder drug claims a year, 2013 and 2014", "Comparison, adjusted")
  testthat::expect_equal(adjusted$median, table_1$comparison_adjusted[
    table_1$characteristic == "Bladder drug claims, median"])
  # Hall of shame: a median that rests on 10 or fewer doctors isn't shown.
  few_seen <- hide_few_medians(dplyr::mutate(medians, doctors = 9))
  testthat::expect_true(all(is.na(few_seen$median)))
})

testthat::test_that("hall of shame: a trait that rests on 10 or fewer isn't shown", {
  traits <- tibble::tibble(
    characteristic = "ACOG district", level = c("A", "B", "C", "D"),
    is_reference = c(TRUE, FALSE, FALSE, FALSE), doctors = c(400, 300, 60, 8),
    doctors_with = c(90, 60, 7, 3), percent = c(20, 19, 8, 30),
    odds_ratio = c(1, .9, .5, 2), low = c(NA, .7, .2, .5), high = c(NA, 1.2, .9, 6))
  shown <- hide_traits(traits, missing_doctors = c("ACOG district" = 0))
  testthat::expect_equal(shown$doctors, c("400", "300", "hidden", "hidden"))
  testthat::expect_true(all(is.na(shown$percent[3:4])) && all(is.na(shown$odds_ratio[3:4])))
  testthat::expect_false(anyNA(shown$percent[1:2]))
  testthat::expect_false("doctors_with" %in% names(shown))
})
