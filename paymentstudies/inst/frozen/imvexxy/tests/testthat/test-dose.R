# How claims change with the dollars and the number of payments. Invented doctors only.
settings <- quick_rules()
settings$random_seed <- 1

# Paid doctors whose claims after the payment follow a known curve in the dose.
dose_doctors <- function(dose, bend = 0, n_doctors = 240) {
  set.seed(4)
  tibble::tibble(
    npi = sprintf("1%09d", seq_len(n_doctors)),
    comparison_id = rep(c("2016", "2017"), length.out = n_doctors),
    subspecialty = "General", region = "South",
    gender = sample(c("F", "M"), n_doctors, TRUE),
    log_class_claims = stats::rnorm(n_doctors), log_total_claims = stats::rnorm(n_doctors),
    first_payment_month = sample(1:12, n_doctors, TRUE),
    log_dollars = rep(dose, length.out = n_doctors)) |>
    dplyr::mutate(squared_dose = (.data$log_dollars - mean(.data$log_dollars))^2,
                  claims = 30 + 2 * .data$log_dollars + bend * .data$squared_dose)
}
slope_for <- function(doctors, dose_column, ...) {
  estimate_slopes(doctors, dose_column, cbind("Claims" = doctors$claims), settings, ...)
}
bending_for <- function(doctors) {
  slope_for(doctors, "squared_dose", extra = cbind(dose = doctors$log_dollars))
}

testthat::test_that("the slope and the bending are the ones put in", {
  doctors <- dose_doctors(log2(c(12, 18, 27, 44, 90)), bend = -1.5)
  testthat::expect_equal(bending_for(doctors)$estimate, -1.5)
  testthat::expect_equal(bending_for(doctors)$low[[1]], -1.5,
                         ignore_attr = TRUE)
  straight <- dose_doctors(log2(c(12, 18, 27, 44, 90)))
  testthat::expect_equal(slope_for(straight, "log_dollars")$estimate, 2)
})

# Hall of shame, Dec 28: with $15 or $30 for every doctor, the squared dollars are a
# straight line in the dollars. The bending came out near a quadrillion claims, which was
# rounding error, and another computer gave another number.
testthat::test_that("hall of shame: two dollar amounts can't show any bending", {
  bending <- bending_for(dose_doctors(log2(c(15, 15, 30))))
  testthat::expect_true(is.na(bending$estimate))
  testthat::expect_true(is.na(bending$low) && is.na(bending$high))
  testthat::expect_equal(slope_for(dose_doctors(log2(c(15, 15, 30))),
                                   "log_dollars")$estimate, 2)
})

testthat::test_that("hall of shame: one dollar amount for everyone gives no slope", {
  for (same_dose in c(log2(15), 0)) {
    doctors <- dose_doctors(same_dose)
    same_for_all <- slope_for(doctors, "log_dollars", hidden = doctors$claims < 0,
                              visible = doctors$claims)
    testthat::expect_true(all(is.na(unlist(
      same_for_all[c("estimate", "low", "high", "lowest_estimate", "highest_estimate")]))))
  }
})

testthat::test_that("an amount only one doctor got gives no interval", {
  doctors <- dose_doctors(log2(c(15, 15, 30)))
  doctors$log_dollars[1] <- log2(400)
  doctors$squared_dose <- (doctors$log_dollars - mean(doctors$log_dollars))^2
  bending <- bending_for(doctors)
  testthat::expect_false(is.na(bending$estimate))
  testthat::expect_true(is.na(bending$low) && is.na(bending$high))
})

testthat::test_that("the full study says so when every doctor got the same", {
  study <- run_toy(make_drug_world(amounts = 15, paid_again = FALSE),
                   ready_made_drug("mirabegron", verbose = FALSE), "full",
                   analyses = c("main", "dose"))
  main_slopes <- dplyr::filter(study$dose_slopes, .data$part == "For each doubling")
  testthat::expect_true(nrow(main_slopes) > 0 && all(is.na(main_slopes$estimate)))
  testthat::expect_match(utils::tail(study$dose_reading$reading, 1), "^can't be estimated")
  testthat::expect_true(any(grepl("can't be estimated", study$reading$reading)))
})
