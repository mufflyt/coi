# Addendum 4 on invented doctors. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 60))
class_file <- testthat::test_path("..", "..", "inputs", "protocol_classes.csv")
district_file <- testthat::test_path("..", "..", "inputs", "acog_districts.csv")
drug_file <- testthat::test_path("..", "..", "inputs", "other_drugs.csv")

# Paid and unpaid doctors whose chance of prescribing drifts apart by yearly_drift
# a year, before and after, and jumps by true_gain after the payment.
drifting_records <- function(n_doctors, yearly_drift, true_gain, random_seed = 5) {
  set.seed(random_seed)
  doctors <- tibble::tibble(
    npi = sprintf("1%09d", seq_len(n_doctors)),
    first_year = ifelse(seq_len(n_doctors) %% 2 == 0, sample(2017:2021, n_doctors, TRUE),
                        NA_integer_),
    taste = stats::runif(n_doctors))
  doctor_years <- tidyr::expand_grid(npi = doctors$npi, service_year = 2013:2022) |>
    dplyr::left_join(doctors, by = "npi") |>
    dplyr::mutate(
      chance = 0.3 + ifelse(is.na(.data$first_year), 0,
        yearly_drift * (.data$service_year - .data$first_year) +
          true_gain * (.data$service_year >= .data$first_year)),
      myrbetriq_claims = ifelse(.data$taste < .data$chance, 15, 0),
      total_claims = 300, bladder_claims = 20 + .data$myrbetriq_claims, state = "CO")
  list(doctor_years = dplyr::select(doctor_years, -"first_year", -"taste", -"chance"),
       payment_months = doctors |>
         dplyr::filter(!is.na(.data$first_year)) |>
         dplyr::transmute(.data$npi,
           payment_month = as.Date(sprintf("%d-05-01", .data$first_year)),
           n_payments = 1, n_myrbetriq = 1, n_vesicare = 0, n_other = 0),
       doctor_traits = dplyr::transmute(doctors, .data$npi, subspecialty = "General",
                                        gender = "F", region = "West"))
}

testthat::test_that("the long comparisons follow one fixed set of doctors", {
  comparisons <- purrr::map(long_trend_years(), \(event_year)
    fixed_group_comparisons(2017:2021, event_year))
  testthat::expect_equal(long_trend_years(), c(-4, -3, -2, 0, 1))
  for (comparison in comparisons) {
    testthat::expect_equal(comparison$active_from, 2013:2017)
    testthat::expect_equal(comparison$active_through, 2018:2022)
    testthat::expect_equal(comparison$unpaid_through, 2018:2022)
    testthat::expect_equal(comparison$base_year, 2016:2020)
  }
  testthat::expect_equal(comparisons[[1]]$outcome_year, 2013:2017)
  records <- drifting_records(600, 0, 0.1)
  # Missing one early year takes a doctor out of every point, not just that one.
  gone <- records$payment_months$npi[1]
  gone_from <- as.integer(format(records$payment_months$payment_month[1], "%Y")) - 4
  records$doctor_years <- dplyr::filter(records$doctor_years,
    !(.data$npi == gone & .data$service_year == gone_from))
  stacks <- purrr::map(comparisons, \(comparison)
    stack_comparisons(records, comparison, settings))
  kept <- purrr::map(stacks, \(stacked) sort(unique(stacked$npi[stacked$paid])))
  testthat::expect_equal(length(unique(kept)), 1)
  testthat::expect_false(gone %in% kept[[1]])
  testthat::expect_true(all(kept[[1]] %in% records$payment_months$npi))
})

testthat::test_that("the earlier trend is found when it is there and only then", {
  long_trend <- \(...) estimate_long_trend(
    drifting_records(2000, ...), utils::modifyList(settings, list(bootstrap_samples = 30)), 50)
  drifting <- long_trend(yearly_drift = 0.03, true_gain = 0.10)
  testthat::expect_equal(drifting$points$difference_removed[
    drifting$points$event_year == 1], 0.10, tolerance = 0.35)
  testthat::expect_true(drifting$slope$low > 0)
  testthat::expect_equal(drifting$slope$yearly_change, 0.03, tolerance = 0.3)
  testthat::expect_match(read_long_trend(drifting), "earlier trend is there too")
  steady <- long_trend(yearly_drift = 0, true_gain = 0.15)
  testthat::expect_match(read_long_trend(steady), "doesn't explain")
  # The bounds use the three earlier yearly steps and the year after.
  testthat::expect_true(all(c("Smallest drift that reaches zero",
    "Last yearly drift continues") %in% steady$bounds$assumption))
  none <- long_trend(yearly_drift = 0, true_gain = 0)
  testthat::expect_match(read_long_trend(none), "can't be ruled out")
})

testthat::test_that("the yearly steps add up to the points", {
  together <- list(
    point = c("-4" = -0.09, "-3" = -0.05, "-2" = -0.02, "0" = 0.04, "1" = 0.10),
    draws = matrix(rep(c(-0.09, -0.05, -0.02, 0.04, 0.10), each = 3), 3,
                   dimnames = list(NULL, c("-4", "-3", "-2", "0", "1"))))
  steps <- split_into_steps(together)
  testthat::expect_equal(unname(steps$point), c(0.10, 0.02, 0.03, 0.04))
  testthat::expect_equal(names(steps$point), c("main", "last_drift", "middle_drift",
                                               "first_drift"))
  testthat::expect_equal(dim(steps$draws), c(3, 4))
})

testthat::test_that("too few doctors give no long trend, only counts", {
  few <- estimate_long_trend(drifting_records(60, 0, 0.1), settings, 50)
  testthat::expect_true(all(is.na(few$points$difference[few$points$event_year != -1])))
  testthat::expect_match(read_long_trend(few), "Too few")
})

testthat::test_that("hidden counts are read as told, and visible ones left alone", {
  doctor_years <- tibble::tibble(myrbetriq_claims = c(0, 11, 40))
  testthat::expect_equal(count_claims(0)(doctor_years), c(0, 11, 40))
  testthat::expect_equal(count_claims(10)(doctor_years), c(10, 11, 40))
})

testthat::test_that("the pull of each change gives the plan's estimate exactly", {
  records <- simulate_study_records(500, random_seed = 2)
  stacked <- stack_comparisons(records, yearly_comparisons(2015:2021), settings,
                               measure = count_claims(0))
  design <- build_design(stacked)
  for (doctor_weights in list(rep(1, nrow(stacked)),
                              draw_doctor_weights(stacked$npi))) {
    pull <- pull_of_changes(stacked, doctor_weights, design)
    for (change in list(stacked$change, stats::rnorm(nrow(stacked)))) {
      testthat::expect_equal(
        sum(pull * change),
        adjusted_difference(dplyr::mutate(stacked, change = !!change), doctor_weights,
                            design))
    }
  }
})

testthat::test_that("no way of filling hidden counts beats the widest limits", {
  records <- simulate_study_records(400, random_seed = 4)
  comparisons <- yearly_comparisons(2015:2021)
  stacked <- stack_comparisons(records, comparisons, settings, measure = count_claims(0))
  design <- build_design(stacked)
  ones <- rep(1, nrow(stacked))
  limits <- limits_of_claims(stacked, comparisons, records, ones, design)
  set.seed(1)
  filled <- replicate(60, {
    filled_records <- records
    hidden <- records$doctor_years$myrbetriq_claims == 0
    filled_records$doctor_years$myrbetriq_claims[hidden] <- sample(0:10, sum(hidden), TRUE)
    adjusted_difference(stack_comparisons(filled_records, comparisons, settings,
                                          measure = count_claims(0)), ones)
  })
  testthat::expect_true(all(filled > limits["lowest"] & filled < limits["highest"]))
  # The limits are reached, not just respected: fill as the pull says.
  pulls <- pull_by_doctor_year(stacked, comparisons, records,
                               pull_of_changes(stacked, ones, design))
  worst <- records
  worst$doctor_years <- worst$doctor_years |>
    dplyr::left_join(pulls, by = c("npi", "service_year")) |>
    dplyr::mutate(myrbetriq_claims = dplyr::if_else(
      .data$hidden %in% TRUE & .data$pull < 0, 10, .data$myrbetriq_claims))
  testthat::expect_equal(
    adjusted_difference(stack_comparisons(worst, comparisons, settings,
                                          measure = count_claims(0)), ones),
    unname(limits["lowest"]))
})

testthat::test_that("hidden counts as 10 shrink the claims by ten times the main result", {
  records <- simulate_study_records(1500, true_gain = 0.15, random_seed = 6)
  claims <- estimate_claims(records, settings, 50, FALSE)
  main <- estimate_with_interval(
    stack_comparisons(records, yearly_comparisons(settings$payment_years), settings),
    "Main", settings, FALSE)
  main_rows <- dplyr::filter(claims, .data$part == "Main")
  testthat::expect_equal(main_rows$analysis, c("Hidden counts as 0", "Hidden counts as 10",
                                               "Widest limits"))
  testthat::expect_equal(main_rows$difference[1] - main_rows$difference[2],
                         10 * main$difference)
  testthat::expect_true(main_rows$lowest[3] < main_rows$difference[2] &&
                          main_rows$highest[3] > main_rows$difference[1])
  testthat::expect_true(main_rows$low[3] <= main_rows$lowest[3])
  testthat::expect_match(read_claims(claims)[1], "doesn't depend")
  flipped <- dplyr::mutate(claims, low = ifelse(.data$analysis == "Hidden counts as 10",
                                                -1, .data$low))
  testthat::expect_match(read_claims(flipped)[1], "depends")
})

testthat::test_that("bootstrap p values and the Holm correction are right", {
  testthat::expect_equal(bootstrap_p(c(rep(1, 99), -1)), 2 * 2 / 101)
  testthat::expect_equal(bootstrap_p(rep(1, 999)), 2 / 1000)
  testthat::expect_equal(bootstrap_p(c(-1, 1)), 1)
  testthat::expect_true(is.na(bootstrap_p(NA_real_)))
  # Five drugs count even when one has no estimate.
  testthat::expect_equal(holm_correct(c(0.01, 0.04, NA, 0.5, 0.02), 5),
                         c(0.05, 0.12, NA, 1, 0.08))
})

testthat::test_that("each drug is read by the plan's rules, corrected p in place of interval", {
  found <- tibble::tibble(paid_doctors = 300, difference = 0.10, low = 0.04, high = 0.16)
  flat <- tibble::tibble(difference = 0.01, low = -0.02, high = 0.03)
  testthat::expect_match(read_drug(found, flat, 0.01, 200), "followed by a difference")
  testthat::expect_match(read_drug(found, flat, 0.20, 200), "^No clear difference")
  testthat::expect_match(read_drug(found, dplyr::mutate(flat, low = 0.005), 0.01, 200),
                         "^Descriptive only, because the groups were already")
  testthat::expect_match(read_drug(found, dplyr::mutate(flat, difference = NA_real_), 0.01,
                                   200), "^Descriptive only, because the earlier trend can't")
  testthat::expect_match(read_drug(dplyr::mutate(found, paid_doctors = 120), flat, 0.01,
                                   200), "^Pilot")
  testthat::expect_match(read_drug(dplyr::mutate(found, difference = NA_real_), flat, NA,
                                   200), "^No estimate")
})

testthat::test_that("hall of shame: a count that would reveal a small group is hidden", {
  testthat::expect_equal(hide_close_counts(c(390, 385, 300, 390), 390),
                         c("390", "within 10 of the larger group", "300", "390"))
})

testthat::test_that("the drug list holds what Addendum 4 says", {
  drug_list <- readr::read_csv(drug_file, show_col_types = FALSE)
  testthat::expect_setequal(drug_list$listed_name[drug_list$drug == "vaginal_estrogens"],
    c("estrace", "estring", "vagifem", "yuvafem", "imvexxy", "premarin"))
  testthat::expect_equal(drug_list$listed_name[!is.na(drug_list$payment_must_name)],
                         "premarin")
  planned <- plan_other_drugs(2013:2024)
  testthat::expect_equal(planned$drug[planned$in_holm], c("vesicare", "gemtesa", "osphena",
                                                "intrarosa", "vaginal_estrogens"))
  years <- stats::setNames(planned$payment_years, planned$analysis)
  testthat::expect_equal(years[["Vesicare"]], 2015:2017)
  testthat::expect_equal(years[["Gemtesa"]], 2021:2023)
  testthat::expect_equal(years[["Osphena"]], 2019:2021)
  testthat::expect_equal(years[["Vaginal estrogens"]], 2015:2021)
  # Without the later files only the first Gemtesa year can be read.
  short <- plan_other_drugs(2013:2022)
  testthat::expect_equal(short$payment_years[[which(short$analysis == "Gemtesa")]], 2021)
  testthat::expect_equal(length(short$trend_years[[which(short$analysis == "Gemtesa")]]), 0)
  testthat::expect_match(short$note[short$analysis == "Gemtesa"], "2023")
})

testthat::test_that("the protocol's model matches glm and lm and names what can't be run", {
  set.seed(8)
  n_doctors <- 2000
  doctors <- tibble::tibble(
    npi = sprintf("1%09d", seq_len(n_doctors)), gender = sample(c("F", "M"), n_doctors, TRUE),
    subspecialty = sample(c("General", "Urogynecology"), n_doctors, TRUE),
    district = sample(c("District I", "District II"), n_doctors, TRUE),
    log_total_claims = stats::rnorm(n_doctors, 5),
    paid = stats::runif(n_doctors) < 0.5,
    promoted_claims = ifelse(stats::runif(n_doctors) < stats::plogis(-1 + 0.7 * .data$paid),
                             20, 0),
    class_claims = .data$promoted_claims + 30)
  found <- compare_paid_unpaid(doctors, promoted = TRUE)
  by_glm <- stats::glm(promoted_claims > 0 ~ paid + gender + subspecialty + district +
                         log_total_claims, stats::binomial(), doctors)
  testthat::expect_equal(found$odds_ratio, unname(exp(stats::coef(by_glm)["paidTRUE"])),
                         tolerance = 1e-6)
  by_lm <- stats::lm(I(promoted_claims / class_claims) ~ paid + gender + subspecialty +
                       district + log_total_claims + log1p(class_claims), doctors)
  testthat::expect_equal(found$share_difference, unname(stats::coef(by_lm)["paidTRUE"]))
  testthat::expect_true(found$share_low < found$share_difference &&
                          found$share_difference < found$share_high)
  nobody <- compare_paid_unpaid(dplyr::mutate(doctors, promoted_claims = 0),
                                promoted = FALSE)
  testthat::expect_true(is.na(nobody$odds_ratio))
  testthat::expect_match(nobody$note, "No payment named")
  same <- compare_paid_unpaid(dplyr::mutate(doctors, class_claims = .data$promoted_claims),
                              promoted = TRUE)
  testthat::expect_true(is.na(same$share_difference))
  testthat::expect_match(same$note, "whole class")
  # Hall of shame: a share of zero for everyone was once called the whole class.
  none <- compare_paid_unpaid(dplyr::mutate(doctors, promoted_claims = 0), promoted = TRUE)
  testthat::expect_equal(none$note, "No visible claims for a promoted drug")
})

testthat::test_that("small cells in the protocol table are hidden", {
  row <- tibble::tibble(paid_doctors = 500, unpaid_doctors = 700, paid_prescribers = 7,
    unpaid_prescribers = 40, paid_share = 7 / 500, unpaid_share = 40 / 700,
    odds_ratio = 2, odds_low = 1, odds_high = 4, odds_p = 0.04, odds_p_holm = 0.3,
    paid_class_doctors = 20, unpaid_class_doctors = 60)
  hidden <- hide_protocol_cells(row)
  testthat::expect_equal(hidden$paid_prescribers, "1 to 10")
  testthat::expect_true(is.na(hidden$paid_share))
  testthat::expect_true(is.na(hidden$odds_ratio))
})
