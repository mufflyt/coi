settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 60))

testthat::test_that("with no covariate differences it equals the plain difference", {
  stacked <- tibble::tibble(
    npi = as.character(1:40), comparison_id = "2018",
    paid = rep(c(TRUE, FALSE), each = 20),
    change = c(rep(1, 8), rep(0, 12), rep(1, 3), rep(0, 17)),
    subspecialty = "General", gender = "F", region = "West",
    log_bladder_claims = 1, log_total_claims = 1)
  testthat::expect_equal(adjusted_difference(stacked, rep(1, 40)), 8 / 20 - 3 / 20,
                         tolerance = 1e-8)
})

testthat::test_that("yearly groups are weighted by their paid doctors", {
  one_group <- function(comparison_id, n_paid, n_gain) tibble::tibble(
    comparison_id, paid = rep(c(TRUE, FALSE), c(n_paid, 30)),
    change = c(rep(1, n_gain), rep(0, n_paid - n_gain), rep(0, 30)))
  stacked <- dplyr::bind_rows(one_group("2016", 10, 5), one_group("2017", 30, 3)) |>
    dplyr::mutate(npi = as.character(dplyr::row_number()), subspecialty = "General",
                  gender = "F", region = "West", log_bladder_claims = 1,
                  log_total_claims = 1)
  testthat::expect_equal(adjusted_difference(stacked, rep(1, nrow(stacked))), 8 / 40,
                         tolerance = 1e-8)
})

testthat::test_that("adjustment recovers a known answer that the crude one misses", {
  gaps <- purrr::map(1:6, \(random_seed) {
    stacked <- simulate_study_records(3000, 0.10, random_seed) |>
      stack_comparisons(yearly_comparisons(2015:2021), settings)
    c(adjusted = adjusted_difference(stacked, rep(1, nrow(stacked))),
      crude = crude_difference(stacked))
  }) |> purrr::reduce(`+`) / 6
  testthat::expect_lt(abs(gaps[["adjusted"]] - 0.10), 0.01)
  testthat::expect_gt(gaps[["crude"]], 0.11)
})

testthat::test_that("it finds nothing when nothing is there", {
  stacked <- simulate_study_records(3000, 0, 11) |>
    stack_comparisons(yearly_comparisons(2015:2021), settings)
  answer <- estimate_with_interval(stacked, "no effect", settings, verbose = FALSE)
  testthat::expect_lt(answer$low, 0)
  testthat::expect_gt(answer$high, 0)
})

testthat::test_that("the interval holds a doctor's rows together and is repeatable", {
  stacked <- simulate_study_records(800, 0.10, 3) |>
    stack_comparisons(yearly_comparisons(2015:2021), settings)
  first_run <- estimate_with_interval(stacked, "main", settings, verbose = FALSE)
  second_run <- estimate_with_interval(stacked, "main", settings, verbose = FALSE)
  testthat::expect_equal(first_run, second_run)
  testthat::expect_lt(first_run$low, first_run$difference)
  testthat::expect_gt(first_run$high, first_run$difference)
  doctor_weights <- draw_doctor_weights(stacked$npi)
  per_doctor <- tapply(doctor_weights, stacked$npi, \(w) length(unique(w)))
  testthat::expect_true(all(per_doctor == 1))
})

testthat::test_that("an empty side gives a missing answer, not an error", {
  stacked <- simulate_study_records(200) |>
    stack_comparisons(yearly_comparisons(2015:2021), settings) |>
    dplyr::filter(!.data$paid)
  answer <- estimate_with_interval(stacked, "nobody paid", settings, verbose = FALSE)
  testthat::expect_true(is.na(answer$difference))
  testthat::expect_equal(answer$paid_doctors, 0)
})

testthat::test_that("the plan's reading rules are applied as written", {
  row <- function(analysis, difference, low, high, paid_doctors = 500) {
    tibble::tibble(analysis, difference, low, high, paid_doctors)
  }
  main <- row("main", 0.06, 0.03, 0.09)
  testthat::expect_match(read_result(main, row("t", 0.01, -0.01, 0.02), 200), "followed by")
  testthat::expect_match(read_result(main, row("t", 0.02, 0.01, 0.03), 200), "Descriptive only")
  testthat::expect_match(read_result(main, row("t", 0.04, -0.01, 0.09), 200), "Descriptive only")
  testthat::expect_match(read_result(row("main", 0.06, 0.03, 0.09, 150),
                                     row("t", 0, -0.01, 0.01), 200), "Pilot")
  unclear <- read_result(row("main", 0.004, -0.02, 0.03),
                         row("t", 0.001, -0.01, 0.01), 200)
  testthat::expect_match(unclear, "rules out")
  testthat::expect_no_match(unclear, "no effect|caused|led to")
})
