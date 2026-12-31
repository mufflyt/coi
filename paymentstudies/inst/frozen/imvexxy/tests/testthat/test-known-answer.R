# The method on invented doctors with a known answer. Ported from the locked tests.
settings <- build_settings(ready_made_drug("mirabegron", verbose = FALSE), study_rules(bootstrap_samples = 60))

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
