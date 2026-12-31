# Resampling on several processors gives the same samples as on one.
testthat::test_that("the samples are the same however many processors share them", {
  npi <- as.character(c(1, 1, 2, 3, 4, 4, 5))
  statistic <- \(doctor_weights) c(sum(doctor_weights * seq_along(npi)),
                                   doctor_weights[1])
  one_by_one <- withr::with_options(list(drug_study.workers = 1), {
    set.seed(5)
    list(sample_doctors(npi, 23, statistic), stats::runif(1))
  })
  shared <- withr::with_options(list(drug_study.workers = 3), {
    set.seed(5)
    list(sample_doctors(npi, 23, statistic), stats::runif(1))
  })
  testthat::expect_identical(shared, one_by_one)
  testthat::expect_equal(dim(one_by_one[[1]]), c(2, 23))
})

testthat::test_that("an error on one processor stops the run", {
  withr::local_options(drug_study.workers = 2)
  testthat::expect_error(suppressWarnings(
    sample_doctors(as.character(1:9), 20, \(doctor_weights) stop("broken"))), "broken")
})
