# Choosing a drug: its names, its years and what is refused. Written before the
# functions. No database is needed here.
gemtesa_like <- function(...) {
  arguments <- utils::modifyList(list(
    drug_name = "Gemtesa", brand_names = "gemtesa", generic_names = "vibegron",
    sold_from = 2021, class_label = "bladder drug",
    class_drugs = c("myrbetriq", "mirabegron", "oxybutynin"),
    last_year = 2024, verbose = FALSE), list(...), keep.null = TRUE)
  do.call(choose_drug, arguments)
}

testthat::test_that("the ready-made drugs keep the years of the locked plan", {
  years_of <- \(drug_name, ...) {
    drug <- ready_made_drug(drug_name, ..., verbose = FALSE)
    list(drug$payment_years, drug$trend_years)
  }
  testthat::expect_equal(years_of("mirabegron"), list(2015:2021, 2015:2021))
  testthat::expect_equal(years_of("solifenacin"), list(2015:2017, 2015:2017))
  testthat::expect_equal(years_of("vibegron"), list(2021L, integer()))
  testthat::expect_equal(years_of("vibegron", last_year = 2024),
                         list(2021:2023, 2022:2023))
  testthat::expect_equal(years_of("ospemifene"), list(2019:2021, 2020:2021))
  testthat::expect_equal(years_of("prasterone"), list(2019:2021, 2020:2021))
  testthat::expect_equal(years_of("vaginal estrogens"), list(2015:2021, 2015:2021))
  # Adding the 2023 and 2024 files never moves the locked years.
  testthat::expect_equal(years_of("mirabegron", last_year = 2024)[[1]], 2015:2021)
})

testthat::test_that("the years follow from launch, coverage and the generic", {
  testthat::expect_equal(gemtesa_like()$payment_years, 2021:2023)
  testthat::expect_equal(gemtesa_like(sold_from = 2004)$payment_years, 2015:2023)
  testthat::expect_equal(gemtesa_like(sold_from = 2004, last_year = 2022)$payment_years,
                         2015:2021)
  testthat::expect_equal(gemtesa_like(sold_from = 2013, covered_from = 2018,
                                      last_year = 2022)$payment_years, 2019:2021)
  testthat::expect_equal(gemtesa_like(sold_from = 2004, generic_from = 2019)$payment_years,
                         2015:2017)
  testthat::expect_equal(gemtesa_like(payment_years = 2022)$payment_years, 2022)
  # A year when nobody could prescribe the drug is no evidence of a flat trend.
  testthat::expect_equal(gemtesa_like()$first_usable_year, 2020)
  testthat::expect_equal(gemtesa_like()$trend_years, 2022:2023)
  testthat::expect_equal(gemtesa_like(sold_from = 2004)$first_usable_year, 2013)
})

testthat::test_that("hall of shame: a drug launched too late is refused with a reason", {
  testthat::expect_error(gemtesa_like(sold_from = 2023, last_year = 2022), "2024")
  testthat::expect_error(gemtesa_like(sold_from = 2025), "No payment year")
  testthat::expect_error(gemtesa_like(sold_from = 2004, generic_from = 2015),
                         "No payment year")
})

testthat::test_that("years that can't work are refused with a reason", {
  testthat::expect_error(gemtesa_like(payment_years = 2014:2016, sold_from = 2004),
                         "2015")
  testthat::expect_error(gemtesa_like(payment_years = 2024), "2025")
  testthat::expect_error(gemtesa_like(payment_years = 2019:2023), "2021")
  testthat::expect_error(gemtesa_like(last_year = 2030), "2013 to 2024")
  testthat::expect_error(gemtesa_like(baseline_years = 2020:2021), "before")
  testthat::expect_error(gemtesa_like(baseline_years = 2010), "2013")
  testthat::expect_equal(gemtesa_like(baseline_years = 2019:2020)$baseline_years,
                         2019:2020)
})

testthat::test_that("names are needed, tidied and may not clash", {
  spaced <- gemtesa_like(brand_names = c("  GEMTESA ", "Gemtesa"), generic_names = NULL)
  testthat::expect_equal(spaced$brand_names, "gemtesa")
  testthat::expect_error(gemtesa_like(brand_names = NULL, generic_names = NULL),
                         "at least one brand or generic name")
  testthat::expect_error(gemtesa_like(brand_names = ""), "empty")
  testthat::expect_error(gemtesa_like(brand_names = "ge"), "three letters")
  # A name of the drug itself is taken off the class list, not counted twice.
  testthat::expect_false("vibegron" %in%
    gemtesa_like(class_drugs = c("vibegron", "oxybutynin"))$class_drugs)
  testthat::expect_error(gemtesa_like(control_drug = "vibegron"), "control")
  testthat::expect_error(gemtesa_like(related_drug = c(Gemtesa = "gemtesa")), "related")
  testthat::expect_error(choose_drug(drug_name = "Gemtesa"))
  testthat::expect_error(ready_made_drug("aspirin"), "choose_drug")
})

testthat::test_that("a drug with no class falls back to all active OBGYNs", {
  alone <- gemtesa_like(class_label = NULL, class_drugs = NULL,
                        study_group = "all active")
  testthat::expect_equal(alone$study_group, "all active")
  testthat::expect_error(gemtesa_like(class_drugs = NULL), "all active")
})

testthat::test_that("the console says what each choice means", {
  testthat::expect_message(gemtesa_like(sold_from = 2004, verbose = TRUE),
                           "before August 2013")
  testthat::expect_message(gemtesa_like(last_year = 2022, verbose = TRUE),
                           "earlier trend can't be checked")
  testthat::expect_message(gemtesa_like(generic_names = NULL, verbose = TRUE),
                           "generic")
  testthat::expect_silent(gemtesa_like(verbose = FALSE))
})
