# From 2020 on most payments about Imvexxy also name Annovera or Bijuva. Doctors first
# paid about it alone get a look of their own, set before any effect was seen.
alone_drug <- function(...) choose_drug("Imvexxy", "imvexxy", NULL, sold_from = 2018,
  class_label = "vaginal estrogen", class_drugs = c("vagifem", "premarin"),
  baseline_years = 2016:2017, payment_years = 2019:2021, maker_names = "therapeuticsmd",
  verbose = FALSE, ...)

testthat::test_that("the years are written down, and older choices don't change", {
  words <- \(drug) paste(describe_choices(drug, study_rules()), collapse = " ")
  testthat::expect_match(words(alone_drug(named_alone_years = 2019:2020)),
                         "in 2019 or 2020 name the drug alone", fixed = TRUE)
  testthat::expect_false(grepl("name the drug alone. This", words(alone_drug())))
  testthat::expect_error(alone_drug(named_alone_years = 2018), "payment years")
})

# 100 first paid in 2019 about it alone, 60 in 2020 alone, 60 in 2020 with Bijuva, 60 in
# 2021 with Bijuva and 5 in 2021 alone. 400 never paid.
make_records <- function(few = 5) {
  first_paid <- c(rep(2019, 100), rep(2020, 120), rep(2021, 60 + few), rep(NA, 400))
  alone <- c(rep(1, 160), rep(0, 120), rep(1, few), rep(NA, 400))
  npis <- as.character(seq_along(first_paid))
  years <- tidyr::expand_grid(npi = npis, service_year = 2013:2022) |>
    dplyr::mutate(total_claims = 100, class_claims = 20, state = "CO", drug_claims =
      ifelse(.data$service_year > 2018 & as.integer(.data$npi) %% 3 == 0, 15, 0))
  paid <- !is.na(first_paid)
  list(doctor_years = years,
       payment_months = tibble::tibble(npi = npis[paid],
         payment_month = as.Date(paste0(first_paid[paid], "-04-01")), n_drug = 1,
         n_drug_alone = alone[paid], n_same_maker = 0),
       doctor_traits = tibble::tibble(npi = npis, subspecialty = "General", gender = "F",
                                      region = "West"))
}
settings <- build_settings(alone_drug(named_alone_years = 2019:2020),
                           quick_rules(smallest_subgroup = 5))
stack_of <- function(records) stack_comparisons(records,
  yearly_comparisons(settings$payment_years), settings)

testthat::test_that("the doctors kept are counted by year, with small groups hidden", {
  records <- make_records()
  shown <- count_kept_alone(stack_of(records), records, settings)
  testthat::expect_equal(shown$first_paid, c("2019", "2020", "2021", "2019 or 2020 alone"))
  testthat::expect_equal(shown$newly_paid_kept, c("100", "120", "65", ""))
  # Hall of shame: 160 beside the total of 165 would give the 5 away.
  testthat::expect_false("5" %in% shown$named_alone)
  testthat::expect_equal(shown$named_alone[4], "hidden")
  many <- make_records(30)
  shown <- count_kept_alone(stack_of(many), many, settings)
  testthat::expect_equal(shown$named_alone, c("100", "60", "30", "160"))
  testthat::expect_match(shown$smallest_difference[4], "points")
})

testthat::test_that("the look takes only doctors first paid then, about it alone", {
  records <- make_records()
  looks <- list_alone_years(records, settings, FALSE)
  testthat::expect_length(looks, 2)
  usual <- looks[[1]]()
  testthat::expect_equal(sum(usual$paid), 160)
  testthat::expect_setequal(unique(usual$comparison_id), c("2019", "2020"))
  # Against 2017, the year before launch, nobody has a claim at the start.
  early <- looks[[2]]()
  testthat::expect_equal(sum(early$paid), 160)
  testthat::expect_false(any(early$before))
  testthat::expect_true(any(usual$before))
  testthat::expect_length(list_alone_years(records, settings, TRUE), 0)
  settings$named_alone_years <- NULL
  testthat::expect_length(list_alone_years(records, settings, FALSE), 0)
})

testthat::test_that("hall of shame: the look can't give away the few it leaves out", {
  rows <- tibble::tibble(part = "main", paid_doctors = c(165, 120, 160),
    comparison_doctors = 400, analysis = c("Named alone in the first payment month",
      "Named with other products", "First paid 2019 or 2020 about it alone"),
    paid_before = 0.3, paid_after = 0.3, comparison_before = 0.3, comparison_after = 0.3,
    crude_difference = 0)
  testthat::expect_equal(tidy_definitions(rows)$paid_doctors, c("165", "120", "hidden"))
})
