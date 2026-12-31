# Which way the association runs, and how the drug was named.
make_records <- function(chance_after_seen = 0.05, n_doctors = 1500, seed = 3) {
  set.seed(seed)
  npis <- sprintf("2%09d", seq_len(n_doctors))
  doctor_years <- tidyr::expand_grid(npi = npis, service_year = 2013:2022)
  doctor_years$drug_claims <- ifelse(stats::runif(nrow(doctor_years)) < 0.3, 15, 0)
  doctor_years$class_claims <- 30
  doctor_years$total_claims <- 200
  doctor_years$state <- "CO"
  seen <- matrix(doctor_years$drug_claims > 0, nrow = 10)
  first_year <- rep(NA_integer_, n_doctors)
  for (year in 2015:2021) {
    chance <- 0.05 + (chance_after_seen - 0.05) * seen[year - 2013, ]
    now <- is.na(first_year) & stats::runif(n_doctors) < chance
    first_year[now] <- year
  }
  paid <- which(!is.na(first_year))
  list(doctor_years = doctor_years,
    payment_months = tibble::tibble(npi = npis[paid],
      payment_month = as.Date(paste0(first_year[paid], "-04-01")), n_payments = 1,
      n_drug = 1, n_drug_alone = seq_along(paid) %% 2, n_related = 0, n_vesicare = 0,
      n_same_maker = 0, n_class_other = 0, n_other = 0),
    contact_years = tibble::tibble(npi = npis[seq(1, n_doctors, 4)], contact_year = 2016,
                                   n_contact = 1, n_related = 0),
    doctor_traits = tibble::tibble(npi = npis, gender = "F", region = "West",
      subspecialty = rep(c("General", "Unknown"), length.out = n_doctors)))
}
settings_for <- function(...) build_settings(
  choose_drug("Estring", "estring", NULL, sold_from = 1996, class_label = "class",
              class_drugs = "vagifem", maker_names = "pfizer", verbose = FALSE),
  quick_rules(...))

testthat::test_that("payments that follow prescribing are seen as such", {
  settings <- settings_for()
  followed <- estimate_reverse_direction(make_records(0.35), settings, FALSE)
  testthat::expect_equal(followed$difference[1], 0.30, tolerance = 0.15)
  testthat::expect_gt(followed$low[1], 0)
  testthat::expect_match(read_reverse_direction(followed), "can run")
  unrelated <- estimate_reverse_direction(make_records(0.05), settings, FALSE)
  testthat::expect_lt(abs(unrelated$difference[1]), 0.03)
})

testthat::test_that("hall of shame: the drug's own claims don't pass for a larger practice", {
  # Payment depends on the size of the practice alone. The class count holds the drug's own
  # claims, as in the files, and would push the answer below zero.
  set.seed(8)
  records <- make_records(0.05, n_doctors = 4000)
  size <- exp(stats::rnorm(4000, 3, 0.5))
  years <- records$doctor_years
  # The same third of the doctors writes the drug nearly every year.
  writes <- rep(stats::runif(4000) < 0.3, each = 10)
  years$drug_claims <- ifelse(writes & stats::runif(40000) < 0.9, 15, 0)
  years$class_claims <- round(rep(size, each = 10)) + years$drug_claims
  years$total_claims <- 500 + years$class_claims
  records$doctor_years <- years
  paid <- stats::runif(4000) < stats::plogis(-9 + 2.5 * log(size))
  month <- as.Date(paste0(sample(2015:2021, 4000, TRUE), "-04-01"))
  records$payment_months <- tibble::tibble(npi = unique(years$npi)[paid],
    payment_month = month[paid], n_drug = 1, n_drug_alone = 1, n_related = 0,
    n_vesicare = 0, n_same_maker = 0, n_class_other = 0, n_other = 0, n_payments = 1)
  found <- estimate_reverse_direction(records, settings_for(), FALSE)
  testthat::expect_lt(abs(found$difference[1]), 0.012)
})

testthat::test_that("hall of shame: only years before the payment are read", {
  records <- make_records(0.2)
  settings <- settings_for()
  first <- estimate_reverse_direction(records, settings, FALSE)
  # Prescribing after the first payment is changed for everyone paid.
  later <- records$payment_months$payment_month[match(records$doctor_years$npi,
                                                      records$payment_months$npi)]
  after <- !is.na(later) & records$doctor_years$service_year >=
    as.integer(format(later, "%Y"))
  records$doctor_years$drug_claims[after] <- 99
  testthat::expect_equal(estimate_reverse_direction(records, settings, FALSE), first)
})

testthat::test_that("the drug named alone and with others split the paid doctors", {
  records <- make_records()
  settings <- settings_for()
  main_stack <- stack_comparisons(records, yearly_comparisons(settings$payment_years),
                                  settings)
  groups <- split_by_naming(main_stack, records, settings)
  testthat::expect_equal(sum(vapply(groups, \(stacked) sum(stacked$paid), numeric(1))),
                         sum(main_stack$paid))
  definitions <- estimate_definitions(records, main_stack, settings, FALSE)
  testthat::expect_setequal(unique(definitions$analysis), c(
    "Named alone in the first payment month", "Named with other products",
    "New to the company", "Same company, other products", "Another class, not Estring",
    "First paid from 2017, none in any earlier year"))
  testthat::expect_equal(nrow(definitions), 12)
  late <- definitions[grepl("2017", definitions$analysis) & definitions$part == "main", ]
  testthat::expect_lt(late$paid_doctors, sum(main_stack$paid))
})

testthat::test_that("a drug without a company or an earlier trend says so", {
  no_trend <- choose_drug("New", "new drug", NULL, sold_from = 2021, class_label = "class",
                          class_drugs = "vagifem", payment_years = 2021, verbose = FALSE)
  settings <- build_settings(no_trend, quick_rules())
  records <- make_records()
  main_stack <- stack_comparisons(records, yearly_comparisons(2021), settings)
  definitions <- estimate_definitions(records, main_stack, settings, FALSE)
  testthat::expect_match(definitions$note[grepl("^Same", definitions$analysis)][1],
                         "maker_names")
  testthat::expect_match(estimate_reverse_direction(records, settings, FALSE)$note,
                         "two years before")
  testthat::expect_match(read_reverse_direction(
    estimate_reverse_direction(records, settings, FALSE)), "can't be checked")
})
