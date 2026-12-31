# Addendum 6 on invented doctors. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 8))

specialty_row <- \(npi, service_year, medicare_type) tibble::tibble(
  Prscrbr_NPI = npi, Prscrbr_Type = medicare_type, service_year = service_year)

testthat::test_that("Medicare's specialty is read from each year's own file", {
  skip_without_duckdb()
  rows <- dplyr::bind_rows(
    specialty_row("1000000001", 2013:2015, "Obstetrics & Gynecology"),
    # Changes name between the plan's names: still an OBGYN every year.
    specialty_row("1000000002", 2013:2015,
                  c("Obstetrics/Gynecology", "Gynecological Oncology",
                    "Obstetrics & Gynecology")),
    # An OBGYN early, something else later.
    specialty_row("1000000003", 2013:2015,
                  c("Obstetrics & Gynecology", "Obstetrics & Gynecology", "Urology")),
    # Only on the list: Medicare never says OBGYN in 2013 or 2014.
    specialty_row("1000000004", 2013:2015,
                  c("Urology", "Urology", "Obstetrics & Gynecology")),
    specialty_row("1000000005", 2014, NA_character_),
    specialty_row("1000000006", 2015, "Obstetrics & Gynecology"),
    # A stray space must not change the answer, and a repeated row counts once.
    specialty_row(rep(" 1000000007 ", 2), 2013, " Obstetrics & Gynecology"))
  partd_tables <- tibble::tibble(service_year = 2013:2015,
                                 table_name = paste0("year_", 2013:2015))
  database_file <- write_toy_database(stats::setNames(purrr::map(2013:2015,
    \(one_year) dplyr::filter(rows, .data$service_year == one_year) |>
      dplyr::select(-"service_year")), partd_tables$table_name))
  connection <- connect_for_tests(c(partd = database_file))
  labels <- label_medicare_obgyns(connection, partd_tables, settings)
  DBI::dbDisconnect(connection, shutdown = TRUE)
  testthat::expect_false(anyDuplicated(labels$npi) > 0)
  testthat::expect_setequal(labels$npi[labels$early],
                            paste0("100000000", c(1, 2, 3, 7)))
  testthat::expect_setequal(labels$npi[labels$every_year],
                            paste0("100000000", c(1, 2, 7)))
})

testthat::test_that("a year with no OBGYN by name stops the run", {
  skip_without_duckdb()
  partd_tables <- tibble::tibble(service_year = 2013:2014, table_name = c("a", "b"))
  database_file <- write_toy_database(list(
    a = tibble::tibble(Prscrbr_NPI = "1000000001", Prscrbr_Type = "Obstetrics & Gynecology"),
    b = tibble::tibble(Prscrbr_NPI = "1000000001", Prscrbr_Type = "OB/GYN")))
  connection <- connect_for_tests(c(partd = database_file))
  testthat::expect_error(label_medicare_obgyns(connection, partd_tables, settings), "2014")
  DBI::dbDisconnect(connection, shutdown = TRUE)
})

testthat::test_that("keeping doctors keeps all their records and nobody else's", {
  records <- simulate_study_records(200, random_seed = 2)
  kept_npis <- records$doctor_traits$npi[1:50]
  kept <- keep_doctors(records, kept_npis)
  testthat::expect_setequal(kept$doctor_traits$npi, kept_npis)
  testthat::expect_equal(nrow(kept$doctor_years), 500)
  testthat::expect_true(all(kept$payment_months$npi %in% kept_npis))
  testthat::expect_equal(keep_doctors(records, records$doctor_traits$npi), records)
})

testthat::test_that("with every doctor kept, the first version is the main analysis", {
  records <- simulate_study_records(900, random_seed = 3)
  labels <- tibble::tibble(npi = records$doctor_traits$npi, early = TRUE,
                           every_year = TRUE)
  estimates <- estimate_definitions(records, records, labels, settings, 10, FALSE,
                                    update_years = 2015:2021)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  first <- estimates[estimates$version == definition_versions()[1] &
                       estimates$estimate == "Difference", ]
  testthat::expect_equal(first$difference,
                         adjusted_difference(main_stack, rep(1, nrow(main_stack))))
  testthat::expect_equal(nrow(estimates), 8)
  testthat::expect_setequal(unique(estimates$version), definition_versions())
})

testthat::test_that("the second version uses nothing from the list", {
  records <- simulate_study_records(900, random_seed = 4)
  bare <- drop_list_traits(records)
  testthat::expect_equal(unique(bare$doctor_traits$gender), "Unknown")
  testthat::expect_equal(unique(bare$doctor_traits$subspecialty), "General")
  testthat::expect_equal(bare$doctor_traits$region, records$doctor_traits$region)
  scrambled <- records
  scrambled$doctor_traits$gender <- rev(scrambled$doctor_traits$gender)
  testthat::expect_equal(drop_list_traits(scrambled), bare)
})

# Counts that were already reported, and the four versions around them.
toy_estimates <- function(paid = c(1000, 1000, 900, 1110),
                          comparison = c(3000, 3000, 2700, 3030),
                          paid_after = 0.3) {
  tidyr::expand_grid(version = definition_versions(),
                     estimate = c("Difference", "Earlier trend")) |>
    dplyr::mutate(paid_doctors = rep(paid, each = 2),
                  comparison_doctors = rep(comparison, each = 2),
                  paid_before = 0.2, paid_after = paid_after,
                  comparison_before = 0.15, comparison_after = 0.18,
                  crude_difference = 0.1, difference = 0.1, low = 0.07, high = 0.13)
}
reported <- list(
  main = list(paid = 1128, comparison = 3490, paid_before = 196, paid_after = 365,
              comparison_before = 490, comparison_after = 615),
  update = list(paid = 1266, comparison = 3514, paid_before = 224, paid_after = 394,
                comparison_before = 550, comparison_after = 658))

testthat::test_that("sizes far from every reported one are shown", {
  shown <- hide_definitions(toy_estimates(), reported)
  is_difference <- shown$estimate == "Difference"
  testthat::expect_equal(shown$paid_doctors[is_difference],
                         c("1000", "1000", "900", "1110"))
  testthat::expect_true(all(is.na(shown$paid_doctors[!is_difference])))
  testthat::expect_true(all(is.na(shown$paid_after[!is_difference])))
  testthat::expect_false("crude_difference" %in% names(shown))
})

testthat::test_that("hall of shame: a size that gives away 1 to 10 doctors is hidden", {
  is_difference <- toy_estimates()$estimate == "Difference"
  near_main <- hide_definitions(toy_estimates(paid = c(1122, 1122, 900, 1000)), reported)
  testthat::expect_match(near_main$paid_doctors[is_difference][1:2], "hidden")
  # The third version sits within 10 of the first.
  near_first <- hide_definitions(toy_estimates(paid = c(1000, 1000, 995, 1110)), reported)
  testthat::expect_match(near_first$paid_doctors[is_difference][3], "hidden")
  # 1,128 - 1,000 = 128 were dropped from the main analysis and 1,266 - 1,133 = 133
  # from the update, so five of the 138 new doctors came from the list alone.
  near_new <- hide_definitions(toy_estimates(paid = c(1000, 1000, 900, 1133)), reported)
  testthat::expect_match(near_new$paid_doctors[is_difference][4], "hidden")
  # 0.361 of 1,000 is 361, four fewer than the 365 reported.
  near_share <- hide_definitions(toy_estimates(paid_after = 0.361), reported)
  testthat::expect_true(is.na(near_share$paid_after[1]))
})

testthat::test_that("where the doctors come from adds up or is hidden", {
  stacked <- tibble::tibble(
    npi = as.character(1:400), paid = rep(c(TRUE, FALSE), each = 200),
    subspecialty = rep(rep(c("Urogynecology", "General"), c(40, 160)), 2))
  labels <- tibble::tibble(npi = as.character(c(21:200, 201:396)), early = TRUE,
                           every_year = TRUE)
  origins <- count_origins(stacked, labels)
  row <- \(group) origins[origins$group == group, ]
  testthat::expect_equal(row("Newly paid")$all_doctors, "200")
  testthat::expect_equal(row("Newly paid")$medicare_specialty, "180")
  testthat::expect_equal(row("Newly paid")$list_only, "20")
  testthat::expect_equal(row("Newly paid, urogynecology")$medicare_specialty, "20")
  # Four comparison doctors come from the list alone, so neither part is shown.
  testthat::expect_match(row("Comparison")$list_only, "1 to 10")
  testthat::expect_match(row("Comparison")$medicare_specialty, "hidden")
})

testthat::test_that("the reading rule of Addendum 6 is applied as written", {
  locked <- list(low = 0.076, high = 0.129)
  one_row <- \(difference, low, high) tibble::tibble(
    difference = difference, low = low, high = high, paid_doctors = 900,
    comparison_doctors = 3000)
  testthat::expect_match(read_dependence(one_row(.10, .07, .13), locked),
                         "doesn't depend on the 2022 list")
  testthat::expect_match(read_dependence(one_row(.05, .02, .08), locked),
                         "size does")
  testthat::expect_match(read_dependence(one_row(.03, -.01, .07), locked),
                         "depends on the 2022 list")
  testthat::expect_match(read_dependence(one_row(NA, NA, NA), locked), "Too few")
  reading <- read_addendum_6(toy_estimates(), locked, settings)
  testthat::expect_equal(nrow(reading), 5)
})

testthat::test_that("a doctor nobody calls an OBGYN stops the run", {
  records <- simulate_study_records(20, random_seed = 6)
  npis <- records$doctor_traits$npi
  records$reference_doctors <- tibble::tibble(npi = npis[1:5])
  labels_for <- \(kept) tibble::tibble(npi = kept, early = TRUE, every_year = TRUE)
  testthat::expect_true(confirm_labels(records, labels_for(npis[4:20]), trial = FALSE))
  testthat::expect_error(confirm_labels(records, labels_for(npis[7:20]), trial = FALSE),
                         "Nothing more was run")
  beyond <- labels_for(c(npis[4:20], "1999999999"))
  testthat::expect_error(confirm_labels(records, beyond, trial = FALSE),
                         "Nothing more was run")
  testthat::expect_true(confirm_labels(records, beyond, trial = TRUE))
})
