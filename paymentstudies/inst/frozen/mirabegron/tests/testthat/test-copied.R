# The statements copied from the old scripts, on invented records. Each must give
# what the study's earlier code gave.
settings <- study_settings()

messy_files <- function() {
  payments <- dplyr::bind_rows(
    toy_payment("1000000001", "2018-05-02", " MYRBETRIQ  "),
    toy_payment("1000000001", "2018-05-02", "Myrbetriq", "myrbetriq 50 mg"),
    toy_payment("1000000002", "2017-02-10", "Vesicare", "Osphena"),
    toy_payment("1000000003", "2016-07-01", NA_character_),
    toy_payment("9999999999", "2016-07-01", "MYRBETRIQ"))
  claims <- dplyr::bind_rows(
    toy_claim("1000000001", 2013:2022, "Estradiol", 40),
    toy_claim(sprintf("100000000%d", 2:3), 2015, "Oxybutynin Chloride", 30),
    # One brand spelling with two generic names, and one with none.
    dplyr::mutate(toy_claim("1000000002", 2016, "Mirabegron", 12), brand = "Plain"),
    dplyr::mutate(toy_claim("1000000002", 2016, "Estradiol", 13), brand = "Plain"),
    dplyr::mutate(toy_claim("1000000003", 2016, "x", 14), brand = "Myrbetriq",
                  generic = NA_character_),
    toy_claim("9999999999", 2013:2022, "Mirabegron", 40, "Urology"))
  reference <- tibble::tibble(npi = sprintf("100000000%d", 1:3),
                              subspecialty = "Generalist", gender = c("F", "M", "F"),
                              vesicare_2019_files = 0)
  build_toy_files(payments, claims, reference)
}

open_messy <- function() {
  toy_files <- messy_files()
  connection <- connect_for_tests(list(payments = toy_files$payments,
                                       partd = toy_files$partd))
  sources <- describe_sources(connection, settings, verbose = FALSE)
  load_study_records(connection, sources, toy_files$reference, character(),
                     toy_class_path(), settings, NULL, FALSE)
  connection
}

testthat::test_that("old names are replaced, and a missing one stops the run", {
  testthat::expect_equal(
    fit_coi_sql("keep_study_prescribers", c("Prescriber_13" = "Prescriber_21")),
    paste("select Prescriber_21.* from Prescriber_21 join StudyGroup",
          "on Prescriber_21.NPI = StudyGroup.NPI"))
  testthat::expect_equal(fit_coi_sql("add_payment_class"), coi_sql$add_payment_class)
  testthat::expect_error(fit_coi_sql("combine_payments", c("Prescriber" = "x")),
                         "Not in the old statement: Prescriber")
  testthat::expect_error(fit_coi_sql("no_such_statement"), "No copied statement")
})

testthat::test_that("the old joins keep study doctors only and repeat no row", {
  skip_without_duckdb()
  connection <- open_messy()
  count_of <- \(sql) as.numeric(DBI::dbGetQuery(connection, sql)[[1]])
  testthat::expect_equal(count_of("SELECT COUNT(*) AS n FROM Prescriber"), 15)
  testthat::expect_equal(count_of("SELECT COUNT(*) AS n FROM Prescriber_wClass"), 15)
  testthat::expect_equal(count_of("SELECT COUNT(*) AS n FROM OP"), 4)
  testthat::expect_equal(count_of("SELECT COUNT(*) AS n FROM PaySum_wClass"),
                         count_of("SELECT COUNT(*) AS n FROM PaySum"))
})

testthat::test_that("the old class joins find stray spaces, two generics and no generic", {
  skip_without_duckdb()
  connection <- open_messy()
  classed <- DBI::dbGetQuery(connection, paste(
    "SELECT TotalClaims, Drug FROM Prescriber_wClass WHERE Year = 2016",
    "AND TotalClaims < 20 ORDER BY TotalClaims"))
  testthat::expect_equal(classed$Drug, c("myrbetriq", NA, "myrbetriq"))
  spaced <- DBI::dbGetQuery(connection, paste(
    "SELECT COUNT(*) AS n FROM PaySum_wClass WHERE Drug = 'myrbetriq'"))
  testthat::expect_equal(as.numeric(spaced$n), 3)
})

testthat::test_that("the old combining step keeps payments apart and every dollar", {
  skip_without_duckdb()
  connection <- open_messy()
  combined <- DBI::dbGetQuery(connection, paste(
    "SELECT NPI, Drug, DrugCount, TotalPay FROM PaySum_combined",
    "ORDER BY NPI, DrugCount, Drug NULLS LAST"))
  # A payment naming Myrbetriq twice is one row worth the whole payment.
  testthat::expect_equal(nrow(combined), 5)
  testthat::expect_equal(combined$TotalPay[1:2], c(15, 15))
  testthat::expect_equal(as.numeric(combined$DrugCount[1:2]), 1:2)
  testthat::expect_equal(sum(combined$TotalPay), 60)
})
