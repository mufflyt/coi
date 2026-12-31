# Tyler's idea of December 28, 2026: a payment can carry the product's national drug code
# (NDC) beside its name. The code is a second look at what the payment was about.
coded_drug <- function(...) choose_drug("Imvexxy", "imvexxy", NULL, sold_from = 2018,
  class_label = "vaginal estrogen", class_drugs = c("vagifem", "premarin"),
  baseline_years = 2016:2017, payment_years = 2018:2021, maker_names = "therapeuticsmd",
  ndc_codes = c("50261-104", "50261-110"), verbose = FALSE, ...)

testthat::test_that("a code is read however the file writes it", {
  connection <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(connection, shutdown = TRUE))
  is_ours <- \(code) DBI::dbGetQuery(connection, sprintf("SELECT %s AS ours",
    is_product_code(paste0("'", code, "'"), c("50261-104", "50261-110"))))$ours
  for (code in c("50261-104-08", "50261-0104-18", "50261-110", "5026110408",
                 "50261010408", "50261011018", " 50261-104-08 ")) {
    testthat::expect_true(is_ours(code), label = code)
  }
  # Bijuva (50261-211), a code from another company and a product number that only
  # begins the same way.
  for (code in c("50261-211-30", "00046-0872-21", "50261-1040-1", "0502611045", "", "n/a")) {
    testthat::expect_false(is_ours(code), label = code)
  }
})

testthat::test_that("codes that aren't labeler and product are refused", {
  testthat::expect_error(choose_drug("X", "xdrug", NULL, sold_from = 2010,
    study_group = "all active", ndc_codes = "50261", verbose = FALSE), "50261-104")
  testthat::expect_equal(coded_drug()$ndc_codes, c("50261-104", "50261-110"))
  testthat::expect_match(paste(describe_choices(coded_drug(), study_rules()),
    collapse = " "), "50261-104, 50261-110", fixed = TRUE)
})

# 60 doctors paid in 2018 to 2021: 24 by name and code, 12 by name with no code, 12 with
# another product's code, and 12 whose payment says "Vaginal Estrogen" with our code.
make_coded_files <- function() {
  npis <- sprintf("1%09d", 1:120)
  paid <- npis[1:60]
  on <- sprintf("%d-03-05", rep(2018:2021, 15))
  payments <- toy_payment(paid, on, "IMVEXXY")
  payments$ndc <- "50261-104-08"
  payments$ndc[25:36] <- NA
  payments$ndc[37:48] <- "00046-0872-21"
  payments$product[49:60] <- "Vaginal Estrogen"
  # The first twelve name Bijuva too, and the next twelve hold only its code.
  payments$second_product[1:12] <- "Bijuva"
  payments$second_ndc <- NA_character_
  payments$second_ndc[1:24] <- "50261-211-30"
  payments$maker <- "TherapeuticsMD, Inc."
  payments <- dplyr::bind_rows(payments, toy_payment(npis[61:90], "2016-02-01", "Prolia"))
  claims <- dplyr::bind_rows(
    dplyr::mutate(toy_claim(rep(npis, each = 10), rep(2013:2022, 120), "Estradiol", 30),
                  brand = "Vagifem"),
    dplyr::mutate(toy_claim(rep(npis[1:80], each = 4), rep(2019:2022, 80), "Estradiol",
                            15), brand = "Imvexxy"))
  reference <- tibble::tibble(npi = npis, subspecialty = "Generalist", gender = "F",
                              vesicare_2019_files = 0)
  build_toy_files(payments, claims, reference)
}
rules <- let_all_go(quick_rules(smallest_subgroup = 5, smallest_prescribers = 5))
toy_files <- make_coded_files()
checked <- run_toy(toy_files, coded_drug(), "validate", rules = rules)

testthat::test_that("every payment falls in one group by name and code", {
  found <- checked$product_codes
  number <- \(words) as.numeric(found$payments[found$year == "all years" &
                                                 grepl(words, found$payment)])
  testthat::expect_equal(number("^Name and code agree"), 24)
  testthat::expect_equal(number("no code"), 12)
  testthat::expect_equal(number("another product's code"), 12)
  testthat::expect_equal(number("^Code only"), 12)
  # 1 to 24 hold Bijuva by name or code. 37 to 48 hold one product with a wrong code.
  testthat::expect_equal(number("nothing else named or coded"), 36)
  testthat::expect_equal(number("nothing else named$"), 36)
})

testthat::test_that("hall of shame: named only Vaginal Estrogen, but coded as Imvexxy", {
  testthat::expect_equal(checked$names_beside_code$name_on_the_payment,
                         "vaginal estrogen")
  row <- checked$validity_checks[grepl("code but not its name",
                                       checked$validity_checks$check), ]
  testthat::expect_equal(row$measured, 0.2)
  testthat::expect_equal(row$finding, "look closer")
})

testthat::test_that("files without codes, and drugs without them, are said to lack them", {
  bare <- toy_files
  bare$payments <- tempfile(fileext = ".duckdb")
  file.copy(toy_files$payments, bare$payments)
  connection <- DBI::dbConnect(duckdb::duckdb(), bare$payments)
  for (year in 2013:2024) {
    columns <- DBI::dbListFields(connection, paste0("op_", year))
    for (column in grep("NDC", columns, value = TRUE)) DBI::dbExecute(connection, sprintf(
      "ALTER TABLE op_%d DROP COLUMN \"%s\"", year, column))
  }
  DBI::dbDisconnect(connection, shutdown = TRUE)
  found <- run_toy(bare, coded_drug(), "validate", rules = rules)
  row <- found$validity_checks[grepl("code but not its name", found$validity_checks$check), ]
  testthat::expect_equal(row$finding, "not in the files")
  testthat::expect_null(found$product_codes)
})
