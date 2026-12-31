settings <- study_settings()

tiny_files <- function(extra_payments = NULL, extra_claims = NULL) {
  toy_payments <- dplyr::bind_rows(
    toy_payment("1000000001", "2018-05-02", "MYRBETRIQ"),
    toy_payment("1000000002", "2014-02-10", "Vesicare", "Myrbetriq"),
    toy_payment("1000000002", "2019-02-10", "Vesicare"),
    toy_payment("1000000003", "2016-07-01", "OSPHENA"),
    toy_payment("9999999999", "2016-07-01", "MYRBETRIQ"), extra_payments)
  toy_claims <- dplyr::bind_rows(
    purrr::map(sprintf("100000000%d", 1:4), \(npi) dplyr::bind_rows(
      toy_claim(npi, 2013:2022, "Oxybutynin Chloride", 30),
      toy_claim(npi, 2013:2022, "Estradiol", 50))),
    toy_claim("1000000001", 2019:2022, "Mirabegron", 12),
    toy_claim("9999999999", 2013:2022, "Mirabegron", 40, "Urology"), extra_claims)
  toy_reference <- tibble::tibble(npi = sprintf("100000000%d", 1:4),
    subspecialty = c("Generalist", "Female Pelvic Medicine and Reconstructive Surgery",
                     "Gynecologic Oncology", NA),
    gender = c("F", "M", "F", NA), vesicare_2019_files = c(0, 1, 0, 0))
  build_toy_files(toy_payments, toy_claims, toy_reference)
}

load_tiny <- function(toy_files, link_paths = character()) {
  connection <- connect_for_tests(list(payments = toy_files$payments,
                                       partd = toy_files$partd))
  sources <- describe_sources(connection, settings, verbose = FALSE)
  load_study_records(connection, sources, toy_files$reference, link_paths,
                     toy_class_path(), settings, trial_size = NULL, verbose = FALSE)
}

testthat::test_that("claims are summed by doctor and year, OBGYNs only", {
  skip_without_duckdb()
  records <- load_tiny(tiny_files())
  doctor_1 <- dplyr::filter(records$doctor_years, .data$npi == "1000000001")
  testthat::expect_equal(nrow(doctor_1), 10)
  testthat::expect_equal(doctor_1$myrbetriq_claims[doctor_1$service_year == 2019], 12)
  testthat::expect_equal(doctor_1$myrbetriq_claims[doctor_1$service_year == 2018], 0)
  testthat::expect_equal(doctor_1$bladder_claims[doctor_1$service_year == 2019], 42)
  testthat::expect_equal(doctor_1$total_claims[doctor_1$service_year == 2019], 92)
  testthat::expect_false("9999999999" %in% records$doctor_years$npi)
})

testthat::test_that("a drug in the second product field counts, once", {
  skip_without_duckdb()
  link_file <- tempfile(fileext = ".csv")
  records <- load_tiny(tiny_files())
  doctor_2 <- dplyr::filter(records$payment_months, .data$npi == "1000000002")
  early <- dplyr::filter(doctor_2, .data$payment_month == as.Date("2014-02-01"))
  testthat::expect_equal(early$n_payments, 1)
  testthat::expect_equal(early$n_myrbetriq, 1)
  testthat::expect_equal(early$n_vesicare, 1)
  testthat::expect_equal(early$n_other, 0)
})

testthat::test_that("hall of shame: 2013 and 2014 payments link by profile ID", {
  # In 2022 most paid doctors were counted as unpaid. A payment with no NPI must
  # be linked or reported, never dropped in silence.
  skip_without_duckdb()
  only_early <- toy_payment("1000000004", "2013-09-15", "Myrbetriq")
  toy_files <- tiny_files(only_early)
  unlinked <- load_tiny(toy_files)
  testthat::expect_false("1000000004" %in% unlinked$payment_months$npi)
  testthat::expect_equal(unlinked$link_summary$profiles, 2)
  testthat::expect_equal(unlinked$link_summary$linked, 1)
  link_file <- tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(Physician_Profile_ID = "P1000000004",
                                  NPI = "1000000004"), link_file)
  linked <- load_tiny(toy_files, link_file)
  testthat::expect_true("1000000004" %in% linked$payment_months$npi)
  testthat::expect_equal(linked$link_summary$linked, 2)
})

testthat::test_that("a profile ID with two NPIs is left out and counted", {
  skip_without_duckdb()
  two_npis <- dplyr::bind_rows(
    toy_payment("1000000004", "2013-09-15", "Myrbetriq"),
    toy_payment("1000000004", "2017-09-15", "Osphena"),
    dplyr::mutate(toy_payment("1000000003", "2018-09-15", "Osphena"),
                  profile_id = "P1000000004"))
  records <- load_tiny(tiny_files(two_npis))
  testthat::expect_equal(records$link_summary$conflicting, 1)
  early <- dplyr::filter(records$payment_months,
                         .data$payment_month < as.Date("2014-01-01"))
  testthat::expect_equal(nrow(early), 0)
})

testthat::test_that("the years with an NPI in the file are reported", {
  skip_without_duckdb()
  records <- load_tiny(tiny_files())
  npi_share <- records$npi_by_year
  testthat::expect_equal(npi_share$npi_share[npi_share$program_year == 2014], 0)
  testthat::expect_equal(npi_share$npi_share[npi_share$program_year == 2018], 1)
})

testthat::test_that("subspecialty, gender and region are tidied", {
  skip_without_duckdb()
  traits <- load_tiny(tiny_files())$doctor_traits |> dplyr::arrange(.data$npi)
  testthat::expect_equal(traits$subspecialty,
                         c("General", "Urogynecology", "Other", "General"))
  testthat::expect_equal(traits$gender, c("F", "M", "F", "Unknown"))
  testthat::expect_equal(unique(traits$region), "West")
})

testthat::test_that("hall of shame: NA in the reference list means missing", {
  # On December 26, 2026 DuckDB read the text NA as a word, and a doctor with no
  # listed subspecialty became "Other" instead of "General".
  skip_without_duckdb()
  toy_files <- tiny_files()
  reference_lines <- readLines(toy_files$reference)
  testthat::expect_true(any(grepl(",NA,NA,", reference_lines)))
  from_text_na <- load_tiny(toy_files)$doctor_traits
  writeLines(gsub(",NA,NA,", ",,,", reference_lines), toy_files$reference)
  from_empty <- load_tiny(toy_files)$doctor_traits
  testthat::expect_equal(from_text_na, from_empty)
  no_listing <- dplyr::filter(from_text_na, .data$npi == "1000000004")
  testthat::expect_equal(no_listing$subspecialty, "General")
  testthat::expect_equal(no_listing$gender, "Unknown")
})

testthat::test_that("a missing or wrong kind of Part D file stops the run", {
  skip_without_duckdb()
  toy_files <- tiny_files()
  by_provider <- write_toy_database(list(
    MUP_DPR_RY24_P04_V10_DY22_NPI_csv = tibble::tibble(PRSCRBR_NPI = "1", Tot_Clms = 1)))
  connection <- connect_for_tests(list(payments = toy_files$payments,
                                       partd = by_provider))
  testthat::expect_error(describe_sources(connection, settings, verbose = FALSE),
                         "Part D by drug")
})

testthat::test_that("a payment that names no product is not a payment about another drug", {
  skip_without_duckdb()
  no_product <- toy_payment("1000000004", "2017-03-01", NA_character_)
  records <- load_tiny(tiny_files(no_product))
  doctor_4 <- dplyr::filter(records$payment_months, .data$npi == "1000000004")
  testthat::expect_equal(doctor_4$n_payments, 1)
  testthat::expect_equal(doctor_4$n_other, 0)
})

testthat::test_that("hall of shame: a shared payment's dollars are divided once", {
  # 3_1_Load_Data.R divided the second drug's share twice.
  skip_without_duckdb()
  toy_files <- tiny_files()
  connection <- connect_for_tests(list(payments = toy_files$payments,
                                       partd = toy_files$partd))
  sources <- describe_sources(connection, settings, verbose = FALSE)
  load_study_records(connection, sources, toy_files$reference, character(),
                     toy_class_path(), settings, NULL, FALSE)
  shares <- DBI::dbGetQuery(connection, paste(
    "SELECT DrugName, TotalPay FROM PaySum_wClass WHERE NPI = '1000000002'",
    "AND Year = 2014 ORDER BY DrugName"))
  testthat::expect_equal(shares$TotalPay, c(7.5, 7.5))
  testthat::expect_equal(shares$DrugName, c("myrbetriq", "vesicare"))
})

testthat::test_that("hall of shame: Myrbetriq is on the drug list, spaces and all", {
  # The original Payment_Class.csv had no Myrbetriq, and an exact join missed
  # names with a stray space.
  skip_without_duckdb()
  records <- load_tiny(tiny_files(dplyr::bind_rows(
    toy_payment("1000000004", "2017-03-01", " Myrbetriq  "),
    toy_payment("1000000004", "2017-04-01", "MIRABEGRON ER TABLETS"),
    toy_payment("1000000004", "2017-05-01", "INTERSTIM", "Myrbetriq"))))
  doctor_4 <- dplyr::filter(records$payment_months, .data$npi == "1000000004")
  testthat::expect_equal(sum(doctor_4$n_myrbetriq), 3)
})

testthat::test_that("the drug list sorts every bladder drug, brand and generic", {
  skip_without_duckdb()
  generics <- c("Mirabegron", "Vibegron", "Solifenacin Succinate", "Trospium Chloride",
                "Darifenacin Hydrobromide", "Fesoterodine Fumarate",
                "Tolterodine Tartrate", "Oxybutynin")
  records <- load_tiny(tiny_files(extra_claims = dplyr::bind_rows(
    purrr::map(generics, \(generic) toy_claim("1000000003", 2015, generic, 11)))))
  doctor_3 <- dplyr::filter(records$doctor_years, .data$npi == "1000000003",
                            .data$service_year == 2015)
  testthat::expect_equal(doctor_3$bladder_claims, 30 + 8 * 11)
  testthat::expect_equal(doctor_3$myrbetriq_claims, 11)
  testthat::expect_equal(doctor_3$total_claims, 80 + 8 * 11)
})

testthat::test_that("Addendum 1: payments are counted by year, with dollars and type", {
  skip_without_duckdb()
  speaker <- "Compensation for services other than consulting, including serving as faculty or as a speaker"
  toy_files <- tiny_files(dplyr::bind_rows(
    dplyr::mutate(toy_payment("1000000004", "2017-03-01", "Myrbetriq"),
                  nature = "Food and Beverage"),
    dplyr::mutate(toy_payment("1000000004", "2017-05-01", "Vesicare", "Myrbetriq"),
                  nature = speaker),
    dplyr::mutate(toy_payment("1000000004", "2017-06-01", "Osphena"),
                  nature = "Food and Beverage"),
    dplyr::mutate(toy_payment("1000000004", "2018-06-01", "Myrbetriq"), nature = NA)),
    toy_claim("1000000003", 2016, "Nitrofurantoin Macrocrystal", 11))
  connection <- connect_for_tests(list(payments = toy_files$payments,
                                       partd = toy_files$partd))
  sources <- describe_sources(connection, settings, verbose = FALSE)
  records <- load_study_records(connection, sources, toy_files$reference, character(),
                                toy_class_path(), settings, NULL, FALSE) |>
    (\(loaded) load_added_records(connection, loaded, FALSE))()
  in_2017 <- dplyr::filter(records$payment_details, .data$npi == "1000000004",
                           .data$payment_year == 2017)
  testthat::expect_equal(in_2017$n_payments, 2)
  testthat::expect_equal(in_2017$dollars, 22.5)
  testthat::expect_equal(c(in_2017$n_meals, in_2017$n_speaking, in_2017$n_with_nature),
                         c(1, 1, 2))
  in_2018 <- dplyr::filter(records$payment_details, .data$npi == "1000000004",
                           .data$payment_year == 2018)
  testthat::expect_equal(in_2018$n_with_nature, 0)
  testthat::expect_equal(anyDuplicated(records$doctor_years[c("npi", "service_year")]), 0)
  with_drug <- dplyr::filter(records$doctor_years, .data$nitrofurantoin_claims > 0)
  testthat::expect_equal(c(with_drug$npi, with_drug$service_year), c("1000000003", "2016"))
})
