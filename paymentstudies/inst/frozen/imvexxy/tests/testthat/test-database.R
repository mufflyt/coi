# The SQL on a tiny database: nulls, empty strings, duplicates, hidden counts and
# profile IDs. Written before the functions that build the tables.
drug_a <- choose_drug("Gemtesa", "gemtesa", "vibegron", sold_from = 2014,
                      class_label = "bladder drug", last_year = 2022,
                      class_drugs = c("oxybutynin", "myrbetriq", "mirabegron"),
                      related_drug = c(Myrbetriq = "myrbetriq"), verbose = FALSE)
tiny_files <- function(extra_payments = NULL, extra_claims = NULL) {
  npis <- sprintf("100000000%d", 1:4)
  build_toy_files(
    dplyr::bind_rows(
      toy_payment(npis[1], "2018-05-02", "GEMTESA"),
      toy_payment(npis[2], "2014-02-10", "Myrbetriq", " Gemtesa "),
      toy_payment(npis[2], "2019-02-10", "Vesicare"),
      toy_payment(npis[3], "2016-07-01", "OSPHENA"),
      toy_payment("9999999999", "2016-07-01", "GEMTESA"), extra_payments),
    dplyr::bind_rows(
      toy_claim(rep(npis, each = 10), rep(2013:2022, 4), "Oxybutynin Chloride", 30),
      toy_claim(rep(npis, each = 10), rep(2013:2022, 4), "Estradiol", 50),
      toy_claim(npis[1], 2019:2022, "Vibegron", 12),
      toy_claim("9999999999", 2013:2022, "Vibegron", 40, "Urology"), extra_claims),
    tibble::tibble(npi = npis, subspecialty = c("Generalist", NA, "Gynecologic Oncology",
                                                "Generalist"),
                   gender = c("F", "M", NA, "F"), vesicare_2019_files = c(0, 1, 0, 0)))
}
load_tiny <- function(toy_files, drug = drug_a, link_paths = character()) {
  connection <- open_databases(c(payments = toy_files$payments, partd = toy_files$partd))
  withr::defer_parent(DBI::dbDisconnect(connection, shutdown = TRUE))
  settings <- build_settings(drug, study_rules())
  sources <- describe_sources(connection, settings, verbose = FALSE)
  load_study_records(connection, sources, toy_files$reference, link_paths, drug,
                     settings, trial_size = NULL, verbose = FALSE)
}
npi_1 <- "1000000001"
npi_4 <- "1000000004"

testthat::test_that("claims are summed by doctor and year, OBGYNs only", {
  records <- load_tiny(tiny_files())
  doctor <- records$doctor_years[records$doctor_years$npi == npi_1, ]
  testthat::expect_equal(nrow(doctor), 10)
  in_2019 <- doctor[doctor$service_year == 2019, ]
  testthat::expect_equal(c(in_2019$drug_claims, in_2019$class_claims,
                           in_2019$total_claims), c(12, 42, 92))
  testthat::expect_false("9999999999" %in% records$doctor_years$npi)
  testthat::expect_equal(anyDuplicated(records$doctor_years[c("npi", "service_year")]), 0)
})

testthat::test_that("a drug in the second product field counts once, spaces and all", {
  records <- load_tiny(tiny_files(toy_payment(npi_4, "2017-03-01", "Gemtesa", "GEMTESA")))
  early <- records$payment_months[records$payment_months$npi == "1000000002" &
    records$payment_months$payment_month == as.Date("2014-02-01"), ]
  testthat::expect_equal(c(early$n_payments, early$n_drug, early$n_related, early$n_other),
                         c(1, 1, 1, 0))
  twice_named <- records$payment_months[records$payment_months$npi == npi_4, ]
  testthat::expect_equal(twice_named$n_drug, 1)
  # The even share: half of $15 where two products are named, all of it here.
  shares <- records$payment_details
  testthat::expect_equal(shares$dollars[shares$npi == "1000000002"], 7.5)
  testthat::expect_equal(shares$dollars[shares$npi == npi_4], 15)
})

testthat::test_that("null and empty product names are no payment about anything", {
  records <- load_tiny(tiny_files(dplyr::bind_rows(
    toy_payment(npi_4, "2017-03-01", NA_character_), toy_payment(npi_4, "2017-04-01", "")),
    toy_claim(npi_4, 2016, NA_character_, 11)))
  months <- records$payment_months[records$payment_months$npi == npi_4, ]
  testthat::expect_equal(sum(months$n_payments), 2)
  testthat::expect_equal(sum(months$n_drug + months$n_other + months$n_related), 0)
  year_2016 <- records$doctor_years[records$doctor_years$npi == npi_4 &
                                      records$doctor_years$service_year == 2016, ]
  testthat::expect_equal(year_2016$total_claims, 30 + 50 + 11)
  testthat::expect_equal(year_2016$drug_claims, 0)
})

testthat::test_that("hall of shame: joining the names never adds a row", {
  # Two spellings of one drug in one year, a duplicated file row and a name that is
  # both a brand and a generic must be added up, not multiplied.
  repeated <- dplyr::bind_rows(
    toy_claim(npi_4, 2020, "Vibegron", 12), toy_claim(npi_4, 2020, "Vibegron", 12),
    dplyr::mutate(toy_claim(npi_4, 2020, "Vibegron", 13), brand = "Gemtesa"))
  records <- load_tiny(tiny_files(extra_claims = repeated))
  in_2020 <- records$doctor_years[records$doctor_years$npi == npi_4 &
                                    records$doctor_years$service_year == 2020, ]
  testthat::expect_equal(in_2020$drug_claims, 37)
  testthat::expect_equal(in_2020$total_claims, 80 + 37)
  testthat::expect_equal(anyDuplicated(
    records$payment_months[c("npi", "payment_month")]), 0)
})

testthat::test_that("hall of shame: a hidden count is never read as zero claims", {
  # Medicare leaves a row out below 11 claims. The table says "not visible", the
  # hidden-count analysis tries 0 and 10, and the year stays an active one.
  records <- load_tiny(tiny_files())
  settings <- build_settings(drug_a, study_rules())
  hidden_year <- records$doctor_years[records$doctor_years$npi == npi_1 &
                                        records$doctor_years$service_year == 2018, ]
  testthat::expect_false(sees_the_drug(hidden_year))
  testthat::expect_equal(count_claims(0)(hidden_year), 0)
  testthat::expect_equal(count_claims(10)(hidden_year), 10)
  testthat::expect_equal(hidden_year$total_claims, 80)
  testthat::expect_true(settings$need_class_drug)
})

testthat::test_that("hall of shame: 2013 and 2014 payments link by profile ID", {
  toy_files <- tiny_files(toy_payment(npi_4, "2013-09-15", "Gemtesa"))
  unlinked <- load_tiny(toy_files)
  testthat::expect_false(npi_4 %in% unlinked$payment_months$npi)
  testthat::expect_equal(c(unlinked$link_summary$profiles, unlinked$link_summary$linked),
                         c(2, 1))
  link_file <- tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(Physician_Profile_ID = paste0("P", npi_4), NPI = npi_4),
                   link_file)
  testthat::expect_true(npi_4 %in% load_tiny(toy_files,
    link_paths = link_file)$payment_months$npi)
})

testthat::test_that("a profile ID with two NPIs is left out and counted", {
  records <- load_tiny(tiny_files(dplyr::bind_rows(
    toy_payment(npi_4, "2013-09-15", "Gemtesa"), toy_payment(npi_4, "2017-09-15", "Osphena"),
    dplyr::mutate(toy_payment("1000000003", "2018-09-15", "Osphena"),
                  profile_id = paste0("P", npi_4)))))
  testthat::expect_equal(records$link_summary$conflicting, 1)
  testthat::expect_false(any(records$payment_months$payment_month < as.Date("2014-01-01")))
})

testthat::test_that("hall of shame: NA in the reference list means missing", {
  traits <- load_tiny(tiny_files())$doctor_traits
  testthat::expect_equal(traits$subspecialty[order(traits$npi)],
                         c("General", "Unknown", "Other", "General"))
  testthat::expect_equal(traits$gender[order(traits$npi)], c("F", "M", "Unknown", "F"))
})

testthat::test_that("the names table shows what counted and hides small groups", {
  shown <- show_names_found(load_tiny(tiny_files())$names_found)
  testthat::expect_setequal(shown$product_name[shown$source == "payments"], "gemtesa")
  testthat::expect_true(all(shown$n_doctors == "1 to 10"))
  testthat::expect_true(all(is.na(shown$n_payments)))
})

testthat::test_that("a missing or wrong kind of Part D file stops the run", {
  toy_files <- tiny_files()
  by_provider <- write_toy_database(list(
    MUP_DPR_RY24_P04_V10_DY22_NPI_csv = tibble::tibble(PRSCRBR_NPI = "1", Tot_Clms = 1)))
  connection <- open_databases(c(payments = toy_files$payments, partd = by_provider))
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
  settings <- build_settings(drug_a, study_rules())
  testthat::expect_error(describe_sources(connection, settings, FALSE), "Part D by drug")
  settings$data_years <- 2013:2024
  testthat::expect_error(describe_sources(connection, settings, FALSE), "last_year = 2022")
})

testthat::test_that("candidate drugs are counted on each side, never together", {
  toy_files <- make_drug_world(300, random_seed = 2)
  list_path <- file.path(tempfile("candidates"), "candidates.csv")
  candidates <- list_candidate_drugs(
    smallest_doctors = 11, reference_path = toy_files$reference, table_path = list_path,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    verbose = FALSE)
  testthat::expect_named(candidates, c("product_name", "doctors_paid", "first_year_paid",
    "last_year_paid", "doctors_prescribing", "first_year_prescribed",
    "last_year_prescribed"))
  testthat::expect_true(all(c("myrbetriq", "osphena", "prolia") %in%
                              candidates$product_name))
  testthat::expect_equal(candidates$doctors_prescribing[
    candidates$product_name == "prolia"], "0")
  testthat::expect_false(is.unsorted(rev(candidates$doctors_paid)))
  testthat::expect_true(file.exists(list_path))
  testthat::expect_error(list_candidate_drugs(smallest_doctors = 5), "over 10")
})

testthat::test_that("the 2023 and 2024 loader refuses the wrong file", {
  folder <- tempfile("later")
  dir.create(folder)
  csv_path <- file.path(folder, "MUP_DPR_RY25_P04_V10_DY23_NPIBN.csv")
  readr::write_csv(tibble::tibble(Prscrbr_NPI = "1", Prscrbr_State_Abrvtn = "CO",
    Prscrbr_Type = "x", Brnd_Name = "x", Gnrc_Name = "x", Tot_Clms = 11), csv_path)
  connection <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
  testthat::expect_error(load_later_partd(csv_path, connection, 100, FALSE),
                         "by provider")
  loaded <- load_later_partd(csv_path, connection, 1, FALSE)
  testthat::expect_equal(c(loaded$service_year, loaded$n_rows), c(2023, 1))
})
