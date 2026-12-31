# The urologist count from start to finish, on invented doctors in files laid out
# like the real ones.
settings <- study_settings()

urologist_files <- function() {
  invented <- simulate_study_records(500, random_seed = 9)
  obgyns <- invented$doctor_traits$npi
  urologists <- sprintf("2%09d", 1:320)
  both <- "2000000321"
  neurologist <- "2000000322"
  vesicare_paid <- obgyns[101:300]
  toy_payments <- dplyr::bind_rows(
    toy_payment(invented$payment_months$npi, invented$payment_months$payment_month,
                "MYRBETRIQ"),
    toy_payment(vesicare_paid, "2016-04-02", "Vesicare"),
    toy_payment(obgyns, "2017-04-02", "Osteoporosis pamphlet"),
    # A later payment teaches the link between profile ID and NPI.
    toy_payment(c(urologists, both, neurologist), "2018-04-02", "Pamphlet"),
    toy_payment(urologists[1:60], "2013-10-02", "MYRBETRIQ"),
    toy_payment(urologists[61:180], "2016-10-02", "MYRBETRIQ"),
    toy_payment(urologists[181:200], "2022-10-02", "Myrbetriq"),
    toy_payment(both, "2016-10-02", "Myrbetriq"),
    toy_payment(neurologist, "2016-10-02", "Myrbetriq"))
  toy_payments$specialty <- dplyr::case_when(
    toy_payments$npi == neurologist ~
      "Allopathic & Osteopathic Physicians|Psychiatry & Neurology|Neurology",
    startsWith(toy_payments$npi, "2") ~ "Allopathic & Osteopathic Physicians|Urology",
    .default = "Allopathic & Osteopathic Physicians|Obstetrics & Gynecology")
  claims_of <- \(npis, medicare_type) {
    years <- tidyr::expand_grid(npi = npis, service_year = 2013:2024)
    toy_claim(years$npi, years$service_year, "Oxybutynin Chloride", 30,
              medicare_type = medicare_type)
  }
  myrbetriq <- dplyr::filter(invented$doctor_years, .data$myrbetriq_claims > 0)
  toy_claims <- dplyr::bind_rows(
    claims_of(obgyns, "Obstetrics & Gynecology"), claims_of(urologists, "Urology"),
    claims_of(neurologist, "Neurology"),
    dplyr::filter(claims_of(both, "Obstetrics & Gynecology"),
                  .data$service_year == 2013),
    dplyr::filter(claims_of(both, "Urology"), .data$service_year > 2013),
    toy_claim(myrbetriq$npi, myrbetriq$service_year, "Mirabegron", 15))
  toy_reference <- tibble::tibble(npi = obgyns, subspecialty = "Generalist",
    gender = rep(c("F", "M"), length.out = length(obgyns)),
    vesicare_2019_files = as.numeric(obgyns %in% vesicare_paid))
  toy_files <- build_toy_files(toy_payments, toy_claims, toy_reference)
  toy_files$later <- build_later_file(dplyr::filter(toy_claims, .data$service_year > 2022))
  toy_files
}

run_count <- function(toy_files, step, table_folder, locked_path = "none.csv") {
  run_urologist_count(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), locked_path = locked_path,
    table_folder = table_folder, settings = settings, trial_doctors = 300,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd,
                       partd_later = toy_files$later),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the count finds urologists, not neurologists, behind the lock", {
  skip_without_duckdb()
  toy_files <- urologist_files()
  sources <- c(toy_files$payments, toy_files$partd, toy_files$later)
  fingerprints <- tools::md5sum(sources)
  # The locked group sizes, made the way the main analysis makes them.
  connection <- connect_for_tests(c(payments = toy_files$payments,
                                    partd = toy_files$partd))
  obgyn_records <- load_study_records(
    connection, describe_sources(connection, settings, FALSE), toy_files$reference,
    character(), toy_class_path(), settings, NULL, FALSE)
  main_stack <- stack_comparisons(obgyn_records, yearly_comparisons(2015:2021), settings)
  locked <- tibble::tibble(analysis = "Main analysis",
    paid_doctors = dplyr::n_distinct(main_stack$npi[main_stack$paid]),
    comparison_doctors = dplyr::n_distinct(main_stack$npi[!main_stack$paid]))
  locked_path <- tempfile(fileext = ".csv")
  readr::write_csv(locked, locked_path)

  folder <- tempfile("tables_urologists")
  testthat::expect_named(run_count(toy_files, "trial", folder), "lock")
  testthat::expect_false(dir.exists(folder))

  full <- run_count(toy_files, "full", folder, locked_path)
  testthat::expect_setequal(list.files(folder), paste0(
    c("urologist_steps", "urologist_years", "urologist_links", "urologist_reading"),
    ".csv"))
  steps <- full$steps
  # 320 urologists. The one also listed as an OBGYN and the neurologist are out.
  testthat::expect_equal(steps$doctors[steps$step ==
    "Urologists with a visible drug in 2013 or 2014"], "320")
  testthat::expect_equal(steps$doctors[steps$step ==
    "Paid about Myrbetriq by December 2014"], "60")
  testthat::expect_equal(full$years$paid_doctors[full$years$payment_year == 2016], "120")
  testthat::expect_equal(full$years$paid_doctors[full$years$payment_year == 2022], "20")
  testthat::expect_equal(full$links$linked_share, 1)
  testthat::expect_match(full$reading$reading[1], "^Pilot at most")

  # No table has anything about prescribing, and no doctor is written out.
  written_text <- purrr::map_chr(list.files(folder, full.names = TRUE), readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b[12][0-9]{9}\\b")))
  testthat::expect_false(any(stringr::str_detect(written_text, "prescrib|claims")))
  testthat::expect_equal(tools::md5sum(sources), fingerprints)

  readr::write_csv(dplyr::mutate(locked, paid_doctors = .data$paid_doctors + 1),
                   locked_path)
  testthat::expect_error(run_count(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
})
