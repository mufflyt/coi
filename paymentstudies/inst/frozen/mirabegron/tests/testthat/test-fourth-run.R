# Addendum 4 from start to finish, on invented doctors in files laid out like the
# real ones. A first Gemtesa payment is followed by Gemtesa claims, and nothing
# follows a Vesicare payment.
settings <- study_settings()
settings$bootstrap_samples <- 6
input_file <- \(file_name) testthat::test_path("..", "..", "inputs", file_name)

fourth_files <- function() {
  invented <- simulate_study_records(1200, true_gain = 0.15, random_seed = 9)
  everyone <- invented$doctor_traits$npi
  doctor_years <- invented$doctor_years
  gemtesa_paid <- everyone[1:240]
  gemtesa_years <- rep(2021:2023, length.out = 240)
  vesicare_paid <- everyone[301:600]
  paid_on <- \(npi, years, product, ...) toy_payment(npi, sprintf("%d-04-02", years),
                                                    product, ...)
  toy_payments <- dplyr::bind_rows(
    toy_payment(invented$payment_months$npi, invented$payment_months$payment_month,
                "MYRBETRIQ"),
    paid_on(gemtesa_paid, gemtesa_years, "GEMTESA"),
    paid_on(vesicare_paid, rep(2015:2017, 100), "Vesicare"),
    paid_on(everyone[601:800], rep(2019:2021, length.out = 200), "Osphena"),
    paid_on(everyone[801:820], 2020, "Intrarosa"),
    # Named with the cream it counts, and without it it doesn't.
    paid_on(everyone[821:920], rep(2015:2019, 20), "PREMARIN VAGINAL CREAM", "Estring"),
    paid_on(everyone[921:1000], 2016, "Premarin"),
    paid_on(everyone[1:900], 2016, "Osteoporosis pamphlet"),
    paid_on(everyone[1:300], 2013, "Prolia"))
  toy_payments$nature <- "Food and Beverage"
  myrbetriq <- dplyr::filter(doctor_years, .data$myrbetriq_claims > 0)
  all_years <- tidyr::expand_grid(npi = everyone, service_year = 2013:2024)
  toy_claims <- dplyr::bind_rows(
    toy_claim(all_years$npi, all_years$service_year, "Oxybutynin Chloride", 30),
    toy_claim(myrbetriq$npi, myrbetriq$service_year, "Mirabegron", 15),
    toy_claim(gemtesa_paid[1:200], gemtesa_years[1:200] + 1, "Vibegron", 15),
    toy_claim(rep(everyone[seq(1, 1200, 4)], each = 6), rep(2013:2018, 300),
              "Solifenacin Succinate", 14),
    dplyr::mutate(toy_claim(rep(everyone[seq(1, 1200, 3)], each = 9),
                            rep(2014:2022, 400), "Estradiol", 13), brand = "Estring"),
    dplyr::mutate(toy_claim(everyone[1:500], 2016, "Risedronate Sodium", 12),
                  brand = "Actonel"),
    toy_claim(everyone[1:700], 2015, "Metronidazole", 12))
  toy_reference <- tibble::tibble(npi = everyone, subspecialty = "Generalist",
    gender = invented$doctor_traits$gender,
    vesicare_2019_files = as.numeric(everyone %in% vesicare_paid))
  toy_files <- build_toy_files(toy_payments, toy_claims, toy_reference)
  toy_files$later <- build_later_file(dplyr::filter(toy_claims, .data$service_year > 2022))
  toy_files
}

run_fourth <- function(toy_files, step, table_folder, locked_path = "none.csv",
                       with_later = TRUE) {
  run_fourth_addendum(
    step = step, reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), other_drugs_path = input_file("other_drugs.csv"),
    protocol_classes_path = input_file("protocol_classes.csv"),
    districts_path = input_file("acog_districts.csv"), locked_path = locked_path,
    table_folder = table_folder, settings = settings, smallest_subgroup = 50,
    trial_doctors = 400,
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd,
                       if (with_later) c(partd_later = toy_files$later)),
    open_connection = connect_for_tests, verbose = FALSE)
}

testthat::test_that("the fourth addendum runs behind the lock and reads each part", {
  skip_without_duckdb()
  toy_files <- fourth_files()
  main_folder <- tempfile("tables")
  fourth_folder <- tempfile("tables_fourth")
  sources <- c(toy_files$payments, toy_files$partd, toy_files$later)
  fingerprints <- tools::md5sum(sources)
  run_myrbetriq_study(
    step = "full", reference_path = toy_files$reference, link_paths = character(),
    payment_class_path = toy_class_path(), table_folder = main_folder,
    settings = settings, database_paths = c(payments = toy_files$payments,
                                            partd = toy_files$partd),
    open_connection = connect_for_tests, verbose = FALSE)
  locked_path <- file.path(main_folder, "estimates.csv")
  locked <- readr::read_csv(locked_path, show_col_types = FALSE)

  testthat::expect_named(run_fourth(toy_files, "trial", fourth_folder), "checks")
  testthat::expect_false(dir.exists(fourth_folder))

  full <- run_fourth(toy_files, "full", fourth_folder, locked_path)
  testthat::expect_setequal(list.files(fourth_folder), paste0(
    c("long_trend", "long_trend_bounds", "long_trend_summary", "hidden_counts",
      "other_drugs", "protocol_comparison", "fourth_reading"), ".csv"))

  # Part 1 holds no more doctors than the main analysis's 2017 to 2021 groups.
  testthat::expect_equal(full$long_trend$event_year, -4:1)
  yearly <- readr::read_csv(file.path(main_folder, "yearly_groups.csv"),
                            show_col_types = FALSE)
  testthat::expect_equal(as.numeric(full$long_summary$paid_doctors[1]),
    sum(as.numeric(yearly$paid_doctors[yearly$comparison_id >= 2017])))

  # Part 2: ten times the main result separates the two versions.
  main_claims <- dplyr::filter(full$claims, .data$part == "Main")
  testthat::expect_equal(main_claims$difference[1] - main_claims$difference[2],
                         10 * locked$difference[1])

  # Part 3: the built-in gain is found, and only there.
  drugs <- full$other_drugs
  gemtesa <- dplyr::filter(drugs, .data$analysis == "Gemtesa")
  testthat::expect_true(gemtesa$difference > 0.6)
  testthat::expect_equal(gemtesa$payment_years, "2021 to 2023")
  testthat::expect_equal(gemtesa$trend, 0)
  testthat::expect_equal(as.numeric(gemtesa$paid_doctors), 240)
  vesicare <- dplyr::filter(drugs, .data$analysis == "Vesicare")
  testthat::expect_equal(as.numeric(vesicare$paid_doctors), 300)
  testthat::expect_equal(vesicare$difference, 0, tolerance = 1e-8)
  intrarosa <- dplyr::filter(drugs, .data$analysis == "Intrarosa")
  testthat::expect_true(is.na(intrarosa$difference))
  testthat::expect_match(intrarosa$reading, "^No estimate")
  # Premarin without the cream named isn't a payment about a vaginal estrogen.
  estrogens <- dplyr::filter(drugs, .data$analysis == "Vaginal estrogens")
  testthat::expect_equal(as.numeric(estrogens$paid_doctors), 100)
  testthat::expect_equal(sum(drugs$in_holm), 5)

  # Part 4: eight classes, two kinds of payment, and a reason where nothing can run.
  protocol <- full$protocol
  testthat::expect_equal(nrow(protocol), 16)
  testthat::expect_equal(unique(protocol$note[protocol$class == "Antiviral"]),
                         "No payment named a listed drug")
  bladder <- dplyr::filter(protocol, grepl("overactive bladder", .data$class),
                           .data$payment == "Payment naming a drug of the class")
  testthat::expect_equal(as.numeric(bladder$paid_doctors), 300)

  testthat::expect_equal(tools::md5sum(sources), fingerprints)
  written_text <- purrr::map_chr(list.files(fourth_folder, full.names = TRUE),
                                 readr::read_file)
  testthat::expect_false(any(stringr::str_detect(written_text, "\\b1[0-9]{9}\\b")))

  readr::write_csv(dplyr::mutate(locked, difference = .data$difference + 0.01),
                   locked_path)
  testthat::expect_error(run_fourth(toy_files, "full", tempfile(), locked_path),
                         "Nothing more was run")
})

testthat::test_that("without the later files Gemtesa is read for 2021 and says so", {
  skip_without_duckdb()
  toy_files <- fourth_files()
  short_settings <- utils::modifyList(settings, list(bootstrap_samples = 2))
  connection <- connect_for_tests(c(payments = toy_files$payments,
                                    partd = toy_files$partd))
  sources <- describe_sources(connection, short_settings, FALSE)
  testthat::expect_null(describe_later_partd(connection, FALSE))
  records <- load_study_records(connection, sources, toy_files$reference, character(),
                                toy_class_path(), short_settings, NULL, FALSE)
  other_records <- load_other_records(connection, sources, NULL,
    input_file("other_drugs.csv"), toy_class_path(), records$reference_doctors, FALSE)
  testthat::expect_equal(max(other_records$doctor_years$service_year), 2022)
  # The reloaded main columns are the main run's, row for row.
  testthat::expect_equal(
    other_records$doctor_years[names(records$doctor_years)], records$doctor_years)
  drugs <- estimate_other_drugs(other_records, short_settings, 50,
                                other_records$partd_years, FALSE)
  gemtesa <- dplyr::filter(drugs, .data$analysis == "Gemtesa")
  testthat::expect_equal(gemtesa$paid_doctors, 80)
  testthat::expect_equal(gemtesa$note, "Medicare files missing for 2023 and 2024")
  # Hall of shame: a brand and a generic name on one row must not count twice.
  testthat::expect_true(all(other_records$doctor_years$claims_vesicare %in% c(0, 14)))
})
