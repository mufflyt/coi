# Invented records only. No real doctor appears in any test.

# Writes named tables to a new DuckDB file, every column as text, as the real
# payments database stores them.
write_toy_database <- function(toy_tables) {
  database_file <- tempfile(fileext = ".duckdb")
  create_sql <- purrr::imap_chr(toy_tables, \(toy_table, table_name) {
    csv_file <- tempfile(fileext = ".csv")
    readr::write_csv(toy_table, csv_file, na = "")
    paste0("CREATE TABLE \"", table_name, "\" AS SELECT * FROM read_csv('",
           csv_file, "', all_varchar = true, header = true)")
  })
  connection <- DBI::dbConnect(duckdb::duckdb(), database_file)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
  purrr::walk(create_sql, \(sql) DBI::dbExecute(connection, sql))
  database_file
}

# Payment rows in CMS's layout for a program year: no NPI column in 2013 or
# 2014, and Physician_NPI in 2015.
lay_out_payments <- function(toy_payments, program_year) {
  products <- toy_payments$product
  if (!"nature" %in% names(toy_payments)) toy_payments$nature <- NA_character_
  if (!"dollars" %in% names(toy_payments)) toy_payments$dollars <- 15
  other_products <- toy_payments$second_product
  if (!"maker" %in% names(toy_payments)) toy_payments$maker <- "Pharma One Inc."
  if (!"last_name" %in% names(toy_payments)) toy_payments$last_name <- "Doe"
  if (!"device" %in% names(toy_payments)) toy_payments$device <- NA_character_
  if (!"ndc" %in% names(toy_payments)) toy_payments$ndc <- NA_character_
  if (!"second_ndc" %in% names(toy_payments)) toy_payments$second_ndc <- NA_character_
  more_columns <- tibble::tibble(
    Record_ID = as.character(program_year * 1e6 + seq_len(nrow(toy_payments))),
    Applicable_Manufacturer_or_Applicable_GPO_Making_Payment_Name = toy_payments$maker)
  if (program_year <= 2015) {
    early_layout <- tibble::tibble(
      more_columns, Physician_Last_Name = toy_payments$last_name,
      Physician_Profile_ID = toy_payments$profile_id,
      Physician_Specialty = "Allopathic & Osteopathic Physicians|Obstetrics & Gynecology",
      Date_of_Payment = format(toy_payments$payment_date, "%m/%d/%Y"),
      Total_Amount_of_Payment_USDollars = sprintf("%.2f", toy_payments$dollars),
      Nature_of_Payment_or_Transfer_of_Value = toy_payments$nature,
      Name_of_Associated_Covered_Drug_or_Biological1 = products,
      Name_of_Associated_Covered_Drug_or_Biological2 = other_products,
      Name_of_Associated_Covered_Device_or_Medical_Supply1 = toy_payments$device,
      NDC_of_Associated_Covered_Drug_or_Biological1 = toy_payments$ndc,
      NDC_of_Associated_Covered_Drug_or_Biological2 = toy_payments$second_ndc)
    if (program_year == 2015) early_layout$Physician_NPI <- toy_payments$npi
    return(early_layout)
  }
  tibble::tibble(
    more_columns, Covered_Recipient_Last_Name = toy_payments$last_name,
    Covered_Recipient_Profile_ID = toy_payments$profile_id,
    Covered_Recipient_NPI = toy_payments$npi,
    Covered_Recipient_Specialty_1 = "Allopathic & Osteopathic Physicians|Obstetrics & Gynecology",
    Date_of_Payment = format(toy_payments$payment_date, "%m/%d/%Y"),
    Total_Amount_of_Payment_USDollars = sprintf("%.2f", toy_payments$dollars),
    Nature_of_Payment_or_Transfer_of_Value = toy_payments$nature,
    Name_of_Drug_or_Biological_or_Device_or_Medical_Supply_1 = products,
    Name_of_Drug_or_Biological_or_Device_or_Medical_Supply_2 = other_products,
    Associated_Drug_or_Biological_NDC_1 = toy_payments$ndc,
    Associated_Drug_or_Biological_NDC_2 = toy_payments$second_ndc)
}

toy_partd_table_name <- function(service_year) {
  sprintf("MUP_DPR_RY24_P04_V10_DY%02d_NPIBN_csv", service_year - 2000)
}

# Two DuckDB files plus a reference list, from tidy invented records.
build_toy_files <- function(toy_payments, toy_claims, toy_reference) {
  payment_tables <- purrr::map(rlang::set_names(2013:2024, paste0("op_", 2013:2024)),
    \(program_year) toy_payments |>
      dplyr::filter(as.integer(format(.data$payment_date, "%Y")) == program_year) |>
      lay_out_payments(program_year))
  if (!"last_name" %in% names(toy_claims)) toy_claims$last_name <- "Doe"
  claim_tables <- purrr::map(
    rlang::set_names(2013:2022, toy_partd_table_name(2013:2022)),
    \(service_year) toy_claims |>
      dplyr::filter(.data$service_year == !!service_year) |>
      dplyr::transmute(
        Prscrbr_NPI = .data$npi, Prscrbr_Last_Org_Name = .data$last_name,
        Prscrbr_State_Abrvtn = .data$state, Prscrbr_Type = .data$medicare_type, Brnd_Name = .data$brand,
        Gnrc_Name = .data$generic, Tot_Clms = .data$claims))
  reference_file <- tempfile(fileext = ".csv")
  readr::write_csv(toy_reference, reference_file)
  list(payments = write_toy_database(payment_tables),
       partd = write_toy_database(claim_tables), reference = reference_file)
}

toy_payment <- function(npi, payment_date, product, second_product = NA_character_) {
  tibble::tibble(npi = npi, profile_id = paste0("P", npi),
                 payment_date = as.Date(payment_date), product = product,
                 second_product = second_product)
}

toy_claim <- function(npi, service_year, generic, claims = 20,
                      medicare_type = "Obstetrics & Gynecology", state = "CO") {
  tibble::tibble(npi = npi, service_year = service_year, brand = generic,
                 generic = generic, claims = claims,
                 medicare_type = medicare_type, state = state)
}

# A larger invented world with a known answer. Doctors who write more bladder
# drug claims are both paid more often and growing faster, so an unadjusted
# comparison is too large and the adjusted one should recover true_gain.
simulate_study_records <- function(n_doctors = 3000, true_gain = 0.10,
                                   random_seed = 1) {
  set.seed(random_seed)
  doctors <- tibble::tibble(
    npi = sprintf("1%09d", seq_len(n_doctors)),
    log_volume = stats::rnorm(n_doctors),
    gender = sample(c("F", "M"), n_doctors, TRUE),
    subspecialty = sample(c("General", "Urogynecology"), n_doctors, TRUE, c(.9, .1)),
    region = sample(c("South", "West"), n_doctors, TRUE),
    ever_paid = stats::runif(n_doctors) < stats::plogis(-0.8 + 0.9 * .data$log_volume),
    first_year = dplyr::if_else(.data$ever_paid,
                                sample(2015:2021, n_doctors, TRUE), NA_integer_),
    taste = stats::runif(n_doctors))
  doctor_years <- tidyr::expand_grid(npi = doctors$npi, service_year = 2013:2022) |>
    dplyr::left_join(doctors, by = "npi") |>
    dplyr::mutate(
      chance = 0.12 + 0.05 * .data$log_volume +
        (.data$service_year - 2013) * (0.015 + 0.012 * .data$log_volume) +
        dplyr::if_else(!is.na(.data$first_year) &
                         .data$service_year > .data$first_year, true_gain, 0),
      prescribes = .data$taste < pmin(pmax(.data$chance, 0), 1),
      total_claims = 300, class_claims = round(exp(3 + 0.5 * .data$log_volume)),
      drug_claims = dplyr::if_else(.data$prescribes, 15, 0), state = "CO") |>
    dplyr::select("npi", "service_year", "total_claims", "class_claims",
                  "drug_claims", "state")
  payment_months <- doctors |>
    dplyr::filter(.data$ever_paid) |>
    dplyr::transmute(.data$npi,
      payment_month = as.Date(sprintf("%d-%02d-01", .data$first_year,
                                      sample(1:12, dplyr::n(), TRUE))),
      n_payments = 1, n_drug = 1, n_related = 0, n_vesicare = 0, n_other = 0)
  list(doctor_years = doctor_years, payment_months = payment_months,
       doctor_traits = doctors |>
         dplyr::select("npi", "subspecialty", "gender", "region"))
}


# One invented world with many drugs, laid out like the real files, 2013 to 2024. Used
# both here and by tests/make_locked_answers.R, which runs the locked mirabegron code
# on it. A first Gemtesa payment is followed by Gemtesa claims, and nothing follows a
# Vesicare payment. The payments take the amounts in turn, and with paid_again some
# doctors get a second and a third one about mirabegron. filed_elsewhere is how many of
# the listed doctors Medicare files under urology.
make_drug_world <- function(n_doctors = 1200, random_seed = 9,
                            amounts = c(12, 18, 27, 44, 90, 160, 21),
                            paid_again = TRUE, filed_elsewhere = 0) {
  invented <- simulate_study_records(n_doctors, true_gain = 0.15,
                                     random_seed = random_seed)
  traits <- invented$doctor_traits
  everyone <- traits$npi
  doctor_years <- invented$doctor_years
  part <- \(from, to) everyone[seq(ceiling(from * n_doctors) + 1, floor(to * n_doctors))]
  paid_on <- \(npi, years, product, ...) toy_payment(
    npi, sprintf("%d-04-02", rep(years, length.out = length(npi))), product, ...)
  first_paid <- invented$payment_months
  second_time <- first_paid[seq(1, nrow(first_paid), 3), ][paid_again, ]
  third_time <- second_time[seq_len(nrow(second_time)) %% 2 == 0, ]
  gemtesa_paid <- part(0, 0.2)
  gemtesa_years <- rep(2021:2023, length.out = length(gemtesa_paid))
  vesicare_paid <- part(0.25, 0.5)
  toy_payments <- dplyr::bind_rows(
    dplyr::mutate(toy_payment(first_paid$npi, first_paid$payment_month, "MYRBETRIQ"),
                  nature = "Food and Beverage"),
    dplyr::mutate(toy_payment(second_time$npi, second_time$payment_month + 20,
                              "MYRBETRIQ", "Vesicare"), nature = "Consulting Fee"),
    dplyr::mutate(toy_payment(third_time$npi, third_time$payment_month + 25,
                              "MYRBETRIQ"), nature = "Food and Beverage"),
    paid_on(gemtesa_paid, gemtesa_years, "GEMTESA"),
    paid_on(vesicare_paid, 2015:2017, "Vesicare"),
    paid_on(part(0.5, 0.67), 2019:2021, "Osphena"),
    paid_on(part(0.67, 0.68), 2019:2021, "Intrarosa"),
    # Premarin counts when the payment names the cream, and otherwise doesn't.
    paid_on(part(0.68, 0.76), 2015:2021, "PREMARIN VAGINAL CREAM", "Estring"),
    paid_on(part(0.76, 0.83), 2016, "Premarin"),
    paid_on(part(0, 0.75), 2016, "Osteoporosis pamphlet"),
    paid_on(part(0, 0.75), 2017:2020, "Prolia"),
    paid_on(part(0, 0.25), 2013, "Prolia"),
    # Already paid about the drug in the clean period, so never "newly paid".
    # A later payment with an NPI links their earlier ones.
    paid_on(part(0.95, 1), 2014, "Myrbetriq"), paid_on(part(0.9, 0.95), 2014, "Vesicare"),
    paid_on(part(0.9, 1), 2018, "Bone density scanner"))
  toy_payments$dollars <- rep(amounts, length.out = nrow(toy_payments))
  toy_payments$nature <- dplyr::coalesce(toy_payments$nature, "Food and Beverage")
  with_drug <- dplyr::filter(doctor_years, .data$drug_claims > 0)
  # Some doctors write no bladder drug in 2013 and 2014, and some are away for a year.
  no_early_class <- everyone[seq(5, n_doctors, 9)]
  class_rows <- dplyr::filter(doctor_years, !(.data$npi %in% no_early_class &
                                                .data$service_year <= 2014))
  # A doctor's own chance for a drug, in one year or another, with some growth.
  sometimes <- \(npi, years, chance, ...) {
    every <- tidyr::expand_grid(npi = npi, service_year = years)
    kept <- stats::runif(nrow(every)) < chance + 0.02 * (every$service_year - 2013)
    toy_claim(every$npi[kept], every$service_year[kept], ...)
  }
  toy_claims <- dplyr::bind_rows(
    toy_claim(class_rows$npi, class_rows$service_year, "Oxybutynin Chloride",
              class_rows$class_claims + 11),
    toy_claim(doctor_years$npi, doctor_years$service_year, "Lisinopril", 60),
    toy_claim(rep(everyone, each = 2), rep(2023:2024, n_doctors), "Oxybutynin Chloride",
              30),
    toy_claim(with_drug$npi, with_drug$service_year, "Mirabegron",
              15 + 10 * (with_drug$service_year %% 5)),
    toy_claim(gemtesa_paid[seq_along(gemtesa_paid) %% 6 > 0],
              gemtesa_years[seq_along(gemtesa_paid) %% 6 > 0] + 1, "Vibegron", 15),
    sometimes(everyone, 2013:2022, 0.25, "Solifenacin Succinate", 14),
    dplyr::mutate(sometimes(everyone, 2013:2022, 0.3, "Estradiol", 13),
                  brand = "Estring"),
    dplyr::mutate(sometimes(part(0.4, 0.8), 2018:2022, 0.3, "Ospemifene", 12),
                  brand = "Osphena"),
    dplyr::mutate(sometimes(part(0.6, 0.8), 2018:2022, 0.2, "Prasterone (Dhea)", 11),
                  brand = "Intrarosa"),
    toy_claim(part(0.1, 0.5), 2016:2019 |> rep(length.out = length(part(0.1, 0.5))),
              "Nitrofurantoin Monohyd/M-Cryst", 14),
    toy_claim(part(0, 0.6), 2015, "Metronidazole", 12))
  away <- paste(everyone[seq(3, n_doctors, 11)], 2015:2020)
  toy_claims <- dplyr::filter(toy_claims, !paste(.data$npi, .data$service_year) %in% away)
  elsewhere <- everyone[seq_len(n_doctors) %% 7 == 3][seq_len(filed_elsewhere)]
  toy_claims$medicare_type[toy_claims$npi %in% elsewhere] <- "Urology"
  toy_reference <- dplyr::transmute(traits, .data$npi,
    subspecialty = dplyr::if_else(.data$subspecialty == "General", "Generalist",
      "Female Pelvic Medicine & Reconstructive Surgery"), .data$gender,
    vesicare_2019_files = as.numeric(.data$npi %in% vesicare_paid))
  toy_files <- build_toy_files(toy_payments, toy_claims, toy_reference)
  toy_files$elsewhere <- elsewhere
  toy_files$later <- build_later_file(dplyr::filter(toy_claims, .data$service_year > 2022))
  toy_files
}

# The 2023 and 2024 files go in through the study's own loading step.
build_later_file <- function(later_claims) {
  folder <- tempfile("later")
  dir.create(folder)
  csv_paths <- purrr::map_chr(2023:2024, \(service_year) {
    csv_path <- file.path(folder, sprintf("MUP_DPR_RY%d_P04_V10_DY%d_NPIBN.csv",
                                          service_year - 1998, service_year - 2000))
    later_claims |>
      dplyr::filter(.data$service_year == !!service_year) |>
      dplyr::transmute(Prscrbr_NPI = .data$npi, Prscrbr_City = "Denver",
        Prscrbr_State_Abrvtn = .data$state, Prscrbr_Type = .data$medicare_type,
        Brnd_Name = .data$brand, Gnrc_Name = .data$generic, Tot_Clms = .data$claims) |>
      readr::write_csv(csv_path)
    csv_path
  })
  later_path <- file.path(folder, "later.duckdb")
  connection <- DBI::dbConnect(duckdb::duckdb(), later_path)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
  load_later_partd(csv_paths, connection, smallest_rows = 100, verbose = FALSE)
  later_path
}

# Runs one step on the invented files, writing the choices down first when it is the
# full one.
run_toy <- function(toy_files, drug, step, study_folder = tempfile("study"),
                    rules = quick_rules(), analyses = "all", checked_first = TRUE, ...) {
  choices_path <- file.path(study_folder, "choices.md")
  validation_folder <- file.path(study_folder, "validation")
  if (step %in% c("validate", "full") && !file.exists(choices_path)) {
    write_study_choices(drug, rules, choices_path, verbose = FALSE)
  }
  # The full step wants the real-data checks. Most tests aren't about them.
  if (step == "full" && checked_first && drug$protocol == "common") {
    write_table(tibble::tibble(check = "None", finding = "as expected",
      choices_fingerprint = fingerprint_of(describe_choices(drug, rules))),
      "validity_checks", validation_folder, FALSE)
  }
  run_drug_study(
    drug = drug, step = step, analyses = analyses, reference_path = toy_files$reference,
    table_folder = file.path(study_folder, "tables"),
    validation_folder = validation_folder, choices_path = choices_path,
    rules = rules, bands_path = testthat::test_path("..", "..", "inputs",
                                                    "dollar_bands.csv"),
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd,
      if (drug$last_year > 2022) c(partd_later = toy_files$later)), verbose = FALSE, ...)
}

quick_rules <- function(...) study_rules(bootstrap_samples = 8, ...)

# Invented worlds are small, and their payments mostly come from one company. Tests that
# aren't about the go-or-stop rules let every world pass them.
let_all_go <- function(rules = quick_rules()) {
  rules$smallest_paid_group <- 1
  rules$go_limits[c("alone_stop", "company_stop", "visible_after", "level", "power",
                    "allow_for_weights")] <- list(0, 1, 1, 0.99, 0.5, 0.1)
  rules
}

# Doctor-year records as load_study_records() returns them, for the tests that need
# no database.
toy_doctor_years <- function(npi, years = 2013:2022, prescribes_in = integer()) {
  tibble::tibble(npi = npi, service_year = years, total_claims = 100, class_claims = 20,
                 drug_claims = dplyr::if_else(years %in% prescribes_in, 15, 0),
                 state = "CO")
}
