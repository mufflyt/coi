# Invented records only. No real doctor appears in any test.

# A test connection. Uses the duckdb package when it is installed. Otherwise the
# class below sends the same SQL to the duckdb command-line program.
connect_for_tests <- function(database_paths) {
  attach_sql <- purrr::imap_chr(database_paths, \(path, alias)
    paste0("ATTACH '", path, "' AS ", alias, " (READ_ONLY);"))
  if (requireNamespace("duckdb", quietly = TRUE)) return(open_databases(database_paths))
  methods::new("DuckdbProgram", work_file = tempfile(fileext = ".duckdb"),
               setup_sql = paste(attach_sql, collapse = " "))
}

run_in_program <- function(work_file, setup_sql, sql) {
  script_file <- tempfile(fileext = ".sql")
  answer_file <- tempfile(fileext = ".csv")
  writeLines(c(".mode csv", ".headers on", ".nullvalue ''", setup_sql,
               paste0(".output ", answer_file), paste0(sql, ";")), script_file)
  status <- system2("duckdb", c("-bail", shQuote(work_file)),
                    stdin = script_file, stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(status, "status"))) stop(paste(status, collapse = "\n"))
  if (!file.exists(answer_file) || file.size(answer_file) == 0) return(data.frame())
  # Only an empty field is missing here, as with the duckdb package. Reading the
  # text NA as missing would hide a file that DuckDB has read wrongly.
  answer <- readr::read_csv(answer_file, show_col_types = FALSE, na = "",
                            col_types = readr::cols(.default = "c"))
  id_columns <- intersect(names(answer), c("npi", "NPI", "profile_id"))
  as.data.frame(dplyr::mutate(answer, dplyr::across(-dplyr::all_of(id_columns),
                                      \(values) readr::parse_guess(values, na = ""))))
}

loadNamespace("DBI")
methods::setClass("DuckdbProgram",
                  contains = structure("DBIConnection", package = "DBI"),
                  slots = c(work_file = "character", setup_sql = "character"))
methods::setMethod(DBI::dbGetQuery, c("DuckdbProgram", "character"),
  function(conn, statement, ...) run_in_program(conn@work_file, conn@setup_sql, statement))
methods::setMethod(DBI::dbExecute, c("DuckdbProgram", "character"),
  function(conn, statement, ...) run_in_program(conn@work_file, conn@setup_sql, statement))
methods::setMethod(DBI::dbDisconnect, "DuckdbProgram", function(conn, ...) invisible(TRUE))
methods::setMethod(DBI::dbWriteTable, c("DuckdbProgram", "character", "data.frame"),
  function(conn, name, value, ...) {
    csv_file <- tempfile(fileext = ".csv")
    readr::write_csv(value, csv_file, na = "")
    DBI::dbExecute(conn, paste0("CREATE OR REPLACE TABLE ", name,
      " AS SELECT * FROM read_csv('", csv_file, "', all_varchar = true, header = true)"))
  })

skip_without_duckdb <- function() {
  testthat::skip_if(!requireNamespace("duckdb", quietly = TRUE) &&
                      !nzchar(Sys.which("duckdb")), "duckdb is not available")
}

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
  if (requireNamespace("duckdb", quietly = TRUE)) {
    connection <- DBI::dbConnect(duckdb::duckdb(), database_file)
    on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
    purrr::walk(create_sql, \(sql) DBI::dbExecute(connection, sql))
  } else {
    purrr::walk(create_sql, \(sql) run_in_program(database_file, "", sql))
  }
  database_file
}

# Payment rows in CMS's layout for a program year: no NPI column in 2013 or
# 2014, and Physician_NPI in 2015.
lay_out_payments <- function(toy_payments, program_year) {
  products <- toy_payments$product
  if (!"nature" %in% names(toy_payments)) toy_payments$nature <- NA_character_
  other_products <- toy_payments$second_product
  if (!"specialty" %in% names(toy_payments)) toy_payments$specialty <-
    rep("Allopathic & Osteopathic Physicians|Obstetrics & Gynecology", nrow(toy_payments))
  if (program_year <= 2015) {
    early_layout <- tibble::tibble(
      Physician_Profile_ID = toy_payments$profile_id,
      Physician_Specialty = toy_payments$specialty,
      Date_of_Payment = format(toy_payments$payment_date, "%m/%d/%Y"),
      Total_Amount_of_Payment_USDollars = "15.00",
      Nature_of_Payment_or_Transfer_of_Value = toy_payments$nature,
      Name_of_Associated_Covered_Drug_or_Biological1 = products,
      Name_of_Associated_Covered_Drug_or_Biological2 = other_products,
      Name_of_Associated_Covered_Device_or_Medical_Supply1 = NA_character_)
    if (program_year == 2015) early_layout$Physician_NPI <- toy_payments$npi
    return(early_layout)
  }
  tibble::tibble(
    Covered_Recipient_Profile_ID = toy_payments$profile_id,
    Covered_Recipient_NPI = toy_payments$npi,
    Covered_Recipient_Specialty_1 = toy_payments$specialty,
    Date_of_Payment = format(toy_payments$payment_date, "%m/%d/%Y"),
    Total_Amount_of_Payment_USDollars = "15.00",
    Nature_of_Payment_or_Transfer_of_Value = toy_payments$nature,
    Name_of_Drug_or_Biological_or_Device_or_Medical_Supply_1 = products,
    Name_of_Drug_or_Biological_or_Device_or_Medical_Supply_2 = other_products)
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
  claim_tables <- purrr::map(
    rlang::set_names(2013:2022, toy_partd_table_name(2013:2022)),
    \(service_year) toy_claims |>
      dplyr::filter(.data$service_year == !!service_year) |>
      dplyr::transmute(
        Prscrbr_NPI = .data$npi, Prscrbr_State_Abrvtn = .data$state,
        Prscrbr_Type = .data$medicare_type, Brnd_Name = .data$brand,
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

# Doctor-year records as load_study_records() returns them, for the tests that
# need no database.
toy_doctor_years <- function(npi, years = 2013:2022, prescribes_in = integer()) {
  tibble::tibble(npi = npi, service_year = years, total_claims = 100,
                 bladder_claims = 20,
                 myrbetriq_claims = dplyr::if_else(years %in% prescribes_in, 15, 0),
                 state = "CO")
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
      total_claims = 300, bladder_claims = round(exp(3 + 0.5 * .data$log_volume)),
      myrbetriq_claims = dplyr::if_else(.data$prescribes, 15, 0), state = "CO") |>
    dplyr::select("npi", "service_year", "total_claims", "bladder_claims",
                  "myrbetriq_claims", "state")
  payment_months <- doctors |>
    dplyr::filter(.data$ever_paid) |>
    dplyr::transmute(.data$npi,
      payment_month = as.Date(sprintf("%d-%02d-01", .data$first_year,
                                      sample(1:12, dplyr::n(), TRUE))),
      n_payments = 1, n_myrbetriq = 1, n_vesicare = 0, n_other = 0)
  list(doctor_years = doctor_years, payment_months = payment_months,
       doctor_traits = doctors |>
         dplyr::select("npi", "subspecialty", "gender", "region"))
}

toy_class_path <- function() testthat::test_path("..", "..", "inputs", "Payment_Class.csv")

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
  connection <- if (requireNamespace("duckdb", quietly = TRUE))
    DBI::dbConnect(duckdb::duckdb(), later_path) else
      methods::new("DuckdbProgram", work_file = later_path, setup_sql = "")
  loaded <- load_later_partd(csv_paths, connection, smallest_rows = 100, verbose = FALSE)
  testthat::expect_equal(loaded$service_year, 2023:2024)
  testthat::expect_equal(loaded$n_rows[2], sum(later_claims$service_year == 2024))
  testthat::expect_error(load_later_partd(csv_paths[1], connection, smallest_rows = 1e6,
                                          verbose = FALSE), "Is it the file by provider")
  DBI::dbDisconnect(connection, shutdown = TRUE)
  later_path
}
