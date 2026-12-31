# Opens an empty working database in memory and attaches both source files
# read-only, so nothing on the drive can change. Memory, threads and spill space
# are capped to leave room for other work on the same computer.
#' @importFrom DBI dbConnect dbExecute
#' @importFrom purrr iwalk walk
#' @noRd
open_databases <- function(database_paths) {
  connection <- DBI::dbConnect(duckdb::duckdb())
  temporary_folder <- gsub("'", "''", tempdir())
  purrr::walk(c("SET memory_limit = '8GB'", "SET threads = 4",
                "SET max_temp_directory_size = '4GB'",
                paste0("SET temp_directory = '", temporary_folder, "'")),
              \(setting_sql) DBI::dbExecute(connection, setting_sql))
  purrr::iwalk(database_paths, \(database_path, alias) DBI::dbExecute(connection,
    paste0("ATTACH '", gsub("'", "''", database_path), "' AS ", alias,
           " (READ_ONLY)")))
  connection
}

# Which table and columns hold each year. Table discovery and the yearly column
# names are the existing functions in existing/. This adds the check that the
# Part D tables have drug names, since the by-provider files look alike by name.
#' @importFrom assertthat assert_that
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr filter full_join select
#' @importFrom purrr map map_chr map_dbl map_lgl
#' @importFrom tibble tibble
#' @noRd
describe_sources <- function(connection, settings, verbose,
                             save_table = \(group_totals, table_name) NULL) {
  source_columns <- DBI::dbGetQuery(connection, paste(
    "SELECT database_name, table_name, column_name FROM duckdb_columns()",
    "WHERE database_name IN ('payments', 'partd', 'partd_later')"))
  columns_of <- \(wanted_table) source_columns$column_name[
    source_columns$table_name == wanted_table]
  payment_years <- as.integer(sub("op_", "", grep("^op_20[0-9]{2}$",
    unique(source_columns$table_name), value = TRUE)))
  payment_tables <- tibble::tibble(
    program_year = sort(payment_years),
    table_name = paste0("op_", .data$program_year),
    profile_column = purrr::map_chr(.data$program_year, op_profile_column),
    npi_column = purrr::map2_chr(.data$program_year, .data$table_name,
      \(program_year, table_name) {
        npi_column <- op_npi_column(program_year)
        if (npi_column %in% columns_of(table_name)) npi_column else NA_character_
      }),
    nature_column = purrr::map_chr(.data$table_name, \(table_name) grep(
      "^Nature_of_Payment", columns_of(table_name), value = TRUE)[1]),
    maker_column = purrr::map_chr(.data$table_name, \(table_name) grep(
      "GPO_Making_Payment_Name$", columns_of(table_name), value = TRUE)[1]),
    record_column = purrr::map_chr(.data$table_name, \(table_name) grep(
      "^(Record_ID|General_Transaction_ID)$", columns_of(table_name), value = TRUE)[1]),
    last_name_column = purrr::map_chr(.data$table_name, \(table_name) grep(
      "^(Physician|Covered_Recipient)_Last_Name$", columns_of(table_name),
      value = TRUE)[1]),
    device_columns = purrr::map(.data$table_name, \(table_name) grep(
      "^Name_of_Associated_Covered_Device_or_Medical_Supply_?[1-5]$",
      columns_of(table_name), value = TRUE)),
    code_columns = purrr::map(.data$table_name, \(table_name) grep(
      "^(NDC_of_Associated|Associated_Drug_or_Biological_NDC).*[1-5]$",
      columns_of(table_name), value = TRUE)),
    product_columns = purrr::map(.data$table_name, \(table_name) grep(
      "^Name_of_(Associated_Covered_)?Drug_or_Biological.*[1-5]$",
      columns_of(table_name), value = TRUE)))
  partd_tables <- find_partd_tables(connection, source_columns) |>
    dplyr::filter(purrr::map_lgl(.data$table_name,
                                 \(table_name) "Gnrc_Name" %in% columns_of(table_name)))
  file_check <- dplyr::full_join(
    dplyr::select(payment_tables, year = "program_year", payment_table = "table_name",
                  payment_npi_column = "npi_column"),
    dplyr::select(partd_tables, year = "service_year",
                  partd_by_drug_table = "table_name"), by = "year")
  log_table(verbose, "Tables found, by year", file_check)
  save_table(file_check, "file_check")
  missing_payments <- setdiff(settings$data_years, payment_tables$program_year)
  missing_partd <- setdiff(settings$data_years, partd_tables$service_year)
  assertthat::assert_that(length(missing_payments) == 0,
    msg = paste("No payments table for", paste(missing_payments, collapse = ", ")))
  assertthat::assert_that(length(missing_partd) == 0,
    msg = paste0("No Part D by drug table for ", paste(missing_partd, collapse = ", "),
                 if (any(missing_partd > 2022)) paste(
                   ". The 2023 and 2024 files go into a database of their own. See",
                   "load_later_partd(), or choose the drug with last_year = 2022")))
  assertthat::assert_that(!anyDuplicated(partd_tables$service_year),
    msg = "Two Part D by drug tables cover the same year. Keep one.")
  assertthat::assert_that(all(lengths(payment_tables$product_columns) > 0),
                          msg = "A payments table has no product name columns")
  partd_tables$last_name_column <- purrr::map_chr(partd_tables$table_name, \(table_name)
    grep("^Prscrbr_Last_Org_Name$", columns_of(table_name), value = TRUE)[1])
  list(payment_tables = payment_tables,
       partd_tables = dplyr::filter(partd_tables,
                                    .data$service_year %in% settings$data_years))
}

# The yearly Part D tables. The main database is searched with the function copied
# from isochrones. The optional later one may hold only 2023 and 2024.
#' @importFrom purrr map_dbl
#' @importFrom tibble tibble
#' @noRd
find_partd_tables <- function(connection, source_columns) {
  main_names <- discover_part_d_tables(connection)
  main_names <- intersect(main_names,
                          source_columns$table_name[source_columns$database_name == "partd"])
  later_names <- unique(source_columns$table_name[
    source_columns$database_name == "partd_later"])
  partd_tables <- tibble::tibble(
    table_name = c(main_names, later_names),
    service_year = purrr::map_dbl(.data$table_name, extract_part_d_year),
    database_name = rep(c("partd", "partd_later"),
                        c(length(main_names), length(later_names))))
  later_years <- partd_tables$service_year[partd_tables$database_name == "partd_later"]
  assertthat::assert_that(all(later_years %in% 2023:2024),
                          msg = "The later database may hold only 2023 and 2024")
  partd_tables
}

# Counts the sources and sets them beside the counts in the project's own notes,
# so a wrong or shortened file shows before anything is joined. Information only:
# the stop checks are the ones in the plan.
#' @importFrom DBI dbGetQuery
#' @importFrom purrr pmap
#' @importFrom purrr list_rbind
#' @importFrom tibble tribble
#' @noRd
compare_with_notes <- function(connection, sources) {
  payment_counts <- purrr::pmap(sources$payment_tables,
    \(program_year, table_name, profile_column, npi_column, ...) DBI::dbGetQuery(
      connection, sprintf(paste(
        "SELECT 'payments' AS source, %d AS year, COUNT(*) AS n_rows,",
        "COUNT(DISTINCT \"%s\") AS n_profiles, %s AS npi_share FROM payments.\"%s\""),
        as.integer(program_year), profile_column,
        if (is.na(npi_column)) "0.0" else sprintf(paste0(
          "round(COUNT(NULLIF(trim(CAST(\"%s\" AS VARCHAR)), '')) / ",
          "greatest(COUNT(*), 1), 4)"), npi_column), table_name))) |>
    purrr::list_rbind()
  claim_counts <- purrr::pmap(sources$partd_tables,
    \(table_name, service_year, database_name, ...) DBI::dbGetQuery(connection, sprintf(paste(
      "SELECT 'part d by drug' AS source, %d AS year, COUNT(*) AS n_rows",
      "FROM %s.\"%s\""), as.integer(service_year), database_name, table_name))) |>
    purrr::list_rbind()
  counts_in_notes <- tibble::tribble(
    ~source, ~year, ~rows_in_notes, ~profiles_in_notes,
    "payments", 2013, NA, 480741,
    "payments", 2014, NA, 624730,
    "part d by drug", 2013, 23645873, NA)
  dplyr::bind_rows(payment_counts, claim_counts) |>
    dplyr::left_join(counts_in_notes, by = c("source", "year"))
}

# Reads a CSV that pairs CMS profile IDs with NPIs: CMS's own profile supplement
# or OP_Matched, the 2021 match by name from 2.1_Match_OP_NPPES.R.
#' @importFrom assertthat assert_that
#' @importFrom dplyr distinct filter transmute
#' @importFrom readr cols read_csv
#' @noRd
read_link_file <- function(link_path) {
  profile_names <- c("Covered_Recipient_Profile_ID", "Physician_Profile_ID",
                     "profile_id", "PPI")
  npi_names <- c("Covered_Recipient_NPI", "NPI", "npi")
  available_columns <- names(readr::read_csv(link_path, n_max = 0,
                                             show_col_types = FALSE))
  profile_column <- intersect(profile_names, available_columns)[1]
  npi_column <- intersect(npi_names, available_columns)[1]
  assertthat::assert_that(!is.na(profile_column), !is.na(npi_column),
    msg = paste(basename(link_path), "needs a profile ID column and an NPI column"))
  readr::read_csv(link_path, col_types = readr::cols(.default = "c"),
                  col_select = dplyr::all_of(c(profile_column, npi_column)),
                  progress = FALSE) |>
    dplyr::transmute(profile_id = trimws(.data[[profile_column]]),
                     npi = trimws(.data[[npi_column]])) |>
    dplyr::filter(nchar(.data$npi) == 10, nchar(.data$profile_id) > 0) |>
    dplyr::distinct()
}

# Which NPI belongs to each CMS profile ID. Follows
# build_open_payments_profile_npi_lookup.R: learn the pairs from the years that
# list both, and drop a profile ID seen with two NPIs. (The older crosswalk table
# in the payments database keeps the first NPI instead, so it isn't used.) Here
# every year to 2024 with an NPI teaches the map, and link files fill what remains.
#' @importFrom DBI dbWriteTable
#' @importFrom dplyr anti_join bind_rows count distinct filter
#' @importFrom purrr map pmap
#' @noRd
build_profile_lookup <- function(connection, payment_tables, link_paths, verbose) {
  learning_tables <- dplyr::filter(payment_tables, !is.na(.data$npi_column),
                                   .data$program_year <= 2024)
  payment_pairs <- purrr::map(learning_tables$program_year, \(program_year)
    op_profile_pairs(connection, sprintf("payments.op_%d", program_year), program_year)) |>
    dplyr::bind_rows() |>
    dplyr::distinct(.data$profile_id, .data$npi) |>
    dplyr::filter(nchar(.data$npi) == 10)
  log_step(verbose, "Learned ", nrow(payment_pairs), " profile and NPI pairs from payments")
  all_pairs <- payment_pairs
  for (link_path in link_paths) {
    new_pairs <- dplyr::anti_join(read_link_file(link_path), all_pairs, by = "profile_id")
    all_pairs <- dplyr::bind_rows(all_pairs, new_pairs)
    log_step(verbose, "Added ", nrow(new_pairs), " pairs from ", basename(link_path))
  }
  conflicts <- all_pairs |>
    dplyr::count(.data$profile_id, name = "n_npis") |>
    dplyr::filter(.data$n_npis > 1)
  lookup <- dplyr::anti_join(all_pairs, conflicts, by = "profile_id")
  DBI::dbWriteTable(connection, "profile_npi", as.data.frame(lookup), overwrite = TRUE)
  log_step(verbose, "Linked ", nrow(lookup), " profile IDs. Left out ", nrow(conflicts),
           " with two NPIs")
  nrow(conflicts)
}

# The OBGYNs. The specialty names are the four in the original
# _del_0_Prescriber_Prep.R, read from the Part D files of specialty_years, plus the
# 2022 list. A trial keeps a random few, chosen by a fixed hash so that a rerun
# picks the same doctors. DuckDB reads the text NA as a word, so nullstr tells it
# that NA and an empty field both mean missing. With medicare_only, the list adds nobody.
#' @importFrom DBI dbExecute
#' @importFrom purrr pmap_chr walk
#' @noRd
load_study_group <- function(connection, partd_tables, reference_path, settings,
                             trial_size = NULL) {
  early_tables <- partd_tables[partd_tables$service_year %in% settings$specialty_years, ]
  selects <- purrr::pmap_chr(early_tables, \(table_name, database_name, ...) sprintf(paste(
    "SELECT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS NPI FROM %s.\"%s\"",
    "WHERE Prscrbr_Type IN (%s)"), database_name, table_name,
    paste0("'", settings$obgyn_specialties, "'", collapse = ", ")))
  limit_sql <- if (is.null(trial_size)) "" else
    sprintf(" ORDER BY hash(NPI || '%d'), NPI LIMIT %d", settings$random_seed,
            as.integer(trial_size))
  purrr::walk(c(
    paste0("CREATE OR REPLACE TABLE reference_doctors AS SELECT trim(npi) AS npi, ",
           "subspecialty, gender, ",
           "TRY_CAST(vesicare_2019_files AS INTEGER) AS vesicare_2019_files ",
           "FROM read_csv('", gsub("'", "''", reference_path),
           "', all_varchar = true, header = true, nullstr = ['', 'NA'])"),
    paste0("CREATE OR REPLACE TABLE StudyGroup AS SELECT NPI FROM (",
           paste(selects, collapse = " UNION "),
           if (!isTRUE(settings$medicare_only)) " UNION SELECT npi FROM reference_doctors",
           ") WHERE length(NPI) = 10", limit_sql),
    paste("CREATE OR REPLACE TABLE PaymentGroup AS SELECT NPI FROM StudyGroup",
          if (is.null(trial_size)) "UNION SELECT npi FROM reference_doctors")),
    \(sql) DBI::dbExecute(connection, sql))
  invisible(NULL)
}

# The Prescriber step of 3_1_Load_Data.R: Part D by provider and drug, kept for
# doctors in StudyGroup with that script's own statement and column names. The old
# text files are replaced by the yearly tables on the drive, and claims are added
# because the plan counts claims, not days of supply. The files for 2023 and 2024
# sit in a database of their own, named in the database_name column.
#' @importFrom DBI dbExecute
#' @importFrom purrr map_chr pwalk
#' @noRd
load_prescriber <- function(connection, partd_tables) {
  number_of <- \(column) sprintf(
    "TRY_CAST(replace(CAST(%s AS VARCHAR), ',', '') AS DOUBLE)", column)
  year_table <- sprintf("Prescriber_%02d", as.integer(partd_tables$service_year) %% 100L)
  database_name <- if ("database_name" %in% names(partd_tables))
    partd_tables$database_name else rep("partd", nrow(partd_tables))
  purrr::pwalk(list(partd_tables$table_name, partd_tables$service_year, year_table,
                    database_name),
    \(table_name, service_year, view_name, database_name) DBI::dbExecute(
      connection, sprintf(paste(
        "CREATE OR REPLACE VIEW %s AS SELECT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS NPI,",
        "Prscrbr_State_Abrvtn AS State, lower(trim(Brnd_Name)) AS DrugName,",
        "lower(trim(Gnrc_Name)) AS GenericName, %s AS TotalClaims, %d AS Year",
        "FROM %s.\"%s\""),
        view_name, number_of("Tot_Clms"), as.integer(service_year), database_name,
        table_name)))
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TABLE Prescriber AS",
    paste(purrr::map_chr(year_table, \(view_name)
      fit_coi_sql("keep_study_prescribers", c("Prescriber_13" = view_name))),
      collapse = " UNION ALL ")))
  invisible(NULL)
}

# The OP step of 3_1_Load_Data.R: every year's payments in one layout. That script
# lined up 2016 and 2017 by column position and kept a payment only when its first
# product was a drug. Here columns are matched by name and all five product fields
# are read, as the plan says. DrugCount is its count of drugs named. nature is what the
# payment was for, used only by Addendum 1. The doctors are kept with that script's
# own statement, by NPI because one doctor can have several profile IDs. OP_all also
# has the company, record number, last name and device names, for the real-data checks.
#' @importFrom DBI dbExecute
#' @importFrom purrr pmap_chr
#' @noRd
load_op <- function(connection, payment_tables) {
  selects <- purrr::pmap_chr(payment_tables,
    \(program_year, table_name, profile_column, npi_column, nature_column,
      maker_column, record_column, last_name_column, device_columns, product_columns,
      ...) {
      specialty_column <- if (program_year <= 2015) "Physician_Specialty" else
        "Covered_Recipient_Specialty_1"
      file_npi <- if (is.na(npi_column)) "CAST(NULL AS VARCHAR)" else
        sprintf("NULLIF(trim(CAST(\"%s\" AS VARCHAR)), '')", npi_column)
      nature <- if (is.na(nature_column)) "CAST(NULL AS VARCHAR)" else
        sprintf("lower(trim(\"%s\"))", nature_column)
      listed <- \(column_names) if (length(column_names) == 0) "''" else paste0(
        "NULLIF(lower(trim(\"", column_names, "\")), '')", collapse = ", ")
      plain <- \(column_name) if (is.na(column_name)) "CAST(NULL AS VARCHAR)" else
        sprintf("NULLIF(lower(trim(CAST(\"%s\" AS VARCHAR))), '')", column_name)
      sprintf(paste(
        "SELECT %d AS Year, trim(CAST(\"%s\" AS VARCHAR)) AS PPI, %s AS file_npi,",
        "lower(\"%s\") AS specialty, %s AS nature,",
        "TRY_CAST(Total_Amount_of_Payment_USDollars AS DOUBLE) AS PaymentAmount,",
        "COALESCE(CAST(TRY_STRPTIME(CAST(Date_of_Payment AS VARCHAR), '%%m/%%d/%%Y')",
        "AS DATE), TRY_CAST(Date_of_Payment AS DATE)) AS payment_date,",
        "string_split(NULLIF(concat_ws(chr(31), %s), ''), chr(31))",
        "AS drug_names, %s AS maker, %s AS record_id, %s AS last_name,",
        "string_split(NULLIF(concat_ws(chr(31), %s), ''), chr(31)) AS device_names",
        "FROM payments.\"%s\""),
        as.integer(program_year), profile_column, file_npi, specialty_column, nature,
        listed(product_columns), plain(maker_column), plain(record_column),
        plain(last_name_column), listed(device_columns), table_name)
    })
  DBI::dbExecute(connection, paste0(
    "CREATE OR REPLACE VIEW OP_all AS SELECT payment_rows.*, ",
    "COALESCE(file_npi, profile_npi.npi) AS NPI, ",
    "COALESCE(len(drug_names), 0) AS DrugCount FROM (",
    paste(selects, collapse = " UNION ALL "),
    ") AS payment_rows LEFT JOIN profile_npi ON payment_rows.PPI = profile_npi.profile_id"))
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE VIEW OP_kept AS SELECT * EXCLUDE (record_id, last_name,",
    "device_names) FROM OP_all"))
  DBI::dbExecute(connection, paste0(
    "CREATE OR REPLACE TABLE OP AS SELECT row_number() OVER () AS payment_id, * FROM (",
    fit_coi_sql("keep_study_payments", c(
      "OP_13" = "OP_kept", "Physician_Profile_ID" = "NPI",
      "StudyGroup.PPI" = "PaymentGroup.NPI", "StudyGroup" = "PaymentGroup")), ")"))
  invisible(NULL)
}

# The PaySum step of 3_1_Load_Data.R: one row for each drug a payment names, with
# the dollars shared evenly. That script divided the second to fifth drug's share
# twice, which lost 25% to 64% of the dollars. Here each share is divided once.
#' @importFrom DBI dbExecute
#' @noRd
split_payments <- function(connection) {
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TABLE PaySum AS SELECT payment_id, PPI, NPI, Year, payment_date,",
    "DrugCount, PaymentAmount / greatest(DrugCount, 1) AS TotalPay,",
    "unnest(COALESCE(drug_names, [CAST(NULL AS VARCHAR)])) AS DrugName FROM OP"))
  invisible(NULL)
}

# Puts today's names into a statement copied from the old scripts. Names on the
# left are the old ones, replaced in the order given. A name the statement
# doesn't hold stops the run, so a change is never silently skipped.
#' @importFrom assertthat assert_that
#' @importFrom purrr map_lgl
#' @importFrom stringr fixed str_detect str_replace_all
#' @noRd
fit_coi_sql <- function(statement_name, changes = character()) {
  assertthat::assert_that(statement_name %in% names(coi_sql),
                          msg = paste("No copied statement called", statement_name))
  statement <- coi_sql[[statement_name]]
  found <- purrr::map_lgl(names(changes), \(old_name)
    stringr::str_detect(statement, stringr::fixed(old_name)))
  assertthat::assert_that(all(found), msg = paste(
    "Not in the old statement:", paste(names(changes)[!found], collapse = ", ")))
  for (old_name in names(changes)) {
    statement <- stringr::str_replace_all(statement, stringr::fixed(old_name),
                                          changes[[old_name]])
  }
  statement
}

# Sorts every product name in the files with sort_drug_names() and puts the answer
# back as two lookup tables, one for payments and one for claims. The doctors' own
# counts and dollars aren't touched here.
#' @importFrom DBI dbGetQuery dbWriteTable
#' @importFrom dplyr bind_rows
#' @noRd
sort_names_in_files <- function(connection, drug, verbose) {
  payment_names <- DBI::dbGetQuery(connection, paste(
    "SELECT DrugName AS product_name, CAST(NULL AS VARCHAR) AS generic_name,",
    "COUNT(DISTINCT payment_id) AS n_payments, COUNT(DISTINCT NPI) AS n_doctors",
    "FROM PaySum WHERE DrugName IS NOT NULL GROUP BY 1 ORDER BY 1"))
  claim_names <- DBI::dbGetQuery(connection, paste(
    "SELECT DrugName AS product_name, GenericName AS generic_name,",
    "CAST(NULL AS BIGINT) AS n_payments, COUNT(DISTINCT NPI) AS n_doctors",
    "FROM Prescriber GROUP BY 1, 2 ORDER BY 1, 2"))
  payment_names <- sort_drug_names(payment_names, drug, "payments")
  claim_names <- sort_drug_names(claim_names, drug, "claims")
  DBI::dbWriteTable(connection, "payment_names", as.data.frame(payment_names),
                    overwrite = TRUE)
  DBI::dbWriteTable(connection, "claim_names", as.data.frame(claim_names),
                    overwrite = TRUE)
  names_found <- dplyr::bind_rows(payments = payment_names, claims = claim_names,
                                  .id = "source")
  log_step(verbose, "Product names in the files: ", nrow(payment_names),
           " in payments and ", nrow(claim_names), " in claims")
  log_table(verbose, "Names that are the drug or come close to it",
            show_names_found(names_found))
  names_found
}

# The names worth a look: everything counted as the drug and everything that nearly
# was, with groups of 1 to 10 doctors hidden.
#' @importFrom dplyr arrange desc filter mutate select
#' @noRd
show_names_found <- function(names_found) {
  names_found |>
    dplyr::filter(!.data$status %in% c("other", "in the class")) |>
    dplyr::arrange(.data$source, dplyr::desc(.data$is_drug),
                   dplyr::desc(.data$n_doctors)) |>
    dplyr::mutate(n_payments = ifelse(.data$n_doctors <= 10, NA, .data$n_payments)) |>
    hide_small_counts("n_doctors") |>
    dplyr::select("source", "product_name", "generic_name", "status", "n_doctors",
                  "n_payments")
}

# Stops with a useful message when the drug isn't in the payments or the claims.
#' @importFrom dplyr filter
#' @noRd
stop_if_not_found <- function(names_found, drug) {
  in_payments <- names_found[names_found$source == "payments", ]
  in_claims <- names_found[names_found$source == "claims", ]
  own_names <- c(drug$brand_names, drug$generic_names)
  close_ones <- \(found) paste(suggest_names(own_names[1], c(
    found$product_name, found$generic_name)), collapse = ", ")
  if (!any(in_payments$is_drug)) stop(
    "No payment to a study OBGYN names ", drug$drug_name, " (", show_names(own_names),
    "). Closest names in the payments: ", close_ones(in_payments), call. = FALSE)
  if (!any(in_claims$is_drug)) stop(
    "No study OBGYN has a visible Medicare Part D claim for ", drug$drug_name, " (",
    show_names(own_names), "). Medicare hides counts under 11, drugs given in the ",
    "office go through Part B, and some drugs aren't covered. Closest names in the ",
    "claims: ", close_ones(in_claims), call. = FALSE)
  invisible(names_found)
}

# One row for each payment, saying what it names. A payment counts once for a drug
# however many of its product fields name it. names_vesicare is only for the stop
# check against the 2019 files, whatever the chosen drug.
#' @importFrom DBI dbExecute
#' @noRd
mark_payments <- function(connection, maker_names = character()) {
  quoted <- \(name) paste0("contains(maker, '", gsub("'", "''", name), "')")
  same_maker <- if (length(maker_names) == 0) "false" else
    paste0("COALESCE(", paste(quoted(maker_names), collapse = " OR "), ", false)")
  names_a <- \(column) sprintf("COALESCE(bool_or(payment_names.%s), false)", column)
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TABLE marked_payments AS SELECT marked.*,", same_maker,
    "AS same_maker FROM (SELECT payment_id, NPI, payment_date,",
    names_a("is_drug"), "AS names_drug,", names_a("is_class"), "AS names_class,",
    names_a("is_related"), "AS names_related,",
    "COALESCE(bool_and(COALESCE(payment_names.is_drug, false)), false) AS names_alone,",
    "COALESCE(bool_or(regexp_matches(PaySum.DrugName, 'vesicare|solifenacin')), false)",
    "AS names_vesicare, MAX(DrugCount) AS DrugCount,",
    "COALESCE(SUM(TotalPay) FILTER (payment_names.is_drug), 0) AS drug_dollars",
    "FROM PaySum LEFT JOIN payment_names",
    "ON PaySum.DrugName = payment_names.product_name GROUP BY 1, 2, 3) AS marked",
    "JOIN OP USING (payment_id)"))
  invisible(NULL)
}

# The payment table of 3_2_Buld_Output R1.R, by month instead of year, so that a
# first payment and the clean period can be dated.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble
#' @noRd
build_payment_months <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT NPI AS npi, CAST(date_trunc('month', payment_date) AS DATE) AS payment_month,",
    "COUNT(*) AS n_payments, COUNT(*) FILTER (names_drug) AS n_drug,",
    "COUNT(*) FILTER (names_related) AS n_related,",
    "COUNT(*) FILTER (names_vesicare) AS n_vesicare,",
    "COUNT(*) FILTER (names_alone) AS n_drug_alone,",
    "COUNT(*) FILTER (same_maker AND NOT names_drug) AS n_same_maker,",
    "COUNT(*) FILTER (names_class AND NOT names_drug) AS n_class_other,",
    "COUNT(*) FILTER (DrugCount > 0 AND NOT names_class AND NOT names_drug) AS n_other",
    "FROM marked_payments WHERE payment_date IS NOT NULL GROUP BY 1, 2 ORDER BY 1, 2")))
}

# The prescription table of 3_2_Buld_Output R1.R, one row for each doctor and
# year. A year with no row stays absent, because cleandat() in the old models
# turned hidden counts into zeros. A count of 0 here always means "not visible",
# which is 0 to 10 claims.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble
#' @noRd
build_doctor_years <- function(connection) {
  claims_for <- \(column) sprintf(
    "COALESCE(SUM(TotalClaims) FILTER (claim_names.%s), 0)", column)
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT NPI AS npi, Year AS service_year, SUM(TotalClaims) AS total_claims,",
    claims_for("is_class"), "AS class_claims,", claims_for("is_drug"), "AS drug_claims,",
    claims_for("is_control"), "AS control_claims, MIN(State) AS state",
    "FROM Prescriber LEFT JOIN claim_names",
    "ON Prescriber.DrugName IS NOT DISTINCT FROM claim_names.product_name",
    "AND Prescriber.GenericName IS NOT DISTINCT FROM claim_names.generic_name",
    "GROUP BY 1, 2 ORDER BY 1, 2")))
}

# Each doctor's payments about the drug by calendar year, with their dollars and what
# they were for. A payment that names several drugs gives this one its even share.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble
#' @noRd
load_payment_details <- function(connection, verbose) {
  payment_details <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT marked_payments.NPI AS npi,",
    "CAST(year(marked_payments.payment_date) AS INTEGER) AS payment_year,",
    "COUNT(*) AS n_payments, SUM(drug_dollars) AS dollars,",
    "COUNT(*) FILTER (contains(nature, 'food and beverage')) AS n_meals,",
    "COUNT(*) FILTER (regexp_matches(nature, 'consult|speaker|faculty|honorari'))",
    "AS n_speaking, COUNT(nature) AS n_with_nature",
    "FROM marked_payments JOIN OP USING (payment_id)",
    "WHERE names_drug AND marked_payments.payment_date IS NOT NULL",
    "GROUP BY 1, 2 ORDER BY 1, 2")))
  log_step(verbose, "Payments that say what they were for: ",
           sum(payment_details$n_with_nature), " of ", sum(payment_details$n_payments))
  payment_details
}

# Payments that name a product and don't name the drug, by doctor and calendar year.
# A payment that names several products counts once.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble tibble
#' @noRd
load_contact_years <- function(connection, verbose) {
  contact_years <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT NPI AS npi, CAST(year(payment_date) AS INTEGER) AS contact_year,",
    "COUNT(*) AS n_contact, COUNT(*) FILTER (names_related) AS n_related",
    "FROM marked_payments WHERE payment_date IS NOT NULL AND DrugCount > 0",
    "AND NOT names_drug GROUP BY 1, 2 ORDER BY 1, 2")))
  if (nrow(contact_years) == 0) {
    contact_years <- tibble::tibble(npi = character(), contact_year = numeric(),
                                    n_contact = numeric(), n_related = numeric())
  }
  log_step(verbose, "Found payments about other products in ", nrow(contact_years),
           " doctor-years, ", sum(contact_years$n_contact), " payments in all")
  contact_years
}
# How many OBGYN profile IDs in the years without an NPI could be linked.
#' @importFrom DBI dbGetQuery
#' @noRd
summarize_links <- function(connection, settings, n_conflicts) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste0(
    "SELECT COUNT(*) AS profiles, COUNT(NPI) AS linked, ", n_conflicts,
    " AS conflicting, (SELECT COUNT(*) - COUNT(DISTINCT profile_id) FROM profile_npi) ",
    "AS repeated FROM (SELECT PPI, MIN(NPI) AS NPI FROM OP_all WHERE Year IN (",
    paste(settings$link_years, collapse = ", "),
    ") AND specialty LIKE '%obstetrics & gynecology%' ",
    "AND length(PPI) > 0 GROUP BY PPI)")))
}

#' @importFrom DBI dbGetQuery
#' @noRd
summarize_npi_years <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT Year AS program_year, COUNT(*) AS obgyn_payments,",
    "round(COUNT(file_npi) / COUNT(*), 4) AS npi_share,",
    "round(COUNT(NPI) / COUNT(*), 4) AS linked_share,",
    "COUNT(*) - COUNT(payment_date) AS unread_dates",
    "FROM OP_all WHERE specialty LIKE '%obstetrics & gynecology%'",
    "GROUP BY 1 ORDER BY 1")))
}

# With keep_unknown, a doctor the 2022 list lacks, or lists without a subspecialty, is
# "Unknown" and not a generalist. The mirabegron plan counted them as general.
#' @importFrom dplyr arrange case_when distinct left_join transmute
#' @importFrom stringr str_detect
#' @noRd
tidy_doctor_traits <- function(doctor_years, reference_doctors, keep_unknown = FALSE) {
  doctor_years |>
    dplyr::arrange(.data$npi, .data$service_year) |>
    dplyr::distinct(.data$npi, .keep_all = TRUE) |>
    dplyr::left_join(reference_doctors, by = "npi", relationship = "one-to-one") |>
    dplyr::transmute(
      .data$npi,
      subspecialty = dplyr::case_when(
        stringr::str_detect(.data$subspecialty, "Pelvic|Urogyn") ~ "Urogynecology",
        is.na(.data$subspecialty) & keep_unknown ~ "Unknown",
        is.na(.data$subspecialty) | .data$subspecialty == "Generalist" ~ "General",
        .default = "Other"),
      gender = dplyr::if_else(.data$gender %in% c("F", "M"), .data$gender, "Unknown"),
      region = name_region(.data$state))
}

#' @importFrom dplyr case_when
#' @noRd
name_region <- function(state_code) {
  census_region <- as.character(datasets::state.region)[
    match(state_code, datasets::state.abb)]
  dplyr::case_when(state_code == "DC" ~ "South",
                   census_region == "North Central" ~ "Midwest",
                   is.na(census_region) ~ "Other", .default = census_region)
}

# The old scripts in order: study group, profile match, 3_1 load, 3_2 build. The drug
# comes in only once every name is loaded.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr filter n_distinct
#' @importFrom rlang .data
#' @noRd
load_study_records <- function(connection, sources, reference_path, link_paths, drug,
                               settings, trial_size, verbose) {
  years <- paste(range(settings$data_years), collapse = " to ")
  load_study_group(connection, sources$partd_tables, reference_path, settings, trial_size)
  log_step(verbose, "Loading Prescriber: Part D by drug, ", years)
  load_prescriber(connection, sources$partd_tables)
  log_step(verbose, "Linking CMS profile IDs to NPIs")
  n_conflicts <- build_profile_lookup(connection, sources$payment_tables, link_paths,
                                      verbose)
  log_step(verbose, "Loading OP and PaySum: payments, ", years)
  load_op(connection, dplyr::filter(sources$payment_tables,
                                    .data$program_year %in% settings$data_years))
  split_payments(connection)
  names_found <- sort_names_in_files(connection, drug, verbose)
  stop_if_not_found(names_found, drug)
  mark_payments(connection, settings$maker_names)
  link_summary <- summarize_links(connection, settings, n_conflicts)
  npi_by_year <- summarize_npi_years(connection)
  log_table(verbose, "OBGYN profile IDs in 2013 and 2014", link_summary)
  log_table(verbose, "OBGYN payment records with an NPI, by year", npi_by_year)
  doctor_years <- build_doctor_years(connection)
  payment_months <- build_payment_months(connection)
  reference_doctors <- tibble::as_tibble(
    DBI::dbGetQuery(connection, "SELECT * FROM reference_doctors"))
  log_step(verbose, "OBGYNs: ", if (settings$medicare_only)
    "Medicare's specialty only" else "Medicare's specialty or the reference list")
  log_step(verbose, "Built ", nrow(doctor_years), " doctor-years for ",
           dplyr::n_distinct(doctor_years$npi), " OBGYNs and ", nrow(payment_months),
           " doctor-months with a payment")
  list(doctor_years = doctor_years, payment_months = payment_months,
       doctor_traits = tidy_doctor_traits(doctor_years, reference_doctors,
                                          settings$keep_unknown),
       reference_doctors = reference_doctors, link_summary = link_summary,
       npi_by_year = npi_by_year, names_found = names_found,
       payment_details = load_payment_details(connection, verbose),
       contact_years = load_contact_years(connection, verbose))
}

# Finds the databases on the external drive. The names set for the mirabegron study
# still work, so nothing has to be set twice.
#' @noRd
find_study_databases <- function(settings, verbose) {
  first_set <- \(ending) {
    names_to_try <- paste0(c("DRUG_STUDY_", "MYRBETRIQ_"), ending)
    c(names_to_try[nzchar(Sys.getenv(names_to_try))], names_to_try[1])[1]
  }
  later_path <- Sys.getenv(first_set("PARTD_LATER_DUCKDB"))
  needs_later <- max(settings$data_years) > 2022
  if (needs_later && (!nzchar(later_path) || !file.exists(later_path))) {
    stop("This drug needs the 2023 and 2024 Part D files. Set ",
         "DRUG_STUDY_PARTD_LATER_DUCKDB to their database, which load_later_partd() ",
         "makes, or choose the drug with last_year = 2022.", call. = FALSE)
  }
  c(payments = resolve_duckdb("open_payments_data/open_payments_merged_2013_2024.duckdb",
                              "MufflySamsung*", env_var = first_set("PAYMENTS_DUCKDB"),
                              quiet = !verbose),
    partd = resolve_duckdb("medicare_partd.duckdb", "MufflySamsung*",
                           env_var = first_set("PARTD_DUCKDB"), quiet = !verbose),
    if (needs_later) c(partd_later = later_path))
}
#' Load the 2023 and 2024 Part D files for a newer drug
#'
#' Puts CMS's "Medicare Part D Prescribers by Provider and Drug" files into a new
#' DuckDB file of their own, one table for each year, with the six columns the
#' study uses and every row. Nothing in the ten earlier years is touched.
#'
#' @param csv_paths Character. The csv files, with CMS's own names, because the year
#'   is read from the name (DY23, DY24).
#' @param connection An open DBI connection to the new database.
#' @param smallest_rows Number. The step stops when a file has fewer rows than this.
#'   The earlier files each hold over 20 million.
#' @param verbose Logical. TRUE logs each file, its table and its rows.
#'
#' @return Invisibly, a tibble with table_name, service_year and n_rows.
#'
#' @importFrom assertthat assert_that is.count is.flag
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom purrr list_rbind map
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Both years, into a new file beside the old database.
#' later <- DBI::dbConnect(duckdb::duckdb(), "medicare_partd_2023_2024.duckdb")
#' load_later_partd(
#'   csv_paths = c("MUP_DPR_RY25_P04_V10_DY23_NPIBN.csv",
#'                 "MUP_DPR_RY26_P04_V10_DY24_NPIBN.csv"),
#'   connection = later, smallest_rows = 2e7, verbose = TRUE)
#' #> [drug_study] Loaded 2023: <rows> rows
#' #> [drug_study] Loaded 2024: <rows> rows
#'
#' # 2. One year, without messages.
#' load_later_partd(csv_paths = "MUP_DPR_RY25_P04_V10_DY23_NPIBN.csv",
#'                  connection = later, smallest_rows = 2e7, verbose = FALSE)
#'
#' # 3. A small sample file, to try the step.
#' load_later_partd(csv_paths = "sample/MUP_DPR_RY26_P04_V10_DY24_NPIBN.csv",
#'                  connection = later, smallest_rows = 1, verbose = TRUE)
#' #> [drug_study] Loaded 2024: 100 rows
#' }
load_later_partd <- function(csv_paths, connection, smallest_rows = 2e7,
                             verbose = TRUE) {
  assertthat::assert_that(is.character(csv_paths), length(csv_paths) > 0,
                          all(file.exists(csv_paths)))
  assertthat::assert_that(assertthat::is.count(smallest_rows),
                          assertthat::is.flag(verbose))
  log_step(verbose, "Files: ", paste(basename(csv_paths), collapse = ", "))
  loaded <- purrr::map(csv_paths, \(csv_path) {
    table_name <- gsub("[^A-Za-z0-9]", "_", basename(csv_path))
    service_year <- extract_part_d_year(table_name)
    assertthat::assert_that(!is.na(service_year),
                            msg = paste("No year in the name of", basename(csv_path)))
    DBI::dbExecute(connection, sprintf(paste(
      "CREATE OR REPLACE TABLE \"%s\" AS SELECT Prscrbr_NPI, Prscrbr_State_Abrvtn,",
      "Prscrbr_Type, Brnd_Name, Gnrc_Name, Tot_Clms",
      "FROM read_csv('%s', all_varchar = true, header = true)"),
      table_name, gsub("'", "''", csv_path)))
    n_rows <- as.numeric(DBI::dbGetQuery(connection, sprintf(
      "SELECT COUNT(*) AS n_rows FROM \"%s\"", table_name))$n_rows)
    assertthat::assert_that(n_rows >= smallest_rows, msg = paste(
      basename(csv_path), "has only", n_rows, "rows. Is it the file by provider?"))
    log_step(verbose, "Loaded ", service_year, ": ", n_rows, " rows")
    tibble::tibble(table_name = table_name, service_year = service_year, n_rows = n_rows)
  }) |> purrr::list_rbind()
  invisible(loaded)
}
