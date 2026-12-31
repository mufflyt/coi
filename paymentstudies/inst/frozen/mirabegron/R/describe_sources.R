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
    "WHERE database_name IN ('payments', 'partd')"))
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
    product_columns = purrr::map(.data$table_name, \(table_name) grep(
      "^Name_of_(Associated_Covered_)?Drug_or_Biological.*[1-5]$",
      columns_of(table_name), value = TRUE)))
  partd_names <- discover_part_d_tables(connection)
  partd_tables <- tibble::tibble(
    table_name = partd_names,
    service_year = purrr::map_dbl(partd_names, extract_part_d_year)) |>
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
    msg = paste("No Part D by drug table for", paste(missing_partd, collapse = ", ")))
  assertthat::assert_that(!anyDuplicated(partd_tables$service_year),
    msg = "Two Part D by drug tables cover the same year. Keep one.")
  assertthat::assert_that(all(lengths(payment_tables$product_columns) > 0),
                          msg = "A payments table has no product name columns")
  list(payment_tables = payment_tables,
       partd_tables = dplyr::filter(partd_tables,
                                    .data$service_year %in% settings$data_years))
}
