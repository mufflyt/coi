# Copied unchanged from mufflyt/isochrones, R/create_npi_standardization_views.R.
#' Discover Available Medicare Part D Tables in Database
#'
#' Queries information_schema to find all Medicare Part D prescriber tables.
#' These tables follow the naming pattern MUP_DPR*NPI*.
#'
#' @param conn `DBIConnection`: to DuckDB database.
#'
#' @return Character vector of Part D table names found in the database.
#'
#' @keywords internal
#' @noRd
discover_part_d_tables <- function(conn) {
  # Find all Medicare Part D tables by pattern matching
  tables <- DBI::dbGetQuery(conn, "
    SELECT table_name
    FROM information_schema.tables
    WHERE table_schema = 'main'
      AND table_name LIKE 'MUP_DPR%NPI%'
    ORDER BY table_name
  ")
  return(tables$table_name)
}

#' Extract Data Year from Part D Table Name
#'
#' Parses Medicare Part D table names to extract the data year.
#' Table names follow the pattern: MUP_DPR_RY21_P04_V10_DY13_NPI_csv_1
#' where DY13 indicates data year 2013.
#'
#'
#' @return Integer. Four-digit year extracted from table name, or NA if
#'   pattern not found.
#'
#' @examples
#' \dontrun{
#' extract_part_d_year("MUP_DPR_RY21_P04_V10_DY13_NPI_csv_1")  # Returns 2013
#' extract_part_d_year("MUP_DPR_RY24_P04_V10_DY21_NPI_csv_1")  # Returns 2021
#' }
#'
#' @keywords internal
#' @noRd
extract_part_d_year <- function(table_name) {
  # Pattern: MUP_DPR_RY21_P04_V10_DY13_NPI_csv_1 -> DY13 -> 2013
  match <- regmatches(table_name, regexpr("DY(\\d{2})", table_name))
  if (length(match) > 0) {
    year_suffix <- as.integer(gsub("DY", "", match))
    # Convert 2-digit year to 4-digit
    return(ifelse(year_suffix >= 50, 1900 + year_suffix, 2000 + year_suffix))
  }
  return(NA)
}
