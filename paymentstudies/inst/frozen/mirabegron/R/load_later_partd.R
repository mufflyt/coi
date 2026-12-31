#' Load the 2023 and 2024 Part D files for Gemtesa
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
#' #> [myrbetriq_study] Loaded 2023: <rows> rows
#' #> [myrbetriq_study] Loaded 2024: <rows> rows
#'
#' # 2. One year, without messages.
#' load_later_partd(csv_paths = "MUP_DPR_RY25_P04_V10_DY23_NPIBN.csv",
#'                  connection = later, smallest_rows = 2e7, verbose = FALSE)
#'
#' # 3. A small sample file, to try the step.
#' load_later_partd(csv_paths = "sample/MUP_DPR_RY26_P04_V10_DY24_NPIBN.csv",
#'                  connection = later, smallest_rows = 1, verbose = TRUE)
#' #> [myrbetriq_study] Loaded 2024: 100 rows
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
