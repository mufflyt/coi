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
