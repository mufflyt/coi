# The Prescriber step of 3_1_Load_Data.R: Part D by provider and drug, kept for
# doctors in StudyGroup with that script's own statement and column names. The old
# text files are replaced by the yearly tables on the drive, and claims are added
# because the plan counts claims, not days of supply. The files for 2023 and 2024,
# used only for Gemtesa in Addendum 4, sit in a database of their own, named in the
# optional database_name column.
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
