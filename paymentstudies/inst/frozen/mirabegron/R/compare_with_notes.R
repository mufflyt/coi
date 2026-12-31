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
    \(table_name, service_year) DBI::dbGetQuery(connection, sprintf(
      "SELECT 'part d by drug' AS source, %d AS year, COUNT(*) AS n_rows FROM partd.\"%s\"",
      as.integer(service_year), table_name))) |>
    purrr::list_rbind()
  counts_in_notes <- tibble::tribble(
    ~source, ~year, ~rows_in_notes, ~profiles_in_notes,
    "payments", 2013, NA, 480741,
    "payments", 2014, NA, 624730,
    "part d by drug", 2013, 23645873, NA)
  dplyr::bind_rows(payment_counts, claim_counts) |>
    dplyr::left_join(counts_in_notes, by = c("source", "year"))
}
