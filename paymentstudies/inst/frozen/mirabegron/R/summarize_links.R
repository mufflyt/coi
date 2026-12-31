# How many OBGYN profile IDs in the years without an NPI could be linked.
#' @importFrom DBI dbGetQuery
#' @noRd
summarize_links <- function(connection, settings, n_conflicts) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste0(
    "SELECT COUNT(*) AS profiles, COUNT(NPI) AS linked, ", n_conflicts,
    " AS conflicting, (SELECT COUNT(*) - COUNT(DISTINCT profile_id) FROM profile_npi) ",
    "AS repeated FROM (SELECT PPI, MIN(NPI) AS NPI FROM OP_all WHERE Year IN (",
    paste(settings$eligibility_years, collapse = ", "),
    ") AND specialty LIKE '%obstetrics & gynecology%' ",
    "AND length(PPI) > 0 GROUP BY PPI)")))
}
