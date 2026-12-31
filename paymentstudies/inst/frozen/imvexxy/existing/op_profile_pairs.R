# Copied unchanged from mufflyt/midwifery,
# build_open_payments_profile_npi_lookup.R.
#' Distinct profile/NPI pairs observed in one program year
#'
#' @param con [DBIConnection] DuckDB.
#' @param src [character] quoted table name or read_csv() expression.
#' @param year [integer] program year, for the profile/NPI column names.
#' @return [data.frame] profile_id, npi, year. Rows missing either are
#'   dropped: a pair is only evidence when both halves are present.
op_profile_pairs <- function(con, src, year) {
  pc <- op_profile_column(year); nc <- op_npi_column(year)
  if (is.na(nc)) return(NULL)
  r <- DBI::dbGetQuery(con, sprintf("
    SELECT DISTINCT trim(CAST(t.%s AS VARCHAR)) AS profile_id,
                    trim(CAST(t.%s AS VARCHAR)) AS npi
      FROM %s t
     WHERE t.%s IS NOT NULL AND length(trim(CAST(t.%s AS VARCHAR))) > 0
       AND t.%s IS NOT NULL AND length(trim(CAST(t.%s AS VARCHAR))) > 0",
    DBI::dbQuoteIdentifier(con, pc), DBI::dbQuoteIdentifier(con, nc), src,
    DBI::dbQuoteIdentifier(con, pc), DBI::dbQuoteIdentifier(con, pc),
    DBI::dbQuoteIdentifier(con, nc), DBI::dbQuoteIdentifier(con, nc)))
  if (nrow(r)) r$year <- as.integer(year)
  r
}
