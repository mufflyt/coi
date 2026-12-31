# The OBGYNs. The specialty names are the four in the original
# _del_0_Prescriber_Prep.R, read from the 2013 and 2014 Part D files, plus the
# 2022 list. A trial keeps a random few, chosen by a fixed hash so that a rerun
# picks the same doctors. DuckDB reads the text NA as a word, so nullstr tells it
# that NA and an empty field both mean missing.
#' @importFrom DBI dbExecute
#' @importFrom purrr pmap_chr walk
#' @noRd
load_study_group <- function(connection, partd_tables, reference_path, settings,
                             trial_size = NULL) {
  early_tables <- partd_tables[
    partd_tables$service_year %in% settings$eligibility_years, ]
  selects <- purrr::pmap_chr(early_tables, \(table_name, ...) sprintf(paste(
    "SELECT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS NPI FROM partd.\"%s\"",
    "WHERE Prscrbr_Type IN (%s)"), table_name,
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
           " UNION SELECT npi FROM reference_doctors) WHERE length(NPI) = 10",
           limit_sql),
    paste("CREATE OR REPLACE TABLE PaymentGroup AS SELECT NPI FROM StudyGroup",
          if (is.null(trial_size)) "UNION SELECT npi FROM reference_doctors")),
    \(sql) DBI::dbExecute(connection, sql))
  invisible(NULL)
}
