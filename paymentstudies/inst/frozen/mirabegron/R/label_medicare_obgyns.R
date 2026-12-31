# Addendum 6: who Medicare itself calls an OBGYN, from each year's file by drug. The
# names are the plan's four. "early" is the plan's rule without the 2022 list. "every
# year" also asks for one of those names in every file the doctor appears in.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr mutate summarise
#' @importFrom purrr pmap_chr
#' @importFrom tibble as_tibble
#' @noRd
label_medicare_obgyns <- function(connection, partd_tables, settings) {
  names_sql <- paste0("'", settings$obgyn_specialties, "'", collapse = ", ")
  selects <- purrr::pmap_chr(partd_tables[c("table_name", "service_year")],
    \(table_name, service_year) sprintf(paste(
      "SELECT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS npi, %d AS service_year,",
      "bool_or(COALESCE(trim(Prscrbr_Type) IN (%s), FALSE)) AS is_obgyn",
      "FROM partd.\"%s\" GROUP BY 1"), as.integer(service_year), names_sql, table_name))
  every_label <- paste0("(", paste(selects, collapse = " UNION ALL "), ")")
  found <- DBI::dbGetQuery(connection, paste(
    "SELECT service_year, SUM(CAST(is_obgyn AS INTEGER)) AS n_obgyns FROM", every_label,
    "GROUP BY 1 ORDER BY 1"))
  empty_years <- found$service_year[as.numeric(found$n_obgyns) == 0]
  if (length(empty_years) > 0) {
    stop("No doctor is called an OBGYN by the plan's names in ",
         paste(empty_years, collapse = ", "), ". Has Medicare's spelling changed?")
  }
  early_years <- paste(settings$eligibility_years, collapse = ", ")
  labels <- tibble::as_tibble(DBI::dbGetQuery(connection, paste0(
    "SELECT npi, bool_or(is_obgyn AND service_year IN (", early_years, ")) AS early, ",
    "bool_and(is_obgyn) AS every_year FROM ", every_label,
    " WHERE length(npi) = 10 GROUP BY 1 HAVING bool_or(is_obgyn) ORDER BY 1")))
  dplyr::mutate(labels, early = as.logical(.data$early),
                every_year = as.logical(.data$every_year) & .data$early)
}

#' @importFrom dplyr filter
#' @noRd
keep_doctors <- function(records, npis) {
  for (part in c("doctor_years", "payment_months", "doctor_traits")) {
    records[[part]] <- dplyr::filter(records[[part]], .data$npi %in% npis)
  }
  records
}

# Gender and subspecialty come from the 2022 list, so without it nobody has either.
#' @importFrom dplyr mutate
#' @noRd
drop_list_traits <- function(records) {
  records$doctor_traits <- dplyr::mutate(records$doctor_traits,
                                         subspecialty = "General", gender = "Unknown")
  records
}

# The plan's group is Medicare's OBGYNs plus the 2022 list, so anyone the new rule
# drops must be on the list, and nobody the new rule names may be missing from it.
#' @noRd
confirm_labels <- function(records, labels, trial) {
  early <- labels$npi[labels$early]
  studied <- records$doctor_traits$npi
  unexplained <- setdiff(studied, c(early, records$reference_doctors$npi))
  missing_doctors <- if (trial) character() else setdiff(early, studied)
  if (length(unexplained) + length(missing_doctors) > 0) {
    stop("Medicare's specialty and the study's own group don't fit together. ",
         "Nothing more was run.")
  }
  TRUE
}
