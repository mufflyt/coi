# Part 4 of Addendum 4, the protocol's comparison for 2014 to 2017. Uses the tables
# that load_other_records() left in the working database. The class list and the
# district list are the old project's files, unchanged. As in 3_2_Buld_Output R1.R a
# drug is found by its product name only. The longest listed name wins, and a name
# listed in two classes counts in both.
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom dplyr coalesce cross_join filter inner_join left_join mutate transmute
#' @importFrom purrr walk
#' @importFrom readr read_csv
#' @importFrom tibble as_tibble
#' @noRd
load_protocol_records <- function(connection, protocol_classes_path, districts_path,
                                  doctor_traits, verbose) {
  in_years <- \(year_column) paste(year_column, "BETWEEN 2014 AND 2017")
  longest_match <- \(names_sql) paste(
    "SELECT DrugName, arg_max(listed_name, length(listed_name)) AS listed_name",
    "FROM (", names_sql, ") AS names JOIN (SELECT DISTINCT listed_name FROM protocol_list)",
    "ON contains(DrugName, listed_name) GROUP BY 1")
  purrr::walk(c(
    paste0("CREATE OR REPLACE TABLE protocol_list AS SELECT DISTINCT Class, ",
           "lower(trim(DrugName)) AS listed_name FROM read_csv('",
           gsub("'", "''", protocol_classes_path),
           "', all_varchar = true, header = true)"),
    paste("CREATE OR REPLACE TABLE protocol_payments AS SELECT DISTINCT PaySum.NPI,",
          "Class, listed_name FROM PaySum JOIN (",
          longest_match("SELECT DISTINCT DrugName FROM PaySum WHERE DrugName IS NOT NULL"),
          ") AS matched USING (DrugName) JOIN protocol_list USING (listed_name)",
          "WHERE", in_years("year(payment_date)")),
    paste("CREATE OR REPLACE TABLE protocol_claims AS SELECT NPI, Class, listed_name,",
          "SUM(TotalClaims) AS claims FROM Prescriber JOIN (",
          longest_match(paste("SELECT DISTINCT DrugName FROM Prescriber",
                              "WHERE DrugName IS NOT NULL")),
          ") AS matched USING (DrugName) JOIN protocol_list USING (listed_name)",
          "WHERE", in_years("Year"), "GROUP BY 1, 2, 3")),
    \(sql) DBI::dbExecute(connection, sql))
  ask <- \(sql) tibble::as_tibble(DBI::dbGetQuery(connection, sql))
  classes <- ask(paste(
    "WITH promoted AS (SELECT DISTINCT Class, listed_name FROM protocol_payments",
    "WHERE NPI IN (SELECT NPI FROM StudyGroup))",
    "SELECT protocol_list.Class AS class, COUNT(promoted.listed_name) AS n_promoted",
    "FROM protocol_list LEFT JOIN promoted USING (Class, listed_name)",
    "GROUP BY 1 ORDER BY 1"))
  doctors <- ask(paste(
    "SELECT NPI AS npi, SUM(TotalClaims) AS total_claims, MIN(State) AS state",
    "FROM Prescriber WHERE", in_years("Year"), "GROUP BY 1 ORDER BY 1"))
  paid_any <- ask(paste("SELECT DISTINCT NPI AS npi FROM OP WHERE NPI IS NOT NULL AND",
                        in_years("year(payment_date)"), "ORDER BY 1"))
  paid_class <- ask(paste("SELECT DISTINCT NPI AS npi, Class AS class, 1 AS paid_class",
                          "FROM protocol_payments WHERE NPI IS NOT NULL ORDER BY 1, 2"))
  class_claims <- ask(paste(
    "WITH promoted AS (SELECT DISTINCT Class, listed_name FROM protocol_payments",
    "WHERE NPI IN (SELECT NPI FROM StudyGroup))",
    "SELECT NPI AS npi, protocol_claims.Class AS class, SUM(claims) AS class_claims,",
    "COALESCE(SUM(claims) FILTER (promoted.listed_name IS NOT NULL), 0)",
    "AS promoted_claims FROM protocol_claims LEFT JOIN promoted USING",
    "(Class, listed_name) GROUP BY 1, 2 ORDER BY 1, 2"))
  districts <- readr::read_csv(districts_path, show_col_types = FALSE) |>
    dplyr::transmute(state = .data$State_Abbreviations,
                     district = .data$ACOG_District_of_medical_school)
  log_step(verbose, "Protocol comparison: ", nrow(doctors), " doctors, ",
           nrow(classes), " classes, ", sum(classes$n_promoted), " promoted drug names")
  paid_class$npi <- as.character(paid_class$npi)
  class_claims$npi <- as.character(class_claims$npi)
  doctors |>
    dplyr::inner_join(doctor_traits, by = "npi", relationship = "one-to-one") |>
    dplyr::left_join(districts, by = "state", relationship = "many-to-one") |>
    dplyr::mutate(district = dplyr::coalesce(.data$district, "Other"),
                  log_total_claims = log1p(.data$total_claims),
                  paid_any = .data$npi %in% paid_any$npi) |>
    dplyr::cross_join(classes) |>
    dplyr::left_join(class_claims, by = c("npi", "class"), relationship = "one-to-one") |>
    dplyr::left_join(paid_class, by = c("npi", "class"), relationship = "one-to-one") |>
    dplyr::mutate(paid_class = !is.na(.data$paid_class),
                  class_claims = dplyr::coalesce(.data$class_claims, 0),
                  promoted_claims = dplyr::coalesce(.data$promoted_claims, 0))
}
