# The class step of 3_2_Buld_Output R1.R: adds Class and Drug from
# Payment_Class.csv, giving PaySum_wClass and Prescriber_wClass with that script's
# own two statements. They need the exact spelling and missed names with stray
# spaces, so the list is first widened to every spelling in the files: a listed
# name anywhere in the product or generic name counts, the longest one winning.
#' @importFrom DBI dbExecute
#' @importFrom purrr walk
#' @noRd
add_class <- function(connection, payment_class_path) {
  widen_list <- \(names_sql, searched_name, name_columns) paste0(
    "WITH names AS (", names_sql, "), matched AS (SELECT ", name_columns,
    ", arg_max(Class, length(listed_name)) AS Class,",
    " arg_max(Drug, length(listed_name)) AS Drug FROM names JOIN drug_list",
    " ON contains(", searched_name, ", listed_name) GROUP BY ", name_columns,
    ") SELECT * FROM matched")
  purrr::walk(c(
    paste0("CREATE OR REPLACE TABLE drug_list AS SELECT Class, Drug, ",
           "lower(trim(DrugName)) AS listed_name FROM read_csv('",
           gsub("'", "''", payment_class_path), "', all_varchar = true, header = true)"),
    paste("CREATE OR REPLACE TABLE Payment_Class AS", widen_list(
      "SELECT DISTINCT DrugName FROM PaySum", "DrugName", "DrugName")),
    paste("CREATE OR REPLACE TABLE Prescription_Class AS", widen_list(
      "SELECT DISTINCT DrugName, GenericName FROM Prescriber",
      "concat_ws(' | ', DrugName, GenericName)", "DrugName, GenericName")),
    paste("CREATE OR REPLACE TABLE PaySum_wClass AS", fit_coi_sql("add_payment_class")),
    paste("CREATE OR REPLACE TABLE Prescriber_wClass AS",
          fit_coi_sql("add_prescription_class", c(
            "Prescriber.DrugName = Prescription_Class.DrugName" = paste(
              "Prescriber.DrugName is not distinct from Prescription_Class.DrugName",
              "and Prescriber.GenericName is not distinct from",
              "Prescription_Class.GenericName"))))),
    \(sql) DBI::dbExecute(connection, sql))
  invisible(NULL)
}
