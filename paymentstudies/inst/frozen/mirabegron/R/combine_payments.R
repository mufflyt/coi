# The combining step of 4_3_Table_3.R, which summed each drug's dollars before
# the medians: one row for each payment, class and drug. That script summed over
# all years for a doctor. Here the payment stays apart, because the plan dates it.
#' @importFrom DBI dbExecute
#' @noRd
combine_payments <- function(connection) {
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TABLE PaySum_combined AS",
    fit_coi_sql("combine_payments", c(
      "PPI" = "payment_id, NPI, payment_date, DrugCount",
      "from PaySum" = "from PaySum_wClass"))))
  invisible(NULL)
}
