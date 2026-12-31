# The PaySum step of 3_1_Load_Data.R: one row for each drug a payment names, with
# the dollars shared evenly. That script divided the second to fifth drug's share
# twice, which lost 25% to 64% of the dollars. Here each share is divided once.
#' @importFrom DBI dbExecute
#' @noRd
split_payments <- function(connection) {
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TABLE PaySum AS SELECT payment_id, PPI, NPI, Year, payment_date,",
    "DrugCount, PaymentAmount / greatest(DrugCount, 1) AS TotalPay,",
    "unnest(COALESCE(drug_names, [CAST(NULL AS VARCHAR)])) AS DrugName FROM OP"))
  invisible(NULL)
}
