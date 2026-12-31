# The OP step of 3_1_Load_Data.R: every year's payments in one layout. That script
# lined up 2016 and 2017 by column position and kept a payment only when its first
# product was a drug. Here columns are matched by name and all five product fields
# are read, as the plan says. DrugCount is its count of drugs named. nature is what the
# payment was for, used only by Addendum 1. The doctors are kept with that script's
# own statement, by NPI because one doctor can have several profile IDs.
#' @importFrom DBI dbExecute
#' @importFrom purrr pmap_chr
#' @noRd
load_op <- function(connection, payment_tables) {
  selects <- purrr::pmap_chr(payment_tables,
    \(program_year, table_name, profile_column, npi_column, nature_column,
      product_columns) {
      specialty_column <- if (program_year <= 2015) "Physician_Specialty" else
        "Covered_Recipient_Specialty_1"
      file_npi <- if (is.na(npi_column)) "CAST(NULL AS VARCHAR)" else
        sprintf("NULLIF(trim(CAST(\"%s\" AS VARCHAR)), '')", npi_column)
      nature <- if (is.na(nature_column)) "CAST(NULL AS VARCHAR)" else
        sprintf("lower(trim(\"%s\"))", nature_column)
      products <- paste0("NULLIF(lower(trim(\"", product_columns, "\")), '')",
                         collapse = ", ")
      sprintf(paste(
        "SELECT %d AS Year, trim(CAST(\"%s\" AS VARCHAR)) AS PPI, %s AS file_npi,",
        "lower(\"%s\") AS specialty, %s AS nature,",
        "TRY_CAST(Total_Amount_of_Payment_USDollars AS DOUBLE) AS PaymentAmount,",
        "COALESCE(CAST(TRY_STRPTIME(CAST(Date_of_Payment AS VARCHAR), '%%m/%%d/%%Y')",
        "AS DATE), TRY_CAST(Date_of_Payment AS DATE)) AS payment_date,",
        "string_split(NULLIF(concat_ws(chr(31), %s), ''), chr(31))",
        "AS drug_names FROM payments.\"%s\""),
        as.integer(program_year), profile_column, file_npi, specialty_column, nature,
        products, table_name)
    })
  DBI::dbExecute(connection, paste0(
    "CREATE OR REPLACE VIEW OP_all AS SELECT payment_rows.*, ",
    "COALESCE(file_npi, profile_npi.npi) AS NPI, ",
    "COALESCE(len(drug_names), 0) AS DrugCount FROM (",
    paste(selects, collapse = " UNION ALL "),
    ") AS payment_rows LEFT JOIN profile_npi ON payment_rows.PPI = profile_npi.profile_id"))
  DBI::dbExecute(connection, paste0(
    "CREATE OR REPLACE TABLE OP AS SELECT row_number() OVER () AS payment_id, * FROM (",
    fit_coi_sql("keep_study_payments", c(
      "OP_13" = "OP_all", "Physician_Profile_ID" = "NPI",
      "StudyGroup.PPI" = "PaymentGroup.NPI", "StudyGroup" = "PaymentGroup")), ")"))
  invisible(NULL)
}
