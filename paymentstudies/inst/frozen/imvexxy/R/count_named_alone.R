# The payments step. It counts payments to the study's OBGYNs by what they name beside the
# drug. It is short, reads no prescribing of the drug, and can come before the other checks.

#' @importFrom purrr imap list_rbind
#' @noRd
run_payments_step <- function(connection, sources, records, drug, settings, save_table,
                              verbose) {
  DBI::dbWriteTable(connection, "study_doctors",
                    data.frame(NPI = records$doctor_traits$npi), overwrite = TRUE)
  tables <- list(named_alone = count_named_alone(connection, settings$labels),
                 first_named_alone = count_first_named_alone(records, settings))
  coded <- mark_product_codes(connection, sources$payment_tables, drug, settings)
  if (is.null(coded)) {
    log_step(verbose, "No product codes (NDC) to compare: ",
             if (length(drug$ndc_codes) == 0) "the drug file gives none" else
               "the payment files here don't hold them")
  } else {
    tables$product_codes <- count_product_codes(coded)
    tables$names_beside_code <- list_names_beside_code(coded)
  }
  purrr::iwalk(tables, save_table)
  log_step(verbose, "Payments counted. No prescribing of the drug was read.")
  tables
}

# Payments and doctors by year. A payment can be in several of the "with" rows. Products
# named beside the drug to 10 doctors or fewer aren't listed.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr arrange bind_rows
#' @noRd
count_named_alone <- function(connection, labels, how_many = 12) {
  totals_of <- \(from, title) paste(
    "SELECT", title, "AS payment, CAST(year(payment_date) AS VARCHAR) AS year, NPI,",
    "payment_id FROM", from, "JOIN study_doctors USING (NPI)",
    "WHERE names_drug AND payment_date IS NOT NULL")
  with_others <- paste(
    "(SELECT DISTINCT marked_payments.*, PaySum.DrugName, payment_names.is_class",
    "FROM marked_payments JOIN PaySum USING (payment_id)",
    "JOIN payment_names ON PaySum.DrugName = payment_names.product_name",
    "WHERE NOT payment_names.is_drug)")
  quoted <- \(...) paste0("'", gsub("'", "''", paste0(...)), "'")
  kinds <- c(
    totals_of("marked_payments", quoted("1 Names ", labels$drug)),
    paste(totals_of("marked_payments", quoted("2 Names ", labels$drug, " alone")),
          "AND names_alone"),
    paste(totals_of(with_others, quoted("3 Names it with another ", labels$class)),
          "AND is_class"),
    totals_of(with_others, "'4 Names it with ' || DrugName"))
  counted <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH kinds AS (", paste(kinds, collapse = " UNION ALL "), ")",
    "SELECT payment, year, COUNT(DISTINCT NPI) AS doctors,",
    "COUNT(DISTINCT payment_id) AS payments FROM kinds GROUP BY 1, 2 UNION ALL",
    "SELECT payment, 'all years', COUNT(DISTINCT NPI), COUNT(DISTINCT payment_id)",
    "FROM kinds GROUP BY 1")))
  all_years <- counted[counted$year == "all years" & counted$doctors > 10, ]
  all_years <- all_years[order(substr(all_years$payment, 1, 1), -all_years$payments), ]
  own_rows <- sum(!startsWith(all_years$payment, "4"))
  kept <- utils::head(all_years$payment, own_rows + how_many)
  shown <- counted[counted$payment %in% kept, ] |>
    dplyr::arrange(match(.data$payment, kept), .data$year == "all years", .data$year) |>
    hide_with_payments()
  totals <- hide_total_of_one(ifelse(is.na(shown$payments), "hidden",
                                     as.character(shown$payments)), shown$payment,
                              shown$year == "all years")
  shown$payments <- drop(totals)
  shown$payment <- sub("^[1-4] ", "", shown$payment)
  shown
}

# Newly paid doctors by whether all their payments about the drug in the first month name
# it alone. The rule of the protocol reads the last group after more doctors have left.
#' @importFrom purrr imap list_rbind
#' @noRd
count_first_named_alone <- function(records, settings) {
  first <- find_named_alone(records$payment_months, settings$clean_months)
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months)
  counted <- doctors$npi[!doctors$paid_in_clean_period &
                           doctors$first_payment_year %in% settings$payment_years]
  groups <- list("All OBGYNs" = counted)
  if (settings$need_class_drug) groups[["OBGYNs of the study's class"]] <-
    intersect(counted, doctors$npi[doctors$early_class_claims > 0])
  purrr::imap(groups, \(npis, group) {
    n_alone <- sum(npis %in% first$alone)
    parts <- show_part(c(n_alone, length(npis) - n_alone), length(npis))
    cbind(tibble::tibble(group = group, first_payments = c("All name it alone",
                                                           "At least one names more")),
          parts)
  }) |>
    purrr::list_rbind() |>
    tibble::as_tibble()
}
