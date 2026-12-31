# The real-data checks of the common protocol. Tests on invented doctors show that the
# code does what it says. These tables show whether the files themselves can be trusted
# for this drug. Prescribing in or after a payment year is read once, in go_or_stop(),
# as one number for paid and comparison doctors together.

# When a check asks for a closer look. The numbers are part of the frozen protocol.
#' @noRd
validity_limits <- function() {
  list(valid_npi = 0.999, same_name = 0.95, right_year = 0.99, looks_repeated = 0.05,
       own_maker = 0.95, same_specialty = 0.90, code_only = 0.05)
}

# Runs every check and saves each table as soon as it is made. load_records loads the
# doctors under given settings, so that the earlier rule's count can be made again.
#' @noRd
run_validation <- function(connection, sources, records, load_records, stop_checks, drug,
                           settings, save_table, verbose) {
  tables <- list()
  keep <- \(group_totals, table_name) {
    save_table(group_totals, table_name)
    tables[[table_name]] <<- group_totals
  }
  study_npis <- records$doctor_traits$npi
  DBI::dbWriteTable(connection, "study_doctors", data.frame(NPI = study_npis),
                    overwrite = TRUE)
  whole_stack <- stack_comparisons(records, yearly_comparisons(settings$payment_years),
                                   settings)
  go_or_stop <- assess_go_or_stop(whole_stack, records, settings)
  # From here on nothing holds a claim after a payment.
  main_stack <- whole_stack |>
    dplyr::select("npi", "comparison_id", "paid", "subspecialty", "gender", "region")
  log_step(verbose, "Checking the files: ", length(study_npis), " OBGYNs")
  coded <- mark_product_codes(connection, sources$payment_tables, drug, settings)
  validity <- rbind(
    tibble::tibble(check = paste("Stop check of the full step:", stop_checks$check),
                   measured = stop_checks$measured, expected = stop_checks$must_be,
                   finding = ifelse(stop_checks$passed, "as expected", "stop")),
    check_validity(connection, sources, records, drug, settings),
    check_product_codes(coded, drug),
    tibble::tibble(check = paste("Go or stop:", go_or_stop$rule),
                   measured = suppressWarnings(as.numeric(go_or_stop$measured)),
                   expected = go_or_stop$limit,
                   finding = ifelse(go_or_stop$finding == "go", "as expected",
                                    go_or_stop$finding)))
  keep(validity, "validity_checks")
  keep(go_or_stop, "go_or_stop")
  if (length(settings$named_alone_years) > 0) keep(
    count_kept_alone(whole_stack, records, settings), "kept_named_alone")
  log_step(verbose, "Payments and claims by what they name")
  keep(count_payment_kinds(connection), "payment_kinds")
  keep(count_named_together(connection), "named_together")
  keep(count_makers(connection), "payment_makers")
  if (!is.null(coded)) {
    keep(count_product_codes(coded), "product_codes")
    keep(list_names_beside_code(coded), "names_beside_code")
  }
  keep(count_claim_kinds(records), "claim_kinds")
  keep(show_class_names(records$names_found), "class_names")
  keep(count_missing_payment_facts(connection), "missing_payment_facts")
  log_step(verbose, "The 2022 list, and what is missing for each doctor")
  keep(count_subspecialties(records, main_stack, settings), "subspecialty_groups")
  keep(count_missing_facts(records, main_stack, settings), "missing_facts")
  keep(describe_unlisted(records, settings), "listed_and_unlisted")
  log_step(verbose, "What came before the first payment")
  keep(count_payment_quarters(records, settings), "payment_timing")
  keep(describe_time_before(records, main_stack, settings), "before_first_payment")
  log_step(verbose, "Who was left out, and why")
  keep(count_attrition(records, main_stack, settings), "cohort_attrition")
  keep(count_kept_by_year(records, settings), "kept_by_year")
  early_specialties <- read_early_specialties(connection, sources$partd_tables, settings)
  earlier_rule <- settings
  earlier_rule$medicare_only <- FALSE
  log_step(verbose, "Loading once more under the earlier rule, to explain its count")
  earlier <- if (settings$medicare_only) load_records(earlier_rule) else records
  keep(reconcile_counts(records, earlier, early_specialties, main_stack, settings),
       "reconciliation")
  stopped <- validity$check[validity$finding == "stop"]
  closer <- validity$check[validity$finding == "look closer"]
  log_step(verbose, "Checks that must pass: ", if (length(stopped) == 0) "all passed" else
    paste("FAILED:", paste(stopped, collapse = "; ")))
  log_step(verbose, "Checks that ask for a closer look: ", if (length(closer) == 0)
    "none" else paste(closer, collapse = "; "))
  log_step(verbose, "Validation finished. Later prescribing was read as one number ",
           "for both sides together, never apart.")
  tables
}

# --- Can the files be trusted -----------------------------------------------------

#' @importFrom purrr list_rbind
#' @importFrom tibble tibble
#' @noRd
check_validity <- function(connection, sources, records, drug, settings) {
  limits <- validity_limits()
  one <- \(query) DBI::dbGetQuery(connection, query)[[1]][1]
  row <- \(check, measured, expected, finding) tibble::tibble(
    check = check, measured = round(as.numeric(measured), 4), expected = expected,
    finding = finding)
  must_be_zero <- \(check, measured) row(check, measured, "0",
                                         if (measured == 0) "as expected" else "stop")
  at_least <- \(check, measured, limit) row(
    check, measured, paste("at least", limit),
    if (is.na(measured)) "not in the files" else if (measured >= limit) "as expected" else
      "look closer")
  recount <- recount_a_second_way(connection, sources, records, drug, settings)
  payment_npis <- DBI::dbGetQuery(connection, paste(
    "SELECT DISTINCT file_npi AS npi FROM OP WHERE file_npi IS NOT NULL"))$npi
  repeated <- one(paste(
    "SELECT 1 - COUNT(*) / SUM(n_same) FROM (SELECT COUNT(*) AS n_same FROM OP",
    "JOIN marked_payments USING (payment_id) JOIN study_doctors",
    "ON OP.NPI = study_doctors.NPI WHERE names_drug",
    "GROUP BY OP.NPI, OP.payment_date, PaymentAmount, maker, nature, drug_names)"))
  smallest_claims <- one("SELECT MIN(TotalClaims) FROM Prescriber")
  unread_claims <- one("SELECT COUNT(*) FROM Prescriber WHERE TotalClaims IS NULL")
  record_repeats <- one(paste(
    "SELECT COUNT(record_id) - COUNT(DISTINCT (Year, record_id)) FROM OP_all",
    "JOIN study_doctors ON OP_all.NPI = study_doctors.NPI"))
  has_records <- one("SELECT COUNT(record_id) FROM OP_all") > 0
  right_year <- one(paste("SELECT AVG(CASE WHEN year(payment_date) = Year THEN 1 ELSE 0",
                          "END) FROM OP JOIN study_doctors ON OP.NPI = study_doctors.NPI"))
  as_obgyn <- one(paste(
    "SELECT AVG(CASE WHEN says_obgyn THEN 1 ELSE 0 END) FROM (SELECT OP.NPI,",
    "COALESCE(bool_or(specialty LIKE '%obstetrics%' OR specialty LIKE '%gynecolog%'),",
    "false) AS says_obgyn FROM OP JOIN study_doctors ON OP.NPI = study_doctors.NPI",
    "GROUP BY 1)"))
  makers_known <- length(settings$maker_names) > 0 && one("SELECT COUNT(maker) FROM OP") > 0
  own_maker <- if (makers_known) one(paste(
    "SELECT AVG(CASE WHEN same_maker THEN 1 ELSE 0 END) FROM marked_payments",
    "JOIN study_doctors ON marked_payments.NPI = study_doctors.NPI WHERE names_drug")) else
      NA_real_
  as_device <- count_named_as_device(connection, drug)
  names_agree <- compare_last_names(connection, sources$partd_tables, settings)
  list_npis <- records$reference_doctors$npi
  purrr::list_rbind(list(
    must_be_zero("Years where paid doctors differ when counted a second way",
                 recount$payment_differences),
    must_be_zero("Years where prescribers differ when counted a second way",
                 recount$claim_differences),
    must_be_zero("Repeated doctor-years or doctor-months",
                 anyDuplicated(records$doctor_years[c("npi", "service_year")]) +
                   anyDuplicated(records$payment_months[c("npi", "payment_month")])),
    row("Smallest visible number of claims", smallest_claims, "at least 11",
        if (isTRUE(smallest_claims >= 11)) "as expected" else "stop"),
    must_be_zero("Claim rows whose number can't be read", unread_claims),
    at_least("Study OBGYNs' NPIs with a valid check digit",
             mean(has_valid_check_digit(records$doctor_traits$npi)), limits$valid_npi),
    at_least("NPIs on payments with a valid check digit",
             mean(has_valid_check_digit(payment_npis)), limits$valid_npi),
    at_least("NPIs on the 2022 list with a valid check digit",
             mean(has_valid_check_digit(list_npis)), limits$valid_npi),
    at_least("Paid doctors whose last name agrees in both files, NPI on the payment",
             names_agree[["in_file"]], limits$same_name),
    at_least("Paid doctors whose last name agrees in both files, NPI linked for 2013-14",
             names_agree[["linked"]], limits$same_name),
    at_least("Paid study OBGYNs who are OBGYNs in the payment files too", as_obgyn,
             limits$same_specialty),
    at_least("Payments dated in their own program year", right_year, limits$right_year),
    row("Payment records whose number repeats within a year",
        if (has_records) record_repeats else NA, "0", if (!has_records)
          "not in the files" else if (record_repeats == 0) "as expected" else
            "look closer"),
    row("Payments about the drug that look repeated", repeated,
        paste("at most", limits$looks_repeated),
        if (isTRUE(repeated <= limits$looks_repeated)) "as expected" else "look closer"),
    at_least("Payments about the drug that come from its own company", own_maker,
             limits$own_maker),
    row("Payments that name the drug only as a device", as_device, "0",
        if (is.na(as_device)) "not in the files" else if (as_device == 0)
          "as expected" else "look closer"),
    row("Study OBGYNs who are on the 2022 list",
        mean(records$doctor_traits$npi %in% list_npis), "", "for information"),
    row("Doctors on the 2022 list who are study OBGYNs",
        mean(list_npis %in% records$doctor_traits$npi), "", "for information")))
}

# An NPI's last digit is a check digit: Luhn's sum over the number with 80840 before it.
#' @noRd
has_valid_check_digit <- function(npis) {
  npis <- as.character(npis)
  well_formed <- grepl("^[12][0-9]{9}$", npis)
  valid <- rep(FALSE, length(npis))
  if (!any(well_formed)) return(valid)
  digits <- matrix(as.integer(unlist(strsplit(npis[well_formed], ""))), nrow = 10)
  doubled <- digits[c(1, 3, 5, 7, 9), , drop = FALSE] * 2
  doubled <- doubled - 9 * (doubled > 9)
  # 24 is what the prefix 80840 adds.
  valid[well_formed] <- (colSums(doubled) +
    colSums(digits[c(2, 4, 6, 8, 10), , drop = FALSE]) + 24) %% 10 == 0
  valid
}

# Counts paid doctors and prescribers straight from the raw tables with plain queries
# that share nothing with the loading steps, and compares year by year. Payments are
# compared where the NPI is on the payment itself.
#' @importFrom purrr pmap_dbl
#' @noRd
recount_a_second_way <- function(connection, sources, records, drug, settings) {
  own_names <- c(drug$brand_names, drug$generic_names)
  simple <- length(drug$leave_out_names) == 0 && is.null(drug$payment_must_say) &&
    drug$match_names == "whole names" && length(drug$generic_names) == 0
  if (!simple) {
    # A drug with special name rules is recounted from the names that were counted.
    found <- records$names_found
    own_names <- \(source) unique(found$product_name[found$source == source &
                                                       found$is_drug])
    matches <- \(column, source) sprintf("lower(trim(%s)) IN (%s)", column, paste0(
      "'", gsub("'", "''", own_names(source)), "'", collapse = ", "))
  } else {
    pattern <- paste0("(^|[^a-z])(", paste(stringr::str_escape(own_names),
                                           collapse = "|"), ")([^a-z]|$)")
    matches <- \(column, source) sprintf("regexp_matches(lower(%s), '%s')", column,
                                         gsub("'", "''", pattern))
  }
  with_npi <- dplyr::filter(sources$payment_tables, !is.na(.data$npi_column),
                            .data$program_year %in% settings$data_years)
  payments_raw <- purrr::pmap_dbl(with_npi, \(program_year, table_name, npi_column,
                                              product_columns, ...)
    DBI::dbGetQuery(connection, sprintf(paste(
      "SELECT COUNT(DISTINCT trim(CAST(\"%s\" AS VARCHAR))) AS n FROM payments.\"%s\"",
      "WHERE trim(CAST(\"%s\" AS VARCHAR)) IN (SELECT NPI FROM study_doctors)",
      "AND (%s)"), npi_column, table_name, npi_column, paste(matches(
        paste0("\"", product_columns, "\""), "payments"), collapse = " OR ")))$n)
  counted <- DBI::dbGetQuery(connection, paste(
    "SELECT Year AS year, COUNT(DISTINCT OP.file_npi) AS n FROM OP JOIN marked_payments",
    "USING (payment_id) JOIN study_doctors ON OP.file_npi = study_doctors.NPI",
    "WHERE names_drug GROUP BY 1"))
  payments_counted <- dplyr::coalesce(
    as.numeric(counted$n[match(with_npi$program_year, counted$year)]), 0)
  claims_raw <- purrr::pmap_dbl(sources$partd_tables, \(table_name, database_name, ...)
    DBI::dbGetQuery(connection, sprintf(paste(
      "SELECT COUNT(DISTINCT trim(CAST(Prscrbr_NPI AS VARCHAR))) AS n FROM %s.\"%s\"",
      "WHERE trim(CAST(Prscrbr_NPI AS VARCHAR)) IN (SELECT NPI FROM study_doctors)",
      "AND %s"), database_name, table_name, if (simple) matches("Brnd_Name", "claims") else
        paste0("(lower(trim(Brnd_Name)), lower(trim(Gnrc_Name))) IN ",
               "(SELECT (product_name, generic_name) FROM claim_names WHERE is_drug)")))$n)
  seen <- records$doctor_years[records$doctor_years$drug_claims > 0, ]
  claims_counted <- vapply(sources$partd_tables$service_year, \(year)
    sum(seen$service_year == year), numeric(1))
  list(payment_differences = sum(payments_raw != payments_counted),
       claim_differences = sum(claims_raw != claims_counted))
}

# In 2013 to 2015 a payment could name a product as a device. The study reads drugs only,
# so a drug sold as a ring or a device could be missed in the years that show who had
# already been paid.
#' @noRd
count_named_as_device <- function(connection, drug) {
  if (DBI::dbGetQuery(connection, "SELECT COUNT(device_names) AS n FROM OP_all")$n == 0) {
    return(NA_real_)
  }
  pattern <- paste0("(^|[^a-z])(", paste(
    stringr::str_escape(c(drug$brand_names, drug$generic_names)), collapse = "|"),
    ")([^a-z]|$)")
  hit <- \(column) sprintf("COALESCE(regexp_matches(array_to_string(%s, ' ; '), '%s'),
    false)", column, gsub("'", "''", pattern))
  as.numeric(DBI::dbGetQuery(connection, paste(
    "SELECT COUNT(*) AS n FROM OP_all JOIN study_doctors",
    "ON OP_all.NPI = study_doctors.NPI WHERE", hit("device_names"), "AND NOT",
    hit("drug_names")))$n)
}

# Whether the payment file and Medicare's file give the same last name for one NPI.
# Letters only, and a name inside a longer one counts, for double names.
#' @noRd
compare_last_names <- function(connection, partd_tables, settings) {
  named <- partd_tables[!is.na(partd_tables$last_name_column), ]
  no_names <- nrow(named) == 0 ||
    DBI::dbGetQuery(connection, "SELECT COUNT(last_name) AS n FROM OP_all")$n == 0
  if (no_names) return(c(in_file = NA_real_, linked = NA_real_))
  letters_of <- \(column) sprintf("regexp_replace(lower(%s), '[^a-z]', '', 'g')", column)
  medicare_names <- paste(sprintf(
    paste("SELECT DISTINCT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS NPI, %s AS name",
          "FROM %s.\"%s\" WHERE trim(CAST(Prscrbr_NPI AS VARCHAR)) IN",
          "(SELECT NPI FROM study_doctors)"), letters_of("Prscrbr_Last_Org_Name"),
    named$database_name, named$table_name),
    collapse = " UNION ")
  DBI::dbExecute(connection, paste(
    "CREATE OR REPLACE TEMP TABLE medicare_last_names AS SELECT * FROM (", medicare_names,
    ") WHERE length(name) > 1"))
  share_that_agree <- \(which_payments) DBI::dbGetQuery(connection, paste(
    "SELECT AVG(CASE WHEN agrees THEN 1 ELSE 0 END) AS share FROM (SELECT paid.NPI,",
    "bool_or(paid.name = m.name OR contains(paid.name, m.name) OR",
    "contains(m.name, paid.name)) AS agrees FROM (SELECT DISTINCT OP_all.NPI AS NPI,",
    letters_of("last_name"), "AS name FROM OP_all JOIN study_doctors",
    "ON OP_all.NPI = study_doctors.NPI WHERE last_name IS NOT NULL AND", which_payments,
    ") AS paid JOIN medicare_last_names AS m ON paid.NPI = m.NPI",
    "WHERE length(paid.name) > 1 GROUP BY 1)"))$share
  c(in_file = share_that_agree("file_npi IS NOT NULL"),
    linked = share_that_agree(paste("file_npi IS NULL AND Year IN (",
                                    paste(settings$link_years, collapse = ", "), ")")))
}

# --- What the payments and claims name ----------------------------------------------

# Every payment to a study OBGYN goes to one kind. The product-specific ones are the
# first three.
#' @noRd
count_payment_kinds <- function(connection) {
  kinds <- paste(
    "CASE WHEN names_alone THEN '1 Names the drug alone'",
    "WHEN names_drug AND (names_class_too OR names_related) THEN",
    "'2 Names the drug and another drug of its class'",
    "WHEN names_drug THEN '3 Names the drug and other products'",
    "WHEN names_class THEN '4 Names other drugs of the class, not this one'",
    "WHEN same_maker THEN '5 Same company, anything else'",
    "WHEN DrugCount > 0 THEN '6 Another company, other products'",
    "ELSE '7 Another company, no product named' END")
  counts <- DBI::dbGetQuery(connection, paste(
    "WITH with_class AS (SELECT payment_id, bool_or(is_class AND NOT is_drug)",
    "AS names_class_too FROM PaySum JOIN payment_names",
    "ON PaySum.DrugName = payment_names.product_name GROUP BY 1), kinds AS (SELECT",
    "CAST(year(marked_payments.payment_date) AS VARCHAR) AS year, marked_payments.NPI,",
    kinds, "AS kind FROM marked_payments LEFT JOIN with_class USING (payment_id)",
    "JOIN study_doctors ON marked_payments.NPI = study_doctors.NPI",
    "WHERE marked_payments.payment_date IS NOT NULL)",
    "SELECT kind, year, COUNT(DISTINCT NPI) AS doctors, COUNT(*) AS payments FROM kinds",
    "GROUP BY 1, 2 UNION ALL SELECT kind, 'all years', COUNT(DISTINCT NPI), COUNT(*)",
    "FROM kinds GROUP BY 1 ORDER BY 1, 2"))
  shown <- hide_with_payments(tibble::as_tibble(counts))
  totals <- hide_total_of_one(ifelse(is.na(shown$payments), "hidden",
                                     as.character(shown$payments)), shown$kind,
                              shown$year == "all years")
  shown$payments <- suppressWarnings(as.numeric(drop(totals)))
  shown
}

#' @importFrom dplyr mutate
#' @noRd
hide_with_payments <- function(counts) {
  counts$payments <- ifelse(counts$doctors >= 1 & counts$doctors <= 10, NA,
                            counts$payments)
  hide_small_counts(counts, "doctors")
}

#' @noRd
count_named_together <- function(connection, how_many = 15) {
  counts <- DBI::dbGetQuery(connection, sprintf(paste(
    "SELECT others.DrugName AS named_with_the_drug, COUNT(DISTINCT others.NPI) AS doctors,",
    "COUNT(DISTINCT others.payment_id) AS payments FROM PaySum AS others",
    "JOIN marked_payments USING (payment_id) JOIN study_doctors",
    "ON others.NPI = study_doctors.NPI LEFT JOIN payment_names",
    "ON others.DrugName = payment_names.product_name WHERE names_drug",
    "AND others.DrugName IS NOT NULL AND NOT payment_names.is_drug",
    "GROUP BY 1 HAVING COUNT(DISTINCT others.NPI) > 10",
    "ORDER BY 2 DESC, 1 LIMIT %d"), how_many))
  tibble::as_tibble(counts)
}

#' @noRd
count_makers <- function(connection) {
  counts <- DBI::dbGetQuery(connection, paste(
    "SELECT COALESCE(maker, 'not stated') AS company, COUNT(DISTINCT OP.NPI) AS doctors,",
    "COUNT(*) AS payments FROM OP JOIN marked_payments USING (payment_id)",
    "JOIN study_doctors ON OP.NPI = study_doctors.NPI WHERE names_drug",
    "GROUP BY 1 ORDER BY 2 DESC, 1"))
  hide_with_payments(tibble::as_tibble(counts))
}

#' @importFrom dplyr n_distinct summarise
#' @noRd
count_claim_kinds <- function(records) {
  records$doctor_years |>
    dplyr::mutate(sees_drug = .data$drug_claims > 0,
                  sees_other = .data$class_claims - .data$drug_claims > 0) |>
    dplyr::summarise(
      obgyns = dplyr::n(), drug_visible = sum(.data$sees_drug),
      other_class_drug_visible = sum(.data$sees_other),
      both_visible = sum(.data$sees_drug & .data$sees_other),
      .by = "service_year") |>
    dplyr::arrange(.data$service_year) |>
    dplyr::rename(year = "service_year") |>
    hide_small_counts(c("drug_visible", "other_class_drug_visible", "both_visible"))
}

# Every spelling that counted toward the class, to see whether a pill hides in a class of
# creams. names_found shows the drug's own spellings.
#' @noRd
show_class_names <- function(names_found) {
  names_found |>
    dplyr::filter(.data$is_class, !.data$is_drug, .data$n_doctors > 10) |>
    dplyr::arrange(.data$source, dplyr::desc(.data$n_doctors)) |>
    dplyr::select("source", "product_name", "generic_name", "n_doctors")
}

# --- What is missing ---------------------------------------------------------------

#' @noRd
count_missing_payment_facts <- function(connection) {
  share <- \(condition, name) sprintf(
    "round(AVG(CASE WHEN %s THEN 1 ELSE 0 END), 4) AS %s", condition, name)
  rows <- DBI::dbGetQuery(connection, paste(
    "SELECT Year AS program_year, COUNT(*) AS payments_to_study_obgyns,",
    paste(share("file_npi IS NULL", "no_npi_on_the_payment"),
          share("payment_date IS NULL", "no_date"),
          share("PaymentAmount IS NULL", "no_amount"),
          share("DrugCount = 0", "no_product_named"),
          share("nature IS NULL OR nature = ''", "no_purpose"), sep = ", "),
    "FROM OP JOIN study_doctors ON OP.NPI = study_doctors.NPI GROUP BY 1 ORDER BY 1"))
  tibble::as_tibble(rows)
}

# The count, its share, and nothing for a group of 1 to 10 or a group whose rest is.
#' @importFrom tibble tibble
#' @noRd
show_part <- function(count, total) {
  few <- \(n) n >= 1 & n <= 10
  hidden <- few(count) | few(total - count)
  tibble::tibble(doctors = ifelse(few(count), "1 to 10", ifelse(
    hidden, "all but 1 to 10", as.character(count))),
    share = ifelse(hidden | total == 0, NA_real_, round(count / total, 4)))
}

#' @importFrom purrr imap list_rbind map
#' @noRd
count_missing_facts <- function(records, main_stack, settings) {
  years <- settings$eligibility_years
  rows_in <- \(year) records$doctor_years$npi[records$doctor_years$service_year == year]
  traits <- records$doctor_traits
  facts <- c(
    list("Subspecialty unknown" = traits$npi[traits$subspecialty == "Unknown"],
         "Not on the 2022 list" = setdiff(traits$npi, records$reference_doctors$npi),
         "Gender unknown" = traits$npi[traits$gender == "Unknown"],
         "Region other or unknown" = traits$npi[traits$region == "Other"]),
    purrr::map(stats::setNames(years, paste("No Part D row in", years)),
               \(year) setdiff(traits$npi, rows_in(year))))
  groups <- list("All OBGYNs" = traits$npi,
                 "Newly paid, main analysis" = unique(main_stack$npi[main_stack$paid]),
                 "Comparison, main analysis" = unique(main_stack$npi[!main_stack$paid]))
  purrr::imap(facts, \(npis_missing, fact) purrr::imap(groups, \(group_npis, group)
    cbind(tibble::tibble(missing = fact, group = group),
          show_part(sum(group_npis %in% npis_missing), length(group_npis)))) |>
    purrr::list_rbind()) |>
    purrr::list_rbind() |>
    tibble::as_tibble()
}

# Why a doctor isn't on a list made in 2022: most may have stopped by then. Read as the
# share with a Part D row in the first and in the last year.
#' @noRd
describe_unlisted <- function(records, settings) {
  npis <- records$doctor_traits$npi
  listed <- npis %in% records$reference_doctors$npi
  rows <- records$doctor_years
  has_row <- \(year) npis %in% rows$npi[rows$service_year == year]
  years <- unique(c(min(settings$eligibility_years), 2018,
                    min(2022, max(settings$data_years))))
  purrr::map(list("On the 2022 list" = listed, "Not on the 2022 list" = !listed),
    \(group) purrr::map(years, \(year) cbind(
      tibble::tibble(with_a_part_d_row_in = year, of_doctors = sum(group)),
      show_part(sum(has_row(year)[group]), sum(group)))) |> purrr::list_rbind()) |>
    purrr::list_rbind(names_to = "group") |>
    hide_small_counts("of_doctors") |>
    tibble::as_tibble()
}

# How common each subspecialty is, the unknown one among them, in each group.
#' @importFrom purrr imap list_rbind
#' @noRd
count_subspecialties <- function(records, main_stack, settings) {
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months)
  in_class <- doctors$early_class_claims > 0
  groups <- list(
    "All OBGYNs" = doctors$npi,
    "Class prescribers" = doctors$npi[in_class],
    "Newly paid, main analysis" = unique(main_stack$npi[main_stack$paid]),
    "Comparison, main analysis" = unique(main_stack$npi[!main_stack$paid]))
  if (!settings$need_class_drug) groups[["Class prescribers"]] <- NULL
  levels_found <- sort(unique(doctors$subspecialty))
  purrr::imap(groups, \(group_npis, group) {
    counts <- as.integer(table(factor(
      doctors$subspecialty[doctors$npi %in% group_npis], levels_found)))
    parts <- show_part(counts, length(group_npis))
    parts$doctors <- hide_counts_in_set(counts)
    parts$share[parts$doctors %in% c("hidden", "1 to 10")] <- NA_real_
    cbind(tibble::tibble(group = group, subspecialty = levels_found), parts)
  }) |>
    purrr::list_rbind() |>
    tibble::as_tibble()
}

# --- What came first ---------------------------------------------------------------

#' @importFrom dplyr count filter mutate
#' @noRd
count_payment_quarters <- function(records, settings) {
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months)
  counts <- doctors |>
    dplyr::filter(!.data$paid_in_clean_period, !is.na(.data$first_payment_year),
                  !settings$need_class_drug | .data$early_class_claims > 0) |>
    dplyr::mutate(quarter = paste0("Q", (.data$first_payment_month - 1) %/% 3 + 1)) |>
    dplyr::count(first_payment_year = .data$first_payment_year, .data$quarter,
                 name = "doctors")
  dplyr::mutate(counts, doctors = hide_counts_in_set(.data$doctors),
                .by = "first_payment_year")
}

# Payments and visible prescribing before the first payment, for paid doctors and for
# comparison doctors in the same years. The comparison share is weighted to the paid
# doctors' mix of years. The payment year itself and later ones are never read.
#' @importFrom dplyr filter left_join mutate summarise
#' @importFrom purrr imap list_rbind
#' @noRd
describe_time_before <- function(records, main_stack, settings) {
  drug <- settings$labels$drug
  by_year <- records$payment_months |>
    dplyr::mutate(year = as.integer(format(.data$payment_month, "%Y"))) |>
    dplyr::summarise(n_related = sum(.data$n_related),
                     n_class_other = sum(.data$n_class_other),
                     n_same_maker = sum(.data$n_same_maker),
                     n_other = sum(.data$n_other), .by = c("npi", "year"))
  stacked <- dplyr::mutate(main_stack, payment_year = as.integer(.data$comparison_id))
  key <- \(npi, year) paste(npi, year)
  paid_keys <- \(column) key(by_year$npi, by_year$year)[by_year[[column]] > 0]
  seen <- records$doctor_years$drug_claims > 0
  seen_keys <- key(records$doctor_years$npi, records$doctor_years$service_year)[seen]
  row_keys <- key(records$doctor_years$npi, records$doctor_years$service_year)
  in_reach <- \(n_back) can_measure(stacked$payment_year - n_back, settings)
  facts <- list()
  facts[[paste("Payment about", settings$labels$related, "the year before")]] <-
    list(keys = paid_keys("n_related"), back = 1)
  facts[[paste("Payment about another", settings$labels$class, "the year before")]] <-
    list(keys = paid_keys("n_class_other"), back = 1)
  if (length(settings$maker_names) > 0) {
    facts[["Payment by the same company the year before"]] <-
      list(keys = paid_keys("n_same_maker"), back = 1)
  }
  facts[["Payment about something outside the class the year before"]] <-
    list(keys = paid_keys("n_other"), back = 1)
  if (is.null(settings$labels$related)) facts[[1]] <- NULL
  for (n_back in 1:3) {
    facts[[paste("Visible", drug, "claims", n_back, if (n_back == 1) "year" else "years",
                 "before")]] <- list(keys = seen_keys, back = n_back, claims = TRUE)
  }
  purrr::imap(facts, \(fact, title) {
    has_row <- !isTRUE(fact$claims) |
      key(stacked$npi, stacked$payment_year - fact$back) %in% row_keys
    usable <- in_reach(fact$back) & has_row
    rows <- stacked[usable, ]
    if (sum(rows$paid) == 0 || all(rows$paid)) return(NULL)
    holds <- key(rows$npi, rows$payment_year - fact$back) %in% fact$keys
    year_weights <- table(rows$comparison_id[rows$paid]) / sum(rows$paid)
    by_comparison <- tapply(holds[!rows$paid], rows$comparison_id[!rows$paid], mean)
    paid_part <- show_part(sum(holds[rows$paid]), sum(rows$paid))
    comparison_doctors <- length(unique(rows$npi[holds & !rows$paid]))
    few <- comparison_doctors >= 1 && comparison_doctors <= 10
    tibble::tibble(
      came_before = title, paid_doctors_read = sum(rows$paid),
      paid_with_it = paid_part$doctors, paid_share = paid_part$share,
      comparison_share = if (few) NA_real_ else round(sum(
        by_comparison[names(year_weights)] * year_weights, na.rm = TRUE), 4))
  }) |>
    purrr::list_rbind() |>
    hide_small_counts("paid_doctors_read")
}

# --- Who was left out ----------------------------------------------------------------

# Which of the three years a doctor needs has no Part D row, the first one that lacks it.
#' @noRd
first_missing_year <- function(npi, payment_year, doctor_years) {
  if (length(npi) == 0) return(character())
  row_keys <- paste(doctor_years$npi, doctor_years$service_year)
  has_row <- \(shift) paste(npi, payment_year + shift) %in% row_keys
  dplyr::case_when(
    !has_row(-1) ~ "No Part D row the year before the first payment",
    !has_row(0) ~ "No Part D row in the year of the first payment",
    !has_row(1) ~ "No Part D row the year after the first payment",
    .default = "Kept")
}

#' @noRd
missing_year_reasons <- function() {
  paste("No Part D row", c("the year before", "in the year of", "the year after"),
        "the first payment")
}

# Every OBGYN lands in exactly one place, as a factor in the order of the table.
#' @importFrom dplyr case_when
#' @noRd
place_doctors <- function(records, main_stack, settings) {
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months)
  labels <- settings$labels
  span <- paste(unique(range(settings$payment_years)), collapse = " to ")
  used_as_comparison <- unique(main_stack$npi[!main_stack$paid])
  kept_paid <- unique(main_stack$npi[main_stack$paid])
  reasons <- missing_year_reasons()
  last_year <- max(settings$payment_years)
  year <- doctors$first_payment_year
  counted <- year %in% settings$payment_years
  place <- dplyr::case_when(
    settings$need_class_drug & doctors$early_class_claims == 0 ~ paste(
      "Left out: no visible", labels$class, "claim in",
      paste(unique(range(settings$eligibility_years)), collapse = " or ")),
    doctors$paid_in_clean_period ~ paste("Left out: already paid about", labels$drug,
                                         "from August 2013 to December 2014"),
    counted & doctors$npi %in% kept_paid ~ paste("Newly paid doctors, first paid", span),
    counted ~ paste0("Left out, first paid ", span, ": ", first_missing_year(
      doctors$npi, year, records$doctor_years)),
    doctors$npi %in% used_as_comparison & is.na(year) ~
      "Comparison doctors, never paid about it",
    doctors$npi %in% used_as_comparison ~ paste("Comparison doctors, first paid after",
                                                last_year),
    .default = paste("Left out: never paid by then, and no payment year with a Part D",
                     "row before, in and after it"))
  order_wanted <- unique(c(
    grep("^Left out: no visible", place, value = TRUE),
    grep("^Left out: already paid", place, value = TRUE),
    paste0("Left out, first paid ", span, ": ", reasons),
    paste("Newly paid doctors, first paid", span),
    grep("^Left out: never paid", place, value = TRUE),
    grep("^Comparison doctors", place, value = TRUE)))
  factor(place, order_wanted)
}

# The rows between the first and the last add up to the first one.
#' @importFrom tibble tibble
#' @noRd
count_attrition <- function(records, main_stack, settings) {
  counts <- table(place_doctors(records, main_stack, settings))
  used_as_comparison <- unique(main_stack$npi[!main_stack$paid])
  kept_paid <- unique(main_stack$npi[main_stack$paid])
  rbind(
    tibble::tibble(step = if (settings$medicare_only)
      "OBGYNs by Medicare's specialty, with any Part D row" else
      "OBGYNs with any Part D row", doctors = as.character(sum(counts))),
    tibble::tibble(step = names(counts),
                   doctors = hide_counts_in_set(as.integer(counts))),
    tibble::tibble(step = "Newly paid doctors who were comparison doctors first",
                   doctors = show_part(sum(kept_paid %in% used_as_comparison),
                                       length(kept_paid))$doctors))
}

# How many of the doctors who could count in each payment year had a Part D row before,
# in and after it. A different share kept on the two sides could bias the answer.
#' @importFrom dplyr filter
#' @importFrom purrr list_rbind map
#' @noRd
count_kept_by_year <- function(records, settings) {
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months) |>
    dplyr::filter(!.data$paid_in_clean_period,
                  !settings$need_class_drug | .data$early_class_claims > 0)
  by_year <- purrr::map(settings$payment_years, \(payment_year) {
    paid <- doctors$npi[doctors$first_payment_year %in% payment_year]
    unpaid <- doctors$npi[is.na(doctors$first_payment_year) |
                            doctors$first_payment_year > payment_year + 1]
    one_group <- \(npis, group) {
      found <- factor(first_missing_year(npis, payment_year, records$doctor_years),
                      c(missing_year_reasons(), "Kept"))
      as.data.frame(t(as.matrix(table(found)))) |>
        stats::setNames(c("no_row_before", "no_row_in_year", "no_row_after", "kept")) |>
        cbind(payment_year = as.character(payment_year), group = group,
              could_count = length(npis))
    }
    rbind(one_group(paid, "Newly paid"), one_group(unpaid, "Comparison"))
  }) |> purrr::list_rbind()
  parts <- c("no_row_before", "no_row_in_year", "no_row_after", "kept")
  overall <- by_year |>
    dplyr::summarise(dplyr::across(dplyr::all_of(c("could_count", parts)), sum),
                     payment_year = "all years", .by = "group")
  rows <- dplyr::bind_rows(by_year, overall)
  hidden <- t(apply(rows[parts], 1, hide_counts_in_set))
  hidden[, 4] <- hide_near_total(hidden[, 4], rows$kept, rows$could_count)
  hidden <- hide_total_of_one(hidden, rows$group, rows$payment_year == "all years")
  share <- function(part) round(rows[[part]] / pmax(rows$could_count, 1), 4)
  tibble::tibble(
    payment_year = rows$payment_year, group = rows$group,
    could_count = hide_small_counts(rows, "could_count")$could_count,
    no_row_before = hidden[, 1], no_row_in_year = hidden[, 2],
    no_row_after = hidden[, 3], kept = hidden[, 4],
    share_kept = ifelse(is_shown(hidden[, 4]), share("kept"), NA_real_),
    share_lost_after = ifelse(is_shown(hidden[, 3]), share("no_row_after"),
                              NA_real_)) |>
    dplyr::arrange(.data$group != "Newly paid", .data$payment_year)
}

# A group that is 1 to 10 short of its total would show how many left.
#' @noRd
hide_near_total <- function(shown, count, total) {
  gap <- total - count
  ifelse(gap >= 1 & gap <= 10 & is_shown(shown), "all but 1 to 10", shown)
}

#' @noRd
is_shown <- function(counts) grepl("^[0-9]+$", counts)

# When just one year of a group is hidden, its total would give the year away, so the
# total is hidden too.
#' @noRd
hide_total_of_one <- function(shown, group, is_total) {
  shown <- as.matrix(shown)
  for (one_group in unique(group)) for (column in seq_len(ncol(shown))) {
    years <- shown[group == one_group & !is_total, column]
    if (sum(!is_shown(years)) == 1) {
      shown[group == one_group & is_total, column] <- "hidden"
    }
  }
  shown
}

# The specialty Medicare gave each doctor in specialty_years, one row for each doctor. With
# two, the one of the latest year.
#' @noRd
read_early_specialties <- function(connection, partd_tables, settings) {
  early <- partd_tables[partd_tables$service_year %in% settings$specialty_years, ]
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT npi, arg_max(specialty, year) AS specialty FROM (",
    paste(sprintf(paste(
      "SELECT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS npi, trim(Prscrbr_Type) AS specialty,",
      "%d AS year FROM %s.\"%s\""), as.integer(early$service_year), early$database_name,
      early$table_name),
      collapse = " UNION ALL "),
    ") WHERE npi IN (SELECT npi FROM reference_doctors) GROUP BY 1")))
}

# From the earlier rule's count of newly paid doctors to the main analysis, with a reason
# for everyone who left.
#' @importFrom dplyr count filter mutate
#' @noRd
reconcile_counts <- function(records, earlier, early_specialties, main_stack, settings) {
  could_count <- \(from) {
    doctors <- describe_doctors(from, settings, "n_drug", settings$clean_months)
    doctors[doctors$first_payment_year %in% settings$payment_years &
              !doctors$paid_in_clean_period &
              (!settings$need_class_drug | doctors$early_class_claims > 0), ]
  }
  before <- could_count(earlier)
  now <- could_count(records)
  span <- paste(unique(range(settings$payment_years)), collapse = " to ")
  gone <- setdiff(before$npi, now$npi)
  specialty <- early_specialties$specialty[match(gone, early_specialties$npi)]
  specialty[is.na(specialty)] <- "no specialty given"
  sizes <- table(specialty)
  specialty[specialty %in% names(sizes)[sizes <= 10]] <- "another specialty"
  sizes <- sort(table(specialty), decreasing = TRUE)
  why <- first_missing_year(now$npi, now$first_payment_year, records$doctor_years)
  reasons <- factor(why, c(missing_year_reasons(), "Kept"))
  sizes_now <- as.integer(table(reasons))
  left <- hide_counts_in_set(sizes_now)
  left[4] <- hide_near_total(left[4], sizes_now[4], nrow(now))
  rbind(
    tibble::tibble(step = paste0("First paid ", span,
      ", OBGYNs by Medicare or the 2022 list"), doctors = as.character(nrow(before))),
    if (length(gone) > 0) tibble::tibble(step = paste(
      "Left out, on the 2022 list only. Medicare's specialty in", paste0(paste(
        unique(range(settings$specialty_years)), collapse = " to "), ":"), names(sizes)),
      doctors = hide_counts_in_set(as.integer(sizes))),
    tibble::tibble(step = "Added by the new rule",
                   doctors = as.character(length(setdiff(now$npi, before$npi)))),
    tibble::tibble(step = paste0("First paid ", span, ", OBGYNs by Medicare's specialty"),
                   doctors = as.character(nrow(now))),
    tibble::tibble(step = c(paste0("Left out. ", missing_year_reasons()),
                            "Newly paid doctors in the main analysis"), doctors = left))
}

# What was run, on which files, with which code. File names only, no folders.
#' @importFrom purrr map_dbl
#' @importFrom tibble tibble
#' @noRd
describe_run <- function(database_paths, link_paths, fingerprint) {
  code_files <- sort(list.files(c("R", "existing"), "[.]R$", full.names = TRUE))
  code_lines <- unlist(lapply(code_files, readLines, encoding = "UTF-8", warn = FALSE))
  sizes <- vapply(database_paths, \(path) format(file.size(path), big.mark = ","), "")
  tibble::tibble(
    item = c("Run at", "Choices", "Protocol", "Code", "R", "duckdb",
             paste("Database:", names(database_paths)),
             if (length(link_paths) > 0) paste("Link file", seq_along(link_paths))),
    value = c(format(Sys.time(), "%Y-%m-%d %H:%M %Z"), fingerprint,
              paste("version", frozen_protocol()$version, frozen_protocol()$fingerprint),
              if (length(code_files) == 0) "not read" else fingerprint_of(code_lines),
              as.character(getRversion()), as.character(utils::packageVersion("duckdb")),
              paste0(basename(unname(database_paths)), ", ", sizes, " bytes"),
              basename(link_paths)))
}
