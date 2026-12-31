# Addendum 7, description only: who had a first Myrbetriq payment. One row for each row
# of the main analysis. Gender that the list doesn't give stays missing, and so does a
# state outside the district list. Nothing here touches the main analysis, which keeps
# census region and its own group for unlisted gender.
#' @importFrom dplyr arrange case_match distinct filter left_join mutate select summarise
#' @noRd
describe_characteristics <- function(records, main_stack, districts, settings) {
  first_state <- records$doctor_years |>
    dplyr::arrange(.data$npi, .data$service_year) |>
    dplyr::distinct(.data$npi, .keep_all = TRUE) |>
    dplyr::select("npi", "state") |>
    dplyr::left_join(districts, by = "state", relationship = "many-to-one")
  early <- records$doctor_years |>
    dplyr::filter(.data$service_year %in% settings$eligibility_years) |>
    dplyr::summarise(early_myrbetriq = any(.data$myrbetriq_claims > 0), .by = "npi")
  paid_early <- records$payment_months$npi[
    records$payment_months$n_other > 0 &
      records$payment_months$payment_month >= settings$clean_months[1] &
      records$payment_months$payment_month <= settings$clean_months[2]]
  main_stack |>
    dplyr::left_join(first_state, by = "npi", relationship = "many-to-one") |>
    dplyr::left_join(early, by = "npi", relationship = "many-to-one") |>
    dplyr::mutate(
      gender = dplyr::case_match(.data$gender, "F" ~ "Female", "M" ~ "Male"),
      early_myrbetriq = ifelse(.data$early_myrbetriq %in% TRUE, "Yes", "No"),
      early_other = ifelse(.data$npi %in% paid_early, "Yes", "No"),
      bladder_doublings = log2(expm1(.data$log_bladder_claims)),
      total_doublings = log2(expm1(.data$log_total_claims))) |>
    dplyr::select("npi", "comparison_id", "paid", "subspecialty", "gender", "district",
                  "early_myrbetriq", "early_other", "bladder_doublings",
                  "total_doublings")
}

# Column, name in the table, and whether it is a number or a group.
#' @importFrom tibble tribble
#' @noRd
list_characteristics <- function() {
  tibble::tribble(
    ~trait, ~characteristic, ~grouped,
    "gender", "Gender", TRUE,
    "subspecialty", "Subspecialty", TRUE,
    "district", "ACOG district", TRUE,
    "bladder_doublings", "Bladder drug claims, for each doubling", FALSE,
    "total_doublings", "All visible claims, for each doubling", FALSE,
    "early_myrbetriq", "Visible Myrbetriq in 2013 or 2014", TRUE,
    "early_other",
    "Payment for a product other than a bladder drug, August 2013 to 2014", TRUE)
}

#' @importFrom purrr map
#' @importFrom purrr list_rbind
#' @importFrom tibble tibble
#' @noRd
count_missing_traits <- function(described) {
  count_in <- \(is_missing, on_side) length(unique(described$npi[is_missing & on_side]))
  traits <- c("gender", "district")
  rows <- purrr::map(traits, \(trait) is.na(described[[trait]]))
  names(rows) <- traits
  rows$either <- Reduce(`|`, rows)
  purrr::map(names(rows), \(trait) tibble::tibble(
    trait = trait, paid = count_in(rows[[trait]], described$paid),
    comparison = count_in(rows[[trait]], !described$paid))) |> purrr::list_rbind()
}
