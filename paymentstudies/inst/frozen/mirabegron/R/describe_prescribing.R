# Addendum 8: the main analysis's rows with Myrbetriq claims before and after, and the
# traits of Addendum 7. A hidden count is 0 here and always means 0 to 10.
#' @importFrom dplyr mutate
#' @noRd
describe_prescribing <- function(records, comparisons, districts, settings) {
  stacked <- stack_comparisons(records, comparisons, settings,
                               measure = \(doctor_years) doctor_years$myrbetriq_claims)
  describe_characteristics(records, stacked, districts, settings) |>
    dplyr::mutate(
      claims_before = stacked$before, claims_after = stacked$after,
      seen_before = ifelse(.data$claims_before > 0, "Yes", "No"),
      claims_doublings = ifelse(.data$claims_before > 0, log2(.data$claims_before / 11), 0),
      at_least_11 = .data$claims_after > 0,
      more = prescribes_more(.data$claims_before, .data$claims_after))
}

# At least 11 claims in the later year, and more than in the earlier one. With a hidden
# count before, 11 or more after is more for certain.
#' @importFrom assertthat assert_that
#' @noRd
prescribes_more <- function(claims_before, claims_after) {
  for (claims in list(claims_before, claims_after)) {
    assertthat::assert_that(!any(claims > 0 & claims <= 10),
      msg = "Counts of 1 to 10 are hidden in the files, so none should be here.")
  }
  claims_after > 0 & claims_after > claims_before
}

# The plot's rows from top to bottom. A payment for Myrbetriq comes first.
#' @importFrom tibble tribble
#' @noRd
list_prescribing_traits <- function() {
  tibble::tribble(
    ~trait, ~characteristic, ~grouped,
    "paid", "Payment for Myrbetriq", TRUE,
    "seen_before", "Visible Myrbetriq the year before (at 11 claims)", TRUE,
    "claims_doublings", "Those claims, for each doubling above 11", FALSE,
    "early_other",
    "Payment for a product other than a bladder drug, August 2013 to 2014", TRUE,
    "bladder_doublings", "Bladder drug claims, for each doubling", FALSE,
    "total_doublings", "All visible claims, for each doubling", FALSE,
    "gender", "Gender", TRUE,
    "subspecialty", "Subspecialty", TRUE,
    "district", "ACOG district", TRUE)
}
