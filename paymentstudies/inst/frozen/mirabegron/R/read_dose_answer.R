# The reading rule of Addendum 3, fixed before it ran, applied to the dollar dose.
#' @importFrom assertthat assert_that
#' @importFrom dplyr filter
#' @importFrom tibble tibble
#' @noRd
read_dose_answer <- function(slopes, bands) {
  row_for <- \(wanted_group, wanted_part, wanted_outcome) {
    found <- dplyr::filter(slopes, .data$dose == "Dollars",
                           .data$group == wanted_group, .data$part == wanted_part,
                           .data$outcome == wanted_outcome)
    assertthat::assert_that(nrow(found) == 1, msg = paste(
      "Not one row for", wanted_group, wanted_part, wanted_outcome))
    found
  }
  lead_name <- dose_group_names()[1]
  lead <- row_for(lead_name, "For each doubling", "Claims, hidden counts as 0")
  as_ten <- row_for(lead_name, "For each doubling", "Claims, hidden counts as 10")
  eleven <- row_for(lead_name, "For each doubling", "At least 11 claims")
  widest <- row_for(lead_name, "For each doubling",
                    "Claims, widest limits for hidden counts")
  trend <- row_for(dose_group_names()[2], "Check: earlier trend",
                   "Claims, hidden counts as 0")
  nitrofurantoin <- row_for(lead_name, "Check: other drugs", "Nitrofurantoin claims")
  steps <- dplyr::filter(bands, .data$dose == "Dollars", .data$group == lead_name)
  holds <- c(
    lead$low > 0, as_ten$estimate > 0 && eleven$estimate > 0,
    nrow(steps) > 1 && all(diff(steps$more_claims_hidden_0) > 0),
    trend$low <= 0 && nitrofurantoin$low <= 0)
  answer <- if (all(holds)) "consistent with a dose response" else
    if (lead$low <= 0 && lead$high >= 0) "no clear dose response" else "mixed"
  tibble::tibble(
    question = c("1. Lead interval above zero",
                 "2. Above zero with hidden counts as 10, and for at least 11 claims",
                 "3. Dollar bands rise in order",
                 "4. Neither the earlier trend nor nitrofurantoin above zero",
                 "Widest limits for hidden counts leave out zero", "Answer"),
    reading = c(ifelse(holds, "yes", "no"),
                if (widest$low > 0 || widest$high < 0) "yes" else "no", answer))
}

#' @noRd
dose_group_names <- function() {
  c("None visible in the two years before", "All newly paid, adjusted for history")
}
