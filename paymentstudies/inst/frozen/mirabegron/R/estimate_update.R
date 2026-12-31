# Parts 1, 2 and 5 of Addendum 5. Each is the plan's estimate with its own earlier
# trend, for other payment years or other comparison doctors.
#' @importFrom dplyr mutate
#' @importFrom purrr list_rbind map
#' @noRd
estimate_update <- function(records, settings, smallest_subgroup, verbose) {
  updated <- update_settings(settings)
  stack_years <- \(payment_years) {
    comparisons <- yearly_comparisons(payment_years)
    list("Difference" = stack_comparisons(records, comparisons, updated),
         "Earlier trend" = stack_comparisons(records, shift_to_earlier(comparisons),
                                             updated))
  }
  all_years <- stack_years(updated$payment_years)
  parts <- list(
    "1. Updated main analysis" = all_years,
    "2. New years alone" = stack_years(new_payment_years()),
    "5. Later-paid comparison" = purrr::map(all_years, \(stacked)
      keep_later_paid(stacked, records, updated)))
  purrr::map(names(parts), \(part_name) purrr::map(names(parts[[part_name]]), \(kind)
    estimate_if_enough(parts[[part_name]][[kind]], paste0(part_name, ", ", tolower(kind)),
                       updated, verbose, smallest_subgroup) |>
      dplyr::mutate(part = part_name, estimate = kind, analysis = NULL, .before = 1)) |>
      purrr::list_rbind()) |>
    purrr::list_rbind()
}

# The rules fixed in Addendum 5 for doctors first paid in 2022 or 2023.
#' @noRd
read_new_years <- function(new_result, earlier_trend, smallest_paid_group) {
  if (is.na(new_result$difference)) return("Too few doctors for an estimate.")
  plan_reading <- read_result(new_result, earlier_trend, smallest_paid_group)
  # The plan's rule names a small group first, so a trend is added to it here.
  without_size <- read_result(new_result, earlier_trend, 0)
  if (startsWith(plan_reading, "Pilot") && startsWith(without_size, "Descriptive")) {
    plan_reading <- paste(plan_reading, "The groups were already changing differently",
                          "before the payment.")
  }
  direction <- if (new_result$low > 0) "The new years point the same way." else
    if (new_result$high < 0) "The new years point the other way." else
      "The new years neither confirm nor rule out the earlier result."
  paste(plan_reading, direction)
}

#' @importFrom tibble tibble
#' @noRd
read_addendum_5 <- function(estimates, long_trend, settings) {
  row <- \(part_name, kind) estimates[estimates$part == part_name &
                                        estimates$estimate == kind, ]
  part_rows <- \(part_name) list(row(part_name, "Difference"),
                                 row(part_name, "Earlier trend"),
                                 settings$smallest_paid_group)
  tibble::tibble(
    part = c("1. Updated main analysis", "2. New years alone",
             "3. Longer look at the earlier trend"),
    reading = c(do.call(read_result, part_rows("1. Updated main analysis")),
                do.call(read_new_years, part_rows("2. New years alone")),
                read_long_trend(long_trend)))
}
