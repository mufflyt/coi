# Everything in Addendum 3 for both groups of doctors and both doses.
#' @importFrom dplyr mutate
#' @importFrom purrr imap list_rbind map
#' @noRd
estimate_dose_response <- function(prepared, bands_path, settings, smallest_subgroup,
                                   verbose) {
  everyone <- gather_dose_doctors(prepared$main_stack, prepared$records, settings)
  log_step(verbose, "Doctors with under $1 for Myrbetriq, counted as $1: ",
           hide_small_counts(data.frame(count = sum(everyone$dollars < 1)), "count")$count)
  groups <- stats::setNames(list(keep_new_starters(everyone), everyone),
                            dose_group_names())
  claims_stack <- add_history(stack_comparisons(
    prepared$records, yearly_comparisons(settings$payment_years), settings,
    measure = \(doctor_years) doctor_years$myrbetriq_claims), prepared$records)
  share_stack <- add_history(prepared$main_stack, prepared$records)
  outcome_stacks <- list("Claims, hidden counts as 0" = claims_stack,
                         "At least 11 claims" = share_stack)
  stacks <- stats::setNames(list(purrr::map(outcome_stacks, keep_new_starters),
                                 outcome_stacks), dose_group_names())
  doses <- list(
    Dollars = list(column = "log_dollars",
                   band = \(doctors) band_dollars(doctors$dollars, bands_path)),
    Payments = list(column = "log_payments",
                    band = \(doctors) band_payments(doctors$n_payments)))
  parts <- purrr::imap(doses, \(dose, dose_name) {
    # The lead group decides which bands are joined, and both groups use them.
    joined <- join_small_bands(dose$band(groups[[1]]), smallest_subgroup)
    purrr::imap(groups, \(doctors, group_name) {
      log_step(verbose, dose_name, ", ", group_name)
      band <- unname(joined[as.character(dose$band(doctors))])
      label <- \(rows) dplyr::mutate(rows, dose = dose_name, group = group_name,
                                     .before = 1)
      list(slopes = label(estimate_dose_group(doctors, dose$column, settings,
                                              group_name == dose_group_names()[1])),
           bands = label(compare_bands(doctors, band, settings)),
           unpaid = label(compare_bands_with_unpaid(
             stacks[[group_name]], doctors, band, settings, smallest_subgroup, FALSE)))
    })
  })
  gather <- \(part) purrr::map(parts, \(by_group) purrr::map(by_group, part) |>
                                 purrr::list_rbind()) |> purrr::list_rbind()
  list(slopes = gather("slopes"), bands = gather("bands"), unpaid = gather("unpaid"))
}

# The number of doctors with $100 or less is hidden when it would show that 1 to 10
# doctors had more.
#' @importFrom dplyr mutate if_else
#' @noRd
hide_dose_counts <- function(slopes) {
  slopes |>
    dplyr::mutate(left_out = max(.data$doctors) - .data$doctors,
                  .by = c("dose", "group")) |>
    dplyr::mutate(doctors = dplyr::if_else(
      .data$doctors <= 10 | (.data$left_out >= 1 & .data$left_out <= 10),
      "hidden", as.character(.data$doctors)), left_out = NULL)
}

# Hides small shares and counts within each group's own set of bands.
#' @importFrom purrr list_rbind map
#' @noRd
hide_dose_bands <- function(bands) {
  sets <- split(bands, paste(bands$dose, bands$group))
  purrr::map(sets, hide_band_shares) |>
    purrr::list_rbind() |>
    hide_small_counts("doctors")
}
