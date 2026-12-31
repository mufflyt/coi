# Addendum 8, part 4: the plan's estimate with the doctors first paid in one quarter of
# the year at a time, read in three years, and the last quarter minus the first.
#' @importFrom dplyr n_distinct
#' @importFrom purrr imap list_rbind
#' @importFrom tibble tibble
#' @noRd
estimate_quarters <- function(records, settings, verbose) {
  first_months <- find_first_payments(records$payment_months, "n_myrbetriq",
                                      settings$clean_months)
  quarter_of <- stats::setNames((first_months$first_payment_month - 1) %/% 3 + 1,
                                first_months$npi)
  quarter_names <- c("January to March", "April to June", "July to September",
                     "October to December")
  years <- settings$payment_years
  readings <- list("Year after the payment" = yearly_comparisons(years),
                   "Payment year" = yearly_comparisons(years, outcome_offset = 0),
                   "Earlier trend" = shift_to_earlier(yearly_comparisons(years)))
  purrr::imap(readings, \(comparisons, reading) {
    log_step(verbose, "Quarter of the first payment, ", reading)
    stacked <- stack_comparisons(records, comparisons, settings)
    in_quarter <- ifelse(stacked$paid, quarter_of[stacked$npi], 0)
    stacks <- lapply(1:4, \(quarter) in_quarter %in% c(0, quarter))
    designs <- lapply(stacks, \(kept) build_design(stacked[kept, ]))
    differences <- \(doctor_weights) {
      four <- vapply(1:4, \(quarter) adjusted_difference(
        stacked[stacks[[quarter]], ], doctor_weights[stacks[[quarter]]],
        designs[[quarter]]), numeric(1))
      c(four, four[4] - four[1])
    }
    point <- differences(rep(1, nrow(stacked)))
    set.seed(settings$random_seed)
    draws <- vapply(seq_len(settings$bootstrap_samples), \(sample_number)
      differences(draw_doctor_weights(stacked$npi)), numeric(5))
    limits <- apply(draws, 1, stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE,
                    names = FALSE)
    share <- \(column) c(vapply(1:4, \(quarter)
      mean(stacked[[column]][in_quarter == quarter]), numeric(1)), NA)
    tibble::tibble(
      reading = reading,
      quarter = c(quarter_names, "October to December minus January to March"),
      paid_doctors = c(vapply(1:4, \(quarter)
        dplyr::n_distinct(stacked$npi[in_quarter == quarter]), integer(1)), NA),
      paid_before = share("before"), paid_after = share("after"), difference = point,
      low = limits[1, ], high = limits[2, ])
  }) |> purrr::list_rbind()
}

# Counts of doctors that add up to the main analysis's own number.
#' @importFrom dplyr mutate
#' @noRd
hide_quarters <- function(quarters) {
  few <- \(share) {
    standing_for <- round(share * quarters$paid_doctors)
    ifelse(standing_for >= 1 & standing_for <= 10, NA_real_, share)
  }
  dplyr::mutate(quarters,
    paid_before = few(.data$paid_before), paid_after = few(.data$paid_after),
    paid_doctors = unlist(lapply(split(.data$paid_doctors,
      factor(.data$reading, unique(.data$reading))), \(counts)
        c(hide_partition(counts[1:4]), NA)), use.names = FALSE))
}
