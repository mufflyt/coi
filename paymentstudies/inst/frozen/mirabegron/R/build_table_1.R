# Table 1: 2013 and 2014 characteristics, with standardized differences before and
# after the adjustment weights. "Before" already gives comparison doctors the paid
# doctors' mix of payment years.
#' @importFrom dplyr bind_rows filter left_join mutate summarise
#' @importFrom purrr imap list_rbind map
#' @importFrom tibble tibble
#' @noRd
build_table_1 <- function(main_stack, records, settings) {
  early <- records$doctor_years |>
    dplyr::filter(.data$service_year %in% settings$eligibility_years) |>
    dplyr::summarise(early_myrbetriq = any(.data$myrbetriq_claims > 0), .by = "npi")
  paid_early <- records$payment_months$npi[
    records$payment_months$n_other > 0 &
      records$payment_months$payment_month >= settings$clean_months[1] &
      records$payment_months$payment_month <= settings$clean_months[2]]
  doctors <- main_stack |>
    dplyr::left_join(early, by = "npi", relationship = "many-to-one") |>
    dplyr::mutate(early_myrbetriq = .data$early_myrbetriq %in% TRUE,
                  early_other = .data$npi %in% paid_early)
  chance <- predict_paid(build_design(main_stack), main_stack$paid,
                         rep(1, nrow(main_stack)))
  within_year <- \(row_weights) {
    paid_in_year <- stats::ave(as.numeric(doctors$paid), doctors$comparison_id,
                               FUN = sum)
    comparison_total <- stats::ave(ifelse(doctors$paid, 0, row_weights),
                                   doctors$comparison_id, FUN = sum)
    ifelse(doctors$paid, 1, row_weights * paid_in_year / comparison_total)
  }
  weights_before <- within_year(rep(1, nrow(doctors)))
  weights_after <- within_year(chance / (1 - chance))
  shares <- c(
    purrr::imap(list(Subspecialty = "subspecialty", Gender = "gender", Region = "region"),
      \(trait, title) {
        trait_levels <- sort(unique(doctors[[trait]]))
        stats::setNames(purrr::map(trait_levels, \(level) doctors[[trait]] == level),
                        paste0(title, ": ", trait_levels))
      }) |> unname() |> unlist(recursive = FALSE),
    list("Visible Myrbetriq in 2013 or 2014" = doctors$early_myrbetriq,
         "Payment about a product other than a bladder drug, August 2013 to 2014" =
           doctors$early_other))
  counts <- list("Bladder drug claims, median" = doctors$log_bladder_claims,
                 "All visible claims, median" = doctors$log_total_claims)
  is_paid <- doctors$paid
  gap_between <- \(values, row_weights)
    standardized_gap(values, is_paid, row_weights, weights_before)
  describe <- \(values, title, center, counted) tibble::tibble(
    characteristic = title,
    paid = center(values[is_paid], rep(1, sum(is_paid))),
    comparison = center(values[!is_paid], weights_before[!is_paid]),
    comparison_adjusted = center(values[!is_paid], weights_after[!is_paid]),
    difference_before = gap_between(values, weights_before),
    difference_after = gap_between(values, weights_after),
    paid_count = if (counted) dplyr::n_distinct(doctors$npi[is_paid & values > 0]) else NA,
    comparison_count = if (counted)
      dplyr::n_distinct(doctors$npi[!is_paid & values > 0]) else NA)
  dplyr::bind_rows(
    purrr::imap(shares, \(values, title)
      describe(as.numeric(values), title, stats::weighted.mean, TRUE)) |>
      purrr::list_rbind(),
    purrr::imap(counts, \(values, title) describe(values, title, \(x, w)
      expm1(weighted_median(x, w)), FALSE)) |> purrr::list_rbind())
}

# Difference in means over the spread before adjustment. A trait that is the same
# for everyone has a spread of zero, or of rounding noise on some computers, and
# then there is no difference to report.
#' @noRd
standardized_gap <- function(values, is_paid, row_weights, weights_before) {
  group_mean <- \(keep, weights) stats::weighted.mean(values[keep], weights[keep])
  group_variance <- \(keep) stats::weighted.mean(
    (values[keep] - group_mean(keep, weights_before))^2, weights_before[keep])
  spread <- sqrt((group_variance(is_paid) + group_variance(!is_paid)) / 2)
  if (spread < 1e-8 * max(1, abs(values))) return(0)
  (group_mean(is_paid, row_weights) - group_mean(!is_paid, row_weights)) / spread
}

#' @noRd
weighted_median <- function(values, row_weights) {
  by_size <- order(values)
  share_below <- cumsum(row_weights[by_size]) / sum(row_weights)
  values[by_size][which(share_below >= 0.5)[1]]
}
