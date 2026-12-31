# The stacks of Addendum 2, parts 1 and 2. Nothing is estimated here.
#' @importFrom purrr map
#' @noRd
stack_contact <- function(records, settings) {
  adjusted <- purrr::map(list_drift_comparisons(settings), \(comparisons)
    add_contact(stack_comparisons(records, comparisons, settings), records))
  list("1a Adjusted" = adjusted,
       "1b Only doctors in contact" = purrr::map(adjusted, keep_in_contact))
}

# The main comparison with the yearly steps before it that the drug's years allow.
#' @importFrom purrr discard
#' @noRd
list_drift_comparisons <- function(settings) {
  three_back <- settings$payment_years[can_measure(settings$payment_years - 3, settings)]
  list(main = yearly_comparisons(settings$payment_years),
       last_drift = yearly_comparisons(settings$trend_years, -2, -1),
       first_drift = yearly_comparisons(three_back, -3, -2)) |>
    purrr::discard(\(comparisons) nrow(comparisons) == 0)
}

#' @noRd
list_timing <- function(records, settings) {
  stack_with <- \(comparisons) \() stack_early_and_late(records, comparisons, settings)
  list("2a Payment year" = stack_with(event_comparisons(settings, 0)),
       "2b Year after" = stack_with(yearly_comparisons(settings$payment_years)),
       "2c Earlier trend" = if (length(settings$trend_years) == 0) no_trend_reason() else
         stack_with(yearly_comparisons(settings$trend_years, -2, -1)))
}

# Standardized differences in contact with industry: before any adjustment, after
# the plan's adjustment, and after the one that adds contact. All three first give
# comparison doctors the paid doctors' mix of payment years.
#' @importFrom dplyr any_of n_distinct select
#' @importFrom purrr imap list_rbind
#' @importFrom tibble tibble
#' @noRd
balance_contact <- function(with_contact, related_label = NULL) {
  paid <- with_contact$paid
  year_total <- \(values) stats::ave(values, with_contact$comparison_id, FUN = sum)
  within_year <- \(row_weights) ifelse(paid, 1, row_weights *
    year_total(as.numeric(paid)) / year_total(ifelse(paid, 0, row_weights)))
  weights_from <- \(stacked) {
    chance <- predict_paid(build_design(stacked), paid, rep(1, length(paid)))
    within_year(chance / (1 - chance))
  }
  weights_before <- within_year(rep(1, length(paid)))
  weights_plan <- weights_from(dplyr::select(with_contact,
                                             -dplyr::any_of(contact_columns())))
  weights_added <- weights_from(with_contact)
  labels <- c(any_contact = "Any payment about another product, year before",
              log_contact = "Number of those payments, log scale",
              if (!is.null(related_label)) c(any_related = paste0(
                "Any payment about ", related_label, ", year before")))
  purrr::imap(labels, \(label, column) {
    values <- with_contact[[column]]
    gap_with <- \(row_weights) standardized_gap(values, paid, row_weights, weights_before)
    tibble::tibble(
      characteristic = unname(label), paid = mean(values[paid]),
      comparison = stats::weighted.mean(values[!paid], weights_before[!paid]),
      comparison_added = stats::weighted.mean(values[!paid], weights_added[!paid]),
      difference_before = gap_with(weights_before),
      difference_plan = gap_with(weights_plan), difference_added = gap_with(weights_added),
      paid_count = dplyr::n_distinct(with_contact$npi[paid & values > 0]),
      comparison_count = dplyr::n_distinct(with_contact$npi[!paid & values > 0]))
  }) |> purrr::list_rbind()
}

# Figure 1 with the earlier trend taken out, for Addendum 2. The line is least
# squares through the points before the payment and through zero in the year before
# it. It is fitted again in every bootstrap sample, so its own uncertainty is in
# the interval.
#' @importFrom tibble tibble
#' @noRd
remove_earlier_trend <- function(together) {
  steps <- as.numeric(names(together$point)) + 1
  early <- steps < 0
  drift_of <- \(gaps) drop(gaps[, early, drop = FALSE] %*% steps[early]) /
    sum(steps[early]^2)
  limits_of <- \(draws) apply(draws, 2, stats::quantile, probs = c(0.025, 0.975),
                              na.rm = TRUE, names = FALSE)
  point <- matrix(together$point, 1)
  point_removed <- point - outer(drift_of(point), steps)
  removed <- together$draws - outer(drift_of(together$draws), steps)
  limits <- limits_of(together$draws)
  limits_removed <- limits_of(removed)
  joint <- joint_band(drop(point), together$draws)
  joint_removed <- joint_band(drop(point_removed), removed)
  rows <- tibble::tibble(
    event_year = steps - 1, difference = drop(point), low = limits[1, ],
    high = limits[2, ], joint_low = joint$low, joint_high = joint$high,
    difference_removed = drop(point_removed), low_removed = limits_removed[1, ],
    high_removed = limits_removed[2, ], joint_low_removed = joint_removed$low,
    joint_high_removed = joint_removed$high)
  reference <- rows[1, ]
  reference[1, ] <- as.list(c(-1, rep(0, ncol(rows) - 1)))
  rows <- rbind(rows, reference)
  list(rows = rows[order(rows$event_year), ], yearly_drift = drift_of(point))
}

# Both versions of the figure: every payment year, and the payment years that reach
# all seven years around the payment, so the same doctors make up every point. A year
# with too few doctors or outside the drug's years is left off. No trend is taken out
# when there is no point before the payment.
#' @importFrom dplyr mutate
#' @importFrom purrr imap keep list_rbind map
#' @noRd
estimate_trend_removed <- function(records, settings, smallest_subgroup) {
  every_year <- settings$payment_years
  reach_all <- every_year[can_measure(every_year - 3, settings) &
                            can_measure(every_year + 3, settings)]
  versions <- c(list("3a All payment years" = every_year),
    if (length(reach_all) > 0) stats::setNames(list(reach_all), paste(
      "3b First payments from", paste(unique(range(reach_all)), collapse = " to "))))
  event_years <- c(-3, -2, 0, 1, 2, 3)
  purrr::imap(versions, \(payment_years, version) {
    stacks <- purrr::map(stats::setNames(event_years, event_years), \(event_year) {
      comparisons <- event_comparisons(settings, event_year, payment_years)
      if (nrow(comparisons) > 0) stack_comparisons(records, comparisons, settings)
    }) |>
      purrr::keep(\(stacked) !is.null(stacked) &&
                    has_enough_doctors(stacked, smallest_subgroup))
    if (!any(c("-3", "-2") %in% names(stacks)) || !"1" %in% names(stacks)) return(NULL)
    removed <- remove_earlier_trend(estimate_together(stacks, settings))
    dplyr::mutate(removed$rows, version = version, .before = 1) |>
      dplyr::mutate(yearly_drift = removed$yearly_drift)
  }) |> purrr::list_rbind()
}

#' @importFrom dplyr n_distinct
#' @noRd
has_enough_doctors <- function(stacked, smallest_subgroup) {
  min(dplyr::n_distinct(stacked$npi[stacked$paid]),
      dplyr::n_distinct(stacked$npi[!stacked$paid])) >= smallest_subgroup
}

# A share that stands for 1 to 10 doctors is hidden, with its differences. The
# number of payments is a mean, not a share, so it stands for no count.
#' @importFrom dplyr select
#' @noRd
hide_contact_balance <- function(balance) {
  too_few <- \(count) count >= 1 & count <= 10
  hidden <- too_few(balance$paid_count) | too_few(balance$comparison_count)
  balance[hidden, setdiff(names(balance), c("characteristic", "paid_count",
                                            "comparison_count"))] <- NA_real_
  dplyr::select(balance, -"paid_count", -"comparison_count")
}

# Part 1 of Addendum 4: the points, the slope before the payment, the points with
# that slope taken out, and the drift bounds, all from the same bootstrap samples.
#' @importFrom dplyr n_distinct
#' @importFrom purrr map map_lgl
#' @importFrom tibble tibble
#' @noRd
estimate_long_trend <- function(records, settings, smallest_subgroup) {
  if (length(long_payment_years(settings)) == 0) return(NULL)
  event_years <- long_trend_years()
  stacks <- purrr::map(stats::setNames(event_years, event_years), \(event_year)
    stack_comparisons(records, fixed_group_comparisons(long_payment_years(settings),
                                                       event_year), settings))
  doctors_in <- \(paid) dplyr::n_distinct(stacks[[1]]$npi[stacks[[1]]$paid == paid])
  enough <- all(purrr::map_lgl(stacks, has_enough_doctors, smallest_subgroup))
  together <- if (enough) estimate_together(stacks, settings) else
    list(point = stats::setNames(rep(NA_real_, 5), event_years),
         draws = matrix(NA_real_, 2, 5, dimnames = list(NULL, event_years)))
  early <- event_years < -1
  early_band <- joint_band(together$point[early], together$draws[, early])
  slope_draws <- earlier_slope(together$draws)
  slope_limits <- stats::quantile(slope_draws, c(0.025, 0.975), na.rm = TRUE,
                                  names = FALSE)
  list(paid_doctors = doctors_in(TRUE), comparison_doctors = doctors_in(FALSE),
       points = remove_earlier_trend(together)$rows,
       early_band = tibble::tibble(event_year = event_years[early],
                                   low = early_band$low, high = early_band$high),
       slope = tibble::tibble(yearly_change = earlier_slope(t(together$point)),
                              low = slope_limits[1], high = slope_limits[2]),
       bounds = bound_drift(split_into_steps(together), c(0.5, 1, 1.5, 2)))
}

# Yearly slope of a line through the points before the payment and zero in the year
# before it, as in remove_earlier_trend().
#' @noRd
earlier_slope <- function(gaps) {
  steps <- long_trend_years() + 1
  early <- steps < 0
  drop(gaps[, early, drop = FALSE] %*% steps[early]) / sum(steps[early]^2)
}

# The change over each earlier year, named as bound_drift() wants them. Exact,
# because every point has the same doctors and the same weights.
#' @noRd
split_into_steps <- function(together) {
  split <- \(gaps) cbind(main = gaps[, "1"], last_drift = -gaps[, "-2"],
                         middle_drift = gaps[, "-2"] - gaps[, "-3"],
                         first_drift = gaps[, "-3"] - gaps[, "-4"])
  point <- matrix(together$point, 1, dimnames = list(NULL, names(together$point)))
  list(point = split(point)[1, ], draws = split(together$draws))
}

# The rule fixed in Addendum 4. No answer here lifts the main result's label.
#' @noRd
read_long_trend <- function(long_trend) {
  if (is.null(long_trend)) return("The files don't reach four years back for this drug.")
  slope <- long_trend$slope
  if (is.na(slope$yearly_change)) return("Too few doctors for an estimate.")
  band <- long_trend$early_band
  if (slope$low > 0 || slope$high < 0 || any(band$low > 0 | band$high < 0)) {
    return("The earlier trend is there too.")
  }
  year_after <- long_trend$points[long_trend$points$event_year == 1, ]
  if (year_after$low_removed > 0) {
    return("A straight earlier trend doesn't explain the difference in these doctors.")
  }
  "No clear earlier trend, but it can't be ruled out."
}

# The main analysis again in everyone whose files reach four years back, and in those
# active in every year of the long trend, so that a change from picking doctors shows.
#' @importFrom purrr imap list_rbind
#' @noRd
estimate_later_paid <- function(records, settings, smallest_subgroup) {
  years <- long_payment_years(settings)
  first_paid <- paste("First paid", paste(unique(range(years)), collapse = " to "))
  every_later <- yearly_comparisons(years)
  versions <- stats::setNames(
    list(every_later, shift_to_earlier(every_later), fixed_group_comparisons(years, 1)),
    c(paste0(first_paid, ", main analysis"), paste0(first_paid, ", earlier trend"),
      "Active in every year, main analysis"))
  purrr::imap(versions, \(comparisons, analysis) estimate_if_enough(
    stack_comparisons(records, comparisons, settings), analysis, settings, FALSE,
    smallest_subgroup)) |>
    purrr::list_rbind() |>
    hide_small_shares()
}

# Group sizes are shown beside each other, so close ones are put in words. The
# earlier trend's own group is not counted out for the same reason.
#' @importFrom dplyr bind_rows mutate select
#' @noRd
summarise_long_trend <- function(long_trend, later_paid) {
  slope <- tibble::tibble(analysis = "Active in every year, yearly earlier trend",
    paid_doctors = long_trend$paid_doctors,
    comparison_doctors = long_trend$comparison_doctors,
    difference = long_trend$slope$yearly_change, low = long_trend$slope$low,
    high = long_trend$slope$high)
  early_band <- tibble::tibble(
    analysis = paste("Active in every year, joint band of the earlier points, year",
                     long_trend$early_band$event_year),
    difference = long_trend$points$difference[
      match(long_trend$early_band$event_year, long_trend$points$event_year)],
    low = long_trend$early_band$low, high = long_trend$early_band$high)
  main_row <- later_paid[1, ]
  dplyr::bind_rows(later_paid, slope) |>
    dplyr::mutate(
      paid_doctors = show_group_size(.data$paid_doctors, main_row$paid_doctors),
      comparison_doctors = show_group_size(.data$comparison_doctors,
                                           main_row$comparison_doctors)) |>
    dplyr::bind_rows(early_band) |>
    dplyr::select(-"crude_difference", -"p_value", -"note")
}

#' @noRd
show_group_size <- function(doctor_counts, shown_count) {
  ifelse(doctor_counts >= 1 & doctor_counts <= 10, "1 to 10",
         hide_close_counts(doctor_counts, shown_count))
}
