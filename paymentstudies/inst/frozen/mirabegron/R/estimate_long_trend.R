# Part 1 of Addendum 4: the points, the slope before the payment, the points with
# that slope taken out, and the drift bounds, all from the same bootstrap samples.
#' @importFrom dplyr n_distinct
#' @importFrom purrr map map_lgl
#' @importFrom tibble tibble
#' @noRd
estimate_long_trend <- function(records, settings, smallest_subgroup,
                                payment_years = long_payment_years()) {
  event_years <- long_trend_years()
  stacks <- purrr::map(stats::setNames(event_years, event_years), \(event_year)
    stack_comparisons(records, fixed_group_comparisons(payment_years, event_year),
                      settings))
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
