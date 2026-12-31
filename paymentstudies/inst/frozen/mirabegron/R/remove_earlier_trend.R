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

#' @noRd
figure_versions <- function(settings) {
  list("3a All payment years" = settings$payment_years,
       "3b First payments from 2016 to 2019" = 2016:2019)
}

# Both versions of the figure. No estimate is given if any year has too few doctors.
#' @importFrom dplyr mutate
#' @importFrom purrr imap list_rbind map map_lgl
#' @noRd
estimate_trend_removed <- function(records, settings, smallest_subgroup,
                                   versions = figure_versions(settings),
                                   last_year = 2022) {
  event_years <- c(-3, -2, 0, 1, 2, 3)
  purrr::imap(versions, \(payment_years, version) {
    stacks <- purrr::map(stats::setNames(event_years, event_years), \(event_year)
      stack_comparisons(records, event_comparisons(payment_years, event_year,
                                                   last_year = last_year), settings))
    enough <- purrr::map_lgl(stacks, has_enough_doctors, smallest_subgroup)
    together <- if (all(enough)) estimate_together(stacks, settings) else
      list(point = stats::setNames(rep(NA_real_, 6), event_years),
           draws = matrix(NA_real_, 2, 6, dimnames = list(NULL, event_years)))
    removed <- remove_earlier_trend(together)
    dplyr::mutate(removed$rows, version = version, .before = 1) |>
      dplyr::mutate(yearly_drift = removed$yearly_drift)
  }) |> purrr::list_rbind()
}
