# How far could the groups have kept drifting apart? In the style of Rambachan and
# Roth: each year after the payment may drift by up to drift_size times the largest
# yearly drift seen before it. The result covers two yearly steps, from the year
# before to the year after. The interval joins the intervals for every earlier
# drift in both directions, which is wider, never narrower, than needed. This isn't
# their HonestDiD package.
#' @importFrom purrr list_rbind map
#' @importFrom tibble tibble
#' @noRd
bound_drift <- function(together, drift_sizes, yearly_steps = 2) {
  if (anyNA(together$point)) {
    return(tibble::tibble(assumption = "No estimate: one side is empty",
                          drift_size = NA_real_, smallest = NA_real_,
                          largest = NA_real_, low = NA_real_, high = NA_real_))
  }
  limits_of <- \(values) stats::quantile(values, c(0.025, 0.975), na.rm = TRUE,
                                         names = FALSE)
  drift_names <- setdiff(names(together$point), "main")
  largest <- max(abs(together$point[drift_names]))
  joined_limits <- \(drift_size) {
    each <- purrr::map(drift_names, \(drift_name) {
      shift <- yearly_steps * drift_size * together$draws[, drift_name]
      c(limits_of(together$draws[, "main"] - shift),
        limits_of(together$draws[, "main"] + shift))
    }) |> unlist()
    c(min(each), max(each))
  }
  one_row <- \(assumption, drift_size, limits, reach) tibble::tibble(
    assumption = assumption, drift_size = drift_size,
    smallest = together$point[["main"]] - reach, largest = together$point[["main"]] + reach,
    low = limits[1], high = limits[2])
  bounds <- purrr::map(unique(c(0, drift_sizes)), \(drift_size) one_row(
    "Yearly drift up to this many times the largest earlier one", drift_size,
    joined_limits(drift_size), yearly_steps * drift_size * largest)) |>
    purrr::list_rbind()
  grid <- seq(0, 10, by = 0.01)
  crosses <- \(drift_size) {
    limits <- joined_limits(drift_size)
    limits[1] <= 0 && limits[2] >= 0
  }
  # The interval only widens, so the first crossing can be found by halving.
  first_crossing <- if (!crosses(max(grid))) NA_real_ else {
    lower <- 0
    upper <- length(grid) - 1
    while (lower < upper) {
      middle <- (lower + upper) %/% 2
      if (crosses(grid[middle + 1])) upper <- middle else lower <- middle + 1
    }
    grid[lower + 1]
  }
  continued <- together$draws[, "main"] - yearly_steps * together$draws[, "last_drift"]
  continued_point <- together$point[["main"]] -
    yearly_steps * together$point[["last_drift"]]
  rbind(
    bounds,
    tibble::tibble(assumption = "Smallest drift that reaches zero",
                   drift_size = first_crossing, smallest = NA_real_, largest = NA_real_,
                   low = NA_real_, high = NA_real_),
    tibble::tibble(assumption = "Last yearly drift continues", drift_size = NA_real_,
                   smallest = continued_point, largest = continued_point,
                   low = limits_of(continued)[1], high = limits_of(continued)[2]))
}
