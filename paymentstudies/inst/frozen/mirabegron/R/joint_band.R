# One 95% band for every year of Figure 1 at once, for Addendum 2, as Callaway and
# Sant'Anna build theirs. Each year's spread is its bootstrap interquartile range on
# the normal scale. The band's half-width is that spread times the 95th percentile,
# over the samples, of the year that strayed furthest. The year before the payment
# is zero by definition and isn't part of it.
#' @importFrom tibble tibble
#' @noRd
joint_band <- function(point, draws) {
  if (anyNA(point)) return(tibble::tibble(low = NA_real_ * point, high = NA_real_ * point))
  spread <- apply(draws, 2, stats::IQR, na.rm = TRUE) / (2 * stats::qnorm(0.75))
  strayed <- sweep(abs(sweep(draws, 2, point)), 2, spread, "/")
  furthest <- apply(strayed[, spread > 0, drop = FALSE], 1, \(years)
    if (length(years) == 0) 0 else max(years))
  half_width <- spread * stats::quantile(furthest, 0.95, na.rm = TRUE, names = FALSE)
  tibble::tibble(low = unname(point - half_width), high = unname(point + half_width))
}
