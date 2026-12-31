# The dose question of Addendum 3 as one weighted regression among paid doctors.
# The slope of an outcome on the dose, given the other factors, is the outcome's
# product with the part of the dose those factors don't explain. That also gives
# the widest limits exactly: a hidden count is set to 0 or 10, whichever moves the
# slope further.
#' @noRd
unexplained_dose <- function(dose, design, doctor_weights) {
  drawn <- doctor_weights > 0
  left_over <- numeric(length(dose))
  left_over[drawn] <- stats::lm.wfit(design[drawn, , drop = FALSE], dose[drawn],
                                     doctor_weights[drawn])$residuals
  left_over
}

# outcomes holds one column for each outcome. hidden marks the doctors whose claims
# are hidden, and visible holds the claims with 0 for them.
#' @noRd
slope_of <- function(left_over, doctor_weights, outcomes, hidden = NULL,
                     visible = NULL, largest_hidden = 10) {
  pull <- doctor_weights * left_over
  spread <- sum(pull * left_over)
  slopes <- drop(pull %*% outcomes) / spread
  if (is.null(hidden)) return(slopes)
  from_visible <- sum(pull * visible)
  c(slopes,
    lowest = (from_visible + largest_hidden * sum(pmin(pull[hidden], 0))) / spread,
    highest = (from_visible + largest_hidden * sum(pmax(pull[hidden], 0))) / spread)
}

# Factors held constant: the plan's five, the month of the first payment and, when
# the doctors carry them, their earlier Myrbetriq claims.
#' @noRd
build_dose_design <- function(doctors, extra = NULL) {
  design <- cbind(build_design(doctors), first_month = doctors$first_payment_month)
  if (!is.null(extra)) design <- cbind(design, extra)
  design
}

# Slopes with percentile intervals. The widest limits get the lower end of the
# lowest slope and the upper end of the highest.
#' @importFrom tibble tibble
#' @noRd
estimate_slopes <- function(doctors, dose_column, outcomes, settings, hidden = NULL,
                            visible = NULL, extra = NULL) {
  set.seed(settings$random_seed)
  design <- build_dose_design(doctors, extra)
  dose <- doctors[[dose_column]]
  slopes_with <- \(doctor_weights) slope_of(
    unexplained_dose(dose, design, doctor_weights), doctor_weights, outcomes, hidden,
    visible)
  point <- slopes_with(rep(1, nrow(doctors)))
  draws <- vapply(seq_len(settings$bootstrap_samples), \(sample_number)
    slopes_with(draw_doctor_weights(doctors$npi)), numeric(length(point)))
  draws <- matrix(draws, nrow = length(point), dimnames = list(names(point), NULL))
  limits <- apply(draws, 1, stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE,
                  names = FALSE)
  rows <- tibble::tibble(outcome = names(point), doctors = nrow(doctors),
                         estimate = unname(point), low = limits[1, ],
                         high = limits[2, ])
  if (is.null(hidden)) return(rows)
  widest <- rows[rows$outcome == "lowest", ]
  widest$outcome <- "Claims, widest limits for hidden counts"
  widest$estimate <- NA_real_
  widest$lowest_estimate <- unname(point["lowest"])
  widest$highest_estimate <- unname(point["highest"])
  widest$high <- rows$high[rows$outcome == "highest"]
  dplyr::bind_rows(rows[!rows$outcome %in% c("lowest", "highest"), ], widest)
}
