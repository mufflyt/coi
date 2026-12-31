# Expected change in prescribing, learned from the comparison doctors only.
#' @noRd
predict_change <- function(design, change, paid, doctor_weights) {
  used <- !paid & doctor_weights > 0
  fitted_model <- stats::lm.wfit(design[used, , drop = FALSE], change[used],
                                 doctor_weights[used])
  slopes <- fitted_model$coefficients
  slopes[is.na(slopes)] <- 0
  drop(design %*% slopes)
}
