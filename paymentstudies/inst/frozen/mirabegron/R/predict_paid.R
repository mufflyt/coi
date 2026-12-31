# Chance of being newly paid, held under 0.995 so no one doctor dominates.
#' @noRd
predict_paid <- function(design, paid, doctor_weights) {
  used <- doctor_weights > 0
  fitted_model <- suppressWarnings(stats::glm.fit(
    design[used, , drop = FALSE], as.numeric(paid[used]), doctor_weights[used],
    family = stats::quasibinomial()))
  slopes <- fitted_model$coefficients
  slopes[is.na(slopes)] <- 0
  pmin(stats::plogis(drop(design %*% slopes)), 0.995)
}
