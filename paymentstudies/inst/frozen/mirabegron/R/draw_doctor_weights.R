# Resamples doctors, not rows, so all of a doctor's years move together.
#' @noRd
draw_doctor_weights <- function(npi) {
  doctors <- unique(npi)
  times_drawn <- tabulate(sample.int(length(doctors), replace = TRUE), length(doctors))
  times_drawn[match(npi, doctors)]
}
