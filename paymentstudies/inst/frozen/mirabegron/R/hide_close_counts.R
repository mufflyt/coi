# A count that differs from another shown count by 1 to 10 doctors would reveal a
# small group, so it is replaced by words.
#' @noRd
hide_close_counts <- function(doctor_counts, shown_count) {
  apart <- abs(doctor_counts - shown_count)
  ifelse(apart >= 1 & apart <= 10, "within 10 of the larger group",
         as.character(doctor_counts))
}
