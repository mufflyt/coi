# Counts that add up to a number shown elsewhere. A count of 1 to 10 is hidden with
# the next smallest ones, until what is hidden adds up to more than 10.
#' @noRd
hide_partition <- function(doctor_counts, already_hidden = FALSE) {
  small <- doctor_counts >= 1 & doctor_counts <= 10
  if (already_hidden && !any(small)) small <- doctor_counts == min(doctor_counts)
  shown <- as.character(doctor_counts)
  if (!any(small)) return(shown)
  by_size <- order(!small, doctor_counts)
  by_size <- by_size[doctor_counts[by_size] > 0]
  fewest <- if (already_hidden) 1 else 2
  enough <- which(seq_along(by_size) >= max(fewest, sum(small)) &
                    cumsum(doctor_counts[by_size]) > 10)
  last_hidden <- if (length(enough) > 0) enough[1] else length(by_size)
  shown[by_size[seq_len(last_hidden)]] <- "hidden"
  shown
}

# The nine steps of count_doctors(). Steps 3 and 4 add up to step 2, and steps 5 to 7
# add up to step 4. Steps 8 and 9 are parts of steps 5 and 4.
#' @importFrom dplyr mutate
#' @noRd
hide_step_counts <- function(steps) {
  counts <- steps$doctors
  near <- \(row, shown_row) if (counts[row] == 0) "0" else
    hide_near_any(counts[row], counts[shown_row])
  early <- hide_partition(counts[3:4])
  later <- hide_partition(counts[5:7], already_hidden = any(early == "hidden"))
  dplyr::mutate(steps, doctors = c(
    hide_near_any(counts[1], NA_real_), near(2, 1), early, later, near(8, 5), near(9, 4)))
}

# The locked plan's seven payment years add up to a total that is shown. The two
# later years are treated as a pair of their own.
#' @importFrom dplyr mutate
#' @noRd
hide_year_counts <- function(by_year) {
  in_plan <- by_year$payment_year <= 2021
  paid <- character(nrow(by_year))
  paid[in_plan] <- hide_partition(by_year$paid_doctors[in_plan])
  paid[!in_plan] <- hide_partition(by_year$paid_doctors[!in_plan])
  few <- by_year$comparison_doctors >= 1 & by_year$comparison_doctors <= 10
  dplyr::mutate(by_year, paid_doctors = paid, comparison_doctors = ifelse(
    few, "1 to 10", as.character(by_year$comparison_doctors)))
}
