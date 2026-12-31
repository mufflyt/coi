# The plan's estimate is a weighted sum of the doctors' changes. This gives each
# change its weight, so the widest limits for hidden counts are exact.
#' @noRd
pull_of_changes <- function(stacked, doctor_weights, design = build_design(stacked)) {
  paid <- stacked$paid
  chance_paid <- predict_paid(design, paid, doctor_weights)
  row_weights <- doctor_weights * ifelse(paid, 1, chance_paid / (1 - chance_paid))
  group <- match(stacked$comparison_id, unique(stacked$comparison_id))
  side_total <- \(side) tabulate_weights(row_weights * side, group)
  paid_total <- side_total(paid)
  unpaid_total <- side_total(!paid)
  usable <- paid_total > 0 & unpaid_total > 0
  group_share <- ifelse(usable, paid_total / sum(paid_total[usable]), 0)
  pull <- group_share[group] * row_weights *
    ifelse(paid, 1 / paid_total[group], -1 / unpaid_total[group])
  pull[!usable[group]] <- 0
  # The change expected from the comparison doctors is itself a sum of their changes.
  used <- !paid & doctor_weights > 0
  fitted_model <- stats::lm.wfit(design[used, , drop = FALSE], numeric(sum(used)),
                                 doctor_weights[used])
  kept <- fitted_model$qr$pivot[seq_len(fitted_model$rank)]
  triangle <- qr.R(fitted_model$qr)[seq_along(kept), seq_along(kept), drop = FALSE]
  slopes <- chol2inv(triangle) %*% crossprod(design[, kept, drop = FALSE], pull)
  pull[used] <- pull[used] -
    doctor_weights[used] * drop(design[used, kept, drop = FALSE] %*% slopes)
  pull
}

#' @noRd
tabulate_weights <- function(row_weights, group) {
  drop(rowsum(row_weights, group, reorder = TRUE))
}

# Which doctor-years each change is made of. A doctor's year can end one change and
# start another, so its pulls are added before a hidden count is chosen for it.
#' @importFrom dplyr distinct filter mutate select
#' @noRd
index_doctor_years <- function(stacked, comparisons, records) {
  row <- match(stacked$comparison_id, comparisons$comparison_id)
  years <- records$doctor_years
  key <- \(npi, service_year) paste(npi, service_year)
  every_key <- key(years$npi, years$service_year)
  after <- match(key(stacked$npi, comparisons$outcome_year[row]), every_key)
  before <- match(key(stacked$npi, comparisons$base_year[row]), every_key)
  used <- sort(unique(c(after, before)))
  list(after = match(after, used), before = match(before, used),
       npi = years$npi[used], service_year = years$service_year[used],
       hidden = years$myrbetriq_claims[used] == 0)
}

#' @noRd
sum_by_doctor_year <- function(pull, index) {
  drop(rowsum(c(pull, -pull), c(index$after, index$before), reorder = TRUE))
}

#' @importFrom tibble tibble
#' @noRd
pull_by_doctor_year <- function(stacked, comparisons, records, pull) {
  index <- index_doctor_years(stacked, comparisons, records)
  tibble::tibble(npi = index$npi, service_year = index$service_year,
                 hidden = index$hidden, pull = sum_by_doctor_year(pull, index))
}
