# Doubly robust difference-in-differences. Right if either the model of who was
# paid or the model of how prescribing changed is right.
#' @noRd
adjusted_difference <- function(stacked, doctor_weights, design = build_design(stacked)) {
  paid <- stacked$paid
  if (sum(doctor_weights[paid]) == 0 || sum(doctor_weights[!paid]) == 0) return(NA_real_)
  unexplained <- stacked$change -
    predict_change(design, stacked$change, paid, doctor_weights)
  chance_paid <- predict_paid(design, paid, doctor_weights)
  row_weights <- doctor_weights * ifelse(paid, 1, chance_paid / (1 - chance_paid))
  group_sum <- \(values, keep) {
    totals <- tapply(values[keep], factor(stacked$comparison_id[keep],
                                          unique(stacked$comparison_id)), sum)
    ifelse(is.na(totals), 0, totals)
  }
  paid_total <- group_sum(row_weights, paid)
  unpaid_total <- group_sum(row_weights, !paid)
  gap <- group_sum(row_weights * unexplained, paid) / paid_total -
    group_sum(row_weights * unexplained, !paid) / unpaid_total
  usable <- paid_total > 0 & unpaid_total > 0
  sum(gap[usable] * paid_total[usable]) / sum(paid_total[usable])
}
