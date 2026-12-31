# What counts as the outcome in one doctor-year. sees_myrbetriq() is the plan's
# primary outcome. The others belong to Addendum 1.
#' @noRd
sees_myrbetriq <- function(doctor_years) doctor_years$myrbetriq_claims > 0

#' @noRd
claims_at_least <- function(cutoff) {
  \(doctor_years) doctor_years$myrbetriq_claims >= cutoff
}

#' @noRd
sees_other_bladder_drug <- function(doctor_years) {
  doctor_years$bladder_claims - doctor_years$myrbetriq_claims > 0
}

#' @noRd
sees_nitrofurantoin <- function(doctor_years) doctor_years$nitrofurantoin_claims > 0

# Myrbetriq's share of visible bladder drug claims. A hidden Myrbetriq count is
# read as hidden_count, 0 or 10. With no visible bladder drug the share is missing.
#' @noRd
share_of_class <- function(hidden_count) {
  \(doctor_years) {
    hidden <- doctor_years$myrbetriq_claims == 0
    myrbetriq <- ifelse(hidden, hidden_count, doctor_years$myrbetriq_claims)
    whole_class <- doctor_years$bladder_claims + ifelse(hidden, hidden_count, 0)
    ifelse(doctor_years$bladder_claims > 0, myrbetriq / whole_class, NA_real_)
  }
}
