#' @keywords internal
#' @importFrom duckdb duckdb
#' @importFrom tidyr expand_grid
"_PACKAGE"

# Column names used inside dplyr and ggplot2 calls.
utils::globalVariables(c(
  "analysis", "aside", "chance_paid", "chance_unpaid", "color", "comparison",
  "comparison_doctors", "comparison_share", "difference", "doctors", "dollars",
  "event_year", "face", "fewest", "first", "first_payments", "group", "height", "high", "in_words",
  "joint_high", "joint_low", "kind", "label", "later", "later_payments", "low", "middle",
  "most", "outcome", "paid", "paid_doctors", "paid_share", "panel", "part",
  "payment_lower", "payment_median", "payment_type", "payment_upper", "payment_year",
  "payments", "per_doctor_lower", "per_doctor_median", "per_doctor_upper", "percentage",
  "period", "reach", "row", "row_name", "shade", "share", "step", "version", "when",
  "word_height", "words", "x", "y"))
