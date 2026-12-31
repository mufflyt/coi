# What followed, in Addendum 3: claims with hidden counts read as 0 and as 10, and
# the shares at or above three cutoffs, which hidden counts can't touch.
#' @noRd
claims_outcomes <- function(claims) {
  cbind("Claims, hidden counts as 0" = claims,
        "Claims, hidden counts as 10" = ifelse(claims == 0, 10, claims),
        "At least 11 claims" = as.numeric(claims > 0),
        "At least 25 claims" = as.numeric(claims >= 25),
        "At least 50 claims" = as.numeric(claims >= 50))
}

# Every slope of Addendum 3 for one group of doctors and one dose.
#' @importFrom dplyr bind_rows mutate select
#' @noRd
estimate_dose_group <- function(doctors, dose_column, settings, lead_group) {
  claims <- doctors$myrbetriq_after
  label <- \(rows, part) dplyr::mutate(rows, part = part, .before = 1)
  main <- estimate_slopes(doctors, dose_column, claims_outcomes(claims), settings,
                          hidden = claims == 0, visible = claims)
  dose <- doctors[[dose_column]]
  bending <- doctors
  bending$squared_dose <- (dose - mean(dose))^2
  bend <- estimate_slopes(
    bending, "squared_dose", claims_outcomes(claims)[, c(1, 3)], settings,
    extra = cbind(dose = dose))
  other_drug <- \(drug, title) estimate_slopes(
    doctors, dose_column,
    matrix(doctors[[paste0(drug, "_after")]], dimnames = list(NULL, title)), settings,
    extra = cbind(log_before = log1p(doctors[[paste0(drug, "_one_before")]])))
  small <- doctors[doctors$dollars <= 100, ]
  without_history <- dplyr::select(doctors, -dplyr::all_of(history_columns()))
  dplyr::bind_rows(
    label(main, "For each doubling"),
    label(bend, "Bending, squared term"),
    if (!lead_group) label(estimate_slopes(
      without_history, dose_column,
      claims_outcomes(doctors$myrbetriq_one_before) -
        claims_outcomes(doctors$myrbetriq_two_before), settings),
      "Check: earlier trend"),
    label(other_drug("nitrofurantoin", "Nitrofurantoin claims"), "Check: other drugs"),
    label(other_drug("other_bladder", "Other bladder drug claims"),
          "Check: other drugs"),
    label(estimate_slopes(small, dose_column, claims_outcomes(small$myrbetriq_after),
                          settings), "Check: $100 or less"))
}
