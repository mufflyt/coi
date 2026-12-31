# Every number here is fixed by plan version 1.0, locked December 25, 2026.
# Change one only with a dated entry in the plan's version log.
#' @noRd
study_settings <- function() {
  list(
    payment_years = 2015:2021,
    last_outcome_year = 2022,
    data_years = 2013:2022,
    eligibility_years = 2013:2014,
    clean_months = as.Date(c("2013-08-01", "2014-12-01")),
    bootstrap_samples = 1000,
    random_seed = 20261225,
    smallest_paid_group = 200,
    trial_doctors = 100,
    smallest_link_share = 0.90,
    smallest_paid_share = 0.40,
    smallest_vesicare_agreement = 0.85,
    # The names in the original _del_0_Prescriber_Prep.R
    obgyn_specialties = c("Obstetrics/Gynecology", "Gynecological/Oncology",
                          "Obstetrics & Gynecology", "Gynecological Oncology")
  )
}
