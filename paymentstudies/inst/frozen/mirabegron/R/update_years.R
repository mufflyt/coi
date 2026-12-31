# Addendum 5 moves only the last year. Everything else is the plan's.
#' @noRd
update_settings <- function(settings) {
  settings$payment_years <- 2015:2023
  settings$last_outcome_year <- 2024
  settings$data_years <- 2013:2024
  settings
}

#' @noRd
new_payment_years <- function() 2022:2023

#' @noRd
long_update_years <- function() 2017:2023

# The second version keeps the payment years that have all seven points.
#' @noRd
update_versions <- function() {
  list("4a First payments from 2015 to 2023" = 2015:2023,
       "4b First payments from 2016 to 2021" = 2016:2021)
}
