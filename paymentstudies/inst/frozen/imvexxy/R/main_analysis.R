# The main analysis, the earlier-trend check and the plan's six sensitivity
# analyses, in the plan's order. An analysis that the drug's years don't allow is a
# sentence that says so, and it stays in the tables as a row without numbers.
#' @noRd
list_analyses <- function(records, settings) {
  stack_with <- \(comparisons, ...) stack_comparisons(records, comparisons, settings, ...)
  main_years <- yearly_comparisons(settings$payment_years)
  linked_years <- intersect(settings$payment_years, 2017:max(settings$payment_years, 2017))
  early_years <- settings$payment_years[settings$payment_years <= 2018]
  other_group <- if (settings$need_class_drug) "3 All active OBGYNs" else
    "3 Class prescribers only"
  analyses <- list(
    "Main analysis" = \() stack_with(main_years),
    "Earlier trend" = if (length(settings$trend_years) == 0) no_trend_reason() else
      \() stack_with(yearly_comparisons(settings$trend_years, -2, -1)),
    "1 Close to twelve months" = \()
      stack_with(twelve_month_comparisons(settings$payment_years)),
    "2 NPI in the file only" = if (length(linked_years) == 0)
      "No first payment counted from 2017 on" else \()
        stack_with(yearly_comparisons(linked_years),
                   clean_months = as.Date(c("2016-01-01", "2016-12-01"))),
    other = if (!settings$need_class_drug && !settings$has_class)
      "The drug has no class list" else
        \() stack_with(main_years, need_class_drug = !settings$need_class_drug),
    "4 Before the pandemic" = if (length(early_years) == 0)
      "No first payment counted before 2019" else
        \() stack_with(yearly_comparisons(early_years)),
    "5 Doctors who stopped" = \() stack_with(main_years, keep_stopped = TRUE),
    "6 False test" = \() stack_with(main_years, exposure = "n_other"))
  names(analyses)[names(analyses) == "other"] <- other_group
  analyses
}

#' @noRd
no_trend_reason <- function() {
  "The files can't show the drug two years before any first payment"
}

# How many of the doctors compared have a visible count for the drug before or after.
#' @importFrom dplyr n_distinct
#' @noRd
count_prescribers <- function(main_stack) {
  dplyr::n_distinct(main_stack$npi[main_stack$before | main_stack$after])
}

#' @importFrom dplyr filter n_distinct
#' @importFrom tibble tribble
#' @noRd
count_study_flow <- function(records, main_stack, settings) {
  span <- \(years, joined) paste(unique(range(years)), collapse = joined)
  labels <- settings$labels
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months)
  in_group <- if (settings$need_class_drug)
    dplyr::filter(doctors, .data$early_class_claims > 0) else doctors
  not_paid_early <- dplyr::filter(in_group, !.data$paid_in_clean_period)
  tibble::tribble(
    ~step, ~doctors,
    paste("OBGYNs with any visible Part D row,", span(settings$data_years, " to ")),
    nrow(doctors),
    if (settings$need_class_drug) paste("Visible", labels$class, "row in",
                                        span(settings$eligibility_years, " or ")) else
      "Kept with or without a class drug", nrow(in_group),
    paste("No", labels$drug, "payment in the clean period"), nrow(not_paid_early),
    paste("First", labels$drug, "payment in", span(settings$payment_years, " to ")),
    sum(not_paid_early$first_payment_year %in% settings$payment_years),
    "Newly paid and active, main analysis",
    dplyr::n_distinct(main_stack$npi[main_stack$paid]),
    "Comparison doctors, main analysis",
    dplyr::n_distinct(main_stack$npi[!main_stack$paid]))
}

#' @importFrom dplyr arrange summarise
#' @noRd
count_yearly_groups <- function(main_stack) {
  main_stack |>
    dplyr::summarise(paid_doctors = sum(.data$paid),
                     comparison_doctors = sum(!.data$paid), .by = "comparison_id") |>
    dplyr::arrange(.data$comparison_id)
}

# The plan's rules for reading the result, in the plan's order of caution. Two are
# added for other drugs, and neither can touch mirabegron: too few prescribers, and an
# earlier trend that can't be checked, as Addendum 4 set for its drugs.
#' @noRd
read_result <- function(main_result, earlier_trend, smallest_paid_group) {
  if (nzchar(main_result$note)) return(paste0("No estimate: ", main_result$note, "."))
  interval <- paste0(points(main_result$difference), " points (95% CI ",
                     points(main_result$low), " to ", points(main_result$high), ")")
  if (is.na(main_result$difference)) return("No estimate: one side is empty.")
  if (main_result$paid_doctors < smallest_paid_group) {
    return(paste0("Pilot estimate only, too few newly paid doctors: ", interval, "."))
  }
  if (is.na(earlier_trend$difference)) {
    return(paste0("Descriptive only, because the earlier trend can't be checked: ",
                  interval, "."))
  }
  trend_clear <- isTRUE(earlier_trend$low > 0 || earlier_trend$high < 0)
  trend_large <- isTRUE(abs(earlier_trend$difference) > abs(main_result$difference) / 2)
  if (trend_clear || trend_large) {
    return(paste0("Descriptive only, because the groups were already changing ",
                  "differently before the payment: ", interval, "."))
  }
  if (main_result$low > 0 || main_result$high < 0) {
    return(paste0("A first payment was followed by a difference of ", interval,
                  ". This is an association."))
  }
  paste0("No clear difference: ", interval, ". The interval rules out differences ",
         "above ", points(main_result$high), " or below ", points(main_result$low),
         " points.")
}

# An optional lock: the run goes on only when its main result is the one in an earlier
# estimates.csv. For mirabegron, that is the locked study's own table.
#' @importFrom dplyr filter
#' @importFrom readr read_csv
#' @noRd
confirm_main_result <- function(main_result, locked_path) {
  locked <- readr::read_csv(locked_path, show_col_types = FALSE) |>
    dplyr::filter(.data$analysis == "Main analysis")
  same <- nrow(locked) == 1 &&
    as.numeric(locked$paid_doctors) == main_result$paid_doctors &&
    as.numeric(locked$comparison_doctors) == main_result$comparison_doctors &&
    abs(as.numeric(locked$difference) - main_result$difference) < 1e-8
  if (!same) stop("The main result differs from the locked one. Nothing more was run.")
  TRUE
}
