# Part 2 of Addendum 4: the main analysis on the number of claims, with every hidden
# count read as 0, then as 10, and then as whatever from 0 to 10 moves the answer
# furthest. The yes or no outcome of the plan can't change with a hidden count.
#' @noRd
count_claims <- function(hidden_count) {
  \(doctor_years) ifelse(doctor_years$drug_claims == 0, hidden_count,
                         doctor_years$drug_claims)
}

#' @importFrom dplyr mutate
#' @importFrom purrr imap list_rbind
#' @noRd
estimate_claims <- function(records, settings, smallest_subgroup, verbose) {
  main_years <- yearly_comparisons(settings$payment_years)
  versions <- c(list("Main" = main_years), if (length(settings$trend_years) > 0) list(
    "Earlier trend" = shift_to_earlier(yearly_comparisons(settings$trend_years))))
  estimates <- purrr::imap(versions, \(comparisons, part) {
    purrr::imap(c("Hidden counts as 0" = 0, "Hidden counts as 10" = 10),
      \(hidden_count, analysis) estimate_if_enough(
        stack_comparisons(records, comparisons, settings,
                          measure = count_claims(hidden_count)),
        analysis, settings, verbose, smallest_subgroup)) |>
      purrr::list_rbind() |>
      dplyr::mutate(part = part, .before = 1)
  })
  widest <- estimate_widest_claims(records, main_years, settings, smallest_subgroup)
  dplyr::bind_rows(estimates$Main, widest, estimates[["Earlier trend"]])
}

#' @importFrom tibble tibble
#' @noRd
estimate_widest_claims <- function(records, comparisons, settings, smallest_subgroup) {
  stacked <- stack_comparisons(records, comparisons, settings, measure = count_claims(0))
  blank <- tibble::tibble(part = "Main", analysis = "Widest limits",
    paid_doctors = dplyr::n_distinct(stacked$npi[stacked$paid]),
    comparison_doctors = dplyr::n_distinct(stacked$npi[!stacked$paid]),
    low = NA_real_, high = NA_real_, lowest = NA_real_, highest = NA_real_)
  if (!has_enough_doctors(stacked, smallest_subgroup)) return(blank)
  set.seed(settings$random_seed)
  design <- build_design(stacked)
  index <- index_doctor_years(stacked, comparisons, records)
  limits_with <- \(doctor_weights) limits_of_claims(stacked, comparisons, records,
                                                    doctor_weights, design, index)
  point <- limits_with(rep(1, nrow(stacked)))
  draws <- sample_doctors(stacked$npi, settings$bootstrap_samples, limits_with)
  rownames(draws) <- names(point)
  limit_at <- \(side, share) stats::quantile(draws[side, ], share, na.rm = TRUE,
                                             names = FALSE)
  dplyr::mutate(blank, low = limit_at("lowest", 0.025), high = limit_at("highest", 0.975),
                lowest = point[["lowest"]], highest = point[["highest"]])
}

#' @noRd
limits_of_claims <- function(stacked, comparisons, records, doctor_weights,
                             design = build_design(stacked),
                             index = index_doctor_years(stacked, comparisons, records),
                             largest_hidden = 10) {
  pull <- pull_of_changes(stacked, doctor_weights, design)
  from_visible <- sum(pull * stacked$change)
  hidden_pull <- sum_by_doctor_year(pull, index)[index$hidden]
  c(lowest = from_visible + largest_hidden * sum(pmin(hidden_pull, 0)),
    highest = from_visible + largest_hidden * sum(pmax(hidden_pull, 0)))
}

# The rules fixed in Addendum 4: does the direction hold both ways, could hidden
# counts alone explain it, and the plan's earlier trend rule for each version.
#' @importFrom purrr map_chr
#' @noRd
read_claims <- function(claims) {
  pick <- \(part, analysis) claims[claims$part == part & claims$analysis == analysis, ]
  versions <- c("Hidden counts as 0", "Hidden counts as 10")
  main <- claims[claims$part == "Main" & claims$analysis %in% versions, ]
  if (anyNA(main$difference) || anyNA(pick("Main", "Widest limits")$low))
    return("Too few doctors for an estimate.")
  same_side <- all(main$low > 0) || all(main$high < 0)
  widest <- pick("Main", "Widest limits")
  c(if (same_side) "The direction doesn't depend on how hidden counts are read." else
      "The direction depends on how hidden counts are read.",
    if (widest$low <= 0 && widest$high >= 0)
      "Hidden counts alone could explain a difference in the number of claims." else
        "Hidden counts alone can't explain the difference in the number of claims.",
    purrr::map_chr(versions, \(version) {
      main_row <- pick("Main", version)
      trend <- pick("Earlier trend", version)
      if (nrow(trend) == 0 || is.na(trend$difference)) {
        return(paste0(version, ": descriptive only, because the earlier trend can't be ",
                      "checked."))
      }
      failed <- isTRUE(trend$low > 0 || trend$high < 0) ||
        isTRUE(abs(trend$difference) > abs(main_row$difference) / 2)
      paste0(version, ": ", if (failed) paste(
        "descriptive only, because the groups were already changing differently",
        "before the payment.") else "passes the plan's earlier trend rule.")
    }))
}
