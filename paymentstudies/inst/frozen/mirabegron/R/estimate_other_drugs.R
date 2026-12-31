# Part 3 of Addendum 4. The drugs, payment years and Holm correction are the locked
# plan's. partd_years are the years with both payments and Part D by drug. A payment
# year counts only when its outcome year is there.
#' @importFrom dplyr mutate
#' @importFrom purrr map map_chr
#' @importFrom tibble tribble
#' @noRd
plan_other_drugs <- function(partd_years) {
  tibble::tribble(
    ~analysis, ~drug, ~payment_years, ~trend_years, ~need_bladder_drug,
    ~leave_out_myrbetriq, ~in_holm,
    "Vesicare", "vesicare", 2015:2017, 2015:2017, TRUE, FALSE, TRUE,
    "Gemtesa", "gemtesa", 2021:2023, 2022:2023, TRUE, FALSE, TRUE,
    "Osphena", "osphena", 2019:2021, 2020:2021, TRUE, FALSE, TRUE,
    "Intrarosa", "intrarosa", 2019:2021, 2020:2021, TRUE, FALSE, TRUE,
    "Vaginal estrogens", "vaginal_estrogens", 2015:2021, 2015:2021, TRUE, FALSE, TRUE,
    "Osphena, all active OBGYNs", "osphena", 2019:2021, 2020:2021, FALSE, FALSE, FALSE,
    "Intrarosa, all active OBGYNs", "intrarosa", 2019:2021, 2020:2021, FALSE, FALSE,
    FALSE,
    "Vaginal estrogens, all active OBGYNs", "vaginal_estrogens", 2015:2021, 2015:2021,
    FALSE, FALSE, FALSE,
    "Vaginal estrogens without Premarin", "vaginal_no_premarin", 2015:2021, 2015:2021,
    TRUE, FALSE, FALSE,
    "Vesicare, not paid about Myrbetriq", "vesicare", 2015:2017, 2015:2017, TRUE, TRUE,
    FALSE) |>
    dplyr::mutate(
      planned_years = .data$payment_years,
      payment_years = purrr::map(.data$payment_years, \(years)
        years[(years + 1) %in% partd_years]),
      trend_years = purrr::map2(.data$trend_years, .data$payment_years, intersect),
      note = purrr::map2_chr(.data$planned_years, .data$payment_years,
        \(planned, usable) {
          missing_files <- setdiff(planned, usable) + 1
          if (length(missing_files) == 0) return("")
          paste("Medicare files missing for", paste(missing_files, collapse = " and "))
        }))
}

#' @noRd
sees_drug <- function(drug) {
  \(doctor_years) doctor_years[[paste0("claims_", drug)]] > 0
}

#' @importFrom dplyr filter mutate
#' @importFrom purrr list_rbind map2_chr pmap
#' @noRd
estimate_other_drugs <- function(records, settings, smallest_subgroup, partd_years,
                                 verbose) {
  drug_plan <- plan_other_drugs(partd_years)
  estimates <- purrr::pmap(drug_plan, \(analysis, drug, payment_years, trend_years,
      need_bladder_drug, leave_out_myrbetriq, in_holm, planned_years, note) {
    stack_years <- \(comparisons) stack_comparisons(
      records, comparisons, settings, exposure = paste0("n_", drug),
      need_bladder_drug = need_bladder_drug, measure = sees_drug(drug),
      leave_out_myrbetriq = leave_out_myrbetriq)
    log_step(verbose, "Estimating ", analysis)
    main <- estimate_with_p(stack_years(yearly_comparisons(payment_years)), settings,
                            smallest_subgroup)
    earlier <- if (length(trend_years) == 0) no_estimate() else estimate_with_p(
      stack_years(shift_to_earlier(yearly_comparisons(trend_years))), settings,
      smallest_subgroup)
    dplyr::mutate(main, trend = earlier$difference, trend_low = earlier$low,
                  trend_high = earlier$high, analysis = analysis, drug = drug,
                  in_holm = in_holm, note = note,
                  payment_years = paste(range(payment_years), collapse = " to "),
                  .before = 1)
  }) |> purrr::list_rbind()
  estimates$p_holm <- NA_real_
  estimates$p_holm[estimates$in_holm] <- holm_correct(
    estimates$p_value[estimates$in_holm], sum(estimates$in_holm))
  estimates$reading <- purrr::map_chr(seq_len(nrow(estimates)), \(row_number) {
    drug_row <- estimates[row_number, ]
    read_drug(drug_row, tibble::tibble(difference = drug_row$trend, low = drug_row$trend_low,
                                       high = drug_row$trend_high),
              if (drug_row$in_holm) drug_row$p_holm else drug_row$p_value,
              settings$smallest_paid_group)
  })
  estimates
}

#' @importFrom tibble tibble
#' @noRd
no_estimate <- function(paid_doctors = 0, comparison_doctors = 0) {
  tibble::tibble(paid_doctors = paid_doctors, comparison_doctors = comparison_doctors,
                 paid_before = NA_real_, paid_after = NA_real_,
                 comparison_before = NA_real_, comparison_after = NA_real_,
                 difference = NA_real_, low = NA_real_, high = NA_real_,
                 p_value = NA_real_)
}

# estimate_with_interval() on the same samples, with a p value from them.
#' @importFrom dplyr mutate n_distinct
#' @noRd
estimate_with_p <- function(stacked, settings, smallest_subgroup) {
  counts <- no_estimate(dplyr::n_distinct(stacked$npi[stacked$paid]),
                        dplyr::n_distinct(stacked$npi[!stacked$paid]))
  if (!has_enough_doctors(stacked, smallest_subgroup)) return(counts)
  together <- estimate_together(list(main = stacked), settings)
  limits <- stats::quantile(together$draws, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  dplyr::mutate(counts,
    paid_before = mean(stacked$before[stacked$paid]),
    paid_after = mean(stacked$after[stacked$paid]),
    comparison_before = mean(stacked$before[!stacked$paid]),
    comparison_after = mean(stacked$after[!stacked$paid]),
    difference = together$point[["main"]], low = limits[1], high = limits[2],
    p_value = bootstrap_p(together$draws[, "main"]))
}

# Twice the smaller share of samples on either side of zero, never zero itself.
#' @noRd
bootstrap_p <- function(draws) {
  draws <- draws[!is.na(draws)]
  if (length(draws) == 0) return(NA_real_)
  tail_of <- \(beyond) (1 + sum(beyond)) / (1 + length(draws))
  min(1, 2 * min(tail_of(draws <= 0), tail_of(draws >= 0)))
}

# Holm's correction for a fixed number of tests, even when some have no p value.
#' @noRd
holm_correct <- function(p_values, n_tests) {
  corrected <- rep(NA_real_, length(p_values))
  known <- !is.na(p_values)
  corrected[known] <- stats::p.adjust(p_values[known], "holm", n = n_tests)
  corrected
}

# The plan's reading rules, with the corrected p value in place of the interval.
#' @noRd
read_drug <- function(drug_row, trend, p_value, smallest_paid_group) {
  points <- \(share) sprintf("%.1f", 100 * share)
  if (is.na(drug_row$difference)) return("No estimate: too few newly paid doctors.")
  interval <- paste0(points(drug_row$difference), " points (95% CI ",
                     points(drug_row$low), " to ", points(drug_row$high), ")")
  if (drug_row$paid_doctors < smallest_paid_group) {
    return(paste0("Pilot estimate only, too few newly paid doctors: ", interval, "."))
  }
  if (is.na(trend$difference)) {
    return(paste0("Descriptive only, because the earlier trend can't be checked: ",
                  interval, "."))
  }
  if (trend$low > 0 || trend$high < 0 ||
        abs(trend$difference) > abs(drug_row$difference) / 2) {
    return(paste0("Descriptive only, because the groups were already changing ",
                  "differently before the payment: ", interval, "."))
  }
  if (p_value < 0.05) {
    return(paste0("A first payment was followed by a difference of ", interval,
                  ". This is an association."))
  }
  paste0("No clear difference: ", interval, ".")
}
