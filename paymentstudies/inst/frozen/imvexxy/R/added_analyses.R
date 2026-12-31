# Every estimate of Addendum 1, in its order: a table of labels and, for each, a
# function that builds its stack, or a sentence that says why the drug's years or
# class don't allow it. Nothing is estimated here. The last group is Addendum 4's
# check on doctors also paid about the related drug.
#' @importFrom purrr map
#' @noRd
list_added_analyses <- function(records, settings) {
  labels <- settings$labels
  main_years <- yearly_comparisons(settings$payment_years)
  trend_years <- yearly_comparisons(settings$trend_years)
  stack_with <- \(comparisons, ...) stack_comparisons(records, comparisons, settings, ...)
  if_any <- \(years, reason, build_stack) if (length(years) == 0) reason else build_stack
  if_trend <- \(build_stack) if_any(settings$trend_years, no_trend_reason(), build_stack)
  main_stack <- stack_with(main_years)
  payments <- describe_payments(main_stack, records)
  paid_groups <- \(group_column) {
    groups <- split(payments$npi, payments[[group_column]], drop = TRUE)
    purrr::map(groups, \(group_npis) \() keep_paid_group(main_stack, group_npis))
  }
  event_years <- c(-3, -2, 0, 1, 2, 3)
  linked_trend <- settings$trend_years[settings$trend_years >= 2017]
  early_trend <- settings$trend_years[settings$trend_years <= 2018]
  history_stack <- \() add_history(main_stack, records)
  c(list(
    "Figure 1, years from the first payment" = stats::setNames(
      purrr::map(event_years, \(event_year) {
        comparisons <- event_comparisons(settings, event_year)
        if_any(comparisons$payment_year, "The files don't reach that year for this drug",
               \() stack_with(comparisons))
      }), as.character(event_years)),
    "Payment type" = paid_groups("payment_type"),
    "Number of payments in the first year" = paid_groups("number_group"),
    "Dollars in the first year" = paid_groups("dollar_group"),
    "Share of the class" = if (settings$has_class && settings$drug_in_class) list(
      "Hidden counts as 0" = \() stack_with(main_years, measure = share_of_class(0)),
      "Hidden counts as 10" = \() stack_with(main_years, measure = share_of_class(10))),
    "Subspecialty" = purrr::map(
      c("Urogynecology" = "Urogynecology", "General" = "General",
        if (settings$keep_unknown) c("Unknown" = "Unknown")),
      \(kept) \() main_stack[main_stack$subspecialty == kept, ]),
    "Earlier trend in each sensitivity analysis" = stats::setNames(list(
      if_trend(\() stack_with(shift_to_earlier(
        twelve_month_comparisons(settings$trend_years)))),
      if_any(linked_trend, no_trend_reason(), \() stack_with(
        shift_to_earlier(yearly_comparisons(linked_trend)),
        clean_months = as.Date(c("2016-01-01", "2016-12-01")))),
      if (!settings$need_class_drug && !settings$has_class)
        "The drug has no class list" else
        if_trend(\() stack_with(shift_to_earlier(trend_years),
                                need_class_drug = !settings$need_class_drug)),
      if_any(early_trend, "No such payment year before 2019", \() stack_with(
        shift_to_earlier(yearly_comparisons(early_trend)))),
      if_trend(\() stack_with(shift_to_earlier(trend_years), keep_stopped = TRUE))),
      c("1 Close to twelve months", "2 NPI in the file only",
        if (settings$need_class_drug) "3 All active OBGYNs" else
          "3 Class prescribers only",
        "4 Before the pandemic", "5 Doctors who stopped")),
    "Compared with later-paid doctors only" = list(
      "Main analysis" = \() keep_later_paid(main_stack, records, settings),
      "Earlier trend" = if_trend(\() keep_later_paid(
        stack_with(shift_to_earlier(trend_years)), records, settings)))),
    stats::setNames(list(if_trend_history(history_stack, settings)),
                    paste("Same", labels$drug, "history")),
    list(
    "Year of first payment" = purrr::map(year_groups(settings$payment_years),
      \(years_kept) \() main_stack[main_stack$comparison_id %in% years_kept, ]),
    "Other outcomes" = c(
      if (settings$has_class) stats::setNames(list(
        \() stack_with(main_years, measure = if (settings$drug_in_class)
          sees_other_class_drug else \(doctor_years) doctor_years$class_claims > 0)),
        paste("Any other", labels$class)),
      stats::setNames(list(\() stack_with(main_years, measure = sees_control_drug)),
                      labels$control)),
    "Higher cutoff" = list(
      "At least 25 claims" = \() stack_with(main_years, measure = claims_at_least(25)),
      "At least 50 claims" = \() stack_with(main_years, measure = claims_at_least(50))),
    "Doctors also paid about the related drug" = if (!is.null(labels$related))
      stats::setNames(list(
        \() stack_with(main_years, leave_out_paid = "n_related"),
        if_trend(\() stack_with(shift_to_earlier(trend_years),
                                leave_out_paid = "n_related"))),
        paste(c("Not paid about", "Earlier trend, not paid about"), labels$related)))) |>
    purrr::compact()
}

# The same-history analyses need the drug's claims two years before the payment, so
# only payment years that reach back that far are used.
#' @noRd
if_trend_history <- function(history_stack, settings) {
  titles <- c("Adjusted for history", paste("No visible", settings$labels$drug,
                                            "in the two years before"))
  if (length(settings$trend_years) == 0) {
    return(stats::setNames(rep(list(no_trend_reason()), 2), titles))
  }
  in_reach <- \() {
    with_history <- history_stack()
    with_history[with_history$comparison_id %in% settings$trend_years, ]
  }
  stats::setNames(list(in_reach, \() keep_new_starters(in_reach())), titles)
}

# Payment years one by one, up to three, with the later ones together. For
# mirabegron: 2015, 2016, 2017 and 2018 to 2021, as in Addendum 1.
#' @noRd
year_groups <- function(payment_years) {
  alone <- utils::head(payment_years, 3)
  later <- setdiff(payment_years, alone)
  groups <- stats::setNames(as.list(as.character(alone)), alone)
  if (length(later) > 0) {
    groups[[paste(unique(range(later)), collapse = " to ")]] <- as.character(later)
  }
  groups
}

# Runs the list, one group at a time, and saves after each group so that a stopped
# run keeps what it finished.
#' @importFrom dplyr across all_of bind_rows mutate
#' @importFrom purrr imap list_rbind
#' @noRd
estimate_added_analyses <- function(analyses, settings, save_rows, verbose) {
  estimates <- NULL
  for (question in names(analyses)) {
    new_rows <- purrr::imap(analyses[[question]], \(build_stack, analysis)
      estimate_if_enough(build_stack, analysis, settings, verbose)) |>
      purrr::list_rbind() |>
      dplyr::mutate(question = question, .before = 1)
    # A class share isn't a share of doctors, so it stands for no count.
    if (question != "Share of the class") new_rows <- hide_small_shares(new_rows)
    new_rows$paid_doctors <- if (question %in% sets_that_add_up())
      hide_counts_in_set(new_rows$paid_doctors) else
        hide_small_counts(new_rows, "paid_doctors")$paid_doctors
    new_rows <- hide_small_counts(new_rows, "comparison_doctors")
    estimates <- dplyr::bind_rows(estimates, new_rows)
    save_rows(estimates)
  }
  estimates
}

# Questions whose groups of paid doctors add up to the main analysis's total.
#' @noRd
sets_that_add_up <- function() {
  c("Payment type", "Number of payments in the first year", "Dollars in the first year",
    "Year of first payment")
}

# Table 1: characteristics in the baseline years, with standardized differences before and
# after the adjustment weights. "Before" already gives comparison doctors the paid
# doctors' mix of payment years.
#' @importFrom dplyr bind_rows filter left_join mutate summarise
#' @importFrom purrr imap list_rbind map
#' @importFrom tibble tibble
#' @noRd
build_table_1 <- function(main_stack, records, settings) {
  early <- records$doctor_years |>
    dplyr::filter(.data$service_year %in% settings$eligibility_years) |>
    dplyr::summarise(early_drug = any(.data$drug_claims > 0), .by = "npi")
  paid_early <- records$payment_months$npi[
    records$payment_months$n_other > 0 &
      records$payment_months$payment_month >= settings$clean_months[1] &
      records$payment_months$payment_month <= settings$clean_months[2]]
  doctors <- main_stack |>
    dplyr::left_join(early, by = "npi", relationship = "many-to-one") |>
    dplyr::mutate(early_drug = .data$early_drug %in% TRUE,
                  early_other = .data$npi %in% paid_early)
  chance <- predict_paid(build_design(main_stack), main_stack$paid,
                         rep(1, nrow(main_stack)))
  within_year <- \(row_weights) {
    paid_in_year <- stats::ave(as.numeric(doctors$paid), doctors$comparison_id,
                               FUN = sum)
    comparison_total <- stats::ave(ifelse(doctors$paid, 0, row_weights),
                                   doctors$comparison_id, FUN = sum)
    ifelse(doctors$paid, 1, row_weights * paid_in_year / comparison_total)
  }
  weights_before <- within_year(rep(1, nrow(doctors)))
  weights_after <- within_year(chance / (1 - chance))
  shares <- c(
    purrr::imap(list(Subspecialty = "subspecialty", Gender = "gender", Region = "region"),
      \(trait, title) {
        trait_levels <- sort(unique(doctors[[trait]]))
        stats::setNames(purrr::map(trait_levels, \(level) doctors[[trait]] == level),
                        paste0(title, ": ", trait_levels))
      }) |> unname() |> unlist(recursive = FALSE),
    stats::setNames(list(doctors$early_drug, doctors$early_other), c(
      paste("Visible", settings$labels$drug, "in",
            paste(unique(range(settings$eligibility_years)), collapse = " or ")),
      paste0("Payment about a product other than a ", settings$labels$class,
             ", August 2013 to 2014"))))
  counts <- c(
    if (settings$has_class) stats::setNames(list(doctors$log_class_claims),
      paste(stringr::str_to_sentence(settings$labels$class), "claims, median")),
    list("All visible claims, median" = doctors$log_total_claims))
  is_paid <- doctors$paid
  gap_between <- \(values, row_weights)
    standardized_gap(values, is_paid, row_weights, weights_before)
  describe <- \(values, title, center, counted) tibble::tibble(
    characteristic = title,
    paid = center(values[is_paid], rep(1, sum(is_paid))),
    comparison = center(values[!is_paid], weights_before[!is_paid]),
    comparison_adjusted = center(values[!is_paid], weights_after[!is_paid]),
    difference_before = gap_between(values, weights_before),
    difference_after = gap_between(values, weights_after),
    paid_count = if (counted) dplyr::n_distinct(doctors$npi[is_paid & values > 0]) else NA,
    comparison_count = if (counted)
      dplyr::n_distinct(doctors$npi[!is_paid & values > 0]) else NA)
  dplyr::bind_rows(
    purrr::imap(shares, \(values, title)
      describe(as.numeric(values), title, stats::weighted.mean, TRUE)) |>
      purrr::list_rbind(),
    purrr::imap(counts, \(values, title) describe(values, title, \(x, w)
      expm1(weighted_median(x, w)), FALSE)) |> purrr::list_rbind())
}

# Difference in means over the spread before adjustment. A trait that is the same
# for everyone has a spread of zero, or of rounding noise on some computers, and
# then there is no difference to report.
#' @noRd
standardized_gap <- function(values, is_paid, row_weights, weights_before) {
  group_mean <- \(keep, weights) stats::weighted.mean(values[keep], weights[keep])
  group_variance <- \(keep) stats::weighted.mean(
    (values[keep] - group_mean(keep, weights_before))^2, weights_before[keep])
  spread <- sqrt((group_variance(is_paid) + group_variance(!is_paid)) / 2)
  if (spread < 1e-8 * max(1, abs(values))) return(0)
  (group_mean(is_paid, row_weights) - group_mean(!is_paid, row_weights)) / spread
}

#' @noRd
weighted_median <- function(values, row_weights) {
  by_size <- order(values)
  share_below <- cumsum(row_weights[by_size]) / sum(row_weights)
  values[by_size][which(share_below >= 0.5)[1]]
}

# Doctors with no Part D row in the baseline years, whose early claims the plan counts as
# zero. Reported so that nobody has to guess how often it happens.
#' @importFrom purrr imap list_rbind
#' @importFrom tibble tibble
#' @noRd
count_missing_early <- function(records, settings) {
  early_doctors <- unique(records$doctor_years$npi[
    records$doctor_years$service_year %in% settings$eligibility_years])
  purrr::imap(c("Main analysis" = TRUE, "3 All active OBGYNs" = FALSE),
    \(need_class_drug, analysis) {
      in_analysis <- unique(stack_comparisons(
        records, yearly_comparisons(settings$payment_years), settings,
        need_class_drug = need_class_drug)$npi)
      tibble::tibble(analysis = analysis, doctors = length(in_analysis),
                     no_early_row = sum(!in_analysis %in% early_doctors))
    }) |> purrr::list_rbind()
}

# A Table 1 share that stands for 1 to 10 doctors is hidden, with its difference.
#' @importFrom dplyr mutate select
#' @noRd
hide_table_1 <- function(table_1) {
  too_few <- \(count) !is.na(count) & count >= 1 & count <= 10
  hidden <- too_few(table_1$paid_count) | too_few(table_1$comparison_count)
  shown <- c("paid", "comparison", "comparison_adjusted", "difference_before",
             "difference_after")
  table_1[hidden, shown] <- NA_real_
  dplyr::select(table_1, -"paid_count", -"comparison_count")
}
