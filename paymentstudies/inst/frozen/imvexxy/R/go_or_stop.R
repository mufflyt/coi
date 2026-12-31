# The rules that end a study before its answer. They were written after Estring stopped,
# because its payments nearly always named another vaginal estrogen, and before any count
# for the next drug was read. The validate step makes the table, and one "stop" keeps the
# full step from starting.

# The limits are part of the frozen protocol. level is the share of false alarms that the
# size is planned for: 5% shared by up to ten drugs. allow_for_weights widens the standard
# error, because the main analysis weighs doctors unequally.
#' @noRd
go_limits <- function() {
  list(alone_stop = 0.50, alone_go = 0.80, company_go = 0.25, company_stop = 0.50,
       visible_after = 100, level = 0.005, power = 0.80, allow_for_weights = 1.2)
}

# The smallest true difference that the study would find with the wanted power, and the
# share of doctors who visibly prescribe the drug the year after. Later prescribing is
# read here as one number for paid and comparison doctors together, so it can't show
# which side did more. Each year counts by its newly paid doctors.
#' @importFrom dplyr mutate summarise
#' @importFrom stats qnorm weighted.mean
#' @noRd
smallest_detectable <- function(
    main_stack, limits,
    n_paid = dplyr::n_distinct(main_stack$npi[main_stack$paid]),
    n_unpaid = dplyr::n_distinct(main_stack$npi[!main_stack$paid])) {
  if (min(n_paid, n_unpaid) == 0) return(list(smallest = Inf, share_after = 0))
  by_year <- main_stack |>
    dplyr::mutate(changed = .data$before != .data$after) |>
    dplyr::summarise(share_after = mean(.data$after), share_changed = mean(.data$changed),
                     n_paid = sum(.data$paid), .by = "comparison_id")
  pooled <- \(share) stats::weighted.mean(share, by_year$n_paid)
  standard_error <- limits$allow_for_weights *
    sqrt(pooled(by_year$share_changed) * (1 / n_paid + 1 / n_unpaid))
  list(smallest = standard_error * (stats::qnorm(1 - limits$level / 2) +
                                      stats::qnorm(limits$power)),
       share_after = pooled(by_year$share_after))
}

# Doctors whose payments about the drug in the first payment month all name it alone.
#' @importFrom dplyr filter slice_min
#' @noRd
find_named_alone <- function(payment_months, clean_months) {
  first_months <- payment_months |>
    dplyr::filter(.data$n_drug > 0, .data$payment_month >= clean_months[1]) |>
    dplyr::slice_min(.data$payment_month, n = 1, by = "npi", with_ties = FALSE)
  list(alone = first_months$npi[first_months$n_drug_alone == first_months$n_drug],
       paid = first_months$npi)
}

# Newly paid doctors with another payment from the company the year before. A company that
# hadn't begun to report by then would make every doctor look new to it, so only years
# after one with any of its payments are read.
#' @noRd
count_known_to_company <- function(paid, payment_months) {
  year_of <- \(months) as.integer(format(months$payment_month, "%Y"))
  others <- payment_months[payment_months$n_same_maker > 0, ]
  reporting <- unique(year_of(payment_months[payment_months$n_same_maker > 0 |
                                               payment_months$n_drug > 0, ]))
  readable <- paid[(as.integer(paid$comparison_id) - 1) %in% reporting, ]
  list(known = sum(paste(readable$npi, readable$comparison_id) %in%
                     paste(others$npi, year_of(others) + 1)),
       could_know = nrow(readable))
}

# Newly paid doctors kept in each payment year, those whose first payments name the drug
# alone, and what a study of the latter in named_alone_years could find. Later prescribing
# enters only through the same number for everyone together as in the table of rules.
#' @importFrom dplyr arrange mutate summarise
#' @noRd
count_kept_alone <- function(main_stack, records, settings) {
  alone <- find_named_alone(records$payment_months, settings$clean_months)$alone
  years <- settings$named_alone_years
  counted <- main_stack[main_stack$paid, ] |>
    dplyr::summarise(kept = dplyr::n(), named_alone = sum(.data$npi %in% alone),
                     .by = "comparison_id") |>
    dplyr::arrange(.data$comparison_id)
  in_years <- main_stack$comparison_id %in% as.character(years)
  n_alone <- sum(counted$named_alone[counted$comparison_id %in% as.character(years)])
  n_unpaid <- dplyr::n_distinct(main_stack$npi[in_years & !main_stack$paid])
  size <- smallest_detectable(main_stack, settings$go_limits, n_alone, n_unpaid)
  shown <- hide_near_total(hide_counts_in_set(counted$named_alone), counted$named_alone,
                           counted$kept)
  # The share in the table of rules gives the total, so no sum may give a small one away.
  few <- \(count) count >= 1 && count <= 10
  one_hidden <- sum(!is_shown(shown[counted$comparison_id %in% as.character(years)])) == 1
  hide_sum <- few(n_alone) || few(sum(counted$named_alone) - n_alone) || one_hidden
  rbind(
    tibble::tibble(first_paid = counted$comparison_id,
                   newly_paid_kept = hide_counts_in_set(counted$kept),
                   named_alone = shown, smallest_difference = ""),
    tibble::tibble(
      first_paid = paste(paste(years, collapse = " or "), "alone"), newly_paid_kept = "",
      named_alone = if (hide_sum) "hidden" else as.character(n_alone),
      smallest_difference = if (is.finite(size$smallest))
        paste(points(size$smallest), "points") else "none"))
}

# Each rule with what was measured, its limits and one of "go", "look closer", "stop".
#' @importFrom tibble tibble
#' @noRd
assess_go_or_stop <- function(main_stack, records, settings) {
  limits <- settings$go_limits
  paid <- unique(main_stack[main_stack$paid, c("npi", "comparison_id")])
  n_paid <- nrow(paid)
  shown_share <- \(count, total) if (count >= 1 && count <= 10) "1 to 10 doctors" else
    if (total - count >= 1 && total - count <= 10) "all but 1 to 10 doctors" else
      as.character(round(count / max(total, 1), 4))
  shown_count <- \(count) if (count >= 1 && count <= 10) "1 to 10" else as.character(count)
  row <- \(rule, measured, limit, finding) tibble::tibble(
    rule = rule, measured = measured, limit = limit, finding = finding)
  n_alone <- sum(paid$npi %in% find_named_alone(records$payment_months,
                                                settings$clean_months)$alone)
  share_alone <- if (n_paid == 0) 0 else n_alone / n_paid
  contact <- count_known_to_company(paid, records$payment_months)
  no_company <- length(settings$maker_names) == 0
  no_contact_year <- !no_company && contact$could_know == 0
  n_visible <- dplyr::n_distinct(main_stack$npi[main_stack$after])
  size <- smallest_detectable(main_stack, limits)
  rbind(
    row("Newly paid doctors kept", shown_count(n_paid),
        paste("stop under", settings$smallest_paid_group),
        if (n_paid < settings$smallest_paid_group) "stop" else "go"),
    row("Doctors with visible claims the year after, both sides together",
        shown_count(n_visible), paste("stop under", limits$visible_after),
        if (n_visible < limits$visible_after) "stop" else "go"),
    row("Smallest difference it could find, against the share who prescribe",
        if (is.finite(size$smallest)) paste0(points(size$smallest), " points against ",
                                             points(size$share_after)) else "none",
        "stop when it is larger than that share",
        if (size$smallest > size$share_after) "stop" else "go"),
    row("Share of newly paid doctors whose first payments name the drug alone",
        shown_share(n_alone, n_paid), paste0("stop under ", limits$alone_stop,
                                     ", look closer under ", limits$alone_go),
        if (share_alone < limits$alone_stop) "stop" else
          if (share_alone < limits$alone_go) "look closer" else "go"),
    row("Share of newly paid doctors paid by the same company the year before",
        if (no_company) "not given" else if (no_contact_year) "can't be read" else
          shown_share(contact$known, contact$could_know),
        paste0("look closer above ", limits$company_go, ", stop above ",
               limits$company_stop),
        if (no_company || no_contact_year) "look closer" else
          if (contact$known / contact$could_know > limits$company_stop) "stop" else
            if (contact$known / contact$could_know > limits$company_go) "look closer" else "go"))
}
