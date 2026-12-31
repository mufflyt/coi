# The update sits beside numbers already reported, so a new total can give away how
# many doctors were added. These functions hide such numbers.

# In words when a count is 1 to 10, or within 1 to 10 of any count shown elsewhere.
#' @noRd
hide_near_any <- function(doctor_counts, shown_counts) {
  close <- vapply(doctor_counts, \(count) {
    apart <- abs(count - shown_counts)
    any(apart >= 1 & apart <= 10, na.rm = TRUE)
  }, logical(1))
  ifelse(is.na(doctor_counts), NA_character_,
         ifelse(doctor_counts >= 1 & doctor_counts <= 10, "1 to 10",
                ifelse(close, "hidden, close to another group",
                       as.character(doctor_counts))))
}

# The sizes already reported, from the main analysis and its later-paid version.
#' @importFrom dplyr n_distinct
#' @noRd
count_main_groups <- function(main_stack, records, settings) {
  paid <- main_stack$paid
  later_paid <- keep_later_paid(main_stack, records, settings)
  list(paid = dplyr::n_distinct(main_stack$npi[paid]),
       comparison = dplyr::n_distinct(main_stack$npi[!paid]),
       later_paid = dplyr::n_distinct(later_paid$npi[!later_paid$paid]),
       paid_before = sum(main_stack$before[paid]),
       paid_after = sum(main_stack$after[paid]))
}

# Sizes and shares are shown only for the differences of Parts 1 and 2. If the
# updated total's share would give away 1 to 10 new doctors, it goes in both rows.
#' @importFrom dplyr mutate select
#' @noRd
hide_update <- function(estimates, main_groups) {
  is_difference <- estimates$estimate == "Difference"
  updated <- which(estimates$part == "1. Updated main analysis" & is_difference)
  newest <- which(estimates$part == "2. New years alone" & is_difference)
  later <- which(estimates$part == "5. Later-paid comparison" & is_difference)
  hidden <- hide_small_shares(estimates)
  shares <- c("paid_before", "paid_after", "comparison_before", "comparison_after")
  hidden[-c(updated, newest), shares] <- NA_real_
  for (share in c("paid_before", "paid_after")) {
    added <- round(estimates[[share]][updated] * estimates$paid_doctors[updated]) -
      main_groups[[share]]
    if (isTRUE(added >= 1 && added <= 10)) hidden[c(updated, newest), share] <- NA_real_
  }
  sizes <- \(column, rows) ifelse(seq_len(nrow(estimates)) %in% rows,
                                  estimates[[column]], NA_real_)
  dplyr::mutate(hidden,
    paid_doctors = hide_near_any(sizes("paid_doctors", c(updated, newest)),
                                 main_groups$paid),
    comparison_doctors = hide_near_any(
      sizes("comparison_doctors", c(updated, newest, later)),
      c(main_groups$comparison, main_groups$later_paid))) |>
    dplyr::select(-"crude_difference")
}

# Part 3's summary. The number of doctors who aren't active in every year must not
# follow from the sizes, neither in all years nor in the new ones.
#' @importFrom dplyr all_of mutate select
#' @noRd
summarise_long_update <- function(long_trend, later_paid, earlier_groups) {
  everyone <- later_paid$paid_doctors[1]
  active <- long_trend$paid_doctors
  new_doctors <- everyone - earlier_groups$all
  shown <- summarise_long_trend(long_trend, later_paid)
  is_active <- startsWith(shown$analysis, "Active in every year, ") &
    !grepl("joint band", shown$analysis)
  shown$paid_doctors <- NA_character_
  shown$comparison_doctors <- NA_character_
  shown$paid_doctors[1] <- hide_near_any(everyone, earlier_groups$all)
  shown$paid_doctors[is_active] <- hide_near_any(
    active, c(everyone, earlier_groups$active, earlier_groups$active + new_doctors))
  shown$comparison_doctors[is_active] <- hide_near_any(
    long_trend$comparison_doctors, earlier_groups$comparison)
  dplyr::select(shown, -dplyr::all_of(c("paid_before", "paid_after",
                                        "comparison_before", "comparison_after")))
}

# The sizes that Addendum 4 reported for doctors first paid in 2017 to 2021.
#' @noRd
count_long_groups <- function(records, settings) {
  sizes_of <- \(comparisons) {
    stacked <- stack_comparisons(records, comparisons, settings)
    c(paid = dplyr::n_distinct(stacked$npi[stacked$paid]),
      comparison = dplyr::n_distinct(stacked$npi[!stacked$paid]))
  }
  active <- sizes_of(fixed_group_comparisons(long_payment_years(), 1))
  list(all = sizes_of(yearly_comparisons(long_payment_years()))[["paid"]],
       active = active[["paid"]], comparison = active[["comparison"]])
}
