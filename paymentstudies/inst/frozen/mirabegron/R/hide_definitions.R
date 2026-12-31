# The versions of Addendum 6 sit beside numbers already reported. A size, or the number
# of doctors behind a share, goes when it is within 1 to 10 of a reported one.
#' @importFrom dplyr mutate select
#' @noRd
hide_definitions <- function(estimates, reported) {
  versions <- definition_versions()
  hidden <- hide_small_shares(estimates)
  rows <- which(estimates$estimate == "Difference")
  first <- rows[1]
  last <- rows[length(rows)]
  share_sides <- c(paid_before = "paid", paid_after = "paid",
                   comparison_before = "comparison", comparison_after = "comparison")
  size_columns <- c(paid = "paid_doctors", comparison = "comparison_doctors")
  is_close <- \(one, others) any(abs(one - others) >= 1 & abs(one - others) <= 10,
                                 na.rm = TRUE)
  standing_for <- \(row, share) round(estimates[[share]][row] *
    estimates[[size_columns[[share_sides[[share]]]]]][row])
  sizes <- list()
  for (side in names(size_columns)) {
    counts <- estimates[[size_columns[[side]]]]
    shown <- rep(NA_character_, nrow(estimates))
    for (row in rows) {
      others <- c(reported$main[[side]], reported$update[[side]], counts[setdiff(rows, row)])
      shown[row] <- hide_near_any(counts[row], others)
    }
    # The doctors left out of the update, less those left out of the main analysis,
    # are the new ones that only the list brought in.
    new_left_out <- (reported$update[[side]] - counts[last]) -
      (reported$main[[side]] - counts[first])
    if (is_close(new_left_out, 0)) shown[last] <- "hidden, close to another group"
    sizes[[side]] <- shown
  }
  for (share in names(share_sides)) {
    hidden[[share]][-rows] <- NA_real_
    for (row in rows) {
      others <- c(reported$main[[share]], reported$update[[share]],
                  vapply(setdiff(rows, row), standing_for, numeric(1), share = share))
      if (is_close(standing_for(row, share), others)) hidden[[share]][row] <- NA_real_
    }
    new_left_out <- (reported$update[[share]] - standing_for(last, share)) -
      (reported$main[[share]] - standing_for(first, share))
    if (is_close(new_left_out, 0)) hidden[[share]][last] <- NA_real_
  }
  dplyr::mutate(hidden, paid_doctors = sizes$paid, comparison_doctors = sizes$comparison) |>
    dplyr::select(-"crude_difference")
}

# Sizes and prescriber numbers of an analysis that has been reported.
#' @importFrom dplyr n_distinct
#' @noRd
count_reported <- function(stacked) {
  paid <- stacked$paid
  behind <- \(share, on_side) round(mean(share[on_side]) *
                                      dplyr::n_distinct(stacked$npi[on_side]))
  list(paid = dplyr::n_distinct(stacked$npi[paid]),
       comparison = dplyr::n_distinct(stacked$npi[!paid]),
       paid_before = behind(stacked$before, paid), paid_after = behind(stacked$after, paid),
       comparison_before = behind(stacked$before, !paid),
       comparison_after = behind(stacked$after, !paid))
}

# The rule fixed in Addendum 6. The main result's own interval sets what counts as a
# change in size.
#' @noRd
read_dependence <- function(first_version, locked_interval) {
  if (is.na(first_version$difference)) return("Too few doctors for an estimate.")
  if (first_version$low <= 0) {
    return(paste("The main result depends on the 2022 list, and the paper must say so."))
  }
  inside <- first_version$difference >= locked_interval$low &&
    first_version$difference <= locked_interval$high
  if (inside) return("The main result doesn't depend on the 2022 list.")
  "The main result's direction doesn't depend on the 2022 list, but its size does."
}

#' @importFrom purrr map_chr
#' @importFrom tibble tibble
#' @noRd
read_addendum_6 <- function(estimates, locked_interval, settings) {
  row <- \(version_name, kind) estimates[estimates$version == version_name &
                                           estimates$estimate == kind, ]
  versions <- definition_versions()
  tibble::tibble(
    question = c("Does the main result depend on the 2022 list?", versions),
    reading = c(read_dependence(row(versions[1], "Difference"), locked_interval),
                purrr::map_chr(versions, \(version_name) read_result(
                  row(version_name, "Difference"), row(version_name, "Earlier trend"),
                  settings$smallest_paid_group))))
}
