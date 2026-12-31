#' @noRd
log_step <- function(verbose, ...) {
  if (isTRUE(verbose)) message("[drug_study] ", ...)
  invisible(NULL)
}

# Implementation fix, December 26, 2026: n = 50 and width = 120 are tibble print
# arguments. When group_totals arrived as a base data.frame (DBI::dbGetQuery returns
# one), print.data.frame forwarded them to print.default, where n partial-matched
# na.print and raised "invalid 'na.print' specification". Converting to a tibble
# first makes both input classes print. Contents, column types, column order and
# missing values are preserved; as_tibble only drops row names, which these
# database results do not carry. No change to the study protocol.
#' @importFrom tibble as_tibble
#' @noRd
log_table <- function(verbose, title, group_totals) {
  log_step(verbose, title)
  if (isTRUE(verbose)) print(tibble::as_tibble(group_totals), n = 50, width = 120)
  invisible(NULL)
}

# A share of doctors in percentage points.
#' @noRd
points <- function(share) sprintf("%.1f", 100 * share)

#' @importFrom readr write_csv
#' @noRd
write_table <- function(group_totals, table_name, table_folder, verbose) {
  dir.create(table_folder, showWarnings = FALSE, recursive = TRUE)
  table_path <- file.path(table_folder, paste0(table_name, ".csv"))
  readr::write_csv(group_totals, table_path)
  log_step(verbose, "Wrote ", normalizePath(table_path))
  invisible(table_path)
}

# Groups of 1 to 10 doctors are never written out as numbers.
#' @importFrom dplyr across all_of mutate if_else
#' @noRd
hide_small_counts <- function(group_totals, count_columns) {
  dplyr::mutate(group_totals, dplyr::across(dplyr::all_of(count_columns), \(count)
    dplyr::if_else(count >= 1 & count <= 10, "1 to 10", as.character(count))))
}

# A count that differs from another shown count by 1 to 10 doctors would reveal a
# small group, so it is replaced by words.
#' @noRd
hide_close_counts <- function(doctor_counts, shown_count) {
  apart <- abs(doctor_counts - shown_count)
  ifelse(apart >= 1 & apart <= 10, "within 10 of the larger group",
         as.character(doctor_counts))
}

# Groups that add up to a total shown elsewhere. When only one is hidden it could be
# worked out, so the smallest of the others is hidden with it.
#' @noRd
hide_counts_in_set <- function(doctor_counts) {
  hidden <- doctor_counts >= 1 & doctor_counts <= 10
  shown <- ifelse(hidden, "1 to 10", as.character(doctor_counts))
  others <- which(!hidden & doctor_counts > 0)
  if (sum(hidden) == 1 && length(others) > 0) {
    shown[others[which.min(doctor_counts[others])]] <- "hidden"
  }
  shown
}

# The steps of the study flow. A step that falls by 1 to 10 doctors would show a small
# group, so it is put in words.
#' @noRd
hide_flow_counts <- function(doctor_counts) {
  shown <- ifelse(doctor_counts >= 1 & doctor_counts <= 10, "1 to 10",
                  as.character(doctor_counts))
  chain <- seq_len(length(doctor_counts) - 1)
  fall <- c(0, abs(diff(doctor_counts[chain])))
  shown[chain][fall >= 1 & fall <= 10] <- "within 10 of the step above"
  shown
}

# A share that stands for 1 to 10 doctors is hidden, like the count itself, and so is
# the unadjusted difference it could be worked out from.
#' @importFrom dplyr mutate
#' @noRd
hide_small_shares <- function(estimates) {
  hide <- \(share, doctors) {
    standing_for <- round(share * doctors)
    ifelse(standing_for >= 1 & standing_for <= 10, NA_real_, share)
  }
  dplyr::mutate(estimates,
    paid_before = hide(.data$paid_before, .data$paid_doctors),
    paid_after = hide(.data$paid_after, .data$paid_doctors),
    comparison_before = hide(.data$comparison_before, .data$comparison_doctors),
    comparison_after = hide(.data$comparison_after, .data$comparison_doctors),
    crude_difference = ifelse(
      is.na(.data$paid_before + .data$paid_after + .data$comparison_before +
              .data$comparison_after), NA_real_, .data$crude_difference))
}
