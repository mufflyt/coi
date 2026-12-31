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
