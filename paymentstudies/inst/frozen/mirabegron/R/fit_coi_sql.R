# Puts today's names into a statement copied from the old scripts. Names on the
# left are the old ones, replaced in the order given. A name the statement
# doesn't hold stops the run, so a change is never silently skipped.
#' @importFrom assertthat assert_that
#' @importFrom purrr map_lgl
#' @importFrom stringr fixed str_detect str_replace_all
#' @noRd
fit_coi_sql <- function(statement_name, changes = character()) {
  assertthat::assert_that(statement_name %in% names(coi_sql),
                          msg = paste("No copied statement called", statement_name))
  statement <- coi_sql[[statement_name]]
  found <- purrr::map_lgl(names(changes), \(old_name)
    stringr::str_detect(statement, stringr::fixed(old_name)))
  assertthat::assert_that(all(found), msg = paste(
    "Not in the old statement:", paste(names(changes)[!found], collapse = ", ")))
  for (old_name in names(changes)) {
    statement <- stringr::str_replace_all(statement, stringr::fixed(old_name),
                                          changes[[old_name]])
  }
  statement
}
