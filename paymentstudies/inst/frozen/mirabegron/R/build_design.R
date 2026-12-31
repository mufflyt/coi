# Numbers for the two models: a column for each payment year and each trait.
# The history and contact columns are there only in the added analyses that add
# them. Columns that never vary are dropped, so a tiny group can't break the fit.
#' @importFrom purrr map
#' @noRd
build_design <- function(stacked) {
  indicator_columns <- purrr::map(
    stacked[c("comparison_id", "subspecialty", "gender", "region")],
    \(trait) {
      trait_levels <- sort(unique(trait))[-1]
      vapply(trait_levels, \(trait_level) as.numeric(trait == trait_level),
             numeric(length(trait)))
    })
  numeric_names <- c("log_bladder_claims", "log_total_claims",
                     intersect(c(history_columns(), contact_columns()),
                               names(stacked)))
  numeric_columns <- as.matrix(stacked[numeric_names])
  design <- do.call(cbind, c(list(intercept = rep(1, nrow(stacked))),
                             unname(indicator_columns), list(numeric_columns)))
  varies <- apply(design, 2, \(values) length(unique(values)) > 1)
  design[, varies | seq_len(ncol(design)) == 1, drop = FALSE]
}
