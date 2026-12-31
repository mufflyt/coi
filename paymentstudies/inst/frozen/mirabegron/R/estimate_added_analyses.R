# Runs the list, one group at a time, and saves after each group so that a stopped
# run keeps what it finished.
#' @importFrom dplyr across all_of bind_rows mutate
#' @importFrom purrr imap list_rbind
#' @noRd
estimate_added_analyses <- function(analyses, settings, smallest_subgroup, save_rows,
                                    verbose) {
  estimates <- NULL
  for (question in names(analyses)) {
    new_rows <- purrr::imap(analyses[[question]], \(build_stack, analysis)
      estimate_if_enough(build_stack(), analysis, settings, verbose,
                         smallest_subgroup)) |>
      purrr::list_rbind() |>
      dplyr::mutate(question = question, .before = 1)
    # A class share isn't a share of doctors, so it stands for no count.
    if (question != "Share of the class") new_rows <- hide_small_shares(new_rows)
    estimates <- dplyr::bind_rows(estimates, new_rows)
    save_rows(hide_small_counts(estimates, c("paid_doctors", "comparison_doctors")))
  }
  estimates
}
