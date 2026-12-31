# Which NPI belongs to each CMS profile ID. Follows
# build_open_payments_profile_npi_lookup.R: learn the pairs from the years that
# list both, and drop a profile ID seen with two NPIs. (The older crosswalk table
# in the payments database keeps the first NPI instead, so it isn't used.) Here
# every year to 2024 with an NPI teaches the map, and link files fill what remains.
#' @importFrom DBI dbWriteTable
#' @importFrom dplyr anti_join bind_rows count distinct filter
#' @importFrom purrr map pmap
#' @noRd
build_profile_lookup <- function(connection, payment_tables, link_paths, verbose) {
  learning_tables <- dplyr::filter(payment_tables, !is.na(.data$npi_column),
                                   .data$program_year <= 2024)
  payment_pairs <- purrr::map(learning_tables$program_year, \(program_year)
    op_profile_pairs(connection, sprintf("payments.op_%d", program_year), program_year)) |>
    dplyr::bind_rows() |>
    dplyr::distinct(.data$profile_id, .data$npi) |>
    dplyr::filter(nchar(.data$npi) == 10)
  log_step(verbose, "Learned ", nrow(payment_pairs), " profile and NPI pairs from payments")
  all_pairs <- payment_pairs
  for (link_path in link_paths) {
    new_pairs <- dplyr::anti_join(read_link_file(link_path), all_pairs, by = "profile_id")
    all_pairs <- dplyr::bind_rows(all_pairs, new_pairs)
    log_step(verbose, "Added ", nrow(new_pairs), " pairs from ", basename(link_path))
  }
  conflicts <- all_pairs |>
    dplyr::count(.data$profile_id, name = "n_npis") |>
    dplyr::filter(.data$n_npis > 1)
  lookup <- dplyr::anti_join(all_pairs, conflicts, by = "profile_id")
  DBI::dbWriteTable(connection, "profile_npi", as.data.frame(lookup), overwrite = TRUE)
  log_step(verbose, "Linked ", nrow(lookup), " profile IDs. Left out ", nrow(conflicts),
           " with two NPIs")
  nrow(conflicts)
}
