# Several stacks estimated on the same 1,000 draws of doctors, so that sums and
# ratios of the estimates get a proper interval.
#' @importFrom purrr map map_dbl
#' @noRd
estimate_together <- function(stacks, settings) {
  set.seed(settings$random_seed)
  designs <- purrr::map(stacks, build_design)
  every_doctor <- unique(unlist(purrr::map(stacks, "npi"), use.names = FALSE))
  rows <- purrr::map(stacks, \(stacked) match(stacked$npi, every_doctor))
  estimate_all <- \(doctor_weights) purrr::map_dbl(names(stacks), \(stack_name)
    adjusted_difference(stacks[[stack_name]], doctor_weights[rows[[stack_name]]],
                        designs[[stack_name]]))
  draws <- t(vapply(seq_len(settings$bootstrap_samples), \(sample_number)
    estimate_all(draw_doctor_weights(every_doctor)), numeric(length(stacks))))
  if (length(stacks) == 1) draws <- t(draws)
  colnames(draws) <- names(stacks)
  list(point = stats::setNames(estimate_all(rep(1, length(every_doctor))), names(stacks)),
       draws = draws)
}
