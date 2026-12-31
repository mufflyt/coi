# Each band of dollars or payments, for one group of doctors: what each did, and
# how far it lies from the lowest band with the other factors held constant.
#' @importFrom tibble as_tibble
#' @noRd
compare_bands <- function(doctors, band, settings) {
  outcomes <- claims_outcomes(doctors$myrbetriq_after)[, 1:3]
  short_names <- c("claims_hidden_0", "claims_hidden_10", "at_least_11")
  by_band <- \(values) as.numeric(tapply(values, band, mean))
  described <- tibble::as_tibble(list(
    band = levels(band), doctors = as.numeric(table(band)),
    seen_year_before = by_band(doctors$seen_one_before),
    paid_again_next_year = by_band(doctors$paid_again),
    mean_claims_hidden_0 = by_band(outcomes[, 1]),
    mean_claims_hidden_10 = by_band(outcomes[, 2]),
    share_at_least_11 = by_band(outcomes[, 3])))
  if (nlevels(band) == 1) return(described)
  set.seed(settings$random_seed)
  higher <- vapply(levels(band)[-1], \(level) as.numeric(band == level),
                   numeric(length(band)))
  design <- build_dose_design(doctors)
  design <- cbind(design[, 1, drop = FALSE], higher, design[, -1, drop = FALSE])
  band_rows <- 1 + seq_len(ncol(higher))
  gaps_with <- \(doctor_weights) {
    drawn <- doctor_weights > 0
    fit <- stats::lm.wfit(design[drawn, , drop = FALSE], outcomes[drawn, ],
                          doctor_weights[drawn])
    fit$coefficients[band_rows, , drop = FALSE]
  }
  point <- gaps_with(rep(1, nrow(doctors)))
  draws <- vapply(seq_len(settings$bootstrap_samples), \(sample_number)
    as.numeric(gaps_with(draw_doctor_weights(doctors$npi))), numeric(length(point)))
  limits <- apply(matrix(draws, nrow = length(point)), 1, stats::quantile,
                  probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  for (column in seq_along(short_names)) {
    here <- (column - 1) * ncol(higher) + seq_len(ncol(higher))
    described[[paste0("more_", short_names[column])]] <- c(0, unname(point[, column]))
    described[[paste0("low_", short_names[column])]] <- c(0, limits[1, here])
    described[[paste0("high_", short_names[column])]] <- c(0, limits[2, here])
  }
  described
}

# A share that stands for 1 to 10 doctors is hidden. If only one is, the smallest
# other is hidden too, because the group's total would give the first away.
#' @noRd
hide_band_shares <- function(bands) {
  for (share_name in c("seen_year_before", "paid_again_next_year",
                       "share_at_least_11")) {
    standing_for <- round(bands[[share_name]] * bands$doctors)
    hidden <- standing_for >= 1 & standing_for <= 10
    if (sum(hidden) == 1 && length(hidden) > 1) {
      hidden[which(!hidden)[which.min(standing_for[!hidden])]] <- TRUE
    }
    bands[[share_name]][hidden] <- NA_real_
    if (share_name == "share_at_least_11") {
      bands[hidden, c("mean_claims_hidden_0", "mean_claims_hidden_10")] <- NA_real_
    }
  }
  bands
}

# Each band against the unpaid comparison doctors, with the plan's own estimate.
#' @importFrom dplyr mutate select
#' @importFrom purrr imap list_rbind map
#' @noRd
compare_bands_with_unpaid <- function(stacks, doctors, band, settings,
                                      smallest_subgroup, verbose) {
  purrr::imap(stacks, \(stacked, outcome) purrr::map(levels(band), \(level)
    keep_paid_group(stacked, doctors$npi[band == level]) |>
      estimate_if_enough(level, settings, verbose, smallest_subgroup)) |>
      purrr::list_rbind() |>
      dplyr::mutate(outcome = outcome, .before = 1)) |>
    purrr::list_rbind() |>
    dplyr::select("outcome", band = "analysis", "paid_doctors", "comparison_doctors",
                  "difference", "low", "high")
}
