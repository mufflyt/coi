# Addendum 8, part 2: a negative binomial regression in which a hidden count is any
# number from 0 to 10. It has one dispersion for all doctors. A small one means that a
# few doctors prescribe far more than the rest.

# The log-likelihood of each row and its slope in the linear predictor. A shown count of
# 0 stands for 0 to largest_hidden.
#' @noRd
claims_likelihood <- function(eta, shown_claims, dispersion, largest_hidden = 10) {
  expected <- exp(pmin(eta, 30))
  chance <- dispersion / (dispersion + expected)
  hidden <- shown_claims == 0
  likelihood <- slope <- numeric(length(eta))
  likelihood[!hidden] <- stats::dnbinom(shown_claims[!hidden], size = dispersion,
                                        mu = expected[!hidden], log = TRUE)
  slope[!hidden] <- (shown_claims[!hidden] - expected[!hidden]) * chance[!hidden]
  below <- stats::pbeta(chance[hidden], dispersion, largest_hidden + 1, log.p = TRUE)
  likelihood[hidden] <- below
  slope[hidden] <- -expected[hidden] * chance[hidden]^2 / dispersion *
    exp(stats::dbeta(chance[hidden], dispersion, largest_hidden + 1, log = TRUE) - below)
  list(log_likelihood = likelihood, slope = slope)
}

# Maximum likelihood by Newton's method, taking turns between the coefficients and the
# dispersion. It has settled when a full turn no longer improves the fit. The coefficient
# of a rare group with no visible claims can go on falling without end, but by then it
# changes nothing else.
#' @noRd
fit_censored_claims <- function(design, shown_claims, doctor_weights, start = NULL,
                                largest_hidden = 10, most_turns = 200) {
  used <- doctor_weights > 0
  design <- design[used, , drop = FALSE]
  shown_claims <- shown_claims[used]
  row_weights <- doctor_weights[used]
  if (is.null(start)) {
    typical <- max(sum(row_weights * pmax(shown_claims, 2)) / sum(row_weights), 0.1)
    start <- list(coefficients = c(log(typical), rep(0, ncol(design) - 1)),
                  dispersion = 1)
  }
  slopes <- unname(start$coefficients)
  log_dispersion <- log(start$dispersion)
  total_at <- \(eta, log_size) sum(row_weights * claims_likelihood(
    eta, shown_claims, exp(log_size), largest_hidden)$log_likelihood)
  eta <- drop(design %*% slopes)
  current <- total_at(eta, log_dispersion)
  settled <- FALSE
  for (turn in seq_len(most_turns)) {
    nudge <- 1e-4
    score <- \(eta) claims_likelihood(eta, shown_claims, exp(log_dispersion),
                                      largest_hidden)$slope
    curvature <- pmax((score(eta - nudge) - score(eta + nudge)) / (2 * nudge), 1e-8)
    information <- crossprod(design, design * (row_weights * curvature))
    step <- tryCatch(solve(information + diag(1e-8, ncol(design)),
                           crossprod(design, row_weights * score(eta))),
                     error = \(problem) NULL)
    if (is.null(step) || any(!is.finite(step))) break
    step <- drop(step)
    moved <- \(share) drop(design %*% (slopes + share * step))
    share <- 1
    while (share > 1e-4 && !isTRUE(total_at(moved(share), log_dispersion) >=
                                   current - 1e-9)) share <- share / 2
    slopes <- slopes + share * step
    eta <- moved(0)
    around <- vapply(c(-0.01, 0, 0.01), \(shift) total_at(eta, log_dispersion + shift),
                     numeric(1))
    bend <- (around[1] - 2 * around[2] + around[3]) / 1e-4
    lean <- (around[3] - around[1]) / 0.02
    size_step <- if (bend < 0) -lean / bend else sign(lean) * 0.2
    size_step <- max(min(size_step, 0.7), -0.7)
    while (abs(size_step) > 1e-10 &&
           !isTRUE(total_at(eta, log_dispersion + size_step) >= around[2] - 1e-9)) {
      size_step <- size_step / 2
    }
    log_dispersion <- log_dispersion + size_step
    improved <- total_at(eta, log_dispersion)
    gained <- improved - current
    current <- improved
    if (abs(gained) < 1e-7 && abs(size_step) < 1e-4) {
      settled <- TRUE
      break
    }
  }
  list(coefficients = stats::setNames(slopes, colnames(design)),
       dispersion = exp(log_dispersion), settled = settled)
}

# The ratio of expected claims, paid to unpaid, with how steady the model was and how
# well it fits the shares that can be seen.
#' @importFrom purrr map
#' @importFrom tibble tibble
#' @noRd
estimate_claims_ratio <- function(described, reading, settings) {
  traits <- list_prescribing_traits()
  listed <- described[stats::complete.cases(described[traits$trait]), ]
  design <- build_prescribing_design(listed, traits)
  # A level nobody in it prescribes visibly has no estimate, so columns are centered on
  # nothing and only their steps are bounded by the tiny ridge in the fit.
  point <- fit_censored_claims(design, listed$claims_after, rep(1, nrow(listed)))
  set.seed(settings$random_seed)
  draws <- purrr::map(seq_len(settings$bootstrap_samples), \(sample_number) {
    one_fit <- fit_censored_claims(design, listed$claims_after,
                                   draw_doctor_weights(listed$npi), point)
    c(ratio = one_fit$coefficients[["paid Yes"]], settled = one_fit$settled,
      dispersion = one_fit$dispersion)
  })
  draws <- do.call(rbind, draws)
  steady <- draws[draws[, "settled"] == 1, , drop = FALSE]
  limits <- if (nrow(steady) > 0) exp(stats::quantile(
    steady[, "ratio"], c(0.025, 0.975), names = FALSE)) else c(NA_real_, NA_real_)
  expected <- exp(drop(design %*% point$coefficients))
  cutoffs <- c(11, 25, 50)
  by_model <- vapply(cutoffs, \(cutoff) mean(stats::pnbinom(
    cutoff - 1, size = point$dispersion, mu = expected, lower.tail = FALSE)), numeric(1))
  in_files <- vapply(cutoffs, \(cutoff) mean(listed$claims_after >= cutoff), numeric(1))
  share_settled <- mean(draws[, "settled"]) * point$settled
  tibble::tibble(
    reading = reading, ratio = exp(point$coefficients[["paid Yes"]]), low = limits[1],
    high = limits[2], dispersion = point$dispersion, share_settled = share_settled,
    model_11 = by_model[1], files_11 = in_files[1], model_25 = by_model[2],
    files_25 = in_files[2], model_50 = by_model[3], files_50 = in_files[3],
    verdict = judge_claims(share_settled, limits[1], limits[2],
                           max(abs(by_model - in_files))))
}

# The rule fixed in Addendum 8.
#' @noRd
judge_claims <- function(share_settled, low, high, widest_gap) {
  steady <- share_settled >= 0.95 && isTRUE(high / low <= 10)
  paste0(if (steady) "stable" else "unstable", ", ",
         if (widest_gap <= 0.02) "fits" else "poor fit")
}
