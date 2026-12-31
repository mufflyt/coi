# The protocol's two models for one class and one kind of payment: logistic for any
# visible claim of a promoted drug, and linear, with robust limits, for promoted
# drugs' share of the class. Cross-sectional, so neither says what came first.
#' @importFrom dplyr mutate
#' @importFrom tibble tibble
#' @noRd
compare_paid_unpaid <- function(doctors, promoted, smallest_subgroup = 50) {
  paid <- doctors$paid
  prescribes <- doctors$promoted_claims > 0
  in_class <- doctors$class_claims > 0
  share <- ifelse(in_class, doctors$promoted_claims / doctors$class_claims, NA_real_)
  row <- tibble::tibble(
    paid_doctors = sum(paid), unpaid_doctors = sum(!paid),
    paid_prescribers = sum(prescribes & paid),
    unpaid_prescribers = sum(prescribes & !paid),
    paid_share = mean(prescribes[paid]), unpaid_share = mean(prescribes[!paid]),
    odds_ratio = NA_real_, odds_low = NA_real_, odds_high = NA_real_, odds_p = NA_real_,
    paid_class_doctors = sum(in_class & paid), unpaid_class_doctors = sum(in_class & !paid),
    paid_mean_share = mean(share[in_class & paid]),
    unpaid_mean_share = mean(share[in_class & !paid]),
    share_difference = NA_real_, share_low = NA_real_, share_high = NA_real_,
    share_p = NA_real_, note = "")
  if (!promoted) return(dplyr::mutate(row, note = "No payment named a listed drug"))
  if (min(row$paid_doctors, row$unpaid_doctors) < smallest_subgroup) {
    return(dplyr::mutate(row, note = "Too few doctors on one side"))
  }
  notes <- character()
  z_value <- stats::qnorm(0.975)
  if (min(row$paid_prescribers, row$unpaid_prescribers) == 0) {
    if (any(prescribes)) notes <- "No visible claims for a promoted drug on one side"
  } else {
    design <- build_protocol_design(doctors)
    fitted_model <- suppressWarnings(stats::glm.fit(design, as.numeric(prescribes),
                                                    family = stats::binomial()))
    spread <- sqrt(diag(chol2inv(fitted_model$qr$qr[seq_len(fitted_model$rank),
      seq_len(fitted_model$rank), drop = FALSE])))[
        match(2, fitted_model$qr$pivot[seq_len(fitted_model$rank)])]
    log_odds <- fitted_model$coefficients[[2]]
    row <- dplyr::mutate(row, odds_ratio = exp(log_odds),
      odds_low = exp(log_odds - z_value * spread),
      odds_high = exp(log_odds + z_value * spread),
      odds_p = 2 * stats::pnorm(-abs(log_odds / spread)))
  }
  if (min(row$paid_class_doctors, row$unpaid_class_doctors) < smallest_subgroup) {
    notes <- c(notes, "Too few doctors with claims in the class for the share")
  } else if (length(unique(share[in_class])) == 1) {
    notes <- c(notes, if (share[in_class][1] == 1)
      "Promoted drugs are the whole class, so the share can't differ" else
        "No visible claims for a promoted drug")
  } else {
    class_doctors <- doctors[in_class, ]
    design <- cbind(build_protocol_design(class_doctors),
                    log_class_claims = log1p(class_doctors$class_claims))
    slope <- robust_slope(design, share[in_class])
    row <- dplyr::mutate(row, share_difference = slope[["estimate"]],
      share_low = slope[["estimate"]] - z_value * slope[["spread"]],
      share_high = slope[["estimate"]] + z_value * slope[["spread"]],
      share_p = 2 * stats::pnorm(-abs(slope[["estimate"]] / slope[["spread"]])))
  }
  dplyr::mutate(row, note = paste(notes, collapse = ". "))
}

# Intercept, then paid, then the factors. A factor that never varies is dropped.
#' @noRd
build_protocol_design <- function(doctors) {
  indicators <- lapply(doctors[c("gender", "subspecialty", "district")], \(trait) {
    trait_levels <- sort(unique(trait))[-1]
    vapply(trait_levels, \(trait_level) as.numeric(trait == trait_level),
           numeric(length(trait)))
  })
  do.call(cbind, c(list(intercept = 1, paid = as.numeric(doctors$paid)),
                   unname(indicators),
                   list(log_total_claims = doctors$log_total_claims)))
}

# The paid column's slope with a spread that allows unequal scatter (HC1).
#' @noRd
robust_slope <- function(design, outcome) {
  fitted_model <- stats::lm.fit(design, outcome)
  kept <- fitted_model$qr$pivot[seq_len(fitted_model$rank)]
  used <- design[, kept, drop = FALSE]
  bread <- chol2inv(qr.R(fitted_model$qr)[seq_along(kept), seq_along(kept), drop = FALSE])
  scatter <- crossprod(used * fitted_model$residuals)
  spread <- sqrt(diag(bread %*% scatter %*% bread) * nrow(design) /
                   (nrow(design) - length(kept)))
  c(estimate = fitted_model$coefficients[[2]], spread = spread[match(2, kept)])
}

# Every class with each kind of payment, and Holm over the eight classes for each
# kind of payment and each outcome.
#' @importFrom dplyr filter mutate
#' @importFrom purrr imap list_rbind map
#' @noRd
estimate_protocol <- function(protocol_records, smallest_subgroup) {
  every_class <- unique(protocol_records$class)
  purrr::imap(c("Any payment" = "paid_any", "Payment naming a drug of the class" =
                  "paid_class"), \(paid_column, payment) {
    compared <- purrr::map(every_class, \(class_name) {
      doctors <- dplyr::filter(protocol_records, .data$class == class_name)
      doctors$paid <- doctors[[paid_column]]
      compare_paid_unpaid(doctors, doctors$n_promoted[1] > 0, smallest_subgroup) |>
        dplyr::mutate(payment = payment, class = tidy_class_name(class_name), .before = 1)
    }) |> purrr::list_rbind()
    dplyr::mutate(compared,
      odds_p_holm = holm_correct(.data$odds_p, length(every_class)), .after = "odds_p") |>
      dplyr::mutate(share_p_holm = holm_correct(.data$share_p, length(every_class)),
                    .after = "share_p")
  }) |> purrr::list_rbind()
}

#' @noRd
tidy_class_name <- function(class_name) {
  stringr::str_replace_all(sub("^class_", "", class_name), "_", " ")
}

# A cell of 1 to 10 doctors is hidden, with everything that would give it away.
#' @importFrom dplyr across any_of mutate
#' @noRd
hide_protocol_cells <- function(compared) {
  too_few <- \(count) count >= 1 & count <= 10
  blank <- \(table, hidden, columns) dplyr::mutate(table, dplyr::across(
    dplyr::any_of(columns), \(values) ifelse(hidden, NA_real_, values)))
  few_prescribers <- too_few(compared$paid_prescribers) |
    too_few(compared$unpaid_prescribers)
  few_in_class <- too_few(compared$paid_class_doctors) |
    too_few(compared$unpaid_class_doctors)
  compared |>
    blank(few_prescribers, c("paid_share", "unpaid_share", "odds_ratio", "odds_low",
                             "odds_high", "odds_p", "odds_p_holm")) |>
    blank(few_in_class, c("paid_mean_share", "unpaid_mean_share", "share_difference",
                          "share_low", "share_high", "share_p", "share_p_holm")) |>
    hide_small_counts(c("paid_doctors", "unpaid_doctors", "paid_prescribers",
                        "unpaid_prescribers", "paid_class_doctors",
                        "unpaid_class_doctors"))
}
