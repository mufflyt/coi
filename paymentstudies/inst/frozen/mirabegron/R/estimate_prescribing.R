# Addendum 8, part 1. One logistic regression of a yes or no outcome on a payment for
# Myrbetriq and the doctor's traits, with a term for each payment year. An association.

# One column for each trait but its reference level. "No" is the reference where there is
# one, and the commonest level elsewhere. The payment comes right after the years.
#' @importFrom purrr pmap
#' @noRd
build_prescribing_design <- function(described, traits) {
  described$paid <- ifelse(described$paid, "Yes", "No")
  columns <- purrr::pmap(traits, \(trait, characteristic, grouped) {
    values <- described[[trait]]
    coded <- if (!grouped) matrix(values, dimnames = list(NULL, "")) else
      if (all(values %in% c("Yes", "No")))
        matrix(as.numeric(values == "Yes"), dimnames = list(NULL, "Yes")) else
          code_levels(values)
    colnames(coded) <- paste(trait, colnames(coded), recycle0 = TRUE)
    coded
  })
  design <- do.call(cbind, c(list(intercept = 1, code_levels(described$comparison_id)),
                             columns))
  varies <- apply(design, 2, \(values) length(unique(values)) > 1)
  design[, varies | colnames(design) == "intercept", drop = FALSE]
}

# Coefficients, and the average chance for the paid doctors with and without the payment.
#' @noRd
fit_prescribing <- function(design, outcome, is_paid, doctor_weights, start = NULL) {
  used <- doctor_weights > 0
  fitted_model <- suppressWarnings(stats::glm.fit(
    design[used, , drop = FALSE], as.numeric(outcome[used]), doctor_weights[used],
    family = stats::quasibinomial(), start = start))
  slopes <- fitted_model$coefficients
  slopes[is.na(slopes)] <- 0
  among_paid <- design[is_paid, , drop = FALSE]
  chance_with <- \(payment) {
    among_paid[, "paid Yes"] <- payment
    stats::weighted.mean(stats::plogis(drop(among_paid %*% slopes)),
                         doctor_weights[is_paid])
  }
  list(slopes = slopes, chance_paid = chance_with(1), chance_unpaid = chance_with(0))
}

#' @importFrom dplyr n_distinct
#' @importFrom purrr list_rbind map pmap
#' @importFrom tibble tibble
#' @noRd
estimate_prescribing <- function(described, outcome_column, settings,
                                 traits = list_prescribing_traits()) {
  listed <- described[stats::complete.cases(described[traits$trait]), ]
  design <- build_prescribing_design(listed, traits)
  outcome <- listed[[outcome_column]]
  point <- fit_prescribing(design, outcome, listed$paid, rep(1, nrow(listed)))
  summarize_fit <- \(one_fit) c(
    one_fit$slopes, chance_paid = one_fit$chance_paid,
    chance_unpaid = one_fit$chance_unpaid,
    difference = one_fit$chance_paid - one_fit$chance_unpaid,
    chance_ratio = one_fit$chance_paid / one_fit$chance_unpaid)
  estimated <- summarize_fit(point)
  set.seed(settings$random_seed)
  draws <- vapply(seq_len(settings$bootstrap_samples), \(sample_number)
    summarize_fit(fit_prescribing(design, outcome, listed$paid,
                                  draw_doctor_weights(listed$npi), point$slopes)),
    numeric(length(estimated)))
  limits <- apply(draws, 1, stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE,
                  names = FALSE)
  limit_of <- \(column, side) if (column %in% colnames(limits))
    limits[side, column] else NA_real_
  listed$paid_group <- ifelse(listed$paid, "Yes", "No")
  rows <- purrr::pmap(traits, \(trait, characteristic, grouped) {
    values <- if (trait == "paid") listed$paid_group else listed[[trait]]
    levels_shown <- if (!grouped) "" else if (all(values %in% c("Yes", "No")))
      c("Yes", "No") else sort_levels(values)
    purrr::map(levels_shown, \(level) {
      column <- paste(trait, level)
      here <- if (grouped) values == level else rep(TRUE, length(values))
      is_reference <- !column %in% names(estimated)
      tibble::tibble(
        characteristic = characteristic, level = if (grouped) level else NA_character_,
        is_reference = is_reference,
        doctors = if (grouped) dplyr::n_distinct(listed$npi[here]) else NA_integer_,
        doctors_with = if (grouped) dplyr::n_distinct(listed$npi[here & outcome]) else
          NA_integer_,
        percent = if (grouped) 100 * mean(outcome[here]) else NA_real_,
        odds_ratio = if (is_reference) 1 else exp(estimated[[column]]),
        low = exp(limit_of(column, 1)), high = exp(limit_of(column, 2)))
    }) |> purrr::list_rbind()
  }) |> purrr::list_rbind()
  payment <- tibble::tibble(
    paid_doctors = dplyr::n_distinct(listed$npi[listed$paid]),
    comparison_doctors = dplyr::n_distinct(listed$npi[!listed$paid]),
    paid_percent = 100 * mean(outcome[listed$paid]),
    comparison_percent = 100 * mean(outcome[!listed$paid]),
    odds_ratio = exp(estimated[["paid Yes"]]), low = exp(limit_of("paid Yes", 1)),
    high = exp(limit_of("paid Yes", 2)))
  for (measure in c("chance_paid", "chance_unpaid", "difference", "chance_ratio")) {
    payment[[measure]] <- estimated[[measure]]
    payment[[paste0(measure, "_low")]] <- limit_of(measure, 1)
    payment[[paste0(measure, "_high")]] <- limit_of(measure, 2)
  }
  list(traits = rows, payment = payment)
}

# The payment row again under the addendum's seven versions, for both readings. When
# doctors were left out for a missing trait, only a rounded group size is given.
#' @importFrom dplyr filter mutate
#' @importFrom purrr imap list_rbind map
#' @noRd
estimate_payment_versions <- function(records, districts, settings, verbose) {
  main_years <- yearly_comparisons(settings$payment_years)
  described <- describe_prescribing(records, main_years, districts, settings)
  traits <- list_prescribing_traits()
  without <- \(dropped) traits[!traits$trait %in% dropped, ]
  own_group <- \(values) ifelse(is.na(values), "Not listed", values)
  with_history <- add_history(described, records) |>
    dplyr::mutate(
      seen_two_before = ifelse(.data$seen_two_before > 0, "Yes", "No"),
      doublings_two_before = two_years_before(records, .data$npi, .data$comparison_id))
  more_traits <- rbind(traits, data.frame(
    trait = c("seen_two_before", "doublings_two_before"),
    characteristic = c("Two years before", "Claims two years before"),
    grouped = c(TRUE, FALSE)))
  versions <- list(
    "1 The plot's model" = list(described, traits),
    "2 Payment year only" = list(described, traits[traits$trait == "paid", ]),
    "3 Unlisted gender and district as groups, nobody left out" = list(
      dplyr::mutate(described, gender = own_group(.data$gender),
                    district = own_group(.data$district)), traits),
    "4 Also the claims two years before" = list(with_history, more_traits),
    "5 Only doctors with a hidden count the year before" = list(
      dplyr::filter(described, .data$claims_before == 0),
      without(c("seen_before", "claims_doublings"))),
    "6 Only doctors with 11 or more claims the year before" = list(
      dplyr::filter(described, .data$claims_before > 0), without("seen_before")),
    "7 One year earlier, before any payment" = list(
      describe_prescribing(records, shift_to_earlier(main_years), districts, settings),
      traits))
  purrr::imap(versions, \(version_parts, version) {
    log_step(verbose, "Prescribing more, version ", version)
    needed <- unique(c("gender", "district", version_parts[[2]]$trait))
    rows <- version_parts[[1]]
    rows <- rows[stats::complete.cases(rows[needed]), ]
    purrr::map(c("more", "at_least_11"), \(outcome_column) {
      payment <- estimate_prescribing(rows, outcome_column, settings,
                                      version_parts[[2]])$payment
      if (!grepl("nobody left out", version)) {
        payment$paid_doctors <- paste("about", round(payment$paid_doctors, -1))
        payment$comparison_doctors <- paste("about",
                                            round(payment$comparison_doctors, -1))
      } else {
        payment$paid_doctors <- as.character(payment$paid_doctors)
        payment$comparison_doctors <- as.character(payment$comparison_doctors)
      }
      dplyr::mutate(payment, version = version, .before = 1,
        outcome = if (outcome_column == "more") "More than the year before" else
          "At least 11 claims")
    }) |> purrr::list_rbind()
  }) |> purrr::list_rbind()
}

#' @noRd
two_years_before <- function(records, npi, comparison_id) {
  yearly <- records$doctor_years
  claims <- yearly$myrbetriq_claims[match(
    paste(npi, as.integer(comparison_id) - 2),
    paste(yearly$npi, yearly$service_year))]
  ifelse(claims > 0, log2(claims / 11), 0)
}

# A trait's groups of 1 to 10 doctors are hidden with another one. A percentage or odds
# ratio goes too when 10 or fewer doctors did, or didn't, prescribe more.
#' @importFrom dplyr mutate select
#' @importFrom purrr list_rbind map
#' @noRd
hide_traits <- function(traits, missing_doctors) {
  purrr::map(unique(traits$characteristic), \(one) {
    rows <- traits[traits$characteristic == one, ]
    if (anyNA(rows$doctors)) {
      return(dplyr::select(dplyr::mutate(rows, doctors = NA_character_), -"doctors_with"))
    }
    left_out <- if (one %in% names(missing_doctors)) missing_doctors[[one]] else 0
    shown <- hide_partition(c(rows$doctors, left_out))[seq_len(nrow(rows))]
    few <- \(counts) counts >= 1 & counts <= 10
    gone <- shown == "hidden" | few(rows$doctors_with) |
      few(rows$doctors - rows$doctors_with) | rows$doctors_with == 0
    keep <- \(numbers) ifelse(gone, NA_real_, numbers)
    dplyr::mutate(rows, doctors = shown, percent = round(keep(.data$percent), 1),
                  odds_ratio = keep(.data$odds_ratio), low = keep(.data$low),
                  high = keep(.data$high)) |>
      dplyr::select(-"doctors_with")
  }) |> purrr::list_rbind()
}

# A percentage that stands for 1 to 10 doctors is hidden.
#' @importFrom dplyr mutate
#' @noRd
hide_version_shares <- function(versions) {
  hide <- \(percent, doctors) {
    size <- as.numeric(sub("about ", "", doctors))
    counted <- percent / 100 * size
    ifelse(counted < 11 | size - counted < 11, NA_real_, round(percent, 1))
  }
  dplyr::mutate(versions,
                paid_percent = hide(.data$paid_percent, .data$paid_doctors),
                comparison_percent = hide(.data$comparison_percent,
                                          .data$comparison_doctors))
}
