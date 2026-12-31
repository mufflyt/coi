# Odds of a first Myrbetriq payment by characteristic, from a logistic regression on the
# main analysis's rows with a term for each payment year. Each odds ratio is given twice:
# alone, and with every other characteristic in the model. Intervals resample doctors.
# The commonest level of a group is the one the others are compared with. Doctors with a
# missing trait are left out of every model that uses it.
#' @importFrom dplyr n_distinct
#' @importFrom purrr map pmap
#' @importFrom purrr list_rbind
#' @importFrom tibble tibble
#' @noRd
estimate_characteristics <- function(described, settings) {
  characteristics <- list_characteristics()
  all_years <- code_levels(described$comparison_id)
  columns <- purrr::pmap(characteristics, \(trait, characteristic, grouped)
    if (grouped) code_levels(described[[trait]]) else
      matrix(described[[trait]], dimnames = list(NULL, characteristic)))
  names(columns) <- characteristics$trait
  together <- do.call(cbind, unname(columns))
  colnames(together) <- unlist(purrr::map(names(columns), \(trait)
    paste(trait, colnames(columns[[trait]]), recycle0 = TRUE)))
  is_complete <- stats::complete.cases(together)
  fit_all <- \(doctor_weights) list(
    adjusted = fit_odds(all_years, together, described$paid, doctor_weights, is_complete),
    alone = unlist(purrr::map(names(columns), \(trait) {
      odds <- fit_odds(all_years, columns[[trait]], described$paid, doctor_weights,
                       stats::complete.cases(columns[[trait]]))
      stats::setNames(odds, paste(trait, colnames(columns[[trait]]), recycle0 = TRUE))
    })))
  estimated <- fit_all(rep(1, nrow(described)))
  set.seed(settings$random_seed)
  resampled <- purrr::map(seq_len(settings$bootstrap_samples), \(sample_number)
    fit_all(draw_doctor_weights(described$npi)))
  limits <- \(kind, column) stats::quantile(
    vapply(resampled, \(one_sample) one_sample[[kind]][[column]], numeric(1)),
    c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  paid <- described$paid
  year_weights <- match_payment_years(described)
  purrr::pmap(characteristics, \(trait, characteristic, grouped) {
    values <- described[[trait]]
    trait_levels <- if (grouped) sort_levels(values) else NA_character_
    purrr::map(trait_levels, \(level) {
      column <- paste(trait, if (grouped) level else characteristic)
      is_reference <- grouped && !column %in% names(estimated$adjusted)
      here <- if (grouped) values %in% level else rep(TRUE, length(values))
      share <- \(on_side) if (grouped) stats::weighted.mean(
        here[on_side & !is.na(values)], year_weights[on_side & !is.na(values)]) else
          NA_real_
      typical <- \(on_side) if (grouped) NA_real_ else
        2^weighted_median(values[on_side], year_weights[on_side])
      get_limits <- \(kind) if (is_reference) c(NA_real_, NA_real_) else
        limits(kind, column)
      tibble::tibble(
        characteristic = characteristic, level = level, is_reference = is_reference,
        paid_count = if (grouped) dplyr::n_distinct(described$npi[paid & here]) else NA,
        paid_share = share(paid),
        comparison_count = if (grouped)
          dplyr::n_distinct(described$npi[!paid & here]) else NA,
        comparison_share = share(!paid),
        paid_median = typical(paid), comparison_median = typical(!paid),
        odds_ratio = if (is_reference) 1 else estimated$adjusted[[column]],
        low = get_limits("adjusted")[1], high = get_limits("adjusted")[2],
        odds_ratio_alone = if (is_reference) 1 else estimated$alone[[column]],
        low_alone = get_limits("alone")[1], high_alone = get_limits("alone")[2])
    }) |> purrr::list_rbind()
  }) |> purrr::list_rbind()
}

# The levels in reading order, with district numbers read as numbers.
#' @noRd
sort_levels <- function(values) {
  found <- sort(unique(values[!is.na(values)]))
  roman <- suppressWarnings(as.integer(utils::as.roman(sub("^District ", "", found))))
  if (all(grepl("^District ", found))) found[order(roman)] else found
}

# A 0 or 1 column for each level but the commonest. Missing stays missing.
#' @noRd
code_levels <- function(values) {
  trait_levels <- sort_levels(values)
  commonest <- trait_levels[which.max(tabulate(match(values, trait_levels),
                                               length(trait_levels)))]
  others <- setdiff(trait_levels, commonest)
  coded <- vapply(others, \(level) as.numeric(values == level), numeric(length(values)))
  matrix(as.numeric(unlist(coded)), nrow = length(values), ncol = length(others),
         dimnames = list(NULL, others))
}

#' @noRd
fit_odds <- function(all_years, trait_columns, paid, doctor_weights, is_complete) {
  used <- is_complete & doctor_weights > 0
  design <- cbind(1, all_years, trait_columns)[used, , drop = FALSE]
  fitted_model <- suppressWarnings(stats::glm.fit(
    design, as.numeric(paid[used]), doctor_weights[used],
    family = stats::quasibinomial()))
  exp(utils::tail(fitted_model$coefficients, ncol(trait_columns)))
}

# Comparison rows carry the paid doctors' mix of payment years, as in Table 1.
#' @noRd
match_payment_years <- function(described) {
  paid_in_year <- stats::ave(as.numeric(described$paid), described$comparison_id, FUN = sum)
  unpaid_in_year <- stats::ave(as.numeric(!described$paid), described$comparison_id,
                               FUN = sum)
  ifelse(described$paid, 1, paid_in_year / unpaid_in_year)
}

# Groups of 1 to 10 doctors, with another one so the total can't give them away. The
# count of missing doctors is part of the same total. An odds ratio resting on a group
# of 1 to 10 goes too.
#' @importFrom dplyr filter mutate
#' @importFrom purrr list_rbind map
#' @noRd
hide_characteristics <- function(odds, missing) {
  traits <- list_characteristics()
  purrr::map(unique(odds$characteristic), \(one) {
    rows <- dplyr::filter(odds, .data$characteristic == one)
    if (anyNA(rows$paid_count)) {
      return(dplyr::mutate(rows, paid_count = NA_character_,
                           comparison_count = NA_character_))
    }
    trait <- traits$trait[match(one, traits$characteristic)]
    unlisted <- missing[missing$trait == trait, ]
    hide_side <- \(counts, side) {
      n_missing <- if (nrow(unlisted) == 1) unlisted[[side]] else 0
      hide_partition(c(counts, n_missing))[seq_along(counts)]
    }
    small <- \(counts) counts >= 1 & counts <= 10
    paid_shown <- hide_side(rows$paid_count, "paid")
    comparison_shown <- hide_side(rows$comparison_count, "comparison")
    gone <- paid_shown == "hidden" | comparison_shown == "hidden"
    few <- small(rows$paid_count) | small(rows$comparison_count) | rows$paid_count == 0
    keep <- \(numbers, dropped) ifelse(dropped, NA_real_, numbers)
    dplyr::mutate(rows,
      paid_share = keep(.data$paid_share, gone),
      comparison_share = keep(.data$comparison_share, gone),
      paid_count = paid_shown, comparison_count = comparison_shown,
      dplyr::across(c("odds_ratio", "low", "high", "odds_ratio_alone", "low_alone",
                      "high_alone"), \(numbers) keep(numbers, few)))
  }) |> purrr::list_rbind()
}

# The missing counts, with a small one in words.
#' @noRd
hide_missing_traits <- function(missing) {
  hide_small_counts(missing, c("paid", "comparison"))
}
