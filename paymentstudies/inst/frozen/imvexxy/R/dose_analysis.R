# Everything in Addendum 3 for both groups of doctors and both doses.
#' @importFrom dplyr mutate
#' @importFrom purrr imap list_rbind map
#' @noRd
estimate_dose_response <- function(records, main_stack, bands_path, settings,
                                   smallest_subgroup, verbose) {
  # Only payment years with two readable years before them, so that "none visible
  # before" is something the files could have shown. For mirabegron, all of them.
  settings$payment_years <- settings$trend_years
  main_stack <- main_stack[main_stack$comparison_id %in% settings$trend_years, ]
  prepared <- list(records = records, main_stack = main_stack)
  everyone <- gather_dose_doctors(main_stack, records, settings)
  if (nrow(keep_new_starters(everyone)) < smallest_subgroup) return(NULL)
  log_step(verbose, "Doctors with under $1 for the drug, counted as $1: ",
           hide_small_counts(data.frame(count = sum(everyone$dollars < 1)), "count")$count)
  groups <- stats::setNames(list(keep_new_starters(everyone), everyone),
                            dose_group_names())
  claims_stack <- add_history(stack_comparisons(
    prepared$records, yearly_comparisons(settings$payment_years), settings,
    measure = \(doctor_years) doctor_years$drug_claims), prepared$records)
  share_stack <- add_history(prepared$main_stack, prepared$records)
  outcome_stacks <- list("Claims, hidden counts as 0" = claims_stack,
                         "At least 11 claims" = share_stack)
  stacks <- stats::setNames(list(purrr::map(outcome_stacks, keep_new_starters),
                                 outcome_stacks), dose_group_names())
  doses <- list(
    Dollars = list(column = "log_dollars",
                   band = \(doctors) band_dollars(
                     doctors$dollars, bands_path, settings$dollar_bands_joined_above)),
    Payments = list(column = "log_payments",
                    band = \(doctors) band_payments(doctors$n_payments)))
  parts <- purrr::imap(doses, \(dose, dose_name) {
    # The lead group decides which bands are joined, and both groups use them.
    joined <- join_small_bands(dose$band(groups[[1]]), smallest_subgroup)
    purrr::imap(groups, \(doctors, group_name) {
      log_step(verbose, dose_name, ", ", group_name)
      band <- unname(joined[as.character(dose$band(doctors))])
      label <- \(rows) dplyr::mutate(rows, dose = dose_name, group = group_name,
                                     .before = 1)
      list(slopes = label(estimate_dose_group(doctors, dose$column, settings,
                                              group_name == dose_group_names()[1])),
           bands = label(compare_bands(doctors, band, settings)),
           unpaid = label(compare_bands_with_unpaid(
             stacks[[group_name]], doctors, band, settings, smallest_subgroup, FALSE)))
    })
  })
  gather <- \(part) purrr::map(parts, \(by_group) purrr::map(by_group, part) |>
                                 purrr::list_rbind()) |> purrr::list_rbind()
  list(slopes = gather("slopes"), bands = gather("bands"), unpaid = gather("unpaid"))
}

# The number of doctors with $100 or less is hidden when it would show that 1 to 10
# doctors had more.
#' @importFrom dplyr mutate if_else
#' @noRd
hide_dose_counts <- function(slopes) {
  slopes |>
    dplyr::mutate(left_out = max(.data$doctors) - .data$doctors,
                  .by = c("dose", "group")) |>
    dplyr::mutate(doctors = dplyr::if_else(
      .data$doctors <= 10 | (.data$left_out >= 1 & .data$left_out <= 10),
      "hidden", as.character(.data$doctors)), left_out = NULL)
}

# Hides small shares and counts within each group's own set of bands.
#' @importFrom purrr list_rbind map
#' @noRd
hide_dose_bands <- function(bands) {
  sets <- split(bands, paste(bands$dose, bands$group))
  purrr::map(sets, hide_band_shares) |>
    purrr::list_rbind() |>
    hide_small_counts("doctors")
}

# One row for each newly paid doctor in Addendum 3: dollars about the drug and payments
# in the calendar year of the first one, and claims before and after. Doctors
# come from the main analysis and must also have been active two years before.
#' @importFrom dplyr coalesce filter inner_join left_join mutate select
#' @noRd
gather_dose_doctors <- function(main_stack, records, settings) {
  paid_rows <- main_stack[main_stack$paid, setdiff(names(main_stack),
                                                   c("before", "after", "change"))]
  first_months <- find_first_payments(records$payment_months, "n_drug",
                                      settings$clean_months) |>
    dplyr::select("npi", "first_payment_month")
  claims_in <- \(n_after, suffix) {
    yearly <- records$doctor_years
    claims <- data.frame(
      npi = yearly$npi, comparison_id = as.character(yearly$service_year - n_after),
      drug = yearly$drug_claims,
      other_class = yearly$class_claims -
        if (settings$drug_in_class) yearly$drug_claims else 0,
      control = yearly$control_claims)
    names(claims)[3:5] <- paste0(names(claims)[3:5], suffix)
    claims
  }
  paid_next_year <- records$payment_details |>
    dplyr::filter(.data$n_payments > 0) |>
    dplyr::mutate(comparison_id = as.character(.data$payment_year - 1),
                  paid_again = TRUE) |>
    dplyr::select("npi", "comparison_id", "paid_again")
  add_history(paid_rows, records) |>
    dplyr::inner_join(first_months, by = "npi", relationship = "one-to-one") |>
    dplyr::inner_join(
      dplyr::mutate(records$payment_details,
                    comparison_id = as.character(.data$payment_year)) |>
        dplyr::select("npi", "comparison_id", "n_payments", "dollars"),
      by = c("npi", "comparison_id"), relationship = "one-to-one") |>
    dplyr::inner_join(claims_in(1, "_after"), by = c("npi", "comparison_id")) |>
    dplyr::inner_join(claims_in(-1, "_one_before"), by = c("npi", "comparison_id")) |>
    dplyr::inner_join(claims_in(-2, "_two_before"), by = c("npi", "comparison_id")) |>
    dplyr::left_join(paid_next_year, by = c("npi", "comparison_id")) |>
    dplyr::mutate(paid_again = dplyr::coalesce(.data$paid_again, FALSE),
                  log_dollars = log2(pmax(.data$dollars, 1)),
                  log_payments = log2(.data$n_payments))
}

# What followed, in Addendum 3: claims with hidden counts read as 0 and as 10, and
# the shares at or above three cutoffs, which hidden counts can't touch.
#' @noRd
claims_outcomes <- function(claims) {
  cbind("Claims, hidden counts as 0" = claims,
        "Claims, hidden counts as 10" = ifelse(claims == 0, 10, claims),
        "At least 11 claims" = as.numeric(claims > 0),
        "At least 25 claims" = as.numeric(claims >= 25),
        "At least 50 claims" = as.numeric(claims >= 50))
}

# Every slope of Addendum 3 for one group of doctors and one dose.
#' @importFrom dplyr bind_rows mutate select
#' @noRd
estimate_dose_group <- function(doctors, dose_column, settings, lead_group) {
  claims <- doctors$drug_after
  label <- \(rows, part) dplyr::mutate(rows, part = part, .before = 1)
  main <- estimate_slopes(doctors, dose_column, claims_outcomes(claims), settings,
                          hidden = claims == 0, visible = claims)
  dose <- doctors[[dose_column]]
  bending <- doctors
  bending$squared_dose <- (dose - mean(dose))^2
  bend <- estimate_slopes(
    bending, "squared_dose", claims_outcomes(claims)[, c(1, 3)], settings,
    extra = cbind(dose = dose))
  other_drug <- \(drug, title) estimate_slopes(
    doctors, dose_column,
    matrix(doctors[[paste0(drug, "_after")]], dimnames = list(NULL, title)), settings,
    extra = cbind(log_before = log1p(doctors[[paste0(drug, "_one_before")]])))
  small <- doctors[doctors$dollars <= 100, ]
  without_history <- dplyr::select(doctors, -dplyr::all_of(history_columns()))
  dplyr::bind_rows(
    label(main, "For each doubling"),
    label(bend, "Bending, squared term"),
    if (!lead_group) label(estimate_slopes(
      without_history, dose_column,
      claims_outcomes(doctors$drug_one_before) -
        claims_outcomes(doctors$drug_two_before), settings),
      "Check: earlier trend"),
    label(other_drug("control", paste(settings$labels$control, "claims")),
          "Check: other drugs"),
    if (settings$has_class) label(other_drug("other_class", paste(
      "Other", settings$labels$class, "claims")), "Check: other drugs"),
    label(estimate_slopes(small, dose_column, claims_outcomes(small$drug_after),
                          settings), "Check: $100 or less"))
}

# Dollar bands from categories.csv of Docs for Dollars, by its rule: more than the
# start, up to the end. Its bands above $100 are joined, because nearly all
# payments about one drug are meals. determine_cat.R, the script that used the file,
# looked for a variable called "top" that it never set, so only its rule is reused.
#' @importFrom readr read_csv
#' @noRd
band_dollars <- function(dollars, bands_path, joined_above = 100) {
  bands <- readr::read_csv(bands_path, show_col_types = FALSE)
  ends <- bands$end[bands$end <= joined_above]
  labels <- c(paste0("$", ends[1], " or less"),
              paste0("more than $", ends[-length(ends)], " to $", ends[-1]),
              paste0("more than $", joined_above))
  cut(dollars, c(-Inf, ends, Inf), labels = labels)
}

#' @noRd
band_payments <- function(n_payments) {
  cut(n_payments, c(-Inf, 1, 2, Inf), labels = c("one", "two", "three or more"))
}

# Joins a group with too few doctors to the one below it, from the top down. The
# lowest takes in the one above it instead. Returns the group for each old name.
#' @noRd
join_small_bands <- function(doses, smallest_subgroup) {
  counts <- table(doses)
  groups <- as.list(names(counts))
  sizes <- as.numeric(counts)
  while (length(groups) > 1 && any(sizes < smallest_subgroup)) {
    small <- max(which(sizes < smallest_subgroup))
    into <- if (small == 1) 1 else small - 1
    groups[[into]] <- c(groups[[into]], groups[[into + 1]])
    sizes[into] <- sizes[into] + sizes[into + 1]
    groups <- groups[-(into + 1)]
    sizes <- sizes[-(into + 1)]
  }
  joined_names <- vapply(groups, paste, character(1), collapse = ", or ")
  factor(rep(joined_names, lengths(groups)), levels = joined_names) |>
    stats::setNames(unlist(groups))
}

# Each band of dollars or payments, for one group of doctors: what each did, and
# how far it lies from the lowest band with the other factors held constant.
#' @importFrom tibble as_tibble
#' @noRd
compare_bands <- function(doctors, band, settings) {
  outcomes <- claims_outcomes(doctors$drug_after)[, 1:3]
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
  draws <- sample_doctors(doctors$npi, settings$bootstrap_samples,
                          \(doctor_weights) as.numeric(gaps_with(doctor_weights)))
  limits <- apply(draws, 1, stats::quantile,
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

# The dose question of Addendum 3 as one weighted regression among paid doctors.
# The slope of an outcome on the dose, given the other factors, is the outcome's
# product with the part of the dose those factors don't explain. That also gives
# the widest limits exactly: a hidden count is set to 0 or 10, whichever moves the
# slope further.
# With nothing left of the dose, as when everyone got the same amount, there is no
# slope: dividing would turn rounding error into a huge number. Then every doctor's
# part is NA. The limit is the one lm() uses for a factor that repeats the others.
#' @noRd
unexplained_dose <- function(dose, design, doctor_weights) {
  drawn <- doctor_weights > 0
  left_over <- numeric(length(dose))
  left_over[drawn] <- stats::lm.wfit(design[drawn, , drop = FALSE], dose[drawn],
                                     doctor_weights[drawn])$residuals
  nothing_left <- sum(doctor_weights * left_over^2) <=
    1e-7^2 * sum(doctor_weights * dose^2)
  if (nothing_left) return(rep(NA_real_, length(dose)))
  left_over
}

# outcomes holds one column for each outcome. hidden marks the doctors whose claims
# are hidden, and visible holds the claims with 0 for them.
#' @noRd
slope_of <- function(left_over, doctor_weights, outcomes, hidden = NULL,
                     visible = NULL, largest_hidden = 10) {
  pull <- doctor_weights * left_over
  spread <- sum(pull * left_over)
  slopes <- drop(pull %*% outcomes) / spread
  if (is.null(hidden)) return(slopes)
  from_visible <- sum(pull * visible)
  c(slopes,
    lowest = (from_visible + largest_hidden * sum(pmin(pull[hidden], 0))) / spread,
    highest = (from_visible + largest_hidden * sum(pmax(pull[hidden], 0))) / spread)
}

# Factors held constant: the plan's five, the month of the first payment and, when
# the doctors carry them, their earlier claims for the drug.
#' @noRd
build_dose_design <- function(doctors, extra = NULL) {
  design <- cbind(build_design(doctors), first_month = doctors$first_payment_month)
  if (!is.null(extra)) design <- cbind(design, extra)
  design
}

# Slopes with percentile intervals. The widest limits get the lower end of the
# lowest slope and the upper end of the highest. There is no interval when more than
# 1 in 20 draws have no slope, because it would describe only the other draws.
#' @importFrom tibble tibble
#' @noRd
estimate_slopes <- function(doctors, dose_column, outcomes, settings, hidden = NULL,
                            visible = NULL, extra = NULL) {
  set.seed(settings$random_seed)
  design <- build_dose_design(doctors, extra)
  dose <- doctors[[dose_column]]
  slopes_with <- \(doctor_weights) slope_of(
    unexplained_dose(dose, design, doctor_weights), doctor_weights, outcomes, hidden,
    visible)
  point <- slopes_with(rep(1, nrow(doctors)))
  draws <- sample_doctors(doctors$npi, settings$bootstrap_samples, slopes_with)
  rownames(draws) <- names(point)
  limits <- apply(draws, 1, stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE,
                  names = FALSE)
  limits[, is.na(point) | rowMeans(is.na(draws)) > 0.05] <- NA_real_
  rows <- tibble::tibble(outcome = names(point), doctors = nrow(doctors),
                         estimate = unname(point), low = limits[1, ],
                         high = limits[2, ])
  if (is.null(hidden)) return(rows)
  widest <- rows[rows$outcome == "lowest", ]
  widest$outcome <- "Claims, widest limits for hidden counts"
  widest$estimate <- NA_real_
  widest$lowest_estimate <- unname(point["lowest"])
  widest$highest_estimate <- unname(point["highest"])
  widest$high <- rows$high[rows$outcome == "highest"]
  dplyr::bind_rows(rows[!rows$outcome %in% c("lowest", "highest"), ], widest)
}

# The reading rule of Addendum 3, fixed before it ran, applied to the dollar dose.
#' @importFrom assertthat assert_that
#' @importFrom dplyr filter
#' @importFrom tibble tibble
#' @noRd
read_dose_answer <- function(slopes, bands, control_label) {
  row_for <- \(wanted_group, wanted_part, wanted_outcome) {
    found <- dplyr::filter(slopes, .data$dose == "Dollars",
                           .data$group == wanted_group, .data$part == wanted_part,
                           .data$outcome == wanted_outcome)
    assertthat::assert_that(nrow(found) == 1, msg = paste(
      "Not one row for", wanted_group, wanted_part, wanted_outcome))
    found
  }
  lead_name <- dose_group_names()[1]
  lead <- row_for(lead_name, "For each doubling", "Claims, hidden counts as 0")
  as_ten <- row_for(lead_name, "For each doubling", "Claims, hidden counts as 10")
  eleven <- row_for(lead_name, "For each doubling", "At least 11 claims")
  widest <- row_for(lead_name, "For each doubling",
                    "Claims, widest limits for hidden counts")
  trend <- row_for(dose_group_names()[2], "Check: earlier trend",
                   "Claims, hidden counts as 0")
  control <- row_for(lead_name, "Check: other drugs", paste(control_label, "claims"))
  steps <- dplyr::filter(bands, .data$dose == "Dollars", .data$group == lead_name)
  holds <- c(
    lead$low > 0, as_ten$estimate > 0 && eleven$estimate > 0,
    nrow(steps) > 1 && all(diff(steps$more_claims_hidden_0) > 0),
    trend$low <= 0 && control$low <= 0)
  holds <- !is.na(holds) & holds
  answer <- if (is.na(lead$low))
    "can't be estimated, because the dollar amounts differ too little" else
      if (all(holds)) "consistent with a dose response" else
        if (lead$low <= 0 && lead$high >= 0) "no clear dose response" else "mixed"
  tibble::tibble(
    question = c("1. Lead interval above zero",
                 "2. Above zero with hidden counts as 10, and for at least 11 claims",
                 "3. Dollar bands rise in order",
                 paste("4. Neither the earlier trend nor", tolower(control_label),
                       "above zero"),
                 "Widest limits for hidden counts leave out zero", "Answer"),
    reading = c(ifelse(holds, "yes", "no"),
                if (isTRUE(widest$low > 0 || widest$high < 0)) "yes" else "no", answer))
}

#' @noRd
dose_group_names <- function() {
  c("None visible in the two years before", "All newly paid, adjusted for history")
}
