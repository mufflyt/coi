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
  numeric_names <- c("log_class_claims", "log_total_claims",
                     intersect(c(history_columns(), contact_columns()),
                               names(stacked)))
  numeric_columns <- as.matrix(stacked[numeric_names])
  design <- do.call(cbind, c(list(intercept = rep(1, nrow(stacked))),
                             unname(indicator_columns), list(numeric_columns)))
  varies <- apply(design, 2, \(values) length(unique(values)) > 1)
  design[, varies | seq_len(ncol(design)) == 1, drop = FALSE]
}

# Expected change in prescribing, learned from the comparison doctors only.
#' @noRd
predict_change <- function(design, change, paid, doctor_weights) {
  used <- !paid & doctor_weights > 0
  fitted_model <- stats::lm.wfit(design[used, , drop = FALSE], change[used],
                                 doctor_weights[used])
  slopes <- fitted_model$coefficients
  slopes[is.na(slopes)] <- 0
  drop(design %*% slopes)
}

# Chance of being newly paid, held under 0.995 so no one doctor dominates.
#' @noRd
predict_paid <- function(design, paid, doctor_weights) {
  used <- doctor_weights > 0
  fitted_model <- suppressWarnings(stats::glm.fit(
    design[used, , drop = FALSE], as.numeric(paid[used]), doctor_weights[used],
    family = stats::quasibinomial()))
  slopes <- fitted_model$coefficients
  slopes[is.na(slopes)] <- 0
  pmin(stats::plogis(drop(design %*% slopes)), 0.995)
}

# Doubly robust difference-in-differences. Right if either the model of who was
# paid or the model of how prescribing changed is right.
#' @noRd
adjusted_difference <- function(stacked, doctor_weights, design = build_design(stacked)) {
  paid <- stacked$paid
  if (sum(doctor_weights[paid]) == 0 || sum(doctor_weights[!paid]) == 0) return(NA_real_)
  unexplained <- stacked$change -
    predict_change(design, stacked$change, paid, doctor_weights)
  chance_paid <- predict_paid(design, paid, doctor_weights)
  row_weights <- doctor_weights * ifelse(paid, 1, chance_paid / (1 - chance_paid))
  group_sum <- \(values, keep) {
    totals <- tapply(values[keep], factor(stacked$comparison_id[keep],
                                          unique(stacked$comparison_id)), sum)
    ifelse(is.na(totals), 0, totals)
  }
  paid_total <- group_sum(row_weights, paid)
  unpaid_total <- group_sum(row_weights, !paid)
  gap <- group_sum(row_weights * unexplained, paid) / paid_total -
    group_sum(row_weights * unexplained, !paid) / unpaid_total
  usable <- paid_total > 0 & unpaid_total > 0
  sum(gap[usable] * paid_total[usable]) / sum(paid_total[usable])
}

#' @importFrom dplyr filter summarise
#' @noRd
crude_difference <- function(stacked) {
  by_year <- stacked |>
    dplyr::summarise(paid_count = sum(.data$paid),
                     gap = mean(.data$change[.data$paid]) - mean(.data$change[!.data$paid]),
                     .by = "comparison_id") |>
    dplyr::filter(!is.na(.data$gap))
  if (nrow(by_year) == 0) return(NA_real_)
  stats::weighted.mean(by_year$gap, by_year$paid_count)
}

# Resamples doctors, not rows, so all of a doctor's years move together.
#' @noRd
draw_doctor_weights <- function(npi) {
  doctors <- unique(npi)
  times_drawn <- tabulate(sample.int(length(doctors), replace = TRUE), length(doctors))
  times_drawn[match(npi, doctors)]
}

# One column of the statistic for each sample of doctors. With
# options(drug_study.workers = 4) the samples are shared among four processors. Each
# one starts from the random state it would have had in a single line, so the samples
# and the answer are the same.
#' @importFrom parallel mclapply
#' @noRd
sample_doctors <- function(npi, n_samples, statistic) {
  workers <- as.integer(getOption("drug_study.workers", 1))
  one_sample <- \(sample_number) statistic(draw_doctor_weights(npi))
  if (workers <= 1 || n_samples < 4 * workers || .Platform$OS.type != "unix") {
    sampled <- lapply(seq_len(n_samples), one_sample)
  } else {
    if (!exists(".Random.seed", globalenv())) set.seed(NULL)
    how_many <- length(unique(npi))
    states <- lapply(seq_len(n_samples), \(sample_number) {
      state <- get(".Random.seed", globalenv())
      sample.int(how_many, replace = TRUE)
      state
    })
    sampled <- parallel::mclapply(states, \(state) {
      assign(".Random.seed", state, globalenv())
      one_sample()
    }, mc.cores = workers, mc.set.seed = FALSE)
    broken <- vapply(sampled, \(one) inherits(one, "try-error") || is.null(one),
                     logical(1))
    if (any(broken)) stop("A sample of doctors failed: ", sampled[broken][[1]])
  }
  matrix(unlist(sampled), ncol = n_samples)
}

#' @importFrom dplyr n_distinct
#' @importFrom tibble tibble
#' @noRd
estimate_with_interval <- function(stacked, analysis, settings, verbose) {
  set.seed(settings$random_seed)
  paid <- stacked$paid
  can_estimate <- any(paid) && any(!paid)
  log_step(verbose, analysis, ": ", sum(paid), " newly paid doctors")
  if (can_estimate) {
    design <- build_design(stacked)
    difference <- adjusted_difference(stacked, rep(1, nrow(stacked)), design)
    resampled <- drop(sample_doctors(stacked$npi, settings$bootstrap_samples,
      \(doctor_weights) adjusted_difference(stacked, doctor_weights, design)))
    limits <- stats::quantile(resampled, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  } else {
    difference <- NA_real_
    limits <- c(NA_real_, NA_real_)
  }
  tibble::tibble(
    analysis = analysis, paid_doctors = dplyr::n_distinct(stacked$npi[paid]),
    comparison_doctors = dplyr::n_distinct(stacked$npi[!paid]),
    paid_before = mean(stacked$before[paid]), paid_after = mean(stacked$after[paid]),
    comparison_before = mean(stacked$before[!paid]),
    comparison_after = mean(stacked$after[!paid]),
    crude_difference = crude_difference(stacked), difference = difference,
    low = limits[1], high = limits[2],
    p_value = if (can_estimate) bootstrap_p(resampled) else NA_real_, note = "")
}

# Twice the smaller share of samples on either side of zero, never zero itself. From
# Addendum 4, for the Holm correction over several drugs in compare_drugs().
#' @noRd
bootstrap_p <- function(draws) {
  draws <- draws[!is.na(draws)]
  if (length(draws) == 0) return(NA_real_)
  tail_of <- \(beyond) (1 + sum(beyond)) / (1 + length(draws))
  min(1, 2 * min(tail_of(draws <= 0), tail_of(draws >= 0)))
}

# The plan's estimate, or only the counts when either side is too small, or only a
# note when build_stack is a sentence that says why the analysis can't be done.
#' @importFrom dplyr n_distinct
#' @noRd
estimate_if_enough <- function(build_stack, analysis, settings, verbose,
                               smallest_subgroup = settings$smallest_subgroup) {
  if (is.character(build_stack)) {
    log_step(verbose, analysis, ": not done. ", build_stack)
    return(no_estimate(analysis, NA, NA, build_stack))
  }
  stacked <- if (is.function(build_stack)) build_stack() else build_stack
  paid_doctors <- dplyr::n_distinct(stacked$npi[stacked$paid])
  comparison_doctors <- dplyr::n_distinct(stacked$npi[!stacked$paid])
  if (min(paid_doctors, comparison_doctors) >= smallest_subgroup) {
    return(estimate_with_interval(stacked, analysis, settings, verbose))
  }
  log_step(verbose, analysis, ": too few doctors for an estimate")
  no_estimate(analysis, paid_doctors, comparison_doctors, paste(
    "fewer than", smallest_subgroup, if (paid_doctors < smallest_subgroup)
      "newly paid doctors" else "comparison doctors"))
}

#' @importFrom tibble tibble
#' @noRd
no_estimate <- function(analysis, paid_doctors, comparison_doctors, note) {
  tibble::tibble(analysis = analysis, paid_doctors = as.integer(paid_doctors),
                 comparison_doctors = as.integer(comparison_doctors),
                 paid_before = NA_real_, paid_after = NA_real_,
                 comparison_before = NA_real_, comparison_after = NA_real_,
                 crude_difference = NA_real_, difference = NA_real_, low = NA_real_,
                 high = NA_real_, p_value = NA_real_, note = note)
}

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
  draws <- t(sample_doctors(every_doctor, settings$bootstrap_samples, estimate_all))
  colnames(draws) <- names(stacks)
  list(point = stats::setNames(estimate_all(rep(1, length(every_doctor))), names(stacks)),
       draws = draws)
}

# One 95% band for every year of Figure 1 at once, for Addendum 2, as Callaway and
# Sant'Anna build theirs. Each year's spread is its bootstrap interquartile range on
# the normal scale. The band's half-width is that spread times the 95th percentile,
# over the samples, of the year that strayed furthest. The year before the payment
# is zero by definition and isn't part of it.
#' @importFrom tibble tibble
#' @noRd
joint_band <- function(point, draws) {
  if (anyNA(point)) return(tibble::tibble(low = NA_real_ * point, high = NA_real_ * point))
  spread <- apply(draws, 2, stats::IQR, na.rm = TRUE) / (2 * stats::qnorm(0.75))
  strayed <- sweep(abs(sweep(draws, 2, point)), 2, spread, "/")
  furthest <- apply(strayed[, spread > 0, drop = FALSE], 1, \(years)
    if (length(years) == 0) 0 else max(years))
  half_width <- spread * stats::quantile(furthest, 0.95, na.rm = TRUE, names = FALSE)
  tibble::tibble(low = unname(point - half_width), high = unname(point + half_width))
}

# How far could the groups have kept drifting apart? In the style of Rambachan and
# Roth: each year after the payment may drift by up to drift_size times the largest
# yearly drift seen before it. The result covers two yearly steps, from the year
# before to the year after. The interval joins the intervals for every earlier
# drift in both directions, which is wider, never narrower, than needed. This isn't
# their HonestDiD package.
#' @importFrom purrr list_rbind map
#' @importFrom tibble tibble
#' @noRd
bound_drift <- function(together, drift_sizes, yearly_steps = 2) {
  if (anyNA(together$point)) {
    return(tibble::tibble(assumption = "No estimate: one side is empty",
                          drift_size = NA_real_, smallest = NA_real_,
                          largest = NA_real_, low = NA_real_, high = NA_real_))
  }
  limits_of <- \(values) stats::quantile(values, c(0.025, 0.975), na.rm = TRUE,
                                         names = FALSE)
  drift_names <- setdiff(names(together$point), "main")
  largest <- max(abs(together$point[drift_names]))
  joined_limits <- \(drift_size) {
    each <- purrr::map(drift_names, \(drift_name) {
      shift <- yearly_steps * drift_size * together$draws[, drift_name]
      c(limits_of(together$draws[, "main"] - shift),
        limits_of(together$draws[, "main"] + shift))
    }) |> unlist()
    c(min(each), max(each))
  }
  one_row <- \(assumption, drift_size, limits, reach) tibble::tibble(
    assumption = assumption, drift_size = drift_size,
    smallest = together$point[["main"]] - reach, largest = together$point[["main"]] + reach,
    low = limits[1], high = limits[2])
  bounds <- purrr::map(unique(c(0, drift_sizes)), \(drift_size) one_row(
    "Yearly drift up to this many times the largest earlier one", drift_size,
    joined_limits(drift_size), yearly_steps * drift_size * largest)) |>
    purrr::list_rbind()
  grid <- seq(0, 10, by = 0.01)
  crosses <- \(drift_size) {
    limits <- joined_limits(drift_size)
    limits[1] <= 0 && limits[2] >= 0
  }
  # The interval only widens, so the first crossing can be found by halving.
  first_crossing <- if (!crosses(max(grid))) NA_real_ else {
    lower <- 0
    upper <- length(grid) - 1
    while (lower < upper) {
      middle <- (lower + upper) %/% 2
      if (crosses(grid[middle + 1])) upper <- middle else lower <- middle + 1
    }
    grid[lower + 1]
  }
  continued <- together$draws[, "main"] - yearly_steps * together$draws[, "last_drift"]
  continued_point <- together$point[["main"]] -
    yearly_steps * together$point[["last_drift"]]
  rbind(
    bounds,
    tibble::tibble(assumption = "Smallest drift that reaches zero",
                   drift_size = first_crossing, smallest = NA_real_, largest = NA_real_,
                   low = NA_real_, high = NA_real_),
    tibble::tibble(assumption = "Last yearly drift continues", drift_size = NA_real_,
                   smallest = continued_point, largest = continued_point,
                   low = limits_of(continued)[1], high = limits_of(continued)[2]))
}

# The share of paid doctors prescribing after the payment, divided by the share
# expected without the difference.
#' @importFrom purrr map_dbl
#' @importFrom tibble tibble
#' @noRd
relative_size <- function(stacked, settings) {
  set.seed(settings$random_seed)
  design <- build_design(stacked)
  ratio_of <- \(doctor_weights) {
    after <- stats::weighted.mean(stacked$after[stacked$paid],
                                  doctor_weights[stacked$paid])
    expected <- after - adjusted_difference(stacked, doctor_weights, design)
    c(ratio = after / expected, after = after, expected = expected)
  }
  point <- ratio_of(rep(1, nrow(stacked)))
  resampled <- drop(sample_doctors(stacked$npi, settings$bootstrap_samples,
    \(doctor_weights) ratio_of(doctor_weights)[["ratio"]]))
  limits <- stats::quantile(resampled, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  tibble::tibble(paid_after = point[["after"]], expected_after = point[["expected"]],
                 ratio = point[["ratio"]], low = limits[1], high = limits[2])
}

# Models fitted separately for each group of payment years, then averaged by the
# number of paid doctors.
#' @importFrom purrr map map_dbl
#' @importFrom tibble tibble
#' @noRd
average_payment_years <- function(year_stacks, settings) {
  if (length(year_stacks) == 0) {
    return(tibble::tibble(paid_doctors = 0, difference = NA_real_, low = NA_real_,
                          high = NA_real_))
  }
  together <- estimate_together(year_stacks, settings)
  paid_counts <- purrr::map_dbl(year_stacks, \(stacked) sum(stacked$paid))
  shares <- paid_counts / sum(paid_counts)
  averaged <- drop(together$draws %*% shares)
  limits <- stats::quantile(averaged, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  tibble::tibble(paid_doctors = sum(paid_counts),
                 difference = sum(together$point * shares), low = limits[1],
                 high = limits[2])
}

# The plan's estimate is a weighted sum of the doctors' changes. This gives each
# change its weight, so the widest limits for hidden counts are exact.
#' @noRd
pull_of_changes <- function(stacked, doctor_weights, design = build_design(stacked)) {
  paid <- stacked$paid
  chance_paid <- predict_paid(design, paid, doctor_weights)
  row_weights <- doctor_weights * ifelse(paid, 1, chance_paid / (1 - chance_paid))
  group <- match(stacked$comparison_id, unique(stacked$comparison_id))
  side_total <- \(side) tabulate_weights(row_weights * side, group)
  paid_total <- side_total(paid)
  unpaid_total <- side_total(!paid)
  usable <- paid_total > 0 & unpaid_total > 0
  group_share <- ifelse(usable, paid_total / sum(paid_total[usable]), 0)
  pull <- group_share[group] * row_weights *
    ifelse(paid, 1 / paid_total[group], -1 / unpaid_total[group])
  pull[!usable[group]] <- 0
  # The change expected from the comparison doctors is itself a sum of their changes.
  used <- !paid & doctor_weights > 0
  fitted_model <- stats::lm.wfit(design[used, , drop = FALSE], numeric(sum(used)),
                                 doctor_weights[used])
  kept <- fitted_model$qr$pivot[seq_len(fitted_model$rank)]
  triangle <- qr.R(fitted_model$qr)[seq_along(kept), seq_along(kept), drop = FALSE]
  slopes <- chol2inv(triangle) %*% crossprod(design[, kept, drop = FALSE], pull)
  pull[used] <- pull[used] -
    doctor_weights[used] * drop(design[used, kept, drop = FALSE] %*% slopes)
  pull
}

#' @noRd
tabulate_weights <- function(row_weights, group) {
  drop(rowsum(row_weights, group, reorder = TRUE))
}

# Which doctor-years each change is made of. A doctor's year can end one change and
# start another, so its pulls are added before a hidden count is chosen for it.
#' @importFrom dplyr distinct filter mutate select
#' @noRd
index_doctor_years <- function(stacked, comparisons, records) {
  row <- match(stacked$comparison_id, comparisons$comparison_id)
  years <- records$doctor_years
  key <- \(npi, service_year) paste(npi, service_year)
  every_key <- key(years$npi, years$service_year)
  after <- match(key(stacked$npi, comparisons$outcome_year[row]), every_key)
  before <- match(key(stacked$npi, comparisons$base_year[row]), every_key)
  used <- sort(unique(c(after, before)))
  list(after = match(after, used), before = match(before, used),
       npi = years$npi[used], service_year = years$service_year[used],
       hidden = years$drug_claims[used] == 0)
}

#' @noRd
sum_by_doctor_year <- function(pull, index) {
  drop(rowsum(c(pull, -pull), c(index$after, index$before), reorder = TRUE))
}

#' @importFrom tibble tibble
#' @noRd
pull_by_doctor_year <- function(stacked, comparisons, records, pull) {
  index <- index_doctor_years(stacked, comparisons, records)
  tibble::tibble(npi = index$npi, service_year = index$service_year,
                 hidden = index$hidden, pull = sum_by_doctor_year(pull, index))
}
