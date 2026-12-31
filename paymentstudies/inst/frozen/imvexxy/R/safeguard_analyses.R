# The analyses that the common protocol sets beside the main one: the 2022 list, how the
# drug was named, other payments, and which way the association runs.

# Subspecialty and gender come from a list made in 2022, after most of the years studied.
# "without" takes both out. "as general" is the mirabegron plan's reading of a doctor
# who isn't listed. That plan kept their gender unknown, which still marks almost the same
# doctors, so the model hardly changes. "as general, no gender" takes that mark away too.
#' @noRd
change_list_covariates <- function(stacked, version = c("without", "as general",
                                                        "as general, no gender")) {
  version <- match.arg(version)
  if (version == "without") stacked$subspecialty <- "Not used"
  if (version != "as general") stacked$gender <- "Not used"
  stacked$subspecialty[stacked$subspecialty == "Unknown"] <- "General"
  stacked
}

#' @noRd
stack_earlier_trend <- function(records, settings, ...) {
  stack_comparisons(records, yearly_comparisons(settings$trend_years, -2, -1), settings,
                    ...)
}

# One row for each version and part. main_estimates are the two rows already made by the
# main analysis, so they aren't computed twice.
#' @importFrom dplyr bind_rows mutate
#' @importFrom purrr imap list_rbind
#' @noRd
estimate_list_sensitivity <- function(records, main_stack, main_estimates, settings,
                                      verbose) {
  has_trend <- length(settings$trend_years) > 0
  trend_stack <- if (has_trend) stack_earlier_trend(records, settings)
  versions <- c("Without the 2022 list" = "without",
                "Unlisted doctors as generalists" = "as general",
                "Unlisted doctors as generalists, gender left out" =
                  "as general, no gender")
  changed <- purrr::imap(versions, \(version, title) dplyr::bind_rows(
    dplyr::mutate(estimate_if_enough(change_list_covariates(main_stack, version), title,
                                     settings, verbose), part = "main"),
    dplyr::mutate(estimate_if_enough(
      if (has_trend) change_list_covariates(trend_stack, version) else no_trend_reason(),
      title, settings, verbose), part = "earlier trend"))) |>
    purrr::list_rbind()
  # Who counts as a generalist matters most when generalists are read by themselves.
  only <- \(kept) main_stack[main_stack$subspecialty %in% kept, ]
  generalists <- purrr::imap(list(
    "Listed generalists only" = only("General"),
    "Listed generalists and unlisted doctors" = change_list_covariates(
      only(c("General", "Unknown")), "as general, no gender")), \(stacked, title)
      dplyr::mutate(estimate_if_enough(stacked, title, settings, verbose),
                    part = "main, generalists")) |>
    purrr::list_rbind()
  first <- dplyr::mutate(main_estimates[1:2, ], analysis = "Main analysis",
                         part = c("main", "earlier trend"))
  dplyr::bind_rows(first, changed, generalists) |>
    dplyr::rename(version = "analysis") |>
    dplyr::relocate("version", "part") |>
    dplyr::select(-"p_value")
}

# The rule of the common protocol: the answer depends on the list when a version changes
# sign or moves by more than half of the main difference.
#' @noRd
read_list_sensitivity <- function(list_sensitivity) {
  main_rows <- list_sensitivity[list_sensitivity$part == "main", ]
  first <- main_rows$difference[main_rows$version == "Main analysis"]
  others <- main_rows$difference[main_rows$version != "Main analysis"]
  if (anyNA(c(first, others))) {
    return("The part played by the 2022 list can't be judged: an estimate is missing.")
  }
  furthest <- max(abs(others - first))
  depends <- any(sign(others) != sign(first)) || furthest > abs(first) / 2
  paste0("The main difference ", if (depends) "depends on the 2022 list" else
    "doesn't depend on the 2022 list", ": without it, or with unlisted doctors as ",
    "generalists, it moves by up to ", points(furthest), " points.")
}

# Doctors whose payments about the drug in the first month all name it alone, and doctors
# with at least one that names something else too.
#' @noRd
split_by_naming <- function(main_stack, records, settings) {
  first <- find_named_alone(records$payment_months, settings$clean_months)
  list("Named alone in the first payment month" = keep_paid_group(main_stack, first$alone),
       "Named with other products" = keep_paid_group(
         main_stack, setdiff(first$paid, first$alone)))
}

# Doctors on both sides with no other payment from the drug's company before the payment
# year. A new drug from a company they already knew may only extend that contact.
#' @noRd
keep_new_to_company <- function(stacked, records) {
  day_one <- as.Date(c("2013-08-01", "2013-08-01"))
  known <- find_first_payments(records$payment_months, "n_same_maker", day_one)
  known_since <- known$first_payment_year[match(stacked$npi, known$npi)]
  stacked[is.na(known_since) | known_since >= as.integer(stacked$comparison_id), ]
}

# The definitions for one part, "main" or "earlier trend": a stack, a function that makes
# one, or a sentence that says why there is none.
#' @noRd
list_definitions <- function(records, main_stack, settings, part) {
  labels <- settings$labels
  trend <- part == "earlier trend"
  years <- if (trend) settings$trend_years else settings$payment_years
  late_years <- years[years >= 2017]
  no_trend <- if (length(years) == 0) no_trend_reason()
  compare_in <- \(payment_years) if (trend) yearly_comparisons(payment_years, -2, -1) else
    yearly_comparisons(payment_years)
  stack_with <- \(payment_years, ...) stack_comparisons(records, compare_in(payment_years),
                                                        settings, ...)
  this_stack <- if (is.null(no_trend)) if (trend) stack_with(years) else main_stack
  first_reason <- \(...) c(...)[1]
  naming <- if (is.null(no_trend)) split_by_naming(this_stack, records, settings) else
    list("Named alone in the first payment month" = no_trend,
         "Named with other products" = no_trend)
  no_company <- first_reason(no_trend, if (length(settings$maker_names) == 0)
    "The drug file gives no maker_names")
  no_class <- first_reason(no_trend, if (!settings$has_class) "The drug has no class list")
  no_late <- first_reason(no_trend, if (length(late_years) == 0)
    "No first payment counted from 2017 on")
  others <- list(
    if (is.null(no_company)) \() keep_new_to_company(this_stack, records) else no_company,
    if (is.null(no_company)) \() stack_with(years, exposure = "n_same_maker") else
      no_company,
    if (is.null(no_class)) \() stack_with(years, exposure = "n_class_other") else no_class,
    if (is.null(no_late)) \() stack_with(
      late_years, clean_months = as.Date(c("2013-08-01", "2016-12-01"))) else no_late)
  names(others) <- c("New to the company", "Same company, other products",
                     paste0("Another ", labels$class, ", not ", labels$drug),
                     "First paid from 2017, none in any earlier year")
  c(naming, list_alone_years(records, settings, trend), others)
}

# The drug's own pre-set look at doctors first paid about it alone. A launch in the middle
# of a year leaves payments and prescribing before the first full year unseen, so it is
# also read against the year before the launch.
#' @noRd
list_alone_years <- function(records, settings, trend) {
  years <- settings$named_alone_years
  if (length(years) == 0 || trend) return(list())
  title <- paste("First paid", paste(years, collapse = " or "), "about it alone")
  alone <- find_named_alone(records$payment_months, settings$clean_months)$alone
  read_from <- \(base_offset) \() keep_paid_group(
    stack_comparisons(records, yearly_comparisons(years, base_offset), settings), alone)
  before_launch <- settings$launch_year - 1 - years
  found <- list(read_from(-1), if (settings$launch_year - 1 < settings$first_usable_year)
    "The files don't reach the year before the launch" else read_from(before_launch))
  stats::setNames(found, c(title, paste0(title, ", against the year before launch")))
}

#' @importFrom dplyr arrange mutate select
#' @importFrom purrr imap list_rbind map
#' @noRd
estimate_definitions <- function(records, main_stack, settings, verbose) {
  purrr::map(c("main", "earlier trend"), \(part) purrr::imap(
    list_definitions(records, main_stack, settings, part), \(build_stack, title)
      dplyr::mutate(estimate_if_enough(build_stack, title, settings, verbose),
                    part = part, .after = "analysis")) |> purrr::list_rbind()) |>
    purrr::list_rbind() |>
    dplyr::arrange(match(.data$analysis, unique(.data$analysis))) |>
    dplyr::select(-"p_value")
}

# Doctors not yet paid at the start of each payment year, with what came in the two years
# before. A higher chance of a first payment after visible prescribing would mean that
# companies pay doctors who already prescribe. The claims adjusted for leave out the drug's
# own: with them in, a prescriber would be compared with doctors of a larger practice.
#' @importFrom dplyr filter inner_join left_join mutate transmute
#' @importFrom purrr list_rbind map
#' @noRd
stack_before_payment <- function(records, settings) {
  doctors <- describe_doctors(records, settings, "n_drug", settings$clean_months) |>
    dplyr::filter(!.data$paid_in_clean_period,
                  !settings$need_class_drug | .data$early_class_claims > 0)
  early_others <- records$doctor_years |>
    dplyr::filter(.data$service_year %in% settings$eligibility_years) |>
    dplyr::summarise(
      other_class = mean(.data$class_claims - settings$drug_in_class * .data$drug_claims),
      other_total = mean(.data$total_claims - .data$drug_claims), .by = "npi")
  doctors <- doctors |>
    dplyr::left_join(early_others, by = "npi", relationship = "one-to-one") |>
    dplyr::mutate(
      log_class_claims = log1p(pmax(dplyr::coalesce(.data$other_class, 0), 0)),
      log_total_claims = log1p(pmax(dplyr::coalesce(.data$other_total, 0), 0)))
  seen_in <- \(year, title) records$doctor_years |>
    dplyr::filter(.data$service_year == year) |>
    dplyr::transmute(.data$npi, "{title}" := as.numeric(.data$drug_claims > 0))
  purrr::map(settings$trend_years, \(payment_year) {
    contact <- records$contact_years |>
      dplyr::filter(.data$contact_year == payment_year - 1) |>
      dplyr::transmute(.data$npi, other_payment = as.numeric(.data$n_contact > 0))
    doctors |>
      dplyr::filter(is.na(.data$first_payment_year) |
                      .data$first_payment_year >= payment_year) |>
      dplyr::inner_join(seen_in(payment_year - 1, "seen_one_before"), by = "npi",
                        relationship = "one-to-one") |>
      dplyr::inner_join(seen_in(payment_year - 2, "seen_two_before"), by = "npi",
                        relationship = "one-to-one") |>
      dplyr::left_join(contact, by = "npi", relationship = "one-to-one") |>
      dplyr::mutate(other_payment = dplyr::coalesce(.data$other_payment, 0),
                    comparison_id = as.character(payment_year),
                    newly_paid = as.numeric(.data$first_payment_year %in% payment_year))
  }) |> purrr::list_rbind()
}

# The difference in the chance of a first payment, from a linear model with the main
# analysis's own adjustments and every sample of doctors.
#' @importFrom tibble tibble
#' @noRd
estimate_chance_of_payment <- function(stacked, came_first, title, settings, verbose) {
  before <- stacked[[came_first]] == 1
  n_with <- dplyr::n_distinct(stacked$npi[before])
  n_without <- dplyr::n_distinct(stacked$npi[!before])
  row <- tibble::tibble(came_first = title, doctors_with = n_with,
    doctors_without = n_without, first_paid_with = mean(stacked$newly_paid[before]),
    first_paid_without = mean(stacked$newly_paid[!before]), difference = NA_real_,
    low = NA_real_, high = NA_real_, note = "")
  if (min(n_with, n_without) < settings$smallest_subgroup) {
    row$note <- paste("fewer than", settings$smallest_subgroup, "doctors on one side")
    return(row)
  }
  design <- cbind(came_first = as.numeric(before),
    build_design(stacked[c("comparison_id", "subspecialty", "gender", "region",
                           "log_class_claims", "log_total_claims")]))
  gap_with <- \(doctor_weights) {
    drawn <- doctor_weights > 0
    unname(stats::lm.wfit(design[drawn, , drop = FALSE], stacked$newly_paid[drawn],
                          doctor_weights[drawn])$coefficients[1])
  }
  set.seed(settings$random_seed)
  row$difference <- gap_with(rep(1, nrow(stacked)))
  limits <- stats::quantile(sample_doctors(stacked$npi, settings$bootstrap_samples,
                                           gap_with), c(0.025, 0.975), na.rm = TRUE,
                            names = FALSE)
  row$low <- limits[1]
  row$high <- limits[2]
  log_step(verbose, "Which way it runs: ", title)
  row
}

#' @noRd
estimate_reverse_direction <- function(records, settings, verbose) {
  if (length(settings$trend_years) == 0) {
    return(tibble::tibble(came_first = "Not done", note = no_trend_reason()))
  }
  stacked <- stack_before_payment(records, settings)
  hidden_before <- stacked[stacked$seen_two_before == 0, ]
  drug <- settings$labels$drug
  rows <- rbind(
    estimate_chance_of_payment(stacked, "seen_one_before", paste(
      "Visible", drug, "claims the year before"), settings, verbose),
    estimate_chance_of_payment(hidden_before, "seen_one_before", paste(
      "Newly visible", drug, "claims the year before, none visible two years before"),
      settings, verbose),
    estimate_chance_of_payment(stacked, "other_payment",
      "A payment about another product the year before", settings, verbose))
  hide_chance_counts(rows)
}

# A share of paid doctors that stands for 1 to 10 of them is hidden.
#' @noRd
hide_chance_counts <- function(rows) {
  few <- \(share, doctors) {
    count <- round(share * doctors)
    count >= 1 & count <= 10
  }
  rows$first_paid_with[few(rows$first_paid_with, rows$doctors_with)] <- NA_real_
  rows$first_paid_without[few(rows$first_paid_without, rows$doctors_without)] <- NA_real_
  hide_small_counts(rows, c("doctors_with", "doctors_without"))
}

#' @noRd
read_reverse_direction <- function(reverse) {
  if (!"difference" %in% names(reverse) || is.na(reverse$difference[1])) {
    return("Whether prescribing came first can't be checked.")
  }
  describe <- \(row) paste0(points(row$difference), " points (95% CI ", points(row$low),
                            " to ", points(row$high), ")")
  came_first <- isTRUE(reverse$low[1] > 0) || isTRUE(reverse$low[2] > 0)
  paste0(if (came_first)
    "Prescribing goes with a later first payment, so part of any association can run " else
      "No clear sign that prescribing brings a first payment. An association can still run ",
    "from prescribing to payment. Difference in the chance of a first payment after ",
    "visible claims: ", describe(reverse[1, ]),
    if (!is.na(reverse$difference[2])) paste0("; after newly visible claims: ",
                                              describe(reverse[2, ])), ".")
}

# The two naming groups add up to the main analysis's paid doctors, so when one is hidden
# the other is too.
#' @noRd
tidy_definitions <- function(definitions) {
  definitions <- hide_small_shares(definitions)
  shown <- hide_small_counts(definitions, c("paid_doctors", "comparison_doctors"))
  adds_up <- grepl("^Named ", definitions$analysis) & !is.na(definitions$paid_doctors)
  for (part in unique(definitions$part)) {
    here <- adds_up & definitions$part == part
    if (any(here)) shown$paid_doctors[here] <-
      hide_counts_in_set(definitions$paid_doctors[here])
  }
  # Doctors named alone in every year, less those in named_alone_years, may be a few.
  all_alone <- definitions$paid_doctors[definitions$part == "main" &
    definitions$analysis == "Named alone in the first payment month"]
  some_alone <- grepl("about it alone", definitions$analysis)
  gap <- all_alone[1] - definitions$paid_doctors
  shown$paid_doctors[some_alone & gap %in% 1:10] <- "hidden"
  shown
}

#' @noRd
run_safeguard_part <- function(records, main_stack, settings, bands_path, save_table,
                               verbose) {
  counts <- c("paid_doctors", "comparison_doctors")
  tidy <- \(rows) hide_small_counts(hide_small_shares(rows), counts)
  list_sensitivity <- estimate_list_sensitivity(records, main_stack,
                                                settings$main_estimates, settings, verbose)
  save_table(tidy(list_sensitivity), "list_sensitivity")
  reverse <- estimate_reverse_direction(records, settings, verbose)
  save_table(reverse, "reverse_direction")
  definitions <- tidy_definitions(estimate_definitions(records, main_stack, settings,
                                                       verbose))
  save_table(definitions, "definitions")
  list(tables = list(list_sensitivity = tidy(list_sensitivity),
                     reverse_direction = reverse, definitions = definitions),
       reading = rbind(
         note_part("The 2022 list", read_list_sensitivity(list_sensitivity)),
         note_part("Which way it runs", read_reverse_direction(reverse)),
         note_part("How the payment is defined", paste(
           "Tables only. They describe the main result and don't replace it."))))
}
