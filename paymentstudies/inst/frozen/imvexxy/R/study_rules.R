#' The rules that stay the same for every drug
#'
#' The fixed numbers of the locked mirabegron plan, plus three limits that a rarely
#' prescribed drug needs. Leave them alone for a real study. The tests change the
#' number of samples to save time.
#'
#' @param bootstrap_samples Number. Samples of doctors behind each interval.
#' @param random_seed Number. The seed, so that a rerun gives the same answer.
#' @param smallest_paid_group Number. With fewer newly paid doctors, the answer is a
#'   pilot estimate and no conclusion is drawn.
#' @param smallest_subgroup Number. With fewer doctors than this on either side,
#'   there is no estimate.
#' @param smallest_prescribers Number. With fewer doctors than this who visibly
#'   prescribe the drug, before or after, there is no estimate.
#' @param trial_doctors Number. Random OBGYNs in the trial step.
#' @param dollar_bands_joined_above Number. Dollar bands above this are joined.
#' @param verbose Logical. TRUE logs the rules.
#'
#' @return A list of the rules.
#' @importFrom assertthat assert_that is.count is.flag
#' @export
#'
#' @examples
#' # 1. The rules of the plan.
#' study_rules(
#'   bootstrap_samples = 1000, random_seed = 20261225, smallest_paid_group = 200,
#'   smallest_subgroup = 50, smallest_prescribers = 50, trial_doctors = 5000,
#'   dollar_bands_joined_above = 100, verbose = TRUE
#' )$bootstrap_samples
#' #> [1] 1000
#'
#' # 2. Quick rules for a test on invented doctors.
#' quick_rules <- study_rules(
#'   bootstrap_samples = 25, random_seed = 1, smallest_paid_group = 20,
#'   smallest_subgroup = 5, smallest_prescribers = 5, trial_doctors = 100,
#'   dollar_bands_joined_above = 100, verbose = FALSE
#' )
#' quick_rules$trial_doctors
#' #> [1] 100
#'
#' # 3. A drug whose payments are mostly for speaking, with bands to $1,000.
#' speaker_rules <- study_rules(
#'   bootstrap_samples = 1000, random_seed = 20261225, smallest_paid_group = 200,
#'   smallest_subgroup = 50, smallest_prescribers = 50, trial_doctors = 5000,
#'   dollar_bands_joined_above = 1000, verbose = FALSE
#' )
#' speaker_rules$dollar_bands_joined_above
#' #> [1] 1000
study_rules <- function(bootstrap_samples = 1000, random_seed = 20261225,
                        smallest_paid_group = 200, smallest_subgroup = 50,
                        smallest_prescribers = 50, trial_doctors = 5000,
                        dollar_bands_joined_above = 100, verbose = FALSE) {
  assertthat::assert_that(
    assertthat::is.count(bootstrap_samples), assertthat::is.count(random_seed),
    assertthat::is.count(smallest_paid_group), assertthat::is.count(smallest_subgroup),
    assertthat::is.count(smallest_prescribers), assertthat::is.count(trial_doctors),
    assertthat::is.count(dollar_bands_joined_above), assertthat::is.flag(verbose))
  rules <- list(
    bootstrap_samples = bootstrap_samples, random_seed = random_seed,
    smallest_paid_group = smallest_paid_group, smallest_subgroup = smallest_subgroup,
    smallest_prescribers = smallest_prescribers, trial_doctors = trial_doctors,
    dollar_bands_joined_above = dollar_bands_joined_above,
    # The payment files start in August 2013 and carry no NPI in 2013 and 2014.
    link_years = 2013:2014,
    clean_months = as.Date(c("2013-08-01", "2014-12-01")),
    smallest_link_share = 0.90, smallest_paid_share = 0.40,
    smallest_vesicare_agreement = 0.85,
    go_limits = go_limits(),
    # The names in the original _del_0_Prescriber_Prep.R
    obgyn_specialties = c("Obstetrics/Gynecology", "Gynecological/Oncology",
                          "Obstetrics & Gynecology", "Gynecological Oncology"))
  log_step(verbose, "Rules: ", paste(names(rules)[1:7], unlist(rules[1:7]),
                                     sep = " = ", collapse = ", "))
  rules
}

# The Part D files in which Medicare's specialty makes a doctor an OBGYN: the years that
# describe the doctors. The mirabegron plan reads 2013 and 2014 for every drug.
#' @noRd
find_specialty_years <- function(drug) {
  if (drug$protocol == "common") sort(unique(drug$baseline_years)) else 2013:2014
}

# The rules and one drug's years together, as every analysis reads them.
#' @noRd
build_settings <- function(drug, rules) {
  assertthat::assert_that(inherits(drug, "study_drug"),
                          msg = "Make the drug with choose_drug() or ready_made_drug()")
  last_needed <- max(drug$payment_years) + 1
  c(rules, list(
    payment_years = drug$payment_years, trend_years = drug$trend_years,
    data_years = 2013:drug$last_year, eligibility_years = drug$baseline_years,
    specialty_years = find_specialty_years(drug),
    first_usable_year = drug$first_usable_year,
    last_read_year = max(last_needed, min(drug$last_year, drug$generic_from - 1)),
    years_with_claims = max(min(drug$payment_years) - 2, drug$sold_from + 1,
                            drug$covered_from, 2013):last_needed,
    medicare_only = drug$doctors_from == "Medicare only",
    keep_unknown = drug$unlisted_doctors == "unknown", protocol = drug$protocol,
    maker_names = drug$maker_names, named_alone_years = drug$named_alone_years,
    launch_year = drug$sold_from,
    need_class_drug = drug$study_group == "class prescribers",
    has_class = length(drug$class_drugs) > 0, drug_in_class = drug$drug_in_class,
    labels = list(drug = drug$drug_name, class = drug$class_label,
                  related = drug$related_drug$label,
                  control = if (is.null(drug$control_drug$label)) "Control drug" else
                    drug$control_drug$label)))
}
