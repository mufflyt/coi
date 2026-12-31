#' Choose the drug for a payments and prescribing study
#'
#' Describes one drug so that run_drug_study() can repeat the mirabegron study with
#' it: what the drug is called, which drugs it belongs with, and which years can be
#' read. The years are worked out from when the drug was first sold, when Medicare
#' first covered it and when a generic arrived, by the rules of the locked
#' mirabegron plan. A choice that can't work is refused with the reason.
#'
#' Make these choices, and write them down with write_study_choices(), before any
#' answer for the drug is seen.
#'
#' @param drug_name Character. The name for tables, figures and folders.
#' @param brand_names Character. Every brand name, in any case, or NULL.
#' @param generic_names Character. Every generic name to count, or NULL to count the
#'   brands alone. A Medicare claim counts when its brand or its generic name
#'   matches.
#' @param sold_from Number. The year the drug was first sold in the United States.
#' @param class_label Character. What the class is called, in the singular, such as
#'   "bladder drug". NULL when there is no class.
#' @param class_drugs Character. Brand and generic names of the other drugs in the
#'   class. They define who is in the study group and are held constant. NULL when
#'   there is no class.
#' @param drug_in_class Logical. TRUE when the chosen drug belongs to that class.
#'   FALSE when the class only decides who is studied.
#' @param study_group Character. "class prescribers" keeps OBGYNs with a visible
#'   claim for the class in the baseline years. "all active" keeps every OBGYN with
#'   any visible drug.
#' @param protocol Character. "common" follows the frozen protocol in protocol/, which
#'   is the same for every drug. "mirabegron plan" keeps the rules locked on December
#'   25, 2026, for repeating that study.
#' @param doctors_from Character or NULL. Who counts as an OBGYN. "Medicare only" takes
#'   Medicare's specialty in its 2013 or 2014 files. "Medicare or the 2022 list" also
#'   takes a place on the reference list. NULL takes the protocol's rule, which is
#'   "Medicare only" for the common one.
#' @param unlisted_doctors Character or NULL. The subspecialty of a doctor the 2022 list
#'   doesn't hold: "unknown", or "general" as the mirabegron plan had it. NULL takes the
#'   protocol's rule, which is "unknown" for the common one.
#' @param maker_names Character or NULL. The company that sells the drug, in the words
#'   the payment files use. Its payments about other products are studied apart.
#' @param covered_from Number or NULL. The first year with Medicare Part D coverage,
#'   when that came after the launch.
#' @param generic_from Number or NULL. The year a generic arrived. The years read
#'   then stop before it.
#' @param payment_years Whole numbers or NULL. The years whose first payments count.
#'   NULL works them out.
#' @param last_year Number. The last year of files to use, 2013 to 2024. 2023 and
#'   2024 need the later Part D database.
#' @param baseline_years Whole numbers, before the first payment year. They say who is
#'   an OBGYN and who prescribes the class. NULL takes 2013 and 2014, or the last two
#'   years before a launch after 2015.
#' @param related_drug Named character or NULL. One other drug whose payments are
#'   adjusted for by themselves, usually the same company's or the closest rival's,
#'   as c(Vesicare = "vesicare", Vesicare = "solifenacin").
#' @param control_drug Named character. A drug that nobody promotes. A rise in it
#'   points to a change in patients.
#' @param leave_out_names Character. Names that contain one of the drug's names but
#'   are other products.
#' @param payment_must_say Named character or NULL. For a brand sold in several
#'   forms, the words a payment must hold, as c(premarin = "vag|cream").
#' @param ndc_codes Character or NULL. The drug's national drug codes, labeler and
#'   product only, as "50261-104". They are compared with the names on payments as a
#'   check. Payments are still counted by name.
#' @param named_alone_years Whole numbers or NULL. Payment years in which the drug was
#'   usually named alone. Doctors first paid then, about it alone, get an analysis of
#'   their own beside the main one.
#' @param match_names Character. "whole names" doesn't find a name inside another
#'   word. "anywhere" does, as the mirabegron code did.
#' @param count_combinations Logical. TRUE also counts products that hold one of the
#'   generic names together with another drug.
#' @param reason Character. Why this drug and these choices. It goes into the
#'   written record.
#' @param verbose Logical. TRUE logs the inputs, each step and the choices.
#'
#' @return A list of class "study_drug" with the tidied choices and payment_years,
#'   trend_years, first_usable_year and folder_name.
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @importFrom stringr str_squish str_to_lower
#' @export
#'
#' @examples
#' # 1. A drug sold since April 2021, read to the end of the 2024 files.
#' gemtesa <- choose_drug(
#'   drug_name = "Gemtesa",
#'   brand_names = "gemtesa",
#'   generic_names = "vibegron",
#'   sold_from = 2021,
#'   class_label = "bladder drug",
#'   class_drugs = bladder_drug_names(),
#'   drug_in_class = TRUE,
#'   study_group = "class prescribers",
#'   protocol = "common",
#'   doctors_from = "Medicare only",
#'   unlisted_doctors = "unknown",
#'   maker_names = "urovant",
#'   covered_from = NULL,
#'   generic_from = NULL,
#'   payment_years = NULL,
#'   last_year = 2024,
#'   baseline_years = 2019:2020,
#'   related_drug = c(Myrbetriq = "myrbetriq", Myrbetriq = "mirabegron"),
#'   control_drug = c(Nitrofurantoin = "nitrofurantoin"),
#'   leave_out_names = character(),
#'   payment_must_say = NULL,
#'   ndc_codes = NULL,
#'   named_alone_years = NULL,
#'   match_names = "whole names",
#'   count_combinations = FALSE,
#'   reason = "The newer drug in the same class",
#'   verbose = TRUE
#' )
#' #> [drug_study] First payments counted: 2021 to 2023
#' #> [drug_study] Earlier trend read for first payments in 2022 to 2023
#' gemtesa$payment_years
#' #> [1] 2021 2022 2023
#'
#' # 2. An older brand, stopped before its generic arrived in 2019.
#' vesicare <- choose_drug(
#'   drug_name = "Vesicare",
#'   brand_names = "vesicare",
#'   generic_names = "solifenacin",
#'   sold_from = 2005,
#'   class_label = "bladder drug",
#'   class_drugs = bladder_drug_names(),
#'   drug_in_class = TRUE,
#'   study_group = "class prescribers",
#'   protocol = "common",
#'   doctors_from = "Medicare only",
#'   unlisted_doctors = "unknown",
#'   maker_names = "astellas",
#'   covered_from = NULL,
#'   generic_from = 2019,
#'   payment_years = NULL,
#'   last_year = 2022,
#'   baseline_years = 2013:2014,
#'   related_drug = c(Myrbetriq = "myrbetriq", Myrbetriq = "mirabegron"),
#'   control_drug = c(Nitrofurantoin = "nitrofurantoin"),
#'   leave_out_names = character(),
#'   payment_must_say = NULL,
#'   ndc_codes = NULL,
#'   named_alone_years = NULL,
#'   match_names = "whole names",
#'   count_combinations = FALSE,
#'   reason = "Does the pattern hold for an older brand?",
#'   verbose = FALSE
#' )
#' vesicare$payment_years
#' #> [1] 2015 2016 2017
#'
#' # 3. A brand with a tablet and a cream, where only the cream should count,
#' #    and a class that most OBGYNs prescribe.
#' premarin_cream <- choose_drug(
#'   drug_name = "Premarin cream",
#'   brand_names = "premarin",
#'   generic_names = NULL,
#'   sold_from = 1978,
#'   class_label = "vaginal estrogen",
#'   class_drugs = c("estrace", "estring", "vagifem", "yuvafem", "imvexxy"),
#'   drug_in_class = TRUE,
#'   study_group = "all active",
#'   protocol = "common",
#'   doctors_from = "Medicare only",
#'   unlisted_doctors = "unknown",
#'   maker_names = "pfizer",
#'   covered_from = NULL,
#'   generic_from = NULL,
#'   payment_years = 2016:2019,
#'   last_year = 2022,
#'   baseline_years = 2013:2014,
#'   related_drug = NULL,
#'   control_drug = c(Nitrofurantoin = "nitrofurantoin"),
#'   leave_out_names = "premarin iv",
#'   payment_must_say = c(premarin = "vag|cream"),
#'   ndc_codes = NULL,
#'   named_alone_years = NULL,
#'   match_names = "whole names",
#'   count_combinations = FALSE,
#'   reason = "Payments about the cream only. Claims mix cream and tablets",
#'   verbose = FALSE
#' )
#' premarin_cream$trend_years
#' #> [1] 2016 2017 2018 2019
choose_drug <- function(drug_name, brand_names, generic_names, sold_from,
                        class_label = NULL, class_drugs = NULL, drug_in_class = TRUE,
                        study_group = "class prescribers", protocol = "common",
                        doctors_from = NULL, unlisted_doctors = NULL,
                        maker_names = NULL, covered_from = NULL,
                        generic_from = NULL, payment_years = NULL, last_year = 2022,
                        baseline_years = NULL, related_drug = NULL,
                        control_drug = c(Nitrofurantoin = "nitrofurantoin"),
                        leave_out_names = character(), payment_must_say = NULL,
                        ndc_codes = NULL, named_alone_years = NULL,
                        match_names = "whole names", count_combinations = FALSE,
                        reason = "", verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(drug_name), nzchar(trimws(drug_name)),
                          assertthat::is.string(reason), assertthat::is.flag(verbose))
  assertthat::assert_that(assertthat::is.flag(drug_in_class),
                          assertthat::is.flag(count_combinations))
  assertthat::assert_that(study_group %in% c("class prescribers", "all active"),
    msg = "study_group must be \"class prescribers\" or \"all active\"")
  assertthat::assert_that(protocol %in% c("common", "mirabegron plan"),
    msg = "protocol must be \"common\" or \"mirabegron plan\"")
  if (is.null(doctors_from)) doctors_from <- if (protocol == "common")
    "Medicare only" else "Medicare or the 2022 list"
  if (is.null(unlisted_doctors)) unlisted_doctors <- if (protocol == "common")
    "unknown" else "general"
  assertthat::assert_that(
    doctors_from %in% c("Medicare or the 2022 list", "Medicare only"),
    msg = "doctors_from must be \"Medicare or the 2022 list\" or \"Medicare only\"")
  assertthat::assert_that(unlisted_doctors %in% c("unknown", "general"),
    msg = "unlisted_doctors must be \"unknown\" or \"general\"")
  assertthat::assert_that(match_names %in% c("whole names", "anywhere"),
    msg = "match_names must be \"whole names\" or \"anywhere\"")
  log_step(verbose, "Drug: ", drug_name, ". Brands: ", show_names(brand_names),
           ". Generics: ", show_names(generic_names))
  drug <- list(
    drug_name = trimws(drug_name),
    folder_name = gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(drug_name))),
    brand_names = tidy_names(brand_names, "brand_names"),
    generic_names = tidy_names(generic_names, "generic_names"),
    class_label = class_label, class_drugs = tidy_names(class_drugs, "class_drugs"),
    drug_in_class = drug_in_class, study_group = study_group,
    protocol = protocol, doctors_from = doctors_from,
    unlisted_doctors = unlisted_doctors,
    maker_names = tidy_names(maker_names, "maker_names"), sold_from = sold_from,
    covered_from = covered_from, generic_from = generic_from, last_year = last_year,
    baseline_years = baseline_years, related_drug = tidy_labels(related_drug),
    control_drug = tidy_labels(control_drug),
    leave_out_names = tidy_names(leave_out_names, "leave_out_names"),
    payment_must_say = payment_must_say, ndc_codes = tidy_codes(ndc_codes),
    named_alone_years = named_alone_years,
    match_names = match_names,
    count_combinations = count_combinations, reason = trimws(reason))
  drug <- check_names(drug, verbose)
  drug <- add_study_years(drug, payment_years, verbose)
  log_step(verbose, "Study group: ", describe_study_group(drug))
  structure(drug, class = "study_drug")
}

#' @noRd
show_names <- function(drug_names) {
  if (length(drug_names) == 0) "none" else paste(unique(drug_names), collapse = ", ")
}

#' @noRd
tidy_names <- function(drug_names, argument_name) {
  if (length(drug_names) == 0) return(character())
  assertthat::assert_that(is.character(drug_names), !anyNA(drug_names),
                          msg = paste(argument_name, "must hold names"))
  tidied <- unique(stringr::str_squish(stringr::str_to_lower(drug_names)))
  assertthat::assert_that(all(nzchar(tidied)),
                          msg = paste(argument_name, "holds an empty name"))
  assertthat::assert_that(all(nchar(tidied) >= 3), msg = paste(
    argument_name, "holds a name under three letters, which would match too much:",
    paste(tidied[nchar(tidied) < 3], collapse = ", ")))
  tidied
}

# National drug codes as labeler and product, "50261-104", without the package.
#' @importFrom stringr str_detect str_squish
#' @noRd
tidy_codes <- function(ndc_codes) {
  if (length(ndc_codes) == 0) return(character())
  assertthat::assert_that(is.character(ndc_codes),
    all(stringr::str_detect(stringr::str_squish(ndc_codes), "^[0-9]{4,5}-[0-9]{3,4}$")),
    msg = "ndc_codes takes the labeler and product parts of a code, such as \"50261-104\"")
  unique(stringr::str_squish(ndc_codes))
}

# One label with its names, from c(Vesicare = "vesicare", Vesicare = "solifenacin").
#' @noRd
tidy_labels <- function(labelled_names) {
  if (length(labelled_names) == 0) return(list(label = NULL, names = character()))
  label <- if (is.null(names(labelled_names))) stringr::str_to_title(labelled_names[1]) else
    names(labelled_names)[1]
  assertthat::assert_that(length(unique(names(labelled_names))) <= 1,
    msg = "related_drug and control_drug each take one drug, under one label")
  list(label = unname(label), names = tidy_names(unname(labelled_names), label))
}

#' @noRd
check_names <- function(drug, verbose) {
  own_names <- c(drug$brand_names, drug$generic_names)
  assertthat::assert_that(length(own_names) > 0,
    msg = "Give at least one brand or generic name, or nothing can be counted")
  if (length(drug$generic_names) == 0) {
    log_step(verbose, "Only brand names are counted. Claims for the generic aren't")
  }
  if (length(drug$brand_names) == 0) {
    log_step(verbose, "No brand name. Companies pay about brands, so few payments ",
             "may be found")
  }
  repeated <- intersect(drug$class_drugs, own_names)
  if (length(repeated) > 0) {
    log_step(verbose, "Taken off the class list, because they are the drug itself: ",
             show_names(repeated))
  }
  drug$class_drugs <- setdiff(drug$class_drugs, own_names)
  assertthat::assert_that(!any(drug$related_drug$names %in% own_names),
                          msg = "The related drug is the chosen drug")
  assertthat::assert_that(
    !any(drug$control_drug$names %in% c(own_names, drug$class_drugs)),
    msg = "The control drug is the chosen drug or in its class. Pick another one")
  assertthat::assert_that(
    length(drug$class_drugs) > 0 || drug$study_group == "all active",
    msg = "With no class_drugs, set study_group to \"all active\"")
  if (length(drug$class_drugs) == 0) drug$class_label <- drug$drug_name
  assertthat::assert_that(assertthat::is.string(drug$class_label),
                          msg = "Give the class a class_label")
  assertthat::assert_that(is.null(drug$payment_must_say) ||
    (is.character(drug$payment_must_say) && !is.null(names(drug$payment_must_say))),
    msg = "payment_must_say needs a drug name for each rule")
  if (!is.null(drug$payment_must_say)) {
    names(drug$payment_must_say) <- tolower(names(drug$payment_must_say))
  }
  assertthat::assert_that(all(names(drug$payment_must_say) %in% own_names),
    msg = "payment_must_say names something that isn't one of the drug's names")
  drug
}

# The years, by the rules behind the locked plan:
#  - a first payment counts from 2015, after the clean period to December 2014
#  - prescribing is read the year after, so the last payment year is one before the
#    last file, and the year after must come before a generic
#  - the year before the payment must be one in which the files could show the drug,
#    or the last one before its launch, when nobody could prescribe it
#  - the earlier trend needs one more such year
#' @noRd
add_study_years <- function(drug, payment_years, verbose) {
  one_year <- \(year) is.null(year) || (is.numeric(year) && length(year) == 1 &&
                                          !is.na(year) && year == round(year))
  assertthat::assert_that(one_year(drug$sold_from), !is.null(drug$sold_from),
    one_year(drug$covered_from), one_year(drug$generic_from),
    msg = "sold_from, covered_from and generic_from each take one year, such as 2012")
  assertthat::assert_that(one_year(drug$last_year), drug$last_year %in% 2013:2024,
    msg = "last_year must be in 2013 to 2024, the years the files cover")
  drug$first_usable_year <- max(2013, drug$sold_from - 1, drug$covered_from)
  possible <- seq(2015, length.out = max(0, min(drug$last_year - 1,
                                               drug$generic_from - 2) - 2014))
  possible <- possible[possible - 1 >= drug$first_usable_year]
  if (length(possible) == 0) {
    needed <- max(2015, drug$first_usable_year + 1) + 1
    stop("No payment year can be read for ", drug$drug_name, ". The first one would ",
         "need Medicare files for ", needed, ", and last_year is ", drug$last_year,
         if (!is.null(drug$generic_from)) paste0(", with a generic from ",
                                                 drug$generic_from),
         ".", call. = FALSE)
  }
  if (is.null(payment_years)) payment_years <- possible
  check_payment_years(drug, payment_years)
  drug$payment_years <- sort(unique(as.integer(payment_years)))
  drug$trend_years <- drug$payment_years[
    drug$payment_years - 2 >= drug$first_usable_year]
  if (is.null(drug$baseline_years)) drug$baseline_years <- choose_baseline_years(drug)
  assertthat::assert_that(is.numeric(drug$baseline_years),
    length(drug$baseline_years) > 0, all(drug$baseline_years >= 2013),
    msg = "baseline_years can't start before 2013, the first year of the files")
  assertthat::assert_that(max(drug$baseline_years) < min(drug$payment_years),
    msg = "baseline_years must end before the first payment year")
  assertthat::assert_that(all(drug$named_alone_years %in% drug$payment_years),
                          msg = "named_alone_years must be among the payment years")
  log_study_years(drug, verbose)
  drug
}

# The years that describe the doctors: 2013 and 2014, or under the common protocol the
# last two before a later launch. The mirabegron plan reads 2013 and 2014 for every drug.
#' @noRd
choose_baseline_years <- function(drug) {
  launched_later <- drug$protocol == "common" && drug$sold_from > 2015
  if (launched_later) (drug$sold_from - 2):(drug$sold_from - 1) else 2013:2014
}

#' @noRd
check_payment_years <- function(drug, payment_years) {
  assertthat::assert_that(is.numeric(payment_years), length(payment_years) > 0,
                          all(payment_years == round(payment_years)),
                          msg = "payment_years must hold whole years")
  assertthat::assert_that(min(payment_years) >= 2015, msg = paste(
    "First payments can count from 2015. Payments were first published in August",
    "2013, and the months to December 2014 show who had already been paid"))
  assertthat::assert_that(max(payment_years) < drug$last_year, msg = paste0(
    "Payments in ", max(payment_years), " need prescribing in ",
    max(payment_years) + 1, ", and last_year is ", drug$last_year))
  assertthat::assert_that(min(payment_years) - 1 >= drug$first_usable_year,
    msg = paste("The files can't show", drug$drug_name, "early enough. The first",
                "payment year that can count is", drug$first_usable_year + 1))
}

#' @noRd
log_study_years <- function(drug, verbose) {
  span <- \(years) paste(unique(range(years)), collapse = " to ")
  log_step(verbose, "First payments counted: ", span(drug$payment_years))
  log_step(verbose, if (length(drug$trend_years) == 0) paste(
    "The earlier trend can't be checked in these years, so any answer will be",
    "descriptive only") else paste("Earlier trend read for first payments in",
                                   span(drug$trend_years)))
  if (drug$sold_from < 2013) {
    log_step(verbose, "Sold since ", drug$sold_from, ". Payments before August 2013 ",
             "were never published, so a \"first\" payment is the first one after ",
             "none from August 2013 to December 2014")
  }
  if (!is.null(drug$generic_from) && max(drug$payment_years) + 1 >= drug$generic_from) {
    log_step(verbose, "A generic arrived in ", drug$generic_from, ", inside the years ",
             "read. Companies often stop paying then, and prescribing can move")
  }
  if (drug$last_year > 2022) {
    log_step(verbose, "Needs the 2023 and 2024 Part D files by drug")
  }
}

#' @noRd
describe_study_group <- function(drug) {
  years <- paste(unique(range(drug$baseline_years)), collapse = " to ")
  if (drug$study_group == "all active") {
    return("every OBGYN with a visible Medicare drug in the years compared")
  }
  paste0("OBGYNs with a visible ", drug$class_label, " claim in ", years)
}
