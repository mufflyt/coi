# The common protocol. It is the same for every drug, and its text is saved in
# protocol/common_protocol_v3.md. A test stops any change to these words. A change needs a
# version 4 beside this one. Version 1 was never used on the real files, and version 2 only
# for the Estring checks that ended that study before any answer. Their files stay.
#' @noRd
frozen_protocol <- function() {
  list(version = 3, fingerprint = "4be4422f4498d65719060939cc68cf5e")
}

#' @noRd
describe_protocol <- function(rules) {
  limits <- validity_limits()
  go <- rules$go_limits
  say <- \(...) paste0("- ", ...)
  c("### The question", "",
    say("After an OBGYN's first industry payment that names the drug, is the doctor more ",
        "likely to have at least 11 Medicare Part D claims for it in the next calendar ",
        "year, compared with similar OBGYNs not paid about it?"),
    say("The answer is an association. The files can't show that a payment caused ",
        "prescribing"),
    "", "### Who is studied", "",
    say("An OBGYN is a doctor whose specialty in Medicare's Part D files of the drug's ",
        "baseline years is one of: ", paste(rules$obgyn_specialties, collapse = ", "),
        ". No other list lets a doctor in"),
    say("The 2022 list of OBGYNs gives subspecialty and gender only. It was made after ",
        "most of the years studied, so it is never needed for the answer. A doctor it lacks ",
        "keeps an unknown subspecialty and gender. Not being listed never makes a doctor ",
        "a generalist. The share unknown is reported for paid and comparison doctors"),
    say("The drug file names the class. The doctors studied have a visible claim for it ",
        "in the baseline years, unless the drug file says all active OBGYNs"),
    say("The baseline years are 2013 and 2014, or for a drug launched later the last two ",
        "years before its launch"),
    "", "### Payments and claims", "",
    say("A payment counts when one of its product fields names the drug as the drug file ",
        "spells it. The first one counts from January 2015, with none from August 2013 ",
        "to December 2014"),
    say("Payments that name the drug alone, payments that name it with other products, ",
        "other payments by the same company, and payments about other drugs of the class ",
        "are counted and studied apart"),
    say("Medicare hides counts of 1 to 10 claims. A hidden count means 0 to 10 and is ",
        "never read as none"),
    say("Nothing missing is filled in. An unknown subspecialty, gender or region is a ",
        "group of its own. A doctor without a Part D row in a year that a comparison ",
        "needs is left out of it, and counted as left out"),
    "", "### One main analysis for each drug", "",
    say("The change from the year before the payment to the year after it, against ",
        "doctors not yet paid by the end of the year after. Doctors must have a Part D ",
        "row in each of these years"),
    say("Doubly robust difference in differences, adjusted for subspecialty, gender, ",
        "region, and claims for the class and in all. Intervals at 95% from ",
        format(rules$bootstrap_samples, big.mark = ","), " samples of doctors, seed ",
        format(rules$random_seed, scientific = FALSE)),
    "", "### Checks on the real files before any answer", "",
    say("The validate step runs after the choices are written down and before the full ",
        "step, which refuses to start without it. It reads prescribing after a payment ",
        "once, as one number for paid and comparison doctors together, and never shows ",
        "the two apart"),
    say("It must find: the same paid doctors and prescribers when they are counted a ",
        "second way, no repeated doctor-years, and no visible count under 11 claims"),
    say("It asks for a closer look when: fewer than ", 100 * limits$valid_npi,
        "% of NPIs have a valid check digit, last names agree for fewer than ",
        100 * limits$same_name, "% of linked doctors, fewer than ",
        100 * limits$right_year, "% of payments fall in their own program year, more ",
        "than ", 100 * limits$looks_repeated, "% of the drug's payments look repeated, ",
        "fewer than ", 100 * limits$own_maker, "% come from the drug's own company, ",
        "fewer than ", 100 * limits$same_specialty, "% of paid doctors are OBGYNs in the ",
        "payment files too, any payment names the drug only as a device, or more than ",
        100 * limits$code_only, "% of its payments carry its product code and not its ",
        "name"),
    say("A payment counts by its product names. Where the drug file gives national drug ",
        "codes (NDC), names and codes are compared, because a payment may name only a ",
        "kind of drug. Medicare's file of claims by drug has no such code"),
    say("It reports how many doctors were left out at each step and why, what is missing ",
        "for paid and comparison doctors, and payments and prescribing before the first ",
        "payment"),
    say("When a check leads to a change, the drug's choices get a new version with the ",
        "reason before the full step"),
    "", "### Go or stop, before any answer", "",
    say("These limits were set after Estring stopped. For the next drug, Imvexxy, only ",
        "two totals were known then: how many OBGYNs were ever paid about it, and how many ",
        "visibly prescribed it. A drug that fails a limit is reported with its counts, and ",
        "its full step doesn't start"),
    say("Overlap. The study stops when fewer than ", 100 * go$alone_stop, "% of newly ",
        "paid doctors have first payments that name the drug alone. From ",
        100 * go$alone_stop, "% to under ", 100 * go$alone_go, "%, nothing is said about ",
        "the drug by itself unless the analysis of doctors named alone points the same ",
        "way as the main one"),
    say("Contact before. The study stops when more than ", 100 * go$company_stop, "% of ",
        "newly paid doctors had another payment from the same company the year before, ",
        "read in payment years after one in which the files hold any of its payments. ",
        "Above ", 100 * go$company_go, "%, the answer is read beside the analysis of ",
        "doctors new to the company"),
    say("Size. The study stops with fewer than ", rules$smallest_paid_group, " newly paid ",
        "doctors kept, or fewer than ", go$visible_after, " doctors on both sides ",
        "together with visible claims the year after"),
    say("Power. The study stops when the smallest difference it would find, with ",
        100 * go$power, "% power at a ", 100 * go$level, "% level, is larger than the ",
        "share of all these doctors who visibly prescribe the drug the year after. It ",
        "could then miss even a doubling. The level is 5% shared by ten drugs. The ",
        "standard error comes from the share whose visible prescribing changed, for both ",
        "sides together, times ", go$allow_for_weights, " for the weighting"),
    "", "### Analyses beside the main one", "",
    say("The earlier trend: the same doctors from two years before the payment to the ",
        "year before"),
    say("Without anything from the 2022 list, and with unlisted doctors counted as ",
        "generalists. Their unknown gender marks almost the same doctors, so the second one ",
        "is also run with gender left out. The answer depends on the list if any of these ",
        "changes sign, or moves by more than half of the main difference"),
    say("Generalists read by themselves, with and without the unlisted doctors"),
    say("Which way it runs: whether visible prescribing, and new visible prescribing, in ",
        "one year goes with a first payment in the next, whether payments about other ",
        "products come first, and the main analysis among doctors with no visible claim in ",
        "the two years before. Here the claims adjusted for leave out the drug's own"),
    say("Named alone or with other products, doctors new to the company on both sides, ",
        "the same company's other payments, payments ",
        "about the rest of the class, and first payments from 2017 on with none in any ",
        "earlier year"),
    say("The six sensitivity analyses of the mirabegron plan and its later additions. ",
        "None of these replaces the main analysis, and their intervals aren't corrected ",
        "for their number"),
    "", "### Several drugs", "",
    say("The family is the main analysis of every drug tried, counted in ",
        "protocol/drugs_tried.csv, with mirabegron and with drugs that gave no estimate"),
    say("Holm's method over that number, at 5% in all. A drug's result counts as a clear ",
        "difference only when its corrected p value is under 0.05 and the earlier trend ",
        "allows it"),
    say("A drug is added to the count before its choices are written down, and never ",
        "taken off"),
    "", "### How an answer is read", "",
    say("No estimate with fewer than ", rules$smallest_subgroup, " doctors on either ",
        "side, or fewer than ", rules$smallest_prescribers, " who visibly prescribe the ",
        "drug. A pilot with fewer than ", rules$smallest_paid_group, " newly paid doctors"),
    say("Descriptive only, if the earlier trend can't be checked, if its interval leaves ",
        "out zero, or if it is over half the main difference"),
    say("\"Associated with\" or \"followed by\", never \"caused\""),
    "", "### What is always reported", "",
    say("Every estimate with its 95% interval and the number of doctors on each side. ",
        "Never a p value or \"significant\" alone"),
    say("The doctors left out at each step, for paid and comparison doctors, and what is ",
        "missing"),
    say("Groups of 1 to 10 doctors are put in words"),
    "", "### Changes", "",
    say("What differs between drugs is in the drug's own file in drugs/, and nowhere else"),
    say("A change to this text makes a new version. Earlier versions of this text, of the ",
        "code and of each drug's choices stay as they are"))
}

#' Write the common protocol to a file
#'
#' Saves the protocol that every new drug follows, with its fingerprint. It refuses to
#' write over an earlier file, so that a frozen version stays as it was.
#'
#' @param protocol_path Character. The file to write.
#' @param rules List from study_rules().
#' @param frozen_at Date-time. When the protocol was frozen.
#' @param verbose Logical. TRUE logs the fingerprint and the file's path.
#'
#' @return Invisibly, the path of the file.
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @export
#'
#' @examples
#' # 1. The frozen version, in a folder of your choice.
#' protocol_file <- file.path(tempdir(), "common_protocol_v3.md")
#' unlink(protocol_file)
#' write_common_protocol(
#'   protocol_path = protocol_file, rules = study_rules(),
#'   frozen_at = as.POSIXct("2026-12-28 19:00", tz = "America/New_York"),
#'   verbose = TRUE)
#' #> [drug_study] Wrote the common protocol, version 3, to <folder>
#'
#' # 2. A second try leaves the first file alone.
#' try(write_common_protocol(
#'   protocol_path = protocol_file, rules = study_rules(),
#'   frozen_at = Sys.time(), verbose = FALSE))
#' #> Error : There is a protocol in this file already. ...
#'
#' # 3. Rules for a rehearsal, in a file of their own. The fingerprint differs.
#' write_common_protocol(
#'   protocol_path = tempfile(fileext = ".md"),
#'   rules = study_rules(bootstrap_samples = 25), frozen_at = Sys.time(),
#'   verbose = FALSE)
write_common_protocol <- function(protocol_path = "protocol/common_protocol_v3.md",
                                  rules = study_rules(), frozen_at = Sys.time(),
                                  verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(protocol_path), is.list(rules),
                          assertthat::is.flag(verbose))
  assertthat::assert_that(!file.exists(protocol_path), msg = paste(
    "There is a protocol in this file already. A frozen version isn't written over.",
    "Give a new file"))
  protocol_lines <- describe_protocol(rules)
  fingerprint <- fingerprint_of(protocol_lines)
  dir.create(dirname(protocol_path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(c(
    paste0("# Common protocol for payments and prescribing studies, version ",
           frozen_protocol()$version), "",
    paste("Frozen", format(frozen_at, "%B %d, %Y, %H:%M %Z")), "", protocol_lines, "",
    paste("Fingerprint:", fingerprint))), protocol_path, useBytes = TRUE)
  log_step(verbose, "Protocol fingerprint: ", fingerprint)
  log_step(verbose, "Wrote the common protocol, version ", frozen_protocol()$version,
           ", to ", normalizePath(protocol_path))
  invisible(protocol_path)
}

# The rules a drug has changed from the frozen ones, in words, or "none".
#' @noRd
list_rule_changes <- function(drug, rules) {
  frozen <- study_rules()
  numbers <- names(frozen)[seq_len(7)]
  changed <- numbers[!vapply(numbers, \(rule) isTRUE(all.equal(rules[[rule]],
                                                              frozen[[rule]])),
                             logical(1))]
  changes <- c(
    if (length(changed) > 0) paste(changed, format(unlist(rules[changed]), trim = TRUE,
                                                   scientific = FALSE), sep = " = "),
    list_limit_changes(rules$go_limits, frozen$go_limits),
    if (drug$doctors_from != "Medicare only") paste("doctors_from =", drug$doctors_from),
    if (drug$unlisted_doctors != "unknown") paste("unlisted_doctors =",
                                                  drug$unlisted_doctors))
  if (length(changes) == 0) "none" else paste(changes, collapse = ", ")
}

#' @noRd
list_limit_changes <- function(limits, frozen_limits) {
  changed <- names(frozen_limits)[!vapply(names(frozen_limits), \(limit) isTRUE(
    all.equal(limits[[limit]], frozen_limits[[limit]])), logical(1))]
  if (length(changed) > 0) paste(changed, unlist(limits[changed]), sep = " = ")
}

# Every drug whose study was set up, one row each. The number of rows is the number of
# tests in Holm's correction.
#' @importFrom assertthat assert_that
#' @importFrom readr read_csv
#' @noRd
read_drugs_tried <- function(tried_path = "protocol/drugs_tried.csv") {
  assertthat::assert_that(file.exists(tried_path),
                          msg = paste("No list of the drugs tried at", tried_path))
  tried <- readr::read_csv(tried_path, show_col_types = FALSE)
  assertthat::assert_that("drug" %in% names(tried),
                          msg = "The list of drugs tried needs a drug column")
  assertthat::assert_that(!anyDuplicated(tolower(tried$drug)),
                          msg = "A drug is on the list of drugs tried twice")
  tried
}

# A study under the common protocol shows its real-data checks first. The full step looks
# for their table and for the same choices.
#' @noRd
confirm_validated <- function(drug, fingerprint, validation_folder, verbose) {
  if (drug$protocol != "common") return(invisible(TRUE))
  checks_path <- file.path(validation_folder, "validity_checks.csv")
  if (!file.exists(checks_path)) stop(
    "Run the validate step first and read its tables. The common protocol asks for the ",
    "real-data checks before any answer. None are in ", validation_folder, call. = FALSE)
  checked <- readr::read_csv(checks_path, show_col_types = FALSE)
  if (!all(checked$choices_fingerprint %in% fingerprint)) stop(
    "The checks in ", validation_folder, " belong to other choices. Run validate again ",
    "with a new folder.", call. = FALSE)
  if (any(checked$finding %in% "stop")) stop(
    "A check on the real files must pass before the full step: ",
    paste(checked$check[checked$finding %in% "stop"], collapse = ", "), call. = FALSE)
  log_step(verbose, "The real-data checks were run for these choices")
  invisible(TRUE)
}
