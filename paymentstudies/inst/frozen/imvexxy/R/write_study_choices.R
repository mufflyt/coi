#' Write down a study's choices before its answer is seen
#'
#' Saves everything that was chosen for a drug, and how the answer will be read, in a
#' dated text file. The full step of run_drug_study() needs this file and stops when
#' the drug or the rules no longer match it. A later change is added below the first
#' version with its reason, and nothing is erased.
#'
#' The locked plan was written before the mirabegron results. A new drug is chosen
#' after them, so its file should say what was already known.
#'
#' @param drug A drug from choose_drug() or ready_made_drug().
#' @param rules List from study_rules().
#' @param choices_path Character or NULL. Where to write. NULL uses
#'   studies/<drug>/choices.md.
#' @param already_known Character. What had been seen about this drug when the
#'   choices were made, such as an earlier look at the same files.
#' @param change_reason Character or NULL. Needed only to change choices already
#'   written down.
#' @param written_at Date-time. When the choices were made.
#' @param verbose Logical. TRUE logs the choices and the file's path.
#'
#' @return Invisibly, the path of the file.
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @export
#'
#' @examples
#' # 1. Before a first run.
#' gemtesa <- ready_made_drug("vibegron", last_year = 2024, verbose = FALSE)
#' choices_file <- file.path(tempdir(), "gemtesa", "choices.md")
#' write_study_choices(
#'   drug = gemtesa,
#'   rules = study_rules(),
#'   choices_path = choices_file,
#'   already_known = "The mirabegron result. Nothing about Gemtesa.",
#'   change_reason = NULL,
#'   written_at = as.POSIXct("2027-01-04 09:00", tz = "America/New_York"),
#'   verbose = TRUE
#' )
#' #> [drug_study] Wrote the choices for Gemtesa to <folder>/gemtesa/choices.md
#'
#' # 2. The same choices again change nothing.
#' write_study_choices(
#'   drug = gemtesa, rules = study_rules(), choices_path = choices_file,
#'   already_known = "", change_reason = NULL, written_at = Sys.time(),
#'   verbose = TRUE
#' )
#' #> [drug_study] These choices are already written down. Nothing changed
#'
#' # 3. A change, with its reason. Both versions stay in the file.
#' fewer_years <- ready_made_drug("vibegron", last_year = 2022, verbose = FALSE)
#' write_study_choices(
#'   drug = fewer_years, rules = study_rules(), choices_path = choices_file,
#'   already_known = "Still nothing about Gemtesa.",
#'   change_reason = "The 2023 and 2024 files couldn't be downloaded",
#'   written_at = Sys.time(), verbose = FALSE
#' )
write_study_choices <- function(drug, rules = study_rules(), choices_path = NULL,
                                already_known = "", change_reason = NULL,
                                written_at = Sys.time(), verbose = TRUE) {
  assertthat::assert_that(inherits(drug, "study_drug"),
                          msg = "Make the drug with choose_drug() or ready_made_drug()")
  assertthat::assert_that(is.list(rules), assertthat::is.string(already_known),
                          is.null(change_reason) || assertthat::is.string(change_reason),
                          assertthat::is.flag(verbose))
  if (is.null(choices_path)) choices_path <- study_file(drug, "choices.md")
  choice_lines <- describe_choices(drug, rules)
  fingerprint <- fingerprint_of(choice_lines)
  earlier <- if (file.exists(choices_path)) readLines(choices_path, encoding = "UTF-8")
  if (identical(last_fingerprint(earlier), fingerprint)) {
    log_step(verbose, "These choices are already written down. Nothing changed")
    return(invisible(choices_path))
  }
  assertthat::assert_that(is.null(earlier) || !is.null(change_reason), msg = paste(
    "Other choices are already written down in", choices_path,
    "- give a change_reason to add a new version below them"))
  version <- sum(grepl("^## Version ", earlier)) + 1
  results_seen <- file.exists(file.path(dirname(choices_path), "tables",
                                        "estimates.csv"))
  new_lines <- c(
    if (is.null(earlier)) paste("# Choices for the", drug$drug_name, "study"), "",
    paste0("## Version ", version, ", ", format(written_at, "%B %d, %Y, %H:%M %Z")), "",
    if (!is.null(change_reason)) c(paste("Why it changed:", change_reason), ""),
    paste("Results for this drug already saved beside this file:",
          if (results_seen) "yes" else "no"),
    paste("Already known:", if (nzchar(already_known)) already_known else "not stated"),
    "", choice_lines, "", paste("Fingerprint:", fingerprint))
  dir.create(dirname(choices_path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(c(earlier, new_lines)), choices_path, useBytes = TRUE)
  log_step(verbose, "Wrote the choices for ", drug$drug_name, " to ",
           normalizePath(choices_path))
  invisible(choices_path)
}

#' @noRd
study_file <- function(drug, ...) file.path("studies", drug$folder_name, ...)

# Every choice in words, in a fixed order, so that the same choices always give the
# same lines and the same fingerprint.
#' @noRd
describe_choices <- function(drug, rules) {
  span <- \(years) if (length(years) == 0) "none" else
    paste(unique(range(years)), collapse = " to ")
  or_none <- \(value) if (length(value) == 0) "none" else paste(value, collapse = ", ")
  say <- \(title, ...) paste0("- ", title, ": ", ...)
  c("### The drug", "",
    say("Drug", drug$drug_name), say("Why", if (nzchar(drug$reason)) drug$reason else
      "not stated"),
    say("Brand names counted", or_none(drug$brand_names)),
    say("Generic names counted", or_none(drug$generic_names)),
    say("Names left out", or_none(drug$leave_out_names)),
    say("Combination products counted", if (drug$count_combinations) "yes" else "no"),
    say("Names are matched", drug$match_names),
    say("Words a payment must hold", if (length(drug$payment_must_say) == 0) "none" else
      paste(names(drug$payment_must_say), drug$payment_must_say, sep = ": ",
            collapse = "; ")),
    if (length(drug$ndc_codes) > 0) say(
      "Product codes (NDC) looked for beside the name, as a check only",
      paste(drug$ndc_codes, collapse = ", ")),
    say("Class", drug$class_label, if (drug$drug_in_class) "" else
      ", which the drug isn't part of"),
    say("Other drugs in the class", or_none(drug$class_drugs)),
    say("Related drug", or_none(c(drug$related_drug$label, drug$related_drug$names))),
    say("Control drug", or_none(c(drug$control_drug$label, drug$control_drug$names))),
    say("First sold", drug$sold_from), say("Covered by Medicare from",
                                           or_none(drug$covered_from)),
    say("Generic from", or_none(drug$generic_from)),
    "", "### Doctors and years", "",
    say("Study group", describe_study_group(drug)),
    # Left out for the mirabegron study's own rule, so that choices written down before
    # there were two rules still match.
    if (drug$doctors_from == "Medicare only") say("Who counts as an OBGYN", paste(
      "Medicare gives the specialty as", paste(rules$obgyn_specialties, collapse = ", "),
      "in its", paste(find_specialty_years(drug), collapse = " or "),
      "files. The 2022 list adds nobody. It gives subspecialty and",
      if (drug$unlisted_doctors == "unknown")
        "gender, and a doctor it lacks stays unknown on both, never a generalist" else
        "gender, and a doctor it lacks counts as general, with gender unknown")),
    say("Doctors described in", span(drug$baseline_years)),
    say("No payment about the drug", "August 2013 to December 2014"),
    say("First payments counted", paste(drug$payment_years, collapse = ", ")),
    say("Earlier trend read for", or_none(drug$trend_years)),
    say("Last year of files", drug$last_year),
    if (drug$protocol == "common") c(
      say("The drug's company in the payment files", or_none(drug$maker_names)),
      "", "### Common protocol", "",
      say("Version", frozen_protocol()$version, ", fingerprint ",
          frozen_protocol()$fingerprint),
      say("Rules changed for this drug", list_rule_changes(drug, rules)),
      paste("- The real-data checks (validate) come before the full step, and only the",
            "main analysis enters the correction for the number of drugs tried")),
    "", "### Main analysis", "",
    paste("- After a doctor's first payment that names the drug: at least 11 claims for",
          "it in the next calendar year, against the year before the payment"),
    "- Compared with doctors not yet paid about it by the end of that next year",
    paste("- Adjusted for subspecialty, gender, region, and claims for the class and in",
          "all, doubly robust, with intervals from", rules$bootstrap_samples,
          "samples of doctors, seed", rules$random_seed),
    "", "### How it will be read", "",
    paste("- Under", rules$smallest_subgroup, "doctors on either side, or under",
          rules$smallest_prescribers, "who visibly prescribe it: no estimate"),
    paste("- Under", rules$smallest_paid_group,
          "newly paid doctors: a pilot estimate, no conclusion"),
    paste("- Descriptive only, if the earlier trend can't be checked, if its interval",
          "leaves out zero, or if it is over half the main difference"),
    if (length(drug$named_alone_years) > 0) paste(
      "- Beside it: doctors whose first payments, in",
      paste(drug$named_alone_years, collapse = " or "), "name the drug alone. This is",
      "read against the year before the payment and against the year before the launch.",
      "Nothing is said about the drug by itself unless both point the same way as the",
      "main analysis. Their later payments can still name other products"),
    "- A hidden count means 0 to 10 claims. It is never read as none",
    "- \"Associated with\" or \"followed by\", never \"caused\"",
    paste("- Dollar bands above", rules$dollar_bands_joined_above, "dollars are joined"),
    paste("- The added analyses are the ones first run for mirabegron. They were chosen",
          "after its results, and before any for this drug"))
}

#' @noRd
fingerprint_of <- function(choice_lines) {
  text_file <- tempfile(fileext = ".txt")
  on.exit(unlink(text_file))
  connection <- file(text_file, "wb")
  writeLines(enc2utf8(choice_lines), connection, sep = "\n", useBytes = TRUE)
  close(connection)
  unname(tools::md5sum(text_file))
}

#' @noRd
last_fingerprint <- function(choice_file_lines) {
  found <- grep("^Fingerprint: ", choice_file_lines, value = TRUE)
  if (length(found) == 0) return(NULL)
  sub("^Fingerprint: ", "", found[length(found)])
}

# The full step goes on only when the choices were written down and still hold, and
# when the folder doesn't already hold results from other choices.
#' @importFrom readr read_csv
#' @noRd
confirm_choices <- function(drug, rules, choices_path, table_folder, verbose) {
  fingerprint <- fingerprint_of(describe_choices(drug, rules))
  if (!file.exists(choices_path)) stop(
    "Write the choices down before any result is seen: ",
    "write_study_choices(drug, choices_path = \"", choices_path, "\")", call. = FALSE)
  if (!identical(last_fingerprint(readLines(choices_path, encoding = "UTF-8")),
                 fingerprint)) stop(
    "The drug or the rules differ from the choices in ", choices_path, ". Put them ",
    "back, or write the new ones down with write_study_choices() and a change_reason.",
    call. = FALSE)
  reading_path <- file.path(table_folder, "reading.csv")
  if (file.exists(reading_path)) {
    saved <- readr::read_csv(reading_path, show_col_types = FALSE)$choices_fingerprint[1]
    if (!identical(saved, fingerprint)) stop(
      table_folder, " already holds results from other choices. Give another ",
      "table_folder, so that both can be compared.", call. = FALSE)
  }
  log_step(verbose, "The choices match ", choices_path)
  fingerprint
}
