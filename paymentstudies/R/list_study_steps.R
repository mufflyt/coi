#' List the steps of a study, in the order they run
#'
#' Each study is a chain of steps. The first one gives the main result, and the others
#' build on it. This says what each step does and which files it needs.
#'
#' @param study Character. "mirabegron" or "imvexxy".
#' @param steps Character or NULL. Only these steps. NULL lists all of them.
#' @param verbose Logical. TRUE logs the study and the steps to the console.
#'
#' @return A tibble with one row for each step: study, step, what_it_does,
#'   frozen_function (the study's own function), saved_folder (where the original run
#'   put its tables), needs_later_files (whether it reads the 2023 and 2024 Medicare
#'   files) and needs_step (the step that must run before it).
#'
#' @importFrom assertthat assert_that is.flag
#' @importFrom dplyr filter mutate
#' @importFrom readr read_csv
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' # 1. Every step of the mirabegron study.
#' list_study_steps(study = "mirabegron", steps = NULL, verbose = TRUE)$step
#' #> [paymentstudies] mirabegron: 9 steps
#' #> [1] "main"       "addendum_1" "addendum_2" "addendum_3" "addendum_4"
#' #> [6] "addendum_5" "addendum_6" "addendum_7" "addendum_8"
#'
#' # 2. What one step does.
#' list_study_steps(
#'   study = "mirabegron", steps = "addendum_5", verbose = FALSE
#' )$what_it_does
#' #> [1] "The update with 2023 and 2024"
#'
#' # 3. The two steps of the Imvexxy study, and what must come first.
#' list_study_steps(
#'   study = "imvexxy", steps = c("checks", "answer"), verbose = FALSE
#' )[c("step", "needs_step")]
#' #> The answer needs the checks to run first.
list_study_steps <- function(study = "mirabegron", steps = NULL, verbose = TRUE) {
  check_study_name(study)
  assertthat::assert_that(is.null(steps) || is.character(steps),
                          assertthat::is.flag(verbose))
  study_steps <- readr::read_csv(package_path("extdata", "study_steps.csv"),
                                 show_col_types = FALSE, col_types = "ccccccc") |>
    dplyr::filter(.data$study == !!study) |>
    dplyr::mutate(needs_later_files = .data$needs_later_files == "yes")
  unknown <- setdiff(steps, study_steps$step)
  assertthat::assert_that(length(unknown) == 0, msg = paste0(
    "No step called ", paste(unknown, collapse = ", "), ". The ", study, " study has: ",
    paste(study_steps$step, collapse = ", "), "."))
  if (!is.null(steps)) study_steps <- dplyr::filter(study_steps, .data$step %in% steps)
  tell_step(verbose, study, ": ", nrow(study_steps),
            if (nrow(study_steps) == 1) " step" else " steps")
  study_steps
}
