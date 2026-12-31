#' Rerun a finished study from the source files to the tables
#'
#' One command does what took a separate script and session for each step. It checks the
#' computer and the files, runs each step with the study's own unchanged code in a clean
#' R session, looks for doctor identifiers in what was written, compares the new tables
#' with the saved ones and writes down what the run used.
#'
#' Nothing is overwritten. The output folder must be new, or belong to an unfinished run
#' that you go on with. The databases are opened read-only. The random numbers and the
#' order of words are set the same way on every computer.
#'
#' @param study Character. "mirabegron" or "imvexxy".
#' @param reference_path Character. The list of OBGYNs. It holds NPIs, so keep it
#'   private. It is read where it is and never copied.
#' @param link_paths Character. The CSV files that pair a CMS profile ID with an NPI, in
#'   the original order. character() for none.
#' @param database_paths Named character. The DuckDB files: "payments", "partd" and
#'   "partd_later".
#' @param output_folder Character. A new folder for the tables and the run record.
#' @param steps Character or NULL. The steps to run, from list_study_steps(). A step that
#'   others need is added by itself. NULL runs the whole study.
#' @param samples Number. Samples of doctors behind each interval. The studies used
#'   1,000. Fewer is a practice run, and its tables aren't compared with the saved ones.
#' @param workers Number. Processors that share the samples in the Imvexxy study. The
#'   answer is the same with any number.
#' @param saved_folder Character or NULL. The folder that holds the original run's
#'   table folders. NULL compares the estimates that come with the package.
#' @param go_on Logical. TRUE goes on with an unfinished run in output_folder and skips
#'   the steps that finished. It stops if the files or the code changed.
#' @param fingerprint_databases Logical. TRUE also reads each whole database for its
#'   fingerprint. That takes some minutes for 20 GB.
#' @param smallest_database_bytes Number. A smaller database stops the run.
#' @param verbose Logical. TRUE logs the inputs, each step's own messages, the tables
#'   written and the comparison to the console. Nothing is logged to a file.
#'
#' @return Invisibly, a list: setup (the checks), steps (each step with its minutes),
#'   compared (one row for each table compared, or NULL for a practice run),
#'   same_answers (TRUE, FALSE or NA for a practice run), record (what the run used) and
#'   output_folder.
#'
#' @importFrom assertthat assert_that is.count is.flag is.number is.string
#' @importFrom purrr map walk
#' @importFrom readr write_csv
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Practice on invented doctors first. It takes less than a minute.
#' practice <- create_practice_files(
#'   study = "mirabegron", practice_folder = "practice", n_doctors = 1200,
#'   random_seed = 9, verbose = FALSE
#' )
#' tried <- rerun_study(
#'   study = "mirabegron",
#'   reference_path = practice$reference_path,
#'   link_paths = practice$link_paths,
#'   database_paths = practice$database_paths,
#'   output_folder = "practice/rerun",
#'   steps = "main",
#'   samples = 8,
#'   workers = 1,
#'   saved_folder = NULL,
#'   go_on = FALSE,
#'   fingerprint_databases = TRUE,
#'   smallest_database_bytes = 1000,
#'   verbose = TRUE
#' )
#' tried$steps$finding
#' #> [1] "finished"
#'
#' # 2. The whole mirabegron study on the real files, against every saved table.
#' real_files <- c(payments = "open_payments_merged_2013_2024.duckdb",
#'                 partd = "medicare_partd_v12.duckdb",
#'                 partd_later = "medicare_partd_2023_2024.duckdb")
#' mirabegron <- rerun_study(
#'   study = "mirabegron",
#'   reference_path = "private/obgyn_reference_list.csv",
#'   link_paths = c("CMS_Open_Payments_Profile_Supplement.csv",
#'                  "OP_Matched_smaller.csv"),
#'   database_paths = real_files,
#'   output_folder = "reruns/mirabegron_january",
#'   steps = NULL,
#'   samples = 1000,
#'   workers = 1,
#'   saved_folder = "Dropbox/myrbetriq_study",
#'   go_on = FALSE,
#'   fingerprint_databases = TRUE,
#'   smallest_database_bytes = 5e8,
#'   verbose = TRUE
#' )
#' mirabegron$same_answers
#' #> TRUE when every saved table came out the same.
#'
#' # 3. Go on with an Imvexxy run that was cut off, on six processors.
#' imvexxy <- rerun_study(
#'   study = "imvexxy",
#'   reference_path = "private/obgyn_reference_list.csv",
#'   link_paths = c("CMS_Open_Payments_Profile_Supplement.csv",
#'                  "OP_Matched_smaller.csv"),
#'   database_paths = real_files,
#'   output_folder = "reruns/imvexxy_january",
#'   steps = c("checks", "answer"),
#'   samples = 1000,
#'   workers = 6,
#'   saved_folder = "Dropbox/myrbetriq_study/imvexxy_v6",
#'   go_on = TRUE,
#'   fingerprint_databases = FALSE,
#'   smallest_database_bytes = 5e8,
#'   verbose = TRUE
#' )
#' imvexxy$compared[imvexxy$compared$finding != "same", ]
#' #> No row when all is the same.
#' }
rerun_study <- function(study = "mirabegron", reference_path, link_paths = character(),
                        database_paths, output_folder, steps = NULL, samples = 1000,
                        workers = 1, saved_folder = NULL, go_on = FALSE,
                        fingerprint_databases = FALSE, smallest_database_bytes = 5e8,
                        verbose = TRUE) {
  check_study_name(study)
  assertthat::assert_that(assertthat::is.string(output_folder),
                          assertthat::is.count(samples), assertthat::is.count(workers),
                          assertthat::is.flag(go_on),
                          assertthat::is.flag(fingerprint_databases),
                          assertthat::is.flag(verbose))
  assertthat::assert_that(is.null(saved_folder) || dir.exists(saved_folder),
                          msg = "saved_folder must be a folder that exists, or NULL.")
  study_steps <- add_needed_steps(study, steps)
  tell_step(verbose, "Rerunning the ", study, " study. Steps: ",
            paste(study_steps$step, collapse = ", "), ". Samples: ", samples,
            ". Tables go to: ", output_folder)
  setup <- check_rerun_setup(study, reference_path, link_paths, database_paths,
                             study_steps$step, smallest_database_bytes, verbose)
  stopped <- setup[setup$finding == "stop", ]
  assertthat::assert_that(nrow(stopped) == 0, msg = paste0(
    "Nothing was run. ", paste0(stopped$check, ": ", stopped$found, collapse = "; ")))
  inputs <- describe_inputs(reference_path, link_paths, database_paths,
                            fingerprint_databases)
  output_folder <- open_output_folder(output_folder, study, inputs, samples, go_on, verbose)
  request <- list(
    study = study, reference_path = normalizePath(reference_path),
    link_paths = if (length(link_paths) == 0) character() else normalizePath(link_paths),
    database_paths = keep_names(database_paths, normalizePath), samples = samples,
    workers = workers, verbose = verbose, code_folder = file.path(output_folder, "code"),
    versions_path = file.path(output_folder, "package_versions.csv"),
    library_paths = .libPaths())
  finished <- purrr::map(seq_len(nrow(study_steps)), \(place)
    run_step(study_steps[place, ], request, output_folder, verbose)) |>
    purrr::list_rbind()
  with_identifiers <- find_identifiers(file.path(output_folder, "tables"))
  assertthat::assert_that(length(with_identifiers) == 0, msg = paste(
    "These tables may hold a doctor's NPI, so don't share them:",
    paste(basename(with_identifiers), collapse = ", ")))
  tell_step(verbose, "No ten-digit identifier in any table")
  compared <- if (samples == 1000) compare_steps(
    study, study_steps, output_folder, saved_folder, verbose)
  same_answers <- if (is.null(compared)) NA else
    all(compared$finding %in% c("same", "new"))
  record <- write_run_record(output_folder, study, inputs, samples, workers, same_answers,
                             verbose)
  tell_step(verbose, if (is.na(same_answers))
    "Practice run finished. Nothing was compared with the study's results" else
      if (same_answers) "Finished. Every table compared is the same as the saved one" else
        "Finished. Some tables differ from the saved ones. See compared")
  invisible(list(setup = setup, steps = finished, compared = compared,
                 same_answers = same_answers, record = record,
                 output_folder = output_folder))
}

#' @noRd
keep_names <- function(values, change) {
  changed <- change(values)
  names(changed) <- names(values)
  changed
}

# The main result comes before every step that is checked against it.
#' @noRd
add_needed_steps <- function(study, steps) {
  if (is.null(steps)) return(list_study_steps(study, NULL, FALSE))
  chosen <- list_study_steps(study, steps, FALSE)
  needed <- chosen$needs_step[!is.na(chosen$needs_step)]
  list_study_steps(study, union(needed, chosen$step), FALSE)
}

# A new folder with a copy of the study's code, or the folder of an unfinished run on the
# same files.
#' @importFrom assertthat assert_that
#' @importFrom readr read_csv write_csv
#' @noRd
open_output_folder <- function(output_folder, study, inputs, samples, go_on, verbose) {
  inputs$samples <- samples
  inputs$study <- study
  inputs_path <- file.path(output_folder, "input_files.csv")
  used <- dir.exists(output_folder) && length(list.files(output_folder)) > 0
  assertthat::assert_that(!used || go_on, msg = paste(
    output_folder, "already holds files. Give a new output_folder, or go_on = TRUE to",
    "finish the run in it."))
  if (used) {
    assertthat::assert_that(file.exists(inputs_path), msg = paste(
      output_folder, "isn't the folder of an earlier rerun."))
    earlier <- readr::read_csv(inputs_path, show_col_types = FALSE)
    same <- isTRUE(all.equal(as.data.frame(earlier), as.data.frame(inputs),
                             check.attributes = FALSE)) &&
      fingerprint_code(file.path(output_folder, "code")) == known_code()[[study]]
    assertthat::assert_that(same, msg = paste(
      "The files, the samples or the code differ from the run in", output_folder,
      "- start again in a new folder."))
    tell_step(verbose, "Going on with the run in ", output_folder)
    return(normalizePath(output_folder))
  }
  dir.create(file.path(output_folder, "tables"), recursive = TRUE, showWarnings = FALSE)
  file.copy(package_path("frozen", study), output_folder, recursive = TRUE)
  file.rename(file.path(output_folder, study), file.path(output_folder, "code"))
  readr::write_csv(inputs, inputs_path)
  tell_step(verbose, "Wrote ", inputs_path)
  normalizePath(output_folder)
}

# One step in an R session of its own, started without anyone's personal settings. Its
# messages come to this console as they appear.
#' @importFrom readr read_csv write_csv
#' @importFrom tibble tibble
#' @noRd
run_step <- function(study_step, request, output_folder, verbose) {
  tables <- file.path(output_folder, "tables")
  done_path <- file.path(output_folder, paste0("finished_", study_step$step, ".csv"))
  if (file.exists(done_path)) {
    tell_step(verbose, "Already finished: ", study_step$step)
    return(readr::read_csv(done_path, show_col_types = FALSE, col_types = "ccd"))
  }
  request$step <- study_step$step
  request$frozen_function <- study_step$frozen_function
  request$table_folder <- file.path(tables, study_step$saved_folder)
  request$main_estimates <- file.path(tables, "tables", "estimates.csv")
  request$checks_folder <- file.path(tables, "validation")
  request$choices_path <- if (request$samples == 1000)
    file.path("studies", request$study, "choices.md") else
      file.path(output_folder, "practice_choices.md")
  # What a stopped try left behind is taken away, so that no old table is mixed in.
  unlink(request$table_folder, recursive = TRUE)
  request_path <- tempfile(fileext = ".rds")
  on.exit(unlink(request_path))
  saveRDS(request, request_path)
  tell_step(verbose, "Step ", study_step$step, ": ", study_step$what_it_does)
  started <- Sys.time()
  last_lines <- run_clean_session(package_path("drivers", "run_one_step.R"), request_path,
                                  verbose)
  if (!is.null(last_lines)) stop("The step ", study_step$step, " stopped. ",
                                 paste(last_lines, collapse = "\n"), call. = FALSE)
  minutes <- round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1)
  step_row <- tibble::tibble(step = study_step$step, finding = "finished",
                             minutes = minutes)
  readr::write_csv(step_row, done_path)
  written <- list.files(request$table_folder, "[.]csv$", full.names = TRUE)
  tell_step(verbose, "Finished ", study_step$step, " in ", minutes, " minutes. ",
            length(written), " tables in ", request$table_folder)
  step_row
}

# Gives NULL when the session ended well, and its last lines when it didn't.
#' @importFrom utils tail
#' @noRd
run_clean_session <- function(script_path, request_path, verbose) {
  rscript <- file.path(R.home("bin"), "Rscript")
  command <- paste(shQuote(rscript), "--no-init-file --no-save --no-restore",
                   shQuote(script_path), shQuote(request_path), "2>&1")
  session <- pipe(command, open = "r")
  lines_seen <- character()
  repeat {
    new_line <- readLines(session, n = 1, warn = FALSE)
    if (length(new_line) == 0) break
    if (verbose) message("  ", new_line)
    lines_seen <- utils::tail(c(lines_seen, new_line), 12)
  }
  status <- suppressWarnings(close(session))
  if (is.null(status) || identical(as.integer(status), 0L)) NULL else lines_seen
}

#' @importFrom dplyr bind_rows mutate
#' @importFrom purrr map
#' @noRd
compare_steps <- function(study, study_steps, output_folder, saved_folder, verbose) {
  own_tables <- is.null(saved_folder)
  if (own_tables) {
    saved_folder <- package_path("saved", study)
    tell_step(verbose, "No saved_folder, so only the estimates in the package are compared")
  }
  purrr::map(seq_len(nrow(study_steps)), \(place) {
    folder_name <- study_steps$saved_folder[place]
    saved_tables <- file.path(saved_folder, folder_name)
    if (!dir.exists(saved_tables)) {
      if (!own_tables) tell_step(verbose, "Not compared, no saved folder ", folder_name)
      return(NULL)
    }
    compare_with_saved(file.path(output_folder, "tables", folder_name), saved_tables,
                       tolerance = 1e-6, only_saved_rows = own_tables,
                       verbose = verbose) |>
      dplyr::mutate(step = study_steps$step[place], .before = 1)
  }) |>
    dplyr::bind_rows()
}

#' @importFrom readr read_csv write_csv
#' @importFrom tibble tibble
#' @importFrom utils packageVersion
#' @noRd
write_run_record <- function(output_folder, study, inputs, samples, workers, same_answers,
                             verbose) {
  versions <- readr::read_csv(file.path(output_folder, "package_versions.csv"),
                              show_col_types = FALSE, col_types = "cc")
  record <- tibble::tibble(
    item = c("Study", "Finished", "Study code", "paymentstudies", "R", "Computer",
             "Samples of doctors", "Processors", "Random seed", "Random numbers",
             "Order of words", "Same answers as saved",
             paste("Input,", inputs$input), paste("Package,", versions$package)),
    value = c(study, format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
              known_code()[[study]], as.character(utils::packageVersion("paymentstudies")),
              as.character(getRversion()), R.version$platform, samples, workers,
              "20261225", "Mersenne-Twister, Inversion, Rejection", "C",
              if (is.na(same_answers)) "practice run" else as.character(same_answers),
              paste0(inputs$file, ", ", format(inputs$bytes, big.mark = ",", trim = TRUE),
                     " bytes, ", inputs$fingerprint), versions$version))
  record_path <- file.path(output_folder, "run_record.csv")
  readr::write_csv(record, record_path)
  tell_step(verbose, "Wrote ", record_path)
  record
}
