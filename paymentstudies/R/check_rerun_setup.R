#' Check that this computer can rerun a study
#'
#' Looks at everything a rerun needs and says what is ready, what differs from the
#' original run and what would stop it. It opens the databases read-only, changes
#' nothing and shows no result.
#'
#' @param study Character. "mirabegron" or "imvexxy".
#' @param reference_path Character. The list of OBGYNs, a CSV with the columns npi,
#'   subspecialty, gender and vesicare_2019_files. It holds NPIs, so keep it private.
#' @param link_paths Character. The CSV files that pair a CMS profile ID with an NPI, in
#'   the original order, because an earlier file wins. character() for none.
#' @param database_paths Named character. The DuckDB files: "payments", "partd" and
#'   "partd_later" (Medicare's 2023 and 2024 files).
#' @param steps Character or NULL. The steps you want to run. NULL means all of them.
#' @param smallest_database_bytes Number. A smaller database counts as an empty stand-in
#'   and stops the rerun. DuckDB creates such a file when a path is wrong.
#' @param verbose Logical. TRUE logs the inputs and every check to the console.
#'
#' @return A tibble with one row for each check: check, found, expected and finding,
#'   which is "ready", "look" (it can run, but differs from the original run) or "stop".
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom DBI dbConnect dbDisconnect dbGetQuery
#' @importFrom dplyr bind_rows filter
#' @importFrom purrr imap map pwalk
#' @importFrom readr read_csv
#' @importFrom rlang .data
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' # 1. Practice files, which are much smaller than the real ones.
#' practice <- create_practice_files(
#'   study = "mirabegron", practice_folder = tempfile("practice"),
#'   n_doctors = 1200, random_seed = 9, verbose = FALSE
#' )
#' ready <- check_rerun_setup(
#'   study = "mirabegron",
#'   reference_path = practice$reference_path,
#'   link_paths = practice$link_paths,
#'   database_paths = practice$database_paths,
#'   steps = NULL,
#'   smallest_database_bytes = 1000,
#'   verbose = TRUE
#' )
#' any(ready$finding == "stop")
#' #> [1] FALSE
#'
#' # 2. A wrong path is named, and nothing is created there.
#' wrong <- check_rerun_setup(
#'   study = "mirabegron",
#'   reference_path = "no_such_list.csv",
#'   link_paths = practice$link_paths,
#'   database_paths = practice$database_paths,
#'   steps = "main",
#'   smallest_database_bytes = 1000,
#'   verbose = FALSE
#' )
#' wrong$check[wrong$finding == "stop"]
#' #> [1] "Reference list"
#'
#' \dontrun{
#' # 3. The real files, for the Imvexxy study.
#' check_rerun_setup(
#'   study = "imvexxy",
#'   reference_path = "private/obgyn_reference_list.csv",
#'   link_paths = c("CMS_Open_Payments_Profile_Supplement.csv",
#'                  "OP_Matched_smaller.csv"),
#'   database_paths = c(
#'     payments = "open_payments_merged_2013_2024.duckdb",
#'     partd = "medicare_partd_v12.duckdb",
#'     partd_later = "medicare_partd_2023_2024.duckdb"),
#'   steps = NULL,
#'   smallest_database_bytes = 5e8,
#'   verbose = TRUE
#' )
#' #> [paymentstudies] ready: Study code (unchanged)
#' }
check_rerun_setup <- function(study = "mirabegron", reference_path,
                              link_paths = character(), database_paths, steps = NULL,
                              smallest_database_bytes = 5e8, verbose = TRUE) {
  check_study_name(study)
  assertthat::assert_that(assertthat::is.string(reference_path),
                          is.character(link_paths), is.character(database_paths),
                          assertthat::is.number(smallest_database_bytes),
                          assertthat::is.flag(verbose))
  study_steps <- list_study_steps(study, steps, verbose = FALSE)
  tell_step(verbose, "Checking what the ", study, " study needs for: ",
            paste(study_steps$step, collapse = ", "))
  original <- readr::read_csv(package_path("extdata", "original_runs.csv"),
                              show_col_types = FALSE, col_types = "ccc") |>
    dplyr::filter(.data$study == !!study)
  setup_checks <- dplyr::bind_rows(
    check_software(study, original), check_code(study),
    check_reference_list(reference_path), check_link_files(link_paths, original),
    check_databases(database_paths, study_steps, original, smallest_database_bytes))
  purrr::pwalk(setup_checks, \(check, found, expected, finding)
    tell_step(verbose, finding, ": ", check, " (", found, ")",
              if (finding != "ready") paste0(". Expected: ", expected)))
  setup_checks
}

#' @importFrom tibble tibble
#' @noRd
one_check <- function(check, found, expected, finding) {
  tibble::tibble(check = check, found = as.character(found),
                 expected = as.character(expected), finding = finding)
}

#' @noRd
original_value <- function(original, wanted) {
  found <- original$value[original$item == wanted]
  if (length(found) == 1) found else NA_character_
}

# The packages that the two studies' own code calls by name.
#' @noRd
packages_needed <- function(study) {
  shared <- c("assertthat", "DBI", "dplyr", "duckdb", "purrr", "readr", "rlang",
              "stringr", "tibble", "tidyr")
  if (study == "mirabegron") shared else c(setdiff(shared, "tidyr"), "ggplot2")
}

#' @importFrom dplyr bind_rows
#' @importFrom utils packageVersion
#' @noRd
check_software <- function(study, original) {
  here <- as.character(getRversion())
  original_r <- original_value(original, "R")
  r_check <- if (is.na(original_r)) one_check(
    "R", here, "4.3 or later", if (getRversion() >= "4.3") "ready" else "stop") else
    one_check("R", here, original_r, if (here == original_r) "ready" else "look")
  needed <- packages_needed(study)
  absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  package_check <- one_check(
    "Packages", if (length(absent) == 0) paste(length(needed), "installed") else
      paste("missing:", paste(absent, collapse = ", ")),
    "all installed", if (length(absent) == 0) "ready" else "stop")
  if ("duckdb" %in% absent) return(dplyr::bind_rows(r_check, package_check))
  duckdb_here <- as.character(utils::packageVersion("duckdb"))
  original_duckdb <- original_value(original, "duckdb")
  dplyr::bind_rows(r_check, package_check, one_check(
    "duckdb version", duckdb_here, original_duckdb,
    if (duckdb_here == original_duckdb) "ready" else "look"))
}

#' @noRd
check_code <- function(study) {
  same <- fingerprint_code(package_path("frozen", study)) == known_code()[[study]]
  one_check("Study code", if (same) "unchanged" else "changed since the original run",
            "unchanged", if (same) "ready" else "stop")
}

#' @importFrom readr read_csv
#' @noRd
check_reference_list <- function(reference_path) {
  title <- "Reference list"
  if (!file.exists(reference_path)) return(one_check(
    title, paste("no file at", reference_path), "a CSV file", "stop"))
  reference_rows <- suppressWarnings(readr::read_csv(
    reference_path, show_col_types = FALSE, col_types = readr::cols(.default = "c")))
  absent <- setdiff(c("npi", "subspecialty", "gender", "vesicare_2019_files"),
                    names(reference_rows))
  if (length(absent) > 0) return(one_check(
    title, paste("no column", paste(absent, collapse = ", ")),
    "npi, subspecialty, gender, vesicare_2019_files", "stop"))
  repeated <- anyDuplicated(reference_rows$npi) > 0
  one_check(title, if (repeated) "a doctor is listed twice" else
    paste(format(nrow(reference_rows), big.mark = ","), "doctors, each once"),
    "each doctor once", if (repeated) "stop" else "ready")
}

# The order counts: for a profile ID in both files, the first file wins.
#' @noRd
check_link_files <- function(link_paths, original) {
  title <- "Link files"
  wanted <- original$value[startsWith(original$item, "link_")]
  if (length(link_paths) == 0) return(one_check(
    title, "none given", paste(wanted, collapse = ", then "), "look"))
  absent <- link_paths[!file.exists(link_paths)]
  if (length(absent) > 0) return(one_check(
    title, paste("no file at", paste(absent, collapse = ", ")), "existing files", "stop"))
  same <- identical(basename(link_paths), wanted)
  reversed <- !same && setequal(basename(link_paths), wanted)
  one_check(title, if (reversed) "the original files in another order" else
    paste(basename(link_paths), collapse = ", then "),
    paste(wanted, collapse = ", then "),
    if (same) "ready" else if (reversed) "stop" else "look")
}

#' @importFrom dplyr bind_rows
#' @importFrom purrr map
#' @noRd
check_databases <- function(database_paths, study_steps, original, smallest_bytes) {
  needed <- c("payments", "partd", if (any(study_steps$needs_later_files)) "partd_later")
  purrr::map(needed, \(database_name) {
    title <- paste("Database:", database_name)
    if (!database_name %in% names(database_paths)) return(one_check(
      title, "not given", original_value(original, database_name), "stop"))
    check_one_database(title, database_paths[[database_name]],
                       original_value(original, database_name), smallest_bytes)
  }) |>
    dplyr::bind_rows()
}

# duckdb::duckdb() creates a file that isn't there, so the size is read first, and the
# file is opened read-only. A file from a newer DuckDB can't be opened at all.
#' @importFrom DBI dbConnect dbDisconnect dbGetQuery
#' @noRd
check_one_database <- function(title, database_path, original_file, smallest_bytes) {
  if (!file.exists(database_path)) return(one_check(
    title, paste("no file at", database_path), original_file, "stop"))
  bytes <- file.size(database_path)
  if (bytes < smallest_bytes) return(one_check(
    title, paste(format(bytes, big.mark = ","), "bytes, too small to be the real one"),
    original_file, "stop"))
  opened <- tryCatch({
    connection <- DBI::dbConnect(duckdb::duckdb(dbdir = database_path, read_only = TRUE))
    on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
    DBI::dbGetQuery(connection, paste(
      "SELECT COUNT(*) AS n_tables FROM information_schema.tables"))$n_tables
  }, error = \(problem) conditionMessage(problem))
  if (is.character(opened)) return(one_check(
    title, "this version of duckdb can't open it", original_file, "stop"))
  if (opened == 0) return(one_check(title, "holds no table", original_file, "stop"))
  same_name <- basename(database_path) == original_file
  one_check(title, paste0(basename(database_path), ", ", opened, " tables"),
            original_file, if (same_name) "ready" else "look")
}
