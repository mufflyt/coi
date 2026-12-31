#' Make invented files to practice a rerun on
#'
#' Writes small files laid out like the real ones: a list of OBGYNs, two link files and
#' three databases. Every doctor, payment and prescription in them is invented. Anyone
#' can try the whole study on them without the real data.
#'
#' @param study Character. "mirabegron" or "imvexxy". The invented payments and
#'   prescriptions are about that drug.
#' @param practice_folder Character. A new folder for the files.
#' @param n_doctors Number. How many doctors to invent, at least 600.
#' @param random_seed Number. The same seed gives the same doctors.
#' @param verbose Logical. TRUE logs the inputs and the path of every file written.
#'
#' @return Invisibly, a list with reference_path, link_paths and database_paths, as
#'   rerun_study() and check_rerun_setup() take them.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom purrr walk
#' @importFrom readr write_csv
#' @importFrom stats setNames
#' @export
#'
#' @examples
#' # 1. Practice files for the mirabegron study.
#' practice <- create_practice_files(
#'   study = "mirabegron", practice_folder = tempfile("practice"),
#'   n_doctors = 1200, random_seed = 9, verbose = TRUE
#' )
#' basename(practice$link_paths)
#' #> [1] "CMS_Open_Payments_Profile_Supplement.csv" "OP_Matched_smaller.csv"
#'
#' # 2. For the Imvexxy study, with more doctors.
#' practice <- create_practice_files(
#'   study = "imvexxy", practice_folder = tempfile("practice"),
#'   n_doctors = 3000, random_seed = 1, verbose = FALSE
#' )
#' names(practice$database_paths)
#' #> [1] "payments"    "partd"       "partd_later"
#'
#' # 3. Another seed gives other doctors.
#' practice <- create_practice_files(
#'   study = "mirabegron", practice_folder = tempfile("practice"),
#'   n_doctors = 600, random_seed = 2027, verbose = FALSE
#' )
#' nrow(readr::read_csv(practice$reference_path, show_col_types = FALSE))
#' #> [1] 600
create_practice_files <- function(study = "mirabegron", practice_folder,
                                  n_doctors = 1200, random_seed = 9, verbose = TRUE) {
  check_study_name(study)
  assertthat::assert_that(assertthat::is.string(practice_folder),
                          assertthat::is.count(n_doctors), n_doctors >= 600,
                          assertthat::is.count(random_seed),
                          assertthat::is.flag(verbose))
  assertthat::assert_that(!dir.exists(practice_folder) ||
                            length(list.files(practice_folder)) == 0,
                          msg = "practice_folder must be new or empty.")
  tell_step(verbose, "Inventing ", n_doctors, " doctors for the ", study,
            " study, seed ", random_seed)
  dir.create(practice_folder, recursive = TRUE, showWarnings = FALSE)
  # The tests of the studies already know how to lay out invented files.
  toolbox <- load_test_tools()
  made <- if (study == "mirabegron") toolbox$make_drug_world(n_doctors, random_seed) else
    invent_imvexxy_world(toolbox, n_doctors, random_seed)
  file_names <- c(reference = "obgyn_reference_list.csv", payments = "payments.duckdb",
                  partd = "partd.duckdb", later = "partd_later.duckdb")
  new_paths <- stats::setNames(file.path(practice_folder, file_names), names(file_names))
  file.copy(unlist(made[names(file_names)]), new_paths)
  link_paths <- write_practice_links(practice_folder)
  practice <- list(
    reference_path = new_paths[["reference"]], link_paths = link_paths,
    database_paths = c(payments = new_paths[["payments"]], partd = new_paths[["partd"]],
                       partd_later = new_paths[["later"]]))
  purrr::walk(unlist(practice), \(path) tell_step(verbose, "Wrote ", path))
  invisible(practice)
}

#' @noRd
load_test_tools <- function() {
  toolbox <- new.env(parent = globalenv())
  code_folder <- package_path("frozen", "imvexxy")
  code_files <- c(list.files(file.path(code_folder, c("existing", "R")), "[.]R$",
                             full.names = TRUE),
                  file.path(code_folder, "tests", "testthat", "helper-invented_doctors.R"))
  for (code_file in code_files) sys.source(code_file, envir = toolbox)
  toolbox
}

# Two link files in CMS's layout, each with one pair for a profile that has no payment.
#' @importFrom purrr walk2
#' @importFrom readr write_csv
#' @noRd
write_practice_links <- function(practice_folder) {
  link_paths <- file.path(practice_folder, c("CMS_Open_Payments_Profile_Supplement.csv",
                                             "OP_Matched_smaller.csv"))
  purrr::walk2(link_paths, 1:2, \(link_path, number) readr::write_csv(data.frame(
    Covered_Recipient_Profile_ID = paste0("P999999999", number),
    Covered_Recipient_NPI = paste0("199999999", number)), link_path))
  link_paths
}

# Doctors who write a vaginal estrogen. A third get a first payment about Imvexxy in 2019
# to 2022, and more of them prescribe it from the next year on.
#' @importFrom dplyr bind_rows
#' @importFrom stats runif
#' @noRd
invent_imvexxy_world <- function(toolbox, n_doctors, random_seed) {
  set.seed(random_seed)
  npis <- sprintf("1%09d", seq_len(n_doctors))
  paid <- npis[seq(1, n_doctors, 3)]
  first_year <- rep(2019:2022, length.out = length(paid))
  about_company <- \(payments) {
    payments$maker <- "TherapeuticsMD, Inc."
    payments$nature <- "Food and Beverage"
    payments$dollars <- rep(c(12, 18, 27, 44, 90, 160, 21), length.out = nrow(payments))
    payments
  }
  again <- seq(1, length(paid), 4)
  toy_payments <- dplyr::bind_rows(
    about_company(toolbox$toy_payment(paid, sprintf("%d-04-02", first_year), "IMVEXXY")),
    about_company(toolbox$toy_payment(paid[again], sprintf("%d-06-02", first_year[again]),
                                      "IMVEXXY", "Annovera")),
    toolbox$toy_payment(npis[seq(2, n_doctors, 2)], "2016-03-02", "Prolia"),
    toolbox$toy_payment(npis[seq(1, n_doctors, 4)], "2014-03-02", "Vesicare"),
    toolbox$toy_payment(npis, "2018-05-02", "Bone density scanner"))
  every_year <- expand.grid(npi = npis, service_year = 2013:2024,
                            stringsAsFactors = FALSE)
  estrogen <- toolbox$toy_claim(every_year$npi, every_year$service_year, "Estradiol",
                                20 + round(60 * stats::runif(nrow(every_year))))
  estrogen$brand <- "Vagifem"
  antibiotic <- every_year[stats::runif(nrow(every_year)) < 0.3, ]
  start_year <- ifelse(npis %in% paid, first_year[match(npis, paid)] + 1, 2019)
  chance <- ifelse(npis %in% paid, 0.45, 0.12)
  prescribers <- which(stats::runif(n_doctors) < chance)
  imvexxy_years <- do.call(rbind, lapply(prescribers, \(place) data.frame(
    npi = npis[place], service_year = seq(start_year[place], 2024))))
  imvexxy <- toolbox$toy_claim(imvexxy_years$npi, imvexxy_years$service_year, "Estradiol",
                               15)
  imvexxy$brand <- "Imvexxy"
  toy_claims <- dplyr::bind_rows(
    estrogen, imvexxy,
    toolbox$toy_claim(antibiotic$npi, antibiotic$service_year,
                      "Nitrofurantoin Monohyd/M-Cryst", 14))
  states <- rep(c("CO", "TX", "FL", "NY"), length.out = n_doctors)
  toy_claims$state <- states[match(toy_claims$npi, npis)]
  toy_reference <- data.frame(
    npi = npis, subspecialty = ifelse(seq_len(n_doctors) %% 10 == 0,
      "Female Pelvic Medicine & Reconstructive Surgery", "Generalist"),
    gender = ifelse(seq_len(n_doctors) %% 3 == 0, "M", "F"),
    vesicare_2019_files = as.numeric(seq_len(n_doctors) %in% seq(1, n_doctors, 4)))
  world <- toolbox$build_toy_files(toy_payments, toy_claims, toy_reference)
  world$later <- toolbox$build_later_file(
    toy_claims[toy_claims$service_year > 2022, ])
  world
}
