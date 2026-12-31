# Reruns a study from the command line. From the folder of this package:
#   Rscript rerun.R check      mirabegron settings.csv
#   Rscript rerun.R run        mirabegron settings.csv <new folder> [saved tables]
#   Rscript rerun.R go_on      mirabegron settings.csv <folder of a stopped run> [saved tables]
#   Rscript rerun.R practice   mirabegron <new folder>
# settings.csv has the columns name and path, with the rows reference, link_1, link_2,
# payments, partd and partd_later. settings_example.csv shows it. RERUN_WORKERS sets how
# many processors share the samples of the Imvexxy study.
if (!requireNamespace("paymentstudies", quietly = TRUE)) {
  stop("Install the package first: install.packages(\".\", repos = NULL, type = \"source\")")
}
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) < 3 || !arguments[1] %in% c("check", "run", "go_on", "practice")) {
  stop("Say check, run, go_on or practice, then the study, then the settings file or folder")
}
study <- arguments[2]
workers <- as.integer(Sys.getenv("RERUN_WORKERS", "1"))
if (arguments[1] == "practice") {
  practice_files <- paymentstudies::create_practice_files(
    study, file.path(arguments[3], "invented_files"),
    n_doctors = if (study == "imvexxy") 3000 else 1200)
  practice_run <- paymentstudies::rerun_study(
    study, practice_files$reference_path, practice_files$link_paths,
    practice_files$database_paths, file.path(arguments[3], "rerun"), samples = 8,
    workers = workers, smallest_database_bytes = 1000)
} else {
  settings <- readr::read_csv(arguments[3], show_col_types = FALSE)
  path_of <- \(wanted) settings$path[match(wanted, settings$name)]
  link_paths <- settings$path[startsWith(settings$name, "link_")]
  database_paths <- c(payments = path_of("payments"), partd = path_of("partd"),
                      partd_later = path_of("partd_later"))
  if (arguments[1] == "check") {
    setup <- paymentstudies::check_rerun_setup(study, path_of("reference"), link_paths,
                                               database_paths)
    if (any(setup$finding == "stop")) quit(status = 1)
  } else {
    if (length(arguments) < 4) stop("Give a new folder for the tables")
    rerun <- paymentstudies::rerun_study(
      study, path_of("reference"), link_paths, database_paths, arguments[4],
      workers = workers, go_on = arguments[1] == "go_on", saved_folder = if (length(arguments) > 4) arguments[5])
    if (!isTRUE(rerun$same_answers)) quit(status = 1)
  }
}
