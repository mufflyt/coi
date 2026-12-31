# Runs the locked mirabegron code on the invented doctors of the tests and saves its
# tables, so that test-same-answers.R can compare the new functions with them.
#   Rscript tests/make_locked_answers.R <folder of the locked study>
# Needed again only if the locked code or the invented doctors change.
arguments <- commandArgs(trailingOnly = TRUE)
locked_folder <- normalizePath(arguments[1])
answer_folder <- file.path(getwd(), "tests", "testthat", "locked_answers")
source("load_functions.R")
source("tests/testthat/helper-invented_doctors.R")
toy_files <- make_drug_world()
rm(list = setdiff(ls(), c("toy_files", "locked_folder", "answer_folder")))
unlink(answer_folder, recursive = TRUE)
setwd(locked_folder)
source("load_functions.R")
settings <- study_settings()
settings$bootstrap_samples <- 8
databases <- c(payments = toy_files$payments, partd = toy_files$partd)
shared <- list(step = "full", reference_path = toy_files$reference, settings = settings,
               database_paths = databases, verbose = FALSE)
in_folder <- \(table_folder) list(table_folder = file.path(answer_folder, table_folder))
do.call(run_myrbetriq_study, c(shared, in_folder("tables")))
locked <- list(locked_path = file.path(answer_folder, "tables", "estimates.csv"))
with_later <- utils::modifyList(shared, list(
  database_paths = c(databases, partd_later = toy_files$later)))
# The four addenda don't depend on each other, so they run side by side.
running <- list(
  parallel::mcparallel(do.call(run_added_analyses,
                               c(shared, locked, in_folder("tables_added")))),
  parallel::mcparallel(do.call(run_second_addendum,
                               c(shared, locked, in_folder("tables_second")))),
  parallel::mcparallel(do.call(run_third_addendum,
                               c(shared, locked, in_folder("tables_third")))),
  parallel::mcparallel(do.call(run_fourth_addendum,
                               c(with_later, locked, in_folder("tables_fourth")))))
finished <- parallel::mccollect(running)
stopifnot(!vapply(finished, inherits, logical(1), "try-error"))
print(list.files(answer_folder, recursive = TRUE))
