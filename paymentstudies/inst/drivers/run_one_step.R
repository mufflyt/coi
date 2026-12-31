# Runs one step of a finished study in a clean R session, with the study's own code.
# rerun_study() starts it and hands it the path of a request file.
request <- readRDS(commandArgs(trailingOnly = TRUE)[1])
.libPaths(request$library_paths)
# The same order of words and the same random numbers on every computer.
invisible(Sys.setlocale("LC_COLLATE", "C"))
suppressWarnings(RNGkind("Mersenne-Twister", "Inversion", "Rejection"))
options(warn = 1, drug_study.workers = request$workers)
setwd(request$code_folder)
source("load_functions.R")
if (request$study == "mirabegron") {
  settings <- study_settings()
  settings$bootstrap_samples <- request$samples
  shared <- list(step = "full", reference_path = request$reference_path,
                 link_paths = request$link_paths, table_folder = request$table_folder,
                 settings = settings, database_paths = request$database_paths,
                 verbose = request$verbose)
  if (request$step != "main") shared$locked_path <- request$main_estimates
  do.call(request$frozen_function, shared)
} else {
  drug <- source(file.path("drugs", paste0(request$study, ".R")))$value
  rules <- study_rules(bootstrap_samples = request$samples)
  # A short practice run isn't the study, so it gets choices of its own.
  if (request$samples != study_rules()$bootstrap_samples) {
    write_study_choices(drug, rules, choices_path = request$choices_path,
                        already_known = "Practice on invented doctors",
                        verbose = request$verbose)
  }
  run_drug_study(
    drug, step = if (request$step == "checks") "validate" else "full",
    reference_path = request$reference_path, link_paths = request$link_paths,
    table_folder = request$table_folder, validation_folder = request$checks_folder,
    choices_path = request$choices_path, rules = rules,
    database_paths = request$database_paths, verbose = request$verbose)
}
loaded <- sort(loadedNamespaces())
loaded <- loaded[!loaded %in% rownames(utils::installed.packages(priority = "base"))]
versions <- vapply(loaded, \(one) as.character(utils::packageVersion(one)), "")
utils::write.csv(data.frame(package = loaded, version = unname(versions)),
                 request$versions_path, row.names = FALSE)
