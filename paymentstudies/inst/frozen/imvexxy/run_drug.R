# From this folder, one step at a time. A drug file is one of those in drugs/.
#   Rscript run_drug.R check   drugs/vesicare.R [the profile-link csv files]
#   Rscript run_drug.R payments drugs/vesicare.R [the profile-link csv files]
#   Rscript run_drug.R write   drugs/vesicare.R "What was already known about this drug"
#   Rscript run_drug.R trial   drugs/vesicare.R [the profile-link csv files, same order]
#   Rscript run_drug.R validate drugs/vesicare.R [the profile-link csv files, same order]
#   Rscript run_drug.R main    drugs/vesicare.R [the profile-link csv files, same order]
#   Rscript run_drug.R full    drugs/vesicare.R [the profile-link csv files, same order]
#   Rscript run_drug.R figures drugs/vesicare.R
# "main" is the full step with only the main analysis. To ask that a run repeats an
# earlier main result, set DRUG_STUDY_LOCK to its estimates.csv before "main" or "full".
# DRUG_STUDY_WORKERS sets how many processors share the samples of doctors. The answer is
# the same with any number.
source("load_functions.R")
workers <- suppressWarnings(as.integer(Sys.getenv("DRUG_STUDY_WORKERS", "1")))
if (is.na(workers) || workers < 1) stop("DRUG_STUDY_WORKERS must be a whole number")
options(drug_study.workers = workers)
arguments <- commandArgs(trailingOnly = TRUE)
steps <- c("check", "payments", "write", "trial", "validate", "main", "full", "figures")
if (length(arguments) < 2 || !arguments[1] %in% steps) {
  stop("Say which step (", paste(steps, collapse = ", "), ") and which drug file")
}
if (!file.exists(arguments[2])) stop("No drug file at ", arguments[2])
drug <- source(arguments[2])$value
if (!inherits(drug, "study_drug")) stop("The drug file must end with choose_drug()")
lock_path <- Sys.getenv("DRUG_STUDY_LOCK")
if (arguments[1] == "write") {
  write_study_choices(drug, already_known = paste(arguments[-(1:2)], collapse = " "))
} else if (arguments[1] == "figures") {
  draw_drug_figures(study_file(drug, "tables"), drug$drug_name)
} else {
  only_main <- arguments[1] == "main"
  run_drug_study(drug, step = if (only_main) "full" else arguments[1],
                 analyses = if (only_main) "main" else "all",
                 link_paths = arguments[-(1:2)],
                 saved_estimates_path = if (nzchar(lock_path)) lock_path)
}
