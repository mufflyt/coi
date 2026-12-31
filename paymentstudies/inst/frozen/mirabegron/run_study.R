# From this folder:
#   Rscript run_study.R check
#   Rscript run_study.R trial [profile-link csv ...]
#   Rscript run_study.R full  [profile-link csv ...]
source("load_functions.R")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) == 0) stop("Say which step: check, trial or full")
run_myrbetriq_study(step = arguments[1], link_paths = arguments[-1])
