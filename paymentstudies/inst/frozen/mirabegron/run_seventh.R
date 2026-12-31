# From this folder, with tables/estimates.csv from the main run in place:
#   Rscript run_seventh.R trial [the same profile-link csv files, same order]
#   Rscript run_seventh.R full  [the same profile-link csv files, same order]
source("load_functions.R")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) == 0) stop("Say which step: trial or full")
run_seventh_addendum(step = arguments[1], link_paths = arguments[-1])
