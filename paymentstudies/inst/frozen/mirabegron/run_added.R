# From this folder, after run_study.R full has written tables/estimates.csv:
#   Rscript run_added.R trial [the same profile-link csv files, same order]
#   Rscript run_added.R full  [the same profile-link csv files, same order]
source("load_functions.R")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) == 0) stop("Say which step: trial or full")
run_added_analyses(step = arguments[1], link_paths = arguments[-1])
