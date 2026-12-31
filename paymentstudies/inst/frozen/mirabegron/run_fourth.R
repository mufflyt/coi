# From this folder, after run_study.R full has written tables/estimates.csv. Set
# MYRBETRIQ_PARTD_LATER_DUCKDB first if the 2023 and 2024 files are loaded:
#   Rscript run_fourth.R trial [the same profile-link csv files, same order]
#   Rscript run_fourth.R full  [the same profile-link csv files, same order]
source("load_functions.R")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) == 0) stop("Say which step: trial or full")
run_fourth_addendum(step = arguments[1], link_paths = arguments[-1])
