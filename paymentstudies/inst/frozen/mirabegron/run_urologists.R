# From this folder, with tables/estimates.csv from the main run in place and
# MYRBETRIQ_PARTD_LATER_DUCKDB set to the 2023 and 2024 database:
#   Rscript run_urologists.R trial [the same profile-link csv files, same order]
#   Rscript run_urologists.R full  [the same profile-link csv files, same order]
source("load_functions.R")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) == 0) stop("Say which step: trial or full")
run_urologist_count(step = arguments[1], link_paths = arguments[-1])
