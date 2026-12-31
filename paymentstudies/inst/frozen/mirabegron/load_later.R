# From this folder, once the two csv files are on the drive:
#   Rscript load_later.R <new database file> <2023 csv> <2024 csv>
# Then set MYRBETRIQ_PARTD_LATER_DUCKDB to the new database file.
source("load_functions.R")
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) < 2) stop("Name the new database file, then the csv files")
if (file.exists(arguments[1])) stop("That file is already there: ", arguments[1])
later <- DBI::dbConnect(duckdb::duckdb(), arguments[1])
load_later_partd(arguments[-1], later)
DBI::dbDisconnect(later, shutdown = TRUE)
