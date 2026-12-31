# Which drugs could the files support? Payments and prescribing are counted apart.
#   Rscript list_candidates.R [the profile-link csv files]
source("load_functions.R")
list_candidate_drugs(smallest_doctors = 200, link_paths = commandArgs(TRUE),
                     table_path = file.path("studies", "candidate_drugs.csv"))
