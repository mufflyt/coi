# From this folder: Rscript run_tests.R
# Runs the test files side by side and stops if any check fails. No real file is read.
test_files <- list.files("tests/testthat", "^test-.*[.]R$", full.names = TRUE)
if (length(test_files) == 0) stop("Run this from the folder that holds tests/testthat")
run_one <- function(test_file) {
  suppressPackageStartupMessages(source("load_functions.R"))
  checked <- as.data.frame(testthat::test_file(test_file, env = globalenv(),
                                               reporter = "silent",
                                               stop_on_failure = FALSE))
  data.frame(file = basename(test_file), checks = sum(checked$nb),
             failed = sum(checked$failed) + sum(checked$error),
             skipped = sum(checked$skipped))
}
workers <- parallel::makePSOCKcluster(min(4, max(1, parallel::detectCores() - 1)))
invisible(parallel::clusterCall(workers, setwd, getwd()))
summaries <- tryCatch(parallel::parLapplyLB(workers, test_files, run_one, chunk.size = 1),
                      finally = parallel::stopCluster(workers))
summary_table <- do.call(rbind, summaries)
print(summary_table, row.names = FALSE)
if (sum(summary_table$failed) > 0) stop(sum(summary_table$failed), " checks failed")
message(sum(summary_table$checks), " checks passed, ", sum(summary_table$skipped),
        " skipped")
