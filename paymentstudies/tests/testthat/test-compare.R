two_folders <- function(saved_rows, new_rows, table_name = "estimates.csv") {
  folders <- c(saved = tempfile("saved"), new = tempfile("new"))
  for (folder in folders) dir.create(folder)
  readr::write_csv(saved_rows, file.path(folders["saved"], table_name))
  readr::write_csv(new_rows, file.path(folders["new"], table_name))
  folders
}
compare <- \(folders, ...) compare_with_saved(folders[["new"]], folders[["saved"]], ...,
                                              verbose = FALSE)
rows <- data.frame(analysis = c("Main analysis", "Earlier trend"),
                   paid_doctors = c("1200", "1 to 10"), difference = c(0.1, NA))

testthat::test_that("the same tables are the same, and last digits don't count", {
  testthat::expect_equal(compare(two_folders(rows, rows))$finding, "same")
  nearly <- rows
  nearly$difference[1] <- 0.1 + 1e-10
  testthat::expect_equal(compare(two_folders(rows, nearly))$finding, "same")
  testthat::expect_equal(compare(two_folders(rows, nearly), tolerance = 0)$finding,
                         "different")
})
testthat::test_that("a changed number, word, blank or row is found", {
  changed <- list(number = rows, word = rows, blank = rows)
  changed$number$difference[1] <- 0.1001
  changed$word$paid_doctors[2] <- "hidden"
  changed$blank$difference[2] <- 0
  for (new_rows in changed) {
    compared <- compare(two_folders(rows, new_rows))
    testthat::expect_equal(compared$finding, "different")
    testthat::expect_equal(compared$values_different, 1L)
  }
  testthat::expect_equal(compare(two_folders(rows, rows[1, ]))$finding, "different")
  testthat::expect_equal(compare(two_folders(rows, rows[2:1, ]))$finding, "different")
})
testthat::test_that("large numbers get a tolerance in proportion", {
  dollars <- data.frame(group = "all", dollars = 1234567.891234)
  testthat::expect_equal(compare(two_folders(dollars, transform(
    dollars, dollars = dollars + 0.1)))$finding, "same")
  testthat::expect_equal(compare(two_folders(dollars, transform(
    dollars, dollars = dollars + 10)))$finding, "different")
})
testthat::test_that("missing and new tables are listed, and the run record is left out", {
  folders <- two_folders(rows, rows)
  readr::write_csv(rows, file.path(folders["saved"], "table_1.csv"))
  readr::write_csv(rows, file.path(folders["new"], "flow.csv"))
  readr::write_csv(rows, file.path(folders["new"], "run_record.csv"))
  compared <- compare(folders)
  testthat::expect_equal(stats::setNames(compared$finding, compared$table),
    c(estimates.csv = "same", flow.csv = "new", table_1.csv = "missing"))
})
testthat::test_that("what is hidden is never said", {
  changed <- rows
  changed$paid_doctors[2] <- "7"
  folders <- two_folders(rows, changed)
  said <- testthat::capture_messages(compare_with_saved(
    folders[["new"]], folders[["saved"]], verbose = TRUE))
  testthat::expect_false(any(grepl("\\b7\\b", said[!grepl("Comparing", said)])))
})
testthat::test_that("a ten-digit number in a table is noticed", {
  folders <- two_folders(rows, data.frame(npi = "1234567893", difference = 0.1))
  testthat::expect_length(find_identifiers(folders[["new"]]), 1)
  testthat::expect_length(find_identifiers(folders[["saved"]]), 0)
  decimals <- two_folders(rows, data.frame(difference = 0.1234567893))
  testthat::expect_length(find_identifiers(decimals[["new"]]), 0)
})
testthat::test_that("folders that aren't there are refused", {
  testthat::expect_error(compare_with_saved("none", tempdir(), verbose = FALSE),
                         "new_folder")
})
testthat::test_that("hall of shame: the saved first look and trial aren't missed", {
  # The original mirabegron tables folder holds these three beside the study's seven.
  folders <- two_folders(rows, rows)
  for (table_name in c("source_counts.csv", "checks_trial.csv", "npi_by_year_trial.csv")) {
    readr::write_csv(rows, file.path(folders["saved"], table_name))
  }
  testthat::expect_equal(compare(folders)$table, "estimates.csv")
})
