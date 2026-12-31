# The whole chain on invented doctors, with few samples.
testthat::test_that("two reruns give the same tables, whatever a person's R settings", {
  needs_duckdb()
  first <- quick_rerun("mirabegron", steps = "main")
  # A start-up file that changes the random numbers would have changed the intervals.
  settings_path <- tempfile(fileext = ".R")
  writeLines("RNGkind('Wichmann-Hill'); set.seed(1); options(digits = 3)", settings_path)
  withr::local_envvar(R_PROFILE_USER = settings_path)
  second <- quick_rerun("mirabegron", steps = "main")
  testthat::expect_identical(read_tables(first), read_tables(second))
  testthat::expect_gt(length(read_tables(first)), 4)
  testthat::expect_true(is.na(first$same_answers))
  testthat::expect_equal(first$steps$finding, "finished")
  testthat::expect_true(all(c("Random seed", "Package, dplyr", "Input, reference list") %in%
                              first$record$item))
  estimates <- readr::read_csv(file.path(first$output_folder, "tables", "tables",
                                         "estimates.csv"), show_col_types = FALSE)
  testthat::expect_equal(nrow(estimates), 8)
  # The invented gain is 15 points, and the main analysis finds about that.
  testthat::expect_gt(estimates$difference[1], 0.05)
})
testthat::test_that("an unfinished run goes on, and only on the same files", {
  needs_duckdb()
  output_folder <- tempfile("rerun")
  first <- quick_rerun("mirabegron", steps = "main", output_folder = output_folder)
  testthat::expect_error(quick_rerun("mirabegron", steps = "main",
    output_folder = output_folder), "already holds files")
  # The finished step is skipped, so its table keeps its time.
  table_path <- file.path(output_folder, "tables", "tables", "estimates.csv")
  written_at <- file.mtime(table_path)
  second <- quick_rerun("mirabegron", steps = "addendum_7", output_folder = output_folder,
                        go_on = TRUE)
  testthat::expect_equal(file.mtime(table_path), written_at)
  testthat::expect_equal(second$steps$step, c("main", "addendum_7"))
  testthat::expect_true(dir.exists(file.path(output_folder, "tables", "tables_seventh")))
  testthat::expect_error(quick_rerun("mirabegron", steps = "main", samples = 7,
    output_folder = output_folder, go_on = TRUE), "differ from the run")
})
testthat::test_that("a step that fails says why, and nothing runs on missing files", {
  needs_duckdb()
  practice <- practice_for("mirabegron")
  practice$reference_path <- "none.csv"
  output_folder <- tempfile("rerun")
  testthat::expect_error(quick_rerun("mirabegron", practice = practice,
    output_folder = output_folder), "Nothing was run. Reference list")
  testthat::expect_false(dir.exists(output_folder))
  failing <- tempfile(fileext = ".R")
  writeLines("stop('the file ended too early')", failing)
  testthat::expect_match(paste(run_clean_session(failing, "x", FALSE), collapse = " "),
                         "the file ended too early")
})
