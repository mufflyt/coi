setup_with <- function(..., study = "mirabegron", steps = "main") {
  practice <- practice_for(study)
  given <- utils::modifyList(list(
    study = study, reference_path = practice$reference_path,
    link_paths = practice$link_paths, database_paths = practice$database_paths,
    steps = steps, smallest_database_bytes = 1000, verbose = FALSE), list(...))
  do.call(check_rerun_setup, given)
}
finding_of <- \(setup, check) setup$finding[setup$check == check]

testthat::test_that("practice files are ready for both studies", {
  needs_duckdb()
  for (study in c("mirabegron", "imvexxy")) {
    setup <- setup_with(study = study, steps = NULL)
    testthat::expect_false(any(setup$finding == "stop"))
    testthat::expect_true(all(c("R", "Packages", "duckdb version", "Study code",
      "Reference list", "Link files", "Database: payments", "Database: partd",
      "Database: partd_later") %in% setup$check))
  }
  testthat::expect_false("Database: partd_later" %in% setup_with(steps = "main")$check)
})
testthat::test_that("hall of shame: a wrong path stops, and no empty database is made", {
  needs_duckdb()
  wrong_path <- tempfile(fileext = ".duckdb")
  database_paths <- practice_for("mirabegron")$database_paths
  database_paths[["partd"]] <- wrong_path
  setup <- setup_with(database_paths = database_paths)
  testthat::expect_equal(finding_of(setup, "Database: partd"), "stop")
  testthat::expect_false(file.exists(wrong_path))
})
testthat::test_that("hall of shame: an empty stand-in database stops", {
  needs_duckdb()
  empty_path <- tempfile(fileext = ".duckdb")
  connection <- DBI::dbConnect(duckdb::duckdb(), empty_path)
  DBI::dbDisconnect(connection, shutdown = TRUE)
  database_paths <- practice_for("mirabegron")$database_paths
  database_paths[["payments"]] <- empty_path
  setup <- setup_with(database_paths = database_paths, smallest_database_bytes = 1)
  testthat::expect_equal(finding_of(setup, "Database: payments"), "stop")
  setup <- setup_with(smallest_database_bytes = 1e9)
  testthat::expect_match(setup$found[setup$check == "Database: payments"], "too small")
})
testthat::test_that("hall of shame: a database this duckdb can't read is named", {
  needs_duckdb()
  # The first Medicare file was written by a newer DuckDB than the one in R.
  unreadable <- tempfile(fileext = ".duckdb")
  writeBin(as.raw(rep(7, 5000)), unreadable)
  database_paths <- practice_for("mirabegron")$database_paths
  database_paths[["partd"]] <- unreadable
  setup <- setup_with(database_paths = database_paths)
  testthat::expect_match(setup$found[setup$check == "Database: partd"], "can't open")
})
testthat::test_that("the link files must come in the original order", {
  needs_duckdb()
  setup <- setup_with(link_paths = rev(practice_for("mirabegron")$link_paths))
  testthat::expect_equal(finding_of(setup, "Link files"), "stop")
  testthat::expect_equal(finding_of(setup_with(link_paths = character()), "Link files"),
                         "look")
  testthat::expect_equal(finding_of(setup_with(link_paths = "none.csv"), "Link files"),
                         "stop")
})
testthat::test_that("a doctor listed twice, or a missing column, stops", {
  needs_duckdb()
  listed <- readr::read_csv(practice_for("mirabegron")$reference_path,
                            show_col_types = FALSE, col_types = "cccc")
  twice_path <- tempfile(fileext = ".csv")
  readr::write_csv(rbind(listed, listed[1, ]), twice_path)
  short_path <- tempfile(fileext = ".csv")
  readr::write_csv(listed["npi"], short_path)
  testthat::expect_equal(finding_of(setup_with(reference_path = twice_path),
                                    "Reference list"), "stop")
  short <- setup_with(reference_path = short_path)
  testthat::expect_match(short$found[short$check == "Reference list"], "gender")
})
testthat::test_that("a database that isn't given is named", {
  needs_duckdb()
  setup <- setup_with(database_paths = practice_for("mirabegron")$database_paths[1:2],
                      steps = "addendum_5")
  testthat::expect_equal(finding_of(setup, "Database: partd_later"), "stop")
})
