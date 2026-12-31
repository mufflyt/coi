testthat::test_that("the Imvexxy study reruns the same on one and on two processors", {
  needs_duckdb()
  one <- quick_rerun("imvexxy", workers = 1, samples = 8)
  two <- quick_rerun("imvexxy", workers = 2, samples = 8)
  testthat::expect_equal(one$steps$step, c("checks", "answer"))
  testthat::expect_identical(read_tables(one), read_tables(two))
  estimates <- readr::read_csv(file.path(one$output_folder, "tables", "tables",
                                         "estimates.csv"), show_col_types = FALSE)
  # The invented doctors go from no prescriber to 45 in 100 paid and 12 in 100 unpaid.
  testthat::expect_gt(estimates$difference[1], 0.1)
})
testthat::test_that("the choices of the real study are the ones written down", {
  toolbox <- load_test_tools()
  drug <- withr::with_dir(package_path("frozen", "imvexxy"), suppressMessages(
    source(file.path("drugs", "imvexxy.R"), local = toolbox)$value))
  testthat::expect_equal(
    toolbox$fingerprint_of(toolbox$describe_choices(drug, toolbox$study_rules())),
    "e4b90d092d871a986647b0aeba500209")
})
