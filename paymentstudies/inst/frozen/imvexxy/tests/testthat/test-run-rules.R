# The choices file, the lock on an earlier run, refused inputs and the console.
toy_files <- make_drug_world(700, random_seed = 4)
gemtesa <- ready_made_drug("vibegron", last_year = 2024, verbose = FALSE)

testthat::test_that("the full step needs the choices, unchanged, and one folder each", {
  drug <- ready_made_drug("solifenacin", verbose = FALSE)
  run_with <- \(chosen, folder, rules = quick_rules()) run_drug_study(
    drug = chosen, step = "full", analyses = "main", reference_path = toy_files$reference,
    table_folder = file.path(folder, "tables"),
    choices_path = file.path(folder, "choices.md"), rules = rules,
    bands_path = testthat::test_path("..", "..", "inputs", "dollar_bands.csv"),
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    verbose = FALSE)
  folder <- tempfile("vesicare")
  testthat::expect_error(run_with(drug, folder), "Write the choices down")
  write_study_choices(drug, quick_rules(), file.path(folder, "choices.md"),
                      verbose = FALSE)
  study <- run_with(drug, folder)
  testthat::expect_false(is.na(study$estimates$difference[1]))
  # The same choices give the same answer again.
  testthat::expect_equal(run_with(drug, folder)$estimates, study$estimates)
  other_years <- ready_made_drug("solifenacin", verbose = FALSE)
  other_years$payment_years <- 2015:2016
  testthat::expect_error(run_with(other_years, folder), "differ from the choices")
  write_study_choices(other_years, quick_rules(), file.path(folder, "choices.md"),
                      change_reason = "A test", verbose = FALSE)
  testthat::expect_error(run_with(other_years, folder), "already holds results")
})

testthat::test_that("an earlier run's main result can be asked for as a lock", {
  drug <- ready_made_drug("solifenacin", verbose = FALSE)
  first <- tempfile("first")
  run_toy(toy_files, drug, "full", first, analyses = "main")
  saved_path <- file.path(first, "tables", "estimates.csv")
  testthat::expect_no_error(run_toy(toy_files, drug, "full", analyses = "main",
                                    saved_estimates_path = saved_path))
  saved <- readr::read_csv(saved_path, show_col_types = FALSE)
  saved$difference[1] <- saved$difference[1] + 0.001
  readr::write_csv(saved, saved_path)
  testthat::expect_error(run_toy(toy_files, drug, "full", analyses = "main",
                                 saved_estimates_path = saved_path), "differs")
})

testthat::test_that("bad inputs are refused with a reason", {
  testthat::expect_error(run_drug_study(step = "everything"), "step must be")
  testthat::expect_error(run_drug_study(reference_path = "nowhere.csv"), "Copy it there")
  testthat::expect_error(run_toy(toy_files, gemtesa, "check", analyses = "extra"),
                         "analyses can be")
  testthat::expect_error(run_toy(toy_files, list(last_year = 2022), "check"),
                         "choose_drug")
  without_later <- toy_files
  without_later$later <- NULL
  testthat::expect_error(run_drug_study(gemtesa, reference_path = toy_files$reference,
    bands_path = testthat::test_path("..", "..", "inputs", "dollar_bands.csv"),
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    verbose = FALSE, table_folder = tempfile()), "2023")
})

testthat::test_that("everything is said on the console and no log file is made", {
  study_folder <- tempfile("talk")
  said <- testthat::capture_messages(utils::capture.output(run_drug_study(
    drug = ready_made_drug("solifenacin", verbose = FALSE), step = "check",
    reference_path = toy_files$reference, table_folder = file.path(study_folder, "tables"),
    bands_path = testthat::test_path("..", "..", "inputs", "dollar_bands.csv"),
    database_paths = c(payments = toy_files$payments, partd = toy_files$partd),
    verbose = TRUE)))
  said <- paste(said, collapse = "")
  for (words in c("Drug: Vesicare", "Reference list", "Loading Prescriber",
                  "Product names in the files", "Wrote ", "Check finished")) {
    testthat::expect_match(said, words)
  }
  testthat::expect_true(all(grepl("[.]csv$", list.files(study_folder, recursive = TRUE))))
})

testthat::test_that("the databases are found by either project's settings", {
  payments <- tempfile(fileext = ".duckdb")
  partd <- tempfile(fileext = ".duckdb")
  later <- tempfile(fileext = ".duckdb")
  file.create(payments, partd, later)
  withr::local_envvar(
    DRUG_STUDY_PAYMENTS_DUCKDB = NA, DRUG_STUDY_PARTD_DUCKDB = partd,
    DRUG_STUDY_PARTD_LATER_DUCKDB = NA, MYRBETRIQ_PAYMENTS_DUCKDB = payments,
    MYRBETRIQ_PARTD_DUCKDB = "an older one", MYRBETRIQ_PARTD_LATER_DUCKDB = NA)
  found <- find_study_databases(list(data_years = 2013:2022), verbose = FALSE)
  testthat::expect_named(found, c("payments", "partd"))
  testthat::expect_equal(basename(found), basename(c(payments, partd)),
                         ignore_attr = TRUE)
  testthat::expect_error(find_study_databases(list(data_years = 2013:2024), FALSE),
                         "2023 and 2024 Part D files")
  withr::local_envvar(MYRBETRIQ_PARTD_LATER_DUCKDB = later)
  testthat::expect_named(find_study_databases(list(data_years = 2013:2024), FALSE),
                         c("payments", "partd", "partd_later"))
})
