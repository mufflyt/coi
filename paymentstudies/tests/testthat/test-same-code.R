# The code inside the package is the code that gave the studies' results.
testthat::test_that("the Imvexxy code is the one its own run wrote down", {
  testthat::expect_equal(fingerprint_code(package_path("frozen", "imvexxy")),
                         "c54a27fa050f48447de877c95f5e4a6c")
  testthat::expect_equal(fingerprint_code(package_path("frozen", "mirabegron")),
                         known_code()[["mirabegron"]])
})

testthat::test_that("hall of shame: the fingerprint doesn't depend on the computer", {
  # The studies' own run record sorted the files the way each computer likes. The same
  # code got one fingerprint on the Mac and another one here.
  code_folder <- package_path("frozen", "imvexxy")
  before <- Sys.getlocale("LC_COLLATE")
  withr::defer(Sys.setlocale("LC_COLLATE", before))
  fingerprints <- vapply(c("C", "C.UTF-8", "en_US.UTF-8"), \(locale) {
    suppressWarnings(Sys.setlocale("LC_COLLATE", locale))
    fingerprint_code(code_folder)
  }, "")
  testthat::expect_length(unique(fingerprints), 1)
})

testthat::test_that("one changed line in a study's code is noticed", {
  copied <- tempfile("code")
  dir.create(copied)
  file.copy(file.path(package_path("frozen", "imvexxy"), c("R", "existing")), copied,
            recursive = TRUE)
  testthat::expect_equal(fingerprint_code(copied), known_code()[["imvexxy"]])
  cat("# one more line\n", file = file.path(copied, "R", "study_rules.R"), append = TRUE)
  testthat::expect_false(fingerprint_code(copied) == known_code()[["imvexxy"]])
})

testthat::test_that("no doctor's list and no NPI comes with the package", {
  package_files <- list.files(package_path("frozen"), recursive = TRUE)
  testthat::expect_false(any(grepl("obgyn_reference_list", package_files)))
  testthat::expect_length(find_identifiers(package_path("frozen")), 0)
  testthat::expect_length(find_identifiers(package_path("saved")), 0)
  testthat::expect_length(find_identifiers(package_path("extdata")), 0)
})

testthat::test_that("the saved estimates are the published ones", {
  main_row <- \(study) readr::read_csv(file.path(package_path("saved", study), "tables",
    "estimates.csv"), show_col_types = FALSE)[1, ]
  mirabegron <- main_row("mirabegron")
  testthat::expect_equal(c(mirabegron$paid_doctors, mirabegron$comparison_doctors),
                         c(1128, 3490))
  testthat::expect_equal(round(100 * unlist(mirabegron[c("difference", "low", "high")]), 1),
                         c(difference = 10.3, low = 7.6, high = 12.9))
  imvexxy <- main_row("imvexxy")
  testthat::expect_equal(round(100 * unlist(imvexxy[c("difference", "low", "high")]), 1),
                         c(difference = 3.0, low = 2.4, high = 3.6))
})
