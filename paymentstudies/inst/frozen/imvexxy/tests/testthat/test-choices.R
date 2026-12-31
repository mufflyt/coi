# The written record of the choices.
drug <- ready_made_drug("vibegron", last_year = 2024, verbose = FALSE)
write_quietly <- function(...) write_study_choices(..., verbose = FALSE)

testthat::test_that("everything chosen is in the file, in words", {
  choices_path <- file.path(tempfile("record"), "choices.md")
  write_quietly(drug, choices_path = choices_path, already_known = "The mirabegron result",
                written_at = as.POSIXct("2027-01-04 09:00", tz = "America/New_York"))
  text <- paste(readLines(choices_path), collapse = "\n")
  for (words in c("Gemtesa", "vibegron", "January 04, 2027", "The mirabegron result",
                  "First payments counted: 2021, 2022, 2023", "never read as none",
                  "Results for this drug already saved beside this file: no")) {
    testthat::expect_match(text, words, fixed = TRUE)
  }
})

testthat::test_that("hall of shame: a later change is added with its reason", {
  choices_path <- file.path(tempfile("record"), "choices.md")
  write_quietly(drug, choices_path = choices_path)
  before <- readLines(choices_path)
  testthat::expect_message(write_study_choices(drug, choices_path = choices_path),
                           "Nothing changed")
  testthat::expect_equal(readLines(choices_path), before)
  changed <- ready_made_drug("vibegron", last_year = 2022, verbose = FALSE)
  testthat::expect_error(write_quietly(changed, choices_path = choices_path),
                         "change_reason")
  dir.create(file.path(dirname(choices_path), "tables"))
  writeLines("x", file.path(dirname(choices_path), "tables", "estimates.csv"))
  write_quietly(changed, choices_path = choices_path, change_reason = "No later files")
  after <- readLines(choices_path)
  testthat::expect_equal(after[seq_along(before)], before)
  testthat::expect_match(paste(after, collapse = " "), "Why it changed: No later files")
  testthat::expect_match(paste(after, collapse = " "), "beside this file: yes")
  testthat::expect_equal(sum(grepl("^## Version", after)), 2)
})

testthat::test_that("any changed choice or rule changes the fingerprint", {
  mark <- \(one_drug, rules = study_rules()) fingerprint_of(describe_choices(one_drug,
                                                                             rules))
  first <- mark(drug)
  testthat::expect_equal(mark(drug), first)
  for (part in c("brand_names", "class_drugs", "study_group", "leave_out_names",
                 "match_names")) {
    other <- drug
    other[[part]] <- if (part == "study_group") "all active" else "something else"
    testthat::expect_false(mark(other) == first)
  }
  testthat::expect_false(mark(drug, study_rules(smallest_paid_group = 100)) == first)
  testthat::expect_false(mark(drug, study_rules(random_seed = 1)) == first)
})

testthat::test_that("a drug that wasn't made here is refused", {
  testthat::expect_error(write_quietly(list(drug_name = "Gemtesa")), "choose_drug")
})
