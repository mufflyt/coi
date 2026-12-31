# The drug files in drugs/, and the two earlier Estring choices.
in_folder <- function(...) testthat::test_path("..", "..", ...)

testthat::test_that("every drug file gives a drug, and new ones follow the protocol", {
  for (drug_file in list.files(in_folder("drugs"), full.names = TRUE)) {
    if (grepl("template", drug_file)) next
    drug <- suppressMessages(source(drug_file, local = new.env(parent = globalenv()))$value)
    testthat::expect_s3_class(drug, "study_drug")
    testthat::expect_equal(drug$protocol, if (grepl("mirabegron", drug_file))
      "mirabegron plan" else "common")
  }
})

testthat::test_that("hall of shame: the first two Estring choices can still be made", {
  earlier <- function(doctors_from) choose_drug(
    drug_name = "Estring", brand_names = "estring", generic_names = NULL,
    sold_from = 1996, class_label = "vaginal estrogen",
    class_drugs = c("estrace", "vagifem", "yuvafem", "imvexxy", "premarin"),
    protocol = "mirabegron plan", doctors_from = doctors_from, payment_years = 2015:2021,
    related_drug = c(Premarin = "premarin"),
    reason = "Many OBGYNs were paid about it and prescribe it through Medicare",
    verbose = FALSE)
  mark <- \(doctors_from) fingerprint_of(describe_choices(earlier(doctors_from),
                                                          study_rules()))
  testthat::expect_equal(mark("Medicare or the 2022 list"),
                         "cd2b418f94b7b3d8d2b3a112c5a4858d")
  testthat::expect_equal(mark("Medicare only"), "178b030b2e34e1d4b467a29c2792524e")
})

testthat::test_that("a study's file matches its last choices, or the study was stopped", {
  for (study in list.files(in_folder("studies"))) {
    choices <- readLines(in_folder("studies", study, "choices.md"), encoding = "UTF-8")
    drug <- suppressMessages(source(in_folder("drugs", paste0(study, ".R")),
                                    local = new.env(parent = globalenv()))$value)
    if (file.exists(in_folder("studies", study, "stopped.md"))) next
    testthat::expect_equal(last_fingerprint(choices),
                           fingerprint_of(describe_choices(drug, study_rules())))
  }
})

testthat::test_that("the stopped Estring study keeps its four choices", {
  choices <- readLines(in_folder("studies", "estring", "choices.md"), encoding = "UTF-8")
  testthat::expect_equal(sub("Fingerprint: ", "", grep("^Fingerprint", choices,
                                                       value = TRUE)),
    c("cd2b418f94b7b3d8d2b3a112c5a4858d", "178b030b2e34e1d4b467a29c2792524e",
      "5c05e5a140cb9cb84e20505ec796e18d", "7004738d2e05e6f48d716fa3e5f79793"))
  testthat::expect_true(file.exists(in_folder("studies", "estring", "stopped.md")))
})
