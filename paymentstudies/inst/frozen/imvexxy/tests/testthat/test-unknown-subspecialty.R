# A doctor who isn't on the 2022 list is unknown, never a generalist by default.
medicare_drug <- function(...) choose_drug(
  "Estring", "estring", NULL, sold_from = 1996, class_label = "bladder drug",
  class_drugs = "oxybutynin", drug_in_class = FALSE, verbose = FALSE, ...)
early_row <- function(npi) tibble::tibble(npi = npi, service_year = 2013, state = "CO")

testthat::test_that("hall of shame: missing from the list doesn't make a generalist", {
  on_list <- tibble::tibble(npi = c("1", "2", "3", "4"),
    subspecialty = c("Generalist", "Female Pelvic Medicine & Reconstructive Surgery",
                     "Maternal-Fetal Medicine", NA), gender = c("F", "M", NA, "F"))
  traits <- tidy_doctor_traits(early_row(as.character(1:5)), on_list, TRUE)
  testthat::expect_equal(traits$subspecialty,
                         c("General", "Urogynecology", "Other", "Unknown", "Unknown"))
  testthat::expect_equal(traits$gender, c("F", "M", "Unknown", "F", "Unknown"))
  # The mirabegron plan's own rule is still there, for that study.
  older <- tidy_doctor_traits(early_row(as.character(1:5)), on_list, FALSE)
  testthat::expect_equal(older$subspecialty,
                         c("General", "Urogynecology", "Other", "General", "General"))
})

testthat::test_that("a new drug keeps them unknown and a ready-made one doesn't", {
  testthat::expect_equal(medicare_drug()$unlisted_doctors, "unknown")
  testthat::expect_equal(medicare_drug()$doctors_from, "Medicare only")
  mirabegron <- ready_made_drug("mirabegron", verbose = FALSE)
  testthat::expect_equal(mirabegron$unlisted_doctors, "general")
  testthat::expect_equal(mirabegron$doctors_from, "Medicare or the 2022 list")
  common <- ready_made_drug("solifenacin", protocol = "common", verbose = FALSE)
  testthat::expect_equal(common$unlisted_doctors, "unknown")
  testthat::expect_equal(common$doctors_from, "Medicare only")
  testthat::expect_error(medicare_drug(unlisted_doctors = "maybe"), "unlisted_doctors")
})

testthat::test_that("the list can be left out, or read by the older rule", {
  stacked <- tibble::tibble(npi = as.character(1:4), paid = c(TRUE, FALSE, TRUE, FALSE),
    subspecialty = c("General", "Unknown", "Urogynecology", "Unknown"),
    gender = c("F", "Unknown", "M", "F"))
  without <- change_list_covariates(stacked, "without")
  testthat::expect_equal(length(unique(without$subspecialty)), 1)
  testthat::expect_equal(length(unique(without$gender)), 1)
  as_general <- change_list_covariates(stacked, "as general")
  testthat::expect_equal(as_general$subspecialty,
                         c("General", "General", "Urogynecology", "General"))
  testthat::expect_equal(as_general$gender, stacked$gender)
  neither <- change_list_covariates(stacked, "as general, no gender")
  testthat::expect_equal(neither$subspecialty, as_general$subspecialty)
  testthat::expect_equal(length(unique(neither$gender)), 1)
  testthat::expect_error(change_list_covariates(stacked, "other"))
})

testthat::test_that("both sensitivity analyses run, and match what they claim to be", {
  toy_files <- make_drug_world(700, random_seed = 4)
  # A third of the doctors are missing from the list.
  reference <- readr::read_csv(toy_files$reference, show_col_types = FALSE,
                               col_types = readr::cols(npi = "c"))
  shorter <- toy_files
  shorter$reference <- tempfile(fileext = ".csv")
  readr::write_csv(reference[seq_len(nrow(reference)) %% 3 > 0, ], shorter$reference)
  drug <- medicare_drug()
  rules <- quick_rules(smallest_subgroup = 10, smallest_prescribers = 5)
  study <- run_toy(shorter, drug, "full", analyses = "safeguards",
                   rules = rules)
  checked <- study$list_sensitivity
  testthat::expect_setequal(unique(checked$version),
    c("Main analysis", "Without the 2022 list", "Unlisted doctors as generalists",
      "Unlisted doctors as generalists, gender left out", "Listed generalists only",
      "Listed generalists and unlisted doctors"))
  testthat::expect_setequal(unique(checked$part), c("main", "earlier trend",
                                                    "main, generalists"))
  shown <- checked[checked$part == "main", ]
  testthat::expect_equal(shown$difference[shown$version == "Main analysis"],
                         study$estimates$difference[1])
  # The older rule gives exactly the study with "general" chosen from the start.
  testthat::expect_setequal(study$reading$part, c("Main analysis", "The 2022 list",
    "Which way it runs", "How the payment is defined"))
  older <- run_toy(shorter, medicare_drug(unlisted_doctors = "general"), "full",
                   analyses = "main", rules = rules)
  testthat::expect_equal(
    shown$difference[shown$version == "Unlisted doctors as generalists"],
    older$estimates$difference[1])
  # Hall of shame: with gender unknown for the same doctors, the older rule is the same
  # model as the main analysis. Only leaving gender out as well puts it to the test.
  testthat::expect_equal(shown$difference[shown$version ==
    "Unlisted doctors as generalists"], shown$difference[1])
  testthat::expect_false(isTRUE(all.equal(shown$difference[shown$version ==
    "Unlisted doctors as generalists, gender left out"], shown$difference[1])))
  # Without the list, a list with nobody on it gives the same answer.
  nobody <- toy_files
  nobody$reference <- tempfile(fileext = ".csv")
  blank <- reference
  blank$subspecialty <- NA
  blank$gender <- NA
  readr::write_csv(blank, nobody$reference)
  none <- run_toy(nobody, drug, "full", analyses = "main", rules = rules)
  testthat::expect_equal(shown$difference[shown$version == "Without the 2022 list"],
                         none$estimates$difference[1])
  testthat::expect_false(anyNA(shown$low))
})

testthat::test_that("the reading rule for the list was fixed in advance", {
  rows <- function(without, as_general) tibble::tibble(
    version = c("Main analysis", "Without the 2022 list",
                "Unlisted doctors as generalists"), part = "main",
    difference = c(0.04, without, as_general))
  testthat::expect_match(read_list_sensitivity(rows(0.045, 0.038)), "doesn't depend")
  testthat::expect_match(read_list_sensitivity(rows(0.045, 0.038)), "0.5 points")
  testthat::expect_match(read_list_sensitivity(rows(-0.001, 0.04)), "depends on the 2022")
  testthat::expect_match(read_list_sensitivity(rows(0.065, 0.04)), "depends on the 2022")
  testthat::expect_match(read_list_sensitivity(rows(NA, 0.04)), "can't be judged")
})
