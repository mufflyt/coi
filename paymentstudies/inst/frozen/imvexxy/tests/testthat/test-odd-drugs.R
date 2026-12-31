# Drugs with few payments, no claims, no class or a missing year.
toy_files <- make_drug_world(700, random_seed = 4)
testthat::test_that("few payments and few prescribers give a sentence, not a number", {
  rare <- ready_made_drug("prasterone", verbose = FALSE)
  study <- run_toy(toy_files, rare, "full", rules = quick_rules(smallest_prescribers = 1))
  testthat::expect_true(is.na(study$estimates$difference[1]))
  testthat::expect_match(study$reading$reading[1], "^No estimate: fewer than 50 newly paid")
  # Nothing more is run after that.
  testthat::expect_null(study$added_estimates)
  few_prescribers <- run_toy(toy_files, ready_made_drug("ospemifene", verbose = FALSE),
                             "full", rules = quick_rules(smallest_prescribers = 5000))
  testthat::expect_match(few_prescribers$reading$reading[1], "visibly prescribe")
  testthat::expect_true(is.na(few_prescribers$estimates$difference[1]))
})

testthat::test_that("a drug nobody was paid about, or prescribed, stops with a reason", {
  nobody <- choose_drug("Mybetriq", "mybetriq", NULL, sold_from = 2012,
                        class_label = "bladder drug", class_drugs = "oxybutynin",
                        verbose = FALSE)
  testthat::expect_error(run_toy(toy_files, nobody, "check"), "myrbetriq")
  # Paid about, but given in the office and billed elsewhere.
  office <- choose_drug("Prolia", "prolia", "denosumab", sold_from = 2010,
                        study_group = "all active", verbose = FALSE)
  testthat::expect_error(run_toy(toy_files, office, "check"), "Part B")
})

testthat::test_that("a missing payment year stops the full run and names the year", {
  gaps <- choose_drug("Premarin", "premarin", NULL, sold_from = 1978,
                      class_label = "bladder drug", class_drugs = "oxybutynin",
                      drug_in_class = FALSE, verbose = FALSE)
  # Premarin claims are missing altogether here, so give it Estring's.
  gaps$brand_names <- c("premarin", "estring")
  gaps$payment_must_say <- c(estring = "never")
  testthat::expect_error(run_toy(toy_files, gaps, "full"), NA)
  pamphlet <- choose_drug("Pamphlet", c("osteoporosis pamphlet", "estring"), NULL,
    sold_from = 1978, study_group = "all active", payment_must_say = c(estring = "never"),
    verbose = FALSE)
  testthat::expect_error(run_toy(toy_files, pamphlet, "full"), "2015, 2017")
})

testthat::test_that("a drug without a class runs among all active OBGYNs", {
  alone <- choose_drug("Osphena", "osphena", "ospemifene", sold_from = 2013,
                       covered_from = 2018, study_group = "all active", verbose = FALSE)
  study <- run_toy(toy_files, alone, "full", rules = quick_rules(smallest_subgroup = 20))
  testthat::expect_false(is.na(study$estimates$difference[1]))
  testthat::expect_match(study$estimates$note[study$estimates$analysis ==
                                                "3 Class prescribers only"], "no class")
  testthat::expect_false("Share of the class" %in% study$added_estimates$question)
  testthat::expect_false(any(grepl("Any other", study$added_estimates$analysis)))
})

testthat::test_that("the Estring file counts the brand and no other estradiol", {
  estring <- source(testthat::test_path("..", "..", "drugs", "estring.R"))$value
  names_found <- tibble::tibble(
    product_name = c("Estring", "Estradiol", "Yuvafem", "Premarin"),
    generic_name = c("Estradiol", "Estradiol", "Estradiol", "Estrogens, Conjugated"))
  sorted <- sort_drug_names(names_found, estring, "claims")
  testthat::expect_equal(sorted$is_drug, c(TRUE, FALSE, FALSE, FALSE))
  testthat::expect_equal(sorted$is_class, c(TRUE, FALSE, TRUE, TRUE))
  testthat::expect_equal(sorted$is_related, c(FALSE, FALSE, FALSE, TRUE))
  # The trial step rehearses the whole study and gives no answer.
  trial <- run_toy(toy_files, estring, "trial",
                   rules = quick_rules(smallest_subgroup = 20, trial_doctors = 900))
  testthat::expect_named(trial, "checks")
  testthat::expect_true(all(trial$checks$passed))
})
