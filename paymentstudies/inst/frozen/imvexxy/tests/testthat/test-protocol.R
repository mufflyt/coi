# The common protocol: frozen, the same for every drug, and older plans untouched.
testthat::test_that("the protocol in the code is the frozen one, word for word", {
  protocol_path <- testthat::test_path("..", "..", "protocol", "common_protocol_v3.md")
  testthat::expect_equal(last_fingerprint(readLines(protocol_path, encoding = "UTF-8")),
                         fingerprint_of(describe_protocol(study_rules())))
  testthat::expect_equal(frozen_protocol()$fingerprint,
                         fingerprint_of(describe_protocol(study_rules())))
  testthat::expect_true(all(describe_protocol(study_rules()) %in%
                              readLines(protocol_path, encoding = "UTF-8")))
})

testthat::test_that("earlier versions of the protocol stay as they were", {
  mark <- \(version) last_fingerprint(readLines(testthat::test_path("..", "..", "protocol",
    paste0("common_protocol_v", version, ".md")), encoding = "UTF-8"))
  testthat::expect_equal(mark(1), "4f9291598e3db6cb2db4668f86786583")
  testthat::expect_equal(mark(2), "f541e33377cabc074bb016c3ea0f0dcc")
})

testthat::test_that("the protocol says what a reader must be able to check", {
  text <- paste(describe_protocol(study_rules()), collapse = " ")
  for (words in c("Medicare", "unknown", "Holm", "every drug tried", "One main analysis",
                  "earlier trend", "never \"caused\"", "missing", "left out",
                  "1,000 samples", "20261225", "validate", "Go or stop",
                  "name the drug alone", "even a doubling")) {
    testthat::expect_match(text, words, fixed = TRUE)
  }
})

testthat::test_that("choices name the protocol and say what was changed", {
  drug <- choose_drug("Osphena", "osphena", "ospemifene", sold_from = 2013,
                      covered_from = 2018, study_group = "all active", verbose = FALSE)
  as_frozen <- paste(describe_choices(drug, study_rules()), collapse = "\n")
  testthat::expect_match(as_frozen, frozen_protocol()$fingerprint, fixed = TRUE)
  testthat::expect_match(as_frozen, "Rules changed for this drug: none", fixed = TRUE)
  changed <- paste(describe_choices(drug, study_rules(smallest_paid_group = 100)),
                   collapse = "\n")
  testthat::expect_match(changed, "Rules changed for this drug: smallest_paid_group = 100",
                         fixed = TRUE)
  one_more <- choose_drug("Osphena", "osphena", "ospemifene", sold_from = 2013,
    covered_from = 2018, study_group = "all active",
    doctors_from = "Medicare or the 2022 list", verbose = FALSE)
  testthat::expect_match(paste(describe_choices(one_more, study_rules()), collapse = "\n"),
                         "Rules changed for this drug: doctors_from", fixed = TRUE)
})

testthat::test_that("hall of shame: choices written before keep their fingerprint", {
  mirabegron <- ready_made_drug("mirabegron", verbose = FALSE)
  testthat::expect_equal(fingerprint_of(describe_choices(mirabegron, study_rules())),
                         "dd6b0ad45613073aa1f4daaa91b28639")
})

testthat::test_that("every drug tried is on the list that sets the correction", {
  registry_path <- testthat::test_path("..", "..", "protocol", "drugs_tried.csv")
  tried <- read_drugs_tried(registry_path)
  testthat::expect_true(all(c("Myrbetriq", "Vesicare", "Estring", "Imvexxy") %in% tried$drug))
  testthat::expect_equal(nrow(tried), 8)
  testthat::expect_false(anyDuplicated(tried$drug) > 0)
  twice <- tempfile(fileext = ".csv")
  readr::write_csv(tried[c(1, 1), ], twice)
  testthat::expect_error(read_drugs_tried(twice), "twice")
})

testthat::test_that("hall of shame: a study that fails a go-or-stop rule never starts", {
  toy_files <- make_drug_world(500, random_seed = 6)
  drug <- ready_made_drug("solifenacin", protocol = "common", verbose = FALSE)
  folder <- tempfile("too_small")
  found <- run_toy(toy_files, drug, "validate", folder)
  small <- found$go_or_stop[found$go_or_stop$rule == "Newly paid doctors kept", ]
  testthat::expect_equal(small$finding, "stop")
  testthat::expect_true(file.exists(file.path(folder, "validation", "go_or_stop.csv")))
  testthat::expect_error(run_toy(toy_files, drug, "full", folder, analyses = "main",
                                 checked_first = FALSE), "Go or stop: Newly paid")
})

testthat::test_that("the full step waits for the real-data checks of a common study", {
  toy_files <- make_drug_world(500, random_seed = 6)
  drug <- ready_made_drug("solifenacin", protocol = "common", verbose = FALSE)
  folder <- tempfile("order")
  testthat::expect_error(run_toy(toy_files, drug, "full", folder, analyses = "main",
                                 checked_first = FALSE), "validate")
  easy <- let_all_go()
  easy_folder <- tempfile("order")
  run_toy(toy_files, drug, "validate", easy_folder, rules = easy)
  testthat::expect_no_error(run_toy(toy_files, drug, "full", easy_folder, rules = easy,
                                    analyses = "main", checked_first = FALSE))
})
