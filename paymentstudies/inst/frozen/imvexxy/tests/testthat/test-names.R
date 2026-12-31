# Which spellings count as the drug. Written before the functions.
chosen <- function(...) {
  arguments <- utils::modifyList(list(
    drug_name = "Estrace", brand_names = "estrace", generic_names = NULL,
    sold_from = 2000, class_label = "vaginal estrogen",
    class_drugs = c("estradiol", "vagifem", "premarin"), verbose = FALSE), list(...),
    keep.null = TRUE)
  do.call(choose_drug, arguments)
}
status_of <- function(drug, products, generics = NA_character_, source = "claims") {
  sort_drug_names(tibble::tibble(product_name = products, generic_name = generics),
                  drug, source)
}

testthat::test_that("hall of shame: a brand wins over a longer generic name in its class", {
  # Taking the longest name, as the mirabegron code does, would file Estrace under
  # estradiol, because estradiol is the longer word.
  sorted <- status_of(chosen(), c("estrace", "estradiol", "vagifem"), "estradiol")
  testthat::expect_equal(sorted$is_drug, c(TRUE, FALSE, FALSE))
  testthat::expect_equal(sorted$is_class, c(TRUE, TRUE, TRUE))
  testthat::expect_match(sorted$status[2], "same generic")
})

testthat::test_that("hall of shame: a longer product name isn't the shorter one", {
  detrol <- chosen(drug_name = "Detrol", brand_names = "detrol",
                   class_drugs = c("detrol la", "vesicare"))
  sorted <- status_of(detrol, c("detrol", "detrol la", "detrol 2 mg"), NA)
  testthat::expect_equal(sorted$is_drug, c(TRUE, FALSE, TRUE))
  testthat::expect_true(all(sorted$is_class))
})

testthat::test_that("hall of shame: a short name isn't found inside another word", {
  ella <- chosen(drug_name = "Ella", brand_names = "ella", class_drugs = "plan b")
  sorted <- status_of(ella, c("ella", "ella 30mg", "stella", "ellagic", "ella30"))
  testthat::expect_equal(sorted$is_drug, c(TRUE, TRUE, FALSE, FALSE, TRUE))
  anywhere <- chosen(drug_name = "Ella", brand_names = "ella", class_drugs = "plan b",
                     match_names = "anywhere")
  testthat::expect_true(all(status_of(anywhere, c("ella", "stella"))$is_drug))
})

testthat::test_that("several spellings, several generics and stray marks all count", {
  drug <- chosen(drug_name = "Estradiol cream", brand_names = c("estrace", "vagifem"),
                 generic_names = c("estradiol", "oestradiol"), class_drugs = "premarin")
  sorted <- status_of(drug, c("ESTRACE\u00ae", " Vagifem  ", "estradiol", "generic"),
                      c("Estradiol", "Estradiol", "OESTRADIOL", "oestradiol valerate"))
  testthat::expect_true(all(sorted$is_drug))
})

testthat::test_that("combination products are left out unless asked for", {
  estradiol <- chosen(drug_name = "Estradiol", brand_names = "estrace",
                      generic_names = "estradiol", class_drugs = "premarin")
  products <- c("estrace", "activella", "amabelz", "junel", "estradiol")
  generics <- c("estradiol", "estradiol/norethindrone acet",
                "estradiol and norethindrone", "norethindrone-e.estradiol-iron",
                "estradiol")
  sorted <- status_of(estradiol, products, generics)
  testthat::expect_equal(sorted$is_drug, c(TRUE, FALSE, FALSE, FALSE, TRUE))
  testthat::expect_match(sorted$status[2], "combination")
  with_combinations <- chosen(drug_name = "Estradiol", brand_names = "estrace",
    generic_names = "estradiol", class_drugs = "premarin", count_combinations = TRUE)
  testthat::expect_true(all(status_of(with_combinations, products, generics)$is_drug))
  # A drug that is a combination itself is named by its brand or its full name.
  prempro <- chosen(drug_name = "Prempro", brand_names = "prempro",
                    generic_names = "estrogen,con/m-progest acet")
  testthat::expect_true(all(status_of(prempro, c("prempro", "other"),
                                      "estrogen,con/m-progest acet")$is_drug))
  # A biosimilar's four-letter ending is not a second drug.
  denosumab <- chosen(drug_name = "Denosumab", brand_names = "prolia",
                      generic_names = "denosumab")
  testthat::expect_true(status_of(denosumab, "jubbonti", "denosumab-bbdz")$is_drug)
})

testthat::test_that("names to leave out and words a payment must hold are followed", {
  premarin <- chosen(drug_name = "Premarin", brand_names = "premarin",
                     leave_out_names = "premarin iv",
                     payment_must_say = c(premarin = "vag|cream"))
  paid_names <- c("premarin", "premarin vaginal cream", "premarin iv")
  testthat::expect_equal(status_of(premarin, paid_names, NA, "payments")$is_drug,
                         c(FALSE, TRUE, FALSE))
  testthat::expect_match(status_of(premarin, paid_names, NA, "payments")$status[1],
                         "doesn't say")
  testthat::expect_equal(status_of(premarin, paid_names, NA, "claims")$is_drug,
                         c(TRUE, TRUE, FALSE))
})

testthat::test_that("missing and empty names never match", {
  sorted <- status_of(chosen(), c(NA, "", "estrace"), c(NA, "", NA))
  testthat::expect_equal(sorted$is_drug, c(FALSE, FALSE, TRUE))
  testthat::expect_false(anyNA(sorted$is_class))
  testthat::expect_equal(nrow(status_of(chosen(), character(), character())), 0)
})

testthat::test_that("a name that isn't in the files gets the closest ones", {
  found <- c("myrbetriq", "vesicare", "gemtesa", "premarin")
  testthat::expect_equal(suggest_names("mybetriq", found)[1], "myrbetriq")
  testthat::expect_length(suggest_names("mybetriq", character()), 0)
})

testthat::test_that("a drug outside its class list is not counted in the class", {
  outside <- chosen(drug_name = "Osphena", brand_names = "osphena",
                    class_drugs = "oxybutynin", drug_in_class = FALSE)
  sorted <- status_of(outside, c("osphena", "oxybutynin"))
  testthat::expect_equal(sorted$is_drug, c(TRUE, FALSE))
  testthat::expect_equal(sorted$is_class, c(FALSE, TRUE))
})
