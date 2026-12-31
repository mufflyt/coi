# The payments step: how often the drug is named alone, and with what. No prescribing.
drug <- choose_drug("Imvexxy", "imvexxy", NULL, sold_from = 2018,
  class_label = "vaginal estrogen", class_drugs = c("vagifem", "premarin", "pvc"),
  baseline_years = 2016:2017, payment_years = 2019:2021, maker_names = "therapeuticsmd",
  verbose = FALSE)
npis <- sprintf("1%09d", 1:120)
one_file <- function() {
  payments <- dplyr::bind_rows(
    toy_payment(npis[1:40], "2019-03-05", "IMVEXXY"),
    toy_payment(npis[41:60], "2019-03-05", "Imvexxy", "Bijuva"),
    toy_payment(npis[61:75], "2020-03-05", "Imvexxy", "Annovera"),
    toy_payment(npis[76:90], "2020-03-05", "PVC", "Imvexxy"),
    # The first forty name Bijuva beside it a year later, which isn't their first.
    toy_payment(npis[1:40], "2020-05-05", "Imvexxy", "Bijuva"),
    toy_payment(npis[1:30], "2016-05-05", "Prolia"))
  claims <- dplyr::bind_rows(
    dplyr::mutate(toy_claim(rep(npis, each = 10), rep(2013:2022, 120), "Estradiol", 30),
                  brand = "Vagifem"),
    dplyr::mutate(toy_claim(npis[1:50], 2020, "Estradiol", 15), brand = "Imvexxy"))
  build_toy_files(payments, claims, tibble::tibble(npi = npis,
    subspecialty = "Generalist", gender = "F", vesicare_2019_files = 0))
}
folder <- tempfile("payments")
counted <- run_toy(one_file(), drug, "payments", folder)
number <- function(words, year = "all years", column = "payments") {
  found <- counted$named_alone
  as.numeric(found[[column]][grepl(words, found$payment) & found$year == year])
}

testthat::test_that("payments are counted by what they name beside the drug", {
  testthat::expect_equal(number("^Names Imvexxy$"), 130)
  testthat::expect_equal(number("alone$"), 40)
  testthat::expect_equal(number("alone$", "2019"), 40)
  testthat::expect_equal(number("with bijuva"), 60)
  testthat::expect_equal(number("with annovera"), 15)
  testthat::expect_equal(number("another vaginal estrogen"), 15)
  testthat::expect_equal(number("^Names Imvexxy$", "2020"), 70)
})

testthat::test_that("the first payment decides, not a later one", {
  # 1 to 40 were named alone first and with Bijuva later.
  first <- counted$first_named_alone
  testthat::expect_equal(first$doctors[first$first_payments == "All name it alone" &
                                         first$group == "All OBGYNs"], "40")
  testthat::expect_equal(first$doctors[first$first_payments == "At least one names more" &
                                         first$group == "All OBGYNs"], "50")
})

testthat::test_that("hall of shame: the step says nothing about prescribing", {
  testthat::expect_setequal(names(counted), c("named_alone", "first_named_alone"))
  words <- tolower(unlist(lapply(counted, \(one) c(names(one), unlist(one)))))
  testthat::expect_false(any(grepl("claim|prescri|outcome", words)))
  testthat::expect_true(file.exists(file.path(folder, "payments", "named_alone.csv")))
  testthat::expect_false(file.exists(file.path(folder, "tables", "estimates.csv")))
})
