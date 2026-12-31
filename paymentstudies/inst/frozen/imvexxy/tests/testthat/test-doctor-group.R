# Who counts as an OBGYN: Medicare's specialty with the 2022 list, or without it.
estring_with <- function(doctors_from) choose_drug(
  "Estring", "estring", NULL, sold_from = 1996, class_label = "bladder drug",
  class_drugs = "oxybutynin", drug_in_class = FALSE, protocol = "mirabegron plan",
  doctors_from = doctors_from, verbose = FALSE)
mirabegron_with <- function(doctors_from) {
  drug <- ready_made_drug("mirabegron", verbose = FALSE)
  drug$doctors_from <- doctors_from
  drug
}
both <- "Medicare or the 2022 list"
medicare <- "Medicare only"

testthat::test_that("only Medicare's specialty lets a doctor in, and the list still labels", {
  npis <- sprintf("100000000%d", 1:5)
  types <- c("Obstetrics & Gynecology", "Gynecological Oncology", "Urology",
             "Obstetrics & Gynecology", "Urology")
  # Doctor 5 is filed under urology in 2013 and 2014 and as an OBGYN only later.
  claims <- purrr::map(seq_along(npis), \(place) toy_claim(
    npis[place], 2013:2022, "Estradiol", 30, types[place])) |> purrr::list_rbind()
  claims$medicare_type[claims$npi == npis[5] & claims$service_year > 2014] <-
    "Obstetrics & Gynecology"
  claims$brand <- "Estring"
  toy_files <- build_toy_files(
    toy_payment(npis, "2016-05-02", "ESTRING"), claims,
    tibble::tibble(npi = npis[c(1, 3)],
                   subspecialty = "Female Pelvic Medicine & Reconstructive Surgery",
                   gender = "F", vesicare_2019_files = 0))
  load_with <- \(doctors_from) {
    drug <- estring_with(doctors_from)
    connection <- open_databases(c(payments = toy_files$payments, partd = toy_files$partd))
    on.exit(DBI::dbDisconnect(connection, shutdown = TRUE))
    settings <- build_settings(drug, study_rules())
    load_study_records(connection, describe_sources(connection, settings, FALSE),
                       toy_files$reference, character(), drug, settings, NULL, FALSE)
  }
  with_list <- load_with(both)$doctor_traits
  testthat::expect_setequal(with_list$npi, npis[1:4])
  testthat::expect_equal(with_list$subspecialty[match(npis[1:4], with_list$npi)],
                         c("Urogynecology", "General", "Urogynecology", "General"))
  medicare_only <- load_with(medicare)$doctor_traits
  testthat::expect_setequal(medicare_only$npi, npis[c(1, 2, 4)])
  in_order <- medicare_only[match(npis[c(1, 2, 4)], medicare_only$npi), ]
  testthat::expect_equal(in_order$subspecialty, c("Urogynecology", "General", "General"))
  testthat::expect_equal(in_order$gender, c("F", "Unknown", "Unknown"))
})

testthat::test_that("Medicare only gives the answer of a list without the added doctors", {
  toy_files <- make_drug_world(700, random_seed = 4, filed_elsewhere = 80)
  shorter <- toy_files
  shorter$reference <- tempfile(fileext = ".csv")
  reference <- readr::read_csv(toy_files$reference, show_col_types = FALSE,
                               col_types = readr::cols(npi = "c"))
  readr::write_csv(reference[!reference$npi %in% toy_files$elsewhere, ],
                   shorter$reference)
  main_of <- \(files, doctors_from) run_toy(files, mirabegron_with(doctors_from), "full",
                                            analyses = "main")
  medicare_only <- main_of(toy_files, medicare)
  testthat::expect_equal(medicare_only$estimates, main_of(shorter, both)$estimates)
  testthat::expect_equal(medicare_only$flow, main_of(shorter, both)$flow)
  everyone <- main_of(toy_files, both)
  testthat::expect_equal(everyone$flow$doctors[1] != medicare_only$flow$doctors[1], TRUE)
  # The check step counts the same doctors on the payment side too.
  paid_in <- \(files, doctors_from) run_toy(files, mirabegron_with(doctors_from),
                                            "check")$payments_by_year
  testthat::expect_equal(paid_in(toy_files, medicare), paid_in(shorter, both))
})

testthat::test_that("the written choices say who counts, and older ones still match", {
  lines_for <- \(doctors_from) describe_choices(estring_with(doctors_from), study_rules())
  testthat::expect_match(paste(lines_for(medicare), collapse = " "),
                         "in its 2013 or 2014 files. The 2022 list adds nobody",
                         fixed = TRUE)
  testthat::expect_false(fingerprint_of(lines_for(medicare)) ==
                           fingerprint_of(lines_for(both)))
  # Written on December 28, 2026 for the mirabegron rerun on the Mac.
  mirabegron <- ready_made_drug("mirabegron", verbose = FALSE)
  testthat::expect_equal(fingerprint_of(describe_choices(mirabegron, study_rules())),
                         "dd6b0ad45613073aa1f4daaa91b28639")
  testthat::expect_error(estring_with("taxonomy codes"), "doctors_from")
})
