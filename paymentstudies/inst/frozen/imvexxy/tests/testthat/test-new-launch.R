# A drug that came to market in 2018: its doctors are described in the years before it.
launch_drug <- function(...) choose_drug("Imvexxy", "imvexxy", NULL, sold_from = 2018,
  class_label = "vaginal estrogen", class_drugs = c("vagifem", "premarin", "pvc"),
  baseline_years = 2016:2017, payment_years = 2018:2021,
  maker_names = c("therapeuticsmd", "mayne pharma"),
  related_drug = c(Bijuva = "bijuva"), verbose = FALSE, ...)

testthat::test_that("the specialty is read in the years that describe the doctors", {
  rules <- study_rules()
  testthat::expect_equal(build_settings(launch_drug(), rules)$specialty_years, 2016:2017)
  # The mirabegron plan keeps its own years, whatever the drug.
  older <- launch_drug(protocol = "mirabegron plan")
  testthat::expect_equal(build_settings(older, rules)$specialty_years, 2013:2014)
  testthat::expect_match(paste(describe_choices(launch_drug(), rules), collapse = " "),
                         "in its 2016 or 2017 files", fixed = TRUE)
  # Payments without an NPI are still linked in 2013 and 2014.
  testthat::expect_equal(build_settings(launch_drug(), rules)$link_years, 2013:2014)
})

testthat::test_that("hall of shame: an OBGYN since 2016 is in, a former one is out", {
  npis <- sprintf("1%09d", 1:40)
  years <- 2013:2022
  type_in <- function(place, year) dplyr::case_when(
    place == 1 & year < 2016 ~ "Student in an Organized Health Care Education/Training Program",
    place == 2 & year >= 2016 ~ "Urology", .default = "Obstetrics & Gynecology")
  claims <- purrr::map(seq_along(npis), \(place) dplyr::mutate(toy_claim(npis[place],
    years, "Estradiol", 30, type_in(place, years)), brand = "Vagifem")) |>
    purrr::list_rbind()
  claims <- dplyr::bind_rows(claims, dplyr::mutate(toy_claim(rep(npis, each = 4),
    rep(2019:2022, 40), "Estradiol", 15), brand = "Imvexxy"))
  payments <- dplyr::bind_rows(
    toy_payment(npis[1:20], sprintf("%d-03-05", rep(2018:2021, 5)), "IMVEXXY"),
    toy_payment(npis[1:10], "2013-09-15", "Prolia"))
  reference <- tibble::tibble(npi = npis, subspecialty = "Generalist", gender = "F",
                              vesicare_2019_files = 0)
  toy_files <- build_toy_files(payments, claims, reference)
  connection <- open_databases(c(payments = toy_files$payments, partd = toy_files$partd))
  withr::defer(DBI::dbDisconnect(connection, shutdown = TRUE))
  settings <- build_settings(launch_drug(), quick_rules())
  records <- load_study_records(connection, describe_sources(connection, settings, FALSE),
    toy_files$reference, character(), launch_drug(), settings, NULL, FALSE)
  testthat::expect_true(npis[1] %in% records$doctor_traits$npi)
  testthat::expect_false(npis[2] %in% records$doctor_traits$npi)
  testthat::expect_equal(nrow(records$doctor_traits), 39)
  specialties <- read_early_specialties(connection,
    describe_sources(connection, settings, FALSE)$partd_tables, settings)
  testthat::expect_equal(specialties$specialty[specialties$npi == npis[2]], "Urology")
})

testthat::test_that("hall of shame: pvc is Premarin Vaginal Cream in a payment", {
  estring <- suppressMessages(source(testthat::test_path("..", "..", "drugs",
    "estring.R"), local = new.env(parent = globalenv()))$value)
  imvexxy <- suppressMessages(source(testthat::test_path("..", "..", "drugs",
    "imvexxy.R"), local = new.env(parent = globalenv()))$value)
  testthat::expect_true("pvc" %in% estring$class_drugs)
  testthat::expect_true("pvc" %in% estring$related_drug$names)
  testthat::expect_true("pvc" %in% imvexxy$class_drugs)
  testthat::expect_equal(imvexxy$baseline_years, 2016:2017)
  testthat::expect_true(all(imvexxy$payment_years >= 2018))
})

testthat::test_that("new to the company leaves out both sides' earlier contacts", {
  stacked <- tibble::tibble(npi = c("1", "2", "3", "4", "5"), comparison_id = "2019",
                            paid = c(TRUE, TRUE, TRUE, FALSE, FALSE))
  months <- tibble::tibble(npi = c("1", "2", "4"),
    payment_month = as.Date(c("2018-12-01", "2019-01-01", "2013-09-01")),
    n_same_maker = 1)
  kept <- keep_new_to_company(stacked, list(payment_months = months))
  # Doctor 2's first other payment came in the payment year itself, which is allowed.
  testthat::expect_equal(kept$npi, c("2", "3", "5"))
})
