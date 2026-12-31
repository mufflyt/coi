# The real-data checks, on invented files with planted faults.
drug <- choose_drug("Estring", "estring", NULL, sold_from = 1996,
  class_label = "vaginal estrogen", class_drugs = c("vagifem", "premarin"),
  payment_years = 2015:2020, maker_names = "pfizer", related_drug = c(Premarin = "premarin"), verbose = FALSE)
rules <- let_all_go(quick_rules(smallest_subgroup = 5, smallest_prescribers = 5))

# Real check digits, made up: the first nine digits are only a counter.
valid_npis <- function(how_many, from = 100000000) {
  purrr::map_chr(from + seq_len(how_many), \(stem) {
    tries <- paste0(stem, 0:9)
    tries[has_valid_check_digit(tries)]
  })
}

# 60 paid and 120 unpaid OBGYNs with Vagifem claims every year. Then planted cases:
# doctors 1 to 12 skip a year, 13 to 24 are filed under urology and are only on the list.
make_estring_files <- function() {
  npis <- valid_npis(180)
  paid <- npis[1:60]
  years <- rep(2015:2020, 10)
  claims <- toy_claim(rep(npis, each = 10), rep(2013:2022, 180), "Estradiol", 30) |>
    dplyr::mutate(brand = "Vagifem")
  # The year before the payment is missing for 1 to 12.
  gone <- paste(npis[1:12], years[1:12] - 1)
  gone <- gone[!grepl(" 2014$", gone)]
  claims <- dplyr::filter(claims, !paste(.data$npi, .data$service_year) %in% gone)
  seen <- toy_claim(rep(npis[seq(1, 180, 3)], each = 10), rep(2013:2022, 60),
                    "Estradiol", 15) |> dplyr::mutate(brand = "Estring")
  seen <- dplyr::filter(seen, !paste(.data$npi, .data$service_year) %in% gone)
  claims <- dplyr::bind_rows(claims, seen)
  claims$medicare_type[claims$npi %in% npis[13:24]] <- "Urology"
  payments <- dplyr::bind_rows(
    toy_payment(paid, sprintf("%d-03-05", years), "ESTRING"),
    toy_payment(paid[1:20], sprintf("%d-06-05", years[1:20]), "Estring", "Premarin"),
    toy_payment(paid[21:40], sprintf("%d-07-05", years[21:40]), "Estring", "Lyrica"),
    toy_payment(npis[61:90], "2016-02-01", "Premarin"),
    toy_payment(npis[91:110], "2016-02-01", "Lyrica"),
    toy_payment(npis[111:130], "2016-02-01", "Vagifem"),
    toy_payment(paid[30:59], "2014-05-01", "Chantix"))
  payments$maker <- ifelse(payments$product == "Vagifem", "Novo Nordisk Inc",
                           "PFIZER INC.")
  payments$nature <- "Food and Beverage"
  reference <- tibble::tibble(npi = npis[c(13:24, 25:150)],
    subspecialty = "Generalist", gender = "F", vesicare_2019_files = 0)
  list(npis = npis, payments = payments, claims = claims, reference = reference)
}
pieces <- make_estring_files()
as_files <- \(changed = pieces) build_toy_files(changed$payments, changed$claims,
                                                changed$reference)
folder <- tempfile("validated")
checked <- run_toy(as_files(), drug, "validate", folder, rules = rules)
finding_of <- \(tables, words) {
  rows <- tables$validity_checks
  rows$finding[grepl(words, rows$check)]
}

testthat::test_that("clean files pass every check", {
  testthat::expect_false("stop" %in% checked$validity_checks$finding)
  testthat::expect_equal(checked$validity_checks$check[
    checked$validity_checks$finding == "look closer"], character())
  testthat::expect_true(file.exists(file.path(folder, "validation",
                                              "validity_checks.csv")))
  testthat::expect_true(file.exists(file.path(folder, "validation", "run_record.csv")))
})

testthat::test_that("hall of shame: no table shows prescribing after a payment", {
  words <- unlist(lapply(checked, \(one_table) c(names(one_table), unlist(one_table))))
  testthat::expect_false(any(grepl("paid_after|comparison_after|outcome|claims after",
                                   words)))
  testthat::expect_true(all(grepl("before", checked$before_first_payment$came_before)))
})

testthat::test_that("the go-or-stop table comes with the checks", {
  rules_found <- checked$go_or_stop
  testthat::expect_equal(nrow(rules_found), 5)
  # Every first payment here names Estring alone, in March.
  testthat::expect_equal(rules_found$measured[grepl("alone", rules_found$rule)], "1")
  testthat::expect_equal(sum(grepl("^Go or stop", checked$validity_checks$check)), 5)
})

testthat::test_that("the 5,412 kind of count is explained to the last doctor", {
  steps <- checked$reconciliation
  number <- \(words) as.numeric(steps$doctors[grepl(words, steps$step)])
  testthat::expect_equal(number("Medicare or the 2022 list$"), 60)
  testthat::expect_equal(number("Urology$"), 12)
  testthat::expect_equal(number("Added by"), 0)
  testthat::expect_equal(number("OBGYNs by Medicare's specialty$"), 48)
  # Doctors 1 to 12 were first paid in 2015 to 2020 twice; 2014 rows weren't removed.
  kept <- steps$doctors[grepl("main analysis", steps$step)]
  testthat::expect_true(kept %in% c("all but 1 to 10", "hidden"))
})

testthat::test_that("everyone lands in one row of the attrition table", {
  # With 1 to 10 left out somewhere the table hides them, so add up the plain counts.
  toy_files <- as_files()
  connection <- open_databases(c(payments = toy_files$payments, partd = toy_files$partd))
  withr::defer(DBI::dbDisconnect(connection, shutdown = TRUE))
  settings <- build_settings(drug, rules)
  records <- load_study_records(connection, describe_sources(connection, settings, FALSE),
                                toy_files$reference, character(), drug, settings, NULL,
                                FALSE)
  main_stack <- stack_comparisons(records, yearly_comparisons(settings$payment_years),
                                  settings)
  place <- place_doctors(records, main_stack, settings)
  testthat::expect_false(anyNA(place))
  testthat::expect_equal(length(place), 168)
  steps <- count_attrition(records, main_stack, settings)
  testthat::expect_equal(steps$doctors[1], "168")
  testthat::expect_true(any(grepl("the year before the first payment", steps$step)))
  # The same newly paid doctors as the main analysis itself.
  testthat::expect_equal(sum(grepl("^Newly paid", place)),
                         length(unique(main_stack$npi[main_stack$paid])))
})

testthat::test_that("unknown subspecialty is counted for both sides", {
  groups <- checked$subspecialty_groups
  unknown <- groups[groups$subspecialty == "Unknown", ]
  # 180 - 12 urologists; 1 to 12 and 151 to 180 aren't on the list.
  testthat::expect_equal(unknown$doctors[unknown$group == "All OBGYNs"], "42")
  testthat::expect_equal(unknown$share[unknown$group == "All OBGYNs"], round(42 / 168, 4))
  missing <- checked$missing_facts
  testthat::expect_setequal(unique(missing$group), c("All OBGYNs",
    "Newly paid, main analysis", "Comparison, main analysis"))
})

testthat::test_that("listed and unlisted doctors are followed to the list's own year", {
  followed <- checked$listed_and_unlisted
  testthat::expect_equal(followed$of_doctors, rep(c("126", "42"), each = 3))
  testthat::expect_equal(unique(followed$with_a_part_d_row_in), c(2013, 2018, 2022))
  testthat::expect_equal(followed$share[followed$with_a_part_d_row_in == 2022], c(1, 1))
})

testthat::test_that("payments are sorted by what they name", {
  kinds <- checked$payment_kinds
  all_years <- kinds[kinds$year == "all years", ]
  number <- \(words) all_years$payments[grepl(words, all_years$kind)]
  testthat::expect_equal(number("drug alone"), 48)
  testthat::expect_equal(number("another drug of its class"), 12)
  testthat::expect_equal(number("other products$")[1], 16)
  testthat::expect_equal(number("not this one"), 50)
  testthat::expect_equal(number("Same company"), 50)
  testthat::expect_equal(checked$named_together$named_with_the_drug[1], "lyrica")
  testthat::expect_equal(checked$payment_makers$company, "pfizer inc.")
  testthat::expect_true("vagifem" %in% checked$class_names$product_name)
})

testthat::test_that("what came before the payment is read in the years before only", {
  before <- checked$before_first_payment
  testthat::expect_true(any(grepl("Visible Estring claims 1 year before",
                                  before$came_before)))
  testthat::expect_true(any(grepl("same company", before$came_before)))
  shares <- stats::na.omit(before$comparison_share)
  testthat::expect_true(all(shares >= 0 & shares <= 1))
})

testthat::test_that("hall of shame: a year nobody was paid has nobody left out", {
  testthat::expect_equal(first_missing_year(character(), 2021, toy_doctor_years("1")),
                         character())
})

testthat::test_that("hall of shame: 58 kept of 60 would show that two left", {
  testthat::expect_equal(hide_near_total(c("58", "40", "60", "hidden"), c(58, 40, 60, 55),
                                         60),
                         c("all but 1 to 10", "40", "60", "hidden"))
})

testthat::test_that("hall of shame: a total never gives one hidden year away", {
  shown <- hide_total_of_one(cbind(c("50", "1 to 10", "53", "20", "30", "50")),
                             c("a", "a", "a", "b", "b", "b"),
                             c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE))
  testthat::expect_equal(shown[, 1], c("50", "1 to 10", "hidden", "20", "30", "50"))
  # With two hidden years the total says nothing about either.
  testthat::expect_equal(hide_total_of_one(cbind(c("1 to 10", "1 to 10", "12")),
                                           rep("a", 3), c(FALSE, FALSE, TRUE))[3, 1], "12")
})

testthat::test_that("hall of shame: planted faults are found", {
  changed <- pieces
  # A payment that names the ring only as a device, in a year that shows who was paid.
  device <- toy_payment(pieces$npis[100], "2014-03-01", NA_character_)
  device$device <- "ESTRING vaginal ring"
  device$maker <- "Pfizer Inc."
  changed$payments <- dplyr::bind_rows(pieces$payments, device)
  # A company that isn't the drug's own, the same payment three times over, and names
  # that don't agree.
  changed$payments$maker[1:30] <- "Someone Else LLC"
  changed$payments <- dplyr::bind_rows(changed$payments, changed$payments[1:40, ],
                                       changed$payments[1:40, ])
  changed$payments$last_name <- "Roe"
  found <- run_toy(as_files(changed), drug, "validate", rules = rules)
  for (words in c("only as a device", "own company", "look repeated",
                  "last name agrees in both files, NPI on the payment")) {
    testthat::expect_equal(finding_of(found, words), "look closer")
  }
})

testthat::test_that("hall of shame: a claim count under 11 stops the full step", {
  changed <- pieces
  changed$claims$claims[5] <- 4
  toy_files <- as_files(changed)
  study_folder <- tempfile("small")
  found <- run_toy(toy_files, drug, "validate", study_folder, rules = rules)
  testthat::expect_equal(finding_of(found, "Smallest visible"), "stop")
  testthat::expect_error(run_toy(toy_files, drug, "full", study_folder, rules = rules,
                                 checked_first = FALSE), "Smallest visible")
})

testthat::test_that("hall of shame: a check that would stop the full step shows here", {
  changed <- pieces
  # Without any payment in 2017 the years don't line up.
  changed$payments <- changed$payments[format(changed$payments$payment_date, "%Y") !=
                                         "2017", ]
  found <- run_toy(as_files(changed), drug, "validate", rules = rules)
  testthat::expect_equal(finding_of(found, "Both sides"), "stop")
})

testthat::test_that("a check digit is told from a wrong one", {
  # 1234567893 is the example in the NPI standard.
  testthat::expect_equal(has_valid_check_digit(c("1234567893", "1234567890", "123", NA,
                                                 "3234567893")),
                         c(TRUE, FALSE, FALSE, FALSE, FALSE))
  testthat::expect_equal(has_valid_check_digit("x"), FALSE)
})

testthat::test_that("files without the extra columns are said to lack them", {
  toy_files <- as_files()
  # The same payments without company, record number and names.
  bare <- tempfile(fileext = ".duckdb")
  file.copy(toy_files$payments, bare)
  connection <- DBI::dbConnect(duckdb::duckdb(), bare)
  for (year in 2013:2024) for (column in c("Record_ID",
    "Applicable_Manufacturer_or_Applicable_GPO_Making_Payment_Name",
    if (year <= 2015) c("Physician_Last_Name",
      "Name_of_Associated_Covered_Device_or_Medical_Supply1") else
        "Covered_Recipient_Last_Name")) {
    DBI::dbExecute(connection, sprintf("ALTER TABLE op_%d DROP COLUMN \"%s\"", year,
                                       column))
  }
  DBI::dbDisconnect(connection, shutdown = TRUE)
  toy_files$payments <- bare
  found <- run_toy(toy_files, drug, "validate", rules = rules)
  testthat::expect_equal(sum(found$validity_checks$finding == "not in the files"), 5)
  testthat::expect_false("stop" %in% found$validity_checks$finding)
})

testthat::test_that("shares that would give a hidden count away are left out", {
  parts <- show_part(c(5, 50, 95, 0, 100), 100)
  testthat::expect_equal(parts$doctors, c("1 to 10", "50", "all but 1 to 10", "0", "100"))
  testthat::expect_equal(is.na(parts$share), c(TRUE, FALSE, TRUE, FALSE, FALSE))
})
