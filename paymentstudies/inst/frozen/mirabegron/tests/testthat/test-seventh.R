# Addendum 7, description only, on invented doctors. Written before the functions.
settings <- utils::modifyList(study_settings(), list(bootstrap_samples = 8))
districts <- tibble::tibble(state = c("CO", "TX", "FL"),
                            district = c("District VIII", "District XI", "District XII"))

seventh_records <- function(n_doctors = 1500, random_seed = 5) {
  records <- simulate_study_records(n_doctors, random_seed = random_seed)
  npis <- records$doctor_traits$npi
  state_of <- stats::setNames(sample(c("CO", "TX", "FL"), n_doctors, TRUE, c(.5, .3, .2)),
                              npis)
  records$doctor_years$state <- unname(state_of[records$doctor_years$npi])
  records$doctor_traits$gender[seq(1, n_doctors, 7)] <- "Unknown"
  records$payment_months <- dplyr::bind_rows(records$payment_months, tibble::tibble(
    npi = npis[seq(1, n_doctors, 3)], payment_month = as.Date("2014-03-01"),
    n_payments = 1, n_myrbetriq = 0, n_vesicare = 0, n_other = 1))
  records
}

testthat::test_that("each doctor gets a district from the first state on file", {
  records <- seventh_records(300)
  moved <- records$doctor_traits$npi[1]
  records$doctor_years$state[records$doctor_years$npi == moved &
                               records$doctor_years$service_year > 2013] <- "TX"
  records$doctor_years$state[records$doctor_years$npi == moved &
                               records$doctor_years$service_year == 2013] <- "FL"
  unlisted <- records$doctor_traits$npi[2]
  records$doctor_years$state[records$doctor_years$npi == unlisted] <- "ZZ"
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  described <- describe_characteristics(records, main_stack, districts, settings)
  testthat::expect_equal(nrow(described), nrow(main_stack))
  testthat::expect_equal(described$paid, main_stack$paid)
  testthat::expect_true(all(described$district[described$npi == moved] == "District XII"))
  testthat::expect_true(all(is.na(described$district[described$npi == unlisted])))
  # Hall of shame: gender not listed is missing, never a group of its own.
  testthat::expect_setequal(stats::na.omit(unique(described$gender)), c("Female", "Male"))
  testthat::expect_true(anyNA(described$gender))
})

testthat::test_that("the odds ratios match glm and recover a built-in one", {
  records <- seventh_records(2500)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  described <- describe_characteristics(records, main_stack, districts, settings)
  odds <- estimate_characteristics(described, settings)
  listed <- stats::na.omit(described)
  by_glm <- stats::glm(paid ~ comparison_id + subspecialty + gender + district +
                         early_myrbetriq + early_other + bladder_doublings +
                         total_doublings, data = listed, family = stats::binomial())
  gender <- odds[odds$characteristic == "Gender" & !odds$is_reference, ]
  by_hand <- exp(unname(stats::coef(by_glm)["genderMale"]))
  testthat::expect_equal(gender$odds_ratio,
                         if (gender$level == "Male") by_hand else 1 / by_hand,
                         tolerance = 1e-6)
  volume <- odds[odds$characteristic == "Bladder drug claims, for each doubling", ]
  testthat::expect_gt(volume$low, 1)
  testthat::expect_true(all(odds$low <= odds$odds_ratio & odds$odds_ratio <= odds$high,
                            na.rm = TRUE))
  # The commonest level is the comparison level and has no interval.
  reference <- odds[odds$is_reference, ]
  testthat::expect_true(all(reference$odds_ratio == 1) && all(is.na(reference$low)))
  testthat::expect_true("District VIII" %in% reference$level)
  testthat::expect_true("Male" %in% reference$level || "Female" %in% reference$level)
})

testthat::test_that("shares leave missing out, and missing counts are reported", {
  records <- seventh_records(1500)
  main_stack <- stack_comparisons(records, yearly_comparisons(2015:2021), settings)
  described <- describe_characteristics(records, main_stack, districts, settings)
  odds <- estimate_characteristics(described, settings)
  paid <- described[described$paid, ]
  women <- odds[odds$level %in% "Female", ]
  testthat::expect_equal(women$paid_count, sum(paid$gender == "Female", na.rm = TRUE))
  testthat::expect_equal(women$paid_share, mean(paid$gender == "Female", na.rm = TRUE))
  missing <- count_missing_traits(described)
  testthat::expect_equal(missing$paid[missing$trait == "gender"], sum(is.na(paid$gender)))
  sides <- odds$paid_share[odds$characteristic == "Gender"]
  testthat::expect_equal(sum(sides), 1)
})

testthat::test_that("hall of shame: small groups are hidden with a second one", {
  shown <- hide_characteristics(tibble::tribble(
    ~characteristic, ~level, ~is_reference, ~paid_count, ~paid_share, ~comparison_count,
    ~comparison_share, ~odds_ratio, ~low, ~high, ~odds_ratio_alone, ~low_alone, ~high_alone,
    "ACOG district", "A", TRUE, 500, .5, 1000, .5, 1, NA, NA, 1, NA, NA,
    "ACOG district", "B", FALSE, 460, .46, 960, .48, 1, .8, 1.2, 1, .8, 1.2,
    "ACOG district", "C", FALSE, 35, .035, 30, .015, 2, 1, 3, 2, 1, 3,
    "ACOG district", "D", FALSE, 5, .005, 10, .005, .5, .1, 2, .5, .1, 2),
    tibble::tibble(trait = "district", paid = 0, comparison = 0))
  testthat::expect_equal(shown$paid_count, c("500", "460", "hidden", "hidden"))
  testthat::expect_true(all(is.na(shown$paid_share[3:4])))
  testthat::expect_true(all(is.na(shown$comparison_share[3:4])))
  testthat::expect_false(is.na(shown$odds_ratio[3]))
  testthat::expect_true(is.na(shown$odds_ratio[4]))
})

testthat::test_that("payments are counted once, by type and year, with small ones pooled", {
  skip_without_duckdb()
  payment <- \(id, npi, year, nature, drugs = "Myrbetriq", dollars = 20) tibble::tibble(
    payment_id = id, NPI = npi, payment_date = sprintf("%d-05-01", year), nature = nature,
    Drug = "myrbetriq", TotalPay = dollars)
  many <- sprintf("1%09d", 1:30)
  rows <- dplyr::bind_rows(
    payment(1:30, many, 2015, "food and beverage"),
    # The same payment naming the drug in two product fields: one payment, both shares.
    payment(1, many[1], 2015, "food and beverage", dollars = 5),
    payment(31:33, many[1:3], 2015, "consulting fee", dollars = 500),
    payment(34:46, many[1:13], 2015, "education"),
    payment(47:50, many[4:7], 2015, "gift"),
    payment(51:60, many[8:17], 2015, "travel and lodging", dollars = 100),
    payment(61:80, many[1:20], 2016, "food and beverage"),
    payment(81:82, many[1:2], 2016, "honoraria"),
    payment(83, "1999999999", 2016, "food and beverage"))
  database_file <- write_toy_database(list(all_rows = rows,
                                           group_rows = tibble::tibble(NPI = many)))
  connection <- connect_for_tests(c(toy = database_file))
  DBI::dbExecute(connection, paste("CREATE TABLE PaySum_combined AS SELECT payment_id,",
    "NPI, CAST(payment_date AS DATE) AS payment_date, Drug,",
    "CAST(TotalPay AS DOUBLE) AS TotalPay FROM toy.all_rows"))
  DBI::dbExecute(connection, paste("CREATE TABLE OP AS SELECT DISTINCT payment_id, nature",
                                   "FROM toy.all_rows"))
  DBI::dbExecute(connection, "CREATE TABLE StudyGroup AS SELECT NPI FROM toy.group_rows")
  doctor_types <- load_payment_types(connection)
  types <- count_payment_types(doctor_types)
  DBI::dbDisconnect(connection, shutdown = TRUE)
  row <- \(year, type) types[types$payment_year == year & types$payment_type == type, ]
  testthat::expect_equal(row(2015, "food and beverage")$payments, 30)
  testthat::expect_equal(row(2015, "food and beverage")$dollars, 605)
  # A doctor outside the study is not counted.
  testthat::expect_equal(row(2016, "food and beverage")$payments, 20)
  shown <- hide_payment_types(doctor_types)
  in_2015 <- shown[shown$payment_year == 2015, ]
  testthat::expect_setequal(in_2015$payment_type,
                            c("food and beverage", "education", "all other types"))
  # 3 consulting, 4 gifts and 10 trips, from 17 different doctors.
  testthat::expect_equal(in_2015$payments[in_2015$payment_type == "all other types"], "17")
  testthat::expect_equal(shown$payments[shown$payment_year == 2016 &
                                          shown$payment_type == "all other types"],
                         "not shown")
  testthat::expect_true(is.na(shown$dollars[shown$payments == "not shown"]))
})
