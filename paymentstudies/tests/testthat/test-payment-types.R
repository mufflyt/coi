# Invented payments. No real number is in this file.
invented_types <- tibble::tribble(
  ~payment_year, ~payment_type,        ~doctors, ~payments,   ~dollars,
  2013, "food and beverage",           "300",    "900",       15300,
  2013, "education",                   "40",     "50",        600,
  2015, "food and beverage",           "200",    "700",       12600,
  2015, "travel and lodging",          "15",     "20",        9000,
  2015, "all other types",             "1 to 10", "not shown", NA,
  2016, "consulting fee",              "12",     "12",        24000,
  2016, "all other types",             "14",     "16",        500)
type_stem <- \() file.path(tempfile("types_"), "payment_types")

testthat::test_that("bars add up to the table, and both files are written", {
  made <- create_payment_types_figure(invented_types, payments_by_year = NULL, file_stem = type_stem(),
                                      resolution_dpi = 72, verbose = FALSE)
  testthat::expect_true(all(file.exists(made$files)))
  testthat::expect_equal(sum(made$bars$payments), 1698)
  testthat::expect_equal(sum(made$bars$dollars), 62000)
  testthat::expect_equal(levels(made$bars$payment_type)[1], "Food and beverage")
})

testthat::test_that("small types are added up, and years with no payment are kept", {
  made <- create_payment_types_figure(invented_types, payments_by_year = NULL, file_stem = type_stem(), most_types = 1,
                                      resolution_dpi = 72, verbose = FALSE)
  testthat::expect_equal(levels(made$bars$payment_type),
                         c("Food and beverage", "All other types"))
  testthat::expect_equal(levels(made$parts$payments$data$payment_year),
                         c("2013*", "2014", "2015\u2020", "2016"))
})

testthat::test_that("hall of shame: a hidden count is never drawn as a number", {
  testthat::expect_message(
    made <- create_payment_types_figure(invented_types, payments_by_year = NULL, file_stem = type_stem(),
                                        resolution_dpi = 72), "Left out 1 hidden")
  testthat::expect_false(anyNA(made$bars$dollars))
  testthat::expect_equal(nrow(dplyr::filter(
    made$bars, payment_year == 2015, payment_type == "All other types")), 0)
})

testthat::test_that("hall of shame: bad tables stop with a plain message", {
  testthat::expect_error(create_payment_types_figure(
    as.list(invented_types), file_stem = type_stem()), "data frame")
  testthat::expect_error(create_payment_types_figure(
    dplyr::select(invented_types, -dollars), file_stem = type_stem()), "dollars")
  testthat::expect_error(create_payment_types_figure(
    dplyr::bind_rows(invented_types, invented_types[1, ]), file_stem = type_stem()), "once")
  testthat::expect_error(create_payment_types_figure(
    invented_types, payments_by_year = NULL, file_stem = type_stem(), most_types = 9), "1 to 5")
  testthat::expect_error(create_payment_types_figure(
    invented_types[5, ], file_stem = type_stem()), "numbers")
})

# Invented too. 2016 has no food and beverage payment, so it has no row.
invented_years <- tibble::tribble(
  ~payment_year, ~doctors, ~first_payments, ~later_payments, ~payment_lower,
  ~payment_median, ~payment_upper, ~per_doctor_lower, ~per_doctor_median, ~per_doctor_upper,
  2013, 300, 300, 600, 11.2, 13.4, 16.4, 1, 2, 4,
  2015, 200, 60, 640, 12.1, 14.6, 18.2, 1, 3, 5)

testthat::test_that("the rows under panel A are medians with the middle half, not averages", {
  made <- create_payment_types_figure(invented_types, invented_years, type_stem(),
                                      resolution_dpi = 72, verbose = FALSE)
  detail <- made$detail
  cell <- \(row_name, year) detail$words[startsWith(as.character(detail$row_name), row_name) &
                                            detail$payment_year == year]
  testthat::expect_equal(cell("Ob-gyns paid", 2013), "300")
  testthat::expect_equal(cell("Payments per ob-gyn", 2013), "2\n(1\u20134)")
  testthat::expect_equal(cell("Size of a payment", 2015), "$15\n($12\u201318)")
  testthat::expect_equal(cell("Ob-gyns paid", 2014), "")
  testthat::expect_equal(cell("Ob-gyns paid", 2016), "")
  # Hall of shame: Tyler, December 29, 2026, "medians and interquartile ranges instead of means".
  testthat::expect_false(any(grepl("verage|mean", levels(detail$row_name))))
})

testthat::test_that("first and later payments add up to the bar, or the figure stops", {
  made <- create_payment_types_figure(invented_types, invented_years, type_stem(),
                                      resolution_dpi = 72, verbose = FALSE)
  testthat::expect_equal(sum(made$halves$payments), sum(made$bars$payments))
  testthat::expect_equal(made$halves$payments[made$halves$payment_year == 2015][1:2],
                         c(60, 640))
  wrong <- dplyr::mutate(invented_years, later_payments = later_payments + 1)
  testthat::expect_error(create_payment_types_figure(
    invented_types, wrong, type_stem(), verbose = FALSE), "add up")
  testthat::expect_error(create_payment_types_figure(
    invented_types, invented_years[, -2], type_stem(), verbose = FALSE), "doctors")
})

testthat::test_that("the total stands on each bar, and dollars carry a dollar sign", {
  made <- create_payment_types_figure(invented_types, payments_by_year = NULL, file_stem = type_stem(),
                                      resolution_dpi = 72, verbose = FALSE)
  testthat::expect_equal(made$totals$payments[made$totals$payment_year == 2013], 950)
  dollar_axis <- ggplot2::ggplot_build(made$parts$dollars)$layout$panel_params[[1]]$y
  shown <- stats::na.omit(dollar_axis$get_labels())
  testthat::expect_true(length(shown) > 1 && all(startsWith(shown, "$")))
})

testthat::test_that("a table without doctors still draws, without the rows", {
  made <- create_payment_types_figure(dplyr::select(invented_types, -doctors),
                                      file_stem = type_stem(), resolution_dpi = 72, verbose = FALSE)
  testthat::expect_null(made$detail)
  testthat::expect_true(all(file.exists(made$files)))
})

testthat::test_that("hall of shame: Open Payments' long name for speaking is shortened", {
  long_name <- "Compensation for services other than consulting, including serving as faculty"
  testthat::expect_equal(shorten_payment_type(c(long_name, "education")),
                         c("speaking and similar services", "education"))
})
