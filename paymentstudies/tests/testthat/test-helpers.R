# Hall of shame: a Mac without XQuartz has no cairo, and the PDF must still be written.
testthat::test_that("the PDF is written when the first device fails", {
  pdf_path <- tempfile(fileext = ".pdf")
  told <- character()
  save_pdf(ggplot2::ggplot(), pdf_path, 3, 3, \(...) told <<- c(told, paste0(...)),
           pdf_device = \(...) stop("no cairo here"))
  testthat::expect_gt(file.size(pdf_path), 0)
  testthat::expect_match(told, "another one")
})

testthat::test_that("numbers are shown with a real minus sign and no minus zero", {
  testthat::expect_equal(show_number(c(-2.14, 0.04, -0.04)), c("\u22122.1", "0.0", "0.0"))
})

testthat::test_that("a missing column or value is named", {
  testthat::expect_error(check_columns(tibble::tibble(a = 1), "my_table", c("a", "b")),
                         "my_table lacks these columns: b")
  testthat::expect_error(check_columns(tibble::tibble(a = NA), "my_table", "a"), "missing")
})
