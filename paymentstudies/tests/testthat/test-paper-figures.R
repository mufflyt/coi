# The four figures of the paper, from the tables that come with the package.
new_folder <- \() tempfile("figures_")
quiet_run <- \(...) create_mirabegron_figures(..., resolution_dpi = 72, verbose = FALSE)

testthat::test_that("it works out of the box and writes a PDF and a PNG of each", {
  folder <- new_folder()
  made <- quiet_run(output_folder = folder)
  testthat::expect_equal(sort(basename(made$files$path)), sort(paste0(
    "figure_", rep(1:4, each = 2), c(".pdf", ".png"))))
  testthat::expect_true(all(file.size(made$files$path) > 1000))
  testthat::expect_named(made$figures, paste0("figure_", 1:4))
})

testthat::test_that("one figure can be drawn alone, and a wrong number stops it", {
  made <- quiet_run(output_folder = new_folder(), which_figures = 4)
  testthat::expect_named(made$figures, "figure_4")
  testthat::expect_error(quiet_run(output_folder = new_folder(), which_figures = 5),
                         "from 1 to 4")
})

testthat::test_that("a missing table or folder is named in the error", {
  testthat::expect_error(quiet_run(input_folder = tempfile("nowhere_"),
                                   output_folder = new_folder()), "study_flow.csv")
})

testthat::test_that("the console shows inputs, steps and paths, or nothing", {
  testthat::expect_message(create_mirabegron_figures(
    output_folder = new_folder(), which_figures = 1, resolution_dpi = 72), "Saved")
  testthat::expect_silent(quiet_run(output_folder = new_folder(), which_figures = 1))
})

testthat::test_that("another drug's name replaces mirabegron everywhere", {
  made <- quiet_run(output_folder = new_folder(), drug_name = "drug X")
  words_in <- \(thing) paste(unlist(purrr::map(
    thing$layers, \(layer) c(as.character(unlist(layer$data)),
                             as.character(unlist(layer$aes_params))))),
    collapse = " ")
  drawn <- paste(
    words_in(made$figures$figure_1$figure),
    unlist(purrr::map(made$figures$figure_2$parts, \(part) part$labels$title)),
    made$figures$figure_3$parts$shares$labels$title,
    words_in(made$figures$figure_3$parts$shares),
    made$figures$figure_3$parts$differences$labels$x,
    paste(made$figures$figure_4$words, collapse = " "), collapse = " ")
  testthat::expect_true(grepl("drug X", drawn))
  testthat::expect_false(grepl("mirabegron", drawn))
})

testthat::test_that("hall of shame: no table here can give away 10 or fewer doctors", {
  # The run's own files hold exact sizes that the paper rounds. They stay out.
  folder <- dirname(find_table("study_flow.csv"))
  every_name <- unlist(purrr::map(list.files(folder, "[.]csv$", full.names = TRUE), \(path) names(
    readr::read_csv(path, show_col_types = FALSE))))
  testthat::expect_false(any(grepl("npi|name", every_name, ignore.case = TRUE)))
  testthat::expect_named(readr::read_csv(find_table("payment_versions.csv"),
                                         show_col_types = FALSE),
                         c("version", "outcome", "chance_paid", "chance_unpaid"))
  testthat::expect_false(file.exists(file.path(folder, "payment_characteristics.csv")))
  types <- readr::read_csv(find_table("payment_types.csv"), show_col_types = FALSE)
  counts <- suppressWarnings(as.numeric(types$doctors))
  testthat::expect_true(all(counts > 10, na.rm = TRUE))
})
