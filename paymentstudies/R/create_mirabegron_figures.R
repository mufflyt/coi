#' Draw the four figures of the mirabegron paper
#'
#' Reads the group totals that the study saved and draws the paper's figures, each as a
#' PDF and a PNG. With no arguments it uses the paper's own tables, which come with the
#' package. It estimates nothing and holds no doctor's data.
#'
#' 1. How ob-gyns entered the study, with [create_flow_diagram()].
#' 2. Payments by type and year, with [create_payment_types_figure()].
#' 3. Prescribing in the years around the payment, with
#'    [create_prescribing_over_time()].
#' 4. Additional prescriptions for each paid ob-gyn, with
#'    [create_additional_prescriptions()].
#'
#' @param input_folder Character or NULL. Folder with study_flow.csv, payment_types.csv,
#'   payments_by_year.csv, yearly_shares.csv, yearly_differences.csv, hidden_counts.csv
#'   and payment_versions.csv. NULL uses the paper's tables. Only the tables of the
#'   figures asked for are needed.
#' @param output_folder Character. Folder for the files. It is made if it isn't there.
#' @param which_figures Whole numbers from 1 to 4. The figures to draw.
#' @param drug_name Character. The drug, as printed.
#' @param resolution_dpi Number. Resolution of the PNG files.
#' @param verbose Logical. TRUE prints inputs, each step and the file paths.
#'
#' @return Invisibly, a list with `figures` (what each figure's own function returns,
#'   named figure_1 to figure_4) and `files` (a tibble with `figure` and `path`).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom purrr imap list_rbind map walk
#' @importFrom readr read_csv
#' @importFrom stats setNames
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' # 1. All four figures at print size, from the paper's tables.
#' paper <- create_mirabegron_figures(
#'   input_folder   = NULL,
#'   output_folder  = "figures",
#'   which_figures  = 1:4,
#'   drug_name      = "mirabegron",
#'   resolution_dpi = 600,
#'   verbose        = TRUE
#' )
#' # [figures] Input: the paper's own tables
#' # [figures] Drawing figure(s) 1, 2, 3, 4 for mirabegron
#' # [figures] Found 7 table(s): study_flow.csv, payment_types.csv, ...
#' # [figure 1] Input: 6 steps, 1,128 newly paid and 3,490 comparison
#' # ...
#' # [figures] Done: 8 files in figures
#' paper$files
#' # A tibble: 8 x 2
#' #   figure   path
#' # 1 figure_1 figures/figure_1.pdf
#' # 2 figure_1 figures/figure_1.png
#' # ...
#'
#' # 2. Only Figure 4, small and silent, for a slide.
#' slide <- create_mirabegron_figures(
#'   input_folder   = NULL,
#'   output_folder  = file.path(tempdir(), "slide"),
#'   which_figures  = 4,
#'   drug_name      = "mirabegron",
#'   resolution_dpi = 150,
#'   verbose        = FALSE
#' )
#' basename(slide$files$path)
#' # "figure_4.pdf" "figure_4.png"
#'
#' # 3. Your own folder of tables, for another drug.
#' my_tables <- file.path(tempdir(), "my_tables")
#' dir.create(my_tables)
#' file.copy(system.file("extdata", c("hidden_counts.csv",
#'                                    "payment_versions.csv"),
#'                       package = "paymentstudies"), my_tables)
#' other_drug <- create_mirabegron_figures(
#'   input_folder   = my_tables,
#'   output_folder  = file.path(tempdir(), "drug_x"),
#'   which_figures  = 4,
#'   drug_name      = "drug X",
#'   resolution_dpi = 300,
#'   verbose        = TRUE
#' )
#' # [figures] Drawing figure(s) 4 for drug X
#' # [figure 4] Year before: Less than 1 more. Year after: About 3 to 4 more
create_mirabegron_figures <- function(input_folder = NULL, output_folder = "figures",
                                      which_figures = 1:4, drug_name = "mirabegron",
                                      resolution_dpi = 600, verbose = TRUE) {
  assertthat::assert_that(is.null(input_folder) || assertthat::is.string(input_folder),
                          msg = "input_folder must be one path, or NULL.")
  assertthat::assert_that(assertthat::is.string(output_folder),
                          assertthat::is.string(drug_name),
                          assertthat::is.number(resolution_dpi), resolution_dpi > 0,
                          assertthat::is.flag(verbose))
  assertthat::assert_that(is.numeric(which_figures), length(which_figures) > 0,
                          all(which_figures %in% 1:4),
                          msg = "which_figures must be whole numbers from 1 to 4.")
  tell_all <- \(...) if (verbose) message("[figures] ", ...)
  chosen <- sort(unique(which_figures))
  tell_all("Input: ", if (is.null(input_folder)) "the paper's own tables" else input_folder)
  tell_all("Drawing figure(s) ", paste(chosen, collapse = ", "), " for ", drug_name)
  table_names <- unlist(tables_of_figures()[chosen])
  purrr::walk(table_names, \(table_name) find_table(table_name, input_folder))
  tell_all("Found ", length(table_names), " table(s): ", paste(table_names, collapse = ", "))
  figure_names <- paste0("figure_", chosen)
  figures <- purrr::map(chosen, \(number) draw_paper_figure(
    number, \(table_name) read_paper_table(table_name, input_folder),
    file.path(output_folder, paste0("figure_", number)), drug_name, resolution_dpi,
    verbose)) |>
    stats::setNames(figure_names)
  files <- purrr::imap(figures, \(made, figure_name) tibble::tibble(
    figure = figure_name, path = made$files)) |>
    purrr::list_rbind()
  tell_all("Done: ", nrow(files), " files in ", output_folder)
  invisible(list(figures = figures, files = files))
}

#' @noRd
tables_of_figures <- function() {
  list("study_flow.csv", c("payment_types.csv", "payments_by_year.csv"),
       c("yearly_shares.csv", "yearly_differences.csv"),
       c("hidden_counts.csv", "payment_versions.csv"))
}

#' @noRd
draw_paper_figure <- function(number, read_table, file_stem, drug_name, resolution_dpi,
                              verbose) {
  switch(
    number,
    create_flow_diagram(
      read_table("study_flow.csv"), file_stem = file_stem, drug_name = drug_name,
      resolution_dpi = resolution_dpi, verbose = verbose),
    create_payment_types_figure(
      read_table("payment_types.csv"), read_table("payments_by_year.csv"),
      file_stem = file_stem, drug_name = drug_name, resolution_dpi = resolution_dpi,
      verbose = verbose),
    create_prescribing_over_time(
      read_table("yearly_shares.csv"), read_table("yearly_differences.csv"),
      file_stem = file_stem, drug_name = drug_name, resolution_dpi = resolution_dpi,
      verbose = verbose),
    create_additional_prescriptions(
      read_table("hidden_counts.csv"), read_table("payment_versions.csv"),
      file_stem = file_stem, drug_name = drug_name, resolution_dpi = resolution_dpi,
      verbose = verbose))
}
