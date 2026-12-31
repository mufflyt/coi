#' Draw the three figures of the Imvexxy study
#'
#' Reads three tables of group totals and draws one figure for each message: the main
#' answer, the years around the payment, and the checks. The type is large and the
#' numbers are written on the chart.
#'
#' @param input_folder Character or NULL. The folder with estimates.csv,
#'   added_estimates.csv and relative_size.csv. NULL uses the study's own tables, which
#'   come with the package. A rerun puts them in its folder tables/tables.
#' @param output_folder Character. Where the PNG and PDF files go.
#' @param resolution_dpi Number. Dots per inch of the PNG files.
#' @param verbose Logical. TRUE logs the tables read, the main answer and every file.
#'
#' @return Invisibly, a list: figures (the three ggplot figures, main_answer,
#'   years_around and checks) and files (one row for each file, with its path).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom dplyr bind_rows filter mutate transmute
#' @importFrom ggplot2 aes ggplot ggsave labs
#' @importFrom purrr imap list_rbind walk
#' @importFrom readr read_csv
#' @importFrom rlang .data
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' # 1. The study's own figures, from the tables in the package.
#' drawn <- create_imvexxy_figures(
#'   input_folder = NULL, output_folder = tempfile("figures"),
#'   resolution_dpi = 72, verbose = TRUE
#' )
#' #> [paymentstudies] Imvexxy: 4.4 against 1.4 in every 100
#' basename(drawn$files$path)[1:2]
#' #> [1] "1_main_answer.png" "1_main_answer.pdf"
#'
#' # 2. From a folder of your own, without console lines.
#' my_tables <- tempfile("tables")
#' dir.create(my_tables)
#' file.copy(list.files(system.file("extdata", "imvexxy",
#'   package = "paymentstudies"), full.names = TRUE), my_tables)
#' drawn <- create_imvexxy_figures(
#'   input_folder = my_tables, output_folder = tempfile("figures"),
#'   resolution_dpi = 72, verbose = FALSE
#' )
#' names(drawn$figures)
#' #> [1] "main_answer"  "years_around" "checks"
#'
#' # 3. Change one figure by hand afterwards.
#' drawn <- create_imvexxy_figures(
#'   input_folder = NULL, output_folder = tempfile("figures"),
#'   resolution_dpi = 72, verbose = FALSE
#' )
#' drawn$figures$main_answer + ggplot2::labs(caption = "Draft")
#' #> The first figure with another line under it.
create_imvexxy_figures <- function(input_folder = NULL, output_folder = "figures",
                                   resolution_dpi = 600, verbose = TRUE) {
  assertthat::assert_that(
    is.null(input_folder) ||
      (assertthat::is.string(input_folder) && dir.exists(input_folder)),
    msg = "input_folder must be a folder that exists, or NULL.")
  assertthat::assert_that(assertthat::is.string(output_folder),
                          assertthat::is.number(resolution_dpi), resolution_dpi > 0,
                          assertthat::is.flag(verbose))
  tell_step(verbose, "Imvexxy tables: ",
            if (is.null(input_folder)) "the study's own" else input_folder)
  if (is.null(input_folder)) input_folder <- package_path("extdata", "imvexxy")
  estimates <- read_totals(input_folder, "estimates")
  added <- read_totals(input_folder, "added_estimates")
  sizes <- read_totals(input_folder, "relative_size")
  tell_step(verbose, "Imvexxy: ", one_place(sizes$paid_after), " against ",
            one_place(sizes$expected_after), " in every 100")
  figures <- list(main_answer = draw_main_answer(sizes),
                  years_around = draw_years_around(added, estimates),
                  checks = draw_checks(added, estimates))
  dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
  files <- purrr::imap(figures, \(figure, figure_name) {
    file_stem <- file.path(output_folder, paste0(match(figure_name, names(figures)), "_",
                                                 figure_name))
    paths <- paste0(file_stem, c(".png", ".pdf"))
    purrr::walk(paths, \(path) ggplot2::ggsave(path, figure, width = 8, height = 5,
                                               dpi = resolution_dpi, bg = "white"))
    tell_step(verbose, "Wrote ", paste(paths, collapse = " and "))
    tibble::tibble(figure = figure_name, path = paths)
  }) |>
    purrr::list_rbind()
  invisible(list(figures = figures, files = files))
}

#' @noRd
one_place <- function(share) sprintf("%.1f", 100 * share)

#' @importFrom assertthat assert_that
#' @importFrom readr read_csv
#' @noRd
read_totals <- function(table_folder, table_name) {
  table_path <- file.path(table_folder, paste0(table_name, ".csv"))
  assertthat::assert_that(file.exists(table_path), msg = paste("No", table_path))
  totals <- readr::read_csv(table_path, show_col_types = FALSE)
  assertthat::assert_that(is.data.frame(totals), nrow(totals) > 0)
  totals
}

#' @importFrom ggplot2 element_blank element_text margin theme theme_minimal
#' @noRd
plain_theme <- function() {
  ggplot2::theme_minimal(base_size = 16) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 19, lineheight = 1.05,
                                         margin = ggplot2::margin(b = 14)),
      plot.caption = ggplot2::element_text(size = 12, color = "#595959", hjust = 0,
                                           lineheight = 1.1,
                                           margin = ggplot2::margin(t = 14)),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.margin = ggplot2::margin(14, 18, 12, 14), panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 14, color = "#191919"),
      axis.title = ggplot2::element_text(size = 14), legend.position = "none")
}

#' @importFrom ggplot2 coord_cartesian geom_col geom_text scale_fill_manual
#' @importFrom ggplot2 scale_y_discrete
#' @noRd
draw_main_answer <- function(sizes) {
  bars <- data.frame(
    group = c("After a first\npayment", "Expected without\na payment"),
    share = 100 * c(sizes$paid_after[1], sizes$expected_after[1]))
  ggplot2::ggplot(bars, ggplot2::aes(.data$share, .data$group, fill = .data$group)) +
    ggplot2::geom_col(width = 0.55) +
    ggplot2::geom_text(ggplot2::aes(label = paste(sprintf("%.1f", .data$share),
                                                  "in every 100 OBGYNs")),
                       hjust = 0, nudge_x = 0.08, size = 5.6, color = "#191919") +
    ggplot2::scale_fill_manual(values = c("#257de0", "#a3a3a3")) +
    ggplot2::scale_y_discrete(limits = rev(bars$group)) +
    ggplot2::coord_cartesian(xlim = c(0, 8.2)) +
    ggplot2::labs(x = NULL, y = NULL,
      title = "OBGYNs were three times as likely to prescribe Imvexxy\nin the year after a first payment about it",
      caption = "Prescribed: 11 or more Medicare claims in the year. Medicare hides smaller numbers.") +
    plain_theme() + ggplot2::theme(axis.text.x = ggplot2::element_blank())
}

# The year before the payment comes from the main analysis.
#' @importFrom ggplot2 element_line geom_line geom_point scale_color_manual
#' @importFrom ggplot2 scale_x_continuous scale_y_continuous
#' @noRd
draw_years_around <- function(added, estimates) {
  around <- dplyr::filter(added, startsWith(.data$question, "Figure 1")) |>
    dplyr::filter(as.numeric(.data$analysis) >= 0)
  shares <- dplyr::bind_rows(
    data.frame(event_year = -1, share = c(estimates$paid_before[1],
      estimates$comparison_before[1]), group = c("Paid", "Not paid")),
    dplyr::transmute(around, event_year = as.numeric(.data$analysis),
                     share = .data$paid_after, group = "Paid"),
    dplyr::transmute(around, event_year = as.numeric(.data$analysis),
                     share = .data$comparison_after, group = "Not paid"))
  ends <- dplyr::filter(shares, .data$event_year == max(.data$event_year)) |>
    dplyr::mutate(words = paste0(.data$group, ": ", one_place(.data$share), "\nin 100"))
  ggplot2::ggplot(shares, ggplot2::aes(.data$event_year, 100 * .data$share,
                                       color = .data$group)) +
    ggplot2::geom_line(linewidth = 1.6) + ggplot2::geom_point(size = 4) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = .data$words), hjust = 0,
                       nudge_x = 0.12, size = 5.6, lineheight = 0.95) +
    ggplot2::scale_color_manual(values = c("Paid" = "#1f6fcb", "Not paid" = "#6b6b6b")) +
    ggplot2::scale_x_continuous(breaks = -1:3, labels = c("Year\nbefore",
      "Year of first\npayment", "1 year\nafter", "2 years\nafter", "3 years\nafter")) +
    ggplot2::scale_y_continuous(breaks = c(0, 2, 4, 6, 8)) +
    ggplot2::coord_cartesian(xlim = c(-1.1, 4), ylim = c(0, 8.4)) +
    ggplot2::labs(x = NULL, y = "Prescribers of Imvexxy\nin every 100 OBGYNs",
      title = "Paid OBGYNs kept pulling ahead for three years",
      caption = "Prescribed: 11 or more Medicare claims in the year. Medicare hides smaller numbers.") +
    plain_theme() + ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(color = "#e8e8e8", linewidth = 0.4))
}

#' @importFrom ggplot2 geom_linerange geom_vline
#' @noRd
draw_checks <- function(added, estimates) {
  pick <- \(totals, wanted) totals[match(wanted, totals$analysis),
                                   c("difference", "low", "high")]
  rows <- dplyr::bind_rows(pick(estimates, "Main analysis"),
    pick(estimates, "3 All active OBGYNs"), pick(estimates, "Earlier trend"),
    pick(added, "2022"), pick(added, "Nitrofurantoin")) |>
    dplyr::mutate(check = factor(5:1, labels = rev(c("Imvexxy, main answer",
      "Imvexxy, all active OBGYNs", "Imvexxy, before any payment",
      "Imvexxy, first paid in 2022", "Unrelated antibiotic"))),
      kind = c("main", "other", "other", "other", "warn"))
  ggplot2::ggplot(rows, ggplot2::aes(100 * .data$difference, .data$check,
                                     color = .data$kind)) +
    ggplot2::geom_vline(xintercept = 0, color = "#7d7d7d") +
    ggplot2::geom_linerange(ggplot2::aes(xmin = 100 * .data$low, xmax = 100 * .data$high),
                            linewidth = 1.6) +
    ggplot2::geom_point(size = 4.5) +
    ggplot2::geom_text(ggplot2::aes(x = 4.2, label = paste(one_place(.data$difference),
                                                           "more")),
                       hjust = 0, size = 5.6) +
    ggplot2::scale_color_manual(values = c(main = "#1f6fcb", other = "#6b6b6b",
                                           warn = "#b8500b")) +
    ggplot2::scale_x_continuous(breaks = c(-2, 0, 2, 4),
                                labels = c("2 fewer", "No change", "2 more", "4 more")) +
    ggplot2::coord_cartesian(xlim = c(-2.2, 5.6)) +
    ggplot2::labs(x = "Extra prescribers in every 100 paid OBGYNs", y = NULL,
      title = "The rise mostly holds up, but prescribing of an unrelated\ndrug rose too, so this is a link and not proof",
      caption = "Dot: best estimate. Line: the range that fits the data (95% interval). Antibiotic: nitrofurantoin.") +
    plain_theme()
}
