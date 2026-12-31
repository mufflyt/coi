#' Draw a drug's figures from its saved tables
#'
#' Draws up to four figures from the group totals that run_drug_study() saved: the
#' share of OBGYNs who visibly prescribe the drug by year around the payment, the
#' difference in each year with its joint band, every estimate side by side, and the
#' study flow. Nothing is estimated and no doctor's record is read. A figure whose
#' table is missing, or empty for this drug, is skipped with the reason.
#'
#' Needs the ggplot2 package, which the study itself doesn't.
#'
#' @param table_folder Character. The drug's table folder.
#' @param drug_name Character. The drug's name for titles and axes.
#' @param figure_folder Character or NULL. Where to save. NULL uses a folder called
#'   figures beside the tables.
#' @param which_figures Character. Any of "year_by_year", "yearly_difference",
#'   "every_estimate" and "study_flow".
#' @param show_titles Logical. FALSE leaves titles off, as a journal wants.
#' @param resolution_dpi Number. Resolution of the PNG files. PDFs are drawn too.
#' @param verbose Logical. TRUE logs the inputs, what was skipped and every path.
#'
#' @return Invisibly, a list with figures (named ggplots) and files (paths).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom ggplot2 aes coord_cartesian element_blank element_line element_text
#'   geom_hline geom_label geom_line geom_linerange geom_point geom_ribbon geom_vline
#'   ggplot ggsave labs scale_color_manual scale_x_continuous scale_y_continuous
#'   scale_y_discrete theme theme_minimal theme_void
#' @importFrom purrr compact imap
#' @importFrom readr read_csv
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. All four, with titles, for a first look.
#' draw_drug_figures(
#'   table_folder = "studies/gemtesa/tables",
#'   drug_name = "Gemtesa",
#'   figure_folder = NULL,
#'   which_figures = c("year_by_year", "yearly_difference", "every_estimate",
#'                     "study_flow"),
#'   show_titles = TRUE,
#'   resolution_dpi = 300,
#'   verbose = TRUE
#' )
#' #> [drug_study] Saved studies/gemtesa/figures/year_by_year.png
#'
#' # 2. One figure for a journal, without its title.
#' journal_figure <- draw_drug_figures(
#'   table_folder = "studies/gemtesa/tables",
#'   drug_name = "vibegron",
#'   figure_folder = "studies/gemtesa/journal",
#'   which_figures = "yearly_difference",
#'   show_titles = FALSE,
#'   resolution_dpi = 600,
#'   verbose = FALSE
#' )
#' basename(journal_figure$files)
#' #> [1] "yearly_difference.png" "yearly_difference.pdf"
#'
#' # 3. A figure changed by hand afterwards.
#' slides <- draw_drug_figures(
#'   table_folder = "studies/vesicare/tables",
#'   drug_name = "Vesicare",
#'   figure_folder = tempdir(),
#'   which_figures = c("year_by_year", "every_estimate"),
#'   show_titles = TRUE,
#'   resolution_dpi = 150,
#'   verbose = TRUE
#' )
#' slides$figures$year_by_year + ggplot2::labs(caption = "Draft")
#' }
draw_drug_figures <- function(table_folder, drug_name, figure_folder = NULL,
                              which_figures = c("year_by_year", "yearly_difference",
                                                "every_estimate", "study_flow"),
                              show_titles = TRUE, resolution_dpi = 300, verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(table_folder), dir.exists(table_folder),
                          msg = "No table folder there. Run the full step first")
  assertthat::assert_that(assertthat::is.string(drug_name), assertthat::is.flag(verbose),
                          assertthat::is.flag(show_titles),
                          assertthat::is.number(resolution_dpi), resolution_dpi > 0)
  known <- figure_plans()
  assertthat::assert_that(all(which_figures %in% names(known)),
    msg = paste("which_figures can be", paste(names(known), collapse = ", ")))
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("The figures need the ggplot2 package", call. = FALSE)
  }
  if (is.null(figure_folder)) figure_folder <- file.path(dirname(table_folder), "figures")
  log_step(verbose, "Figures for ", drug_name, " from ", table_folder)
  read_table <- \(table_name) {
    table_path <- file.path(table_folder, paste0(table_name, ".csv"))
    if (file.exists(table_path)) readr::read_csv(table_path, show_col_types = FALSE)
  }
  figures <- purrr::imap(known[which_figures], \(plan, figure_name) {
    figure <- plan$draw(read_table, drug_name)
    if (is.null(figure)) log_step(verbose, "Skipped ", figure_name, ": ", plan$needs)
    if (!is.null(figure) && !show_titles) figure <- figure +
      ggplot2::labs(title = NULL, subtitle = NULL)
    figure
  }) |> purrr::compact()
  files <- purrr::imap(figures, \(figure, figure_name) save_figure(
    figure, file.path(figure_folder, figure_name), known[[figure_name]]$size,
    resolution_dpi, verbose)) |> unlist(use.names = FALSE)
  invisible(list(figures = figures, files = files))
}

#' @noRd
figure_plans <- function() {
  list(
    year_by_year = list(draw = draw_year_by_year, size = c(7, 5),
      needs = "added_estimates.csv has no year before the payment to show"),
    yearly_difference = list(draw = draw_yearly_difference, size = c(7, 5),
      needs = "trend_removed.csv has no yearly differences for this drug"),
    every_estimate = list(draw = draw_every_estimate, size = c(7, 6),
      needs = "estimates.csv has no estimate for this drug"),
    study_flow = list(draw = draw_study_flow, size = c(6, 6),
      needs = "study_flow.csv wasn't found"))
}

#' @noRd
save_figure <- function(figure, file_stem, size, resolution_dpi, verbose) {
  dir.create(dirname(file_stem), recursive = TRUE, showWarnings = FALSE)
  files <- paste0(file_stem, c(".png", ".pdf"))
  for (path in files) {
    ggplot2::ggsave(path, figure, width = size[1], height = size[2],
                    dpi = resolution_dpi, bg = "white")
    log_step(verbose, "Saved ", normalizePath(path))
  }
  files
}

#' @noRd
study_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 13),
      plot.subtitle = ggplot2::element_text(color = "#595959"),
      plot.caption = ggplot2::element_text(color = "#595959", hjust = 0),
      plot.title.position = "plot", plot.caption.position = "plot",
      legend.position = "top", legend.justification = "left",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#e8e8e8", linewidth = 0.35))
}

#' @noRd
name_event_years <- function(event_years) {
  dplyr::case_when(event_years == 0 ~ "Payment\nyear",
    event_years == -1 ~ "1 year\nbefore", event_years == 1 ~ "1 year\nafter",
    event_years < 0 ~ paste0(abs(event_years), " years\nbefore"),
    .default = paste0(event_years, " years\nafter"))
}

# The share who visibly prescribe it. The year before the payment comes from the main
# analysis. Years whose shares are hidden are left out.
#' @importFrom dplyr bind_rows filter transmute
#' @noRd
draw_year_by_year <- function(read_table, drug_name) {
  added <- read_table("added_estimates")
  main <- read_table("estimates")
  if (is.null(added) || is.null(main)) return(NULL)
  around <- added[startsWith(added$question, "Figure 1"), ]
  shares <- dplyr::bind_rows(
    dplyr::transmute(around, event_year = as.numeric(.data$analysis),
                     paid = .data$paid_after, comparison = .data$comparison_after),
    data.frame(event_year = -1, paid = main$paid_before[1],
               comparison = main$comparison_before[1]))
  lines <- dplyr::bind_rows(
    data.frame(event_year = shares$event_year, share = shares$paid,
               group = "Newly paid"),
    data.frame(event_year = shares$event_year, share = shares$comparison,
               group = "Comparison")) |>
    dplyr::filter(!is.na(.data$share))
  if (nrow(lines) < 2) return(NULL)
  ggplot2::ggplot(lines, ggplot2::aes(.data$event_year, 100 * .data$share,
                                      color = .data$group)) +
    ggplot2::geom_vline(xintercept = -0.5, linetype = "22", color = "#a3a3a3") +
    ggplot2::geom_line(linewidth = 1.1) + ggplot2::geom_point(size = 3) +
    ggplot2::scale_color_manual(values = c("Newly paid" = "#257de0",
                                           "Comparison" = "#7d7d7d"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = sort(unique(lines$event_year)),
                                labels = name_event_years) +
    ggplot2::scale_y_continuous(labels = \(value) paste0(value, "%")) +
    ggplot2::coord_cartesian(ylim = c(0, max(100 * lines$share) * 1.08)) +
    ggplot2::labs(x = NULL, y = paste("OBGYNs with at least 11", drug_name, "claims"),
      title = paste0("Visible ", drug_name, " prescribing around a first payment"),
      subtitle = "Unadjusted. The dashed line marks the first payment",
      caption = "Medicare hides counts of 10 or fewer. Hidden is not the same as none.") +
    study_theme()
}

#' @noRd
draw_yearly_difference <- function(read_table, drug_name) {
  points <- read_table("trend_removed")
  if (is.null(points) || !"event_year" %in% names(points)) return(NULL)
  points <- points[points$version == points$version[1], ]
  ggplot2::ggplot(points, ggplot2::aes(.data$event_year, 100 * .data$difference)) +
    ggplot2::geom_hline(yintercept = 0, color = "#7d7d7d") +
    ggplot2::geom_vline(xintercept = -0.5, linetype = "22", color = "#a3a3a3") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = 100 * .data$joint_low,
                                      ymax = 100 * .data$joint_high),
                         fill = "#257de0", alpha = 0.12) +
    ggplot2::geom_linerange(ggplot2::aes(ymin = 100 * .data$low, ymax = 100 * .data$high),
                            color = "#257de0", linewidth = 0.8) +
    ggplot2::geom_point(size = 3, color = "#257de0") +
    ggplot2::scale_x_continuous(breaks = points$event_year, labels = name_event_years) +
    ggplot2::labs(x = NULL, y = "Difference in change, percentage points",
      title = paste0(drug_name, ": newly paid against comparison, year by year"),
      subtitle = "Adjusted, against the year before the payment",
      caption = "Lines: 95% interval for each year. Shade: one 95% band for all years.") +
    study_theme()
}

#' @importFrom dplyr filter mutate
#' @noRd
draw_every_estimate <- function(read_table, drug_name) {
  estimates <- read_table("estimates")
  if (is.null(estimates)) return(NULL)
  shown <- dplyr::filter(estimates, !is.na(.data$difference))
  if (nrow(shown) == 0) return(NULL)
  shown <- dplyr::mutate(shown, analysis = factor(.data$analysis, rev(.data$analysis)),
                         main = .data$analysis == "Main analysis")
  ggplot2::ggplot(shown, ggplot2::aes(100 * .data$difference, .data$analysis,
                                      color = .data$main)) +
    ggplot2::geom_vline(xintercept = 0, color = "#7d7d7d") +
    ggplot2::geom_linerange(ggplot2::aes(xmin = 100 * .data$low,
                                         xmax = 100 * .data$high), linewidth = 0.9) +
    ggplot2::geom_point(size = 3) +
    ggplot2::scale_color_manual(values = c("TRUE" = "#257de0", "FALSE" = "#595959"),
                                guide = "none") +
    ggplot2::labs(x = "Difference in change, percentage points (95% CI)", y = NULL,
      title = paste0(drug_name, ": every estimate"),
      subtitle = "The earlier trend is the change before any payment") +
    study_theme()
}

#' @noRd
draw_study_flow <- function(read_table, drug_name) {
  flow <- read_table("study_flow")
  if (is.null(flow)) return(NULL)
  steps <- nrow(flow)
  boxes <- data.frame(x = c(rep(0, steps - 1), 0), y = -seq_len(steps),
    label = paste0(vapply(flow$step, \(words) paste(strwrap(words, 54), collapse = "\n"),
                          character(1)), "\n", ifelse(
      grepl("^[0-9]+$", flow$doctors), paste0("n = ", format(
        suppressWarnings(as.numeric(flow$doctors)), big.mark = ",", trim = TRUE)),
      as.character(flow$doctors))))
  ggplot2::ggplot(boxes, ggplot2::aes(.data$x, .data$y, label = .data$label)) +
    ggplot2::geom_line(data = boxes[-steps, ], ggplot2::aes(group = 1),
                       color = "#7d7d7d") +
    ggplot2::geom_label(size = 3.2, lineheight = 1.05, fill = "white",
                        color = "#191919") +
    ggplot2::coord_cartesian(xlim = c(-1, 1), ylim = c(-steps - 0.5, -0.5)) +
    ggplot2::labs(title = paste0(drug_name, ": who was studied"), caption = paste(
      "The comparison doctors come from everyone not paid about the drug by the end of",
      "the year after,\nso a doctor paid later can be one for an earlier year.")) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13),
                   plot.caption = ggplot2::element_text(color = "#595959", hjust = 0))
}
