#' Draw prescribing in the years around the first payment
#'
#' Panel A shows the share of paid and unpaid ob-gyns who prescribed the drug in each
#' year around the first payment. Panel B shows how many more paid than unpaid ob-gyns
#' per 100 took it up since the year before the payment, and panel C the same with the
#' growth that was already under way taken out. Thick lines are 95% confidence intervals
#' for one year, and thin lines with caps are one joint 95% band for all years. The group
#' sizes stand once, under B and C, after a check that both tables agree.
#'
#' @param yearly_shares Data frame with one row per year: `event_year` (0 is the payment
#'   year), `paid_physicians`, `comparison_physicians`, and the proportions `paid_share`
#'   and `comparison_share`.
#' @param yearly_differences Data frame with one row per year: `event_year`,
#'   `paid_doctors`, `comparison_doctors`, `difference`, `low`, `high`, `joint_low`,
#'   `joint_high`, the same five ending in `_removed` for panel C, and `yearly_drift`.
#'   All are proportions. The year before the payment (-1) is zero by definition.
#' @param file_stem Character. Path and name for the files, without extension.
#' @param drug_name Character. The drug, as printed.
#' @param width_inches Number. Width of the figure.
#' @param height_inches Number. Height of the figure.
#' @param resolution_dpi Number. Resolution of the PNG.
#' @param verbose Logical. TRUE prints inputs, steps and file paths.
#'
#' @return Invisibly, a list with `figure`, `parts` (the two ggplots, `shares` and
#'   `differences`) and `files` (the paths of the PDF and the PNG).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom dplyr across all_of bind_rows filter inner_join mutate select transmute
#' @importFrom ggplot2 aes annotate coord_cartesian element_blank element_line
#'   element_text facet_wrap geom_errorbar geom_hline geom_line geom_linerange
#'   geom_point geom_text geom_vline ggplot labs margin scale_color_identity
#'   scale_color_manual scale_fill_identity scale_x_continuous scale_y_continuous theme
#'   theme_minimal unit
#' @importFrom patchwork plot_layout wrap_plots
#' @importFrom purrr walk
#' @importFrom scales comma
#' @importFrom stringr str_replace
#' @importFrom tibble tibble
#' @importFrom tidyr pivot_longer
#' @export
#'
#' @examples
#' # 1. The paper's Figure 3, at print size.
#' paper_tables <- system.file("extdata", package = "paymentstudies")
#' yearly_shares <- readr::read_csv(file.path(
#'   paper_tables, "yearly_shares.csv"))
#' yearly_differences <- readr::read_csv(file.path(
#'   paper_tables, "yearly_differences.csv"))
#' paper_figure <- create_prescribing_over_time(
#'   yearly_shares      = yearly_shares,
#'   yearly_differences = yearly_differences,
#'   file_stem          = "figures/figure_3",
#'   drug_name          = "mirabegron",
#'   width_inches       = 7,
#'   height_inches      = 8.2,
#'   resolution_dpi     = 600,
#'   verbose            = TRUE
#' )
#' # [figure 3] Input: 6 years of shares, 7 of differences
#' # [figure 3] Group sizes agree in all 6 shared years
#' # [figure 3] Year after the payment: 32.4% of paid ob-gyns, 10.3 per 100
#' #   more than expected
#' # [figure 3] Saved figures/figure_3.pdf
#' # [figure 3] Saved figures/figure_3.png
#'
#' # 2. A light copy to look at on a phone, for another drug, silently.
#' phone_figure <- create_prescribing_over_time(
#'   yearly_shares      = yearly_shares,
#'   yearly_differences = yearly_differences,
#'   file_stem          = file.path(tempdir(), "phone_figure"),
#'   drug_name          = "drug X",
#'   width_inches       = 7,
#'   height_inches      = 8.2,
#'   resolution_dpi     = 150,
#'   verbose            = FALSE
#' )
#' basename(phone_figure$files)
#' # "phone_figure.pdf" "phone_figure.png"
#'
#' # 3. Panel A on its own, for a slide.
#' slide_figure <- create_prescribing_over_time(
#'   yearly_shares      = yearly_shares,
#'   yearly_differences = yearly_differences,
#'   file_stem          = file.path(tempdir(), "slide_figure"),
#'   drug_name          = "mirabegron",
#'   width_inches       = 9,
#'   height_inches      = 9,
#'   resolution_dpi     = 150,
#'   verbose            = TRUE
#' )
#' slide_figure$parts$shares
#' # A ggplot with two lines: paid and not paid
create_prescribing_over_time <- function(yearly_shares =
                                           read_paper_table("yearly_shares.csv"),
                                         yearly_differences =
                                           read_paper_table("yearly_differences.csv"),
                                         file_stem = "figures/figure_3",
                                         drug_name = "mirabegron", width_inches = 7,
                                         height_inches = 8.2, resolution_dpi = 600,
                                         verbose = TRUE) {
  assertthat::assert_that(missing(yearly_shares) == missing(yearly_differences),
                          msg = "Give both tables or neither, so that they match.")
  assertthat::assert_that(assertthat::is.string(file_stem),
                          assertthat::is.string(drug_name),
                          assertthat::is.flag(verbose),
                          assertthat::is.number(width_inches), width_inches > 0,
                          assertthat::is.number(height_inches), height_inches > 0,
                          assertthat::is.number(resolution_dpi), resolution_dpi > 0)
  check_shares(yearly_shares)
  check_differences(yearly_differences)
  tell_time <- \(...) if (verbose) message("[figure 3] ", ...)
  tell_time("Input: ", nrow(yearly_shares), " years of shares, ",
            nrow(yearly_differences), " of differences")
  n_shared <- check_same_sizes(yearly_shares, yearly_differences)
  tell_time("Group sizes agree in all ", n_shared, " shared years")
  year_after <- dplyr::filter(yearly_differences, event_year == 1)
  paid_after <- 100 * yearly_shares$paid_share[yearly_shares$event_year == 1]
  tell_time("Year after the payment: ", show_number(paid_after),
            "% of paid ob-gyns, ", show_number(100 * year_after$difference),
            " per 100 more than expected")
  long_differences <- lengthen_points(yearly_differences)
  tell_time("Split the differences into panels B and C: ", nrow(long_differences),
            " rows")
  parts <- list(
    shares = draw_yearly_shares(yearly_shares, yearly_differences, drug_name),
    differences = draw_differences(long_differences,
                                   100 * yearly_differences$yearly_drift[1], drug_name))
  figure <- patchwork::wrap_plots(parts, ncol = 1) +
    patchwork::plot_layout(heights = c(1.25, 1))
  files <- save_figure_files(figure, file_stem, width_inches, height_inches,
                             resolution_dpi, tell_time)
  purrr::walk(files, \(path) tell_time("Saved ", path))
  invisible(list(figure = figure, parts = parts, files = files))
}

# Checks ---------------------------------------------------------------------
#' @noRd
check_shares <- function(yearly_shares) {
  check_columns(yearly_shares, "yearly_shares", c(
    "event_year", "paid_physicians", "comparison_physicians", "paid_share",
    "comparison_share"))
  shares <- c(yearly_shares$paid_share, yearly_shares$comparison_share)
  assertthat::assert_that(all(shares >= 0 & shares <= 1),
                          msg = "Shares must be proportions from 0 to 1.")
  assertthat::assert_that(all(c(-1, 1) %in% yearly_shares$event_year),
                          !anyDuplicated(yearly_shares$event_year),
                          msg = "Need the years -1 and 1, and each year once.")
}

#' @noRd
estimate_columns <- function() c("difference", "low", "high", "joint_low", "joint_high")

#' @noRd
check_differences <- function(yearly_differences) {
  estimates <- c(estimate_columns(), paste0(estimate_columns(), "_removed"))
  check_columns(yearly_differences, "yearly_differences", c(
    "event_year", "paid_doctors", "comparison_doctors", estimates, "yearly_drift"))
  assertthat::assert_that(!anyDuplicated(yearly_differences$event_year),
                          msg = "Each year must appear once.")
  assertthat::assert_that(all(abs(yearly_differences[estimates]) <= 1),
                          msg = "Differences must be proportions between -1 and 1.")
  assertthat::assert_that(
    all(yearly_differences$low <= yearly_differences$difference),
    all(yearly_differences$difference <= yearly_differences$high),
    all(yearly_differences$low_removed <= yearly_differences$difference_removed),
    all(yearly_differences$difference_removed <= yearly_differences$high_removed),
    msg = "An estimate lies outside its own interval.")
}

# Panel A carries no group sizes, so the ones under B and C must be the same.
#' @noRd
check_same_sizes <- function(yearly_shares, yearly_differences) {
  both <- dplyr::inner_join(yearly_shares, yearly_differences, by = "event_year",
                            relationship = "one-to-one")
  assertthat::assert_that(
    nrow(both) == nrow(yearly_shares),
    all(both$paid_physicians == both$paid_doctors),
    all(both$comparison_physicians == both$comparison_doctors),
    msg = "The group sizes in the two tables disagree.")
  nrow(both)
}

# Panel A --------------------------------------------------------------------
# The top of the axis: the next ten above the highest share, with room for its label.
#' @noRd
share_top <- function(shares) 10 * ceiling(10 * max(shares)) + 3

#' @noRd
name_long_year <- function(event_year) {
  dplyr::case_when(
    event_year == 0 ~ "Payment\nyear",
    event_year == -1 ~ "1 year\nbefore", event_year == 1 ~ "1 year\nafter",
    .default = paste0(abs(event_year), " years\n",
                      ifelse(event_year < 0, "before", "after")))
}

# One label if both groups started at the same share, and one each if not.
#' @noRd
describe_start <- function(yearly_shares) {
  first <- dplyr::slice_min(yearly_shares, event_year, n = 1)
  percentages <- 100 * c(first$paid_share, first$comparison_share)
  shown <- paste0(show_number(percentages), "%")
  if (shown[1] == shown[2]) {
    return(tibble::tibble(height = percentages[1] - 2.4, label = paste(shown[1], "in both")))
  }
  is_higher <- percentages == max(percentages)
  tibble::tibble(height = percentages + ifelse(is_higher, 2.3, -2.4), label = shown)
}

# Says that the gap was opening only if the change before the payment excludes zero.
#' @noRd
describe_before <- function(yearly_differences) {
  earlier <- dplyr::filter(yearly_differences, event_year == -2)
  if (nrow(earlier) == 1 && earlier$high < 0) {
    return("Before any payment,\nthe gap was\nalready opening")
  }
  "Before any payment"
}

#' @noRd
write_after_message <- function(yearly_shares, yearly_differences) {
  year_after <- dplyr::filter(yearly_differences, event_year == 1)
  sprintf(paste0(
    "The year after the payment, %.0f of 100 paid ob-gyns\nprescribed it: %.0f more ",
    "than expected from unpaid\nob-gyns (95%% CI, %.0f to %.0f more)"),
    100 * yearly_shares$paid_share[yearly_shares$event_year == 1],
    100 * year_after$difference, 100 * year_after$low, 100 * year_after$high)
}

#' @noRd
draw_yearly_shares <- function(yearly_shares, yearly_differences, drug_name) {
  ink <- "#191919"
  years <- range(yearly_shares$event_year)
  top <- share_top(c(yearly_shares$paid_share, yearly_shares$comparison_share))
  lines <- yearly_shares |>
    dplyr::mutate(paid = 100 * paid_share, comparison = 100 * comparison_share) |>
    tidyr::pivot_longer(c(paid, comparison), names_to = "group",
                        values_to = "percentage") |>
    dplyr::mutate(shade = ifelse(group == "paid", "#257de0", "#7d7d7d"))
  labelled <- dplyr::filter(lines, event_year %in% setdiff(c(-1, 1, years[2]), years[1])) |>
    dplyr::mutate(height = percentage + ifelse(group == "paid", 2.3, -2.4),
                  aside = event_year - 0.12 * (group == "paid" & event_year == -1))
  start <- describe_start(yearly_shares)
  name_at <- years[2] - 1.25
  height_at <- \(share) stats::approx(yearly_shares$event_year, 100 * share, name_at)$y
  ggplot2::ggplot(lines, ggplot2::aes(event_year, percentage, color = shade,
                                      group = group)) +
    ggplot2::annotate("rect", xmin = years[1] - 0.2, xmax = -0.5, ymin = 0, ymax = top,
                      fill = "#f47230", alpha = 0.10) +
    ggplot2::geom_vline(xintercept = -0.5, linetype = "22", linewidth = 0.4,
                        color = "#a3a3a3") +
    ggplot2::geom_line(linewidth = 1.3, lineend = "round") +
    ggplot2::geom_point(size = 3.6, shape = 21, stroke = 1, color = "white",
                        ggplot2::aes(fill = shade)) +
    ggplot2::geom_text(data = labelled, color = ink, size = 3.9, fontface = "bold",
                       ggplot2::aes(x = aside, y = height,
                                    label = paste0(show_number(percentage), "%"))) +
    ggplot2::annotate("text", x = years[1], y = start$height, label = start$label,
                      size = 3.9, hjust = 0.1, fontface = "bold", color = ink) +
    ggplot2::annotate("text", x = years[1] - 0.1, y = top - 4.4, hjust = 0, size = 3.7,
                      lineheight = 1.1, color = ink,
                      label = describe_before(yearly_differences)) +
    ggplot2::annotate("text", x = name_at, y = height_at(yearly_shares$paid_share) - 3.2,
                      hjust = 0, size = 4, fontface = "bold", color = ink,
                      label = paste("Paid for", drug_name)) +
    ggplot2::annotate("text", x = name_at, hjust = 0, size = 4, fontface = "bold",
                      y = height_at(yearly_shares$comparison_share) + 3.9,
                      label = "Not paid", color = ink) +
    flat_label(data = tibble::tibble(
      x = years[2] - 2, y = 5.6,
      words = write_after_message(yearly_shares, yearly_differences)),
      ggplot2::aes(x, y, label = words), inherit.aes = FALSE, size = 2.9,
      lineheight = 1.1, fill = "#e8f0fd", color = ink,
      label.padding = ggplot2::unit(6, "pt")) +
    ggplot2::scale_color_identity() + ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(breaks = seq(years[1], years[2]), labels = name_long_year) +
    ggplot2::scale_y_continuous(breaks = seq(0, top, if (top > 60) 20 else 10),
                                labels = \(percentage) paste0(percentage, "%")) +
    ggplot2::coord_cartesian(xlim = years + c(-0.2, 0.3), ylim = c(0, top),
                             expand = FALSE, clip = "off") +
    ggplot2::labs(x = NULL, y = "Percentage of ob-gyns", title = paste(
      "A. Share of ob-gyns prescribing", drug_name,
      "(at least 11 Medicare claims a year)")) +
    share_theme(ink)
}

#' @noRd
share_theme <- function(ink) {
  soft <- "#595959"
  ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(
      text = ggplot2::element_text(color = ink),
      plot.title = ggplot2::element_text(size = 9, face = "bold", lineheight = 1.1,
                                         margin = ggplot2::margin(b = 6)),
      plot.title.position = "panel",
      axis.text = ggplot2::element_text(color = soft, size = 8.5),
      axis.title = ggplot2::element_text(color = soft, size = 9),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#e8e8e8", linewidth = 0.35),
      plot.margin = ggplot2::margin(4, 8, 14, 50))
}

# Panels B and C -------------------------------------------------------------
# One row per year and panel, in ob-gyns per 100.
#' @noRd
lengthen_points <- function(yearly_differences) {
  panel_names <- c(
    "B. How many more paid than unpaid\n    ob-gyns took up prescribing",
    "C. The same, minus the faster growth\n    already under way before the payment")
  shared <- c("event_year", "paid_doctors", "comparison_doctors")
  as_estimated <- dplyr::select(yearly_differences,
                                dplyr::all_of(c(shared, estimate_columns())))
  removed <- dplyr::select(yearly_differences, dplyr::all_of(c(shared, stats::setNames(
    paste0(estimate_columns(), "_removed"), estimate_columns()))))
  dplyr::bind_rows(dplyr::mutate(as_estimated, panel = panel_names[1]),
                   dplyr::mutate(removed, panel = panel_names[2])) |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(estimate_columns()), \(share) 100 * share),
      period = ifelse(event_year < 0, "before", "after"))
}

# The axis runs a little past the widest interval, to the nearest half.
#' @noRd
difference_limits <- function(long_differences) {
  lowest <- min(long_differences$low, long_differences$joint_low, 0)
  highest <- max(long_differences$high, long_differences$joint_high, 0)
  c(floor(2 * (lowest - 0.5)) / 2, ceiling(2 * (highest + 0.1)) / 2)
}

# "2 yr before", "pay year", "1 yr after", on two short lines.
#' @noRd
name_short_year <- function(event_year) {
  ifelse(event_year == 0, "pay\nyear", paste0(
    abs(event_year), " yr\n", ifelse(event_year < 0, "before", "after")))
}

# The year, then both counts, written under the axis in place of tick labels.
#' @noRd
rows_under_axis <- function(long_differences, row_heights) {
  dplyr::bind_rows(
    dplyr::transmute(long_differences, panel, event_year, height = row_heights[1],
                     words = name_short_year(event_year)),
    dplyr::transmute(long_differences, panel, event_year, height = row_heights[3],
                     words = scales::comma(paid_doctors)),
    dplyr::transmute(long_differences, panel, event_year, height = row_heights[4],
                     words = scales::comma(comparison_doctors)))
}

#' @noRd
draw_differences <- function(long_differences, drift_points, drug_name) {
  gray <- "#6b6b6b"
  ink <- "#1a1a1a"
  first_panel <- unique(long_differences$panel)[1]
  years <- range(long_differences$event_year)
  limits <- difference_limits(long_differences)
  step <- diff(limits) / 25.5
  row_heights <- limits[1] - step * c(1.5, 4, 5.7, 7.4)
  drift_line <- tibble::tibble(panel = first_panel, event_year = years,
                               height = drift_points * (years + 1))
  drift_words <- tibble::tibble(panel = first_panel, event_year = years[2] + 0.62,
                                height = limits[1] + 5.1 * step)
  row_names <- tibble::tibble(panel = first_panel, event_year = years[1] - 0.6,
                              height = row_heights[2:4],
                              words = c("No. of ob-gyns", "Newly paid", "Not paid"),
                              face = c("bold", "plain", "plain"))
  estimated <- dplyr::filter(long_differences, event_year != -1)
  written <- dplyr::mutate(
    estimated, words = show_number(difference),
    word_height = difference + step * ifelse(event_year < 0, -0.9, 0.55))
  ggplot2::ggplot(long_differences, ggplot2::aes(event_year, difference)) +
    ggplot2::geom_hline(yintercept = 0, color = "#9a9a9a", linewidth = 0.4) +
    ggplot2::geom_line(data = drift_line, ggplot2::aes(event_year, height),
                       linetype = "22", color = gray, linewidth = 0.45) +
    ggplot2::geom_text(
      data = drift_words, ggplot2::aes(event_year, height), hjust = 1, size = 2.5,
      color = gray, lineheight = 0.95,
      label = "Dashed line: the growth before\nthe payment, if it had continued") +
    ggplot2::geom_errorbar(data = estimated, width = 0.2, linewidth = 0.35,
      ggplot2::aes(ymin = joint_low, ymax = joint_high, color = period)) +
    ggplot2::geom_linerange(data = estimated, linewidth = 1.1,
      ggplot2::aes(ymin = low, ymax = high, color = period)) +
    ggplot2::geom_point(ggplot2::aes(color = period), size = 2.3) +
    ggplot2::geom_text(data = written, size = 2.8, hjust = 0, nudge_x = 0.15,
                       color = ink,
                       ggplot2::aes(event_year, word_height, label = words)) +
    ggplot2::geom_text(data = rows_under_axis(long_differences, row_heights),
                       size = 2.7, color = ink,
                       ggplot2::aes(event_year, height, label = words)) +
    ggplot2::geom_text(data = row_names, size = 2.7, hjust = 1, color = ink,
      ggplot2::aes(event_year, height, label = words, fontface = face)) +
    ggplot2::facet_wrap(~panel) +
    ggplot2::scale_color_manual(values = c(before = gray, after = "#1f5fa8"),
                                guide = "none") +
    ggplot2::scale_x_continuous(breaks = NULL) +
    ggplot2::scale_y_continuous(
      breaks = pretty(limits),
      labels = \(points) stringr::str_replace(points, "^-", "\u2212")) +
    ggplot2::coord_cartesian(xlim = years + c(-0.3, 0.7), ylim = limits,
                             expand = FALSE, clip = "off") +
    ggplot2::labs(x = paste("Years before and after the first payment for", drug_name),
                  y = "Extra paid ob-gyns prescribing, per 100") +
    difference_theme(ink)
}

#' @noRd
difference_theme <- function(ink) {
  ggplot2::theme_minimal(base_size = 9, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#e6e6e6", linewidth = 0.3),
      panel.spacing = ggplot2::unit(16, "pt"),
      strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 9,
                                         lineheight = 1.05, color = ink),
      axis.text = ggplot2::element_text(color = ink),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 82)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 9)),
      plot.margin = ggplot2::margin(4, 8, 4, 50))
}
