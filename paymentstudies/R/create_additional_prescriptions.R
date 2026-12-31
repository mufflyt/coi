#' Draw the additional prescriptions of each paid doctor in plain numbers
#'
#' Panel A shows how many more prescriptions each paid ob-gyn had than expected from
#' unpaid ob-gyns, in the year before and the year after the first payment. Panel B shows
#' how many of every 100 prescribed more than the year before. There are no ratios and no
#' intervals; those are in the paper's text and appendixes. It estimates nothing.
#'
#' @param hidden_counts Data frame saved by the study: one row for each `part` ("Main" or
#'   "Earlier trend") and `analysis` (hidden counts as 0 or as 10), with `difference`.
#' @param payment_versions Data frame saved by the study, with `version`, `outcome`,
#'   `chance_paid` and `chance_unpaid`. Versions 1 (after) and 7 (a year earlier) are used.
#' @param file_stem Character. Path and name for the files, without extension.
#' @param drug_name Character. The drug, in lower case.
#' @param width_inches Number. Width of the figure.
#' @param height_inches Number. Height of the figure.
#' @param resolution_dpi Number. Resolution of the PNG.
#' @param verbose Logical. TRUE prints inputs, steps and file paths.
#'
#' @return Invisibly, a list with `figure`, `words` (every sentence and label drawn) and
#'   `files` (the paths of the PDF and the PNG).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom dplyr case_when filter mutate summarise
#' @importFrom ggplot2 aes annotate coord_cartesian element_blank element_line
#'   element_rect element_text geom_col geom_rect geom_text ggplot labs margin
#'   scale_fill_identity scale_x_continuous theme theme_minimal
#' @importFrom patchwork plot_annotation plot_layout wrap_plots
#' @importFrom purrr walk
#' @importFrom stringr str_wrap
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' # 1. The paper's Figure 4, from the saved tables.
#' paper_tables <- system.file("extdata", package = "paymentstudies")
#' figure_4 <- create_additional_prescriptions(
#'   hidden_counts    = readr::read_csv(file.path(
#'     paper_tables, "hidden_counts.csv")),
#'   payment_versions = readr::read_csv(file.path(
#'     paper_tables, "payment_versions.csv")),
#'   file_stem        = "figures/figure_4",
#'   drug_name        = "mirabegron",
#'   width_inches     = 7.5,
#'   height_inches    = 7,
#'   resolution_dpi   = 600,
#'   verbose          = TRUE
#' )
#' # [figure 4] Input: 4 rows on claims, 2 on chances
#' # [figure 4] Year before: Less than 1 more. Year after: About 3 to 4 more
#' # [figure 4] Saved figures/figure_4.pdf
#' # [figure 4] Saved figures/figure_4.png
#'
#' # 2. Invented numbers for another drug.
#' invented_counts <- tibble::tibble(
#'   part = rep(c("Main", "Earlier trend"), each = 2),
#'   analysis = rep(c("Hidden counts as 0", "Hidden counts as 10"), 2),
#'   difference = c(2.4, 1.6, 0.2, 0.1))
#' invented_chances <- tibble::tibble(
#'   version = c("1 The plot's model", "7 One year earlier"),
#'   outcome = "More than the year before",
#'   chance_paid = c(0.2, 0.1), chance_unpaid = c(0.1, 0.1))
#' invented_plot <- create_additional_prescriptions(
#'   hidden_counts    = invented_counts,
#'   payment_versions = invented_chances,
#'   file_stem        = file.path(tempdir(), "invented"),
#'   drug_name        = "invented drug",
#'   width_inches     = 7.5,
#'   height_inches    = 7,
#'   resolution_dpi   = 150,
#'   verbose          = TRUE
#' )
#' # [figure 4] Year before: Less than 1 more. Year after: About 2 more
#'
#' # 3. The same for a slide, with nothing printed.
#' slide <- create_additional_prescriptions(
#'   hidden_counts    = invented_counts,
#'   payment_versions = invented_chances,
#'   file_stem        = file.path(tempdir(), "slide"),
#'   drug_name        = "invented drug",
#'   width_inches     = 10,
#'   height_inches    = 7,
#'   resolution_dpi   = 150,
#'   verbose          = FALSE
#' )
#' basename(slide$files)
#' # "slide.pdf" "slide.png"
create_additional_prescriptions <- function(hidden_counts =
                                              read_paper_table("hidden_counts.csv"),
                                            payment_versions =
                                              read_paper_table("payment_versions.csv"),
                                            file_stem = "figures/figure_4",
                                            drug_name = "mirabegron", width_inches = 7.5,
                                            height_inches = 7, resolution_dpi = 600,
                                            verbose = TRUE) {
  assertthat::assert_that(missing(hidden_counts) == missing(payment_versions),
                          msg = "Give both tables or neither, so that they match.")
  assertthat::assert_that(is.data.frame(hidden_counts), is.data.frame(payment_versions),
                          msg = "Both tables must be a data frame.")
  assertthat::assert_that(assertthat::is.string(file_stem),
                          assertthat::is.string(drug_name), assertthat::is.flag(verbose),
                          assertthat::is.number(width_inches), width_inches > 0,
                          assertthat::is.number(height_inches), height_inches > 0,
                          assertthat::is.number(resolution_dpi), resolution_dpi > 0)
  tell_extra <- \(...) if (verbose) message("[figure 4] ", ...)
  tell_extra("Input: ", nrow(hidden_counts), " rows on claims, ", nrow(payment_versions),
             " on chances")
  check_plain_tables(hidden_counts, payment_versions)
  extra <- prepare_additional(hidden_counts)
  shares <- prepare_shares(payment_versions)
  tell_extra("Year before: ", extra$in_words[1], ". Year after: ", extra$in_words[2])
  words <- write_additional_words(extra, shares, drug_name)
  figure <- patchwork::wrap_plots(
    draw_additional(extra, words, width_inches), draw_shares(shares, words, width_inches),
    ncol = 1) + patchwork::plot_layout(heights = c(2, 3.2)) +
    patchwork::plot_annotation(
      caption = stringr::str_wrap(words$note, floor(16.5 * width_inches)),
      theme = ggplot2::theme(plot.caption = ggplot2::element_text(
        hjust = 0, size = 8, color = "#444444", lineheight = 1.1,
        margin = ggplot2::margin(l = 8))))
  files <- save_figure_files(figure, file_stem, width_inches, height_inches,
                             resolution_dpi, tell_extra)
  purrr::walk(files, \(path) tell_extra("Saved ", path))
  invisible(list(figure = figure, words = unname(unlist(c(words, extra$in_words))),
                 files = files))
}

#' @noRd
check_plain_tables <- function(hidden_counts, payment_versions) {
  absent <- c(setdiff(c("part", "analysis", "difference"), names(hidden_counts)),
              setdiff(c("version", "outcome", "chance_paid", "chance_unpaid"),
                      names(payment_versions)))
  assertthat::assert_that(length(absent) == 0, msg = paste(
    "The tables lack these columns:", paste(absent, collapse = ", ")))
  chances <- c(payment_versions$chance_paid, payment_versions$chance_unpaid)
  assertthat::assert_that(all(chances >= 0 & chances <= 1, na.rm = TRUE),
                          msg = "Chances must be proportions from 0 to 1.")
}

# The fewest and the most additional prescriptions, from the two readings of hidden counts.
#' @noRd
prepare_additional <- function(hidden_counts) {
  readings <- dplyr::filter(hidden_counts,
                            analysis %in% c("Hidden counts as 0", "Hidden counts as 10"),
                            part %in% c("Main", "Earlier trend"), !is.na(difference))
  assertthat::assert_that(nrow(readings) == 4,
                          msg = "Need both readings of hidden counts, before and after.")
  readings |>
    dplyr::mutate(when = ifelse(part == "Main", "after", "before")) |>
    dplyr::summarise(fewest = min(difference), most = max(difference), .by = when) |>
    dplyr::arrange(dplyr::desc(when)) |>
    dplyr::mutate(in_words = say_additional(fewest, most))
}

#' @noRd
say_additional <- function(fewest, most) {
  side <- ifelse(fewest + most < 0, "fewer", "more")
  small <- round(pmin(abs(fewest), abs(most)))
  large <- round(pmax(abs(fewest), abs(most)))
  dplyr::case_when(
    pmax(abs(fewest), abs(most)) < 1 ~ paste("Less than 1", side),
    small == large ~ paste("About", large, side),
    .default = paste("About", small, "to", large, side))
}

#' @noRd
prepare_shares <- function(payment_versions) {
  used <- dplyr::filter(payment_versions, outcome == "More than the year before",
                        substr(version, 1, 1) %in% c("1", "7"))
  assertthat::assert_that(nrow(used) == 2, msg = "Need versions 1 and 7.")
  after <- used[substr(used$version, 1, 1) == "1", ]
  before <- used[substr(used$version, 1, 1) == "7", ]
  tibble::tibble(
    when = rep(c("before", "after"), each = 2), group = rep(c("Paid", "Not paid"), 2),
    share = 100 * c(before$chance_paid, before$chance_unpaid, after$chance_paid,
                    after$chance_unpaid)) |>
    dplyr::mutate(in_words = sprintf("%.0f", share))
}

#' @noRd
write_additional_words <- function(extra, shares, drug_name) {
  gap <- \(one_when) round(shares$share[shares$when == one_when][1] -
                             shares$share[shares$when == one_when][2])
  list(
    title_a = paste0("A. Additional ", drug_name, " prescriptions for each paid ob-gyn"),
    message_a = sprintf(paste(
      "In the year after the first payment, each paid ob-gyn had %s %s",
      "prescriptions than expected from similar unpaid ob-gyns. For every 100 paid",
      "ob-gyns, that is about %d to %d additional prescriptions that year."),
      sub("^A", "a", sub("^L", "l", extra$in_words[2])), drug_name,
      as.integer(round(100 * extra$fewest[2], -1)),
      as.integer(round(100 * extra$most[2], -1))),
    rows = c("Year before the\nfirst payment", "Year after the\nfirst payment"),
    title_b = paste0("B. Of every 100 ob-gyns, how many prescribed more ", drug_name,
                     " than the year before"),
    message_b = sprintf(paste(
      "In the year after the first payment, %s of every 100 paid ob-gyns prescribed more,",
      "compared with %s of 100 similar unpaid ob-gyns: %d more. A gap of %d was already",
      "there before any payment."),
      shares$in_words[3], shares$in_words[4], as.integer(gap("after")),
      as.integer(gap("before"))),
    gaps = paste(c(gap("before"), gap("after")), "more"),
    note = paste(
      "\u201cAdditional\u201d is how much more prescriptions rose from one year to the next in",
      "paid ob-gyns than in similar unpaid ones. A refill counts as a prescription.",
      "Medicare hides counts of 10 or fewer, so the lower number reads every hidden count",
      "as 10 and the higher number reads it as 0. Hidden counts alone could explain the",
      "difference. In panel B, prescribing more also means at least 11 prescriptions."))
}

#' @noRd
style_additional <- function() {
  ggplot2::theme_minimal(base_size = 10, base_family = "sans") +
    ggplot2::theme(
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(face = "bold", size = 12.5, color = "#191919",
                                         margin = ggplot2::margin(b = 5)),
      plot.subtitle = ggplot2::element_text(size = 10, color = "#191919", lineheight = 1.1,
                                            margin = ggplot2::margin(b = 10)),
      axis.text = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(6, 8, 12, 8))
}

#' @noRd
draw_additional <- function(extra, words, width_inches) {
  drawn <- dplyr::mutate(extra, height = c(2, 1), row = words$rows,
                         middle = (fewest + most) / 2)
  farthest <- max(drawn$most, 1)
  ggplot2::ggplot(drawn) +
    ggplot2::geom_col(ggplot2::aes(x = middle, y = height,
                                   fill = c("#9fc3f2", "#1f6fd1")),
                      orientation = "y", width = 0.55) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(ggplot2::aes(x = middle + farthest * 0.03, y = height,
                                    label = in_words), hjust = 0, size = 4.4,
                       fontface = "bold", color = "#191919") +
    ggplot2::geom_text(ggplot2::aes(x = -farthest * 0.03, y = height, label = row),
                       hjust = 1, size = 3.5, color = "#191919", lineheight = 0.95) +
    ggplot2::annotate("segment", x = 0, xend = 0, y = 0.55, yend = 2.45,
                      color = "#555555", linewidth = 0.5) +
    ggplot2::coord_cartesian(xlim = c(-farthest * 0.32, farthest * 1.45),
                             ylim = c(0.5, 2.5), expand = FALSE, clip = "off") +
    ggplot2::labs(x = NULL, y = NULL, title = stringr::str_wrap(words$title_a, floor(11.2 * width_inches)),
                  subtitle = stringr::str_wrap(words$message_a, floor(12.5 * width_inches))) +
    style_additional()
}

#' @noRd
draw_shares <- function(shares, words, width_inches) {
  drawn <- dplyr::mutate(shares, height = c(5, 4, 2, 1),
                         color = rep(c("#1f6fd1", "#8a8a8a"), 2))
  farthest <- max(drawn$share)
  gap_rows <- tibble::tibble(height = c(4.5, 1.5), label = words$gaps, row = words$rows,
                             reach = farthest * 1.24)
  ggplot2::ggplot(drawn) +
    ggplot2::geom_col(ggplot2::aes(x = share, y = height, fill = color),
                      orientation = "y", width = 0.78) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(ggplot2::aes(x = share + farthest * 0.02, y = height,
                                    label = paste(in_words, "of 100")), hjust = 0,
                       size = 4, fontface = "bold", color = "#191919") +
    ggplot2::geom_text(ggplot2::aes(x = -farthest * 0.02, y = height, label = group),
                       hjust = 1, size = 3.5, color = "#191919") +
    ggplot2::geom_text(data = gap_rows, ggplot2::aes(x = -farthest * 0.2, y = height,
                                                     label = row), hjust = 1, size = 3.5,
                       color = "#191919", lineheight = 0.95) +
    ggplot2::annotate("segment", x = gap_rows$reach, xend = gap_rows$reach,
                      y = gap_rows$height - 0.8, yend = gap_rows$height + 0.8,
                      color = "#555555", linewidth = 0.5) +
    ggplot2::geom_text(data = gap_rows, ggplot2::aes(x = reach + farthest * 0.02,
                                                     y = height, label = label),
                       hjust = 0, size = 4.4, fontface = "bold", color = "#191919") +
    ggplot2::annotate("segment", x = 0, xend = 0, y = 0.5, yend = 5.5,
                      color = "#555555", linewidth = 0.5) +
    ggplot2::coord_cartesian(xlim = c(-farthest * 0.46, farthest * 1.48),
                             ylim = c(0.4, 5.6), expand = FALSE, clip = "off") +
    ggplot2::labs(x = NULL, y = NULL, title = stringr::str_wrap(words$title_b, floor(11.2 * width_inches)),
                  subtitle = stringr::str_wrap(words$message_b, floor(12.5 * width_inches))) +
    style_additional()
}
