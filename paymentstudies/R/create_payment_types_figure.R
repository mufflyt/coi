#' Draw payments by type and year as stacked bars
#'
#' One bar for each calendar year, stacked by Open Payments' own type of
#' payment. The top panel counts payments, with the total on each bar, and the
#' bottom one adds up dollars,
#' because one large payment can hide many small ones. The year is on the x
#' axis. A year in which only some months were reported is marked with a star,
#' and a year with a type too small to show is marked with a dagger.
#'
#' @param payment_types Data frame with one row per year and type and the
#'   columns `payment_year`, `payment_type`, `payments` and `dollars`. A count
#'   of "not shown" is hidden, left out of the bars and said so in the log.
#' @param payments_by_year Data frame with one row per year for the commonest
#'   type: `doctors`, `first_payments`, `later_payments`, and the median and
#'   quartiles of a payment (`payment_lower`, `payment_median`,
#'   `payment_upper`) and of payments per doctor (`per_doctor_lower`,
#'   `per_doctor_median`, `per_doctor_upper`). It splits panel A's bars and
#'   fills the rows under them. NULL, the default with your own
#'   `payment_types`, leaves both out.
#' @param file_stem Character. Path and name for the files, without extension.
#' @param drug_name Character. The drug, as printed on the axes.
#' @param most_types Number. Types drawn on their own, from 1 to 5. The rest
#'   are added up as "All other types".
#' @param partial_years Whole numbers. Years starred as incomplete.
#' @param width_inches Number. Width of the figure.
#' @param height_inches Number. Height of the figure.
#' @param resolution_dpi Number. Resolution of the PNG.
#' @param verbose Logical. TRUE prints inputs, steps and file paths.
#'
#' @return Invisibly, a list with `figure` (all panels), `parts` (each panel),
#'   `bars`, `totals` and `detail` (the numbers drawn) and `files` (the paths of
#'   the PDF and the PNG).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom dplyr arrange coalesce desc distinct filter if_else left_join
#'   mutate pull slice_head summarise transmute
#' @importFrom ggplot2 aes annotate coord_cartesian element_blank element_line
#'   element_text expansion geom_col geom_text ggplot
#'   guide_legend labs
#'   margin
#'   scale_fill_manual scale_x_discrete scale_y_continuous theme theme_minimal
#'   theme_void unit
#' @importFrom patchwork plot_annotation plot_layout wrap_plots
#' @importFrom purrr compact walk
#' @importFrom rlang .data
#' @importFrom scales comma dollar label_dollar
#' @importFrom stringr str_detect str_to_lower str_to_sentence
#' @importFrom stats setNames
#' @importFrom tibble tibble
#' @importFrom tidyr pivot_longer
#' @export
#'
#' @examples
#' # 1. The paper's graph, from the saved table.
#' paper_tables <- system.file("extdata", package = "paymentstudies")
#' paper_bars <- create_payment_types_figure(
#'   payment_types  = readr::read_csv(file.path(
#'     paper_tables, "payment_types.csv")),
#'   payments_by_year = readr::read_csv(file.path(
#'     paper_tables, "payments_by_year.csv")),
#'   file_stem      = "figures/figure_2",
#'   drug_name      = "mirabegron",
#'   most_types     = 3,
#'   partial_years  = 2013,
#'   width_inches   = 7,
#'   height_inches  = 7,
#'   resolution_dpi = 600,
#'   verbose        = TRUE
#' )
#' # [figure 2] Input: 38 rows, 2013 to 2024
#' # [figure 2] Saved figures/figure_2.pdf
#' # [figure 2] Saved figures/figure_2.png
#'
#' # 2. Two invented years, with a small type added to the rest.
#' invented_types <- tibble::tribble(
#'   ~payment_year, ~payment_type,       ~payments, ~dollars,
#'   2015,          "food and beverage", 900,       15300,
#'   2015,          "education",         30,        600,
#'   2016,          "food and beverage", 700,       12600,
#'   2016,          "consulting fee",    12,        24000
#' )
#' invented_bars <- create_payment_types_figure(
#'   payment_types  = invented_types,
#'   payments_by_year = NULL,
#'   file_stem      = file.path(tempdir(), "invented_types"),
#'   drug_name      = "an invented drug",
#'   most_types     = 2,
#'   partial_years  = integer(),
#'   width_inches   = 5,
#'   height_inches  = 5,
#'   resolution_dpi = 150,
#'   verbose        = TRUE
#' )
#' invented_bars$bars
#' # Education is counted in "All other types", 30 payments in 2015
#'
#' # 3. A wide copy for a slide, with nothing printed.
#' slide_bars <- create_payment_types_figure(
#'   payment_types  = invented_types,
#'   payments_by_year = NULL,
#'   file_stem      = file.path(tempdir(), "slide_types"),
#'   drug_name      = "an invented drug",
#'   most_types     = 3,
#'   partial_years  = 2015,
#'   width_inches   = 10,
#'   height_inches  = 5.5,
#'   resolution_dpi = 150,
#'   verbose        = FALSE
#' )
#' slide_bars$files
#' # Two paths, ending in slide_types.pdf and slide_types.png
create_payment_types_figure <- function(payment_types = read_paper_table("payment_types.csv"),
                                        payments_by_year = if (missing(payment_types)) {
                                          read_paper_table("payments_by_year.csv")
                                        },
                                        file_stem = "figures/figure_2",
                                        drug_name = "mirabegron", most_types = 3,
                                        partial_years = 2013, width_inches = 7,
                                        height_inches = 7, resolution_dpi = 600,
                                        verbose = TRUE) {
  check_type_inputs(payment_types, file_stem, drug_name, most_types,
                    partial_years, width_inches, height_inches, resolution_dpi,
                    verbose)
  tell_types <- \(...) if (verbose) message("[figure 2] ", ...)
  tell_types("Input: ", nrow(payment_types), " rows, ",
             min(payment_types$payment_year), " to ",
             max(payment_types$payment_year))
  shown_types <- read_shown_types(payment_types)
  n_hidden <- nrow(payment_types) - nrow(shown_types)
  tell_types("Left out ", n_hidden, " hidden row(s) of 10 or fewer doctors")
  bars <- lump_types(shown_types, most_types)
  tell_types("Drawing ", length(levels(bars$payment_type)), " type(s): ",
             paste(levels(bars$payment_type), collapse = ", "))
  first_type <- levels(bars$payment_type)[1]
  tell_types(first_type, ": ", describe_share(bars, "payments"), " of payments, ",
             describe_share(bars, "dollars"), " of dollars")
  hidden_years <- unique(payment_types$payment_year[
    payment_types$payments %in% "not shown"])
  if (length(hidden_years) > 0) {
    tell_types("Marked with a dagger: ", paste(hidden_years, collapse = ", "))
  }
  totals <- dplyr::summarise(bars, payments = sum(payments), .by = "payment_year")
  all_years <- seq(min(bars$payment_year), max(bars$payment_year))
  detail <- detail_main_type(payments_by_year, all_years)
  halves <- split_first_and_later(bars, payments_by_year, first_type)
  tell_types(if (is.null(detail)) {
    "No table of first and later payments, so no rows under panel A"
  } else {
    paste("Wrote", length(levels(detail$row_name)), "rows under panel A")
  })
  drawn <- draw_type_bars(bars, totals, detail, halves, drug_name, partial_years,
                          hidden_years)
  files <- save_figure_files(drawn$figure, file_stem, width_inches, height_inches,
                             resolution_dpi, tell_types)
  purrr::walk(files, \(path) tell_types("Saved ", path))
  invisible(list(figure = drawn$figure, parts = drawn$parts, bars = bars,
                 totals = totals, detail = detail, halves = halves,
                 files = files))
}

#' @noRd
other_types_name <- "All other types"

#' @noRd
check_type_inputs <- function(payment_types, file_stem, drug_name, most_types,
                              partial_years, width_inches, height_inches,
                              resolution_dpi, verbose) {
  assertthat::assert_that(is.data.frame(payment_types),
                          msg = "payment_types must be a data frame.")
  absent <- setdiff(c("payment_year", "payment_type", "payments", "dollars"),
                    names(payment_types))
  assertthat::assert_that(length(absent) == 0, msg = paste(
    "payment_types lacks these columns:", paste(absent, collapse = ", ")))
  assertthat::assert_that(nrow(payment_types) > 0,
                          msg = "payment_types has no rows.")
  assertthat::assert_that(
    !anyDuplicated(payment_types[c("payment_year", "payment_type")]),
    msg = "Each type may appear once in a year.")
  assertthat::assert_that(assertthat::is.string(file_stem),
                          assertthat::is.string(drug_name),
                          assertthat::is.flag(verbose), is.numeric(partial_years))
  assertthat::assert_that(assertthat::is.number(most_types),
                          most_types >= 1, most_types <= 5,
                          msg = "most_types must be from 1 to 5.")
  assertthat::assert_that(assertthat::is.number(width_inches), width_inches > 0,
                          assertthat::is.number(height_inches), height_inches > 0,
                          assertthat::is.number(resolution_dpi),
                          resolution_dpi > 0)
}

# A hidden count can't be drawn, so its row goes; any other word is an error.
#' @noRd
read_shown_types <- function(payment_types) {
  shown <- dplyr::filter(payment_types, payments != "not shown")
  counts <- suppressWarnings(as.numeric(shown$payments))
  assertthat::assert_that(nrow(shown) > 0, !anyNA(counts), !anyNA(shown$dollars),
                          all(counts > 0), all(shown$dollars >= 0),
                          msg = "Payments and dollars must be numbers, not below 0.")
  dplyr::mutate(shown, payments = counts, dollars = as.numeric(dollars),
                payment_type = stringr::str_to_sentence(shorten_payment_type(payment_type)))
}

# Open Payments' own name for speaking fees is too long for a legend.
#' @noRd
shorten_payment_type <- function(payment_type) {
  dplyr::if_else(
    stringr::str_detect(stringr::str_to_lower(payment_type),
                        "^compensation for services other than consulting"),
    "speaking and similar services", payment_type)
}

#' @noRd
lump_types <- function(shown_types, most_types) {
  kept <- shown_types |>
    dplyr::filter(payment_type != other_types_name) |>
    dplyr::summarise(payments = sum(payments), .by = "payment_type") |>
    dplyr::arrange(dplyr::desc(payments), payment_type) |>
    dplyr::slice_head(n = most_types) |>
    dplyr::pull(payment_type)
  lumped <- shown_types |>
    dplyr::mutate(payment_type = dplyr::if_else(payment_type %in% kept,
                                                payment_type, other_types_name)) |>
    dplyr::summarise(payments = sum(payments), dollars = sum(dollars),
                     .by = c("payment_year", "payment_type"))
  assertthat::assert_that(
    isTRUE(all.equal(sum(lumped$payments), sum(shown_types$payments))),
    isTRUE(all.equal(sum(lumped$dollars), sum(shown_types$dollars))),
    msg = "Adding up the small types changed a total.")
  present <- intersect(c(kept, other_types_name), lumped$payment_type)
  dplyr::mutate(lumped, payment_type = factor(payment_type, levels = present))
}

#' @noRd
describe_share <- function(bars, measure) {
  first_rows <- bars$payment_type == levels(bars$payment_type)[1]
  sprintf("%.1f%%", 100 * sum(bars[[measure]][first_rows]) / sum(bars[[measure]]))
}

# What stands under panel A for each year. Counts of payments and dollars have long right
# tails, so they are medians with the middle half of values, never averages.
#' @noRd
detail_main_type <- function(payments_by_year, all_years) {
  if (is.null(payments_by_year)) return(NULL)
  needed <- c("payment_year", "doctors", "first_payments", "later_payments",
              "payment_lower", "payment_median", "payment_upper", "per_doctor_lower",
              "per_doctor_median", "per_doctor_upper")
  absent <- setdiff(needed, names(payments_by_year))
  assertthat::assert_that(length(absent) == 0, msg = paste(
    "payments_by_year lacks these columns:", paste(absent, collapse = ", ")))
  middle_half <- \(middle, lower, upper, mark) ifelse(is.na(middle), "", paste0(
    mark, round(middle), "\n(", mark, round(lower), "\u2013", round(upper), ")"))
  tibble::tibble(payment_year = all_years) |>
    dplyr::left_join(payments_by_year, by = "payment_year",
                     relationship = "one-to-one") |>
    dplyr::transmute(
      payment_year,
      `Ob-gyns paid` = write_shown(doctors),
      `Payments per ob-gyn,\nmedian (IQR)` = middle_half(
        per_doctor_median, per_doctor_lower, per_doctor_upper, ""),
      `Size of a payment,\nmedian (IQR)` = middle_half(
        payment_median, payment_lower, payment_upper, "$")) |>
    tidyr::pivot_longer(-"payment_year", names_to = "row_name", values_to = "words") |>
    dplyr::mutate(row_name = factor(row_name, levels = unique(row_name)))
}

# "1,234" for a number and the words as they are for a hidden count.
#' @noRd
write_shown <- function(counts) {
  as_numbers <- suppressWarnings(as.numeric(counts))
  dplyr::coalesce(ifelse(is.na(as_numbers), as.character(counts),
                         scales::comma(as_numbers, accuracy = 1)), "")
}

# Panel A's bars: food and beverage payments split into a doctor's first on record and
# later ones, and all other types on top.
#' @noRd
split_first_and_later <- function(bars, payments_by_year, main_type) {
  if (is.null(payments_by_year)) return(NULL)
  halves <- payments_by_year |>
    dplyr::transmute(
      payment_year, first = suppressWarnings(as.numeric(first_payments)),
      later = suppressWarnings(as.numeric(later_payments)))
  main_rows <- dplyr::filter(bars, payment_type == main_type)
  both <- dplyr::left_join(main_rows, halves, by = "payment_year",
                           relationship = "one-to-one")
  known <- !is.na(both$first)
  assertthat::assert_that(all(both$first[known] + both$later[known] ==
                                both$payments[known]),
    msg = "First and later payments don't add up to the payments of that type.")
  main_words <- tolower(main_type)
  kinds <- c(paste("First", main_words, "payment"),
             paste("Later", main_words, "payments"), "All other types")
  dplyr::bind_rows(
    dplyr::transmute(both, payment_year, kind = kinds[1], payments = first),
    dplyr::transmute(both, payment_year, kind = kinds[2],
                     payments = dplyr::coalesce(later, payments)),
    dplyr::filter(bars, payment_type != main_type) |>
      dplyr::summarise(payments = sum(payments), .by = "payment_year") |>
      dplyr::mutate(kind = kinds[3])) |>
    dplyr::filter(!is.na(payments)) |>
    dplyr::mutate(kind = factor(kind, levels = kinds))
}

#' @noRd
bar_theme <- function() {
  ink <- "#1a1a1a"
  ggplot2::theme_minimal(base_size = 10, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#e6e6e6", linewidth = 0.3),
      plot.title = ggplot2::element_text(size = 10, face = "bold", color = ink),
      plot.title.position = "panel",
      axis.text = ggplot2::element_text(color = ink),
      legend.position = "top", legend.justification = "left",
      legend.key.size = ggplot2::unit(9, "pt"), legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.text = ggplot2::element_text(size = 8))
}

# One panel of stacked bars. bar_words are written on top of the bars, if given.
#' @noRd
draw_one_panel <- function(year_bars, measure, fills, panel_title, axis_labels,
                           bar_words = NULL, fill_by = "payment_type") {
  panel <- ggplot2::ggplot(year_bars, ggplot2::aes(payment_year, .data[[measure]],
                                                   fill = .data[[fill_by]])) +
    ggplot2::geom_col(width = 0.7, color = "white", linewidth = 0.3,
                      position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::scale_fill_manual(values = fills, name = NULL,
                               guide = ggplot2::guide_legend(ncol = 4)) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_y_continuous(labels = axis_labels,
                                expand = ggplot2::expansion(mult = c(0, 0.1))) +
    ggplot2::labs(x = NULL, y = NULL, title = panel_title) + bar_theme()
  if (is.null(bar_words)) return(panel)
  panel + flat_label(
    data = bar_words, inherit.aes = FALSE, vjust = -0.15, size = 2.7,
    color = "#1a1a1a", fill = "white", label.padding = ggplot2::unit(1.5, "pt"),
    ggplot2::aes(payment_year, payments,
                 label = scales::comma(payments, accuracy = 1)))
}

# The rows of numbers under panel A, on the same years as the bars.
#' @noRd
draw_detail_rows <- function(detail, year_names, main_type) {
  rows <- dplyr::mutate(
    detail, height = c(3.1, 2, 0.6)[as.integer(row_name)],
    payment_year = factor(payment_year, levels = unique(payment_year),
                          labels = year_names))
  row_titles <- dplyr::distinct(rows, row_name, height)
  ink <- "#1a1a1a"
  ggplot2::ggplot(rows, ggplot2::aes(payment_year, height)) +
    ggplot2::geom_text(ggplot2::aes(label = words), size = 2.5, color = ink,
                       lineheight = 0.95) +
    ggplot2::annotate("text", x = 0.3, y = row_titles$height, hjust = 1, size = 2.5,
                      label = row_titles$row_name, color = ink, lineheight = 0.95) +
    ggplot2::annotate("text", x = 0.3, y = 4, hjust = 1, size = 2.5, color = ink,
                      label = main_type, fontface = "bold") +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::coord_cartesian(xlim = c(0.4, length(year_names) + 0.6),
                             ylim = c(-0.2, 4.4), clip = "off", expand = FALSE) +
    ggplot2::theme_void()
}

#' @noRd
draw_type_bars <- function(bars, totals, detail, halves, drug_name, partial_years,
                           hidden_years) {
  type_colors <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac")
  type_names <- levels(bars$payment_type)
  fills <- stats::setNames(type_colors[seq_along(type_names)], type_names)
  fills[names(fills) == other_types_name] <- "#9a9a9a"
  all_years <- seq(min(bars$payment_year), max(bars$payment_year))
  year_names <- paste0(all_years, ifelse(all_years %in% partial_years, "*", ""),
                       ifelse(all_years %in% hidden_years, "\u2020", ""))
  as_year <- \(years) factor(years, levels = all_years, labels = year_names)
  year_bars <- dplyr::mutate(bars, payment_year = as_year(payment_year))
  parts <- list(
    payments = draw_one_panel(
      if (is.null(halves)) year_bars else
        dplyr::mutate(halves, payment_year = as_year(payment_year)),
      "payments", if (is.null(halves)) fills else
        stats::setNames(c("#0f4c9c", "#8fbcf2", "#9a9a9a"), levels(halves$kind)),
      paste("A. How many payments ob-gyns received for", drug_name, "each year"),
      scales::comma, dplyr::mutate(totals, payment_year = as_year(payment_year)),
      if (is.null(halves)) "payment_type" else "kind"),
    detail = if (!is.null(detail)) draw_detail_rows(detail, year_names, type_names[1]),
    dollars = draw_one_panel(
      year_bars, "dollars", fills,
      paste("B. How much money ob-gyns received for", drug_name, "each year"),
      scales::label_dollar(accuracy = 1)) +
      ggplot2::labs(x = "Year of the payment") +
      ggplot2::theme(axis.title.x = ggplot2::element_text(
        size = 9, margin = ggplot2::margin(t = 4))))
  parts <- purrr::compact(parts)
  heights <- c(payments = 1, detail = 0.52, dollars = 1)[names(parts)]
  figure <- patchwork::wrap_plots(parts, ncol = 1) +
    patchwork::plot_layout(heights = unname(heights)) +
    patchwork::plot_annotation(theme = ggplot2::theme(plot.margin = ggplot2::margin(
      4, 6, 4, if (is.null(detail)) 4 else 46)))
  list(figure = figure, parts = parts)
}
