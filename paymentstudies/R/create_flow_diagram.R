#' Draw a flow diagram of the study groups
#'
#' Draws how many physicians were left after each step, with the two analyzed
#' groups side by side at the bottom. Every exclusion is worked out from the
#' counts, so the boxes always add up. The newly paid and comparison groups can
#' overlap, because a physician paid later can serve as a comparison for earlier
#' years. A step whose count was not saved is left out of the diagram.
#'
#' @param flow_counts Data frame with one row per step and the columns `step`
#'   and `physicians`. Always needed: visible_bladder_drug, eligible, newly_paid
#'   and comparison. Drawn when present: visible_part_d and
#'   first_payment.
#' @param file_stem Character. Path and name for the files, without extension.
#' @param drug_name Character. The drug that the payments named, as printed.
#' @param drug_class Character. What the drug is one of, as printed.
#' @param washout_months Number. Fewest months without a payment, as printed.
#' @param payment_years Character. Years of first payment, as printed.
#' @param width_inches Number. Width of the figure.
#' @param height_inches Number. Height of the figure. NULL fits the steps drawn.
#' @param resolution_dpi Number. Resolution of the PNG.
#' @param verbose Logical. TRUE prints inputs, steps and file paths.
#'
#' @return Invisibly, a list with `figure` (the ggplot) and `files` (the paths
#'   of the PDF and the PNG).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom dplyr filter mutate
#' @importFrom ggplot2 aes arrow coord_cartesian geom_rect geom_segment
#'   geom_text ggplot scale_fill_identity theme_void unit
#' @importFrom purrr walk
#' @importFrom scales comma
#' @importFrom tibble tribble
#' @export
#'
#' @examples
#' # 1. The paper's Figure 1, at print size.
#' paper_tables <- system.file("extdata", package = "paymentstudies")
#' flow_counts <- readr::read_csv(file.path(paper_tables, "study_flow.csv"))
#' paper_diagram <- create_flow_diagram(
#'   flow_counts    = flow_counts,
#'   file_stem      = "figures/figure_1",
#'   drug_name      = "mirabegron",
#'   drug_class     = "bladder drug",
#'   washout_months = 17,
#'   payment_years  = "2015 to 2021",
#'   width_inches   = 7,
#'   height_inches  = NULL,
#'   resolution_dpi = 600,
#'   verbose        = TRUE
#' )
#' # [figure 1] Input: 6 steps, 1,128 newly paid and 3,490 comparison
#' # [figure 1] Excluded: 30,192, then 2,900, then 94
#' # [figure 1] Saved figures/figure_1.pdf
#' # [figure 1] Saved figures/figure_1.png
#'
#' # 2. Invented counts for another drug, with a shorter washout.
#' invented_counts <- tibble::tribble(
#'   ~step,                  ~physicians,
#'   "visible_part_d",       12000,
#'   "visible_bladder_drug", 4000,
#'   "eligible",             3500,
#'   "first_payment",        600,
#'   "newly_paid",           550,
#'   "comparison",           2800
#' )
#' invented_diagram <- create_flow_diagram(
#'   flow_counts    = invented_counts,
#'   file_stem      = file.path(tempdir(), "invented_flow"),
#'   drug_name      = "drug X",
#'   drug_class     = "hormone",
#'   washout_months = 12,
#'   payment_years  = "2016 to 2020",
#'   width_inches   = 7,
#'   height_inches  = NULL,
#'   resolution_dpi = 150,
#'   verbose        = TRUE
#' )
#' # [figure 1] Input: 6 steps, 550 newly paid and 2,800 comparison
#' # [figure 1] Excluded: 8,000, then 500, then 50
#'
#' # 3. A light copy for a slide, with nothing printed and a title added.
#' slide_diagram <- create_flow_diagram(
#'   flow_counts    = invented_counts,
#'   file_stem      = file.path(tempdir(), "slide_flow"),
#'   drug_name      = "drug X",
#'   drug_class     = "hormone",
#'   washout_months = 12,
#'   payment_years  = "2016 to 2020",
#'   width_inches   = 8,
#'   height_inches  = 7,
#'   resolution_dpi = 150,
#'   verbose        = FALSE
#' )
#' slide_diagram$figure + ggplot2::labs(title = "Who was studied")
#' basename(slide_diagram$files)
#' # "slide_flow.pdf" "slide_flow.png"
create_flow_diagram <- function(flow_counts = read_paper_table("study_flow.csv"),
                                file_stem = "figures/figure_1",
                                drug_name = "mirabegron",
                                drug_class = "bladder drug", washout_months = 17,
                                payment_years = "2015 to 2021",
                                width_inches = 7, height_inches = NULL,
                                resolution_dpi = 600, verbose = TRUE) {
  check_flow_inputs(flow_counts, file_stem, drug_name, drug_class, washout_months,
                    payment_years, width_inches, height_inches, resolution_dpi, verbose)
  tell <- \(...) if (verbose) message("[figure 1] ", ...)
  steps <- count_steps(flow_counts)
  tell("Input: ", nrow(flow_counts), " steps, ",
       scales::comma(steps[["newly_paid"]]), " newly paid and ",
       scales::comma(steps[["comparison"]]), " comparison")
  left_out <- exclusions(steps)
  tell("Excluded: ", paste(scales::comma(left_out[!is.na(left_out)]),
                           collapse = ", then "))
  boxes <- build_flow_boxes(flow_counts, payment_years, drug_name, drug_class,
                            washout_months)
  tell("Drawing ", nrow(boxes), " boxes")
  if (is.null(height_inches)) height_inches <- fit_height(boxes, width_inches)
  diagram <- draw_flow(boxes, flow_lines(boxes))
  files <- save_figure_files(diagram, file_stem, width_inches, height_inches,
                             resolution_dpi, tell)
  purrr::walk(files, \(path) tell("Saved ", path))
  invisible(list(figure = diagram, files = files))
}

#' @noRd
needed_steps <- c("visible_bladder_drug", "eligible", "newly_paid", "comparison")

#' @noRd
ordered_steps <- c("visible_part_d", "visible_bladder_drug", "eligible",
                   "first_payment", "newly_paid")

#' @noRd
count_steps <- function(flow_counts) {
  stats::setNames(flow_counts$physicians, flow_counts$step)
}

# NA where a count was not saved, so that no exclusion is guessed.
#' @noRd
exclusions <- function(steps) {
  c(no_bladder_drug = unname(steps["visible_part_d"] - steps["visible_bladder_drug"]),
    paid_early = unname(steps["visible_bladder_drug"] - steps["eligible"]),
    not_active = unname(steps["first_payment"] - steps["newly_paid"]))
}

#' @noRd
check_flow_inputs <- function(flow_counts, file_stem, drug_name, drug_class,
                              washout_months, payment_years, width_inches,
                              height_inches, resolution_dpi, verbose) {
  assertthat::assert_that(is.data.frame(flow_counts),
                          msg = "flow_counts must be a data frame.")
  missing_steps <- setdiff(needed_steps, flow_counts$step)
  assertthat::assert_that(length(missing_steps) == 0,
                          msg = paste("Missing steps:",
                                      paste(missing_steps, collapse = ", ")))
  assertthat::assert_that(!anyDuplicated(flow_counts$step),
                          msg = "Each step may appear only once.")
  steps <- count_steps(flow_counts)
  falling <- steps[intersect(ordered_steps, names(steps))]
  assertthat::assert_that(all(diff(falling) <= 0),
                          msg = "Counts must fall, or stay the same, at each step.")
  assertthat::assert_that(steps[["comparison"]] <= steps[["eligible"]],
                          msg = "The comparison group exceeds the eligible group.")
  assertthat::assert_that(!any(exclusions(steps) %in% 1:10),
                          msg = "An exclusion has 10 or fewer physicians.")
  assertthat::assert_that(assertthat::is.string(file_stem),
                          assertthat::is.string(payment_years),
                          assertthat::is.string(drug_name),
                          assertthat::is.string(drug_class),
                          assertthat::is.number(washout_months), washout_months > 0,
                          assertthat::is.number(width_inches),
                          is.null(height_inches) ||
                            assertthat::is.number(height_inches),
                          assertthat::is.number(resolution_dpi),
                          assertthat::is.flag(verbose))
}

#' @noRd
label_newly_paid <- function(steps, payment_years, drug_name) {
  shown <- \(physicians) paste0("n=", scales::comma(physicians))
  if ("first_payment" %in% names(steps)) {
    return(paste0("Newly paid group: followed through\nthe year after the first payment\n",
                  shown(steps[["newly_paid"]])))
  }
  paste0("Newly paid group: entered at the\nfirst ", drug_name,
         " payment,\nin any year from ", payment_years, "\n", shown(steps[["newly_paid"]]))
}

#' @noRd
build_flow_boxes <- function(flow_counts, payment_years, drug_name = "mirabegron",
                             drug_class = "bladder drug", washout_months = 17) {
  steps <- count_steps(flow_counts)
  left_out <- exclusions(steps)
  shown <- \(physicians) paste0("n=", scales::comma(physicians))
  has_first <- "first_payment" %in% names(steps)
  entered_y <- if (has_first) 2.2 else 5
  tibble::tribble(
    ~box, ~x, ~y, ~half_width, ~half_height, ~analyzed, ~drawn, ~label,
    "part_d", 4.6, 13, 2.7, 0.7, FALSE, "visible_part_d" %in% names(steps),
    paste0("Ob-gyns in Medicare\u2019s drug claims files\n",
           "(more than 10 claims for any drug in a year)\n",
           shown(steps["visible_part_d"])),
    "no_bladder_drug", 9.85, 11.65, 2.05, 0.7, FALSE,
    !is.na(left_out[["no_bladder_drug"]]),
    paste0("Excluded: 10 or fewer claims for\neach ", drug_class, " at the start\n",
           shown(left_out[["no_bladder_drug"]])),
    "bladder_drug", 4.6, 10.3, 2.7, 0.7, FALSE, TRUE,
    paste0("Prescribed a ", drug_class, " at the start\n(more than 10 claims in a year)\n",
           shown(steps[["visible_bladder_drug"]])),
    "paid_early", 9.85, 8.95, 2.05, 0.7, FALSE, TRUE,
    paste0("Excluded: had a ", drug_name, "\npayment during the washout\n",
           shown(left_out[["paid_early"]])),
    "eligible", 4.6, 7.6, 2.7, 0.7, FALSE, TRUE,
    paste0("Completed the washout: at least ", washout_months,
           " months\nwith no ", drug_name, " payment on record\n",
           shown(steps[["eligible"]])),
    "first_payment", 2.8, 5.3, 2.7, 0.7, FALSE, has_first,
    paste0("Entered at the first ", drug_name, " payment,\nin any year from ", payment_years, "\n",
           shown(steps["first_payment"])),
    "not_active", 5.65, 3.87, 1.95, 0.45, FALSE, has_first,
    paste0("Excluded: too few Medicare\nclaims in a year needed, ",
           shown(left_out[["not_active"]])),
    "newly_paid", 2.8, entered_y, 2.7, 0.9, TRUE, TRUE,
    label_newly_paid(steps, payment_years, drug_name),
    "comparison", 9.2, entered_y, 2.7, 0.9, TRUE, TRUE,
    paste0("Unpaid group: still no ", drug_name, " payment\n",
           "at the end of the same follow-up\n", shown(steps[["comparison"]]))) |>
    dplyr::filter(.data$drawn)
}

#' @noRd
flow_lines <- function(boxes) {
  middle <- 4.6
  branch_y <- 6.45
  place <- \(name, column) boxes[[column]][boxes$box == name]
  top <- \(name) place(name, "y") + place(name, "half_height")
  bottom <- \(name) place(name, "y") - place(name, "half_height")
  left <- \(name) place(name, "x") - place(name, "half_width")
  lines <- tibble::tribble(
    ~x, ~y, ~xend, ~yend, ~head,
    middle, bottom("bladder_drug"), middle, top("eligible"), TRUE,
    middle, place("paid_early", "y"), left("paid_early"),
    place("paid_early", "y"), TRUE,
    middle, bottom("eligible"), middle, branch_y, FALSE,
    place("newly_paid", "x"), branch_y, place("comparison", "x"), branch_y, FALSE,
    place("comparison", "x"), branch_y, place("comparison", "x"),
    top("comparison"), TRUE)
  if ("part_d" %in% boxes$box) {
    lines <- dplyr::bind_rows(lines, tibble::tribble(
      ~x, ~y, ~xend, ~yend, ~head,
      middle, bottom("part_d"), middle, top("bladder_drug"), TRUE,
      middle, place("no_bladder_drug", "y"), left("no_bladder_drug"),
      place("no_bladder_drug", "y"), TRUE))
  }
  arm <- place("newly_paid", "x")
  if (!"first_payment" %in% boxes$box) {
    return(dplyr::bind_rows(lines, tibble::tibble(
      x = arm, y = branch_y, xend = arm, yend = top("newly_paid"), head = TRUE)))
  }
  dplyr::bind_rows(lines, tibble::tribble(
    ~x, ~y, ~xend, ~yend, ~head,
    arm, branch_y, arm, top("first_payment"), TRUE,
    arm, bottom("first_payment"), arm, top("newly_paid"), TRUE,
    arm, place("not_active", "y"), left("not_active"),
    place("not_active", "y"), TRUE))
}

#' @noRd
page_edges <- function(boxes) {
  c(min(boxes$y - boxes$half_height) - 0.15,
    max(boxes$y + boxes$half_height) + 0.15)
}

#' @noRd
fit_height <- function(boxes, width_inches) {
  round(diff(page_edges(boxes)) * width_inches / 12 * 0.86, 2)
}

#' @noRd
draw_flow <- function(boxes, lines) {
  ink <- "#1a1a1a"
  boxes <- dplyr::mutate(boxes, fill = ifelse(.data$analyzed, "#ececec", "white"))
  ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = dplyr::filter(lines, !.data$head), linewidth = 0.4, color = ink,
      lineend = "square",
      ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend)) +
    ggplot2::geom_segment(
      data = dplyr::filter(lines, .data$head), linewidth = 0.4, color = ink,
      arrow = ggplot2::arrow(length = ggplot2::unit(5, "pt"), type = "closed"),
      ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend)) +
    ggplot2::geom_rect(
      data = boxes, color = ink, linewidth = 0.4,
      ggplot2::aes(xmin = .data$x - .data$half_width,
                   xmax = .data$x + .data$half_width,
                   ymin = .data$y - .data$half_height,
                   ymax = .data$y + .data$half_height, fill = .data$fill)) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(
      data = boxes, size = 2.9, lineheight = 1, color = ink, family = "sans",
      ggplot2::aes(.data$x, .data$y, label = .data$label)) +
    ggplot2::coord_cartesian(xlim = c(0, 12), ylim = page_edges(boxes),
                             expand = FALSE) +
    ggplot2::theme_void()
}
