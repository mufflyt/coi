flow_counts <- readr::read_csv(find_table("study_flow.csv"),
                               show_col_types = FALSE)
later_counts <- dplyr::filter(flow_counts, !step %in% c("visible_part_d", "first_payment"))
new_stem <- \() file.path(tempfile("flow_"), "figure_1")
label_of <- \(boxes, name) boxes$label[boxes$box == name]
change_count <- \(counts, which_step, new_count) dplyr::mutate(
  counts, physicians = dplyr::if_else(.data$step == which_step, new_count,
                                      .data$physicians))

testthat::test_that("both files are written, with and without the first steps", {
  for (counts in list(flow_counts, later_counts)) {
    made <- create_flow_diagram(counts, new_stem(), resolution_dpi = 72,
                                verbose = FALSE)
    testthat::expect_true(all(file.size(made$files) > 1000))
    testthat::expect_s3_class(made$figure, "ggplot")
  }
})

testthat::test_that("exclusions are the gaps between the counts", {
  boxes <- build_flow_boxes(flow_counts, "2015 to 2021")
  testthat::expect_match(label_of(boxes, "no_bladder_drug"), "30,192")
  testthat::expect_match(label_of(boxes, "paid_early"), "2,900")
  testthat::expect_match(label_of(boxes, "not_active"), "94")
})

testthat::test_that("a count that was not saved leaves its box out", {
  boxes <- build_flow_boxes(later_counts, "2015 to 2023")
  testthat::expect_false(any(c("part_d", "no_bladder_drug", "first_payment",
                               "not_active") %in% boxes$box))
  testthat::expect_match(label_of(boxes, "newly_paid"), "1,128")
})

testthat::test_that("no two boxes touch and every box is inside the page", {
  for (counts in list(flow_counts, later_counts)) {
    boxes <- build_flow_boxes(counts, "2015 to 2021")
    pairs <- utils::combn(nrow(boxes), 2)
    apart <- purrr::map2_lgl(pairs[1, ], pairs[2, ], \(one, two) {
      abs(boxes$x[one] - boxes$x[two]) >
        boxes$half_width[one] + boxes$half_width[two] ||
        abs(boxes$y[one] - boxes$y[two]) >
          boxes$half_height[one] + boxes$half_height[two]
    })
    testthat::expect_true(all(apart))
    testthat::expect_true(all(boxes$x - boxes$half_width >= 0 &
                                boxes$x + boxes$half_width <= 12))
  }
})

testthat::test_that("the two bottom groups sit side by side at the same size", {
  boxes <- build_flow_boxes(flow_counts, "2015 to 2021")
  bottom_groups <- dplyr::filter(boxes, .data$analyzed)
  testthat::expect_equal(nrow(bottom_groups), 2)
  testthat::expect_length(unique(bottom_groups$y), 1)
  testthat::expect_length(unique(bottom_groups$half_width), 1)
})

testthat::test_that("the two groups may overlap but neither exceeds the eligible", {
  too_many <- change_count(flow_counts, "comparison", 5000)
  testthat::expect_error(create_flow_diagram(too_many, new_stem(),
                                             verbose = FALSE), "eligible")
})

testthat::test_that("hall of shame: bad counts stop with a plain message", {
  testthat::expect_error(create_flow_diagram(as.list(flow_counts), new_stem(),
                                             verbose = FALSE), "data frame")
  testthat::expect_error(
    create_flow_diagram(dplyr::filter(flow_counts, step != "eligible"),
                        new_stem(), verbose = FALSE), "eligible")
  rising <- dplyr::mutate(flow_counts, physicians = rev(physicians))
  testthat::expect_error(create_flow_diagram(rising, new_stem(),
                                             verbose = FALSE), "fall")
  twice <- dplyr::bind_rows(flow_counts, flow_counts[1, ])
  testthat::expect_error(create_flow_diagram(twice, new_stem(),
                                             verbose = FALSE), "once")
  small_gap <- change_count(flow_counts, "newly_paid", 1217)
  testthat::expect_error(create_flow_diagram(small_gap, new_stem(),
                                             verbose = FALSE), "10 or fewer")
})

testthat::test_that("the console shows each file path, or nothing", {
  testthat::expect_message(create_flow_diagram(flow_counts, new_stem(),
                                               resolution_dpi = 72), "Saved")
  testthat::expect_no_message(create_flow_diagram(
    flow_counts, new_stem(), resolution_dpi = 72, verbose = FALSE))
})

testthat::test_that("hall of shame: no box claims to know about unpublished payments", {
  # Payments before August 2013 were never published, so "before 2015" is too much.
  for (counts in list(flow_counts, later_counts)) {
    boxes <- build_flow_boxes(counts, "2015 to 2021")
    testthat::expect_match(label_of(boxes, "eligible"), "on record")
    testthat::expect_false(any(grepl("before", boxes$label)))
  }
})

testthat::test_that("hall of shame: the boxes say how doctors enter, not a list of dates", {
  # Tyler, December 29, 2026: "super confusing, the way that you have the years listed".
  boxes <- build_flow_boxes(flow_counts, "2015 to 2021")
  testthat::expect_match(label_of(boxes, "first_payment"), "any year from 2015 to 2021")
  testthat::expect_match(label_of(boxes, "first_payment"), "Entered")
  testthat::expect_match(label_of(boxes, "eligible"), "washout: at least 17 months")
  testthat::expect_match(label_of(boxes, "paid_early"), "during the washout")
  others <- boxes$label[boxes$box != "first_payment"]
  testthat::expect_false(any(grepl("20[12][0-9]", others)))
})

testthat::test_that("the drug, its class and the washout are printed as given", {
  boxes <- build_flow_boxes(flow_counts, "2016 to 2020", "drug X", "hormone", 12)
  every_label <- paste(boxes$label, collapse = " ")
  testthat::expect_match(every_label, "at least 12 months")
  testthat::expect_match(every_label, "Prescribed a hormone")
  testthat::expect_false(grepl("mirabegron|bladder", every_label))
})
