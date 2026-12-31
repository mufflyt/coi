testthat::test_that("each study's steps are listed in order", {
  testthat::expect_equal(list_study_steps("mirabegron", NULL, FALSE)$step,
                         c("main", paste0("addendum_", 1:8)))
  testthat::expect_equal(list_study_steps("imvexxy", NULL, FALSE)$step,
                         c("checks", "answer"))
  testthat::expect_message(list_study_steps("imvexxy", "checks", TRUE), "1 step")
})
testthat::test_that("every step names a function that the study's code has", {
  study_steps <- rbind(list_study_steps("mirabegron", NULL, FALSE),
                       list_study_steps("imvexxy", NULL, FALSE))
  for (place in seq_len(nrow(study_steps))) {
    code_lines <- unlist(lapply(list.files(file.path(package_path("frozen",
      study_steps$study[place]), "R"), full.names = TRUE), readLines, warn = FALSE))
    testthat::expect_true(any(startsWith(code_lines, paste0(
      study_steps$frozen_function[place], " <- function("))))
  }
})
testthat::test_that("a step brings the one it needs, and a wrong name is refused", {
  testthat::expect_equal(add_needed_steps("mirabegron", "addendum_3")$step,
                         c("main", "addendum_3"))
  testthat::expect_equal(add_needed_steps("imvexxy", "answer")$step,
                         c("checks", "answer"))
  testthat::expect_error(list_study_steps("mirabegron", "addendum_9", FALSE),
                         "No step called addendum_9")
  testthat::expect_error(list_study_steps("estring", NULL, FALSE), "mirabegron")
})
