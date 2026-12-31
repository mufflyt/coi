#' @noRd
definition_versions <- function() {
  c("1. Medicare's specialty in 2013 or 2014",
    "2. Version 1 with nothing from the 2022 list",
    "3. The same specialty in every year",
    "4. Version 1 with payments through 2023")
}

# The plan's estimate and its earlier trend under each definition of an OBGYN.
#' @importFrom dplyr mutate
#' @importFrom purrr list_rbind map
#' @noRd
estimate_definitions <- function(records, later_records, labels, settings,
                                 smallest_subgroup, verbose,
                                 update_years = update_settings(settings)$payment_years) {
  by_specialty <- keep_doctors(records, labels$npi[labels$early])
  versions <- list(
    list(records = by_specialty, payment_years = settings$payment_years),
    list(records = drop_list_traits(by_specialty), payment_years = settings$payment_years),
    list(records = keep_doctors(records, labels$npi[labels$every_year]),
         payment_years = settings$payment_years),
    list(records = keep_doctors(later_records, labels$npi[labels$early]),
         payment_years = update_years))
  purrr::map(seq_along(versions), \(number) {
    version <- versions[[number]]
    version_name <- definition_versions()[number]
    comparisons <- yearly_comparisons(version$payment_years)
    stacks <- list(
      "Difference" = stack_comparisons(version$records, comparisons, settings),
      "Earlier trend" = stack_comparisons(version$records, shift_to_earlier(comparisons),
                                          settings))
    purrr::map(names(stacks), \(kind) estimate_if_enough(
      stacks[[kind]], paste0(version_name, ", ", tolower(kind)), settings, verbose,
      smallest_subgroup) |>
        dplyr::mutate(version = version_name, estimate = kind, analysis = NULL,
                      .before = 1)) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()
}

# How many of the main analysis's doctors Medicare calls OBGYNs, and how many are in
# the study only because of the 2022 list. A part of 1 to 10 hides the other part too.
#' @importFrom dplyr distinct mutate
#' @importFrom purrr list_rbind map2
#' @importFrom tibble tibble
#' @noRd
count_origins <- function(main_stack, labels) {
  doctors <- dplyr::distinct(main_stack, .data$npi, .data$paid, .data$subspecialty) |>
    dplyr::mutate(by_medicare = .data$npi %in% labels$npi[labels$early])
  count_group <- \(rows, group_name) {
    listed_only <- sum(!rows$by_medicare)
    small <- listed_only >= 1 && listed_only <= 10
    tibble::tibble(group = group_name, all_doctors = hide_near_any(nrow(rows), NA_real_),
                   medicare_specialty = hide_near_any(sum(rows$by_medicare), nrow(rows)),
                   list_only = if (small) "1 to 10" else
                     if (sum(rows$by_medicare) %in% 1:10) "hidden, close to another group"
                     else as.character(listed_only))
  }
  sides <- purrr::map2(c(TRUE, FALSE), c("Newly paid", "Comparison"), \(is_paid, side) {
    everyone <- doctors[doctors$paid == is_paid, ]
    urogynecologists <- everyone[everyone$subspecialty == "Urogynecology", ]
    counted <- list(count_group(everyone, side),
                    count_group(urogynecologists, paste0(side, ", urogynecology")))
    # The rest follow by subtraction, so 1 to 10 of them hides the subgroup's split.
    others_listed <- sum(!everyone$by_medicare) - sum(!urogynecologists$by_medicare)
    if (others_listed %in% 1:10) {
      counted[[2]]$medicare_specialty <- "hidden, close to another group"
      counted[[2]]$list_only <- "hidden, close to another group"
    }
    purrr::list_rbind(counted)
  })
  purrr::list_rbind(sides)
}
