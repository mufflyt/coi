# Dollar bands from categories.csv of Docs for Dollars, by its rule: more than the
# start, up to the end. Its bands above $100 are joined, because nearly all
# Myrbetriq payments are meals. determine_cat.R, the script that used the file,
# looked for a variable called "top" that it never set, so only its rule is reused.
#' @importFrom readr read_csv
#' @noRd
band_dollars <- function(dollars, bands_path, joined_above = 100) {
  bands <- readr::read_csv(bands_path, show_col_types = FALSE)
  ends <- bands$end[bands$end <= joined_above]
  labels <- c(paste0("$", ends[1], " or less"),
              paste0("more than $", ends[-length(ends)], " to $", ends[-1]),
              paste0("more than $", joined_above))
  cut(dollars, c(-Inf, ends, Inf), labels = labels)
}

#' @noRd
band_payments <- function(n_payments) {
  cut(n_payments, c(-Inf, 1, 2, Inf), labels = c("one", "two", "three or more"))
}

# Joins a group with too few doctors to the one below it, from the top down. The
# lowest takes in the one above it instead. Returns the group for each old name.
#' @noRd
join_small_bands <- function(doses, smallest_subgroup) {
  counts <- table(doses)
  groups <- as.list(names(counts))
  sizes <- as.numeric(counts)
  while (length(groups) > 1 && any(sizes < smallest_subgroup)) {
    small <- max(which(sizes < smallest_subgroup))
    into <- if (small == 1) 1 else small - 1
    groups[[into]] <- c(groups[[into]], groups[[into + 1]])
    sizes[into] <- sizes[into] + sizes[into + 1]
    groups <- groups[-(into + 1)]
    sizes <- sizes[-(into + 1)]
  }
  joined_names <- vapply(groups, paste, character(1), collapse = ", or ")
  factor(rep(joined_names, lengths(groups)), levels = joined_names) |>
    stats::setNames(unlist(groups))
}
