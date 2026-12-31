# Cuts amounts into quarters. Quarters that share a boundary become one group.
# Labels give the cut points only, never the largest single amount.
#' @noRd
cut_into_quarters <- function(amounts, prefix = "") {
  if (length(amounts) == 0) return(factor(character()))
  cut_points <- unique(stats::quantile(amounts, c(0.25, 0.5, 0.75), names = FALSE))
  cut_points <- cut_points[cut_points < max(amounts)]
  shown <- paste0(prefix, format(round(cut_points, 2), trim = TRUE, drop0trailing = TRUE))
  if (length(cut_points) == 0) return(factor(rep("all the same", length(amounts))))
  group_names <- c(paste("up to", shown[1]),
                   if (length(shown) > 1) paste("more than", utils::head(shown, -1),
                                                "up to", shown[-1]),
                   paste("more than", utils::tail(shown, 1)))
  droplevels(cut(amounts, c(-Inf, cut_points, Inf), labels = group_names))
}
