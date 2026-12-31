# Draws Images/op plus MPUPS.png: how the two data sources are joined.
# Run from the top folder of the repository: Rscript Images/src/draw_data_sources.R
library(ggplot2)

payments <- "#1B7F4B"
prescribing <- "#B4530A"
ink <- "#222222"

sources <- data.frame(
  x = c(2.5, 7.5),
  color = c(payments, prescribing),
  title = c("Open Payments", "Medicare Part D Prescribers"),
  holds = c("What drug and device companies\npay physicians",
            "Which drugs physicians prescribe,\nand how often"),
  example = c("Example: Dr. Alpha received $500 for meals,\n$5,000 for travel and $10,000 for consulting\nfrom Pfizer, the maker of Premarin.",
              "Example: Dr. Alpha prescribes Premarin,\nmade by Pfizer, to 500 patients each year.")
)
year_boxes <- function(years, center) {
  place <- seq_along(years) - 1
  data.frame(year = years, x = center + c(-1.15, 0, 1.15)[place %% 3 + 1],
             y = 2.95 - 0.5 * (place %/% 3))
}
years <- rbind(cbind(year_boxes(2013:2018, 2.5), color = payments),
               cbind(year_boxes(2013:2017, 7.5), color = prescribing))

drawing <- ggplot() +
  geom_tile(aes(x, 4.02, fill = color), sources, width = 4.6, height = 3.86, alpha = 0.09) +
  geom_text(aes(x, 5.65, label = title, color = color), sources, size = 6.2, fontface = "bold") +
  geom_text(aes(x, 5.05, label = holds), sources, size = 4.6, color = ink, lineheight = 1) +
  geom_text(aes(x, 4.05, label = example), sources, size = 3.9, color = ink,
            fontface = "italic", lineheight = 1.05) +
  geom_tile(aes(x, y, fill = color), years, width = 1.05, height = 0.4) +
  geom_text(aes(x, y, label = year), years, color = "white", size = 4.2, fontface = "bold") +
  annotate("text", x = 5, y = 4.15, label = "+", size = 13, color = ink) +
  annotate("segment", x = 5, xend = 5, y = 1.95, yend = 1.45, color = ink, linewidth = 0.9,
           arrow = grid::arrow(length = grid::unit(0.12, "inches"), type = "closed")) +
  annotate("text", x = 5, y = 1.05, size = 4.7, color = ink, lineheight = 1.1,
           label = paste0("Several rounds of matching by first, middle and last name, ZIP code and state\n",
                          "give one table: each OBGYN, the drugs they prescribed, and what each maker paid them.")) +
  annotate("text", x = 5, y = 0.45, size = 3.5, color = "#555555",
           label = "Dr. Alpha is invented.") +
  scale_color_identity() + scale_fill_identity() +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.25, 6.05), expand = FALSE) +
  theme_void() + theme(plot.background = element_rect(fill = "white", color = NA))

ggsave("Images/op plus MPUPS.png", drawing, width = 10, height = 5.8, dpi = 200)
