# From the repository root with ggswim and ragg installed:
# Rscript -e 'source("paper/figure.R")'
library(ggplot2)
library(ggswim)

lane_order <- c("P04", "P03", "P02", "P01")

intervals <- tibble::tribble(
  ~participant, ~start, ~end, ~status,
  "P01", 0, 2, "Stable disease",
  "P01", 2, 11, "Response",
  "P02", 0, 2, "Stable disease",
  "P02", 2, 7, "Response",
  "P02", 7, 10, "Progression",
  "P03", 0, 3, "Stable disease",
  "P03", 3, 8, "Response",
  "P04", 0, 4, "Stable disease",
  "P04", 4, 6, "Progression"
)

events <- tibble::tribble(
  ~participant, ~month, ~event,
  "P01", 5, "Additional treatment",
  "P02", 4, "Additional treatment",
  "P02", 10, "End of follow-up",
  "P03", 6, "Additional treatment",
  "P04", 6, "End of follow-up"
)

follow_up <- tibble::tribble(
  ~participant, ~last_observed_month, ~arrow_tip,
  "P01", 11, 11.6,
  "P03", 8, 8.6
)

swimmer_plot <- ggplot() +
  geom_swim_lane(
    data = intervals,
    mapping = aes(x = start, xend = end, y = participant, colour = status),
    linewidth = 3.6
  ) +
  geom_swim_arrow(
    data = follow_up,
    mapping = aes(
      x = last_observed_month,
      xend = arrow_tip,
      y = participant,
      arrow = "Ongoing follow-up"
    ),
    linewidth = 0.7,
    arrow_head_length = grid::unit(0.11, "in")
  ) +
  geom_swim_marker(
    data = events,
    mapping = aes(x = month, y = participant, marker = event),
    fontface = "bold",
    vjust = 0.4,
    size = 4.3
  ) +
  scale_colour_manual(
    name = "Disease status",
    values = c(
      "Stable disease" = "#A8CFF0",
      "Response" = "#5BBCA0",
      "Progression" = "#EDAA6A"
    ),
    breaks = c("Stable disease", "Response", "Progression"),
    guide = guide_legend(order = 1)
  ) +
  scale_marker_discrete(
    name = "Event",
    glyphs = c("+", "x"),
    colours = c("#161616", "#161616"),
    limits = c("Additional treatment", "End of follow-up"),
    guide = guide_legend(order = 2)
  ) +
  scale_arrow_discrete(
    name = "Follow-up status",
    limits = "Ongoing follow-up",
    guide = guide_legend(order = 3)
  ) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  scale_y_discrete(limits = lane_order) +
  labs(x = "Months since initial treatment", y = "Participant") +
  theme_ggswim() +
  theme(plot.margin = margin(8, 12, 8, 8))

ggsave(
  "paper/swimmer-plot.png",
  plot = swimmer_plot,
  device = ragg::agg_png,
  width = 6.8,
  height = 3.5,
  dpi = 300,
  bg = "white"
)
