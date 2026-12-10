# library(tidyverse)
# library(arrow)

encounters <- open_dataset("~/Desktop/DDP/cbp/data/encounters/processed/usbp-encounters-latest.parquet")

knitr::opts_chunk$set(
  dev = "svglite",
  dev.args = list(
    bg = "transparent",
    system_fonts = list(sans = "Arial")
  )
)

theme_minimal_transparent <- function(sz = 13) {
  theme_minimal(base_size = sz) +
    theme(
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.box.background = element_rect(fill = "transparent", color = NA),
      legend.position = "bottom",
      axis.title.y = element_text(color = "grey30", margin = margin(r = 15)),
      axis.title.x = element_text(color = "grey30", margin = margin(t = 15))
    )
}

daily_by_part <- encounters |>
  filter(!is.na(encounter_datetime)) |>
  mutate(event_date = as.Date(encounter_datetime)) |>
  count(event_date, source_dataset, source_file, source_sheet) |>
  collect()

weekly_comparison <- daily_by_part |>
  summarize(n = sum(n), .by = c(event_date, source_dataset)) |>
  mutate(week_start = floor_date(event_date, "week", week_start = 1)) |>
  group_by(source_dataset, week_start) |>
  filter(n() == 7) |>
  summarize(count = sum(n), .groups = "drop") |>
  tidyr::complete(
    source_dataset,
    week_start = seq.Date(min(week_start), max(week_start), by = "week")
  )

source_parts <- daily_by_part |>
  group_by(source_dataset, source_file, source_sheet) |>
  arrange(event_date, .by_group = TRUE) |>
  mutate(run = cumsum(coalesce(event_date != lag(event_date) + 1, TRUE))) |>
  group_by(run, .add = TRUE) |>
  summarize(
    start = min(event_date),
    end = max(event_date) + 1,
    .groups = "drop"
  ) |>
  arrange(start)

part_changes <- source_parts |>
  filter(start == lag(end))

annotation_height <- max(weekly_comparison$count, na.rm = TRUE)
timeline_height <- annotation_height * 1.29
tick_height <- annotation_height * 0.018

weekly_comparison_plot <- ggplot(
  weekly_comparison,
  aes(week_start, count, color = source_dataset)
) +
  geom_line(linewidth = 0.8, na.rm = TRUE) +
  geom_segment(
    data = source_parts,
    aes(x = start, xend = end, color = source_dataset),
    y = timeline_height, yend = timeline_height,
    linewidth = 1.4, inherit.aes = FALSE, show.legend = FALSE
  ) +
  geom_segment(
    data = part_changes,
    aes(x = start, xend = start),
    y = timeline_height - tick_height, yend = timeline_height + tick_height,
    color = "grey25", linewidth = 0.4, inherit.aes = FALSE
  ) +
  annotate(
    "text", x = min(source_parts$start), y = timeline_height + 2.5 * tick_height,
    label = "Source parts (ticks mark changes)", hjust = 0, size = 3
  ) +
  scale_color_manual(
    breaks = c("Encounters", "Apprehensions"),
    labels = c("Encounters", "Apprehensions (Appended)"),
    values = c("Encounters" = "#0072B2", "Apprehensions" = "#D55E00")
  ) +
  scale_x_date(
    breaks = seq.Date(
      from = as.Date("2008-01-01"),
      to = as.Date("2026-01-01"),
      by = "2 years"
    ),
    date_labels = "%Y"
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    x = NULL,
    y = "Weekly record count",
    color = NULL,
    caption = "Source: U.S. Customs and Border Protection data processed by Deportation Data Project."
  ) +
  annotate(
    "segment",
    x = as.Date("2020-03-21"),
    xend = as.Date("2023-05-11"),
    y = annotation_height * 1.08,
    yend = annotation_height * 1.08,
    linewidth = 0.6
  ) +
  annotate(
    "text",
    x = as.Date("2021-10-15"),
    y = annotation_height * 1.13,
    label = "Title 42 in effect",
    size = 3
  ) +
  annotate(
    "segment",
    x = as.Date(c("2020-03-21", "2023-05-11")),
    xend = as.Date(c("2020-03-21", "2023-05-11")),
    y = annotation_height * 1.06,
    yend = annotation_height * 1.10,
    linewidth = 0.6
  ) +
  theme_minimal_transparent() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.35),
    legend.key.width = grid::unit(1.5, "cm")
  )

weekly_comparison_plot
