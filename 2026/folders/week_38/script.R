# Packages ---------------------------------------------------------------
library(tidyverse)

# Data -------------------------------------------------------------------
urban <- read_csv(
  here::here("weeks", "2026", "week-38", "data", "raw", "urban.csv"),
  show_col_types = FALSE
)
city_names <- tribble(
  ~cityCode, ~city,
  "IN_BENGALURU", "Bengaluru",
  "IN_MUMBAI", "Mumbai",
  "IN_PUNE", "Pune",
  "IN_DELHI", "Delhi"
)
plot_data <- city_names |>
  left_join(
    urban |> select(cityCode, year, value = averageShareOfGreenAreaInCityUrbanAreaPct), # nolint
    by = join_by(cityCode), relationship = "one-to-many"
  ) |>
  mutate(city = factor(city, levels = city_names$city)) |>
  arrange(city, year) |>
  mutate(
    baseline = value[year == 1990],
    relative = value / baseline,
    .by = city
  )

stopifnot(
  nrow(plot_data) == 20L,
  !anyDuplicated(plot_data[c("city", "year")]),
  all(sort(unique(plot_data$year)) == c(1990, 2000, 2010, 2020, 2025)),
  sum(is.na(plot_data$value)) == 2L,
  all(plot_data$year[is.na(plot_data$value)] == 2025),
  all(plot_data$baseline > 0),
  all(plot_data$value >= 0 & plot_data$value <= 100, na.rm = TRUE)
)

# Miscs ------------------------------------------------------------------
color_paper <- "#FFFFFF"
color_ink <- "#203A2C"
color_leaf <- "#286044"
color_muted <- "#66756B"
color_ghost <- "#E3E8E3"
color_branch <- "#687465"
color_rule <- "#E5EAE6"
font_body <- "Avenir Next"
font_title <- "Baskerville"
years <- c(1990, 2000, 2010, 2020, 2025)

city_summary <- plot_data |>
  filter(!is.na(value)) |>
  summarise(
    baseline = first(value), latest = last(value), latest_year = last(year),
    capacity = max(200L, round(200 * relative)),
    .by = city
  ) |>
  mutate(
    difference = latest - baseline,
    change_label = str_c(
      if_else(difference >= 0, "+", "−"),
      scales::number(abs(difference), accuracy = 0.1),
      " percentage points since 1990 · latest: ", latest_year
    )
  )

trees <- plot_data |>
  left_join(city_summary |> select(city, capacity),
            by = join_by(city), relationship = "many-to-one") |>
  mutate(
    cx = (match(year, years) - 1) * 2.15,
    active = round(200 * relative),
    value_label = if_else(is.na(value), "Not reported",
                         str_c(scales::number(value, accuracy = 0.1), "%")),
    index_label = if_else(
      year == 1990, "1990 baseline",
      str_c(scales::number(relative * 100, accuracy = 1), "% of 1990 share")
    )
  )

# Fixed leaf positions throughout each city row. One coloured leaf is
# 0.5% of that city's 1990 value; additional capacity accommodates peaks.
slots <- city_summary |>
  reframe(
    slot = seq_len(capacity),
    radius = sqrt((slot - 0.5) / capacity),
    angle = slot * pi * (3 - sqrt(5)),
    lobe = 1 + 0.08 * sin(5 * angle) + 0.05 * cos(3 * angle),
    dx = 0.74 * radius * cos(angle) * lobe,
    dy = 1.30 + 0.80 * radius * sin(angle) * lobe,
    rotation = angle + sin(slot),
    rank = rank(sin(slot * 127.1) * 43758.5453, ties.method = "first"),
    .by = city
  )
centres <- trees |>
  filter(!is.na(value)) |>
  inner_join(slots, by = join_by(city), relationship = "many-to-many") |>
  mutate(lx = cx + dx, ly = dy, present = rank <= active)

leaf_shape <- tibble(
  vertex = seq_len(20),
  position = c(seq(-1, 1, length.out = 10), seq(1, -1, length.out = 10)),
  side = rep(c(1, -1), each = 10),
  u = 0.041 * position, v = side * 0.018 * (1 - position^2)
)
leaves <- crossing(centres, leaf_shape) |>
  mutate(
    x = lx + u * cos(rotation) - v * sin(rotation),
    y = ly + u * sin(rotation) + v * cos(rotation),
    leaf_id = str_c(city, year, slot)
  )
trunks <- trees |>
  filter(!is.na(value)) |>
  reframe(
    x = cx + c(-0.027, 0.027, 0.010, -0.006),
    y = c(0, 0, 1.28, 1.33), .by = c(city, year)
  )
branches <- trees |>
  filter(!is.na(value)) |>
  reframe(
    x = cx, y = c(0.50, 0.64, 0.8, 0.9, 1.03, 1.14),
    xend = cx + c(-0.46, 0.47, -0.43, 0.42, -0.26, 0.25),
    yend = c(0.97, 1.06, 1.35, 1.44, 1.66, 1.78),
    .by = c(city, year)
  )

leaf_checks <- centres |>
  summarise(n = sum(present), .by = c(city, year, active))
stopifnot(
  all(leaf_checks$n == leaf_checks$active),
  nrow(leaf_checks) == 18L,
  all(abs(trees$active / 200 - trees$relative) <= 0.0025, na.rm = TRUE)
)

# Texts ------------------------------------------------------------------
text_title <- "Three cities lose green cover.\nBengaluru’s share grows."
text_subtitle <- paste0(
  "Mumbai’s green share falls after 2000; Pune and Delhi only partly recover after 2010.\n", # nolint
  "Share of urban area that is green (%) · four Indian cities · 1990–2025"
)
text_caption <- paste0(
  "READ THE TREES  Each row uses its own 1990 baseline. More dark-green leaves = a larger green-area share.\n", # nolint
  "One coloured leaf = 0.5% of the baseline; pale leaves mark unused positions. Compare printed green-area percentages across cities.\n", # nolint
  "Equally spaced columns show observation years; 2020–2025 is a five-year interval. Missing values are not zero.\n\n", # nolint
  "Green area includes trees, shrubs and persistent grassland. These are symbolic trees, not tree counts.\n", # nolint
  "UN-Habitat urban boundaries can differ from municipal limits. Changes use unrounded values.\n", # nolint
  "SOURCE  UN-Habitat Urban Indicators Database / TidyTuesday, 22 September 2026", # nolint
  "                         DESIGN  Deepali Kank"
)

# Plots ------------------------------------------------------------------
theme_set(
  theme_void(base_family = font_body, base_size = 12) +
    theme(
      text = element_text(color = color_ink),
      plot.background = element_rect(fill = color_paper, color = NA),
      panel.background = element_rect(fill = color_paper, color = NA),
      strip.text = element_text(
        family = font_title, size = 24, hjust = 0,
        margin = margin(b = 6, t = 12)
      ),
      panel.spacing.y = unit(18, "pt"),
      plot.title = element_text(
        family = font_title, size = 38, lineheight = 1.04,
        margin = margin(b = 14)
      ),
      plot.subtitle = element_text(
        size = 14, color = color_muted, lineheight = 1.35,
        margin = margin(b = 24)
      ),
      plot.caption = element_text(
        size = 10, color = color_muted, hjust = 0, lineheight = 1.35,
        margin = margin(t = 22)
      ),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.margin = margin(26, 30, 24, 30)
    )
)

p <- plot_data |>
  ggplot() +
  geom_segment(
    data = city_summary,
    aes(x = -0.85, xend = 9.45, y = 2.70, yend = 2.70),
    color = color_rule, linewidth = 0.45
  ) +
  geom_text(
    data = city_summary, aes(x = 9.45, y = 2.88, label = change_label),
    hjust = 1, size = 3.7, color = color_ink
  ) +
  geom_text(
    data = trees, aes(x = cx, y = 2.43, label = year),
    size = 4.3, color = color_ink, fontface = "bold"
  ) +
  geom_polygon(
    data = trunks, aes(x, y, group = year), fill = color_branch
  ) +
  geom_segment(
    data = branches, aes(x, y, xend = xend, yend = yend),
    color = color_branch, linewidth = 0.4, lineend = "round"
  ) +
  geom_polygon(
    data = leaves, aes(x, y, group = leaf_id, fill = present),
    color = NA, show.legend = FALSE
  ) +
  geom_text(
    data = trees |> filter(!is.na(value)),
    aes(x = cx, y = -0.24, label = value_label),
    size = 4.8, fontface = "bold", color = color_ink
  ) +
  geom_text(
    data = trees |> filter(!is.na(value)),
    aes(x = cx, y = -0.51, label = index_label),
    size = 3.1, color = color_muted
  ) +
  geom_text(
    data = trees |> filter(is.na(value)),
    aes(x = cx, y = 1.15, label = "Not reported"),
    size = 3.8, color = color_muted
  ) +
  scale_fill_manual(values = c("TRUE" = color_leaf, "FALSE" = color_ghost)) +
  facet_wrap(vars(city), ncol = 1) +
  coord_equal(xlim = c(-0.95, 9.55), ylim = c(-0.65, 3.03), expand = FALSE) +
  labs(title = text_title, subtitle = text_subtitle, caption = text_caption)

p
ggsave(
  here::here("weeks", "2026", "week-38", "plots", "11-indian-cities-green-share-all-years.svg"),
  p, width = 15, height = 19, bg = color_paper
)
ggsave(
  here::here("weeks", "2026", "week-38", "plots", "11-indian-cities-green-share-all-years.png"),
  p, width = 15, height = 19, dpi = 240, bg = color_paper
)
