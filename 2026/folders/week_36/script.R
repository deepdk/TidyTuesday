# Packages ---------------------------------------------------------------

library(tidyverse)

# Data -------------------------------------------------------------------

cappuccino_index <- read_csv(
  "../data/raw/cappuccino_index.csv", show_col_types = FALSE
)

# Reproduce the published ratio of sums, not the mean of cafe-level ratios.
index_check <- cafe |>
  summarise(
    calculated_index = 60 * sum(price_gbp) / sum(hourly_wage_gbp),
    cafes = n(),
    .by = country
  ) |>
  left_join(cappuccino_index, by = join_by(country), relationship = "one-to-one")

stopifnot(
  nrow(cafe) == 2594L,
  nrow(index_check) == 87L,
  all(is.finite(cafe$price_gbp) & cafe$price_gbp > 0),
  all(is.finite(cafe$hourly_wage_gbp) & cafe$hourly_wage_gbp > 0),
  all(abs(index_check$calculated_index - index_check$index) < 1e-8),
  all(index_check$cafes == index_check$n)
)

# Miscs ------------------------------------------------------------------

color_paper <- "#F7F0E5"
color_foam <- "#FFFDF7"
color_coffee <- "#995F3D"
color_ink <- "#38251C"
color_muted <- "#786352"
color_rule <- "#CDBCA6"
font_body <- "Avenir Next"
font_title <- "Baskerville"
cup_max <- 180

# Shared ceramic silhouette; coffee still rises on a linear minute scale.
# Extra geometry is needed to clip the fill to the rounded cup base.
cup_body <- tibble(
  y = c(seq(0, cup_max, length.out = 100),
        seq(cup_max, 0, length.out = 100)),
  side = rep(c(-1, 1), each = 100),
  x = 0.46 + side * (0.17 + 0.13 * sqrt(pmin(y / 70, 1)))
)
coffee_fill <- plot_data |>
  reframe(
    y = c(seq(0, index, length.out = 100),
          seq(index, 0, length.out = 100)),
    side = rep(c(-1, 1), each = 100),
    x = 0.46 + side * (0.17 + 0.13 * sqrt(pmin(y / 70, 1))),
    .by = country
  )
handle <- tibble(
  angle = seq(-pi / 2, pi / 2, length.out = 80),
  x = 0.73 + 0.20 * cos(angle),
  y = 105 + 43 * sin(angle)
)
rim <- tibble(
  angle = seq(0, 2 * pi, length.out = 100),
  x = 0.46 + 0.30 * cos(angle),
  y = cup_max + 7 * sin(angle)
)
saucer <- tibble(
  angle = seq(0, 2 * pi, length.out = 100),
  x = 0.46 + 0.39 * cos(angle),
  y = -10 + 8 * sin(angle)
)

# Texts ------------------------------------------------------------------

text_title <- "Working for the Foam"
text_subtitle <- str_c(
  "A small cappuccino costs 17× as much working time in India as in Australia.\n",
  "Barista work per cup: 172 vs 10 minutes, among countries with 10+ café submissions."
)
text_caption <- str_c(
  "READ THE CUPS   Fill height = minutes of work · Full cup = 180 min · Rules = 60 & 120 min\n",
  "Times below cups are minutes:seconds. Read left to right, then down. Lower fill means less work.\n\n",
  "36 countries · 2,451 café submissions · 51 countries with fewer than 10 submissions omitted.\n",
  "Index = 60 × sum(cappuccino prices) / sum(hourly wages), within each country. Tips excluded.\n",
  "Submitted cafés are not representative national samples; the threshold does not guarantee precision.\n\n",
  "SOURCE  James Hoffmann / TidyTuesday, 8 September 2026                                      DESIGN  Deepali Kank"
)

# Plots ------------------------------------------------------------------

# Chart contract: ranked small-multiple bars expressed as rounded cups. Height, not area, encodes time.
# All 36 qualifying countries; identical zero-to-180 scales; exact values and n.
# Coffee/foam palette follows the requested theme. Height, order and text encode
# the comparison without relying on colour. QA: rendered Quarto plus PNG/SVG.
theme_set(
  theme_void(base_family = font_body, base_size = 12) +
    theme(
      plot.background = element_rect(fill = color_paper, colour = NA),
      panel.background = element_rect(fill = color_paper, colour = NA),
      text = element_text(colour = color_ink),
      strip.text = element_text(size = 12, face = "bold", margin = margin(b = 4)),
      panel.spacing.x = unit(12, "pt"),
      panel.spacing.y = unit(15, "pt"),
      plot.title = element_text(family = font_title, size = 46, margin = margin(b = 12)),
      plot.subtitle = element_text(size = 16, lineheight = 1.35, margin = margin(b = 28)),
      plot.caption = element_text(size = 10.5, colour = color_muted, hjust = 0,
                                  lineheight = 1.35, margin = margin(t = 22)),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin = margin(30, 32, 25, 32)
    )
)





# Data -------------------------------------------------------------------
plot_data <- cappuccino_index |>
  filter(n >= 10) |>
  arrange(index) |>
  mutate(country = str_replace_all(country, "\u00a0", " ")) |>
  mutate(cx = 11 + ((row_number() - 1) %% 6) * 15,
         base = 90 - ((row_number() - 1) %/% 6) * 16,
         time_label = str_c(index_as_time, " min"),
         sample_label = str_c("n = ", n, " cafés"))
stopifnot(nrow(plot_data) == 36, all(plot_data$index < 180))

menu_extremes <- bind_rows(
  plot_data |> slice_tail(n = 3) |> arrange(desc(index)) |>
    mutate(sx = 8, sy = -4 - (row_number() - 1) * 4),
  plot_data |> slice_head(n = 3) |>
    mutate(sx = 55, sy = -4 - (row_number() - 1) * 4)
)

# Miscs ------------------------------------------------------------------
menu_paper <- "#F6EEDF"
menu_ink <- "#38271F"
menu_coffee <- "#995F3D"
menu_muted <- "#70563F"
menu_rule <- "#CEBA9E"
menu_foam <- "#FFFDF7"
# Identical rounded silhouettes. Only coffee height changes with the index.
menu_body <- plot_data |>
  reframe(h = c(seq(0, 180, length.out = 100), seq(180, 0, length.out = 100)),
          side = rep(c(-1, 1), each = 100),
          x = cx + side * 13 * (0.17 + 0.13 * sqrt(pmin(h / 70, 1))),
          y = base + h / 22.5, .by = c(country, cx, base))
menu_fill <- plot_data |>
  reframe(h = c(seq(0, index, length.out = 100), seq(index, 0, length.out = 100)),
          side = rep(c(-1, 1), each = 100),
          x = cx + side * 13 * (0.17 + 0.13 * sqrt(pmin(h / 70, 1))),
          y = base + h / 22.5, .by = c(country, cx, base))
menu_handle <- plot_data |>
  reframe(a = seq(-pi / 2, pi / 2, length.out = 80),
          x = cx + 3.51 + 2.6 * cos(a),
          y = base + (105 + 43 * sin(a)) / 22.5, .by = c(country, cx, base))
menu_rim <- plot_data |>
  reframe(a = seq(0, 2 * pi, length.out = 100),
          x = cx + 3.9 * cos(a), y = base + 8 + 0.31 * sin(a),
          .by = c(country, cx, base))
menu_saucer <- plot_data |>
  reframe(a = seq(0, 2 * pi, length.out = 100),
          x = cx + 5.06 * cos(a), y = base - 0.44 + 0.36 * sin(a),
          .by = c(country, cx, base))
menu_guides <- plot_data |>
  reframe(h = c(60, 120), x = cx - 3.7, xend = cx + 3.7,
          y = base + h / 22.5, .by = c(country, cx, base))

# Texts ------------------------------------------------------------------
menu_title <- "Where in the world do you work\nlongest for a cappuccino?"
menu_subtitle <- "One small cup takes 17× as much work in India as in Australia."

# Plots ------------------------------------------------------------------
# All 36 qualifying countries on a common linear fill-height scale; no price/wage
# columns. The rounded outlines are decorative: area does not encode time.
p <- plot_data |>
  ggplot() +
  annotate("rect", xmin = 2, xmax = 98, ymin = -29, ymax = 125,
           fill = NA, colour = menu_rule, linewidth = 0.7) +
  annotate("text", x = 50, y = 121, label = "THE HEADLINE NUMBERS  /  THE CAPPUCCINO INDEX",
           family = font_body, size = 4.2, fontface = "bold", colour = menu_coffee) +
  annotate("text", x = 50, y = 113, label = menu_title,
           family = font_title, size = 10, lineheight = 1.1, colour = menu_ink) +
  annotate("text", x = 50, y = 105, label = menu_subtitle,
           family = font_body, size = 4.5, colour = menu_ink) +
  geom_text(aes(cx, base + 10.5, label = country),
            family = font_title, size = 4.5, colour = menu_ink) +
  geom_polygon(data = menu_saucer, aes(x, y, group = country),
               fill = menu_foam, colour = menu_rule, linewidth = 0.6) +
  geom_path(data = menu_handle, aes(x, y, group = country),
            colour = menu_ink, linewidth = 2.8, lineend = "round") +
  geom_path(data = menu_handle, aes(x, y, group = country),
            colour = menu_foam, linewidth = 1.8, lineend = "round") +
  geom_polygon(data = menu_body, aes(x, y, group = country), fill = menu_foam) +
  geom_polygon(data = menu_fill, aes(x, y, group = country), fill = menu_coffee) +
  geom_segment(data = menu_guides, aes(x, xend = xend, y, yend = y),
               colour = menu_rule, linewidth = 0.4, linetype = "dotted") +
  geom_polygon(data = menu_body, aes(x, y, group = country),
               fill = NA, colour = menu_ink, linewidth = 0.7) +
  geom_segment(aes(x = cx - 3.5, xend = cx - 3.5, y = base + 3.6, yend = base + 6.8),
               colour = menu_foam, alpha = 0.65, linewidth = 0.8, lineend = "round") +
  geom_polygon(data = menu_rim, aes(x, y, group = country),
               fill = menu_foam, colour = menu_ink, linewidth = 0.6) +
  geom_text(aes(cx, base - 2, label = time_label),
            family = font_body, fontface = "bold", size = 4.4, colour = menu_ink) +
  geom_text(aes(cx, base - 3.8, label = sample_label),
            family = font_body, size = 3.5, colour = menu_muted) +
  annotate("segment", x = 8, xend = 92, y = 3, yend = 3,
           colour = menu_rule, linewidth = 0.5) +
  annotate("text", x = c(8, 55), y = 0,
           label = c("MOST WORK · HIGHEST 3", "LEAST WORK · LOWEST 3"),
           hjust = 0, family = font_body, fontface = "bold", size = 4.6, colour = menu_coffee) +
  geom_text(data = menu_extremes, aes(sx, sy, label = country),
            hjust = 0, family = font_title, size = 5.2, colour = menu_ink) +
  geom_text(data = menu_extremes,
            aes(x = sx + 36, y = sy, label = str_c(round(index), " min")),
            hjust = 1, family = font_body, fontface = "bold", size = 4.7, colour = menu_ink) +
  annotate("segment", x = 8, xend = 92, y = -15, yend = -15,
           colour = menu_rule, linewidth = 0.5) +
  annotate("text", x = 50, y = -18,
           label = "Fill height = work time · Full cup = 180 min · Rules = 60 & 120 min · Cup labels = minutes:seconds",
           family = font_body, size = 3.6, colour = menu_ink) +
  annotate("text", x = 50, y = -21,
           label = "36 countries with 10+ cafés · 2,451 submissions · 51 smaller country samples omitted. Tips excluded.",
           family = font_body, size = 3.5, colour = menu_muted) +
  annotate("text", x = 50, y = -24,
           label = "Index = 60 × sum(prices) / sum(hourly wages). Submitted cafés are not representative national samples.",
           family = font_body, size = 3.5, colour = menu_muted) +
  annotate("text", x = 50, y = -27,
           label = "James Hoffmann / TidyTuesday · 8 September 2026  |  Deepali Kank",
           family = font_body, size = 3.5, colour = menu_coffee) +
  coord_cartesian(xlim = c(0, 100), ylim = c(-31, 127), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = menu_paper, colour = NA),
        panel.background = element_rect(fill = menu_paper, colour = NA),
        plot.margin = margin(6, 6, 6, 6))
p
