# TidyTuesday 2026 · Week 51 · Reported Treasure Finds (1998 to 2025)
# Dark-mode edition: rising pile of 3D perspective-rendered metallic coins
# and faceted diamonds built purely in R (ggplot2).
# Run from the repository root, week-51/, or week-51/source/.

# Packages ---------------------------------------------------------------

library(tidyverse)
library(ggtext)
library(scales)
library(systemfonts)
library(svglite)
library(ragg)

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

# Data -------------------------------------------------------------------

week_dir <- c("weeks/2026/week-51", ".", "..") |>
  keep(\(d) dir.exists(file.path(d, "data/raw"))) |>
  first()

raw_treasure <- read_csv(
  file.path(week_dir, "data/raw/treasure.csv"),
  show_col_types = FALSE
)

plot_data <- raw_treasure |>
  summarise(total = sum(n), .by = Year) |>
  arrange(Year) |>
  mutate(
    era_group = if_else(Year <= 2008, "early", "recent"),
    coin_type = if_else(Year == 2025, "record", "gold")
  )

# Miscs ------------------------------------------------------------------

font_display <- "GT Alpina"
font_body <- "SF Pro Text"

# Obsidian vault palette
color_bg <- "#0b0d11"
color_panel <- "#0b0d11"
color_card <- "#141821"
color_gap <- "#131720"
color_grid <- "#1f2532"

color_title <- "#ffffff"
color_subtitle <- "#f5f6f8"
color_text <- "#ffffff"
color_axis <- "#eef0f4"
color_caption <- "#e4e7ec"

# Metallic coin tones (side milled edge, top face, specular sheen, inner ring)
pal_side <- c(
  "gold"   = "#8c5b12",
  "covid"  = "#4d5a6b",
  "record" = "#871b2d"
)
pal_side_hi <- c(
  "gold"   = "#c98f24",
  "covid"  = "#7d8fa6",
  "record" = "#c4354c"
)
pal_face <- c(
  "gold"   = "#eab846",
  "covid"  = "#b9c5d4",
  "record" = "#e64e66"
)
pal_rim <- c(
  "gold"   = "#fff0b5",
  "covid"  = "#eef3f8",
  "record" = "#ffb3c0"
)
pal_ring <- c(
  "gold"   = "#a86f18",
  "covid"  = "#66758a",
  "record" = "#9e2136"
)

plots_dir <- file.path(week_dir, "plots")

# Build 3D perspective coin-disc polygons for an organic, rising treasure pile
set.seed(51)
coin_unit <- 50
rx <- 0.46        # Coin horizontal half-width in year units
ry <- 15.0        # Coin top ellipse vertical radius in finds units
thick <- 24.0     # Coin 3D side edge thickness in finds units

# Expand each year into stacked coins with slight organic pile stagger
coins_base <- plot_data |>
  mutate(n_coins = pmax(1L, as.integer(round(total / coin_unit)))) |>
  uncount(n_coins, .id = "coin_idx") |>
  mutate(
    # Subtle organic horizontal wobble so stacks feel like a real hand-piled hoard
    wobble = rnorm(n(), mean = 0.0, sd = 0.052),
    cx = Year + wobble,
    cy = (coin_idx - 1) * coin_unit + 28.0,
    coin_id = paste0(Year, "_", coin_idx)
  ) |>
  arrange(coin_idx, Year)

# Helper to generate polygon vertices for 3D coin side, top face, and inner minted ring
theta_full <- seq(0, 2 * pi, length.out = 28)
theta_bot <- seq(pi, 2 * pi, length.out = 16)
theta_top_arc <- seq(0.15 * pi, 0.85 * pi, length.out = 12)

coin_sides <- coins_base |>
  reframe(
    x = c(cx + rx * cos(theta_bot), rev(cx + rx * cos(theta_bot))),
    y = c(cy - thick + ry * sin(theta_bot), rev(cy + ry * sin(theta_bot))),
    .by = c(coin_id, coin_idx, coin_type, cy)
  )

# Bright vertical metallic reflection strip on the left third of each coin's milled edge
coin_edge_glint <- coins_base |>
  mutate(
    x1 = cx - rx * 0.62,
    x2 = cx - rx * 0.28,
    y1 = cy - thick - ry * 0.72,
    y2 = cy - ry * 0.72
  )

coin_faces <- coins_base |>
  reframe(
    x = cx + rx * cos(theta_full),
    y = cy + ry * sin(theta_full),
    .by = c(coin_id, coin_idx, coin_type, cy)
  )

coin_inner_rings <- coins_base |>
  reframe(
    x = cx + (rx * 0.76) * cos(theta_full),
    y = cy + (ry * 0.74) * sin(theta_full),
    .by = c(coin_id, coin_idx, coin_type, cy)
  )

# Specular crescent shine along the upper rim of each coin face
coin_top_sheen <- coins_base |>
  reframe(
    x = cx + (rx * 0.84) * cos(theta_top_arc),
    y = cy + (ry * 0.84) * sin(theta_top_arc),
    .by = c(coin_id, coin_idx, coin_type, cy)
  )

# Pure-R faceted brilliant-cut diamond builder (aspect-aware for x=years, y=finds)
# Visual aspect of panel is approx (29 years) / (2300 finds) -> 1 year ~ 79 finds
y_per_x <- 78.0

make_diamond <- function(id, cx, cy, r_x, palette = "diamond") {
  r_y <- r_x * y_per_x
  # 6 crisp facets of a brilliant-cut gem
  cols <- switch(
    palette,
    "diamond" = c("#ffffff", "#dff4ff", "#9ad5f5", "#c8ebff", "#5aa8db", "#2d6fa3"),
    "ruby"    = c("#ffd6de", "#ff8da1", "#e63956", "#ff6b85", "#a81d36", "#6b0e20"),
    "emerald" = c("#d4fff2", "#6be0be", "#1fa37e", "#4ac9a3", "#116b52", "#094030")
  )
  # Crown top table, left/right crown facets, left/center/right pavilion facets
  tribble(
    ~facet, ~px,                              ~py,                               ~fill,
    "f1",   c(-0.55, 0.55, 0.35, -0.35),      c(0.22, 0.22, 0.58, 0.58),         cols[1],
    "f2",   c(-1.00, -0.55, -0.35),           c(0.18, 0.22, 0.58),               cols[2],
    "f3",   c(0.55, 1.00, 0.35),              c(0.22, 0.18, 0.58),               cols[4],
    "f4",   c(-1.00, -0.42, 0.00),            c(0.18, 0.22, -1.00),              cols[3],
    "f5",   c(-0.42, 0.42, 0.00),             c(0.22, 0.22, -1.00),              cols[5],
    "f6",   c(0.42, 1.00, 0.00),              c(0.22, 0.18, -1.00),              cols[6]
  ) |>
    unnest(c(px, py)) |>
    mutate(
      gem_id = paste0(id, "_", facet),
      x = cx + px * r_x,
      y = cy + py * r_y
    )
}

# Hero brilliant-cut diamond floating atop the 2025 peak only
diamonds_df <- make_diamond("hero_2025", 2025.0, 1945, 1.05, "diamond")

# 4-point star sparkles around the 2025 hero diamond
make_star <- function(id, cx, cy, r_x) {
  r_y <- r_x * y_per_x
  r_in_x <- r_x * 0.22
  r_in_y <- r_y * 0.22
  tibble(
    star_id = id,
    x = cx + c(0, r_in_x, r_x, r_in_x, 0, -r_in_x, -r_x, -r_in_x),
    y = cy + c(r_y, r_in_y, 0, -r_in_y, -r_y, -r_in_y, 0, r_in_y)
  )
}

sparkles_df <- bind_rows(
  make_star("s1", 2023.75, 2015, 0.36),
  make_star("s2", 2026.25, 1985, 0.28),
  make_star("s3", 2025.00, 2048, 0.24)
)

# Single 3D key coin at top-left to show scale (1 coin = 50 finds)
key_cx <- 1998.4
key_cy <- 1690.0
key_side <- tibble(
  x = c(key_cx + rx * cos(theta_bot), rev(key_cx + rx * cos(theta_bot))),
  y = c(key_cy - thick + ry * sin(theta_bot), rev(key_cy + ry * sin(theta_bot)))
)
key_face <- tibble(
  x = key_cx + rx * cos(theta_full),
  y = key_cy + ry * sin(theta_full)
)
key_ring <- tibble(
  x = key_cx + (rx * 0.76) * cos(theta_full),
  y = key_cy + (ry * 0.74) * sin(theta_full)
)

# Subtle warm golden glow area rising beneath the pile to reinforce the "growing mound" silhouette
glow_ribbon <- plot_data |>
  select(Year, total, era_group)

# Texts ------------------------------------------------------------------

caption_source <- paste0(
  "*Provisional figure. Source: UK DCMS Treasure and Portable Antiquities Statistics via TidyTuesday (2026 Week 51). ",
  "Data for 2009 to 2011 are unavailable. Graphic by Deepali Kank."
)

# Plots ------------------------------------------------------------------

theme_set(
  theme_minimal(base_family = font_body, base_size = 12, paper = color_bg) +
    theme(
      plot.background = element_rect(fill = color_bg, color = NA),
      panel.background = element_rect(fill = color_panel, color = NA),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_textbox_simple(
        family = font_display, face = "bold", size = 22,
        lineheight = 1.12, color = color_title, margin = margin(b = 8)
      ),
      plot.subtitle = element_textbox_simple(
        family = font_body, size = 11.4, lineheight = 1.38,
        color = color_subtitle, margin = margin(b = 18)
      ),
      plot.caption = element_textbox_simple(
        family = font_body, size = 8.6, lineheight = 1.35,
        color = color_caption, margin = margin(t = 16)
      ),
      axis.title = element_text(color = color_text, size = 10.2, face = "bold"),
      axis.text = element_text(color = color_axis, size = 9.4),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(color = color_grid, linewidth = 0.4),
      panel.grid.major.x = element_blank(),
      plot.margin = margin(24, 24, 20, 24)
    )
)

p <- plot_data |>
  ggplot(aes(x = Year, y = total)) +
  # Soft golden aura behind the rising hoard pile
  geom_area(
    data = glow_ribbon,
    aes(x = Year, y = total, group = era_group),
    fill = "#eab846", alpha = 0.08, color = NA
  ) +
  # Dark recessed band for 2009 to 2011 data gap
  annotate(
    "rect",
    xmin = 2008.6, xmax = 2011.4,
    ymin = 0, ymax = 1860,
    fill = color_gap, color = NA
  ) +
  annotate(
    "segment",
    x = c(2008.6, 2011.4), xend = c(2008.6, 2011.4),
    y = 0, yend = 1860,
    linetype = "dotted", color = "#3a4354", linewidth = 0.55
  ) +
  annotate(
    "text",
    x = 2010, y = 1470,
    label = "2009 to 2011\nunavailable",
    family = font_body, size = 8.4, size.unit = "pt",
    fontface = "bold", color = color_axis, lineheight = 1.18
  )

# Draw 3D coins bottom-to-top so each upper coin physically rests on the coin beneath it
for (k in seq_len(max(coins_base$coin_idx))) {
  p <- p +
    geom_polygon(
      data = coin_sides |> filter(coin_idx == k),
      aes(x = x, y = y, group = coin_id, fill = I(pal_side[coin_type])),
      color = "#1f1505", linewidth = 0.16, inherit.aes = FALSE
    ) +
    geom_rect(
      data = coin_edge_glint |> filter(coin_idx == k),
      aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2, fill = I(pal_side_hi[coin_type])),
      alpha = 0.72, color = NA, inherit.aes = FALSE
    ) +
    geom_polygon(
      data = coin_faces |> filter(coin_idx == k),
      aes(x = x, y = y, group = coin_id, fill = I(pal_face[coin_type]), color = I(pal_rim[coin_type])),
      linewidth = 0.26, inherit.aes = FALSE
    ) +
    geom_path(
      data = coin_inner_rings |> filter(coin_idx == k),
      aes(x = x, y = y, group = coin_id, color = I(pal_ring[coin_type])),
      linewidth = 0.22, alpha = 0.78, inherit.aes = FALSE
    ) +
    geom_path(
      data = coin_top_sheen |> filter(coin_idx == k),
      aes(x = x, y = y, group = coin_id),
      color = "#fff8dc", linewidth = 0.35, alpha = 0.65, inherit.aes = FALSE
    )
}

p <- p +
  # Hero brilliant-cut diamond atop 2025 peak
  geom_polygon(
    data = diamonds_df,
    aes(x = x, y = y, group = gem_id, fill = I(fill)),
    color = "#0b0d11", linewidth = 0.22, inherit.aes = FALSE
  ) +
  # 4-point star sparkles around the 2025 diamond
  geom_polygon(
    data = sparkles_df,
    aes(x = x, y = y, group = star_id),
    fill = "#fff8dc", alpha = 0.9, color = NA, inherit.aes = FALSE
  ) +
  # Compact 3D coin scale key (1 disc = 50 finds) in top-left open space
  geom_polygon(
    data = key_side, aes(x = x, y = y),
    fill = pal_side["gold"], color = "#1f1505", linewidth = 0.18, inherit.aes = FALSE
  ) +
  geom_polygon(
    data = key_face, aes(x = x, y = y),
    fill = pal_face["gold"], color = pal_rim["gold"], linewidth = 0.28, inherit.aes = FALSE
  ) +
  geom_path(
    data = key_ring, aes(x = x, y = y),
    color = pal_ring["gold"], linewidth = 0.22, alpha = 0.78, inherit.aes = FALSE
  ) +
  annotate(
    "text",
    x = key_cx + 0.72, y = key_cy - 10, hjust = 0,
    label = "= 50 finds",
    family = font_body, fontface = "bold", size = 9.0, size.unit = "pt",
    color = color_text
  ) +
  # Glowing ruby X mark over 2020 lockdown dip
  annotate(
    "point",
    x = 2020, y = 1135,
    shape = 4, size = 3.8, stroke = 1.5, color = "#ff5c77"
  ) +
  # Starting label
  annotate(
    "text",
    x = 1998, y = 290,
    label = "201",
    family = font_body, fontface = "bold", size = 9.4, size.unit = "pt",
    color = "#f5d073"
  ) +
  # 2003 legal expansion callout
  annotate(
    "curve",
    x = 2002.6, y = 930, xend = 2002.95, yend = 520,
    curvature = 0.22, color = "#e5b64d", linewidth = 0.65,
    arrow = arrow(length = unit(0.14, "cm"), type = "closed")
  ) +
  annotate(
    "label",
    x = 2002.6, y = 1055,
    label = "2003 (+78%)\nTreasure Order widens\nlegal definition",
    family = font_body, size = 8.6, size.unit = "pt", lineheight = 1.22,
    color = color_text, fill = color_card, linewidth = 0.45,
    label.r = unit(0.15, "lines"), label.padding = unit(0.38, "lines")
  ) +
  # 2020 COVID lockdown dip callout
  annotate(
    "curve",
    x = 2016.0, y = 1650, xend = 2019.65, yend = 1185,
    curvature = -0.18, color = "#ff5c77", linewidth = 0.65,
    arrow = arrow(length = unit(0.14, "cm"), type = "closed")
  ) +
  annotate(
    "label",
    x = 2015.8, y = 1720,
    label = "2020 lockdown dip (-18%)\nFinds fell from 1,303 to 1,071\nand stayed flat in 2021",
    family = font_body, size = 8.6, size.unit = "pt", lineheight = 1.22,
    color = color_text, fill = color_card, linewidth = 0.45,
    label.r = unit(0.15, "lines"), label.padding = unit(0.38, "lines")
  ) +
  # 2025 provisional record callout above hero diamond
  annotate(
    "text",
    x = 2025, y = 2115,
    label = "1,779*",
    family = font_display, fontface = "bold", size = 13.0, size.unit = "pt",
    color = "#ff7088"
  ) +
  annotate(
    "text",
    x = 2025, y = 2200,
    label = "2025 record",
    family = font_body, fontface = "bold", size = 8.6, size.unit = "pt",
    color = color_title
  ) +
  scale_x_continuous(
    breaks = c(1998, 2002, 2006, 2012, 2016, 2020, 2025),
    expand = expansion(mult = c(0.03, 0.06))
  ) +
  scale_y_continuous(
    labels = label_comma(),
    breaks = seq(0, 1800, by = 300),
    expand = expansion(mult = c(0.0, 0.05))
  ) +
  coord_cartesian(ylim = c(0, 2260), clip = "off") +
  labs(
    title = "Reported treasure finds grew nearly ninefold since 1998",
    subtitle = paste0(
      "21,821 finds were reported from 1998 to 2025 across England (20,894, 95.8%), ",
      "Wales (865, 4.0%), and Northern Ireland (62, 0.3%)."
    ),
    x = NULL,
    y = "Reported treasure finds",
    caption = caption_source
  ) +
  theme(
    axis.line.x = element_line(color = "#c99a3a", linewidth = 0.65)
  )

ggsave(
  file.path(plots_dir, "01-treasure-boom-coins.png"),
  plot = p, width = 1080, height = 1350, units = "px", dpi = 150, bg = color_bg
)
ggsave(
  file.path(plots_dir, "01-treasure-boom-coins.svg"),
  plot = p, width = 7.2, height = 9.0, units = "in", bg = color_bg
)

message("Saved dark-mode 01-treasure-boom-coins PNG and SVG to ", plots_dir)
