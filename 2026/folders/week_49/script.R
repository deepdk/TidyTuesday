# TidyTuesday 2026 · Week 49 · U.S. Shelter Lifesaving (Dogs & Cats)
# Run from the repository root, week-49/, or week-49/source/.
# Derived chart data stays in memory; only plots are written to plots/.

# Packages ---------------------------------------------------------------

library(tidyverse)
library(ggtext)
library(scales)
library(systemfonts)
library(svglite)
library(ragg)

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

# Register Font Awesome 6 Free Solid under a clean plain family alias
fa_solid_path <- system_fonts() |>
  filter(family == "Font Awesome 6 Free", style == "Solid") |>
  pull(path) |>
  first()

if (!is.na(fa_solid_path)) {
  register_font(
    name = "FA6Solid",
    plain = fa_solid_path,
    bold = fa_solid_path
  )
}

# Data -------------------------------------------------------------------

week_dir <- c("weeks/2026/week-49", ".", "..") |>
  keep(\(d) dir.exists(file.path(d, "data/raw"))) |>
  first()

raw_shelter <- read_csv(
  file.path(week_dir, "data/raw/shelter_lifesaving.csv"),
  show_col_types = FALSE
)

tier_levels <- c(
  "No-Kill Statewide (0)",
  "Nearly There (<50)",
  "Small Gap (100–1,000)",
  "Moderate Gap (1,200–9,700)",
  "Large Gap (10,500–21,300)",
  "Big Three (36,900–78,800)"
)

state_abbrevs <- tibble(
  state = c(state.name, "District of Columbia"),
  abbr = c(state.abb, "DC")
)

plot_data <- raw_shelter |>
  left_join(state_abbrevs, by = join_by(state)) |>
  mutate(
    share_num = parse_number(share_of_us_gap_pct),
    tier = case_when(
      no_kill_statewide ~ tier_levels[1],
      gap_is_upper_bound ~ tier_levels[2],
      gap <= 1000 ~ tier_levels[3],
      gap < 10000 ~ tier_levels[4],
      gap < 25000 ~ tier_levels[5],
      TRUE ~ tier_levels[6]
    ),
    tier = factor(tier, levels = tier_levels),
    gap_short = case_when(
      no_kill_statewide ~ "0",
      gap_is_upper_bound ~ "<50",
      gap < 1000 ~ as.character(gap),
      gap < 10000 ~ paste0(formatC(gap / 1000, format = "f", digits = 1), "k"),
      TRUE ~ paste0(formatC(gap / 1000, format = "f", digits = 1), "k")
    ),
    gap_label = case_when(
      no_kill_statewide ~ "0 (No-Kill)",
      gap_is_upper_bound ~ "<50",
      TRUE ~ comma(gap)
    )
  ) |>
  arrange(rank)

# U.S. 11x8 tile grid coordinates (50 states + DC)
tile_grid <- tribble(
  ~abbr, ~col, ~row,
  "AK", 1, 1,   "ME", 11, 1,
  "VT", 10, 2,  "NH", 11, 2,
  "WA", 1, 3,   "ID", 2, 3,   "MT", 3, 3,   "ND", 4, 3,   "MN", 5, 3,   "WI", 6, 3,   "MI", 8, 3,   "NY", 9, 3,   "MA", 10, 3,  "RI", 11, 3,
  "OR", 1, 4,   "NV", 2, 4,   "WY", 3, 4,   "SD", 4, 4,   "IA", 5, 4,   "IL", 6, 4,   "IN", 7, 4,   "OH", 8, 4,   "PA", 9, 4,   "NJ", 10, 4,  "CT", 11, 4,
  "CA", 1, 5,   "UT", 2, 5,   "CO", 3, 5,   "NE", 4, 5,   "MO", 5, 5,   "KY", 6, 5,   "WV", 7, 5,   "VA", 8, 5,   "MD", 9, 5,   "DE", 10, 5,  "DC", 11, 5,
  "AZ", 2, 6,   "NM", 3, 6,   "KS", 4, 6,   "AR", 5, 6,   "TN", 6, 6,   "NC", 7, 6,   "SC", 8, 6,
  "OK", 4, 7,   "LA", 5, 7,   "MS", 6, 7,   "AL", 7, 7,   "GA", 8, 7,
  "HI", 1, 8,   "TX", 4, 8,   "FL", 8, 8
)

# Miscs ------------------------------------------------------------------

font_display <- "GT Alpina"
font_body <- "Avenir Next"
font_map_body <- "SF Pro Rounded"
font_icon <- "FA6Solid"

icon_paw <- "\uf1b0"
icon_dog <- "\uf6d3"
icon_cat <- "\uf6be"
icon_heart <- "\uf004"

color_bg <- "#ffffff"
color_ink <- "#11161d"
color_subtitle_dark <- "#1d242d"
color_caption_dark <- "#2f3742"
color_muted <- "#5c6672"
color_soft_text <- "#8a94a0"
color_grid <- "#eaeef2"
color_card_bg <- "#f8fafb"
color_card_border <- "#dfe6ec"

palette_tiers <- c(
  "No-Kill Statewide (0)" = "#1b7f68",
  "Nearly There (<50)" = "#4ea58e",
  "Small Gap (100–1,000)" = "#89b8a8",
  "Moderate Gap (1,200–9,700)" = "#dfa23a",
  "Large Gap (10,500–21,300)" = "#cf5c36",
  "Big Three (36,900–78,800)" = "#8e2038"
)

palette_tile_fill <- c(
  "No-Kill Statewide (0)" = "#eaf6f2",
  "Nearly There (<50)" = "#eff8f5",
  "Small Gap (100–1,000)" = "#f4f8f7",
  "Moderate Gap (1,200–9,700)" = "#fdf7ea",
  "Large Gap (10,500–21,300)" = "#fcf0ec",
  "Big Three (36,900–78,800)" = "#f9eaee"
)

palette_tile_border <- c(
  "No-Kill Statewide (0)" = "#8acbb8",
  "Nearly There (<50)" = "#b8ddd1",
  "Small Gap (100–1,000)" = "#d5e5df",
  "Moderate Gap (1,200–9,700)" = "#efd298",
  "Large Gap (10,500–21,300)" = "#eab3a0",
  "Big Three (36,900–78,800)" = "#d89aa8"
)

save_plot <- function(plot, slug) {
  out_dir <- file.path(week_dir, "plots")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  ggsave(
    filename = file.path(out_dir, paste0(slug, ".png")),
    plot = plot,
    width = 1080,
    height = 1350,
    units = "px",
    dpi = 150,
    bg = color_bg,
    device = ragg::agg_png
  )
  ggsave(
    filename = file.path(out_dir, paste0(slug, ".svg")),
    plot = plot,
    width = 7.2,
    height = 9.0,
    units = "in",
    bg = color_bg,
    device = svglite::svglite
  )
}

# Texts ------------------------------------------------------------------

pet_eyebrow <- paste0(
  "<span style='font-family:FA6Solid; color:#1b7f68;'>&#xf6d3;</span>",
  "<span style='color:#ffffff;'>.</span>",
  "<span style='font-family:FA6Solid; color:#8e2038;'>&#xf6be;</span>",
  "<span style='color:#ffffff;'>..</span>",
  "TIDYTUESDAY 2026 · WEEK 49  |  U.S. SHELTER LIFESAVING"
)

caption_text <- paste0(
  "<span style='font-family:FA6Solid; color:#8a94a0;'>&#xf1b0;</span> ",
  "Source: Best Friends Animal Society 2025 state rankings, compiled by Moe Kahok (Wagopedia) via TidyTuesday · ",
  "No-kill threshold = 90% save rate for dogs & cats"
)

# Plots ------------------------------------------------------------------

theme_set(
  theme_minimal(base_family = font_body, base_size = 11) +
    theme(
      plot.background = element_rect(fill = color_bg, colour = NA),
      panel.background = element_rect(fill = color_bg, colour = NA),
      text = element_text(colour = color_ink),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_textbox_simple(
        family = font_display,
        face = "bold",
        size = 22,
        lineheight = 1.12,
        colour = color_ink,
        margin = margin(t = 4, b = 8)
      ),
      plot.subtitle = element_textbox_simple(
        family = font_body,
        size = 10.8,
        lineheight = 1.38,
        colour = color_muted,
        margin = margin(b = 14)
      ),
      plot.caption = element_textbox_simple(
        family = font_body,
        size = 8.0,
        lineheight = 1.3,
        colour = color_soft_text,
        margin = margin(t = 12)
      ),
      plot.margin = margin(t = 22, r = 24, b = 18, l = 24)
    )
)

# ========================================================================
# CHART 1: Paw Prints Across America (U.S. Tile Grid Map)
# ========================================================================

map_data <- plot_data |>
  inner_join(tile_grid, by = join_by(abbr)) |>
  mutate(
    y_pos = 9 - row,
    glyph = if_else(no_kill_statewide, icon_heart, icon_paw),
    glyph_size = case_when(
      no_kill_statewide ~ 12.5,
      gap_is_upper_bound ~ 9.5,
      gap <= 1000 ~ 11.0,
      gap < 10000 ~ 13.0,
      gap < 25000 ~ 15.2,
      TRUE ~ 17.2
    ),
    text_col = if_else(tier == "Big Three (36,900–78,800)", "#5c1022", color_ink)
  )

legend_tiers <- tibble(
  tier = factor(tier_levels, levels = tier_levels),
  x = c(1.0, 2.85, 4.75, 6.8, 8.95, 11.0),
  y = rep(9.35, 6),
  short_label = c(
    "Reached 90%\n(0)",
    "Nearly\n(<50)",
    "Small\n(100-1k)",
    "Moderate\n(1.2k-9.7k)",
    "Large\n(10.5k-21.3k)",
    "Big Three\n(36.9k-78.8k)"
  ),
  glyph = c(icon_heart, rep(icon_paw, 5)),
  gsize = c(11.5, 9.5, 11.0, 13.0, 15.0, 17.5)
)

# Bottom highlight strip cards in coordinate space
cards_c1 <- tibble(
  xmin = c(0.55, 4.2, 7.85),
  xmax = c(3.95, 7.6, 11.45),
  ymin = rep(-0.55, 3),
  ymax = rep(0.45, 3),
  fill = c("#eaf6f2", "#eff8f5", "#f9eaee"),
  border = c("#8acbb8", "#b8ddd1", "#d89aa8"),
  icon = c(icon_heart, icon_paw, icon_paw),
  icon_col = c("#125d4c", "#2d7a66", "#7a162d"),
  heading = c("4 STATES REACHED 90%", "4 WITHIN <50 PETS", "THE BIG THREE: 42.9%"),
  body = c(
    "All four (DE, NH, RI, VT) are in\nthe Northeast and reached 90%.",
    "ID, MT, ND, and WY need\nfewer than 50 pets each.",
    "TX (78.8k), CA (54.4k), and\nNC (36.9k) total 170,100 pets."
  )
)

map_caption <- paste0(
  "<span style='font-family:FA6Solid; color:#2f3742;'>&#xf1b0;</span> ",
  "Source: Best Friends Animal Society 2025 state rankings, compiled by Moe Kahok (Wagopedia) for TidyTuesday. ",
  "Graphic: Deepali Kank."
)

p1 <- map_data |>
  ggplot(aes(x = col, y = y_pos)) +
  # Inline legend bar across top of map
  geom_text(
    data = legend_tiers,
    aes(x = x, y = y + 0.16, label = glyph, colour = tier),
    family = font_icon,
    size = legend_tiers$gsize,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  geom_text(
    data = legend_tiers,
    aes(x = x, y = y - 0.34, label = short_label),
    family = font_map_body,
    fontface = "bold",
    size = 7.8,
    size.unit = "pt",
    lineheight = 1.08,
    colour = color_ink
  ) +
  # Soft rounded-look state tiles
  geom_tile(
    aes(fill = tier, colour = tier),
    width = 0.88,
    height = 0.88,
    linewidth = 0.45,
    show.legend = FALSE
  ) +
  # State abbreviation at top-left of tile
  geom_text(
    aes(x = col - 0.36, y = y_pos + 0.36, label = abbr, colour = text_col),
    family = font_map_body,
    fontface = "bold",
    size = 8.0,
    size.unit = "pt",
    hjust = 0,
    vjust = 1,
    show.legend = FALSE,
    inherit.aes = FALSE
  ) +
  # Centered paw print / heart icon scaled by gap tier
  geom_text(
    aes(y = y_pos - 0.01, label = glyph, colour = tier),
    family = font_icon,
    size = map_data$glyph_size,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  # Gap count at bottom of tile
  geom_text(
    aes(y = y_pos - 0.35, label = gap_short, colour = text_col),
    family = font_map_body,
    fontface = "bold",
    size = 7.1,
    size.unit = "pt",
    vjust = 0.5,
    show.legend = FALSE
  ) +
  # Bottom regional summary cards
  geom_rect(
    data = cards_c1,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = cards_c1$fill,
    colour = cards_c1$border,
    linewidth = 0.45,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = cards_c1,
    aes(x = xmin + 0.28, y = ymax - 0.24, label = icon),
    family = font_icon,
    colour = cards_c1$icon_col,
    size = 11.2,
    size.unit = "pt",
    hjust = 0,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = cards_c1,
    aes(x = xmin + 0.62, y = ymax - 0.24, label = heading),
    family = font_map_body,
    fontface = "bold",
    colour = cards_c1$icon_col,
    size = 8.1,
    size.unit = "pt",
    hjust = 0,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = cards_c1,
    aes(x = xmin + 0.28, y = ymin + 0.33, label = body),
    family = font_map_body,
    colour = color_ink,
    size = 7.9,
    size.unit = "pt",
    lineheight = 1.22,
    hjust = 0,
    vjust = 0.5,
    inherit.aes = FALSE
  ) +
  scale_fill_manual(values = palette_tile_fill) +
  scale_colour_manual(
    values = c(
      palette_tiers,
      "#5c1022" = "#5c1022",
      "#11161d" = "#11161d"
    )
  ) +
  coord_fixed(
    ratio = 1.02,
    xlim = c(0.4, 11.6),
    ylim = c(-0.7, 9.75),
    clip = "off"
  ) +
  labs(
    title = "Four States Reached a 90% Save Rate, While the South Faces the Largest Shelter Gap",
    subtitle = paste0(
      "Based on Best Friends Animal Society 2025 state rankings (compiled by Wagopedia), this map shows how many ",
      "more dogs and cats shelters in each state must save for every shelter to reach a 90% save rate. ",
      "Each paw print scales with that gap, while the four states that already ",
      "<span style='color:#125d4c; font-weight:700;'>reached 90%</span> carry an emerald heart."
    ),
    caption = map_caption
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = color_bg, colour = NA),
    panel.background = element_rect(fill = color_bg, colour = NA),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_textbox_simple(
      family = font_display,
      face = "bold",
      size = 21.0,
      lineheight = 1.15,
      colour = color_ink,
      margin = margin(t = 2, b = 10)
    ),
    plot.subtitle = element_textbox_simple(
      family = font_map_body,
      size = 10.6,
      lineheight = 1.38,
      colour = color_subtitle_dark,
      margin = margin(t = 4, b = 10)
    ),
    plot.caption = element_textbox_simple(
      family = font_map_body,
      size = 8.2,
      lineheight = 1.32,
      colour = color_caption_dark,
      margin = margin(t = 10)
    ),
    plot.margin = margin(t = 22, r = 20, b = 18, l = 20)
  )

save_plot(p1, "01-paw-prints-across-america")

# ========================================================================
# CHART 2: 198 Paw Prints (Isotype Concentration Waffle — 1 Paw = 2,000 Pets)
# ========================================================================

# 198 paws * 2,000 pets = 396,000 (actual total = 395,200)
waffle_groups <- tribble(
  ~group, ~paws, ~pets, ~share_lbl, ~col_hex,
  "Texas", 39L, 78800L, "19.9%", "#8e2038",
  "California", 27L, 54400L, "13.7%", "#c94d34",
  "North Carolina", 19L, 36900L, "9.3%", "#df7c33",
  "Alabama, Florida & Georgia", 31L, 61100L, "15.5%", "#e2ad3b",
  "Next 10 states (LA to NY*)", 47L, 93900L, "23.8%", "#548692",
  "Other 35 states & D.C.", 35L, 70100L, "17.7%", "#a6c5bc"
)

# Check exact next 10 states label
next_10_names <- plot_data |>
  arrange(desc(gap)) |>
  slice(7:16) |>
  pull(abbr)
next_10_label <- paste0("Next 10 states (", next_10_names[1], " to ", next_10_names[10], ")")

waffle_groups <- waffle_groups |>
  mutate(
    group = if_else(str_starts(group, "Next 10"), next_10_label, group),
    group = factor(group, levels = group)
  )

n_cols <- 11L
n_rows <- 18L

waffle_cells <- waffle_groups |>
  uncount(paws) |>
  mutate(
    idx = row_number(),
    col = ((idx - 1L) %% n_cols) + 1L,
    row = n_rows - ((idx - 1L) %/% n_cols)
  )

# Compute bracket y-spans for right-side direct annotations
waffle_ann <- waffle_cells |>
  summarise(
    y_top = max(row),
    y_bot = min(row),
    y_mid = (max(row) + min(row)) / 2,
    .by = c(group, pets, share_lbl, col_hex)
  ) |>
  mutate(
    # Gently adjust y_mid if two adjacent brackets are close
    y_text = case_when(
      group == "Texas" ~ 16.5,
      group == "California" ~ 13.5,
      group == "North Carolina" ~ 11.2,
      group == "Alabama, Florida & Georgia" ~ 8.9,
      str_starts(as.character(group), "Next 10") ~ 5.5,
      TRUE ~ 2.0
    ),
    label_main = as.character(group),
    label_sub = paste0(comma(pets), " pets · ", share_lbl, " of U.S. gap")
  )

palette_waffle <- setNames(waffle_groups$col_hex, waffle_groups$group)

p2 <- waffle_cells |>
  ggplot(aes(x = col, y = row)) +
  # 198 crisp paw prints
  geom_text(
    aes(colour = group),
    label = icon_paw,
    family = font_icon,
    size = 15.5,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  # Subtle right-side bracket stems
  geom_segment(
    data = waffle_ann,
    aes(x = 11.75, xend = 11.75, y = y_bot - 0.25, yend = y_top + 0.25, colour = group),
    linewidth = 1.35,
    lineend = "round",
    show.legend = FALSE,
    inherit.aes = FALSE
  ) +
  # Direct group labels
  geom_text(
    data = waffle_ann,
    aes(x = 12.15, y = y_text + 0.24, label = label_main, colour = group),
    family = font_body,
    fontface = "bold",
    size = 10.2,
    size.unit = "pt",
    hjust = 0,
    show.legend = FALSE,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = waffle_ann,
    aes(x = 12.15, y = y_text - 0.30, label = label_sub),
    family = font_body,
    colour = color_muted,
    size = 8.6,
    size.unit = "pt",
    hjust = 0,
    inherit.aes = FALSE
  ) +
  # Top-left key strip: 1 paw = 2,000 dogs & cats
  annotate(
    "rect",
    xmin = 0.45, xmax = 17.6, ymin = 18.85, ymax = 19.75,
    fill = color_card_bg, colour = color_card_border, linewidth = 0.4
  ) +
  annotate(
    "text",
    x = 0.95, y = 19.3,
    label = icon_paw,
    family = font_icon,
    colour = color_ink,
    size = 11.5,
    size.unit = "pt"
  ) +
  annotate(
    "text",
    x = 1.5, y = 19.3,
    label = "= 2,000 dogs & cats to save   ·   198 paw prints = ~395,200 pets nationwide",
    family = font_body,
    fontface = "bold",
    colour = color_ink,
    size = 8.4,
    size.unit = "pt",
    hjust = 0
  ) +
  # Bottom emerald honor banner for the 4 No-Kill states (0 paws needed)
  annotate(
    "rect",
    xmin = 0.45, xmax = 17.6, ymin = -0.95, ymax = 0.18,
    fill = "#eaf6f2", colour = "#8acbb8", linewidth = 0.45
  ) +
  annotate(
    "text",
    x = 0.98, y = -0.38,
    label = icon_heart,
    family = font_icon,
    colour = "#1b7f68",
    size = 12.0,
    size.unit = "pt"
  ) +
  annotate(
    "text",
    x = 1.55, y = -0.38,
    label = "ZERO PAWS NEEDED:  Delaware, New Hampshire, Rhode Island & Vermont\nall achieved 90%+ no-kill statewide in 2025.",
    family = font_body,
    fontface = "bold",
    colour = "#145f4e",
    size = 8.2,
    size.unit = "pt",
    lineheight = 1.25,
    hjust = 0
  ) +
  scale_colour_manual(values = palette_waffle) +
  coord_fixed(
    ratio = 0.98,
    xlim = c(0.3, 17.8),
    ylim = c(-1.05, 19.95),
    clip = "off"
  ) +
  labs(
    title = paste0(
      "<span style='font-family:\"Avenir Next\"; font-size:8.5pt; color:#5c6672; font-weight:600; letter-spacing:1.2px;'>",
      pet_eyebrow,
      "</span><br>",
      "Three States Hold 43% of America's Shelter Gap"
    ),
    subtitle = paste0(
      "Every paw print stands for 2,000 dogs and cats shelters must still save to reach a 90% save rate. ",
      "<span style='color:#8e2038; font-weight:700;'>Texas</span>, ",
      "<span style='color:#c94d34; font-weight:700;'>California</span>, and ",
      "<span style='color:#df7c33; font-weight:700;'>North Carolina</span> alone account for 85 of the 198 paw prints — ",
      "and adding Alabama, Florida, and Georgia crosses 58%."
    ),
    caption = caption_text
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = color_bg, colour = NA),
    panel.background = element_rect(fill = color_bg, colour = NA),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_textbox_simple(
      family = font_display,
      face = "bold",
      size = 21.5,
      lineheight = 1.15,
      colour = color_ink,
      margin = margin(t = 2, b = 12)
    ),
    plot.subtitle = element_textbox_simple(
      family = font_body,
      size = 10.6,
      lineheight = 1.38,
      colour = color_muted,
      margin = margin(t = 8, b = 10)
    ),
    plot.caption = element_textbox_simple(
      family = font_body,
      size = 7.9,
      lineheight = 1.3,
      colour = color_soft_text,
      margin = margin(t = 10)
    ),
    plot.margin = margin(t = 22, r = 22, b = 18, l = 22)
  )

save_plot(p2, "02-two-hundred-paw-prints")

# ========================================================================
# CHART 3: The Steep Climb to a No-Kill Nation (All 51 Jurisdictions)
# ========================================================================

rank_data <- plot_data |>
  mutate(
    state_ord = fct_reorder(state, -rank),
    y_idx = 52 - rank,
    is_major = gap >= 10000,
    end_glyph = case_when(
      no_kill_statewide ~ icon_heart,
      is_major ~ icon_paw,
      TRUE ~ NA_character_
    ),
    right_label = case_when(
      rank == 1 ~ "0 · No-Kill Statewide",
      rank %in% c(2, 3, 4) ~ "0",
      rank == 5 ~ "<50 pets",
      rank %in% c(15, 25, 30, 35, 40) ~ comma(gap),
      gap >= 10500 ~ paste0(comma(gap), "  (", share_of_us_gap_pct, "%)"),
      TRUE ~ NA_character_
    )
  )

p3 <- rank_data |>
  ggplot(aes(x = gap, y = y_idx)) +
  # Subtle vertical reference gridlines
  geom_vline(
    xintercept = c(0, 20000, 40000, 60000, 80000),
    colour = color_grid,
    linewidth = 0.45
  ) +
  # Lollipop stems
  geom_segment(
    aes(x = 0, xend = gap, y = y_idx, yend = y_idx, colour = tier),
    linewidth = 1.15,
    lineend = "round",
    show.legend = FALSE
  ) +
  # Standard small dot for states under 10,000 (excluding no-kill)
  geom_point(
    data = rank_data |> filter(!no_kill_statewide, !is_major),
    aes(colour = tier),
    size = 1.85,
    show.legend = FALSE
  ) +
  # Emerald heart for the 4 No-Kill states
  geom_text(
    data = rank_data |> filter(no_kill_statewide),
    aes(x = 0, label = icon_heart, colour = tier),
    family = font_icon,
    size = 9.0,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  # Crisp paw print tip for all 11 states with gap >= 10,000
  geom_text(
    data = rank_data |> filter(is_major, gap < 30000),
    aes(x = gap, label = icon_paw, colour = tier),
    family = font_icon,
    size = 8.6,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  geom_text(
    data = rank_data |> filter(gap >= 30000),
    aes(x = gap, label = icon_paw, colour = tier),
    family = font_icon,
    size = 10.8,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  # Direct value annotations
  geom_text(
    data = rank_data |> filter(!is.na(right_label)),
    aes(
      x = if_else(is_major, gap + 2200, gap + 1500),
      label = right_label,
      colour = if_else(tier == "Big Three (36,900–78,800)", "#72162b", color_muted),
      fontface = if_else(gap >= 19800 | rank == 1, "bold", "plain")
    ),
    family = font_body,
    size = 7.6,
    size.unit = "pt",
    hjust = 0,
    show.legend = FALSE
  ) +
  # Floating Callout Card 1: No-Kill & Nearly There (in upper-right open space)
  annotate(
    "rect",
    xmin = 33000, xmax = 95500, ymin = 36.2, ymax = 50.2,
    fill = "#f3faf7", colour = "#9bd2c1", linewidth = 0.5
  ) +
  annotate(
    "text",
    x = 35800, y = 47.6,
    label = paste0(icon_dog, "   ", icon_cat),
    family = font_icon,
    colour = "#1b7f68",
    size = 13.5,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 35800, y = 44.3,
    label = "Leading the Way to No-Kill",
    family = font_display,
    fontface = "bold",
    colour = "#145f4e",
    size = 12.2,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 35800, y = 39.8,
    label = paste0(
      "4 states — Delaware, New Hampshire,\n",
      "Rhode Island & Vermont — reached 90%\n",
      "no-kill statewide. Four Mountain/Plains\n",
      "states (ID, MT, ND, WY) are within <50 pets."
    ),
    family = font_body,
    colour = color_ink,
    size = 8.4,
    size.unit = "pt",
    lineheight = 1.32,
    hjust = 0
  ) +
  # Floating Callout Card 2: The Texas Cliff (mid-right open space)
  annotate(
    "rect",
    xmin = 33000, xmax = 95500, ymin = 19.2, ymax = 32.8,
    fill = "#fdf2f4", colour = "#dba3b0", linewidth = 0.5
  ) +
  annotate(
    "text",
    x = 35800, y = 30.2,
    label = icon_paw,
    family = font_icon,
    colour = "#8e2038",
    size = 13.5,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 40800, y = 30.2,
    label = "THE EXPONENTIAL CLIFF",
    family = font_body,
    fontface = "bold",
    colour = "#8e2038",
    size = 8.5,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 35800, y = 26.8,
    label = "Texas alone surpasses 36 states + D.C.",
    family = font_display,
    fontface = "bold",
    colour = "#72162b",
    size = 11.4,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 35800, y = 22.6,
    label = paste0(
      "Ranks #1 through #36 (DE to IN) add up\n",
      "to 70,500 pets combined. Texas (#51)\n",
      "needs 78,800 — nearly 1 in 5 U.S. pets."
    ),
    family = font_body,
    colour = color_ink,
    size = 8.4,
    size.unit = "pt",
    lineheight = 1.32,
    hjust = 0
  ) +
  # Curved pointer from Texas Cliff card down toward Texas
  annotate(
    "curve",
    x = 76000, y = 19.0, xend = 78800, yend = 2.6,
    curvature = -0.18,
    colour = "#8e2038",
    linewidth = 0.65,
    arrow = arrow(length = unit(0.14, "inches"), type = "closed")
  ) +
  scale_colour_manual(
    values = c(
      palette_tiers,
      "#72162b" = "#72162b",
      "#5c6672" = "#5c6672"
    )
  ) +
  scale_y_continuous(
    breaks = rank_data$y_idx,
    labels = paste0(sprintf("%02d", rank_data$rank), "  ", rank_data$state),
    expand = expansion(add = c(1.0, 1.0))
  ) +
  scale_x_continuous(
    breaks = c(0, 20000, 40000, 60000, 80000),
    labels = c("0", "20k", "40k", "60k", "80k"),
    limits = c(-1000, 104000),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(
    title = paste0(
      "<span style='font-family:\"Avenir Next\"; font-size:8.5pt; color:#5c6672; font-weight:600; letter-spacing:1.2px;'>",
      pet_eyebrow,
      "</span><br>",
      "From Zero to 78,800: The Steep Climb to a No-Kill Nation"
    ),
    subtitle = paste0(
      "All 50 states and D.C. ranked by additional dogs and cats needed to reach a 90% save rate in 2025. ",
      "The first 30 jurisdictions stay under 4,000 pets — before the curve turns sharply upward."
    ),
    x = "Additional dogs & cats to save to reach 90% save rate",
    y = NULL,
    caption = caption_text
  ) +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_text(
      family = font_body,
      size = 7.3,
      colour = color_ink,
      hjust = 1,
      margin = margin(r = 5)
    ),
    axis.text.x = element_text(
      family = font_body,
      size = 8.6,
      colour = color_muted,
      margin = margin(t = 5)
    ),
    axis.title.x = element_text(
      family = font_body,
      size = 8.8,
      colour = color_muted,
      margin = margin(t = 8)
    ),
    plot.margin = margin(t = 22, r = 20, b = 18, l = 18)
  )

save_plot(p3, "03-the-steep-climb-to-no-kill")

# ========================================================================
# CHART 4: How Close Is 90%? (Published Statewide Save Rates Spotlight)
# ========================================================================

rates_data <- plot_data |>
  filter(!is.na(save_rate)) |>
  mutate(
    rate_num = case_when(
      state == "New York" ~ 89.0,
      state == "Florida" ~ 85.0,
      state == "California" ~ 80.5,
      state == "Georgia" ~ 79.8,
      state == "Texas" ~ 77.0
    ),
    rate_display = case_when(
      state == "California" ~ "Just over 80%",
      TRUE ~ save_rate
    ),
    pts_to_90 = 90.0 - rate_num,
    pts_label = case_when(
      state == "California" ~ "<10 pts to go",
      pts_to_90 == 1 ~ "1 pt to go",
      pts_to_90 %% 1 == 0 ~ sprintf("%.0f pts to go", pts_to_90),
      TRUE ~ sprintf("%.1f pts to go", pts_to_90)
    ),
    y_lane = c(5.3, 3.0, 4.15, 1.9, 0.8),
    paw_size = scales::rescale(sqrt(gap), to = c(14, 30), from = sqrt(c(2200, 78800))),
    lane_col = case_when(
      state == "New York" ~ "#1b7f68",
      state == "Florida" ~ "#d98d2b",
      state == "California" ~ "#c94d34",
      state == "Georgia" ~ "#cf5c36",
      state == "Texas" ~ "#8e2038"
    ),
    ribbon_fill = case_when(
      state == "New York" ~ "#d8f0e8",
      state == "Florida" ~ "#fae9cb",
      state == "California" ~ "#f7dbd2",
      state == "Georgia" ~ "#f8dfd6",
      state == "Texas" ~ "#f2d3da"
    ),
    rank_sub = paste0("Rank #", rank, " of 51  ·  ", share_of_us_gap_pct, "% of U.S. gap")
  ) |>
  arrange(desc(rate_num)) |>
  mutate(y_lane = c(5.2, 3.85, 2.75, 1.65, 0.55))

p4 <- rates_data |>
  ggplot(aes(y = y_lane)) +
  # Soft horizontal track from 74% to 90%
  geom_segment(
    aes(x = 74.0, xend = 90.0, y = y_lane, yend = y_lane),
    colour = "#eef2f5",
    linewidth = 7.5,
    lineend = "round"
  ) +
  # Highlighted remaining climb ribbon from current rate to 90%
  geom_segment(
    aes(x = rate_num, xend = 90.0, y = y_lane, yend = y_lane, colour = ribbon_fill),
    linewidth = 7.5,
    lineend = "butt",
    show.legend = FALSE
  ) +
  # Crisp inner progress line
  geom_segment(
    aes(x = rate_num, xend = 90.0, y = y_lane, yend = y_lane, colour = lane_col),
    linewidth = 1.25,
    linetype = "solid",
    show.legend = FALSE
  ) +
  # 90% No-Kill Finish Line (cleanly bounded between lanes and badge)
  annotate(
    "segment",
    x = 90.0, xend = 90.0, y = 0.05, yend = 5.88,
    colour = "#1b7f68",
    linewidth = 0.85,
    linetype = "dashed"
  ) +
  # Finish line crown badge
  annotate(
    "rect",
    xmin = 86.7, xmax = 93.3, ymin = 5.88, ymax = 6.38,
    fill = "#eaf6f2", colour = "#8acbb8", linewidth = 0.45
  ) +
  annotate(
    "text",
    x = 87.55, y = 6.13,
    label = icon_heart,
    family = font_icon,
    colour = "#1b7f68",
    size = 9.2,
    size.unit = "pt",
    hjust = 0.5
  ) +
  annotate(
    "text",
    x = 88.35, y = 6.13,
    label = "90% NO-KILL",
    family = font_body,
    fontface = "bold",
    colour = "#1b7f68",
    size = 8.4,
    size.unit = "pt",
    hjust = 0
  ) +
  # Paw print medallion at state's save rate, sized by remaining gap!
  geom_point(
    aes(x = rate_num, y = y_lane),
    colour = color_bg,
    size = 9.5,
    show.legend = FALSE
  ) +
  geom_text(
    aes(x = rate_num, y = y_lane, colour = lane_col),
    label = icon_paw,
    family = font_icon,
    size = rates_data$paw_size,
    size.unit = "pt",
    show.legend = FALSE
  ) +
  # State name & rank on the left
  geom_text(
    aes(x = 73.3, y = y_lane + 0.14, label = state),
    family = font_display,
    fontface = "bold",
    colour = color_ink,
    size = 13.0,
    size.unit = "pt",
    hjust = 1
  ) +
  geom_text(
    aes(x = 73.3, y = y_lane - 0.17, label = rank_sub),
    family = font_body,
    colour = color_muted,
    size = 8.0,
    size.unit = "pt",
    hjust = 1
  ) +
  # Save rate label above each paw
  geom_text(
    aes(x = rate_num, y = y_lane + 0.36, label = rate_display, colour = lane_col),
    family = font_body,
    fontface = "bold",
    size = 9.6,
    size.unit = "pt",
    hjust = 0.5
  ) +
  # Right-side column: remaining pets to save
  geom_text(
    aes(x = 91.1, y = y_lane + 0.13, label = paste0("+", comma(gap), " pets"), colour = lane_col),
    family = font_body,
    fontface = "bold",
    size = 10.6,
    size.unit = "pt",
    hjust = 0
  ) +
  geom_text(
    aes(x = 91.1, y = y_lane - 0.17, label = pts_label),
    family = font_body,
    colour = color_muted,
    size = 8.2,
    size.unit = "pt",
    hjust = 0
  ) +
  # Special New York Species Breakdown Callout (Dogs 88% vs Cats 90%)
  annotate(
    "rect",
    xmin = 74.0, xmax = 96.8, ymin = 4.35, ymax = 4.78,
    fill = "#f4faf8", colour = "#b7dfd2", linewidth = 0.4
  ) +
  annotate(
    "text",
    x = 74.65, y = 4.565,
    label = icon_cat,
    family = font_icon,
    colour = "#1b7f68",
    size = 10.5,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 75.75, y = 4.565,
    label = "NY Cats: 90% (already no-kill!)",
    family = font_body,
    fontface = "bold",
    colour = "#145f4e",
    size = 8.2,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 85.45, y = 4.565,
    label = icon_dog,
    family = font_icon,
    colour = "#c95432",
    size = 10.5,
    size.unit = "pt",
    hjust = 0
  ) +
  annotate(
    "text",
    x = 86.65, y = 4.565,
    label = "NY Dogs: 88% (2 pts away)",
    family = font_body,
    fontface = "bold",
    colour = "#9c3e22",
    size = 8.2,
    size.unit = "pt",
    hjust = 0
  ) +
  # Paw-size legend at bottom
  annotate(
    "rect",
    xmin = 62.6, xmax = 96.8, ymin = -0.72, ymax = -0.05,
    fill = color_card_bg, colour = color_card_border, linewidth = 0.4
  ) +
  annotate(
    "text",
    x = 63.8, y = -0.385,
    label = icon_paw,
    family = font_icon,
    colour = color_muted,
    size = 10.5,
    size.unit = "pt"
  ) +
  annotate(
    "text",
    x = 65.4, y = -0.385,
    label = icon_paw,
    family = font_icon,
    colour = color_muted,
    size = 16.5,
    size.unit = "pt"
  ) +
  annotate(
    "text",
    x = 67.2, y = -0.385,
    label = paste0(
      "Paw size scales with remaining pets to save — showing why Texas's 13-point\n",
      "shortfall (78,800 pets) dwarfs New York's 1-point shortfall (2,200 pets)."
    ),
    family = font_body,
    colour = color_muted,
    size = 8.1,
    size.unit = "pt",
    lineheight = 1.28,
    hjust = 0
  ) +
  scale_colour_identity() +
  scale_x_continuous(
    breaks = c(75, 80, 85, 90),
    labels = c("75%", "80%", "85%", "90%"),
    limits = c(62.2, 97.6),
    expand = expansion(mult = c(0.0, 0.0))
  ) +
  scale_y_continuous(
    limits = c(-0.88, 6.55),
    expand = expansion(mult = c(0.0, 0.0))
  ) +
  labs(
    title = paste0(
      "<span style='font-family:\"Avenir Next\"; font-size:8.5pt; color:#5c6672; font-weight:600; letter-spacing:1.2px;'>",
      pet_eyebrow,
      "</span><br>",
      "How Close Is 90%? Inside the Five States Publishing Save Rates"
    ),
    subtitle = paste0(
      "Only five states have published 2025 statewide save rates alongside their no-kill gaps. ",
      "Each paw marks a state's save rate and scales with its remaining gap — revealing how ",
      "<span style='color:#1b7f68; font-weight:700;'>New York</span> stands on the doorstep while ",
      "<span style='color:#8e2038; font-weight:700;'>Texas</span> and ",
      "<span style='color:#c94d34; font-weight:700;'>California</span> face the steepest climbs."
    ),
    x = "Published 2025 statewide save rate (Best Friends Animal Society)",
    y = NULL,
    caption = paste0(
      caption_text,
      "<br>Note: California's published rate is 'Just over 80%' (plotted at 80.5%). New York is the only state with a published dog/cat split."
    )
  ) +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(
      family = font_body,
      size = 9.0,
      colour = color_muted,
      margin = margin(t = 4)
    ),
    axis.title.x = element_text(
      family = font_body,
      size = 8.8,
      colour = color_muted,
      margin = margin(t = 8)
    ),
    plot.margin = margin(t = 22, r = 20, b = 18, l = 20)
  )

save_plot(p4, "04-how-close-is-ninety-percent")

message("All 4 Week 49 charts saved to ", file.path(week_dir, "plots"))
