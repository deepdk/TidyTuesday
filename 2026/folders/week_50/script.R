# TidyTuesday 2026 · Week 50 · Time Magazine Person of the Year (1927–2026)
# Chart 06: Category Beeswarm Timeline Highlighting the 8 Women Honorees
# Run from the repository root, week-50/, or week-50/source/.

# Packages ---------------------------------------------------------------

library(tidyverse)
library(ggtext)
library(scales)
library(systemfonts)
library(svglite)
library(ragg)

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

# Data -------------------------------------------------------------------

week_dir <- c("weeks/2026/week-50", ".", "..") |>
  keep(\(d) dir.exists(file.path(d, "data/raw"))) |>
  first()

raw_poty <- read_csv(
  file.path(week_dir, "data/raw/clean_table.csv"),
  show_col_types = FALSE
)

role_levels <- c(
  "U.S. Politics & Government",
  "World Leaders & Faith",
  "Movements, Groups & Ideas",
  "Tech, Business & Science",
  "Activists, Culture & Icons"
)

# Exact-x beeswarm vertical offset so adjacent years pack symmetrically
# without horizontal distortion on the 1080 x 1350 px canvas.
pack_beeswarm_y <- function(years, dx = 2.25, dy = 0.125) {
  n <- length(years)
  ord <- order(years)
  xs <- years[ord]
  ys <- numeric(n)

  for (i in seq_len(n)) {
    if (i == 1L) {
      ys[i] <- 0.0
      next
    }
    placed_x <- xs[seq_len(i - 1L)]
    placed_y <- ys[seq_len(i - 1L)]
    near <- abs(xs[i] - placed_x) < dx

    if (!any(near)) {
      ys[i] <- 0.0
      next
    }

    nx <- placed_x[near]
    ny <- placed_y[near]
    candidates <- c(0.0)
    for (j in seq_along(nx)) {
      rad_sq <- 1.0 - ((xs[i] - nx[j]) / dx)^2
      if (rad_sq > 0.0) {
        off <- dy * sqrt(rad_sq) + 0.002
        candidates <- c(candidates, ny[j] + off, ny[j] - off)
      }
    }
    candidates <- candidates[order(abs(candidates), candidates)]

    chosen <- candidates[1L]
    for (cand in candidates) {
      dist_sq <- ((xs[i] - nx) / dx)^2 + ((cand - ny) / dy)^2
      if (all(dist_sq >= 0.995)) {
        chosen <- cand
        break
      }
    }
    ys[i] <- chosen
  }

  out <- numeric(n)
  out[ord] <- ys
  out
}

plot_data <- raw_poty |>
  mutate(
    is_woman = gender == "Woman",
    role = case_when(
      name %in% c(
        "The Computer", "The Architects of AI",
        "U.S. Scientists", "The Apollo 8 astronauts"
      ) ~ role_levels[4],
      gender == "Group, idea or object" ~ role_levels[3],
      name %in% c(
        "Walter Chrysler", "Owen D. Young", "Harlow Curtice",
        "Ted Turner", "David Ho", "Andrew Grove", "Jeff Bezos",
        "Mark Zuckerberg", "Elon Musk", "Dario Amodei"
      ) ~ role_levels[4],
      name %in% c(
        "Franklin D. Roosevelt", "Hugh S. Johnson", "George C. Marshall",
        "Dwight D. Eisenhower", "Harry S. Truman", "James F. Byrnes",
        "John Foster Dulles", "John F. Kennedy", "Lyndon B. Johnson",
        "William Westmoreland", "Richard Nixon", "Henry Kissinger",
        "John Sirica", "Jimmy Carter", "Ronald Reagan", "George H. W. Bush",
        "Bill Clinton", "Newt Gingrich", "Ken Starr", "George W. Bush",
        "Rudy Giuliani", "Barack Obama", "Ben Bernanke", "Donald Trump",
        "Joe Biden", "Kamala Harris"
      ) ~ role_levels[1],
      name %in% c(
        "Pierre Laval", "Haile Selassie", "Chiang Kai-shek", "Soong Mei-ling",
        "Adolf Hitler", "Joseph Stalin", "Winston Churchill", "Mohammad Mosaddegh",
        "Elizabeth II", "Konrad Adenauer", "Nikita Khrushchev", "Charles de Gaulle",
        "John XXIII", "Willy Brandt", "Faisal", "Anwar Sadat", "Deng Xiaoping",
        "Ruhollah Khomeini", "Corazon Aquino", "Yuri Andropov",
        "Mikhail Gorbachev", "John Paul II", "Vladimir Putin",
        "Francis", "Angela Merkel", "Volodymyr Zelenskyy"
      ) ~ role_levels[2],
      TRUE ~ role_levels[5]
    ),
    role = factor(role, levels = role_levels),
    lane_y = 6.0 - as.numeric(role)
  ) |>
  mutate(
    y_offset = pack_beeswarm_y(year, dx = 2.25, dy = 0.125),
    y_pos = lane_y + y_offset,
    .by = role
  )

lane_summary <- plot_data |>
  summarise(
    n = n(),
    n_women = sum(is_woman),
    lane_y = first(lane_y),
    .by = role
  ) |>
  mutate(
    women_text = case_when(
      role == "Movements, Groups & Ideas" ~ "group covers",
      n_women == 1L ~ "1 woman",
      TRUE ~ paste0(n_women, " women")
    ),
    header_label = paste0(
      "<span style='color:#11161d'><b>", role, "</b></span>",
      "<span style='color:#28303b'>  ·  ", n, " honorees (", women_text, ")</span>"
    )
  )

# Miscs ------------------------------------------------------------------

font_display <- "GT Alpina"
font_body <- "SF Pro Text"

color_bg <- "#ffffff"
color_ink <- "#11161d"
color_subtitle <- "#1d242d"
color_caption <- "#28303b"
color_grid <- "#eaedf2"
color_baseline <- "#d3dbe4"
color_leader <- "#3b4552"

color_time_red <- "#d61f26"
color_slate <- "#26384d"
color_gold <- "#c47d10"
color_teal <- "#1b6f63"
color_plum <- "#7c2d5c"

palette_roles <- c(
  "U.S. Politics & Government" = color_time_red,
  "World Leaders & Faith" = color_slate,
  "Movements, Groups & Ideas" = color_gold,
  "Tech, Business & Science" = color_teal,
  "Activists, Culture & Icons" = color_plum
)

export_width_px <- 1080
export_height_px <- 1350
export_dpi <- 150
export_width_in <- export_width_px / export_dpi
export_height_in <- export_height_px / export_dpi

# Texts ------------------------------------------------------------------

chart_title <- "Only Eight Women in a Century of Time Covers"

chart_subtitle <- paste0(
  "Across 106 <i>Time</i> Person of the Year honorees from 1927 to 2026, half of the 8 women were named since 2015. ",
  "Four led countries, three shaped culture or activism, one served in U.S. politics, and none came from ",
  "<span style='color:", color_teal, ";'><b>Tech, Business &amp; Science</b></span>."
)

chart_caption <- paste0(
  "Source: Wikipedia via TidyTuesday 2026 Week 50 (curated by Gabriela Palomo-Munoz). Graphic by Deepali Kank.<br>",
  "Six co-winner years (1937, 1972, 1983, 1998, 2020, 2022) appear as two dots. ",
  "Group covers such as American women (1975) and The Silence Breakers (2017) sit in Movements, Groups &amp; Ideas."
)

# Name annotations exclusively for the 8 individual women honorees
women_callouts <- tribble(
  ~year, ~name, ~label, ~label_x, ~label_y_off, ~hjust,
  # Lane 5: U.S. Politics & Government
  2020, "Kamala Harris", "Kamala Harris ('20)", 2016.5, -0.32, 1.0,
  # Lane 4: World Leaders & Faith
  1937, "Soong Mei-ling", "Soong Mei-ling ('37)", 1933.0, -0.34, 0.0,
  1952, "Elizabeth II", "Elizabeth II ('52)", 1954.0, -0.32, 0.0,
  1986, "Corazon Aquino", "Corazon Aquino ('86)", 1986.0, 0.28, 0.5,
  2015, "Angela Merkel", "Angela Merkel ('15)", 2015.0, -0.30, 0.5,
  # Lane 1: Activists, Culture & Icons
  1936, "Wallis Simpson", "Wallis Simpson ('36)", 1936.0, -0.30, 0.5,
  2019, "Greta Thunberg", "Greta Thunberg ('19)", 2014.0, -0.30, 1.0,
  2023, "Taylor Swift", "Taylor Swift ('23)", 2020.5, 0.28, 1.0
)

annotations_df <- women_callouts |>
  inner_join(
    plot_data |> select(year, name, role, lane_y, y_pos),
    by = join_by(year, name),
    multiple = "error"
  ) |>
  mutate(
    label_y = lane_y + label_y_off,
    seg_x_end = case_when(
      hjust == 0.0 & label_x > year ~ label_x - 0.8,
      hjust == 1.0 & label_x < year ~ label_x + 0.8,
      TRUE ~ year + (label_x - year) * 0.65
    ),
    seg_y_end = y_pos + (label_y - y_pos) * 0.72
  )

# Plots ------------------------------------------------------------------

theme_set(
  theme_minimal(base_size = 11, base_family = font_body) +
    theme(
      plot.background = element_rect(fill = color_bg, color = NA),
      panel.background = element_rect(fill = color_bg, color = NA),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = color_grid, linewidth = 0.45),
      axis.title = element_blank(),
      axis.text.y = element_blank(),
      axis.text.x = element_text(
        color = color_ink,
        size = 9.5,
        face = "plain",
        margin = margin(t = 6)
      ),
      axis.ticks.x = element_line(color = color_baseline, linewidth = 0.45),
      axis.ticks.length.x = unit(4, "pt"),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(
        family = font_display,
        face = "bold",
        size = 22.5,
        color = color_ink,
        hjust = 0.0,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_textbox_simple(
        family = font_body,
        size = 10.6,
        lineheight = 1.38,
        color = color_subtitle,
        margin = margin(b = 14)
      ),
      plot.caption = element_textbox_simple(
        family = font_body,
        size = 8.4,
        lineheight = 1.38,
        color = color_caption,
        margin = margin(t = 12)
      ),
      plot.margin = margin(t = 22, r = 24, b = 18, l = 24),
      legend.position = "none"
    )
)

p <- plot_data |>
  ggplot(aes(x = year, y = y_pos)) +
  # Horizontal lane centerlines
  geom_segment(
    data = lane_summary,
    aes(x = 1926, xend = 2027, y = lane_y, yend = lane_y),
    color = color_baseline,
    linewidth = 0.45,
    inherit.aes = FALSE
  ) +
  # Category lane headers with colored swatch
  geom_point(
    data = lane_summary,
    aes(x = 1927, y = lane_y + 0.42, fill = role),
    shape = 21,
    size = 3.2,
    color = color_bg,
    stroke = 0.4,
    inherit.aes = FALSE
  ) +
  geom_richtext(
    data = lane_summary,
    aes(x = 1928.8, y = lane_y + 0.42, label = header_label),
    family = font_body,
    size = 3.35,
    hjust = 0.0,
    vjust = 0.5,
    fill = NA,
    label.color = NA,
    label.padding = unit(0, "pt"),
    inherit.aes = FALSE
  ) +
  # Leader lines for the 8 women honorees
  geom_segment(
    data = annotations_df,
    aes(x = year, y = y_pos, xend = seg_x_end, yend = seg_y_end),
    color = color_leader,
    linewidth = 0.45,
    inherit.aes = FALSE
  ) +
  # Non-woman honoree dots (softened so the 8 women stand out)
  geom_point(
    data = plot_data |> filter(!is_woman),
    aes(fill = role),
    shape = 21,
    size = 4.1,
    alpha = 0.34,
    color = color_bg,
    stroke = 0.7
  ) +
  # Highlighted dots for the 8 women honorees
  geom_point(
    data = plot_data |> filter(is_woman),
    aes(fill = role),
    shape = 21,
    size = 4.4,
    alpha = 1.0,
    color = color_bg,
    stroke = 0.85
  ) +
  # Crisp outer ring on each of the 8 women
  geom_point(
    data = plot_data |> filter(is_woman),
    aes(x = year, y = y_pos, color = role),
    shape = 21,
    size = 6.2,
    fill = NA,
    stroke = 0.95,
    inherit.aes = FALSE
  ) +
  # Direct name labels for the 8 women
  geom_text(
    data = annotations_df,
    aes(x = label_x, y = label_y, label = label, hjust = hjust),
    family = font_body,
    fontface = "bold",
    size = 2.95,
    color = color_ink,
    vjust = 0.5,
    inherit.aes = FALSE
  ) +
  scale_fill_manual(values = palette_roles) +
  scale_color_manual(values = palette_roles) +
  scale_x_continuous(
    breaks = seq(1930, 2020, by = 10),
    limits = c(1925, 2028),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    limits = c(0.45, 5.65),
    expand = expansion(mult = c(0.0, 0.0))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = chart_title,
    subtitle = chart_subtitle,
    caption = chart_caption,
    alt = "Horizontal beeswarm timeline of all 106 Time Person of the Year honorees from 1927 to 2026 colored by category, highlighting the 8 individual women.",
    alt_insight = "Only 8 individual women have been named Time Person of the Year across 100 issues, half since 2015, with 4 in World Leaders and Faith, 3 in Activists, Culture and Icons, 1 in U.S. Politics, and none in Tech, Business and Science."
  )

png_path <- file.path(week_dir, "plots", "06-century-beeswarm.png")
svg_path <- file.path(week_dir, "plots", "06-century-beeswarm.svg")

ggsave(
  filename = png_path,
  plot = p,
  width = export_width_px,
  height = export_height_px,
  units = "px",
  dpi = export_dpi,
  bg = color_bg,
  device = ragg::agg_png
)

ggsave(
  filename = svg_path,
  plot = p,
  width = export_width_in,
  height = export_height_in,
  units = "in",
  bg = color_bg,
  device = svglite::svglite
)

cat("Saved:", png_path, "and", svg_path, "\n")
