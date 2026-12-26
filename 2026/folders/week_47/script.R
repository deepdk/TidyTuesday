# TidyTuesday 2026 · Week 47 · Filming Locations
# Run from the repository root, week-47/, or week-47/source/.
# Derived chart data stays in memory; only plots are written.

# Packages ---------------------------------------------------------------

library(tidyverse)
library(ggtext)
library(systemfonts)

# ggtext needs a UTF-8 locale to parse middle dots and accents in labels.
Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

# Data -------------------------------------------------------------------

week_dir <- c("weeks/2026/week-47", ".", "..") |>
  keep(\(d) dir.exists(file.path(d, "data/raw"))) |>
  first()

read_raw <- \(name) {
  read_csv(file.path(week_dir, "data/raw", name), show_col_types = FALSE)
}

locations <- read_raw("locations.csv")
production_locations <- read_raw("production_locations.csv")
productions <- read_raw("productions.csv")

# One row per filming-location statement, with place and production details.
links <- production_locations |>
  inner_join(locations, by = join_by(location_id), relationship = "many-to-one") |>
  inner_join(productions, by = join_by(production_id), relationship = "many-to-one")

category_labels <- c(
  city = "City or town",
  studio = "Studio",
  castle = "Castle or palace",
  landmark = "Landmark building",
  nature = "Nature",
  street = "Street or square"
)

# Each country becomes 50 seats (one seat = 2% of its links).
# Largest-remainder rounding keeps every country at exactly 50 seats.
n_frames <- 50
frame_order <- c("studio", "castle", "landmark", "nature", "street", "city")

plot_data <- links |>
  filter(!is.na(country)) |>
  mutate(n_country = n(), .by = country) |>
  filter(dense_rank(desc(n_country)) <= 12) |>
  count(country, category, n_country) |>
  mutate(
    share = n / n_country,
    not_city = 1 - sum(share[category == "city"]),
    .by = country
  ) |>
  mutate(
    frames = floor(share * n_frames),
    remainder_rank = rank(-(share * n_frames - frames), ties.method = "first"),
    frames = frames + (remainder_rank <= n_frames - sum(frames)),
    .by = country
  ) |>
  mutate(category = factor(category, frame_order)) |>
  arrange(desc(not_city), country, category) |>
  uncount(frames) |>
  mutate(k = row_number(), .by = country)

strips <- plot_data |>
  summarise(
    frames_not_city = sum(category != "city"),
    .by = c(country, n_country, not_city)
  ) |>
  mutate(drawn_not_city = frames_not_city / n_frames)

cz_castle <- sum(plot_data$country == "Czech Republic" & plot_data$category == "castle") / n_frames
pinewood_links <- sum(links$name == "Pinewood Studios", na.rm = TRUE)
uk_links <- strips$n_country[strips$country == "United Kingdom"]
canada_city <- 1 - strips$drawn_not_city[strips$country == "Canada"]

# Each country as a cinema ticket. The main part carries a seat map of 50 seats
# (2% each) facing a screen; the stub carries the share beyond the city.
# Tickets are built in local units, then tilted slightly.
ticket_w <- 5.4
ticket_h <- 1.7
stub_x <- ticket_w / 2 - 1.25 # perforation, in local units
seat_cell <- 0.15

# Ticket outline: notched corners and a half-circle cut at each end of the
# perforation, traced anticlockwise from the bottom-left.
arc <- \(cx, cy, r, from, to, n = 12) {
  a <- seq(from, to, length.out = n)
  tibble(x = cx + r * cos(a), y = cy + r * sin(a))
}

ticket_outline <- \(w = ticket_w, h = ticket_h, stub = stub_x, rc = 0.13, rn = 0.15) {
  bind_rows(
    arc(-w / 2, -h / 2, rc, pi / 2, 0),
    arc(stub, -h / 2, rn, pi, 0),
    arc(w / 2, -h / 2, rc, pi, pi / 2),
    arc(w / 2, h / 2, rc, 3 * pi / 2, pi),
    arc(stub, h / 2, rn, 0, -pi),
    arc(-w / 2, h / 2, rc, 0, -pi / 2)
  )
}

outline <- ticket_outline()
stub_outline <- outline |> filter(x >= stub_x - 1e-9)

ticket_info <- plot_data |>
  count(country, category) |>
  filter(category != "city") |>
  slice_max(n, n = 1, with_ties = FALSE, by = country) |>
  transmute(country, top_category = category, top_share = n / n_frames)

tickets <- strips |>
  arrange(desc(not_city)) |>
  mutate(
    slot = row_number(),
    TX = c(3, 9)[(slot - 1) %% 2 + 1],
    TY = 11.6 - ((slot - 1) %/% 2) * 1.95,
    tilt = c(-1.4, 1.1, 0.8, -1, 1.3, -0.7, -1.2, 0.9, 1, -1.3, -0.8, 1.2)[slot] * pi / 180
  ) |>
  inner_join(ticket_info, by = join_by(country), relationship = "one-to-one") |>
  select(country, n_country, drawn_not_city, slot, TX, TY, tilt, top_category, top_share)

# Move local ticket coordinates to the page: rotate by tilt, then shift.
place_ticket <- \(d) {
  d |>
    inner_join(tickets, by = join_by(country), relationship = "many-to-one") |>
    mutate(
      gx = TX + x * cos(tilt) - y * sin(tilt),
      gy = TY + x * sin(tilt) + y * cos(tilt),
      angle = tilt * 180 / pi
    )
}

ticket_shapes <- tickets |>
  select(country) |>
  cross_join(outline) |>
  place_ticket()

stub_shapes <- tickets |>
  select(country) |>
  cross_join(stub_outline) |>
  place_ticket()

# Thin printed border on the main part.
border <- tickets |>
  select(country) |>
  cross_join(tibble(
    x = c(-ticket_w / 2 + 0.1, stub_x - 0.12, stub_x - 0.12, -ticket_w / 2 + 0.1),
    y = c(-ticket_h / 2 + 0.1, -ticket_h / 2 + 0.1, ticket_h / 2 - 0.1, ticket_h / 2 - 0.1)
  )) |>
  place_ticket()

# Seats: front rows nearest the screen fill first.
seats <- plot_data |>
  transmute(
    country,
    category,
    x = -0.2 + ((k - 1) %% 10 + 0.5) * seat_cell,
    y = 0.28 - ((k - 1) %/% 10) * (seat_cell + 0.02)
  ) |>
  place_ticket()

screen <- tickets |>
  select(country) |>
  cross_join(tibble(
    x = seq(-0.2, -0.2 + 10 * seat_cell, length.out = 20),
    y = 0.47 + 0.04 * sin(seq(0, pi, length.out = 20))
  )) |>
  place_ticket()

perforation <- tickets |>
  select(country) |>
  cross_join(tibble(x = stub_x, y = seq(-ticket_h / 2 + 0.2, ticket_h / 2 - 0.2, by = 0.07))) |>
  place_ticket()

set.seed(47)
barcode <- tickets |>
  select(country) |>
  cross_join(tibble(
    x = stub_x + 0.14 + cumsum(runif(24, 0.02, 0.032)),
    lw = sample(c(0.12, 0.25, 0.45), 24, replace = TRUE)
  )) |>
  mutate(y = -0.62) |>
  place_ticket()

bulbs <- tibble(x = seq(0.25, 11.75, by = 0.35), y = 12.63)

legend_data <- tibble(
  category = factor(frame_order, frame_order),
  label = str_to_upper(category_labels[frame_order])
) |>
  mutate(lx = 0.45 + c(0, 1.25, 3.25, 5.65, 6.95, 9.45)[row_number()], ly = 12.97)

# Miscs ------------------------------------------------------------------

font_title <- "DIN Condensed"
font_mono <- "Courier New"
walk(c(font_title, font_mono), require_font)

palette <- c(
  studio = "#ff2e7e",
  castle = "#3d5afe",
  landmark = "#00bfae",
  nature = "#44d17a",
  street = "#ffc21a",
  city = "#ffffff"
)

color_paper <- "#ffffff"
color_band <- "#1d1b3a"
color_ink <- "#1d1b3a"
color_ticket <- "#fff7e8"
color_seat_city <- "#ece4d6"

pct <- \(x) scales::percent(x, 1)
stub_text <- \(category) if_else(category == "street", color_ink, "white")

ticket_text <- \(x, y, label, size, ..., colour = color_ink, family = font_title, hjust = 0, extra_angle = 0) {
  geom_text(
    data = tickets |>
      mutate(x = x, y = y, label = label) |>
      select(country, x, y, label) |>
      place_ticket(),
    aes(gx, gy, label = label, angle = angle + extra_angle),
    family = family,
    size = size,
    size.unit = "pt",
    hjust = hjust,
    colour = colour,
    ...
  )
}

# Texts ------------------------------------------------------------------

title_text <- "TICKETS TO PINEWOOD, LAKE COMO AND VANCOUVER"
subtitle_text <- str_glue(
  "Wikidata records {scales::comma(nrow(links))} links between ",
  "{scales::comma(n_distinct(links$production_id))} films and series and the ",
  "{scales::comma(n_distinct(links$location_id))} places they were filmed, gathered by ",
  "Movie Scene Map. Britain sells studio time: ",
  "<span style='color:#ff4f93'>Pinewood</span> alone holds {scales::comma(pinewood_links)} ",
  "of the UK's {scales::comma(uk_links)} links. Czechia rents ",
  "<span style='color:#7d93ff'>castles</span> ({pct(cz_castle)}), Italy its lakes, ",
  "while Canada plays the big city: {pct(canada_city)} of its links are to Vancouver, ",
  "Toronto, Montreal and other whole cities. Each ticket's 50 seats are 2% of a ",
  "country's links, coloured by kind of place; the stub shows the share beyond the city."
)

caption_text <- str_c(
  "Seats are rounded to 2%, so a place type under 1% of a country's links may get no seat. ",
  "Wikidata coverage is uneven: a place shows where a production filmed, not which scene.\n",
  "Data: Movie Scene Map open data (CC0) from Wikidata filming-location (P915) statements, ",
  "via #TidyTuesday 2026 week 47 · Graphic: Deepali Kank"
)

# Plots ------------------------------------------------------------------

theme_set(
  theme_void() +
    theme(
      plot.background = element_rect(fill = color_paper, colour = NA),
      plot.margin = margin(0, 0, 0, 0)
    )
)

p <- ggplot() +
  # Marquee band with bulbs
  annotate("rect", xmin = 0, xmax = 12, ymin = 12.63, ymax = 15, fill = color_band) +
  geom_point(data = bulbs, aes(x, y), size = 2.6, colour = "#ffd84d") +
  geom_point(data = bulbs, aes(x, y), size = 1, colour = "#fff6c9") +
  annotate(
    "text", x = 0.45, y = 14.62, label = title_text,
    family = font_title, size = 23, size.unit = "pt",
    hjust = 0, vjust = 0.5, colour = "white"
  ) +
  geom_textbox(
    data = tibble(x = 0.45, y = 14.28, label = subtitle_text),
    aes(x, y, label = label),
    family = font_title, size = 10.5 / .pt,
    width = unit(11.1 / 12, "npc"),
    hjust = 0, vjust = 1, halign = 0, lineheight = 1.15,
    colour = "#ece9f5", fill = NA, box.colour = NA, box.padding = unit(0, "pt")
  ) +
  geom_tile(data = legend_data, aes(lx, ly, fill = category), width = 0.14, height = 0.14) +
  geom_text(
    data = legend_data, aes(lx + 0.14, ly, label = label),
    family = font_title, size = 9, size.unit = "pt", hjust = 0, colour = "white"
  ) +
  # Ticket paper, shadow first
  geom_polygon(
    data = ticket_shapes,
    aes(gx + 0.05, gy - 0.07, group = country),
    fill = "black", alpha = 0.13
  ) +
  geom_polygon(
    data = ticket_shapes,
    aes(gx, gy, group = country),
    fill = color_ticket, colour = "#d9ccb4", linewidth = 0.25
  ) +
  geom_polygon(
    data = stub_shapes,
    aes(gx, gy, group = country, fill = top_category)
  ) +
  geom_polygon(
    data = border,
    aes(gx, gy, group = country),
    fill = NA, colour = "#cdbf9f", linewidth = 0.3
  ) +
  geom_point(data = perforation, aes(gx, gy), size = 0.7, colour = "#b9ab8f") +
  # Screen and seats
  geom_path(data = screen, aes(gx, gy, group = country), linewidth = 0.9, colour = "#9c8b77", lineend = "round") +
  ticket_text(0.55, 0.6, "SCREEN", 6, colour = "#9c8b77", hjust = 0.5) +
  geom_tile(
    data = seats,
    aes(gx, gy, fill = category, width = seat_cell * 0.78, height = seat_cell * 0.78),
    colour = NA
  ) +
  # Main part text
  ticket_text(-2.52, 0.6, "NOW SHOWING", 6.5, colour = "#9c8b77", family = font_mono, fontface = "bold") +
  ticket_text(-2.52, 0.24, str_to_upper(tickets$country), 15.5) +
  ticket_text(
    -2.52, -0.12,
    str_glue("{scales::comma(tickets$n_country)} FILMING LINKS · 50 SEATS"),
    8.5, colour = "#5b5470"
  ) +
  ticket_text(
    -2.52, -0.42,
    str_glue("TOP PICK: {str_to_upper(category_labels[as.character(tickets$top_category)])} {pct(tickets$top_share)}"),
    8.5, colour = palette[as.character(tickets$top_category)]
  ) +
  ticket_text(
    -2.52, -0.66,
    str_glue("ROW {LETTERS[tickets$slot]} · SEAT {tickets$slot} · 1 SEAT = 2%"),
    6.5, colour = "#9c8b77", family = font_mono, fontface = "bold"
  ) +
  # Stub text
  ticket_text(2.6, 0, "ADMIT ONE", 8, colour = stub_text(tickets$top_category), hjust = 0.5, extra_angle = 90) +
  ticket_text(
    stub_x + 0.12, 0.58, sprintf("No. %04d-47", tickets$n_country), 6.5,
    colour = stub_text(tickets$top_category), family = font_mono, fontface = "bold"
  ) +
  ticket_text(stub_x + 0.12, 0.12, pct(tickets$drawn_not_city), 23, colour = stub_text(tickets$top_category)) +
  ticket_text(stub_x + 0.14, -0.26, "BEYOND THE CITY", 6.5, colour = stub_text(tickets$top_category)) +
  geom_spoke(
    data = barcode,
    aes(gx, gy, angle = tilt + pi / 2, radius = 0.22, linewidth = I(lw)),
    colour = "white"
  ) +
  annotate(
    "text", x = 0.3, y = 0.42,
    label = caption_text,
    family = font_title, size = 8, size.unit = "pt",
    hjust = 0, vjust = 0.5, lineheight = 1.1, colour = "#5b5470"
  ) +
  scale_fill_manual(
    values = c(palette[names(palette) != "city"], city = color_seat_city),
    guide = "none"
  ) +
  coord_fixed(xlim = c(0, 12), ylim = c(0, 15), expand = FALSE, clip = "off")

ggsave(
  file.path(week_dir, "plots/tickets.png"),
  p,
  width = 1080,
  height = 1350,
  units = "px",
  dpi = 150,
  bg = color_paper,
  device = ragg::agg_png
)

ggsave(
  file.path(week_dir, "plots/tickets.svg"),
  p,
  width = 7.2,
  height = 9,
  bg = color_paper,
  device = svglite::svglite
)
