# TidyTuesday 2026 · Week 45 · Cited Feats: evidence-graded power rankings
# Run from the repository root, week-45/, or week-45/source/.
# Derived chart data stays in memory; only plots are written.
#
# Questions
# 1. Do the strongest characters rest on more evidence, or weaker evidence?
# 2. What does "shown" proof sound like, compared with "stated" proof?
# 3. Who kills whom along each power ladder, and how often does it go uphill?
# 4. Which killers' kills refuse to stay dead?
# 5. Which franchises lean on "stated" evidence, and is it the medium?
# 6. Which franchises undo deaths most, and does it track evidence shown?
# 7. Who is the most prolific killer in each franchise?
# 8. How often does a lower-ranked character kill a higher-ranked one?

# Packages ---------------------------------------------------------------

library(tidyverse)
library(ggtext)
library(ggrepel)
library(tidytext)
library(systemfonts)

# Data -------------------------------------------------------------------

week_dir <- c("weeks/2026/week-45", ".", "..") |>
  keep(\(d) dir.exists(file.path(d, "data/raw"))) |>
  first()

rankings <- read_csv(
  file.path(week_dir, "data/raw/fiction_rankings.csv"),
  show_col_types = FALSE
)
citations <- read_csv(
  file.path(week_dir, "data/raw/fiction_citations.csv"),
  show_col_types = FALSE
)
deaths <- read_csv(
  file.path(week_dir, "data/raw/fiction_deaths.csv"),
  show_col_types = FALSE
)

franchise_names <- rankings |>
  distinct(franchise_slug, franchise)

rank_lookup <- rankings |>
  select(franchise_slug, entry_id, rank)

## 1 · Strings of power ----------------------------------------------------
# One bead per character: position = rank (off-scale entries set apart on
# the left), size = number of citations, colour = share of them shown.

offscale_x <- -2

plot_data_1 <- rankings |>
  mutate(
    share_shown = shown / citations,
    franchise_shown = sum(shown) / sum(citations),
    x = if_else(
      is.na(rank),
      offscale_x - (cumsum(is.na(rank)) - 1) * 0.9,
      rank
    ),
    .by = franchise
  ) |>
  mutate(
    franchise_label = str_glue(
      "**{franchise}**  <span style='color:#7b8894'>{scales::percent(franchise_shown, 1)} shown</span>"
    ),
    franchise_label = fct_reorder(franchise_label, franchise_shown)
  )

rank_bands <- rankings |>
  filter(!is.na(rank)) |>
  mutate(position = (rank - 1) / (max(rank) - 1), .by = franchise) |>
  mutate(
    band = case_when(
      position <= 0.1 ~ "top",
      position > 0.75 ~ "bottom",
      .default = "middle"
    )
  ) |>
  summarise(citations = mean(citations), .by = band) |>
  deframe()

top_beads <- plot_data_1 |>
  mutate(string_end = max(x), .by = franchise) |>
  slice_max(citations, n = 1, by = franchise, with_ties = FALSE) |>
  filter(citations >= 9)

## 2 · The language of proof ----------------------------------------------
# Words in the claim text of shown vs stated citations. Weighted log odds
# with +1 smoothing; words used 12+ times.

claim_words <- citations |>
  filter(confidence %in% c("shown", "stated")) |>
  unnest_tokens(word, claim) |>
  anti_join(stop_words, by = join_by(word)) |>
  filter(!str_detect(word, "\\d"), str_length(word) > 1) |>
  # Drop words that are part of character names (e.g. "sung", "jinwoo").
  anti_join(
    rankings |> distinct(name) |> unnest_tokens(word, name),
    by = join_by(word)
  )

grade_totals <- claim_words |>
  count(confidence) |>
  deframe()

word_odds <- claim_words |>
  count(confidence, word) |>
  pivot_wider(names_from = confidence, values_from = n, values_fill = 0) |>
  mutate(
    total = shown + stated,
    log_odds = log2(
      ((shown + 1) / (grade_totals[["shown"]] + 1)) /
        ((stated + 1) / (grade_totals[["stated"]] + 1))
    )
  ) |>
  filter(total >= 12)

plot_data_2 <- bind_rows(
  word_odds |> slice_max(log_odds, n = 24),
  word_odds |> slice_min(log_odds, n = 24),
  word_odds |> filter(abs(log_odds) < 0.6) |> slice_max(total, n = 10)
) |>
  distinct(word, .keep_all = TRUE)

x_range_2 <- c(-6.2, 5)
gradient_strip <- tibble(
  x = seq(x_range_2[1], x_range_2[2], length.out = 400)
)

## 3 · Kill web ------------------------------------------------------------
# Deaths between two ranked characters of the same franchise. Each arc
# joins killer and victim on the rank axis: above the line when the
# stronger-ranked character killed the weaker one, below when it went uphill.

ranked_kills <- deaths |>
  filter(!is.na(victim_id)) |>
  left_join(
    rank_lookup |> rename(killer_id = entry_id, killer_rank = rank),
    by = join_by(franchise_slug, killer_id)
  ) |>
  left_join(
    rank_lookup |> rename(victim_id = entry_id, victim_rank = rank),
    by = join_by(franchise_slug, victim_id)
  ) |>
  filter(!is.na(killer_rank), !is.na(victim_rank)) |>
  left_join(franchise_names, by = join_by(franchise_slug)) |>
  mutate(uphill = killer_rank > victim_rank)

web_franchises <- ranked_kills |>
  count(franchise) |>
  filter(n >= 5) |>
  arrange(desc(n))

max_span <- ranked_kills |>
  filter(franchise %in% web_franchises$franchise) |>
  summarise(max(abs(killer_rank - victim_rank))) |>
  pull()

arc_steps <- seq(0, pi, length.out = 60)

plot_data_3 <- ranked_kills |>
  filter(franchise %in% web_franchises$franchise) |>
  mutate(
    kill_id = row_number(),
    centre = (killer_rank + victim_rank) / 2,
    radius = abs(killer_rank - victim_rank) / 2,
    height = (2 * radius / max_span)^0.7 * if_else(uphill, -0.8, 1),
    # Paths run from the killer to the victim.
    from_left = killer_rank < victim_rank,
    franchise = factor(franchise, web_franchises$franchise)
  ) |>
  reframe(
    t = if (from_left) pi - arc_steps else arc_steps,
    x = centre + radius * cos(t),
    y = height * sin(t),
    .by = c(kill_id, franchise, uphill, undone, from_left, centre, radius, height)
  )

web_nodes <- ranked_kills |>
  filter(franchise %in% web_franchises$franchise) |>
  select(franchise, killer, killer_rank, victim, victim_rank) |>
  pivot_longer(
    c(killer_rank, victim_rank),
    names_to = "role",
    values_to = "rank"
  ) |>
  mutate(name = if_else(role == "killer_rank", killer, victim)) |>
  summarise(
    kills = sum(role == "killer_rank"),
    .by = c(franchise, name, rank)
  ) |>
  mutate(franchise = factor(franchise, web_franchises$franchise))

web_labels <- web_nodes |>
  filter(kills >= 3 | rank == 1 | name %in% c("Arya Stark", "Yuji Itadori")) |>
  mutate(label = str_glue("{name} ({rank})"))

uphill_share <- mean(ranked_kills$uphill)

## 4 · Tally of the dead ---------------------------------------------------
# Killers with 4+ recorded kills, plus anyone with 2+ undone. One stroke
# per kill, gates of five; undone kills drawn in pink.

tally_killers <- deaths |>
  summarise(
    kills = n(),
    undone = sum(undone),
    .by = c(franchise_slug, killer_id, killer)
  ) |>
  filter(kills >= 4 | undone >= 2) |>
  left_join(franchise_names, by = join_by(franchise_slug)) |>
  left_join(
    rank_lookup |> rename(killer_id = entry_id),
    by = join_by(franchise_slug, killer_id)
  ) |>
  arrange(undone / kills, kills) |>
  mutate(
    row = row_number(),
    rank_text = if_else(is.na(rank), "off-scale", str_glue("#{rank}")),
    label = str_glue(
      "**{killer}**<br><span style='font-size:7.5pt;color:#7b8894'>{franchise} · {rank_text}</span>"
    )
  )

set.seed(45)
plot_data_4 <- tally_killers |>
  reframe(
    i = seq_len(kills),
    is_undone = i > kills - undone,
    .by = c(row, killer)
  ) |>
  mutate(
    gate = (i - 1) %/% 5,
    slot = (i - 1) %% 5,
    base = gate * 5.6,
    wobble = runif(n(), -0.12, 0.12),
    x = if_else(slot < 4, base + slot + wobble, base - 0.55),
    xend = if_else(slot < 4, base + slot - wobble, base + 3.55),
    y = if_else(slot < 4, row - 0.32, row - 0.2 + wobble / 2),
    yend = if_else(slot < 4, row + 0.32, row + 0.22 - wobble / 2)
  )

tally_counts <- tally_killers |>
  mutate(
    x = ((kills - 1) %/% 5) * 5.6 + if_else(kills %% 5 == 0, 4.3, (kills - 1) %% 5 + 0.9),
    count_label = if_else(
      undone > 0,
      str_glue(
        "{kills} <span style='color:#c2185b'>· {undone} came back</span>"
      ),
      str_glue("{kills}")
    )
  )

## 5 · Evidence by franchise and medium ------------------------------------
# Citations behind ranked entries, split by franchise and the kind of work
# cited. One pie per cell: slices = grades, area = number of citations.

type_order <- c("episode", "film", "comic", "game", "novel", "reference")
type_labels <- c(
  episode = "TV &\nanime",
  film = "Film",
  comic = "Comics\n& manga",
  game = "Video\ngames",
  novel = "Novels",
  reference = "Rule- &\nguidebooks"
)

entry_citations <- citations |>
  filter(subject_kind == "entry") |>
  left_join(franchise_names, by = join_by(franchise_slug))

franchise_stated <- entry_citations |>
  summarise(
    stated_share = mean(confidence == "stated"),
    n_types = n_distinct(type),
    .by = franchise
  ) |>
  arrange(stated_share) |>
  mutate(row = row_number())

medium_stated <- entry_citations |>
  summarise(stated_share = mean(confidence == "stated"), .by = type)

pie_col_gap <- 2.6

pie_cells <- entry_citations |>
  count(franchise, type, grade = confidence) |>
  mutate(cell_n = sum(n), .by = c(franchise, type)) |>
  left_join(franchise_stated, by = join_by(franchise)) |>
  mutate(
    col = match(type, type_order) * pie_col_gap,
    grade = factor(grade, c("shown", "stated", "scaled"))
  )

plot_data_5 <- pie_cells |>
  mutate(r = 0.1 + 0.38 * sqrt(cell_n / max(cell_n)))

pie_row_labels <- franchise_stated |>
  mutate(
    label = str_glue(
      "**{franchise}** <span style='color:#e39b2d'>{scales::percent(stated_share, 1)}</span>"
    )
  )

pie_col_labels <- medium_stated |>
  mutate(
    col = match(type, type_order) * pie_col_gap,
    label = str_glue(
      "**{type_labels[type]}**<br><span style='color:#e39b2d'>{scales::percent(stated_share, 1)} stated</span>"
    ) |>
      str_replace_all("\n", "<br>")
  )

# Multi-medium franchises: do they state more in some media than others?
mixed_contrasts <- entry_citations |>
  filter(franchise %in% c("Westeros", "Overlord")) |>
  summarise(stated_share = mean(confidence == "stated"), .by = c(franchise, type))

## 6 · Tombstones: deaths undone vs evidence shown --------------------------
# Franchises with 8+ recorded deaths. Tombstone height = share undone;
# fill = share of the franchise's ranking citations that are shown.

franchise_shown <- rankings |>
  summarise(shown_share = sum(shown) / sum(citations), .by = franchise_slug)

plot_data_6 <- deaths |>
  summarise(deaths = n(), undone = sum(undone), .by = franchise_slug) |>
  filter(deaths >= 8) |>
  left_join(franchise_names, by = join_by(franchise_slug)) |>
  left_join(franchise_shown, by = join_by(franchise_slug)) |>
  mutate(undone_share = undone / deaths) |>
  arrange(undone_share) |>
  mutate(x = row_number())

undone_shown_rho <- cor(
  plot_data_6$shown_share,
  plot_data_6$undone_share,
  method = "spearman"
)

# Tombstone outline: straight sides, rounded top. The y radius is scaled
# so the top looks round at the panel's fixed aspect ratio.
tomb_aspect <- 1.02
tomb_x_range <- c(0.4, nrow(plot_data_6) + 0.6)
tomb_y_range <- c(-0.045, 0.34)
tomb_half <- 0.34
tomb_ry <- tomb_half *
  diff(tomb_y_range) /
  (diff(tomb_x_range) * tomb_aspect)

tomb_arc <- seq(pi, 0, length.out = 40)

tomb_shapes <- plot_data_6 |>
  reframe(
    px = c(x - tomb_half, x + tomb_half * cos(tomb_arc), x + tomb_half),
    py = c(
      0,
      pmax(undone_share, 0.012) - tomb_ry + tomb_ry * sin(tomb_arc),
      0
    ),
    .by = c(franchise, x, shown_share)
  )

## 7 · Deadliest per franchise: death sunflowers ---------------------------
# Franchises with 3+ recorded deaths. Every recorded death is a dot on a
# phyllotaxis spiral; the franchise's top killer's kills sit at the centre.

golden_angle <- pi * (3 - sqrt(5))
# Seeds start just outside the centre portrait and fill an even-density ring
portrait_radius <- 3.5
seed_gap <- 0.75
seed_area <- 0.85

killer_counts <- deaths |>
  summarise(
    kills = n(),
    undone_kills = sum(undone),
    .by = c(franchise_slug, killer)
  )

top_killers <- killer_counts |>
  arrange(desc(kills), desc(undone_kills), killer) |>
  mutate(
    tied = sum(kills == max(kills)) - 1,
    .by = franchise_slug
  ) |>
  slice_head(n = 1, by = franchise_slug)

sunflower_franchises <- deaths |>
  count(franchise_slug, name = "deaths") |>
  filter(deaths >= 3) |>
  left_join(top_killers, by = join_by(franchise_slug)) |>
  left_join(franchise_names, by = join_by(franchise_slug)) |>
  arrange(desc(deaths)) |>
  mutate(
    tie_text = if_else(tied > 0, str_glue(" (+{tied} tied)"), ""),
    strip = str_glue(
      "**{franchise}**<br>",
      "<b style='color:#a4161a'>{killer}</b>{tie_text}<br>",
      "<span style='color:#7b8894'>{kills} of {deaths} deaths ",
      "({scales::percent(kills / deaths, 1)})</span>"
    ),
    strip = fct_inorder(strip)
  )

plot_data_7 <- deaths |>
  inner_join(
    sunflower_franchises |>
      select(franchise_slug, top_killer = killer, strip),
    by = join_by(franchise_slug)
  ) |>
  mutate(is_top = killer == top_killer) |>
  arrange(desc(is_top), desc(undone)) |>
  mutate(
    i = row_number(),
    radius = sqrt((portrait_radius + seed_gap)^2 + seed_area * (i - 0.5)),
    angle = i * golden_angle,
    x = radius * cos(angle),
    y = radius * sin(angle),
    .by = franchise_slug
  )

# Portrait of each top killer at the centre of its sunflower. Portraits are
# Wikipedia / Fandom thumbnails in data/raw/portraits/; fx and fy place the face
# (as a share of width and height) so the circular crop centres on it.
portrait_px <- 140
portrait_wash <- 0.18

portrait_faces <- tribble(
  ~killer_id,         ~fx,  ~fy,  ~zoom,
  "gregor-clegane",   0.48, 0.17, 0.45,
  "scarlet-witch",    0.52, 0.17, 0.40,
  "kefka-palazzo",    0.45, 0.13, 0.45,
  "sung-jinwoo",      0.33, 0.20, 0.50,
  "anakin-skywalker", 0.47, 0.20, 0.45,
  "ryomen-sukuna",    0.45, 0.19, 0.50,
  "ainz-ooal-gown",   0.50, 0.30, 0.70,
  "saitama",          0.60, 0.18, 0.50,
  "mewtwo",           0.56, 0.17, 0.50,
  "beelzemon",        0.64, 0.20, 0.42,
  "fulgrim",          0.48, 0.33, 0.50
)

read_portrait <- function(killer_id, fx, fy, zoom) {
  path <- list.files(
    file.path(week_dir, "data", "raw", "portraits"),
    pattern = str_c("^", killer_id, "\\."),
    full.names = TRUE
  )
  if (length(path) == 0) {
    return(NULL)
  }
  image <- magick::image_read(path[[1]])
  info <- magick::image_info(image)
  side <- round(zoom * min(info$width, info$height))
  left <- round(pmin(pmax(fx * info$width - side / 2, 0), info$width - side))
  top <- round(pmin(pmax(fy * info$height - side / 2, 0), info$height - side))
  pixels <- image |>
    magick::image_background("white") |>
    magick::image_flatten() |>
    magick::image_crop(str_glue("{side}x{side}+{left}+{top}")) |>
    magick::image_resize(str_glue("{portrait_px}x{portrait_px}!")) |>
    magick::image_data(channels = "rgb")

  step <- 2 * portrait_radius / portrait_px
  expand_grid(row = seq_len(portrait_px), col = seq_len(portrait_px)) |>
    mutate(
      red = as.integer(pixels[cbind(1, col, row)]) / 255,
      green = as.integer(pixels[cbind(2, col, row)]) / 255,
      blue = as.integer(pixels[cbind(3, col, row)]) / 255,
      x = -portrait_radius + (col - 0.5) * step,
      y = portrait_radius - (row - 0.5) * step,
      dist = sqrt(x^2 + y^2) / portrait_radius
    ) |>
    filter(dist <= 1) |>
    mutate(
      # Full colour, washed a little towards white so the dots stay legible
      hex = rgb(
        portrait_wash + (1 - portrait_wash) * red,
        portrait_wash + (1 - portrait_wash) * green,
        portrait_wash + (1 - portrait_wash) * blue
      ),
      killer_id = killer_id,
      tile = step
    ) |>
    select(killer_id, x, y, hex, tile)
}

plot_portraits_7 <- portrait_faces |>
  pmap(read_portrait) |>
  list_rbind() |>
  inner_join(
    deaths |>
      distinct(franchise_slug, killer_id, killer) |>
      inner_join(
        sunflower_franchises |> select(franchise_slug, killer, strip),
        by = join_by(franchise_slug, killer)
      ),
    by = join_by(killer_id)
  )

## 8 · Upsets on the ladder ------------------------------------------------
# Deaths the site judges an "upset": a lower-ranked killer, higher-ranked
# victim. Each line climbs from the killer's rank to the victim's.

plot_data_8 <- deaths |>
  filter(verdict == "upset") |>
  left_join(
    rank_lookup |> rename(killer_id = entry_id, killer_rank = rank),
    by = join_by(franchise_slug, killer_id)
  ) |>
  left_join(
    rank_lookup |> rename(victim_id = entry_id, victim_rank = rank),
    by = join_by(franchise_slug, victim_id)
  ) |>
  left_join(franchise_names, by = join_by(franchise_slug)) |>
  mutate(
    climb = killer_rank - victim_rank,
    upset_id = row_number()
  )

ladder_rungs <- tibble(rank = 1:18)

verdict_counts <- deaths |>
  count(verdict) |>
  deframe()

upset_share <- verdict_counts[["upset"]] /
  (verdict_counts[["upset"]] + verdict_counts[["confirms"]])

# Miscs ------------------------------------------------------------------

color_ink <- "#1b2430"
color_muted <- "#5b6875"
color_soft <- "#7b8894"
color_grid <- "#e6e9ed"
color_shown <- "#0d7377"
color_stated <- "#e39b2d"
color_mid <- "#d4d9de"
color_blood <- "#c2185b"
color_killer <- "#a4161a"
color_revived <- "#1f8a8a"

font_title <- "Bricolage Grotesque"
font_body <- "Inter"
walk(c(font_title, font_body), require_font)

source_note <- "Data: Cited Feats open data (CC BY 4.0), version of 2026-10-10, via #TidyTuesday 2026 week 45 · Graphic: Deepali Kank"

export_plot <- function(plot, name) {
  out <- file.path(week_dir, "plots", name)
  ggsave(
    str_c(out, ".png"),
    plot,
    width = 1080,
    height = 1350,
    units = "px",
    dpi = 150,
    bg = "white",
    device = ragg::agg_png
  )
  ggsave(
    str_c(out, ".svg"),
    plot,
    width = 7.2,
    height = 9,
    bg = "white",
    device = svglite::svglite,
    web_fonts = map(c(font_title, font_body), svglite::fonts_as_import)
  )
}

# Texts ------------------------------------------------------------------

shown_word <- str_glue("<b style='color:{color_shown}'>shown</b>")
stated_word <- str_glue("<b style='color:{color_stated}'>stated</b>")

title_1 <- "The strongest carry the thickest files"
subtitle_1 <- str_glue(
  "Each bead is a ranked character, strongest on the left. Bead size is how many citations back ",
  "its placement; colour is how many were {shown_word} on page or screen rather than ",
  "{stated_word} by someone. The top tenth of each ladder averages ",
  "<b>{round(rank_bands[['top']], 1)}</b> citations, the bottom quarter <b>{round(rank_bands[['bottom']], 1)}</b>. ",
  "Franchises are sorted by how much they show."
)


title_2 <- "Punches are shown. Levels are told."
subtitle_2 <- str_glue(
  "Words from the claims behind {scales::comma(nrow(citations))} citations, placed by how much more often ",
  "they appear in {shown_word} evidence than in {stated_word} evidence. Fights, cuts, punches and ",
  "kills get depicted on the page; names, levels, ranks and techniques get announced."
)

title_3 <- "Who kills whom, up and down the ladder"
subtitle_3 <- str_glue(
  "Every death between two ranked characters in the franchises with five or more. Arcs ",
  "<b style='color:{color_ink}'>above</b> the ladder: the stronger killed the weaker. Arcs ",
  "<b style='color:{color_blood}'>below</b>: an uphill kill. Dashed: the death was later undone. ",
  "{scales::percent(uphill_share, 1)} of all ranked kills go uphill."
)

title_4 <- "Body counts, and the bodies that got back up"
subtitle_4 <- str_glue(
  "Recorded kills by the most prolific killers, one stroke per death. ",
  "<b style='color:{color_blood}'>Pink strokes</b> are deaths later undone. ",
  "Westeros keeps its dead; three of Scarlet Witch's four kills and all three of the Sentry's ",
  "were reversed."
)

title_5 <- "Is it the story, or the medium?"
subtitle_5 <- str_glue(
  "Citations behind each franchise's rankings, by the kind of work cited. Each pie splits ",
  "{shown_word} from {stated_word} evidence; its area is the number of citations. ",
  "Most franchises live in a single medium, so the two are hard to separate, but where a ",
  "franchise spans media the pattern holds: Westeros states ",
  "{scales::percent(mixed_contrasts |> filter(franchise == 'Westeros', type == 'novel') |> pull(stated_share), 1)} ",
  "of its novel citations and ",
  "{scales::percent(mixed_contrasts |> filter(franchise == 'Westeros', type == 'episode') |> pull(stated_share), 1)} ",
  "of its TV ones."
)

title_6 <- "Comic-book death, by the numbers"
subtitle_6 <- str_glue(
  "Share of recorded deaths later undone, in franchises with eight or more. ",
  "Tombstone colour shows how much of each franchise's ranking evidence is {shown_word} rather ",
  "than {stated_word}. Showing more doesn't mean killing for good: the two barely move together ",
  "(rank correlation {round(undone_shown_rho, 2)} across eight franchises)."
)

title_7 <- "Whose hands are the bloodiest?"
subtitle_7 <- str_glue(
  "Cited Feats is a fan-run site that ranks who is strongest inside {n_distinct(rankings$franchise_slug)} ",
  "fictional franchises, backing every placement with citations to a chapter, episode or scene. ",
  "It also logs who killed whom among its ranked characters: {nrow(deaths)} deaths so far, ",
  "{sum(deaths$undone)} of them later undone. In most franchises the killing is shared out; ",
  "in Solo Leveling, <b style='color:{color_killer}'>Sung Jinwoo</b> alone accounts for nearly a third of the dead."
)

title_8 <- "Climbing the ladder"
subtitle_8 <- str_glue(
  "Of the {verdict_counts[['upset']] + verdict_counts[['confirms']]} deaths where Cited Feats rules ",
  "on a fight between two ranked characters, <b style='color:{color_blood}'>",
  "{verdict_counts[['upset']]} ({scales::percent(upset_share, 1)})</b> are upsets: the killer ",
  "ranked lower than the victim. Each line climbs from the killer's rung to the victim's."
)

# Plots ------------------------------------------------------------------

theme_set(
  theme_minimal(
    base_size = 11,
    base_family = font_body,
    header_family = font_title,
    ink = color_ink,
    paper = "white"
  ) +
    theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(
        face = "bold",
        size = rel(1.85),
        margin = margin(b = 10)
      ),
      plot.subtitle = element_textbox_simple(
        colour = color_muted,
        lineheight = 1.25,
        margin = margin(b = 14)
      ),
      plot.caption = element_textbox_simple(
        colour = color_soft,
        size = rel(0.7),
        margin = margin(t = 12)
      ),
      panel.grid = element_blank(),
      axis.text = element_text(colour = color_muted),
      legend.position = "none",
      plot.margin = margin(20, 22, 14, 20)
    )
)

## 1 · Strings of power ----------------------------------------------------

p1 <- plot_data_1 |>
  ggplot(aes(x, franchise_label)) +
  annotate(
    "rect",
    xmin = -Inf,
    xmax = 0,
    ymin = -Inf,
    ymax = Inf,
    fill = "#f4f6f8"
  ) +
  geom_line(
    aes(group = franchise),
    data = \(d) filter(d, !is.na(rank)),
    colour = color_mid,
    linewidth = 0.35
  ) +
  geom_point(
    aes(size = citations, fill = share_shown),
    shape = 21,
    colour = "white",
    stroke = 0.4
  ) +
  geom_text(
    data = top_beads,
    aes(
      x = string_end + 1.3,
      label = str_glue("{name} · {citations}")
    ),
    hjust = 0,
    size = 7.3,
    size.unit = "pt",
    colour = color_muted
  ) +
  annotate(
    "text",
    x = offscale_x - 1.2,
    y = 21.65,
    label = "off-scale",
    size = 7.5,
    size.unit = "pt",
    colour = color_soft,
    fontface = "italic"
  ) +
  scale_fill_gradient2(
    low = color_stated,
    mid = color_mid,
    high = color_shown,
    midpoint = 0.5,
    labels = scales::label_percent(),
    name = "Share of citations shown"
  ) +
  scale_size_area(max_size = 7.5, breaks = c(1, 5, 10, 15), name = "Citations") +
  scale_x_continuous(
    breaks = c(1, 10, 20, 30),
    labels = c("#1\nstrongest", "10", "20", "30"),
    expand = expansion(add = c(0.4, 0.5))
  ) +
  coord_cartesian(xlim = c(NA, 47), clip = "off") +
  labs(
    x = NULL,
    y = NULL,
    title = title_1,
    subtitle = subtitle_1,
    caption = str_glue(
      "Off-scale entries are listed and argued but deliberately not ranked. Named: the most-cited ",
      "character and its citation count, where it has 9+. Ranks and grades are the site's ",
      "editorial judgements. {source_note}"
    )
  ) +
  guides(
    fill = guide_colourbar(
      barwidth = unit(110, "pt"),
      barheight = unit(5, "pt"),
      title.position = "top",
      order = 1
    ),
    size = guide_legend(
      title.position = "top",
      override.aes = list(fill = color_mid),
      order = 2
    )
  ) +
  theme(
    axis.text.y.left = element_markdown(colour = color_ink, size = rel(0.88)),
    axis.text.x = element_text(lineheight = 0.9, size = rel(0.82)),
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_text(size = rel(0.8), colour = color_muted),
    legend.text = element_text(size = rel(0.75), colour = color_muted),
    legend.margin = margin(b = 4)
  )

export_plot(p1, "01-strings-of-power")

## 2 · The language of proof ----------------------------------------------

p2 <- plot_data_2 |>
  ggplot(aes(log_odds, total)) +
  geom_tile(
    data = gradient_strip,
    aes(x, 8.6, fill = x),
    height = 0.05,
    width = diff(x_range_2) / 400 + 0.003,
    inherit.aes = FALSE
  ) +
  geom_vline(
    xintercept = 0,
    colour = color_grid,
    linewidth = 0.5,
    linetype = "22"
  ) +
  geom_text_repel(
    aes(label = word, size = total, colour = log_odds),
    family = font_body,
    fontface = "bold",
    force = 0.6,
    force_pull = 2,
    box.padding = 0.06,
    point.size = NA,
    segment.colour = color_grid,
    segment.size = 0.25,
    min.segment.length = 0.4,
    max.overlaps = Inf,
    max.iter = 50000,
    seed = 45
  ) +
  annotate(
    "richtext",
    x = c(x_range_2[2], x_range_2[1]),
    y = 7.6,
    hjust = c(1, 0),
    label = c(
      str_glue("<b style='color:{color_shown}'>shown more often →</b>"),
      str_glue("<b style='color:{color_stated}'>← stated more often</b>")
    ),
    size = 10 / .pt,
    fill = NA,
    label.colour = NA,
    label.padding = unit(0, "pt")
  ) +
  scale_fill_gradient2(
    low = color_stated,
    mid = "#eef0f2",
    high = color_shown,
    midpoint = 0
  ) +
  scale_colour_gradient2(
    low = color_stated,
    mid = "#8d99a4",
    high = color_shown,
    midpoint = 0,
    limits = c(-2.5, 2.5),
    oob = scales::squish
  ) +
  scale_size_continuous(range = c(3, 7.5), trans = "sqrt") +
  scale_x_continuous(
    breaks = c(-6, -4, -2, 0, 2, 4),
    labels = c("64×", "16×", "4×", "even", "4×", "16×"),
    limits = x_range_2,
    expand = expansion(0)
  ) +
  scale_y_log10(
    breaks = c(12, 25, 50, 100),
    labels = c("12 uses", "25", "50", "100"),
    limits = c(7.4, 120),
    expand = expansion(0)
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = "How much more often a word appears in one grade's claims than the other's",
    y = NULL,
    title = title_2,
    subtitle = subtitle_2,
    caption = str_glue(
      "Words used 12+ times in shown and stated claims; stop words and words from character names ",
      "removed. Higher and larger = used more often. 'AC' is armour class in Dungeons & Dragons. ",
      "{source_note}"
    )
  ) +
  theme(
    panel.grid.major.y = element_line(colour = "#f1f3f5"),
    axis.text.y = element_text(size = rel(0.75), colour = color_soft),
    axis.text.x = element_text(size = rel(0.8)),
    axis.title.x = element_text(
      size = rel(0.82),
      colour = color_muted,
      margin = margin(t = 6)
    )
  )

export_plot(p2, "02-language-of-proof")

## 3 · Kill web ------------------------------------------------------------

p3 <- plot_data_3 |>
  ggplot(aes(x, y)) +
  geom_hline(yintercept = 0, colour = color_mid, linewidth = 0.5) +
  geom_path(
    aes(
      group = kill_id,
      colour = uphill,
      linetype = undone,
      alpha = undone
    ),
    linewidth = 0.6,
    arrow = arrow(length = unit(3.5, "pt"), type = "closed", angle = 22)
  ) +
  geom_point(
    data = web_nodes,
    aes(rank, 0, size = kills),
    shape = 21,
    fill = color_ink,
    colour = "white",
    stroke = 0.6
  ) +
  geom_text_repel(
    data = web_labels,
    aes(rank, 0, label = label),
    bg.colour = "white",
    bg.r = 0.2,
    size = 7.3 / .pt,
    colour = color_ink,
    family = font_body,
    nudge_y = -0.24,
    direction = "x",
    segment.colour = color_mid,
    segment.size = 0.25,
    min.segment.length = 0.2,
    box.padding = 0.3,
    force = 3,
    seed = 45
  ) +
  facet_wrap(
    vars(franchise),
    ncol = 1,
    strip.position = "left"
  ) +
  scale_colour_manual(values = c(`FALSE` = color_ink, `TRUE` = color_blood)) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22")) +
  scale_alpha_manual(values = c(`FALSE` = 0.75, `TRUE` = 0.9)) +
  scale_size_area(max_size = 4.2, breaks = c(0, 1, 5, 10)) +
  scale_x_continuous(
    breaks = c(1, 10, 20, 30),
    labels = c("#1 strongest", "10", "20", "30"),
    limits = c(0.5, 36),
    expand = expansion(0)
  ) +
  scale_y_continuous(limits = c(-0.85, 1.05), expand = expansion(0)) +
  coord_cartesian(clip = "off") +
  labs(
    x = "Power rank within the franchise",
    y = NULL,
    title = title_3,
    subtitle = subtitle_3,
    caption = str_glue(
      "Arrows point from killer to victim; dots are characters, sized by kills. Labels give rank in ",
      "brackets. Only deaths where both killer and victim are ranked. {source_note}"
    )
  ) +
  theme(
    strip.text.y.left = element_text(
      angle = 0,
      hjust = 1,
      face = "bold",
      size = rel(0.95),
      colour = color_ink
    ),
    strip.placement = "outside",
    axis.text.y = element_blank(),
    axis.text.x = element_text(size = rel(0.8)),
    axis.title.x = element_text(
      hjust = 0,
      size = rel(0.82),
      colour = color_muted,
      margin = margin(t = 6)
    ),
    panel.spacing.y = unit(4, "pt")
  )

export_plot(p3, "03-kill-web")

## 4 · Tally of the dead ---------------------------------------------------

p4 <- plot_data_4 |>
  ggplot() +
  geom_segment(
    aes(
      x = x,
      xend = xend,
      y = y,
      yend = yend,
      colour = is_undone
    ),
    linewidth = 1.05,
    lineend = "round"
  ) +
  geom_richtext(
    data = tally_counts,
    aes(x = x, y = row, label = count_label),
    hjust = 0,
    size = 8.5 / .pt,
    colour = color_muted,
    fill = NA,
    label.colour = NA,
    label.padding = unit(0, "pt")
  ) +
  scale_colour_manual(values = c(`FALSE` = color_ink, `TRUE` = color_blood)) +
  scale_y_continuous(
    breaks = tally_killers$row,
    labels = tally_killers$label,
    expand = expansion(add = 0.7)
  ) +
  scale_x_continuous(limits = c(-0.8, 19), expand = expansion(0)) +
  labs(
    x = NULL,
    y = NULL,
    title = title_4,
    subtitle = subtitle_4,
    caption = str_glue(
      "Killers with 4+ recorded kills, plus any with 2+ undone; # is power rank within the franchise. ",
      "Kills include unranked victims, such as whole armies or cities. Only deaths recorded against ranked ",
      "characters, so counts are not complete for any franchise. {source_note}"
    )
  ) +
  theme(
    axis.text.x = element_blank(),
    axis.text.y.left = element_markdown(
      colour = color_ink,
      hjust = 1,
      lineheight = 1.05,
      size = rel(0.9)
    )
  )

export_plot(p4, "04-tally-of-the-dead")

## 5 · Evidence by franchise and medium ------------------------------------

p5 <- plot_data_5 |>
  ggplot() +
  geom_tile(
    data = franchise_stated,
    aes(x = 3.5 * pie_col_gap, y = row),
    width = 6.2 * pie_col_gap,
    height = 0.96,
    fill = "#f6f7f9"
  ) +
  ggforce::geom_arc_bar(
    aes(
      x0 = col,
      y0 = row,
      r0 = 0,
      r = r,
      amount = n,
      fill = grade
    ),
    stat = "pie",
    colour = "white",
    linewidth = 0.25
  ) +
  geom_richtext(
    data = pie_col_labels,
    aes(x = col, y = nrow(franchise_stated) + 1.25, label = label),
    vjust = 0,
    size = 8 / .pt,
    lineheight = 1.05,
    colour = color_ink,
    fill = NA,
    label.colour = NA
  ) +
  scale_fill_manual(
    values = c(shown = color_shown, stated = color_stated, scaled = "#b8c0c7")
  ) +
  scale_x_continuous(
    limits = c(0.4, 6.6) * pie_col_gap,
    expand = expansion(0)
  ) +
  scale_y_continuous(
    breaks = pie_row_labels$row,
    labels = pie_row_labels$label,
    limits = c(0.45, nrow(franchise_stated) + 2.9),
    expand = expansion(0)
  ) +
  coord_fixed(clip = "off") +
  labs(
    x = NULL,
    y = NULL,
    title = title_5,
    subtitle = subtitle_5,
    caption = str_glue(
      "Franchises sorted by share stated (amber %, next to each name); column headers give the share ",
      "stated in each medium overall. Citations for ranked entries only; armament ladders excluded. ",
      "{source_note}"
    )
  ) +
  theme(
    axis.text.x = element_blank(),
    axis.text.y.left = element_markdown(colour = color_ink, size = rel(0.85)),
    plot.subtitle = element_textbox_simple(
      colour = color_muted,
      lineheight = 1.25,
      size = rel(0.95),
      margin = margin(b = 4)
    )
  )

export_plot(p5, "05-story-or-medium")

## 6 · Tombstones ----------------------------------------------------------

p6_main <- plot_data_6 |>
  ggplot() +
  annotate(
    "rect",
    xmin = -Inf,
    xmax = Inf,
    ymin = tomb_y_range[1],
    ymax = 0,
    fill = "#eef1ec"
  ) +
  geom_polygon(
    data = tomb_shapes,
    aes(px, py, group = franchise, fill = shown_share),
    colour = color_ink,
    linewidth = 0.35
  ) +
  geom_text(
    aes(x, undone_share + tomb_ry * 0.2 + 0.012, label = scales::percent(undone_share, 1)),
    vjust = 0,
    family = font_title,
    fontface = "bold",
    size = 15,
    size.unit = "pt",
    colour = color_ink
  ) +
  geom_text(
    aes(
      x,
      pmax(undone_share, 0.012) / 2,
      label = if_else(undone_share > 0.07, str_glue("{undone}\nof {deaths}"), NA),
      colour = if_else(shown_share < 0.62, color_ink, "white")
    ),
    lineheight = 0.9,
    size = 8.5,
    size.unit = "pt",
    fontface = "bold",
    na.rm = TRUE
  ) +
  geom_text(
    aes(x, -0.012, label = str_wrap(franchise, 10)),
    vjust = 1,
    lineheight = 0.9,
    size = 8.5,
    size.unit = "pt",
    colour = color_ink,
    fontface = "bold"
  ) +
  geom_text(
    aes(
      x,
      -0.036,
      label = if_else(undone_share > 0.07, "", str_glue("{undone} of {deaths}"))
    ),
    vjust = 1,
    size = 7.5,
    size.unit = "pt",
    colour = color_soft
  ) +
  scale_fill_gradient2(
    low = color_stated,
    mid = color_mid,
    high = color_shown,
    midpoint = 0.5,
    limits = c(0.3, 0.9),
    labels = scales::label_percent(),
    name = "Ranking evidence shown"
  ) +
  scale_colour_identity() +
  scale_x_continuous(limits = tomb_x_range, expand = expansion(0)) +
  scale_y_continuous(limits = tomb_y_range, expand = expansion(0)) +
  coord_cartesian(clip = "off") +
  guides(
    fill = guide_colourbar(
      barwidth = unit(140, "pt"),
      barheight = unit(5, "pt"),
      title.position = "top"
    )
  ) +
  labs(
    title = title_6,
    subtitle = subtitle_6,
    caption = str_glue(
      "Undone = the character came back or the timeline changed. Deaths are only those recorded ",
      "against ranked characters. Inset: each dot is a franchise. {source_note}"
    )
  ) +
  theme(
    aspect.ratio = tomb_aspect,
    axis.text = element_blank(),
    axis.title = element_blank(),
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_text(size = rel(0.8), colour = color_muted),
    legend.text = element_text(size = rel(0.75), colour = color_muted)
  )

p6_inset <- plot_data_6 |>
  ggplot(aes(shown_share, undone_share)) +
  geom_point(aes(fill = shown_share), shape = 21, size = 2.6, colour = color_ink, stroke = 0.3) +
  geom_text(
    aes(label = franchise),
    data = \(d) filter(d, franchise %in% c("Marvel", "Westeros", "Star Wars", "Solo Leveling")),
    size = 6.5,
    size.unit = "pt",
    colour = color_muted,
    vjust = -0.9
  ) +
  scale_fill_gradient2(
    low = color_stated,
    mid = color_mid,
    high = color_shown,
    midpoint = 0.5,
    limits = c(0.3, 0.9)
  ) +
  scale_x_continuous(
    labels = scales::label_percent(),
    limits = c(0.44, 0.84),
    breaks = c(0.5, 0.6, 0.7, 0.8)
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 0.32),
    breaks = c(0, 0.1, 0.2, 0.3)
  ) +
  labs(x = "Evidence shown", y = "Deaths undone") +
  theme_minimal(base_size = 7, base_family = font_body, ink = color_ink) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#eef0f2"),
    axis.title = element_text(colour = color_muted, size = 6.5),
    axis.text = element_text(colour = color_soft, size = 6),
    plot.background = element_rect(fill = "white", colour = color_grid)
  )

p6 <- p6_main +
  patchwork::inset_element(
    p6_inset,
    left = 0.01,
    bottom = 0.5,
    right = 0.45,
    top = 1,
    align_to = "panel"
  )

export_plot(p6, "06-comic-book-death")

## 7 · Death sunflowers ----------------------------------------------------

p7 <- plot_data_7 |>
  ggplot(aes(x, y)) +
  geom_tile(
    data = plot_portraits_7,
    aes(x, y, width = tile, height = tile, fill = I(hex)),
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_path(
    data = plot_portraits_7 |>
      distinct(strip) |>
      cross_join(tibble(t = seq(0, 2 * pi, length.out = 120))),
    aes(portrait_radius * cos(t), portrait_radius * sin(t)),
    inherit.aes = FALSE,
    colour = color_ink,
    linewidth = 0.35
  ) +
  geom_point(
    aes(fill = is_top, colour = undone, stroke = if_else(undone, 1.1, 0.4)),
    shape = 21,
    size = 2.1
  ) +
  facet_wrap(vars(strip), ncol = 4) +
  scale_fill_manual(
    values = c(`TRUE` = color_killer, `FALSE` = "#c9d0d6"),
    labels = c(`TRUE` = "Killed by the top killer", `FALSE` = "Killed by someone else"),
    breaks = c("TRUE", "FALSE"),
    name = NULL
  ) +
  scale_colour_manual(
    values = c(`TRUE` = color_revived, `FALSE` = "white"),
    labels = c(`TRUE` = "Death later undone"),
    breaks = "TRUE",
    name = NULL
  ) +
  guides(
    fill = guide_legend(override.aes = list(size = 3.2, colour = "white", stroke = 0.4), order = 1),
    colour = guide_legend(override.aes = list(size = 3.2, fill = "#c9d0d6", stroke = 1.1), order = 2)
  ) +
  scale_x_continuous(limits = c(-8.8, 8.8)) +
  scale_y_continuous(limits = c(-8.8, 8.8)) +
  coord_cartesian(clip = "off") +
  labs(
    title = title_7,
    subtitle = subtitle_7,
    caption = str_glue(
      "Each top killer is ringed by their franchise's recorded deaths, one dot each, with their own kills innermost. ",
      "Portraits: Wikipedia and Fandom wiki thumbnails, © their owners. ",
      "Franchises with 3+ recorded deaths. Ties for top killer are broken by undone kills, then name. ",
      "Deaths are only those recorded against ranked characters. {source_note}"
    )
  ) +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    aspect.ratio = 1,
    legend.position = "top",
    legend.justification = "left",
    legend.location = "plot",
    legend.text = element_text(size = rel(0.78), colour = color_muted),
    legend.key.spacing.x = unit(4, "pt"),
    legend.margin = margin(0, 0, 6, 0),
    strip.text = element_markdown(
      hjust = 0,
      vjust = 1,
      size = rel(0.74),
      lineheight = 1.15,
      colour = color_ink,
      margin = margin(b = 4)
    ),
    panel.spacing.y = unit(8, "pt"),
    panel.spacing.x = unit(10, "pt")
  )

export_plot(p7, "07-death-sunflowers")

## 8 · Upsets on the ladder ------------------------------------------------

p8 <- plot_data_8 |>
  ggplot() +
  geom_segment(
    data = ladder_rungs,
    aes(x = 0, xend = 1, y = rank, yend = rank),
    colour = "#eceff2",
    linewidth = 1.6
  ) +
  annotate(
    "segment",
    x = c(0, 1),
    xend = c(0, 1),
    y = 0.4,
    yend = 18.6,
    colour = "#b9c2ca",
    linewidth = 2.4,
    lineend = "round"
  ) +
  geom_text(
    data = ladder_rungs,
    aes(x = 0.5, y = rank, label = if_else(rank %in% c(1, 5, 10, 15), str_glue("#{rank}"), NA)),
    size = 7,
    size.unit = "pt",
    colour = color_soft,
    vjust = -0.5,
    na.rm = TRUE
  ) +
  geom_segment(
    aes(
      x = 0,
      xend = 1,
      y = killer_rank,
      yend = victim_rank,
      linewidth = climb
    ),
    colour = color_blood,
    alpha = 0.55,
    lineend = "round"
  ) +
  geom_point(aes(0, killer_rank), size = 2.6, colour = color_stated) +
  geom_point(aes(1, victim_rank), size = 2.6, colour = color_blood) +
  geom_text_repel(
    aes(0, killer_rank, label = str_glue("{killer} #{killer_rank}")),
    direction = "y",
    xlim = c(-Inf, -0.05),
    hjust = 1,
    nudge_x = -0.06,
    size = 7.6 / .pt,
    colour = color_ink,
    segment.colour = color_mid,
    segment.size = 0.25,
    box.padding = 0.12,
    seed = 45
  ) +
  geom_text_repel(
    aes(1, victim_rank, label = str_glue("#{victim_rank} {victim} · {franchise}")),
    direction = "y",
    xlim = c(1.05, Inf),
    hjust = 0,
    nudge_x = 0.06,
    size = 7.6 / .pt,
    colour = color_ink,
    segment.colour = color_mid,
    segment.size = 0.25,
    box.padding = 0.12,
    seed = 45
  ) +
  annotate(
    "text",
    x = c(0, 1),
    y = 19.3,
    label = c("KILLER", "VICTIM"),
    size = 8,
    size.unit = "pt",
    fontface = "bold",
    colour = c(color_stated, color_blood)
  ) +
  scale_linewidth_continuous(range = c(0.5, 2.6)) +
  scale_y_reverse(limits = c(19.7, -0.6), expand = expansion(0)) +
  scale_x_continuous(limits = c(-1.15, 2.25), expand = expansion(0)) +
  labs(
    title = title_8,
    subtitle = subtitle_8,
    caption = str_glue(
      "Rungs are power ranks within each franchise, #1 = strongest. Line width = ranks climbed. ",
      "Verdicts are from the site's matchup pages. {source_note}"
    )
  ) +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank()
  )

export_plot(p8, "08-climbing-the-ladder")
