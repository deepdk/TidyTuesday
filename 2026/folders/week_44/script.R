# TidyTuesday 2026 · Week 44 · Grambank
# Run from the repository root, week-44/, or week-44/source/.
# Derived chart data stays in memory; only plots are written.

# Packages ---------------------------------------------------------------

library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggtext)
library(patchwork)
library(systemfonts)

# Data -------------------------------------------------------------------

week_dir <- c("weeks/2026/week-44", ".", "..") |>
  keep(\(d) dir.exists(file.path(d, "data/raw"))) |>
  first()

languages <- read_csv(
  file.path(week_dir, "data/raw/grambank_languages.csv"),
  show_col_types = FALSE
)
parameters <- read_csv(
  file.path(week_dir, "data/raw/grambank_parameters.csv"),
  show_col_types = FALSE
)
values <- read_csv(
  file.path(week_dir, "data/raw/grambank_values.csv"),
  show_col_types = FALSE
)

# 189 of 195 features are binary (0 = absent, 1 = present); multi-state
# features have feature-specific codes, so they are left out throughout.
binary_values <- values |>
  filter(n_distinct(value) == 2, .by = parameter_id) |>
  select(language_id, parameter_id, value)

world <- ne_countries(scale = 110, returnclass = "sf") |>
  filter(admin != "Antarctica") |>
  st_transform("+proj=eqearth")

to_points <- function(df) {
  df |>
    filter(!is.na(longitude), !is.na(latitude)) |>
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    st_transform("+proj=eqearth")
}

macroarea_levels <- c(
  "Africa",
  "Eurasia",
  "Papunesia",
  "Australia",
  "North America",
  "South America"
)

## 1 · Word order direction ------------------------------------------------
# Grambank flags 11 binary features as word-order diagnostics: 1 = the
# feature points to head-initial order (e.g. prepositions, verb-initial),
# 0 = head-final order (e.g. postpositions, verb-final). Score = share of
# present diagnostics that are head-initial. Languages need at least 6
# coded diagnostics and at least one present.

word_order_scores <- binary_values |>
  inner_join(
    parameters |>
      filter(!is.na(word_order)) |>
      select(parameter_id, word_order),
    by = join_by(parameter_id)
  ) |>
  summarise(
    n_coded = n(),
    head_initial = sum(value == 1 & word_order == 1),
    head_final = sum(value == 1 & word_order == 0),
    .by = language_id
  ) |>
  filter(n_coded >= 6, head_initial + head_final > 0) |>
  mutate(score = head_initial / (head_initial + head_final)) |>
  inner_join(languages, by = join_by(language_id))

plot_data_1 <- word_order_scores |>
  arrange(abs(score - 0.5)) |>
  to_points()

plot_data_1_bars <- word_order_scores |>
  filter(macroarea %in% macroarea_levels) |>
  mutate(
    direction = case_when(
      score >= 2 / 3 ~ "Mostly head-initial",
      score <= 1 / 3 ~ "Mostly head-final",
      .default = "Mixed"
    )
  ) |>
  count(macroarea, direction) |>
  mutate(share = n / sum(n), .by = macroarea) |>
  mutate(
    macroarea = fct_reorder(
      macroarea,
      share * (direction == "Mostly head-initial"),
      .fun = max
    ),
    direction = factor(
      direction,
      c("Mostly head-final", "Mixed", "Mostly head-initial")
    )
  )

## 2 · Inclusive vs exclusive "we" (GB028) ---------------------------------

clusivity <- binary_values |>
  filter(parameter_id == "GB028") |>
  inner_join(languages, by = join_by(language_id)) |>
  mutate(has_clusivity = value == 1)

plot_data_2 <- clusivity |>
  arrange(has_clusivity) |>
  to_points()

plot_data_2_bars <- clusivity |>
  filter(macroarea %in% macroarea_levels) |>
  summarise(share = mean(has_clusivity), n = n(), .by = macroarea) |>
  mutate(macroarea = fct_reorder(macroarea, share))

## 3 · Familiar features by macroarea -------------------------------------

feature_labels <- c(
  GB333 = "Decimal (base-10) numerals",
  GB158 = "Verbs can be reduplicated",
  GB044 = "Plural marked on nouns",
  GB074 = "Prepositions",
  GB083 = "Past tense marked on the verb",
  GB028 = "Inclusive vs exclusive 'we'",
  GB118 = "Serial verb constructions",
  GB257 = "Yes/no questions by intonation alone",
  GB070 = "Case marking on nouns",
  GB020 = "Definite articles ('the')",
  GB030 = "He vs she in pronouns",
  GB131 = "Verb-first word order"
)

plot_data_3 <- binary_values |>
  filter(parameter_id %in% names(feature_labels)) |>
  inner_join(languages, by = join_by(language_id)) |>
  filter(macroarea %in% macroarea_levels) |>
  summarise(
    share = mean(value == 1),
    n = n(),
    .by = c(parameter_id, macroarea)
  ) |>
  mutate(
    feature = feature_labels[parameter_id],
    overall = weighted.mean(share, n),
    .by = parameter_id
  ) |>
  mutate(
    feature = fct_reorder(feature, overall),
    macroarea = factor(macroarea, macroarea_levels),
    label_colour = if_else(share > 0.55, "white", "#1e2a33")
  )

## 4 · Shared grammar within families -------------------------------------
# Pairwise agreement = share of jointly coded binary features with the same
# value; pairs need at least 50 jointly coded features. The baseline is a
# random sample of cross-family pairs.

feature_matrix <- binary_values |>
  pivot_wider(names_from = parameter_id, values_from = value) |>
  column_to_rownames("language_id") |>
  as.matrix()

pair_agreement <- function(ids, min_shared = 50) {
  x <- feature_matrix[ids, , drop = FALSE]
  coded <- !is.na(x) * 1
  present <- (x == 1 & !is.na(x)) * 1
  absent <- (x == 0 & !is.na(x)) * 1
  shared <- tcrossprod(coded)
  same <- tcrossprod(present) + tcrossprod(absent)
  keep <- upper.tri(shared) & shared >= min_shared
  tibble(
    lang_a = ids[row(shared)[keep]],
    lang_b = ids[col(shared)[keep]],
    agreement = same[keep] / shared[keep]
  )
}

coded_languages <- languages |>
  filter(language_id %in% rownames(feature_matrix))

big_families <- coded_languages |>
  filter(!is.na(family_name)) |>
  count(family_name) |>
  filter(n >= 20)

family_pairs <- big_families$family_name |>
  map(\(fam) {
    coded_languages |>
      filter(family_name == fam) |>
      pull(language_id) |>
      pair_agreement() |>
      mutate(family_name = fam)
  }) |>
  list_rbind()

set.seed(2026)
baseline_pairs <- coded_languages |>
  filter(!is.na(family_name)) |>
  slice_sample(n = 800) |>
  pull(language_id) |>
  pair_agreement() |>
  left_join(
    coded_languages |> select(lang_a = language_id, fam_a = family_name),
    by = join_by(lang_a)
  ) |>
  left_join(
    coded_languages |> select(lang_b = language_id, fam_b = family_name),
    by = join_by(lang_b)
  ) |>
  filter(fam_a != fam_b)

baseline_median <- median(baseline_pairs$agreement)

plot_data_4 <- family_pairs |>
  summarise(
    q25 = quantile(agreement, 0.25),
    median = median(agreement),
    q75 = quantile(agreement, 0.75),
    n_pairs = n(),
    .by = family_name
  ) |>
  left_join(big_families, by = join_by(family_name)) |>
  mutate(
    family_label = str_glue(
      "{family_name} <span style='color:#7a8892'>({n})</span>"
    ),
    family_label = fct_reorder(family_label, median)
  )

# Miscs ------------------------------------------------------------------

color_ink <- "#1e2a33"
color_muted <- "#1e2a33"
color_grid <- "#e4e8eb"
color_land <- "#eef1f3"
color_border <- "#a3adb5"
color_head_initial <- "#006e90"
color_head_final <- "#f18f01"
color_mixed <- "#d9dde1"
color_yes <- "#6b46c1"
color_no <- "#b8c0c7"

# Google Fonts via systemfonts: downloaded once to ~/fonts if missing, then
# rendered natively by ragg. (showtext broke word spacing in ggtext textboxes.)
font_title <- "Bricolage Grotesque"
font_body <- "Inter"
walk(c(font_title, font_body), require_font)

source_note <- "Data: Grambank v1.0.3 (Skirgård et al. 2023, CC BY 4.0) via #TidyTuesday 2026 week 44 · Graphic: Deepali Kank"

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
  # SVG keeps live text and imports the Google Fonts, so it renders anywhere.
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

title_1 <- "Where the verb leads, and where it waits"
subtitle_1 <- str_glue(
  "Each dot is one of {comma(nrow(word_order_scores))} languages, coloured by how many of its word-order ",
  "diagnostics point <b style='color:{color_head_initial}'>head-initial</b> (prepositions, verb before object) ",
  "vs <b style='color:{color_head_final}'>head-final</b> (postpositions, verb last). ",
  "Africa and the Pacific lean initial; Eurasia and South America lean final.",
  comma = scales::comma
)

title_2 <- "Two words for 'we'"
subtitle_2 <- str_glue(
  "<b style='color:{color_yes}'>{scales::percent(mean(clusivity$has_clusivity))}</b> of the ",
  "{scales::comma(nrow(clusivity))} languages coded split 'we' into <i>inclusive</i> (you and me) and ",
  "<i>exclusive</i> (me and them, not you). English doesn't, and neither do most languages of Europe and Africa. ",
  "Papunesia and Australia mostly do."
)

title_3 <- "Grammar that feels universal is regional"
subtitle_3 <- str_glue(
  "Share of coded languages in each macroarea with the feature. Definite articles, he/she pronouns and ",
  "noun case feel normal to European-language speakers, but each is a minority pattern worldwide. ",
  "Features sorted by global share."
)

title_4 <- "Relatives share more of their grammar"
subtitle_4 <- str_glue(
  "Share of binary features with the same value for two languages, across every pair within each family ",
  "of 20+ languages. Bars span the middle half of pairs; dots mark the median. ",
  "Unrelated pairs from different families agree on a median of ",
  "<b>{scales::percent(baseline_median, 0.1)}</b> (dashed line)."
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
        size = rel(1.9),
        margin = margin(b = 14)
      ),
      plot.subtitle = element_textbox_simple(
        colour = color_muted,
        lineheight = 1.25,
        margin = margin(b = 12)
      ),
      plot.caption = element_textbox_simple(
        colour = color_muted,
        size = rel(0.72),
        margin = margin(t = 12)
      ),
      panel.grid = element_line(colour = color_grid),
      panel.grid.minor = element_blank(),
      axis.text = element_text(colour = color_muted),
      legend.position = "top",
      legend.justification = "left",
      plot.margin = margin(20, 20, 14, 20)
    )
)

theme_map <- theme_void(
  base_size = 11,
  base_family = font_body,
  ink = color_ink,
  paper = "white"
) +
  theme(legend.position = "none")

## 1 · Word order map ------------------------------------------------------

map_1 <- plot_data_1 |>
  ggplot() +
  geom_sf(
    data = world,
    fill = color_land,
    colour = color_border,
    linewidth = 0.25
  ) +
  geom_sf(aes(colour = score), size = 0.8, alpha = 0.85) +
  scale_colour_gradient2(
    low = color_head_final,
    mid = color_mixed,
    high = color_head_initial,
    midpoint = 0.5
  ) +
  coord_sf(expand = FALSE) +
  theme_map

bars_1 <- plot_data_1_bars |>
  ggplot(aes(share, macroarea, fill = direction)) +
  geom_col(width = 0.7) +
  scale_fill_manual(
    values = c(
      "Mostly head-final" = color_head_final,
      "Mixed" = color_mixed,
      "Mostly head-initial" = color_head_initial
    ),
    name = NULL
  ) +
  scale_x_continuous(labels = scales::label_percent(), expand = expansion(0)) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major.y = element_blank(), legend.key.size = unit(10, "pt"))

p1 <- (free(map_1) / bars_1) +
  plot_layout(heights = c(1.15, 1)) +
  plot_annotation(
    title = title_1,
    subtitle = subtitle_1,
    caption = str_glue(
      "Score = head-initial ÷ all present diagnostics (11 Grambank word-order features); ",
      "mostly = 2/3+. {source_note}"
    )
  )

export_plot(p1, "01-word-order-map")

## 2 · Clusivity map -------------------------------------------------------

map_2 <- plot_data_2 |>
  ggplot() +
  geom_sf(
    data = world,
    fill = color_land,
    colour = color_border,
    linewidth = 0.25
  ) +
  geom_sf(aes(colour = has_clusivity), size = 0.8, alpha = 0.85) +
  scale_colour_manual(values = c(`TRUE` = color_yes, `FALSE` = color_no)) +
  coord_sf(expand = FALSE) +
  theme_map

bars_2 <- plot_data_2_bars |>
  ggplot(aes(share, macroarea)) +
  geom_col(aes(x = 1), fill = color_grid, width = 0.7) +
  geom_col(fill = color_yes, width = 0.7) +
  geom_text(
    aes(label = scales::percent(share, 1)),
    hjust = -0.15,
    size = 10,
    size.unit = "pt",
    colour = color_ink,
    fontface = "bold"
  ) +
  geom_text(
    aes(x = 1, label = str_glue("n = {n}")),
    hjust = 1.1,
    size = 8.5,
    size.unit = "pt",
    colour = color_muted
  ) +
  scale_x_continuous(
    labels = scales::label_percent(),
    expand = expansion(0),
    limits = c(0, 1)
  ) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid = element_blank(), axis.text.x = element_blank())

p2 <- (free(map_2) / bars_2) +
  plot_layout(heights = c(1.15, 1)) +
  plot_annotation(
    title = title_2,
    subtitle = subtitle_2,
    caption = str_glue(
      "<span style='color:{color_yes}'>●</span> distinguishes inclusive/exclusive (Grambank GB028) · ",
      "<span style='color:{color_no}'>●</span> does not. {source_note}"
    )
  )

export_plot(p2, "02-inclusive-we-map")

## 3 · Feature heatmap -----------------------------------------------------

p3 <- plot_data_3 |>
  ggplot(aes(macroarea, feature, fill = share)) +
  geom_tile(colour = "white", linewidth = 1.2) +
  geom_text(
    aes(label = scales::percent(share, 1), colour = label_colour),
    size = 9,
    size.unit = "pt"
  ) +
  scale_colour_identity() +
  scale_fill_gradient(
    low = "#f1f4f6",
    high = color_yes,
    limits = c(0, 1),
    labels = scales::label_percent(),
    name = "Share with the feature"
  ) +
  scale_x_discrete(position = "top", labels = \(x) str_replace(x, " ", "\n")) +
  labs(
    x = NULL,
    y = NULL,
    title = title_3,
    subtitle = subtitle_3,
    caption = str_glue(
      "Shares exclude languages where the feature is uncoded. {source_note}"
    )
  ) +
  guides(
    fill = guide_colourbar(
      barwidth = unit(160, "pt"),
      barheight = unit(6, "pt"),
      title.position = "top"
    )
  ) +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_text(colour = color_ink),
    axis.text.x.top = element_text(
      colour = color_ink,
      face = "bold",
      lineheight = 0.95
    )
  )

export_plot(p3, "03-features-by-macroarea")

## 4 · Family agreement ----------------------------------------------------

p4 <- plot_data_4 |>
  ggplot(aes(y = family_label)) +
  geom_vline(
    xintercept = baseline_median,
    linetype = "dashed",
    colour = color_muted
  ) +
  geom_segment(
    aes(x = q25, xend = q75),
    linewidth = 3.2,
    colour = "#cfc4ea",
    lineend = "round"
  ) +
  geom_point(aes(x = median), size = 3, colour = color_yes) +
  annotate(
    "text",
    x = baseline_median,
    y = I(0.99),
    vjust = 1,
    hjust = 1.08,
    label = "Unrelated pairs",
    size = 9,
    size.unit = "pt",
    colour = color_muted
  ) +
  scale_x_continuous(
    labels = scales::label_percent(),
    limits = c(0.6, 0.9),
    breaks = seq(0.6, 0.9, 0.05)
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = "Features in agreement between two languages",
    y = NULL,
    title = title_4,
    subtitle = subtitle_4,
    caption = str_glue(
      "Family size (languages) in brackets. Pairs need 50+ jointly coded features. {source_note}"
    )
  ) +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y.left = element_markdown(colour = color_ink),
    axis.title.x = element_text(
      hjust = 0,
      colour = color_muted,
      size = rel(0.9)
    )
  )

export_plot(p4, "04-family-agreement")
