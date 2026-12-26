# Packages ---------------------------------------------------------------
library(tidyverse)
library(countrycode)
library(ggforce)
library(cowplot)
library(showtext)

# Data -------------------------------------------------------------------
week_dir <- c("weeks/2026/week-41", ".", "..")[
  file.exists(file.path(c("weeks/2026/week-41", ".", ".."),
                       "data/raw/frogs_and_toads_amphibiaweb.csv"))
][1]
stopifnot(!is.na(week_dir))
frogs_and_toads_amphibiaweb <- read_csv(
  file.path(week_dir, "data/raw/frogs_and_toads_amphibiaweb.csv"),
  show_col_types = FALSE
)
frogs <- frogs_and_toads_amphibiaweb
stopifnot(nrow(frogs) == 8018, !anyDuplicated(frogs$amphib_id),
          !anyNA(frogs$family), !anyNA(frogs$genus))

# Native occurrences only; discard empty tokens and duplicate species/country pairs.
ranges <- frogs |>
  select(amphib_id, isocc) |>
  separate_longer_delim(isocc, delim = ",") |>
  mutate(code = str_trim(isocc)) |>
  filter(!is.na(code), code != "") |>
  distinct(amphib_id, code)
range_counts <- ranges |> count(amphib_id, name = "countries")
stopifnot(all(str_detect(ranges$code, "^[A-Z]{2}$")),
          nrow(range_counts) == 7987)

# Miscs ------------------------------------------------------------------
# Register installed fonts directly, so rendering does not depend on the
# operating system's font cache. showtext embeds glyph outlines in SVG exports.
font_dir <- path.expand("~/Library/Fonts")
font_title <- "w41_alpina"
font_body <- "w41_google_sans"
font_files <- file.path(font_dir, c(
  "GT-Alpina-Standard-Regular.otf", "GT-Alpina-Standard-Bold.otf",
  "GoogleSansFlex_24pt-Regular.ttf", "GoogleSansFlex_24pt-Bold.ttf"
))
if (all(file.exists(font_files))) {
  sysfonts::font_add(font_title, regular = font_files[1], bold = font_files[2])
  sysfonts::font_add(font_body, regular = font_files[3], bold = font_files[4])
} else {
  message("Custom fonts unavailable: using the device's serif and sans fonts.")
  font_title <- "serif"
  font_body <- "sans"
}
# cowplot measures labels on a temporary device; activate showtext there too.
cowplot::set_null_device(function(width, height) {
  cowplot::png_null_device(width, height)
  showtext::showtext_begin()
})
showtext_auto()
showtext_opts(dpi = 96)
color_ink <- "#183C32"
color_forest <- "#286B50"
color_pale <- "#DFEAD8"
color_blue <- "#507D99"
color_gold <- "#C6973B"
color_purple <- "#8C7A9D"
color_missing <- "#C8CDCA"
color_muted <- "#5C6E64"
frog_image <- file.path(week_dir, "assets/frog-illustration.png")
stopifnot(file.exists(frog_image))
plot_dir <- file.path(week_dir, "plots")
dir.create(plot_dir, showWarnings = FALSE)

# Texts ------------------------------------------------------------------
source_note <- "AmphibiaWeb / TidyTuesday, 13 Oct 2026  •  Deepali Kank"
art_note <- "AI-generated frog illustration; decorative, not a species identification."

# One shared theme and one reusable composition for the illustrated header.
theme_set(theme_minimal(base_size = 12, base_family = font_body, paper = "white") +
  theme(text = element_text(color = color_ink),
        axis.text = element_text(color = color_ink),
        panel.grid = element_blank(),
        legend.title = element_text(size = 11),
        legend.text = element_text(size = 10),
        legend.position = "bottom",
        plot.margin = margin(8, 12, 8, 12)))

illustrated_chart <- function(plot, title, subtitle, note, number) {
  ggdraw() +
    draw_plot(plot, x = 0.025, y = 0.115, width = 0.95, height = 0.71) +
    draw_label(paste0("AMPHIBIAWEB  /  FIELD NOTES ", number), x = 0.045, y = 0.965,
               hjust = 0, fontfamily = font_body, size = 10, color = color_forest) +
    draw_label(title, x = 0.045, y = 0.916, hjust = 0,
               fontfamily = font_title, size = 29, color = color_ink) +
    draw_label(subtitle, x = 0.045, y = 0.86, hjust = 0, lineheight = 1.15,
               fontfamily = font_body, size = 11.5, color = color_muted) +
    draw_image(frog_image, x = 0.83, y = 0.835, width = 0.145, height = 0.145) +
    draw_label(note, x = 0.045, y = 0.085, hjust = 0, lineheight = 1.15,
               fontfamily = font_body, size = 10, color = color_muted) +
    draw_label(source_note, x = 0.045, y = 0.037, hjust = 0,
               fontfamily = font_body, size = 9, color = color_ink) +
    draw_label(art_note, x = 0.045, y = 0.017, hjust = 0,
               fontfamily = font_body, size = 7.5, color = color_muted) +
    theme(plot.background = element_rect(fill = "white", color = NA))
}

# DPI must match showtext for correct text sizes in raster output.
save_chart <- function(plot, name, width = 12, height = 10) {
  showtext_opts(dpi = 300)
  ggsave(file.path(plot_dir, paste0(name, ".png")), plot = plot,
         width = width, height = height, units = "in", dpi = 300, bg = "white")
  ggsave(file.path(plot_dir, paste0(name, ".svg")), plot = plot,
         width = width, height = height, units = "in", bg = "white")
  showtext_opts(dpi = 96)
}

# Plots ------------------------------------------------------------------
# 1. The family pond: circle AREA encodes species, shade encodes concentration.
# Packing positions have no geographic or evolutionary meaning.
plot_data <- frogs |>
  count(family, genus, name = "n_species") |>
  summarise(species = sum(n_species), largest_genus = max(n_species), .by = family) |>
  mutate(concentration = largest_genus / species) |>
  arrange(desc(species), family)
stopifnot(sum(plot_data$species) == nrow(frogs), nrow(plot_data) == 57,
          all(plot_data$concentration > 0 & plot_data$concentration <= 1))
layout <- packcircles::circleProgressiveLayout(plot_data$species, sizetype = "area")
plot_data <- bind_cols(plot_data, as_tibble(layout)) |>
  mutate(label = if_else(row_number() <= 8,
                        paste0(family, "\n", scales::comma(species)), ""))
p <- plot_data |>
  ggplot() +
  geom_circle(aes(x0 = x, y0 = y, r = radius, fill = concentration),
              color = "white", linewidth = 0.65) +
  geom_text(aes(x, y, label = label,
                color = concentration > 0.65),
            family = font_body, size = 9, size.unit = "pt", lineheight = 1.05) +
  scale_color_manual(values = c("FALSE" = color_ink, "TRUE" = "white"), guide = "none") +
  scale_fill_gradient(low = color_pale, high = color_forest, limits = c(0, 1),
                      breaks = c(0, 0.5, 1), labels = scales::label_percent(),
                      name = "Share of a family's species in its largest genus") +
  guides(fill = guide_colorbar(barwidth = grid::unit(75, "mm"),
                              barheight = grid::unit(3, "mm"), title.position = "top")) +
  coord_equal() +
  theme_void(base_family = font_body) +
  theme(legend.position = "bottom", legend.title = element_text(size = 11),
        legend.text = element_text(size = 10), plot.margin = margin(0, 5, 0, 5)) +
  labs(alt = "57 packed family circles have areas proportional to species counts. Darker circles have a larger share of species in a single genus. The eight largest families are labelled.")
p <- illustrated_chart(p, "A pond of 8,018 species",
  "One circle per family; circle area represents species count.\nDarker families concentrate more of their diversity in a single genus.",
  "All 57 families are shown; the eight largest are labelled. Circle positions are decorative.\nSpecies counts describe the supplied taxonomy, not animal abundance.", "01")
p
save_chart(p, "05-family-pond")

# 2. Country overlap: shared species / species listed in either country.
# Top 12 countries selected by number of native species listings.
# The matrix uses every listed species in each selected country, including
# species also occurring outside these 12 countries. The diagonal is omitted.
top_countries <- ranges |>
  count(code, sort = TRUE, name = "species") |>
  arrange(desc(species), code) |>
  slice_head(n = 12) |>
  mutate(country = countrycode(code, "iso2c", "country.name"))
incidence <- ranges |>
  filter(code %in% top_countries$code) |>
  xtabs(~ amphib_id + code, data = _)
shared <- crossprod(incidence)
totals <- diag(shared)
unions <- outer(totals, totals, "+") - shared
similarity <- shared / unions
stopifnot(all(diag(similarity) == 1), all(similarity >= 0 & similarity <= 1),
          isTRUE(all.equal(similarity, t(similarity))))
# Cluster similar country lists so regional groupings are easier to see.
country_clusters <- hclust(as.dist(1 - similarity), method = "average")
country_order <- country_clusters$labels[country_clusters$order]
country_labels <- setNames(top_countries$country, top_countries$code)
plot_data <- as.data.frame(as.table(similarity), responseName = "overlap") |>
  as_tibble(.name_repair = "minimal") |>
  set_names(c("row", "column", "overlap")) |>
  transmute(row = as.character(row), column = as.character(column), overlap,
            row_id = match(row, country_order), col_id = match(column, country_order)) |>
  filter(row_id > col_id) |>
  mutate(label = case_when(
    overlap == 0 ~ "0",
    overlap < 0.01 ~ "<1%",
    TRUE ~ scales::percent(overlap, accuracy = 1)
  ))
p <- plot_data |>
  ggplot(aes(col_id, row_id, fill = overlap)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = label, color = overlap > 0.14),
            family = font_body, size = 9, size.unit = "pt") +
  scale_color_manual(values = c("FALSE" = color_ink, "TRUE" = "white"), guide = "none") +
  scale_fill_gradient(low = "#F0F4EE", high = color_forest,
                      limits = c(0, 0.25), breaks = c(0, 0.1, 0.2, 0.25),
                      labels = scales::label_percent(), name = "Shared / combined species") +
  scale_x_continuous(breaks = seq_len(11), labels = country_labels[country_order[1:11]],
                     position = "bottom", expand = expansion(add = 0.5)) +
  scale_y_reverse(breaks = 2:12, labels = country_labels[country_order[2:12]],
                  expand = expansion(add = 0.5)) +
  coord_equal() +
  theme(axis.title = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
        axis.text.y = element_text(size = 10), legend.position = "right",
        legend.title = element_text(size = 10)) +
  labs(alt = "A triangular heatmap compares native species lists for the 12 countries with most listings. Cells show shared species divided by the union of each pair's lists, with similar countries clustered together.")
stopifnot(max(plot_data$overlap) <= 0.25, nrow(plot_data) == choose(12, 2))
p <- illustrated_chart(p, "Different countries, shared frogs",
  "Which country lists resemble one another?\nShared species as a percentage of all species listed in either country.",
  "The 12 countries with most native listings, clustered by similarity; labels round to whole percentages.\n0 = no shared records; <1% = a positive overlap below 1%. This does not measure migration or distance.", "02")
p
save_chart(p, "06-shared-species", width = 12, height = 11)

# 3. Circular frogspawn: one dot is exactly one species, no rounding.
# Concentric rings have approximately equal physical dot spacing. Their
# capacities sum to exactly 8,018; colour groups run clockwise from 12 o'clock.
range_levels <- c("1 country", "2 countries", "3 countries", "4+ countries", "Missing")
range_colors <- setNames(c(color_forest, color_blue, color_gold,
                          color_purple, "#929C97"), range_levels)
plot_data <- frogs |>
  select(amphib_id) |>
  left_join(range_counts, by = join_by(amphib_id), relationship = "one-to-one") |>
  mutate(breadth = case_when(is.na(countries) ~ "Missing",
                            countries == 1 ~ "1 country",
                            countries == 2 ~ "2 countries",
                            countries == 3 ~ "3 countries",
                            TRUE ~ "4+ countries"),
         breadth = factor(breadth, levels = range_levels)) |>
  arrange(breadth, amphib_id) |>
  mutate(index = row_number())
range_summary <- plot_data |> count(breadth, name = "species") |>
  mutate(share = species / nrow(frogs),
         label = paste0(breadth, "  ·  ", scales::comma(species)))

rings <- tibble(ring = 1:34, radius = seq(0.40, 1, length.out = 34)) |>
  mutate(ideal = nrow(plot_data) * radius / sum(radius),
         dots = floor(ideal), remainder = ideal - dots)
extra_dots <- nrow(plot_data) - sum(rings$dots)
rings <- rings |>
  arrange(desc(remainder), ring) |>
  mutate(dots = dots + as.integer(row_number() <= extra_dots)) |>
  arrange(ring)
positions <- rings |>
  reframe(radius = radius, angle = 2 * pi * (seq_len(dots) - 0.5) / dots,
          .by = ring) |>
  arrange(angle, radius) |>
  mutate(index = row_number(), x = radius * sin(angle), y = radius * cos(angle))
plot_data <- plot_data |>
  left_join(positions, by = join_by(index), relationship = "one-to-one")
stopifnot(nrow(plot_data) == 8018, sum(range_summary$species) == 8018,
          sum(is.na(plot_data$countries)) == 31,
          !anyNA(plot_data$x), !anyDuplicated(paste(plot_data$x, plot_data$y)))
one_country_share <- sum(plot_data$countries == 1, na.rm = TRUE) / nrow(frogs)

p <- plot_data |>
  ggplot(aes(x, y)) +
  geom_point(aes(color = breadth), size = 0.72, shape = 16) +
  scale_color_manual(values = range_colors, guide = "none") +
  coord_equal(xlim = c(-1.04, 1.04), ylim = c(-1.04, 1.04), expand = FALSE) +
  theme_void(base_family = font_body) +
  theme(plot.margin = margin(0, 0, 0, 0),
        plot.background = element_rect(fill = "transparent", color = NA),
        panel.background = element_rect(fill = "transparent", color = NA)) +
  labs(alt = "A circular pond of 8,018 species dots surrounds a decorative frog. Clockwise from the top: 5,980 species have one listed native country, 1,015 have two, 326 have three, 666 have four or more, and 31 lack range codes.")

# Pond artwork is decorative; species dots and all text remain generated from R.
pond_image <- file.path(week_dir, "assets/pond-background-soft.png")
stopifnot(file.exists(pond_image))
# The frog sits on the central lily pad; the legend remains on white above.
p <- ggdraw() +
  draw_image(pond_image, x = 0.175, y = 0.13, width = 0.65, height = 0.65) +
  draw_plot(p, x = 0.265, y = 0.22, width = 0.47, height = 0.47) +
  draw_label("AMPHIBIAWEB  /  FIELD NOTES 03", x = 0.055, y = 0.963,
             hjust = 0, fontfamily = font_body, size = 10, color = color_forest) +
  draw_label("Frogs and toads, close to home", x = 0.5, y = 0.918,
             hjust = 0.5, fontfamily = font_title, size = 30, color = color_ink) +
  draw_label("Nearly three in four frog and toad species are listed in just one country.\nAmphibiaWeb records native occurrences in two or more countries for only 2,007 species.",
             x = 0.5, y = 0.868, hjust = 0.5, fontfamily = font_body,
             size = 12, lineheight = 1.2, color = color_muted) +
  draw_label("NUMBER OF NATIVE COUNTRIES LISTED  ·  SPECIES COUNT", x = 0.5, y = 0.817,
             fontfamily = font_body, size = 9, color = color_muted) +
  draw_image(frog_image, x = 0.438, y = 0.453, width = 0.124, height = 0.087) +
  draw_label(scales::percent(one_country_share, accuracy = 0.1), x = 0.5, y = 0.429,
             fontfamily = font_title, size = 25, color = color_forest) +
  draw_label("listed in one\ncountry only", x = 0.5, y = 0.399,
             fontfamily = font_body, size = 11, lineheight = 1.15, color = color_ink) +
  draw_label("Each dot represents one species. Colour groups run clockwise from the top.",
             x = 0.5, y = 0.112, fontfamily = font_body, size = 10, color = color_muted) +
  draw_label("A single-country listing does not establish a small geographic range or verified endemism.\nCountry borders vary in scale; introduced ranges are excluded. Missing records remain visible.",
             x = 0.055, y = 0.076, hjust = 0, fontfamily = font_body, size = 9.5,
             lineheight = 1.15, color = color_muted) +
  draw_label(source_note, x = 0.055, y = 0.035, hjust = 0,
             fontfamily = font_body, size = 9, color = color_ink) +
  draw_label("AI-generated pond and frog artwork is decorative; dots represent species, not pond locations.",
             x = 0.055, y = 0.016, hjust = 0,
             fontfamily = font_body, size = 7.5, color = color_muted) +
  theme(plot.background = element_rect(fill = "white", color = NA))
# Five evenly spaced legend entries, ordered to match the clockwise sectors.
legend_x <- c(0.105, 0.285, 0.465, 0.645, 0.825)
for (i in seq_len(nrow(range_summary))) {
  p <- p +
    draw_grob(grid::circleGrob(r = grid::unit(1.3, "mm"),
               gp = grid::gpar(fill = range_colors[i], col = NA)),
               x = legend_x[i] - 0.005, y = 0.786, width = 0.01, height = 0.01) +
    draw_label(range_summary$label[i], x = legend_x[i] + 0.013, y = 0.791,
               hjust = 0, fontfamily = font_body, size = 10, color = color_ink)
}
p
save_chart(p, "07-range-frogspawn", width = 12, height = 12)
