# Plot theme and palette for the Insurance 101 deck.
#
# The deck uses the Reveal.js `night` theme (near-black background, light text), so every plot draws
# light text and lines on a transparent background. Accent colours are Okabe-Ito (colour-blind safe),
# minus black, which would vanish on the slide background.

library(ggplot2)

# Reveal `night` colours, for matching plot text to slide text.
deck_bg      <- "#111111"
deck_fg      <- "#EEEEEE"
deck_muted   <- "#A0A0A0"
deck_grid    <- "#3A3A3A"
deck_link    <- "#E7AD52"

# Okabe-Ito accents, ordered so the first few have the best contrast on a dark background.
okabe_ito <- c(
  orange         = "#E69F00",
  sky_blue       = "#56B4E9",
  bluish_green   = "#009E73",
  yellow         = "#F0E442",
  vermillion     = "#D55E00",
  reddish_purple = "#CC79A7",
  blue           = "#0072B2"
)

# Base sizes (in points) chosen to stay legible when a figure fills a 1920x1080 slide.
deck_base_size  <- 22
deck_label_size <- 7     # geom_text()/geom_label() size, in mm (ggplot2 units): about 20pt

theme_deck <- function(base_size = deck_base_size, base_family = "") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.background   = element_rect(fill = "transparent", colour = NA),
      panel.background  = element_rect(fill = "transparent", colour = NA),
      legend.background = element_rect(fill = "transparent", colour = NA),
      legend.key        = element_rect(fill = "transparent", colour = NA),
      strip.background  = element_rect(fill = "transparent", colour = NA),
      text              = element_text(colour = deck_fg),
      axis.text         = element_text(colour = deck_fg, size = rel(0.9)),
      strip.text        = element_text(colour = deck_fg, face = "bold"),
      plot.title        = element_text(colour = deck_fg, face = "bold", size = rel(1.2)),
      plot.subtitle     = element_text(colour = deck_muted),
      plot.caption      = element_text(colour = deck_muted, size = rel(0.75), hjust = 1),
      panel.grid.major  = element_line(colour = deck_grid, linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      axis.ticks        = element_blank(),
      legend.position   = "top"
    )
}

# For diagrams and other layouts with no meaningful axes.
theme_deck_void <- function(base_size = deck_base_size, base_family = "") {
  theme_void(base_size = base_size, base_family = base_family) +
    theme(
      plot.background   = element_rect(fill = "transparent", colour = NA),
      panel.background  = element_rect(fill = "transparent", colour = NA),
      legend.background = element_rect(fill = "transparent", colour = NA),
      text              = element_text(colour = deck_fg),
      plot.caption      = element_text(colour = deck_muted, size = rel(0.75), hjust = 1),
      legend.position   = "none"
    )
}

# Set the deck theme as the default and make text-like geoms light, so a plot that forgets the
# colour argument is still readable on the dark slide.
use_deck_theme <- function() {
  theme_set(theme_deck())
  update_geom_defaults("text",  list(colour = deck_fg, size = deck_label_size))
  update_geom_defaults("label", list(colour = deck_bg, fill = deck_fg, size = deck_label_size))
  update_geom_defaults("point", list(colour = okabe_ito[["orange"]]))
  update_geom_defaults("line",  list(colour = okabe_ito[["orange"]], linewidth = 1.2))
  update_geom_defaults("col",   list(fill = okabe_ito[["orange"]]))
  update_geom_defaults("bar",   list(fill = okabe_ito[["orange"]]))
  invisible(NULL)
}

# Small source line for real-data slides, e.g. caption = deck_source_caption("NAIC", 2025).
deck_source_caption <- function(source, data_year) {
  sprintf("Source: %s, %s data", source, data_year)
}

# Visible labels for charts that do not show published figures.
deck_label_simulated    <- "SIMULATED"
deck_label_illustrative <- "ILLUSTRATIVE"
