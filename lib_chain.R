# The insurance value chain: the recurring diagram that is the backbone of the deck.
#
# chain_plot() draws the whole chain (the "Who's who" slide and the closing slide). chain_strip()
# draws a compact version of the risk-carrying row for the top of a slide, with the stages under
# discussion in orange and the rest dimmed. chain_slide() stacks a strip above a chart.
#
# Full layout, top to bottom (left to right = the direction premium and risk travel):
#   oversight bands   Rating agencies (over Insurer..Retrocession)
#                     Regulators      (over Broker..Retrocession)
#   ribbon            premium + risk, tapering: each link keeps a slice
#   main row          Customer > Broker / agent > MGA (optional) > Insurer > Reinsurance broker
#                     > Reinsurer > Retrocession
#   capital band      ILS investors (cat bonds), under Insurer..Retrocession, arrows up
#   support row       Claims handlers / TPAs, Catastrophe modellers, Run-off buyers
#   claims arrow      claims money flows back, right to left
# Tiles are rounded rectangles with fixed sizes chosen so the longest label fits at the font sizes
# used here; the layout is fitted to the deck's 12 x 6.1 in figure.
#
# Node keys (the `highlight` argument of both functions):
#   strip and full:  "customer", "broker", "mga", "insurer", "rebroker", "reinsurer", "retro", "ils"
#   full only:       "ratings", "regulators", "tpa", "catmod", "runoff"
# e.g. chain_slide(c("insurer", "rebroker", "reinsurer"), my_chart)
#
# Needs lib_theme.R sourced first (colours and fonts).

library(ggplot2)
library(ggforce)
library(dplyr)
library(tibble)
library(cowplot)

chain_font <- "TeX Gyre Heros"

# Full diagram nodes. x, y = tile centre; w, h = tile size (data units). `sub` is a smaller second
# line (acronyms expanded there); `kind` sets the default styling.
chain_nodes <- tribble(
  ~id,          ~label,                       ~sub,                              ~kind,       ~x,   ~y,   ~w,   ~h,
  "ratings",    "Rating agencies",            "",                                "band",      5.5,  3.62, 3.96, 0.30,
  "regulators", "Regulators",                 "",                                "band",      4.5,  3.22, 5.96, 0.30,
  "customer",   "Customer",                   "",                                "main",      1,    1.95, 0.94, 0.74,
  "broker",     "Broker /\nagent",            "",                                "main",      2,    1.95, 0.94, 0.74,
  "mga",        "MGA",                        "managing\ngeneral agent",         "optional",  3,    1.95, 0.94, 0.74,
  "insurer",    "Insurer",                    "",                                "main",      4,    1.95, 0.94, 0.74,
  "rebroker",   "Reinsurance\nbroker",        "",                                "main",      5,    1.95, 0.94, 0.74,
  "reinsurer",  "Reinsurer",                  "",                                "main",      6,    1.95, 0.94, 0.74,
  "retro",      "Retrocession",               "reinsurers'\nreinsurers",         "main",      7,    1.95, 0.94, 0.74,
  "ils",        "ILS investors (cat bonds)",  "insurance-linked securities",     "ils",       5.5,  0.98, 3.96, 0.46,
  "tpa",        "Claims handlers / TPAs",     "third-party administrators",      "support",   1.5,  0.22, 1.90, 0.46,
  "catmod",     "Catastrophe modellers",      "",                                "support",   4.0,  0.22, 1.90, 0.46,
  "runoff",     "Run-off buyers",             "",                                "support",   6.25, 0.22, 1.90, 0.46
)

# Strip nodes: one-line labels, the risk-carrying row plus the capital band under it.
chain_strip_nodes <- tribble(
  ~id,          ~label,             ~kind,      ~x,  ~y,   ~w,   ~h,
  "customer",   "Customer",         "main",     1,   1.00, 0.88, 0.50,
  "broker",     "Broker",           "main",     2,   1.00, 0.88, 0.50,
  "mga",        "MGA",              "optional", 3,   1.00, 0.88, 0.50,
  "insurer",    "Insurer",          "main",     4,   1.00, 0.88, 0.50,
  "rebroker",   "Reins. broker",    "main",     5,   1.00, 0.88, 0.50,
  "reinsurer",  "Reinsurer",        "main",     6,   1.00, 0.88, 0.50,
  "retro",      "Retro",            "main",     7,   1.00, 0.88, 0.50,
  "ils",        "ILS / cat bonds",  "ils",      5.5, 0.35, 3.88, 0.34
)

chain_check_keys <- function(highlight, nodes) {
  bad <- setdiff(highlight, nodes$id)
  if (length(bad) > 0) {
    stop("Unknown chain node key(s): ", paste(bad, collapse = ", "),
         ". Valid: ", paste(nodes$id, collapse = ", "))
  }
}

# Rounded-rectangle polygons, one group per node.
chain_tiles <- function(nodes) {
  bind_rows(lapply(seq_len(nrow(nodes)), function(i) {
    n <- nodes[i, ]
    tibble(id = n$id,
           px = n$x + c(-1, 1, 1, -1) * n$w / 2,
           py = n$y + c(-1, -1, 1, 1) * n$h / 2)
  }))
}

# Tile styling. state is "lit" (normal), "hi" (highlighted) or "dim" (not under discussion).
# Dim colours are kept bright enough to read on a projector.
chain_style <- function(nodes, highlight) {
  nodes |>
    mutate(
      state = case_when(
        is.null(highlight)  ~ "lit",
        id %in% highlight   ~ "hi",
        TRUE                ~ "dim"
      ),
      border = case_when(
        state == "hi"       ~ okabe_ito[["orange"]],
        state == "dim"      ~ "#5C5C5C",
        kind == "ils"       ~ okabe_ito[["yellow"]],
        kind %in% c("band", "support") ~ deck_muted,
        TRUE                ~ okabe_ito[["sky_blue"]]
      ),
      fill = case_when(
        state == "hi"       ~ okabe_ito[["orange"]],
        state == "dim"      ~ "#1C1C1C",
        kind == "ils"       ~ "#2B2A12",
        kind %in% c("band", "support") ~ "#202020",
        TRUE                ~ "#1E2A36"
      ),
      text_colour = case_when(
        state == "hi"       ~ deck_bg,
        state == "dim"      ~ "#B8B8B8",
        TRUE                ~ deck_fg
      ),
      sub_colour = case_when(
        state == "hi"       ~ deck_bg,
        state == "dim"      ~ "#8A8A8A",
        TRUE                ~ "#DADADA"
      ),
      linetype = if_else(kind == "optional", "22", "solid")
    )
}

# Vertical positions of the bold label and the smaller second line inside a tile.
chain_text_pos <- function(nodes, lh_label, lh_sub) {
  n_lab <- lengths(regmatches(nodes$label, gregexpr("\n", nodes$label))) + 1
  n_sub <- ifelse(nodes$sub == "", 0,
                  lengths(regmatches(nodes$sub, gregexpr("\n", nodes$sub))) + 1)
  gap   <- ifelse(n_sub > 0, 0.03, 0)
  block <- n_lab * lh_label + gap + n_sub * lh_sub
  nodes |>
    mutate(y_label = y + block / 2 - n_lab * lh_label / 2,
           y_sub   = y - block / 2 + n_sub * lh_sub / 2)
}

# The full value chain.
#   highlight: NULL lights everything; otherwise a vector of node keys (see the header) to highlight.
chain_plot <- function(highlight = NULL, label_size = 5.0) {
  chain_check_keys(highlight, chain_nodes)
  sub_size <- label_size * 0.9
  nodes <- chain_style(chain_nodes, highlight) |>
    chain_text_pos(lh_label = 0.165, lh_sub = 0.125)
  tiles <- chain_tiles(nodes) |>
    left_join(select(nodes, id, fill, border, linetype), by = "id")
  subs <- filter(nodes, sub != "")

  # Premium + risk ribbon: smooth taper from the customer to the end of the chain, then a head.
  ribbon_y <- 2.62
  x0 <- 0.55; x1 <- 7.42
  half0 <- 0.13; half1 <- 0.045
  head_half <- 0.15; head_len <- 0.28
  ribbon <- tibble(px = c(x0, x1, x1, x0),
                   py = ribbon_y + c(-half0, -half1, half1, half0))
  ribbon_head <- tibble(px = c(x1, x1 + head_len, x1),
                        py = ribbon_y + c(-head_half, 0, head_half))

  # Claims money flows back right to left: dashed line, solid head the size of the premium head.
  claims_y <- -0.42
  c0 <- 7.6; c1 <- 0.55 + head_len
  claims_head <- tibble(px = c(c1, c1 - head_len, c1),
                        py = claims_y + c(-head_half, 0, head_half))

  # Capital flows up from the ILS band to the tiles it backs.
  ils <- filter(nodes, id == "ils")
  main_h <- nodes$h[nodes$id == "insurer"]
  capital <- tibble(x = c(4, 6, 7), y = ils$y + ils$h / 2 + 0.02, yend = 1.95 - main_h / 2 - 0.03)
  mga <- filter(nodes, id == "mga")

  ggplot() +
    geom_polygon(data = ribbon, aes(px, py), fill = okabe_ito[["blue"]], colour = NA) +
    geom_polygon(data = ribbon_head, aes(px, py), fill = okabe_ito[["blue"]], colour = NA) +
    annotate("text", x = 0.62, y = ribbon_y + 0.25, label = "premium + risk", hjust = 0,
             colour = deck_fg, family = chain_font, fontface = "bold", size = label_size) +
    annotate("text", x = 7.42, y = ribbon_y + 0.21, label = "each link keeps a slice", hjust = 1,
             colour = deck_fg, family = chain_font, size = label_size * 0.9) +
    geom_segment(data = capital, aes(x = x, xend = x, y = y, yend = yend),
                 colour = okabe_ito[["yellow"]], linewidth = 1.1,
                 arrow = grid::arrow(length = grid::unit(3.2, "mm"), type = "closed")) +
    annotate("segment", x = c0, xend = c1 + 0.02, y = claims_y, yend = claims_y,
             colour = okabe_ito[["vermillion"]], linewidth = 1.6, linetype = "42") +
    geom_polygon(data = claims_head, aes(px, py), fill = okabe_ito[["vermillion"]], colour = NA) +
    annotate("text", x = 4, y = claims_y - 0.24, label = "claims", colour = okabe_ito[["vermillion"]],
             family = chain_font, fontface = "bold", size = label_size) +
    annotate("text", x = mga$x, y = mga$y - mga$h / 2 - 0.15, label = "optional: underwrites for an insurer",
             colour = deck_fg, family = chain_font, size = sub_size, hjust = 0.62) +
    geom_shape(data = tiles, aes(px, py, group = id, fill = fill, colour = border, linetype = linetype),
               radius = grid::unit(7, "pt"), linewidth = 0.9) +
    geom_text(data = nodes, aes(x = x, y = y_label, label = label, colour = text_colour),
              family = chain_font, fontface = "bold", size = label_size, lineheight = 0.85) +
    geom_text(data = subs, aes(x = x, y = y_sub, label = sub, colour = sub_colour),
              family = chain_font, size = sub_size, lineheight = 0.85) +
    scale_fill_identity() +
    scale_colour_identity() +
    scale_linetype_identity() +
    coord_cartesian(xlim = c(0.45, 7.75), ylim = c(-0.8, 3.82), expand = FALSE, clip = "off") +
    theme_deck_void()
}

# Compact strip for the top of a slide: one-line labels, the highlighted stages in orange, no
# oversight or support tiles.
chain_strip <- function(highlight, label_size = 5.2) {
  chain_check_keys(highlight, chain_strip_nodes)
  nodes <- chain_style(chain_strip_nodes, highlight)
  tiles <- chain_tiles(nodes) |>
    left_join(select(nodes, id, fill, border, linetype), by = "id")
  main <- filter(nodes, kind != "ils")
  ils  <- filter(nodes, id == "ils")
  arrows <- tibble(x = main$x[-nrow(main)] + main$w[1] / 2 + 0.02,
                   xend = main$x[-1] - main$w[1] / 2 - 0.02)
  capital <- tibble(x = c(4, 6, 7), y = ils$y + ils$h / 2 + 0.01, yend = 1 - main$h[1] / 2 - 0.02)
  ils_col <- if (ils$state == "dim") "#5C5C5C" else okabe_ito[["yellow"]]

  ggplot() +
    geom_segment(data = arrows, aes(x = x, xend = xend, y = 1, yend = 1),
                 colour = okabe_ito[["blue"]], linewidth = 0.9,
                 arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    geom_segment(data = capital, aes(x = x, xend = x, y = y, yend = yend),
                 colour = ils_col, linewidth = 0.7,
                 arrow = grid::arrow(length = grid::unit(1.8, "mm"), type = "closed")) +
    geom_shape(data = tiles, aes(px, py, group = id, fill = fill, colour = border, linetype = linetype),
               radius = grid::unit(5, "pt"), linewidth = 0.7) +
    geom_text(data = nodes, aes(x = x, y = y, label = label, colour = text_colour),
              family = chain_font, fontface = "bold", size = label_size) +
    scale_fill_identity() +
    scale_colour_identity() +
    scale_linetype_identity() +
    coord_cartesian(xlim = c(0.5, 7.5), ylim = c(0.12, 1.3), expand = FALSE, clip = "off") +
    theme_deck_void()
}

# A chart with the chain strip above it.
chain_slide <- function(highlight, chart, rel_heights = c(1, 3)) {
  plot_grid(chain_strip(highlight), chart, ncol = 1, rel_heights = rel_heights)
}
