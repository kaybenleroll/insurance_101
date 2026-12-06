# The insurance value chain: the recurring diagram that is the backbone of the deck.
#
# chain_line() draws the simplest form: the eight tiles that carry risk, one premium arrow along
# the top and one claims arrow back (the chain section's first slide). chain_plot() draws the whole
# chain with its oversight and support tiles (the "Who's who" slide).
#
# Full layout, top to bottom (left to right = the direction premium and risk travel):
#   oversight bands   Rating agencies (over Insurer..Retrocessionaires)
#                     Regulators      (over Broker..Retrocessionaires)
#   ribbon            premium + risk, tapering as each link keeps a slice
#   main row          Customer > Broker / agent > MGA (optional) > Insurer > Reinsurance broker
#                     > Reinsurer > Retrocessionaires
#   capital band      ILS investors (cat bonds), under Insurer..Retrocessionaires, arrows up
#   support row       Claims handlers, Catastrophe modellers, Run-off buyers (muted outline)
#   claims arrow      claims money flows back, right to left
# Tiles are rounded rectangles with fixed sizes chosen so the longest label fits at the font sizes
# used here; the layout is fitted to the deck's 12 x 6.1 in figure.
#
# Node keys (the `highlight` argument of chain_plot()):
#   "customer", "broker", "mga", "insurer", "rebroker", "reinsurer", "retro", "ils",
#   "ratings", "regulators", "tpa", "catmod", "runoff"
#
# Needs lib_theme.R sourced first (colours and fonts).

library(ggplot2)
library(ggforce)
library(dplyr)
library(tibble)

chain_font <- "TeX Gyre Heros"

# Full diagram nodes. x, y = tile centre; w, h = tile size (data units). `sub` is a smaller second
# line (acronyms expanded there); `kind` sets the default styling; `role` is "carrier" (carries risk),
# "intermediary" (arranges cover, carries none: drawn muted) or "other" (bands and support tiles).
chain_nodes <- tribble(
  ~id,          ~label,                       ~sub,                              ~kind,       ~role,          ~x,   ~y,   ~w,   ~h,
  "ratings",    "Rating agencies",            "",                                "band",      "other",        5.5,  3.62, 3.96, 0.30,
  "regulators", "Regulators",                 "",                                "band",      "other",        4.5,  3.22, 5.96, 0.30,
  "customer",   "Customer",                   "",                                "main",      "carrier",      1,    1.95, 0.94, 0.74,
  "broker",     "Broker /\nagent",            "",                                "main",      "intermediary", 2,    1.95, 0.94, 0.74,
  "mga",        "MGA",                        "managing\ngeneral agent",         "optional",  "intermediary", 3,    1.95, 0.94, 0.74,
  "insurer",    "Insurer",                    "",                                "main",      "carrier",      4,    1.95, 0.94, 0.74,
  "rebroker",   "Reinsurance\nbroker",        "",                                "main",      "intermediary", 5,    1.95, 0.94, 0.74,
  "reinsurer",  "Reinsurer",                  "",                                "main",      "carrier",      6,    1.95, 0.94, 0.74,
  "retro",      "Retro-\ncessionaires",       "",                                "main",      "carrier",      7,    1.95, 0.94, 0.74,
  "ils",        "ILS investors (cat bonds)",  "insurance-linked securities",     "ils",       "carrier",      5.5,  0.98, 3.96, 0.46,
  "tpa",        "Claims handlers",            "",                                "support",   "other",        1.5,  0.22, 1.90, 0.46,
  "catmod",     "Catastrophe modellers",      "",                                "support",   "other",        4.0,  0.22, 1.90, 0.46,
  "runoff",     "Run-off buyers",             "",                                "support",   "other",        6.25, 0.22, 1.90, 0.46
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
        kind == "support"   ~ "#5C5C5C",
        kind == "band"      ~ deck_muted,
        role == "intermediary" ~ "#6A7580",
        TRUE                ~ okabe_ito[["sky_blue"]]
      ),
      fill = case_when(
        state == "hi"       ~ okabe_ito[["orange"]],
        state == "dim"      ~ "#1C1C1C",
        kind == "ils"       ~ "#2B2A12",
        kind == "support"   ~ deck_bg,
        kind == "band"      ~ "#202020",
        role == "intermediary" ~ "#1F2328",
        TRUE                ~ "#1E2A36"
      ),
      text_colour = case_when(
        state == "hi"       ~ deck_bg,
        state == "dim"      ~ "#B8B8B8",
        kind == "support"   ~ deck_muted,
        role == "intermediary" ~ deck_muted,
        TRUE                ~ deck_fg
      ),
      sub_colour = case_when(
        state == "hi"       ~ deck_bg,
        state == "dim"      ~ "#8A8A8A",
        kind == "support"   ~ "#8A8A8A",
        role == "intermediary" ~ "#8A8A8A",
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
chain_plot <- function(highlight = NULL, label_size = 6.2) {
  chain_check_keys(highlight, chain_nodes)
  sub_size <- label_size * 0.9
  # Line heights in data units, in proportion to the text size (fitted at 5.4 mm).
  nodes <- chain_style(chain_nodes, highlight) |>
    chain_text_pos(lh_label = 0.165 * label_size / 5.4, lh_sub = 0.125 * label_size / 5.4)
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

  ggplot() +
    geom_polygon(data = ribbon, aes(px, py), fill = okabe_ito[["blue"]], colour = NA) +
    geom_polygon(data = ribbon_head, aes(px, py), fill = okabe_ito[["blue"]], colour = NA) +
    annotate("text", x = 0.62, y = ribbon_y + 0.27, label = "premium + risk", hjust = 0,
             colour = deck_fg, family = chain_font, fontface = "bold", size = label_size) +
    geom_segment(data = capital, aes(x = x, xend = x, y = y, yend = yend),
                 colour = okabe_ito[["yellow"]], linewidth = 1.1,
                 arrow = grid::arrow(length = grid::unit(3.2, "mm"), type = "closed")) +
    annotate("segment", x = c0, xend = c1 + 0.02, y = claims_y, yend = claims_y,
             colour = okabe_ito[["vermillion"]], linewidth = 1.6, linetype = "42") +
    geom_polygon(data = claims_head, aes(px, py), fill = okabe_ito[["vermillion"]], colour = NA) +
    annotate("text", x = 4, y = claims_y - 0.26, label = "claims", colour = okabe_ito[["vermillion"]],
             family = chain_font, fontface = "bold", size = label_size) +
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

# The chain in its simplest form, at full-slide size: the seven links of the main row and the ILS
# band under the insurer..retrocession links that it backs, one premium + risk arrow left to right
# above them and one claims arrow back below. Fitted to the deck's 13 x 6.2 in figure.
chain_line <- function(label_size = 5.8) {
  row_y <- 1.75; row_h <- 0.95; row_w <- 0.9
  nodes <- tribble(
    ~id,          ~label,                       ~kind,      ~role,          ~x,   ~y,    ~w,    ~h,
    "customer",   "Customer",                   "main",     "carrier",      1,    row_y, row_w, row_h,
    "broker",     "Broker /\nagent",            "main",     "intermediary", 2,    row_y, row_w, row_h,
    "mga",        "MGA",                        "optional", "intermediary", 3,    row_y, row_w, row_h,
    "insurer",    "Insurer",                    "main",     "carrier",      4,    row_y, row_w, row_h,
    "rebroker",   "Reinsurance\nbroker",        "main",     "intermediary", 5,    row_y, row_w, row_h,
    "reinsurer",  "Reinsurer",                  "main",     "carrier",      6,    row_y, row_w, row_h,
    "retro",      "Retro-\ncessionaires",       "main",     "carrier",      7,    row_y, row_w, row_h,
    "ils",        "ILS investors (cat bonds)",  "ils",      "carrier",      5.5,  0.78,  3.9,   0.5
  ) |>
    chain_style(highlight = NULL)
  tiles <- chain_tiles(nodes) |>
    left_join(select(nodes, id, fill, border, linetype), by = "id")
  premium_y <- row_y + row_h / 2 + 0.32
  claims_y  <- 0.78 - 0.25 - 0.32
  arrow_head <- grid::arrow(length = grid::unit(7, "mm"), type = "closed")

  ggplot() +
    annotate("segment", x = 0.55, xend = 7.45, y = premium_y, yend = premium_y,
             colour = okabe_ito[["blue"]], linewidth = 3, arrow = arrow_head) +
    annotate("text", x = 0.55, y = premium_y + 0.24, label = "premium + risk", hjust = 0,
             colour = okabe_ito[["sky_blue"]], family = chain_font, fontface = "bold", size = label_size) +
    # Dashed shaft, solid head: a dashed line would break up its own arrowhead.
    annotate("segment", x = 7.45, xend = 0.85, y = claims_y, yend = claims_y,
             colour = okabe_ito[["vermillion"]], linewidth = 2.2, linetype = "42") +
    annotate("segment", x = 0.9, xend = 0.55, y = claims_y, yend = claims_y,
             colour = okabe_ito[["vermillion"]], linewidth = 2.2, arrow = arrow_head) +
    annotate("text", x = 0.55, y = claims_y - 0.24, label = "claims", hjust = 0,
             colour = okabe_ito[["vermillion"]], family = chain_font, fontface = "bold", size = label_size) +
    geom_shape(data = tiles, aes(px, py, group = id, fill = fill, colour = border, linetype = linetype),
               radius = grid::unit(9, "pt"), linewidth = 1.1) +
    geom_text(data = nodes, aes(x = x, y = y, label = label, colour = text_colour),
              family = chain_font, fontface = "bold", size = label_size, lineheight = 0.9) +
    scale_fill_identity() +
    scale_colour_identity() +
    scale_linetype_identity() +
    coord_cartesian(xlim = c(0.45, 7.55), ylim = c(claims_y - 0.45, premium_y + 0.45), expand = FALSE,
                    clip = "off") +
    theme_deck_void()
}
