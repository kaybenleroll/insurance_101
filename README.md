# Insurance 101

A short visual introduction to how insurance works around the world, for people new to it: the value
chain, reinsurance, catastrophe modelling, capital, reserving and the market cycle. Built with Quarto
and R.

Slides: https://kaybenleroll.github.io/insurance_101/

The deck is in eight sections, with an opening column before them and a recap after. → and ← move
between sections, ↓ and ↑ move through the detail of one section, and Space (or a presentation
clicker) steps through every slide in order. Press Esc for an overview of the whole deck.

## Building

Everything runs in a container (podman or docker) driven by [just](https://github.com/casey/just):

```
just build    # build the R/Quarto image
just render   # render index.qmd to the self-contained index.html
just pdf      # optional: export to PDF (into .scratch/pdf/)
just pngs     # optional: one PNG per slide (into .scratch/png/), needs pdftoppm on the host
just check    # check the deck is self-contained and publishes no personal data
```

Every figure is drawn at render time in R. Published figures live in `lib_data.R`, each with its
source URL, publication date and data year; all arithmetic on them happens in `index.qmd`. The
simulated insurer behind the other charts is in `lib_sim.R`.
