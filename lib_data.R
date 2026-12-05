# Raw published figures used by the Insurance 101 deck.
#
# This file holds only numbers as published, each with its source URL, publication date and data
# year. All arithmetic (sums, shares, rounding for display) happens in the deck.
#
# Units: "usd_bn" = US dollars, billions; "pct" = percent; "years" = years.
# `qualifier` records wording that comes with a figure ("about", "more than"), so the deck can
# repeat it rather than imply false precision.
# `checked` records when the value was matched against the source at its URL.
#
# The publication date of the sigma report and of the NAIC report is the creation date of the
# published PDF. NAIC figures were taken from a text extract of the PDF.

library(tibble)

sigma_url <- paste0(
  "https://www.swissre.com/dam/jcr:409c0f6b-ae4a-4de3-aec1-9864abb3fa62/",
  "2026-07-sri-world-insurance-sigma.pdf"
)
natcat_url <- paste0(
  "https://www.swissre.com/press-release/",
  "Wildfires-storms-floods-contribute-to-record-92-of-global-insured-losses-in-2025-",
  "says-Swiss-Re-Institute/7b39b1a5-b878-4a55-a5ff-bf5aa561a675"
)
solvency2_url <- "https://eur-lex.europa.eu/legal-content/EN/TXT/HTML/?uri=CELEX:02009L0138-20250117"
artemis_url <- "https://www.artemis.bm/news/alternative-ils-reinsurance-capital-grew-18-to-136bn-in-2025-aon/"
naic_pc_annual_url <- paste0(
  "https://content.naic.org/sites/default/files/",
  "2025-annual-property-and-casualty-and-title-insurance-industries-analysis-report.pdf"
)

deck_figures <- tribble(
  ~id,                         ~value, ~unit,    ~qualifier, ~description,                                                   ~source,                              ~url,          ~published,   ~data_year, ~checked,

  # Swiss Re Institute, sigma No 2/2026 "World insurance", appendix Table 8.
  "world_premium_total",       8479,   "usd_bn", NA,         "World total premium volume (life and non-life), nominal",      "Swiss Re Institute sigma",           sigma_url,     "2026-07-08", 2025,       "fetched 2026-12-04",
  "us_premium_total",          3763,   "usd_bn", NA,         "United States total premium volume",                           "Swiss Re Institute sigma",           sigma_url,     "2026-07-08", 2025,       "fetched 2026-12-04",
  "china_premium_total",       851,    "usd_bn", NA,         "China total premium volume",                                   "Swiss Re Institute sigma",           sigma_url,     "2026-07-08", 2025,       "fetched 2026-12-04",
  "uk_premium_total",          491,    "usd_bn", NA,         "United Kingdom total premium volume (including Lloyd's)",      "Swiss Re Institute sigma",           sigma_url,     "2026-07-08", 2025,       "fetched 2026-12-04",
  "top20_premium_total",       7631,   "usd_bn", NA,         "Total premium volume, sum of the top 20 markets",              "Swiss Re Institute sigma",           sigma_url,     "2026-07-08", 2025,       "fetched 2026-12-04",

  # Swiss Re Institute press release on 2025 natural catastrophes.
  "natcat_insured_losses",     107,    "usd_bn", NA,         "Global natural catastrophe insured losses",                    "Swiss Re Institute",                 natcat_url,    "2026-03-19", 2025,       "fetched 2026-12-04",
  "natcat_economic_losses",    220,    "usd_bn", NA,         "Global natural catastrophe economic losses",                   "Swiss Re Institute",                 natcat_url,    "2026-03-19", 2025,       "fetched 2026-12-04",

  # Directive 2009/138/EC, consolidated text of 17 January 2025. `published` is the date of the
  # Directive. A legal requirement has no data year, so `data_year` is NA.
  "solvency2_var_confidence",  99.5,   "pct",    NA,         "Solvency Capital Requirement: Value-at-Risk confidence level", "Solvency II Directive, Art. 101(3)", solvency2_url, "2009-11-25", NA,         "fetched 2026-12-04",
  "solvency2_horizon_years",   1,      "years",  NA,         "Solvency Capital Requirement: Value-at-Risk time horizon",     "Solvency II Directive, Art. 101(3)", solvency2_url, "2009-11-25", NA,         "fetched 2026-12-04",

  # Artemis reporting Aon Reinsurance Market Dynamics; secondary source.
  "reins_capital_total",       785,    "usd_bn", NA,         "Global reinsurance capital, year-end (Aon basis)",             "Aon via Artemis",                    artemis_url,   "2026-04-01", 2025,       "fetched 2026-12-04",
  "reins_capital_alternative", 136,    "usd_bn", NA,         "Alternative (ILS) reinsurance capital, year-end (Aon basis)",  "Aon via Artemis",                    artemis_url,   "2026-04-01", 2025,       "fetched 2026-12-04"
)

# NAIC, U.S. Property & Casualty and Title Insurance Industries - 2025 Full Year Results:
# ten-year P&C combined ratio (results table, page 1).
pc_combined_ratio_history <- tibble(
  data_year      = 2016:2025,
  combined_ratio = c(100.5, 103.9, 99.1, 98.7, 98.7, 99.6, 102.5, 101.7, 96.9, 92.9),
  unit           = "pct",
  source         = "NAIC P&C Full Year Results",
  url            = naic_pc_annual_url,
  published      = "2026-06-01",
  checked        = "fetched 2026-12-04"
)

# Look up one figure's value by id; fails loudly on an unknown or duplicated id.
deck_value <- function(id) {
  v <- deck_figures$value[deck_figures$id == id]
  if (length(v) != 1L) stop("deck_value(): expected exactly one row for id '", id, "', found ", length(v))
  v
}

# Look up a figure's full row (for source captions).
deck_figure <- function(id) {
  row <- deck_figures[deck_figures$id == id, ]
  if (nrow(row) != 1L) stop("deck_figure(): expected exactly one row for id '", id, "', found ", nrow(row))
  row
}
