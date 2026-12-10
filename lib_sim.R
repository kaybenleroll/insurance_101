# One simulated insurer for the Insurance 101 deck: 10,000 coastal homes (everyday and storm claims),
# a catastrophe reinsurance programme, a price per home, a reinsurer's three-peril book and a
# liability line for reserving. Every number produced here is SIMULATED; pricing and cost
# assumptions are ILLUSTRATIVE.
#
# Output: the named list `sim` and the one-row headline tibble `sim_summary()`. Invariants are
# stopifnot() calls, so a broken one fails the render.
#
# Units: dollars per home; $m for book, year and event totals (columns of `sim$homes` and
# `sim$pricing$per_home` are in dollars).
#
# Every random block sets its own seed. The storm damage function seeds each event separately,
# which resets the global random stream, so no block may rely on the stream left by another.

library(dplyr)
library(tibble)
library(tidyr)

# Value at return period T (years), and capital: the 1-in-200 value less the mean.
rp_value <- function(x, T) unname(quantile(x, 1 - 1 / T, type = 7))
cap <- function(x) rp_value(x, 200) - mean(x)

# Pick, for each target insured loss in turn, the nearest storm not already picked.
nearest_storms <- function(events, targets) {
  picked <- integer(0)
  for (target in targets) {
    gap <- abs(events$loss - target)
    gap[picked] <- Inf
    picked <- c(picked, which.min(gap))
  }
  mutate(events[picked, ], target = unname(targets), .before = 1)
}

# --- Homes book: exposure, everyday claims and storms -------------------------------------------

# Hazard: peak wind (m/s) at a point, for a storm with coastal wind v0 centred at y0 with radius r.
storm_wind <- function(x_km, y_km, y0, v0, r_km) {
  v0 * exp(-x_km / 120) * exp(-0.5 * ((y_km - y0) / r_km)^2)
}

# Vulnerability: mean damage ratio at a given wind speed.
mean_damage_ratio <- function(wind) {
  vn <- pmax(wind - 25, 0) / 45
  vn^3 / (1 + vn^3)
}

sim_homes_book <- function(n_homes = 10000, n_years = 10000) {
  # Exposure. Distance inland is exponential, truncated (not capped) at 100 km.
  set.seed(2026)
  homes <- tibble(
    id   = seq_len(n_homes),
    x_km = qexp(runif(n_homes) * pexp(100, 1 / 25), 1 / 25),
    y_km = runif(n_homes, 0, 200),
    si   = rlnorm(n_homes, log(300000), 0.4)
  ) |>
    mutate(ded = 0.01 * si)

  # Everyday claims: annual total, $m.
  set.seed(2027)
  n_claims <- rpois(n_years, n_homes * 0.04)
  everyday <- vapply(n_claims, function(k) sum(pmin(rlnorm(k, log(8000), 1.0), 300000)), numeric(1)) / 1e6

  # Storm catalogue. Event ids run in order within each year; that order is the order of occurrence.
  set.seed(2028)
  n_storms <- rpois(n_years, 0.4)
  total <- sum(n_storms)
  events <- tibble(
    event = seq_len(total),
    year  = rep(seq_len(n_years), n_storms),
    y0    = runif(total, -30, 230),
    v0    = 30 + rweibull(total, shape = 1.3, scale = 14),
    r_km  = runif(total, 20, 50)
  )

  # Per-home wind and losses ($) for one event, with the event's own damage draws.
  event_homes <- function(event_id) {
    e <- events[event_id, ]
    wind <- storm_wind(homes$x_km, homes$y_km, e$y0, e$v0, e$r_km)
    mdr <- mean_damage_ratio(wind)
    hit <- mdr > 1e-6
    set.seed(100000 + event_id)
    damage <- numeric(n_homes)
    damage[hit] <- rbeta(sum(hit), 4 * mdr[hit], 4 * (1 - mdr[hit]))
    ground_up <- damage * homes$si
    insured <- pmin(pmax(ground_up - homes$ded, 0), homes$si)
    tibble(id = homes$id, wind = wind, mdr = mdr, damage = damage, ground_up = ground_up, insured = insured)
  }

  # Only per-event totals are kept ($m).
  totals <- vapply(events$event, function(i) {
    h <- event_homes(i)
    c(gu = sum(h$ground_up), loss = sum(h$insured)) / 1e6
  }, numeric(2))
  events$gu <- totals["gu", ]
  events$loss <- totals["loss", ]
  stopifnot(all(events$loss >= 0), all(events$loss <= events$gu + 1e-9))

  by_year <- events |>
    group_by(year) |>
    summarise(storm = sum(loss), oep = max(loss), .groups = "drop")
  years <- tibble(year = seq_len(n_years), everyday = everyday) |>
    left_join(by_year, by = "year") |>
    mutate(storm = coalesce(storm, 0), oep = coalesce(oep, 0), gross = everyday + storm)

  list(homes = homes, events = events, years = years, event_homes = event_homes)
}

# --- Catastrophe programme (per occurrence on insured event loss) -------------------------------

# Per-event recoveries on one layer: the occurrence recovery, capped so that a year's recoveries do
# not exceed the layer's annual cap, applied in event order within each year.
layer_recoveries <- function(loss, year, attach, limit, annual_cap) {
  occurrence <- pmin(pmax(loss - attach, 0), limit)
  used_before <- ave(occurrence, year, FUN = cumsum) - occurrence
  pmin(occurrence, pmax(annual_cap - used_before, 0))
}

# The annual caps rarely, if ever, bind in this simulation, so check the cap logic on made-up years
# (layer 20 xs 10): three full-limit storms with one reinstatement (cap 40); two full-limit storms
# in one year with none (cap 20), then a miss and a full-limit storm the next year; a part-used cap.
stopifnot(
  isTRUE(all.equal(layer_recoveries(c(50, 50, 50), c(1, 1, 1), 10, 20, 40), c(20, 20, 0))),
  isTRUE(all.equal(layer_recoveries(c(50, 50, 5, 50), c(1, 1, 2, 2), 10, 20, 20), c(20, 0, 0, 20))),
  isTRUE(all.equal(layer_recoveries(c(25, 50), c(1, 1), 10, 20, 30), c(15, 15)))
)

sim_programme <- function(book) {
  events <- book$events
  years <- book$years
  n_years <- nrow(years)

  # Layer boundaries, $m: round, chosen values (retention, three layer tops, cat bond top).
  points <- c(15, 90, 140, 180, 220)
  stopifnot(points[1] > 0, all(diff(points) > 0))

  # One free reinstatement on Layers 1-3 (annual cap 2 x limit), none on the cat bond.
  # Reinstatement premiums are ignored.
  layers <- tibble(
    layer          = c("Layer 1", "Layer 2", "Layer 3", "Cat bond"),
    attach         = points[1:4],
    top            = points[2:5],
    reinstatements = c(1, 1, 1, 0),
    multiple       = c(1.5, 2.0, 2.5, 3.0)       # premium / expected loss, ILLUSTRATIVE
  ) |>
    mutate(limit = top - attach, annual_cap = limit * (1 + reinstatements), .after = top)

  # Recovery by event (rows) and layer (columns), annual caps applied in event order.
  stopifnot(!is.unsorted(events$year), !is.unsorted(events$event, strictly = TRUE))
  recoveries <- vapply(seq_len(nrow(layers)), function(k) {
    layer_recoveries(events$loss, events$year, layers$attach[k], layers$limit[k], layers$annual_cap[k])
  }, numeric(nrow(events)))
  colnames(recoveries) <- layers$layer
  events$rec <- rowSums(recoveries)

  # Annual recovery by year (rows) and layer (columns).
  annual <- matrix(0, n_years, nrow(layers), dimnames = list(NULL, layers$layer))
  summed <- rowsum(recoveries, events$year)
  annual[as.integer(rownames(summed)), ] <- summed
  years$recoveries <- rowSums(annual)
  years$net <- years$gross - years$recoveries

  layers$expected_loss <- unname(colMeans(annual))
  layers$premium <- layers$multiple * layers$expected_loss
  layers$p_hit <- vapply(layers$attach, function(a) mean(years$oep > a), numeric(1))

  # Layer 2 is half retroceded: a reinsurer-to-reinsurer deal that leaves the insurer's net unchanged.
  retro_share <- 0.5
  l2 <- layers$layer == "Layer 2"

  ceded_premium <- sum(layers$premium)
  expected_recoveries <- mean(years$recoveries)

  stopifnot(
    all(abs(years$gross - (years$net + years$recoveries)) < 1e-9),
    all(abs(sum(years$recoveries) - sum(events$rec)) < 1e-6),
    all(recoveries >= 0), all(years$recoveries >= 0),
    all(sweep(recoveries, 2, layers$limit) <= 0),
    all(sweep(annual, 2, layers$annual_cap) <= 0),
    all(years$net <= years$gross),
    cap(years$net) < cap(years$gross),
    ceded_premium > expected_recoveries,
    abs(sum(layers$expected_loss) - expected_recoveries) < 1e-9
  )

  list(
    events = events, years = years, layers = layers,
    layer_recoveries = recoveries, annual_layer_recoveries = annual,
    retention = points[1], top = points[5],
    retro_share = retro_share,
    retro_premium = retro_share * layers$premium[l2],
    retro_expected_loss = retro_share * layers$expected_loss[l2],
    ceded_premium = ceded_premium,
    expected_recoveries = expected_recoveries,
    capital_gross = cap(years$gross),
    capital_net = cap(years$net)
  )
}

# --- Selected storms ----------------------------------------------------------------------------

sim_selected_events <- function(book, programme) {
  events <- programme$events
  oep <- programme$years$oep
  layers <- programme$layers
  retention <- programme$retention
  top <- programme$top
  midpoint <- (layers$attach + layers$top) / 2
  names(midpoint) <- layers$layer

  # Cat model walk-through: the storm nearest the 1-in-50 occurrence loss, re-run for per-home detail.
  model_storm <- nearest_storms(events, c("1-in-50" = rp_value(oep, 50)))
  model_homes <- book$event_homes(model_storm$event)
  stopifnot(
    sum(model_homes$ground_up) / 1e6 == model_storm$gu,
    sum(model_homes$insured) / 1e6 == model_storm$loss
  )

  # Tower: one storm wholly retained, then the 1-in-75 and 1-in-400 occurrence losses.
  tower <- nearest_storms(events, c(
    "retained" = 0.75 * retention,
    "1-in-75"  = rp_value(oep, 75),
    "1-in-400" = rp_value(oep, 400)
  ))
  stopifnot(!anyDuplicated(tower$event), tower$loss[1] <= retention)

  # Quota share against excess of loss: eight storms spanning the programme, sorted by size.
  sharing <- nearest_storms(events, c(
    "0.5 x retention" = 0.5 * retention,
    "0.8 x retention" = 0.8 * retention,
    "2 x retention"   = 2 * retention,
    "mid Layer 1"     = midpoint[["Layer 1"]],
    "mid Layer 2"     = midpoint[["Layer 2"]],
    "mid Layer 3"     = midpoint[["Layer 3"]],
    "mid Cat bond"    = midpoint[["Cat bond"]],
    "1.25 x top"      = 1.25 * top
  )) |>
    arrange(loss)
  stopifnot(nrow(sharing) == 8, !anyDuplicated(sharing$event))

  # Waterfall: a storm inside the cat bond layer with the programme untouched earlier that year.
  bond <- layers[layers$layer == "Cat bond", ]
  earlier_recovering <- ave(as.numeric(events$rec > 0), events$year, FUN = cumsum) - (events$rec > 0)
  eligible <- events[events$loss > bond$attach & events$loss < bond$top & earlier_recovering == 0, ]
  stopifnot(nrow(eligible) > 0)
  waterfall <- nearest_storms(eligible, c("mid Cat bond" = midpoint[["Cat bond"]]))
  stopifnot(
    waterfall$loss > bond$attach, waterfall$loss < bond$top,
    !any(events$year == waterfall$year & events$event < waterfall$event & events$rec > 0)
  )

  list(model_storm = model_storm, model_homes = model_homes, tower = tower,
       sharing = sharing, waterfall = waterfall)
}

# --- Pricing per home ---------------------------------------------------------------------------

sim_pricing <- function(programme, n_homes) {
  years <- programme$years
  broker_ratio <- 0.15                    # ILLUSTRATIVE, share of premium
  insurer_ratio <- 0.15                   # ILLUSTRATIVE, share of premium
  expense_ratio <- broker_ratio + insurer_ratio
  coc_rate <- 0.10                        # ILLUSTRATIVE, a year on net capital
  per_home <- function(book_m) book_m * 1e6 / n_homes

  claims <- per_home(mean(years$gross))
  margin <- per_home(programme$ceded_premium - programme$expected_recoveries)
  coc <- per_home(coc_rate * programme$capital_net)
  premium <- (claims + margin + coc) / (1 - expense_ratio)

  components <- tibble(
    component = c("Everyday claims", "Storm claims", "Reinsurance margin", "Cost of capital", "Expenses"),
    amount = c(per_home(mean(years$everyday)), per_home(mean(years$storm)), margin, coc,
               expense_ratio * premium)
  )
  stopifnot(abs(sum(components$amount) - premium) < 1e-9)

  list(
    broker_ratio = broker_ratio, insurer_ratio = insurer_ratio, expense_ratio = expense_ratio,
    coc_rate = coc_rate,
    per_home = list(claims = claims, margin = margin, coc = coc,
                    expenses = expense_ratio * premium, premium = premium),
    components = components,
    gross_premium = n_homes * premium / 1e6          # book, $m
  )
}

# --- Three-peril reinsurer book -----------------------------------------------------------------

sim_perils <- function(n_years = 10000) {
  set.seed(7)
  # Compound Poisson with Pareto(x_m, alpha) severities, $m.
  annual_loss <- function(lambda, x_m, alpha) {
    k <- rpois(n_years, lambda)
    vapply(k, function(j) sum(x_m * runif(j)^(-1 / alpha)), numeric(1))
  }
  hurricane <- annual_loss(0.3, 20, 1.6)
  earthquake <- annual_loss(0.15, 30, 1.4)
  windstorm <- annual_loss(0.5, 15, 1.8)
  years <- tibble(year = seq_len(n_years), Hurricane = hurricane, Earthquake = earthquake,
                  Windstorm = windstorm) |>
    mutate(total = Hurricane + Earthquake + Windstorm)

  standalone <- vapply(years[c("Hurricane", "Earthquake", "Windstorm")], cap, numeric(1))
  together <- cap(years$total)
  # VaR is not subadditive in general; this checks that it is in this simulation.
  stopifnot(together < sum(standalone))

  list(years = years, standalone = standalone, separately = sum(standalone), together = together,
       diversification = sum(standalone) - together)
}

# --- Liability line and reserving ---------------------------------------------------------------

liability_pattern <- pgamma(1:10, 2, scale = 1.5) / pgamma(10, 2, scale = 1.5)

# Cumulative paid ($m) for n_ay accident years (rows) by 10 development years (columns).
sim_rect <- function(n_ay, seed) {
  set.seed(seed)
  ultimate <- 40 * 1.05^(seq_len(n_ay) - 1) * rlnorm(n_ay, 0, 0.10)
  incremental <- outer(ultimate, diff(c(0, liability_pattern))) *
    matrix(rlnorm(n_ay * 10, -0.02, 0.2), n_ay, 10)
  t(apply(incremental, 1, cumsum))
}

# Volume-weighted development factors from the cells with i + j - 1 <= k.
cl_factors <- function(C, k) {
  observed <- row(C) + col(C) - 1 <= k
  vapply(1:9, function(j) {
    rows <- observed[, j + 1]
    sum(C[rows, j + 1]) / sum(C[rows, j])
  }, numeric(1))
}

# Chain-ladder ultimate from a cumulative amount at development year d.
cl_ultimate <- function(amount, d, f) if (d == 10) amount else amount * prod(f[d:9])

sim_triangle <- function() {
  full <- sim_rect(10, 11)
  observed <- row(full) + col(full) - 1 <= 10
  f <- cl_factors(full, 10)
  latest_dev <- 11 - seq_len(10)
  latest <- full[cbind(seq_len(10), latest_dev)]
  estimate <- mapply(cl_ultimate, latest, latest_dev, MoreArgs = list(f = f))

  # Observed cells keep their values; the rest are projected by the development factors.
  projected <- full
  projected[!observed] <- NA
  for (j in 2:10) {
    gap <- !observed[, j]
    projected[gap, j] <- projected[gap, j - 1] * f[j - 1]
  }
  stopifnot(estimate[1] == latest[1], isTRUE(all.equal(projected[, 10], estimate)))

  list(
    full = full,
    cells = tibble(
      accident_year = as.vector(row(full)), dev_year = as.vector(col(full)),
      paid = as.vector(projected), known = as.vector(observed)
    ),
    factors = f,
    by_year = tibble(accident_year = seq_len(10), latest = latest, estimate = estimate,
                     truth = full[, 10]),
    reserve = sum(estimate - latest),
    true_reserve = sum(full[, 10] - latest)
  )
}

# 40 worlds: accident year 10's chain-ladder ultimate, re-estimated at each year end.
sim_drift <- function() {
  paths <- bind_rows(lapply(1:40, function(s) {
    C <- sim_rect(19, 100 + s)
    estimate <- vapply(10:19, function(k) {
      d <- k - 9
      cl_ultimate(C[10, d], d, cl_factors(C, k))
    }, numeric(1))
    tibble(world = s, dev_year = 1:10, estimate = estimate, ratio = estimate / C[10, 10])
  }))
  stopifnot(all(paths$ratio[paths$dev_year == 10] == 1))
  paths
}

# --- Assemble -----------------------------------------------------------------------------------

sim <- local({
  book <- sim_homes_book()
  programme <- sim_programme(book)
  list(
    homes = book$homes,
    events = programme$events,
    years = programme$years,
    programme = programme[setdiff(names(programme), c("events", "years"))],
    selected = sim_selected_events(book, programme),
    quota_share = 0.30,   # sharing comparison only; not part of the programme used for capital
    pricing = sim_pricing(programme, nrow(book$homes)),
    perils = sim_perils(),
    liability = list(pattern = liability_pattern, triangle = sim_triangle(), drift = sim_drift())
  )
})

# Headline values, one row.
sim_summary <- function(s = sim) {
  p <- s$programme
  price <- s$pricing$per_home
  oep <- rp_value(s$years$oep, c(10, 50, 100, 150, 200, 250))
  drift1 <- s$liability$drift$ratio[s$liability$drift$dev_year == 1]
  layer_values <- function(column, prefix) {
    setNames(as.list(p$layers[[column]]), paste0(prefix, c("_l1", "_l2", "_l3", "_bond")))
  }
  as_tibble(c(
    list(
      tiv_bn = sum(s$homes$si) / 1e9,
      storms = nrow(s$events),
      aal_everyday_m = mean(s$years$everyday),
      aal_storm_m = mean(s$years$storm),
      aal_gross_m = mean(s$years$gross)
    ),
    setNames(as.list(oep), paste0("oep_", c(10, 50, 100, 150, 200, 250), "_m")),
    list(retention_m = p$retention, top_m = p$top),
    layer_values("limit", "limit"),
    layer_values("p_hit", "p_hit"),
    layer_values("premium", "premium"),
    list(
      capital_gross_m = p$capital_gross,
      capital_net_m = p$capital_net,
      ceded_premium_m = p$ceded_premium,
      expected_recoveries_m = p$expected_recoveries,
      retro_premium_m = p$retro_premium,
      home_claims = price$claims,
      home_margin = price$margin,
      home_coc = price$coc,
      home_expenses = price$expenses,
      home_premium = price$premium,
      gross_premium_m = s$pricing$gross_premium,
      perils_separately_m = s$perils$separately,
      perils_together_m = s$perils$together,
      reserve_m = s$liability$triangle$reserve,
      true_reserve_m = s$liability$triangle$true_reserve,
      drift_dev1_min = min(drift1),
      drift_dev1_max = max(drift1),
      model_storm_m = s$selected$model_storm$loss,
      tower_storms_m = paste(signif(s$selected$tower$loss, 6), collapse = ";"),
      sharing_storms_m = paste(signif(s$selected$sharing$loss, 6), collapse = ";"),
      waterfall_storm_gu_m = s$selected$waterfall$gu,
      waterfall_storm_m = s$selected$waterfall$loss
    )
  ))
}
