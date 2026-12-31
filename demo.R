# =============================================================================
# demo.R
# Synthetic data for demo mode (FGS_DEMO_MODE=1). Sourced at the end of data.R,
# where it replaces every fetch_* function.
#
# NOTHING HERE TOUCHES A WAREHOUSE. There is no connection, no query and no
# write. All data is generated in memory from a fixed seed, so a given scenario
# looks the same every time.
#
# EVERYTHING IS FICTIONAL. The map is a hexagon cartogram of a rough outline of
# England, not real constituency boundaries. Constituency names, MPs, flood
# areas and rivers are invented, and email addresses use example.invalid, which
# can never be delivered. No real person is represented.
#
# ONE MODEL FEEDS EVERY TABLE. A storm track moves north-east across the
# country over five days. For each statement, day and flood source it gives
# every hexagon a likelihood and an impact, which map to a risk level through
# the same RISK_MATRIX the live app uses. Risk polygons, constituency and
# flood-area overlaps, the situation table, the changes since the previous
# statement and the briefing drafts are all derived from that one field, so
# they agree with each other.
#
# SCENARIOS (chosen per session in the demo controls):
#   quiet       almost nothing flagged
#   developing  Medium risk building over the north west (the default)
#   severe      High risk over a wide area
# =============================================================================

DEMO_SCENARIOS <- c("Quiet day" = "quiet", "Developing event" = "developing", "Severe event" = "severe")

.demo_env <- new.env(parent = emptyenv())

demo_memo <- function(key, expr) {
  if (!is.null(.demo_env[[key]])) return(.demo_env[[key]])
  value <- force(expr)
  assign(key, value, envir = .demo_env)
  value
}

# Run code with a fixed RNG seed without disturbing the process's own RNG.
demo_with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv())
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  })
  set.seed(seed)
  force(expr)
}

# Scenario and "simulate a pipeline problem" for THIS session. Held in the
# session, so two people using one deployed demo never affect each other.
demo_current <- function() {
  ses <- shiny::getDefaultReactiveDomain()
  ud  <- if (!is.null(ses)) ses$userData else NULL
  scn <- if (!is.null(ud) && !is.null(ud$demo_scenario)) ud$demo_scenario else "developing"
  list(scenario = scn, problem = !is.null(ud) && isTRUE(ud$demo_problem))
}


# =============================================================================
# GEOMETRY: a hexagon cartogram of England
# =============================================================================

demo_geometry <- function() demo_memo("geometry", demo_with_seed(20261016, {
  outline <- rbind(
    c(-5.70, 50.05), c(-4.90, 50.35), c(-4.20, 50.35), c(-3.40, 50.60), c(-2.40, 50.60),
    c(-1.20, 50.75), c(-0.10, 50.80), c(0.90, 50.85), c(1.40, 51.15), c(1.40, 51.40),
    c(0.60, 51.50), c(1.20, 51.80), c(1.70, 52.50), c(1.75, 52.90), c(0.40, 52.95),
    c(0.10, 53.20), c(0.10, 53.55), c(-0.40, 53.70), c(-0.10, 54.10), c(-0.90, 54.50),
    c(-1.40, 54.70), c(-1.60, 55.30), c(-1.90, 55.65), c(-2.10, 55.70), c(-2.40, 55.30),
    c(-3.00, 55.00), c(-3.40, 54.90), c(-3.60, 54.50), c(-3.30, 54.10), c(-2.90, 54.10),
    c(-3.00, 53.50), c(-3.20, 53.30), c(-3.00, 53.20), c(-2.90, 52.90), c(-3.00, 52.50),
    c(-3.10, 52.00), c(-2.70, 51.60), c(-3.00, 51.20), c(-3.80, 51.20), c(-4.50, 51.00),
    c(-4.60, 50.75), c(-5.00, 50.60), c(-5.50, 50.20), c(-5.70, 50.05))
  eng <- sf::st_sfc(sf::st_polygon(list(outline)), crs = 4326)
  eng_m <- sf::st_make_valid(sf::st_transform(eng, 3857))

  # Hexagons are laid out in Web Mercator, so they look regular on a web map.
  grid <- sf::st_make_grid(eng_m, cellsize = 52000, square = FALSE)
  keep <- lengths(sf::st_intersects(sf::st_centroid(grid), eng_m)) > 0
  hex  <- grid[keep]
  # Order west to east, then north to south, so ids are stable and readable.
  cen_m <- sf::st_coordinates(sf::st_centroid(hex))
  o <- order(round(cen_m[, 1] / 60000), -cen_m[, 2])
  hex <- hex[o]
  n <- length(hex)

  cen4326 <- sf::st_coordinates(sf::st_transform(sf::st_centroid(hex), 4326))
  coast_dist <- as.numeric(sf::st_distance(sf::st_centroid(hex), sf::st_boundary(eng_m)))

  stems <- c("Aldwyn","Brenmoor","Cardell","Dunmere","Eskwick","Fennick","Garrowby","Halvern",
             "Istwell","Jorvale","Kendrith","Lowmere","Marrick","Netherby","Orsley","Pennock",
             "Quillby","Ravensdale","Skellmoor","Tarnwick","Ulverby","Varnley","Wendmoor","Yarrowby",
             "Axholme","Bretby","Corvale","Drumlin","Elderby","Fallowmere","Grisedale","Hexley",
             "Inglemoor","Kirkvale","Langwith","Moorcote","Northwick","Oxmere","Pellham","Redmarsh")
  dirs <- c("North","South","East","West","Central","Vale","Heath","Moor","Coast","Hills")
  nm <- character(n); used <- character()
  for (i in seq_len(n)) repeat {
    cand <- if (runif(1) < 0.5) paste(sample(stems, 1), sample(dirs, 1))
            else sprintf("%s and %s", sample(stems, 1), sample(stems, 1))
    if (!(cand %in% used)) { nm[i] <- cand; used <- c(used, cand); break }
  }

  first <- c("Alex","Sam","Jo","Chris","Priya","Tom","Amara","Rhys","Ella","Imran","Hannah","Kofi","Maeve",
             "Dev","Lucy","Owen","Sofia","Callum","Nia","Ravi","Esme","Tariq","Freya","Jonas","Leila","Marcus")
  last  <- c("Ashdown","Penrose","Halloran","Okafor","Varley","Lindqvist","Marchetti","Thackeray",
             "Bellweather","Corrigan","Duquesne","Fairweather","Gantry","Holloway","Iverson","Jessop",
             "Kettleby","Lovelace","Merrow","Nightingale","Ormerod","Pargeter","Quenby","Radcliffe",
             "Sandiford","Trevelyan","Underhill","Vickery","Wadsworth","Yardley")
  mp_name <- character(n); seen <- character()
  for (i in seq_len(n)) repeat {
    cand <- paste(sample(first, 1), sample(last, 1))
    if (!(cand %in% seen)) { mp_name[i] <- cand; seen <- c(seen, cand); break }
  }
  vacant <- sample(n, 2L)
  mp_name[vacant] <- NA_character_
  parties <- sample(c("Civic Party", "Union Party", "Independent"), n, replace = TRUE, prob = c(.5, .35, .15))

  list(
    n = n,
    hex_m = hex,
    hex_area = as.numeric(sf::st_area(hex)),
    hex4326 = sf::st_transform(hex, 4326),
    eng_m = eng_m,
    table = data.table(
      constituency_id   = sprintf("DEMO-C%03d", seq_len(n)),
      constituency_name = nm,
      lon = cen4326[, 1], lat = cen4326[, 2],
      vuln = sample(1:4, n, replace = TRUE, prob = c(.30, .35, .25, .10)),
      coastal = coast_dist < 40000,
      mp_name = mp_name, mp_party = parties,
      mp_email = fifelse(is.na(mp_name), NA_character_,
                         paste0(tolower(gsub("[^A-Za-z]+", ".", mp_name)), ".mp@example.invalid")),
      mp_phone = fifelse(is.na(mp_name), NA_character_, "0000 000 0000")
    )
  )
}))

# Fictional flood warning and flood alert areas: small discs placed over the map.
demo_ea_areas <- function() demo_memo("ea_areas", demo_with_seed(7711, {
  g <- demo_geometry()
  n <- 96L
  idx <- sample(g$n, n)
  rivers <- c("Aldwyn","Brenn","Cardell","Dunmere","Esk","Fenn","Garrow","Halvern","Ister","Jorrow","Kend","Lowe")
  disc <- sf::st_buffer(sf::st_centroid(g$hex_m[idx]), dist = runif(n, 12000, 22000))
  type <- sample(c("flood_warning", "flood_alert"), n, replace = TRUE, prob = c(.35, .65))
  list(
    geom_m = disc, geom4326 = sf::st_transform(disc, 4326), area_m2 = as.numeric(sf::st_area(disc)),
    table = data.table(
      ea_area_code = sprintf("DEMO-%s-%03d", ifelse(type == "flood_warning", "FWA", "FAA"), seq_len(n)),
      ea_area_name = sprintf("River %s at %s", sample(rivers, n, replace = TRUE),
                             sub(" .*", "", g$table$constituency_name[idx])),
      ea_area_type = type,
      ea_area = sample(c("Wessex", "Thames", "Yorkshire", "North East", "East Anglia", "Devon and Cornwall"), n, replace = TRUE)
    )
  )
}))


# =============================================================================
# THE RISK FIELD
# =============================================================================

DEMO_LEVELS <- c("Very Low", "Low", "Medium", "High")

# The storm is anchored to the calendar, not to a forecast day number, so two
# statements that cover the same date describe the same storm and differ only
# because the later one is more (or less) confident. k is whole days from
# today: k = 0 is today, k = 4 is four days ahead, k < 0 is the build-up.
DEMO_K_RANGE <- -7:4
demo_track  <- function(k) cbind(lon = -3.4 + 0.75 * k, lat = 54.7 - 0.40 * k)
demo_day_f  <- function(k) {
  f <- c(`-7` = .10, `-6` = .10, `-5` = .15, `-4` = .25, `-3` = .35, `-2` = .50, `-1` = .70,
         `0` = .95, `1` = 1.00, `2` = .90, `3` = .65, `4` = .45)
  unname(f[as.character(pmin(4L, pmax(-7L, k)))])
}

demo_statements_table <- function(scn) demo_memo(paste0("stmts_", scn), {
  today  <- Sys.Date()
  ids    <- 4805:4812
  scales <- switch(scn,
    quiet      = rep(0.18, 8),
    developing = c(.15, .22, .32, .45, .60, .75, .88, .95),
    severe     = c(.20, .30, .50, .70, .90, 1.10, 1.30, 1.55))
  top <- scales[8]
  headline <- function(s) {
    if (s < 0.30) return("Little or no flood risk across England over the next five days.")
    if (s < 0.75) return("Showers and longer spells of rain bring a Low flood risk from rivers and surface water in the north west of England, with a chance of Medium in places.")
    if (s < 1.20) return("Heavy rain moving north-east brings a Medium flood risk from rivers and surface water, peaking over the north west and northern England on days 2 and 3.")
    "Prolonged heavy rain on saturated ground brings a High flood risk from rivers and surface water across northern England, with flooding of homes and businesses likely and disruption to travel."
  }
  data.table(
    statement_id = ids,
    issued_at    = format(as.POSIXct(paste(today - 7:0, "09:30:00"), tz = "UTC"), "%Y-%m-%dT%H:%M:%S"),
    scale        = scales,
    headline     = vapply(scales, headline, character(1)),
    source_coastal = ifelse(scales > 0.6, "Large waves along western coasts may bring spray and overtopping at high tide.", "No significant coastal flood risk."),
    source_surface = ifelse(scales > 0.3, "Intense downpours may cause surface water flooding, especially in urban areas.", "Surface water flooding is unlikely."),
    source_ground  = ifelse(scales > 0.9, "Groundwater levels are rising in vulnerable areas.", "No groundwater flood risk."),
    source_river   = ifelse(scales > 0.3, "River levels will rise and stay high; responsive catchments will react quickly.", "River levels are normal."),
    england_forecast = ifelse(scales > 0.3, "An active frontal system crosses the country from the west, slowing over the north west.", "Settled for most of England."),
    pdf_url = NA_character_
  )
})

# Noise per cell, source and calendar day, fixed for the whole process.
demo_noise <- function() demo_memo("noise", demo_with_seed(4242, {
  n <- demo_geometry()$n
  array(runif(n * 4L * length(DEMO_K_RANGE), -0.07, 0.07), dim = c(n, 4L, length(DEMO_K_RANGE)))
}))

DEMO_SOURCES <- c("river", "surface", "coastal", "ground")

# Per-hexagon intensity (0 to about 1.5) for one scale, calendar day k and source.
demo_intensity <- function(scale, k, source) {
  g <- demo_geometry()$table
  aspect <- 1.66   # 1 / cos(53 degrees): keeps the storm round on the map
  field <- function(kk) {
    kk <- max(min(DEMO_K_RANGE), kk)
    cen <- demo_track(kk)
    dx <- g$lon - cen[1L, "lon"]; dy <- (g$lat - cen[1L, "lat"]) * aspect
    demo_day_f(kk) * exp(-(dx^2 + dy^2) / (2 * 1.5^2))
  }
  base <- switch(source,
    surface = field(k),
    river   = 0.75 * field(k) + 0.55 * field(k - 1L),
    coastal = ifelse(g$coastal & g$lon < -2.5, 0.85 * field(k), 0),
    ground  = 0.45 * (0.75 * field(k - 1L) + 0.55 * field(k - 2L)))
  noise <- demo_noise()[, match(source, DEMO_SOURCES), match(k, DEMO_K_RANGE)]
  pmax(0, scale * base + ifelse(base > 0.05, noise, 0))
}

# Flagged hexagons for one statement scale, day and source.
demo_cells <- function(scale, k) {
  g <- demo_geometry()$table
  out <- lapply(DEMO_SOURCES, function(src) {
    int <- demo_intensity(scale, k, src)
    y <- ifelse(int < 0.24, 0L, pmin(4L, 1L + as.integer(floor((int - 0.24) / 0.22))))
    x <- pmin(4L, pmax(1L, as.integer(round(g$vuln * (0.55 + 0.7 * int)))))
    data.table(constituency_id = g$constituency_id, hex = seq_len(nrow(g)), source = src, x = x, y = y)[y >= 1L]
  })
  cells <- rbindlist(out)
  if (nrow(cells) == 0L) return(cells[, `:=`(risk_colour = character(), risk_level = character(), rank = integer())])
  cells <- merge(cells, RISK_MATRIX[, .(x, y, risk_colour = colour)], by = c("x", "y"), all.x = TRUE, sort = FALSE)
  cells[, risk_level := RISK_LEVEL_BY_COLOUR[risk_colour]]
  cells[, rank := match(risk_level, DEMO_LEVELS)]
  cells[]
}

# Risk polygons for one statement and day (sf, EPSG:4326), in the live schema.
demo_polygons <- function(scn, stmt_id, day) demo_memo(sprintf("poly_%s_%d_%d", scn, stmt_id, day), {
  st <- demo_statements_table(scn)[statement_id == stmt_id]
  g  <- demo_geometry()
  empty <- function() sf::st_sf(
    poly_id = integer(), source = character(), day_index = integer(), forecast_date = as.Date(character()),
    risk_x = integer(), risk_y = integer(), impact_label = character(), likelihood_label = character(),
    risk_level = character(), risk_colour = character(), geometry = sf::st_sfc(), crs = 4326)
  if (nrow(st) == 0L) return(empty())
  offset <- match(as.integer(stmt_id), demo_statements_table(scn)$statement_id) - 8L   # 0 for the newest
  cells <- demo_cells(st$scale, offset + day - 1L)
  if (nrow(cells) == 0L) return(empty())
  groups <- unique(cells[, .(source, x, y, risk_colour, risk_level)])
  groups <- groups[order(source, x, y)]
  geoms <- lapply(seq_len(nrow(groups)), function(i) {
    members <- cells[source == groups$source[i] & x == groups$x[i] & y == groups$y[i], hex]
    sf::st_buffer(sf::st_union(g$hex_m[members]), 6000)
  })
  fdate <- as.Date(substr(st$issued_at, 1, 10)) + day - 1L
  out <- data.table(
    poly_id = seq_len(nrow(groups)) + 1000L * day, source = groups$source, day_index = as.integer(day),
    forecast_date = fdate, risk_x = groups$x, risk_y = groups$y,
    impact_label = IMPACT_LABELS[groups$x], likelihood_label = LIKELIHOOD_LABELS[groups$y],
    risk_level = groups$risk_level, risk_colour = groups$risk_colour)
  sf::st_sf(out, geometry = sf::st_transform(sf::st_sfc(do.call(c, geoms), crs = 3857), 4326))
})

# Overlap of each polygon with each target, as a share of the target's area.
# One spatial call for the lot (not one per pair).
demo_overlap <- function(polys_m, targets_m, target_area) {
  none <- data.table(poly = integer(), target = integer(), pct = numeric())
  if (length(polys_m) == 0L) return(none)
  a <- sf::st_sf(poly = seq_along(polys_m), geometry = polys_m)
  b <- sf::st_sf(target = seq_along(targets_m), geometry = targets_m)
  x <- suppressWarnings(sf::st_intersection(a, b))
  if (nrow(x) == 0L) return(none)
  x <- x[sf::st_is(x, c("POLYGON", "MULTIPOLYGON")), ]
  if (nrow(x) == 0L) return(none)
  d <- data.table(poly = x$poly, target = x$target, area = as.numeric(sf::st_area(x)))
  d[, .(pct = pmin(1, sum(area) / target_area[target[1L]])), by = .(poly, target)]
}

# Constituency overlaps for one statement and day (live schema, no geometry).
demo_const_inter <- function(scn, stmt_id, day) demo_memo(sprintf("cinter_%s_%d_%d", scn, stmt_id, day), {
  g <- demo_geometry(); polys <- demo_polygons(scn, stmt_id, day)
  none <- data.table(constituency_id = character(), constituency_name = character(), source = character(),
    risk_x = integer(), risk_y = integer(), risk_colour = character(), risk_level = character(),
    intersection_pct = numeric(), forecast_date = as.Date(character()))
  if (nrow(polys) == 0L) return(none)
  m <- demo_overlap(sf::st_transform(sf::st_geometry(polys), 3857), g$hex_m, g$hex_area)[pct >= 0.02]
  if (nrow(m) == 0L) return(none)
  p <- sf::st_drop_geometry(polys)
  data.table(
    constituency_id = g$table$constituency_id[m$target], constituency_name = g$table$constituency_name[m$target],
    source = p$source[m$poly], risk_x = p$risk_x[m$poly], risk_y = p$risk_y[m$poly],
    risk_colour = p$risk_colour[m$poly], risk_level = p$risk_level[m$poly],
    intersection_pct = m$pct, forecast_date = p$forecast_date[m$poly])
})

# Flood warning / alert area overlaps for one statement and day.
demo_ea_inter <- function(scn, stmt_id, day) demo_memo(sprintf("eainter_%s_%d_%d", scn, stmt_id, day), {
  ea <- demo_ea_areas(); polys <- demo_polygons(scn, stmt_id, day)
  none <- data.table(ea_area_code = character(), ea_area_name = character(), ea_area_type = character(),
    source = character(), risk_level = character(), risk_colour = character(), risk_x = integer(),
    risk_y = integer(), intersection_pct = numeric())
  if (nrow(polys) == 0L) return(none)
  m <- demo_overlap(sf::st_transform(sf::st_geometry(polys), 3857), ea$geom_m, ea$area_m2)[pct >= 0.25]  # the live rule for polygons
  if (nrow(m) == 0L) return(none)
  p <- sf::st_drop_geometry(polys)
  out <- data.table(
    ea_area_code = ea$table$ea_area_code[m$target], ea_area_name = ea$table$ea_area_name[m$target],
    ea_area_type = ea$table$ea_area_type[m$target], source = p$source[m$poly],
    risk_level = p$risk_level[m$poly], risk_colour = p$risk_colour[m$poly],
    risk_x = p$risk_x[m$poly], risk_y = p$risk_y[m$poly], intersection_pct = m$pct)
  out[order(match(risk_colour, c("Red", "Amber", "Yellow", "Green")), -intersection_pct)]
})

demo_stmt_row <- function(scn, stmt_id) {
  st <- demo_statements_table(scn)[statement_id == as.integer(stmt_id)]
  if (nrow(st) == 0L) NULL else st
}
demo_latest_id <- function(scn) max(demo_statements_table(scn)$statement_id)


# =============================================================================
# DERIVED PRODUCTS (the same shapes as the pipeline's tables)
# =============================================================================

# Worst rank per constituency and day (any source), from overlaps of 25% or more.
demo_rank_by_day <- function(scn, stmt_id) demo_memo(sprintf("rankday_%s_%d", scn, stmt_id), {
  g <- demo_geometry()$table
  per_day <- lapply(1:5, function(d) {
    ci <- demo_const_inter(scn, stmt_id, d)
    if (nrow(ci) == 0L) return(NULL)
    ci <- ci[intersection_pct >= 0.25]
    if (nrow(ci) == 0L) return(NULL)
    ci[, .(rank = max(match(risk_level, DEMO_LEVELS)),
           sources = paste(sort(unique(source[match(risk_level, DEMO_LEVELS) == max(match(risk_level, DEMO_LEVELS))])), collapse = ", ")),
       by = constituency_id][, day := d]
  })
  rbindlist(per_day)
})

demo_changes_for <- function(scn, stmt_id) demo_memo(sprintf("changes_%s_%d", scn, stmt_id), {
  st <- demo_statements_table(scn)
  idx <- match(as.integer(stmt_id), st$statement_id)
  empty <- data.table(constituency_id = character(), constituency_name = character(), forecast_date = character(),
    day_index = integer(), source = character(), previous_rank = integer(), new_rank = integer(),
    rank_change = integer(), change_type = character())
  if (is.na(idx) || idx == 1L) return(empty)
  prev_id <- st$statement_id[idx - 1L]
  by_cell <- function(sid, day) {
    ci <- demo_const_inter(scn, sid, day)
    if (nrow(ci) == 0L) return(NULL)
    ci <- ci[intersection_pct >= 0.25]
    if (nrow(ci) == 0L) return(NULL)
    ci[, .(rank = max(match(risk_level, DEMO_LEVELS))), by = .(constituency_id, constituency_name, source, forecast_date)]
  }
  # Only dates both statements cover: day d of this one is day d + 1 of the previous.
  rows <- lapply(1:4, function(d) {
    a <- by_cell(stmt_id, d); b <- by_cell(prev_id, d + 1L)
    keys <- unique(rbindlist(list(
      if (!is.null(a)) a[, .(constituency_id, constituency_name, source, forecast_date)],
      if (!is.null(b)) b[, .(constituency_id, constituency_name, source, forecast_date)]), fill = TRUE))
    if (nrow(keys) == 0L) return(NULL)
    keys[, day_index := d]
    keys[, new_rank := 0L]; keys[, previous_rank := 0L]
    if (!is.null(a)) keys[a, new_rank := i.rank, on = c("constituency_id", "source", "forecast_date")]
    if (!is.null(b)) keys[b, previous_rank := i.rank, on = c("constituency_id", "source", "forecast_date")]
    keys
  })
  ch <- rbindlist(rows)
  if (nrow(ch) == 0L) return(empty)
  ch <- ch[new_rank != previous_rank]
  if (nrow(ch) == 0L) return(empty)
  ch[, rank_change := new_rank - previous_rank]
  ch[, change_type := fcase(previous_rank == 0L, "new", new_rank == 0L, "cleared",
                            rank_change > 0L, "escalated", default = "de_escalated")]
  ch[, forecast_date := as.character(forecast_date)]
  ch[order(-new_rank, -rank_change, constituency_name),
     .(constituency_id, constituency_name, forecast_date, day_index, source, previous_rank, new_rank, rank_change, change_type)]
})

# One row per constituency for any statement. Only the newest statement has
# warnings and alerts in force: the pipeline keeps no history of them, so for
# an older statement they are NA, exactly as the real look-back returns them.
demo_situation_for <- function(scn, sid) demo_memo(sprintf("situation_%s_%d", scn, sid), {
  g <- demo_geometry()$table
  st  <- demo_stmt_row(scn, sid)
  is_latest <- sid == demo_latest_id(scn)
  days <- demo_rank_by_day(scn, sid)
  ch   <- demo_changes_for(scn, sid)
  esc  <- unique(ch[change_type %in% c("new", "escalated"), constituency_id])

  wide <- data.table(constituency_id = g$constituency_id)
  for (d in 1:5) {
    r <- if (is.null(days) || nrow(days) == 0L) NULL else days[day == d]
    wide[, (paste0("fgs_rank_day", d)) := 0L]
    if (!is.null(r) && nrow(r) > 0L) wide[r, (paste0("fgs_rank_day", d)) := i.rank, on = "constituency_id"]
  }
  rk <- as.matrix(wide[, paste0("fgs_rank_day", 1:5), with = FALSE])
  wide[, fgs_worst_rank := apply(rk, 1L, max)]
  first_day <- apply(rk, 1L, function(r) if (max(r) == 0L) NA_integer_ else which(r == max(r))[1L])
  fdate <- as.Date(substr(st$issued_at, 1, 10))
  wide[, fgs_worst_date := as.character(fdate + first_day - 1L)]
  # Sources behind the worst risk across ALL days, as the pipeline's job 19 does
  # (collect_set over every cell at the worst rank), not just the first day.
  cell_ranks <- rbindlist(lapply(1:5, function(d) {
    ci <- demo_const_inter(scn, sid, d)[intersection_pct >= 0.25]
    if (nrow(ci) == 0L) return(NULL)
    ci[, .(rank = max(match(risk_level, DEMO_LEVELS))), by = .(constituency_id, source)]
  }))
  src <- rep(NA_character_, nrow(wide))
  if (!is.null(cell_ranks) && nrow(cell_ranks) > 0L) {
    w <- cell_ranks[, .(worst = max(rank)), by = constituency_id]
    top <- merge(cell_ranks, w, by = "constituency_id")[rank == worst, .(s = paste(sort(unique(source)), collapse = ", ")), by = constituency_id]
    src <- top$s[match(wide$constituency_id, top$constituency_id)]
  }
  wide[, fgs_worst_sources := src]
  wide[, fgs_worst_level := fifelse(fgs_worst_rank == 0L, "None", DEMO_LEVELS[pmax(1L, fgs_worst_rank)])]
  wide[, `:=`(fgs_escalated = constituency_id %in% esc, fgs_changed = constituency_id %in% ch$constituency_id)]

  # Warnings in force: flood areas flagged Medium or above on days 1 to 3.
  geo <- demo_geometry(); ea <- demo_ea_areas()
  warn <- if (!is_latest) data.table(ea_area_code = character(), ea_area_type = character(), rank = integer()) else rbindlist(lapply(1:3, function(d) {
    ei <- demo_ea_inter(scn, sid, d)
    ei[match(risk_level, DEMO_LEVELS) >= 3L, .(ea_area_code, ea_area_type, rank = match(risk_level, DEMO_LEVELS))]
  }))
  wide[, `:=`(severe_warnings = 0L, warnings = 0L, alerts = 0L)]
  if (nrow(warn) > 0L) {
    warn <- warn[, .(ea_area_type = ea_area_type[1L], rank = max(rank)), by = ea_area_code]
    hit <- sf::st_intersects(ea$geom_m[match(warn$ea_area_code, ea$table$ea_area_code)], geo$hex_m)
    for (i in seq_len(nrow(warn))) for (h in hit[[i]]) {
      cid <- g$constituency_id[h]
      if (warn$ea_area_type[i] == "flood_warning") {
        if (warn$rank[i] >= 4L) wide[constituency_id == cid, severe_warnings := severe_warnings + 1L]
        else                    wide[constituency_id == cid, warnings := warnings + 1L]
      } else wide[constituency_id == cid, alerts := alerts + 1L]
    }
  }
  wide[, has_active_warning := severe_warnings + warnings + alerts > 0L]
  in_force <- warn[, .(flood_area_id = ea_area_code,
                       severity_level = fifelse(ea_area_type != "flood_warning", 3L, fifelse(rank >= 4L, 1L, 2L)))]
  if (!is_latest) wide[, `:=`(severe_warnings = NA_integer_, warnings = NA_integer_, alerts = NA_integer_, has_active_warning = NA)]

  out <- merge(g[, .(constituency_id, constituency_name, mp_name, mp_party, mp_email, mp_phone)], wide, by = "constituency_id", sort = FALSE)
  out[, `:=`(mp_matched = !is.na(mp_name), fgs_statement_id = sid, fgs_issued_at = st$issued_at)]
  setcolorder(out, c("constituency_id", "constituency_name", "mp_matched", "mp_name", "mp_party", "mp_email", "mp_phone",
                     "fgs_statement_id", "fgs_issued_at", "fgs_worst_rank", "fgs_worst_level", "fgs_worst_date",
                     "fgs_worst_sources", paste0("fgs_rank_day", 1:5), "fgs_changed", "fgs_escalated",
                     "severe_warnings", "warnings", "alerts", "has_active_warning"))
  if (is_latest) assign(scn, in_force, envir = demo_inforce_store)
  out[]
})

demo_situation <- function(scn) demo_situation_for(scn, demo_latest_id(scn))

demo_briefings_for <- function(scn, sid) demo_memo(sprintf("briefings_%s_%d", scn, sid), {
  s <- demo_situation_for(scn, sid)[fgs_worst_rank >= 3L & !is.na(mp_name)]
  if (nrow(s) == 0L) return(data.table(statement_id = integer(), constituency_id = character(), constituency_name = character(),
    mp_name = character(), mp_email = character(), worst_rank = integer(), worst_level = character(), worst_date = character(),
    is_escalation = logical(), has_active_warning = logical(), subject = character(), body = character(),
    status = character(), reviewed_by = character()))
  st <- demo_stmt_row(scn, sid)
  issued <- parse_utc(st$issued_at)
  s[, `:=`(
    statement_id = sid, worst_rank = fgs_worst_rank, worst_level = fgs_worst_level,
    worst_date = fgs_worst_date, is_escalation = fgs_escalated,
    subject = sprintf("Flood Guidance Statement: %s flood risk forecast for %s on %s", fgs_worst_level,
                      constituency_name, format(as.Date(fgs_worst_date), "%A %d %B")))]
  s[, body := vapply(seq_len(.N), function(i) {
    r <- s[i]
    days <- paste(sprintf("Day %d %s", 1:5, RANK_LABELS[unlist(r[, paste0("fgs_rank_day", 1:5), with = FALSE]) + 1L]), collapse = ", ")
    force <- if (isTRUE(r$has_active_warning)) sprintf("%d severe flood warning(s), %d flood warning(s) and %d flood alert(s) are currently in force in the constituency.",
                                                       r$severe_warnings, r$warnings, r$alerts)
             else if (is.na(r$has_active_warning)) "Warnings in force at the time are not held for this statement."
             else "No flood warnings or alerts are currently in force in the constituency."
    paste0("Dear ", r$mp_name, ",\n\n",
           "The Flood Guidance Statement issued at ", format(issued, "%H:%M"), " on ", format(issued, "%d %B %Y"),
           " forecasts a ", r$fgs_worst_level, " risk of ", r$fgs_worst_sources, " flooding in ", r$constituency_name,
           " on ", format(as.Date(r$fgs_worst_date), "%A %d %B"), ".",
           if (r$fgs_escalated) " The risk has risen since the previous statement." else "", "\n\n",
           force, "\n\nForecast by day: ", days, ".\n\n[Sender name and role]\n[Contact details]")
  }, character(1))]
  s[, `:=`(status = "draft", reviewed_by = NA_character_)]
  s[order(-worst_rank, constituency_name),
    .(statement_id, constituency_id, constituency_name, mp_name, mp_email, worst_rank, worst_level, worst_date,
      is_escalation, has_active_warning = fifelse(is.na(has_active_warning), FALSE, has_active_warning), subject, body, status, reviewed_by)]
})

demo_briefings <- function(scn) demo_briefings_for(scn, demo_latest_id(scn))

demo_exposure <- function(scn) demo_memo(paste0("exposure_", scn), demo_with_seed(99, {
  g <- demo_geometry()$table
  mons <- rev(format(seq(as.Date(format(Sys.Date(), "%Y-%m-01")), by = "-1 month", length.out = 12L), "%Y-%m"))
  season <- c(1.0, 0.9, 0.7, 0.35, 0.2, 0.15, 0.15, 0.25, 0.4, 0.7, 0.9, 1.0)   # Jan..Dec
  aspect <- 1.66
  prone <- exp(-(((g$lon + 2.3)^2 + ((g$lat - 54.0) * aspect)^2) / (2 * 2.2^2))) * (0.5 + 0.25 * g$vuln)
  covered <- vapply(mons, function(m) {
    if (m == mons[length(mons)]) as.integer(format(Sys.Date(), "%d"))
    else as.integer(format(seq(as.Date(paste0(m, "-01")), by = "month", length.out = 2L)[2L] - 1L, "%d"))
  }, integer(1))
  d <- CJ(i = seq_len(nrow(g)), m = seq_along(mons))
  d[, `:=`(month = mons[m], days_covered = covered[m],
           lambda = 9 * prone[i] * season[as.integer(substr(mons[m], 6, 7))] *
                    (if (scn == "quiet") 0.4 else if (scn == "severe") 1.3 else 1))]
  d[, days_medium_or_above := pmin(days_covered, rpois(.N, lambda * 0.45))]
  d[, days_flagged := pmin(days_covered, days_medium_or_above + rpois(.N, lambda * 0.9))]
  d <- d[days_flagged > 0L]
  d[, `:=`(constituency_id = g$constituency_id[i], constituency_name = g$constituency_name[i],
           source = "any", worst_rank = ifelse(days_medium_or_above > 0L, 3L, 2L))]
  d[, .(constituency_id, constituency_name, month, source, days_medium_or_above, days_flagged, worst_rank, days_covered)]
}))

demo_health <- function(problem) {
  stamp <- format(Sys.time() - 180, "%Y-%m-%dT%H:%M:%S+00:00", tz = "UTC")
  checks <- data.table(
    check_name = c("fgs_latest_statement", "fgs_intersections_pending", "situation_table_age", "warnings_current_age",
                   "warnings_unlinked", "mp_details_age", "mp_count", "constituency_count", "mps_unmatched"),
    status = c("ok", "ok", "ok", "ok", "ok", "ok", "ok", "ok", "info"),
    value  = c("1.2 h", "0", "0.1 h", "0.1 h", "0", "2.0 days", "148", "150", "2"),
    detail = c("newest statement issued 09:30", "all statements intersected", "last built a few minutes ago",
               "last ingest a few minutes ago", "", "MP details refreshed this week", "", "", "2 vacant seats"))
  if (problem) {
    checks[check_name == "mp_details_age", `:=`(status = "fail", value = "21 days", detail = "MP details 21 days old (fail at 14)")]
    checks[check_name == "warnings_unlinked", `:=`(status = "warn", value = "3", detail = "3 warnings match no constituency")]
  }
  worst <- if (any(checks$status == "fail")) "fail" else if (any(checks$status == "warn")) "warn" else "ok"
  failing <- checks$check_name[checks$status == "fail"]
  rbind(checks, data.table(check_name = "overall", status = worst, value = "",
                           detail = paste0("worst of the checks above", if (length(failing)) paste0("; failing: ", paste(failing, collapse = ", ")) else "")))[
    , checked_at := stamp][]
}


# =============================================================================
# THE fetch_* FUNCTIONS (replacing the warehouse versions, same signatures)
# =============================================================================

fetch_recent_statements <- function(n = 20L) {
  st <- demo_statements_table(demo_current()$scenario)
  out <- head(st[order(-issued_at), .(statement_id, issued_at, headline, source_coastal, source_surface,
                                      source_ground, source_river, england_forecast, pdf_url)], n)
  # The warehouse returns the time as text ("2026-10-15T09:30:00"), which R's
  # as.POSIXct() reads as midnight. Keep it as text so the demo exercises the
  # same path (as_utc() in helpers.R) as the live app.
  out[]
}

fetch_latest_statement <- function() {
  scn <- demo_current()$scenario
  st <- demo_stmt_row(scn, demo_latest_id(scn))
  sit <- demo_situation(scn)
  out <- list(statement_id = st$statement_id, issued_at = st$issued_at, headline = st$headline)
  for (d in 1:5) out[[paste0("flood_risk_trend_day", d)]] <- RANK_LABELS[max(sit[[paste0("fgs_rank_day", d)]]) + 1L]
  out
}

fetch_statement_days <- function(n = 1000L) {
  st <- fetch_recent_statements(n); rank <- c(`very low` = 1L, low = 2L, medium = 3L, high = 4L)
  worst <- vapply(st$statement_id, function(id) { v <- unlist(lapply(1:5, function(d) rank[tolower(fetch_risk_polygons(id, d)$risk_level)])); if (length(v) == 0L) NA_integer_ else max(v) }, integer(1))
  st[, .(statement_id, issued_at, headline)][, `:=`(worst = worst, areas = ifelse(is.na(worst), 0L, 1L))][]
}
# From the same invented episodes as the area pages, so that the two agree.
fetch_in_force_on <- function(day) {
  a <- demo_ea_areas()$table; e <- rbindlist(lapply(a$ea_area_code, fetch_area_episodes), fill = TRUE); t <- as.POSIXct(format(as.Date(day)), tz = "UTC")
  e <- e[start_time < t + 86400 & (is.na(end_time) | end_time >= t)]; e[, ea_area_name := a$ea_area_name[match(ea_area_code, a$ea_area_code)]][]
}

fetch_risk_polygons <- function(statement_id, day_index) {
  demo_polygons(demo_current()$scenario, as.integer(statement_id), as.integer(day_index))
}

fetch_ea_areas_for_statement <- function(statement_id, day_index) {
  demo_ea_inter(demo_current()$scenario, as.integer(statement_id), as.integer(day_index))[, .(
    ea_area_code, ea_area_name, ea_area_type, source, risk_level, risk_colour, risk_x, risk_y, intersection_pct)]
}

fetch_ea_geometry <- function(statement_id, day_index) {
  ei <- fetch_ea_areas_for_statement(statement_id, day_index)
  ea <- demo_ea_areas()
  if (nrow(ei) == 0L) {
    return(sf::st_sf(ea_area_code = character(), ea_area_name = character(), ea_area_type = character(),
                     risk_x = integer(), risk_y = integer(),
                     risk_colour = character(), risk_level = character(), intersection_pct = numeric(),
                     source = character(), geometry = sf::st_sfc(), crs = 4326))
  }
  sf::st_sf(ei[, .(ea_area_code, ea_area_name, ea_area_type, risk_x, risk_y, risk_colour, risk_level, intersection_pct, source)],
            geometry = ea$geom4326[match(ei$ea_area_code, ea$table$ea_area_code)])
}

fetch_constituencies_for_statement <- function(statement_id, day_index) {
  demo_const_inter(demo_current()$scenario, as.integer(statement_id), as.integer(day_index))[, .(
    constituency_id, constituency_name, source, risk_x, risk_y, risk_colour, risk_level, intersection_pct)]
}

fetch_constituency_geometry <- function(statement_id, day_index) {
  ci <- unique(fetch_constituencies_for_statement(statement_id, day_index))
  g <- demo_geometry()
  if (nrow(ci) == 0L) {
    return(sf::st_sf(constituency_id = character(), constituency_name = character(), source = character(),
                     risk_x = integer(), risk_y = integer(), risk_colour = character(), risk_level = character(),
                     intersection_pct = numeric(), geometry = sf::st_sfc(), crs = 4326))
  }
  sf::st_sf(ci, geometry = g$hex4326[match(ci$constituency_id, g$table$constituency_id)])
}

fetch_summary_counts <- function(statement_id, day_index) {
  scn <- demo_current()$scenario; sid <- as.integer(statement_id); d <- as.integer(day_index)
  list(polygon_count = nrow(demo_polygons(scn, sid, d)),
       ea_area_count = uniqueN(demo_ea_inter(scn, sid, d)$ea_area_code),
       constituency_count = uniqueN(demo_const_inter(scn, sid, d)$constituency_id))
}

fetch_ea_constituency_mp <- function() demo_memo("ea_constituency_mp", {
  g <- demo_geometry(); ea <- demo_ea_areas()
  m <- demo_overlap(ea$geom_m, g$hex_m, g$hex_area)
  data.table(ea_area_code = ea$table$ea_area_code[m$poly], constituency_id = g$table$constituency_id[m$target],
             constituency_name = g$table$constituency_name[m$target],
             constituency_overlap_pct = m$pct, mp_name = g$table$mp_name[m$target],
             mp_party = g$table$mp_party[m$target], mp_email = g$table$mp_email[m$target],
             mp_phone = g$table$mp_phone[m$target])
})

# The areas and the constituencies they overlap, with the area's name and kind, for the Exports tab.
fetch_area_constituency_links <- function() demo_memo("area_constituency_links", {
  ea <- demo_ea_areas()$table
  lk <- fetch_ea_constituency_mp()
  k <- match(lk$ea_area_code, ea$ea_area_code)
  data.table(ea_area_code = lk$ea_area_code, ea_area_name = ea$ea_area_name[k],
             area_kind = ifelse(ea$ea_area_type[k] == "flood_warning", "Flood warning", "Flood alert"),
             type_text = ifelse(ea$ea_area_type[k] == "flood_warning", "Flood Warning Fluvial", "Flood Alert Fluvial"),
             county = "Demo county", river_or_sea = sub(" at .*", "", ea$ea_area_name[k]),
             constituency_id = lk$constituency_id, constituency_name = lk$constituency_name,
             share_of_area_in_constituency = lk$constituency_overlap_pct,
             mp_name = lk$mp_name, mp_party = lk$mp_party, mp_email = lk$mp_email)
})

fetch_pipeline_health <- function() demo_health(demo_current()$problem)

fetch_changes <- function(statement_id) demo_changes_for(demo_current()$scenario, as.integer(statement_id))

fetch_changes_log <- function(statement_id) {
  st <- demo_statements_table(demo_current()$scenario)
  idx <- match(as.integer(statement_id), st$statement_id)
  if (is.na(idx) || idx == 1L) return(data.table())      # the oldest has nothing before it, so is never compared
  ch <- demo_changes_for(demo_current()$scenario, as.integer(statement_id))
  scn <- demo_current()$scenario
  now_rk  <- demo_situation_for(scn, as.integer(statement_id))$fgs_worst_rank
  prev_rk <- demo_situation_for(scn, st$statement_id[idx - 1L])$fgs_worst_rank
  data.table(statement_id = as.integer(statement_id), previous_statement_id = st$statement_id[idx - 1L],
             previous_issued_at = st$issued_at[idx - 1L], days_compared_from = NA_character_,
             days_compared_to = NA_character_, n_changes = nrow(ch), status = "compared",
             flagged_previous = sum(prev_rk >= 1L, na.rm = TRUE), flagged_new = sum(now_rk >= 1L, na.rm = TRUE),
             medium_plus_previous = sum(prev_rk >= 3L, na.rm = TRUE), medium_plus_new = sum(now_rk >= 3L, na.rm = TRUE))
}

fetch_potential_areas <- function(statement_id, min_rank = 0L, sources = NULL) {
  scn <- demo_current()$scenario; sid <- as.integer(statement_id)
  ea <- rbindlist(lapply(1:5, function(d) {
    x <- demo_ea_inter(scn, sid, d)
    if (length(sources) > 0L) x <- x[tolower(source) %in% tolower(sources)]
    x[match(risk_level, RANK_LABELS) - 1L >= min_rank, .(ea_area_code, ea_area_type)]
  }))
  g <- demo_geometry()
  lk <- fetch_ea_constituency_mp()[constituency_overlap_pct >= TARGET_AREA_MIN_PCT, .(ea_area_code, constituency_name)]
  m <- merge(unique(ea), lk, by = "ea_area_code")
  m[, constituency_id := g$table$constituency_id[match(constituency_name, g$table$constituency_name)]]
  m[, .(warning_areas = uniqueN(ea_area_code[ea_area_type == "flood_warning"]),
        alert_areas   = uniqueN(ea_area_code[ea_area_type == "flood_alert"])), by = constituency_id]
}

# Constituency overlaps for all five days of one statement, with the impact and likelihood, for
# the source filter and the impact and likelihood columns. The 25% floor matches the demo's own
# situation table, so the two agree.
fetch_constituency_intersections <- function(statement_id) {
  scn <- demo_current()$scenario; sid <- as.integer(statement_id)
  if (is.null(demo_stmt_row(scn, sid))) return(NULL)
  x <- rbindlist(lapply(1:5, function(d) {
    y <- demo_const_inter(scn, sid, d)[intersection_pct >= 0.25]
    if (nrow(y) == 0L) return(NULL)
    y <- copy(y); y[, day_index := d]; y
  }))
  if (is.null(x) || nrow(x) == 0L) return(data.table())
  x[, `:=`(impact_label = IMPACT_LABELS[risk_x], likelihood_label = LIKELIHOOD_LABELS[risk_y])]
  x[]
}

demo_inforce_store <- new.env()   # areas in force by level, set when a scenario's latest situation is built

fetch_warnings_in_force <- function() {
  scn <- demo_current()$scenario
  invisible(demo_situation(scn))
  w <- demo_inforce_store[[scn]]
  ea <- demo_ea_areas()$table
  if (is.null(w) || nrow(w) == 0L) return(data.table(flood_area_id = character(), severity_level = integer(), description = character(),
                                                      river_or_sea = character(), county = character(), time_raised = as.POSIXct(character(), tz = "UTC"),
                                                      time_severity_changed = as.POSIXct(character(), tz = "UTC"),
                                                      message = character(), time_message_changed = as.POSIXct(character(), tz = "UTC")))
  set.seed(sum(utf8ToInt(scn)))
  out <- data.table(flood_area_id = w$flood_area_id, severity_level = w$severity_level,
                    description = ea$ea_area_name[match(w$flood_area_id, ea$ea_area_code)])
  out[, `:=`(river_or_sea = sub(" at .*", "", description), county = "Demo county",
             time_raised = Sys.time() - sample(3600L * 2L:40L, .N), time_severity_changed = Sys.time() - sample(3600L * 1L:30L, .N))]
  out[, time_message_changed := time_severity_changed + 1800]
  out[, message := ifelse(severity_level == 3L,
        sprintf("Flooding is possible for %s. Be prepared. Avoid walking or driving through flood water.\n\nRiver levels are expected to stay high over the next 24 hours. This is demonstration text.", description),
        sprintf("Flooding is expected at %s. Act now to protect yourself and your property. This is demonstration text.", description))]
  out[order(severity_level, description)]
}

fetch_situation <- function() copy(demo_situation(demo_current()$scenario))

fetch_briefing_drafts <- function(statement_id = NULL) {
  scn <- demo_current()$scenario
  copy(demo_briefings_for(scn, if (is.null(statement_id)) demo_latest_id(scn) else as.integer(statement_id)))
}

# POC-ONLY: statement look-back (see helpers.R aggregate_situation for the real path).
fetch_situation_for_statement <- function(statement_id, issued_at = NA) {
  scn <- demo_current()$scenario
  if (is.null(demo_stmt_row(scn, statement_id))) return(NULL)
  copy(demo_situation_for(scn, as.integer(statement_id)))
}

fetch_exposure <- function(n_months = 12L) copy(demo_exposure(demo_current()$scenario))

# Invented exposure for the demo warning areas, shaped like ea_area_exposure (job 35). Overlap is invented too: each
# area shares part of its people with the next area of the same kind.
demo_area_exposure <- function() demo_memo("area_exposure", demo_with_seed(3517, {
  a <- demo_ea_areas()$table
  n <- nrow(a)
  km2 <- round(runif(n, 4, 40), 1)
  people <- as.integer(round(km2 * runif(n, 40, 1800)))
  hm <- pmin(people, as.integer(round(people * rbeta(n, 1.2, 6))))
  high <- as.integer(round(hm * runif(n, .15, .5)))
  shared <- as.integer(round(people * runif(n, 0, .25)))
  sites <- rpois(n, 6)
  score <- round(pmin(95, 100 * hm / pmax(people, 1) * runif(n, 1.2, 2.6)), 2)
  data.table(
    risk_score = score, risk_score_max = pmin(100, round(score * runif(n, 1.8, 3), 2)), grid_cells = as.integer(round(km2 * 100)),
    kind = ifelse(a$ea_area_type == "flood_warning", "flood_warning", "flood_alert"),
    area_id = a$ea_area_code, area_name = a$ea_area_name,
    type_text = ifelse(a$ea_area_type == "flood_warning", "Flood warning area", "Flood alert area"),
    area_source = sample(c("fluvial", "coastal"), n, TRUE, prob = c(.8, .2)),
    river_or_sea = sub(" at .*", "", a$ea_area_name), county = "Demo county", area_km2 = km2,
    addresses = as.integer(round(people / 2.4)), people = people, households = as.integer(round(people / 2.4)),
    over65 = as.integer(round(people * runif(n, .12, .28))),
    people_rs_very_low = pmax(0L, people - hm - as.integer(round((people - hm) * .4))),
    people_rs_low = as.integer(round((people - hm) * .4)), people_rs_medium = hm - high, people_rs_high = high,
    people_rs_high_medium = hm, households_rs_high_medium = as.integer(round(hm / 2.4)),
    households_rs_high = as.integer(round(high / 2.4)), households_rs_medium = as.integer(round((hm - high) / 2.4)),
    households_rs_low = as.integer(round((people - hm) * .4 / 2.4)), households_rs_very_low = as.integer(round(pmax(0L, people - hm - (people - hm) * .4) / 2.4)),
    share_people_high_medium = round(hm / pmax(people, 1L), 4),
    people_fz3 = as.integer(round(hm * .6)), people_imd_1_2 = as.integer(round(people * runif(n, .1, .4))),
    share_people_imd_1_2 = NA_real_,
    people_unique = people - shared, people_split = people - as.integer(round(shared / 2)),
    people_shared = shared, share_people_shared = round(shared / pmax(people, 1L), 4),
    people_sw_very_low = as.integer(round(people * runif(n, .02, .1))), people_sw_low = as.integer(round(people * runif(n, .01, .08))),
    people_sw_medium = as.integer(round(people * runif(n, .01, .05))), people_sw_high = as.integer(round(people * runif(n, 0, .03))),
    no_car_households = as.integer(round(people / 2.4 * runif(n, .1, .35))), people_bad_health = as.integer(round(people * runif(n, .03, .08))),
    people_limited_lot = as.integer(round(people * runif(n, .05, .1))),
    no_car_households_rs_high_medium = as.integer(round(hm / 2.4 * runif(n, .1, .35))), people_bad_health_rs_high_medium = as.integer(round(hm * runif(n, .03, .08))),
    people_limited_lot_rs_high_medium = as.integer(round(hm * runif(n, .05, .1))),
    sites = sites, sites_health = rbinom(n, sites, .25), sites_education = rbinom(n, sites, .4),
    sites_emergency = rbinom(n, sites, .1), sites_utilities = rbinom(n, sites, .1), sites_rs_high_medium = rbinom(n, sites, .3)
  )[, share_people_imd_1_2 := round(people_imd_1_2 / pmax(people, 1L), 4)][]
}))

fetch_area_exposure <- function() copy(demo_area_exposure())

# Invented cells for whatever the demo map shows: a smooth score field over the viewport, so the layer can be seen working.
fetch_risk_grid_count <- function(west, south, east, north) 5000

fetch_risk_grid <- function(west, south, east, north, min_score = 10, limit = GRID_CELL_LIMIT, step = 100) {
  b <- bbox_to_bng(west, south, east, north)
  e <- seq(floor(b$xmin / 100) * 100, b$xmax, by = 100); nn <- seq(floor(b$ymin / 100) * 100, b$ymax, by = 100)
  if (length(e) * length(nn) > 40000L) { e <- e[seq_len(200L)]; nn <- nn[seq_len(200L)] }
  d <- CJ(easting = e, northing = nn)
  cx <- mean(range(d$easting)); cy <- mean(range(d$northing)); r <- max(diff(range(d$easting)), 1)
  d[, risk_score := round(pmax(0, 90 * exp(-(((easting - cx)^2 + (northing - cy)^2) / (2 * (r / 4)^2))) * (0.6 + 0.4 * abs(sin(easting / 700 + northing / 900)))), 2)]
  d[, `:=`(people = as.integer(round(risk_score * 1.5)), imd_decile = 1L + as.integer(floor(abs(cos(easting / 500)) * 9.99)),
           haz_rs = round(pmin(4, risk_score / 20), 2), critical_sites = as.integer(risk_score > 70 & (easting %% 500 == 0)), pop_pct = round(risk_score / 100, 4))]
  d <- d[risk_score >= min_score][order(-risk_score)]
  head(d, limit)
}

fetch_area_coverage <- function() {
  d <- demo_area_exposure()
  tot <- sum(d$people) * 3; hm <- sum(d$people_rs_high_medium) * 3
  data.table(kind = c("all", "flood_warning", "flood_alert"),
             addresses = round(tot / 2.4), people = tot, households = round(tot / 2.4), people_rs_high_medium = hm,
             people_not_in_area = c(0, round(tot * .8), round(tot * .55)),
             people_high_medium_not_in_area = c(0, round(hm * .45), round(hm * .3)))
}

# Invented coverage by band: most people are in Very Low or Low, a warning area covers about a fifth of them, an alert area about two fifths, and the High band is the best covered.
fetch_coverage_bands <- function() {
  d <- demo_area_exposure(); tot <- sum(d$people) * 3
  bands <- c(very_low = .52, low = .28, medium = .12, high = .08)
  w <- c(very_low = .12, low = .18, medium = .3, high = .42); a <- c(very_low = .3, low = .4, medium = .5, high = .6); any <- c(very_low = .36, low = .5, medium = .66, high = .78)
  row <- function(kind, f) { v <- round(tot * bands * f); out <- data.table(kind = kind, people = if (kind == "all") tot else round(tot * sum(bands * f)))
    for (b in names(bands)) out[[paste0("people_rs_", b)]] <- v[[b]]; out }
  rbindlist(list(row("all", c(very_low = 1, low = 1, medium = 1, high = 1)), row("flood_warning", w), row("flood_alert", a), row("any", any)))
}

fetch_constituency_sites <- function(constituency_code) {
  none <- data.table(site_id = character(), name = character(), site_group = character(), site_type = character(), band = character(), rofrs_rank = integer())
  set.seed(sum(utf8ToInt(as.character(constituency_code))))
  n <- sample(0:9, 1L)
  if (n == 0L) return(none)
  type <- sample(c("Hospital", "Care home", "School", "Electricity", "Fire and rescue", "GP surgery"), n, TRUE)
  rank <- sort(sample(0:4, n, TRUE, prob = c(.2, .15, .2, .25, .2)), decreasing = TRUE)
  data.table(site_id = sprintf("demo:%s:%d", constituency_code, seq_len(n)), name = sprintf("Demo %s %d", tolower(type), seq_len(n)),
             site_group = "health", site_type = type, band = c("None", "Very Low", "Low", "Medium", "High")[rank + 1L], rofrs_rank = as.integer(rank))
}

# The areas under the demo statement's polygons: a third of the demo areas, with a risk rank and a first day.
fetch_potential_area_list <- function(statement_id, min_rank = 2L) {
  a <- demo_ea_areas()$table
  set.seed(77)
  k <- sample(nrow(a), 30L)
  out <- data.table(ea_area_code = a$ea_area_code[k], ea_area_name = a$ea_area_name[k], ea_area_type = a$ea_area_type[k],
                    worst_rank = sample(1:4, 30L, TRUE, prob = c(.35, .35, .2, .1)), first_day = sample(1:5, 30L, TRUE))
  out[worst_rank >= min_rank]
}

fetch_constituency_exposure <- function() demo_with_seed(3519, {
  g <- demo_geometry()$table
  n <- nrow(g)
  people <- round(runif(n, 60000, 110000)); hm <- round(people * rbeta(n, 1, 12))
  w <- round(hm * runif(n, .4, .9)); a <- round(hm * runif(n, .6, 1))
  hi <- round(hm * .4); me <- hm - hi; lo <- round(people * rbeta(n, 2, 10)); vl <- round(people * rbeta(n, 3, 8))
  gap <- function(x) round(x * runif(n, .05, .6))
  gh <- gap(hi); gm <- gap(me)
  data.table(constituency_code = g$constituency_id, constituency_name = g$constituency_name, people = people,
             people_rs_high = hi, people_rs_medium = me, people_rs_low = lo, people_rs_very_low = vl,
             people_rs_high_not_in_any_area = gh, people_rs_medium_not_in_any_area = gm, people_rs_low_not_in_any_area = gap(lo), people_rs_very_low_not_in_any_area = gap(vl),
             people_high_medium_not_in_any_area = gh + gm,
             people_rs_high_medium = hm, people_fz3 = round(hm * .6),
             people_rs_high_medium_in_warning_area = w, people_rs_high_medium_in_alert_area = a,
             people_high_medium_not_in_warning_area = hm - w, people_high_medium_not_in_alert_area = hm - a,
             sites = rpois(n, 12), sites_health = rpois(n, 4), sites_education = rpois(n, 5), sites_emergency = rpois(n, 1), sites_utilities = rpois(n, 1), sites_rs_high_medium = rpois(n, 2))
})

# Demo bands: nested shrinks of the area (Very Low is the whole area, High the smallest core). One area in five has none, so the 100 m fallback is exercised too.
fetch_area_nafra <- function(area_id) {
  a <- demo_ea_areas()
  i <- match(area_id, a$table$ea_area_code)
  if (is.na(i) || sum(utf8ToInt(area_id)) %% 5L == 0L) return(NULL)
  g <- sf::st_geometry(a$geom4326)[i]
  cen <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(sf::st_transform(g, 3857))))
  gm <- sf::st_transform(g, 3857)
  band <- function(f) sf::st_set_crs((gm - cen) * f + cen, 3857)
  geoms <- sf::st_transform(sf::st_sfc(lapply(c(1, .75, .5, .25), function(f) sf::st_geometry(band(f))[[1L]]), crs = 3857), 4326)
  sf::st_sf(data.frame(band = c("Very Low", "Low", "Medium", "High"), band_rank = 1:4, stringsAsFactors = FALSE), geometry = geoms)
}

# Demo forecast rows for one area: every day of the statement, from the same overlaps the maps use. Labels come from the matrix cell.
fetch_area_forecast <- function(statement_id, area_id) {
  rows <- rbindlist(lapply(1:5, function(d) {
    x <- demo_ea_inter(demo_current()$scenario, as.integer(statement_id), d)[ea_area_code == area_id]
    if (nrow(x) == 0L) return(NULL)
    x[, .(day_index = d, forecast_date = as.character(Sys.Date() + d - 1L), source, risk_level,
          impact_label = IMPACT_LABELS[pmin(pmax(risk_x, 1L), 4L)], likelihood_label = LIKELIHOOD_LABELS[pmin(pmax(risk_y, 1L), 4L)], intersection_pct)]
  }))
  if (is.null(rows) || nrow(rows) == 0L) data.table(day_index = integer(), forecast_date = character(), source = character(), risk_level = character(),
                                                    impact_label = character(), likelihood_label = character(), intersection_pct = numeric()) else rows
}

fetch_area_shape <- function(area_id) {
  a <- demo_ea_areas()
  i <- match(area_id, a$table$ea_area_code)
  if (is.na(i)) return(NULL)
  sf::st_sf(ea_area_code = area_id, geometry = sf::st_geometry(a$geom4326)[i], crs = 4326)
}

# Invented sites for a demo area: as many as its count says, with a band each.
fetch_area_sites <- function(area_id) {
  d <- demo_area_exposure()
  i <- match(area_id, d$area_id)
  r <- d[i]
  none <- data.table(site_id = character(), name = character(), site_group = character(), site_type = character(), band = character(), rofrs_rank = integer())
  if (is.na(i) || r$sites == 0L) return(none)
  set.seed(sum(utf8ToInt(area_id)))
  type <- sample(c("Hospital", "Care home", "School", "Electricity", "Fire and rescue", "GP surgery"), r$sites, TRUE)
  rank <- sort(sample(0:4, r$sites, TRUE, prob = c(.15, .15, .2, .25, .25)), decreasing = TRUE)
  data.table(site_id = sprintf("demo:%s:%d", area_id, seq_len(r$sites)), name = sprintf("Demo %s %d", tolower(type), seq_len(r$sites)),
             site_group = c(Hospital = "health", `Care home` = "health", School = "education", Electricity = "utilities", `Fire and rescue` = "emergency", `GP surgery` = "health")[type],
             site_type = type, band = c("None", "Very Low", "Low", "Medium", "High")[rank + 1L], rofrs_rank = as.integer(rank))
}

# Invented neighbourhoods for a demo area, sharing its people. The more deprived ones hold more of the people at risk.
fetch_area_neighbourhoods <- function(area_id) {
  d <- demo_area_exposure(); i <- match(area_id, d$area_id)
  none <- data.table(lsoa = character(), lsoa_name = character(), people = numeric(), people_rs_high_medium = numeric(), imd_score = numeric(), imd_rank = numeric(), imd_decile = integer())
  if (is.na(i)) return(none)
  set.seed(sum(utf8ToInt(area_id))); n <- sample(4:9, 1L); rank <- sort(sample.int(33000L, n)); w <- runif(n, .5, 1.5); people <- d$people[i] * w / sum(w); h <- people * seq(1.6, .4, length.out = n)
  data.table(lsoa = sprintf("E01DEMO%02d", seq_len(n)), lsoa_name = sprintf("Demo %03d%s", 1L + seq_len(n) %/% 4L, LETTERS[1L + seq_len(n) %% 4L]), people = round(people),
             people_rs_high_medium = round(pmin(people, d$people_rs_high_medium[i] * h / sum(h))), imd_score = round(75 * (1 - rank / 33755)^1.6 + 2, 1), imd_rank = rank, imd_decile = as.integer(ceiling(rank / 3375.5)))
}
fetch_box_squares <- function(xmin, ymin, xmax, ymax, limit = 150000L) {
  p <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(data.frame(x = c(xmin, xmax), y = c(ymin, ymax)), coords = c("x", "y"), crs = 27700), 4326))
  as.data.table(fetch_risk_grid(p[1L, 1L], p[1L, 2L], p[2L, 1L], p[2L, 2L], 0, 1e6))[, .(easting, northing, people, imd_decile, haz_rs, risk_score)]
}

# Invented responders for a demo area: a few of each geography, sharing the area's people.
fetch_area_geographies <- function(area_id = NULL) {
  d <- demo_area_exposure()
  ids <- if (is.null(area_id)) d$area_id else area_id
  rows <- lapply(ids, function(id) {
    i <- match(id, d$area_id)
    if (is.na(i)) return(NULL)
    set.seed(sum(utf8ToInt(id)))
    geos <- c(local_authority_district = "District", county_or_unitary = "County", police_force_area = "Police", fire_and_rescue_authority = "Fire", combined_authority = "Combined",
              constituency = "Constituency", region = "Region", ward = "Ward")
    rbindlist(lapply(names(geos), function(g) {
      k <- if (g == "region") 1L else if (g == "ward") 4L else sample(1:3, 1L)
      w <- diff(c(0, sort(runif(k - 1L)), 1))
      if (g == "combined_authority") w <- w * 0.6                     # a combined authority covers only part of England
      data.table(kind = d$kind[i], area_id = id, geography = g, code = sprintf("D%s%d", substr(g, 1, 2), seq_len(k)),
                 name = sprintf("Demo %s %s", geos[[g]], LETTERS[seq_len(k)]), addresses = round(d$addresses[i] * w), people = round(d$people[i] * w),
                 households = round(d$households[i] * w), over65 = round(d$over65[i] * w), people_rs_high_medium = round(d$people_rs_high_medium[i] * w),
                 share_of_area_people = round(w, 4))
    }))
  })
  out <- rbindlist(rows)
  if (nrow(out) == 0L) return(data.table(kind = character(), area_id = character(), geography = character(), code = character(), name = character(),
                                          addresses = numeric(), people = numeric(), households = numeric(), over65 = numeric(), people_rs_high_medium = numeric(), share_of_area_people = numeric()))
  out[order(kind, area_id, geography, -people)]
}

fetch_area_overlap_pairs <- function() {
  d <- demo_area_exposure()
  rbindlist(lapply(unique(d$kind), function(k) {
    x <- d[kind == k]
    if (nrow(x) < 2L) return(NULL)
    j <- c(2:nrow(x), 1L)
    data.table(kind = k, area_id_a = x$area_id, area_id_b = x$area_id[j], addresses = round(pmin(x$people_shared, x$people[j]) / 2.4),
               people = pmin(x$people_shared, x$people[j]))[area_id_a < area_id_b]
  }))
}

fetch_area_overlaps <- function(area_id) {
  d <- demo_area_exposure()
  i <- match(area_id, d$area_id)
  none <- data.table(kind = character(), area_id_a = character(), area_id_b = character(), addresses = integer(),
                     people = integer(), name_a = character(), name_b = character())
  if (is.na(i)) return(none)
  same <- which(d$kind == d$kind[i])
  k <- same[which(same == i) %% length(same) + 1L]                 # the next area of the same kind
  if (identical(k, i)) return(none)
  p <- as.integer(min(d$people_shared[i], d$people[k]))
  data.table(kind = d$kind[i], area_id_a = d$area_id[i], area_id_b = d$area_id[k], addresses = as.integer(round(p / 2.4)),
             people = p, name_a = d$area_name[i], name_b = d$area_name[k])
}

# A small invented gauge network: 4 rivers in 3 areas, with level, flow and rainfall measures.
demo_rt_register <- function() demo_memo("rt_register", {
  st <- data.table(
    station_label = c("Aldwyn Bridge", "Brenn Weir", "Cardell Mill", "Dunmere Ford", "Rainfall station", "Rainfall station"),
    station_reference = c("DM1001", "DM1002", "DM2001", "DM3001", "DM4001", "DM4002"),
    river_name = c("River Aldwyn", "River Brenn", "River Cardell", "River Dunmere", NA, NA),
    ea_area_name = c("Demo North", "Demo North", "Demo Central", "Demo South", "Demo North", "Demo South"),
    town = c("Aldwyn", "Brenn", "Cardell", "Dunmere", "Hexton", "Ashby"))
  m <- rbindlist(lapply(seq_len(nrow(st)), function(i) {
    if (is.na(st$river_name[i])) data.table(st[i], parameter = "rainfall", qualifier = "Tipping Bucket Raingauge", unit_name = "mm", period = 900L)
    else rbind(data.table(st[i], parameter = "level", qualifier = "Stage", unit_name = "mASD", period = 900L),
               if (i %% 2L == 1L) data.table(st[i], parameter = "flow", qualifier = "Flow", unit_name = "m3/s", period = 900L))
  }))
  m[, `:=`(station_uri = paste0("http://demo.invalid/id/stations/", station_reference),
           measure_uri = paste0("http://demo.invalid/id/measures/", station_reference, "-", parameter, "-", period))]
  # The telemetry mapping names the rain gauges the API calls "Rainfall station", and gives every mapped measure its ids.
  m[, `:=`(gauge_name = fifelse(parameter == "rainfall", paste0(town, " RG"), NA_character_),
           fffs_id = fifelse(station_reference %in% c("DM1001", "DM1002", "DM4001"), paste0("F", station_reference), NA_character_),
           wiski_id = fifelse(station_reference %in% c("DM1001", "DM1002", "DM4001"), as.character(710000L + seq_len(.N)), NA_character_))]
  m[]
})

# An invented rain gauge network for the Rain gauges tab: 24 gauges around a made-up centre, a few of them with both
# 15-minute totals and instantaneous readings, one silent, one with no recent reading. Totals follow a smooth
# rain band so the map shows a pattern. Times are relative to now, so it never goes stale.
demo_rain_gauges <- function() {
  set <- demo_with_seed(5521, {
    n <- 24L
    lat <- 52.0 + runif(n, 0, 1.6); long <- -2.4 + runif(n, 0, 1.8)
    band <- pmax(0, 1 - abs((lat - 52.8) * 1.4 + (long + 1.5) * 0.6))            # wettest along a diagonal
    mm24 <- round(band * runif(n, 12, 34), 1)
    list(n = n, lat = lat, long = long, mm24 = mm24)
  })
  n <- set$n; now <- Sys.time()
  g <- data.table(
    measure_uri = sprintf("http://demo.invalid/id/measures/RG%02d-rainfall-t-900", seq_len(n)),
    station_uri = sprintf("http://demo.invalid/id/stations/RG%02d", seq_len(n)),
    station_reference = sprintf("RG%02d", seq_len(n)),
    station_label = ifelse(seq_len(n) %% 3L == 0L, "Rainfall station", sprintf("Demo rain gauge %02d", seq_len(n))),
    river_name = NA_character_, town = sprintf("Town %02d", seq_len(n)),
    ea_area_name = rep(c("Demo North", "Demo Central", "Demo South"), length.out = n),
    lat = set$lat, long = set$long, unit_name = "mm", value_type = "total", period = "900", parameter = "rainfall",
    gauge_name = ifelse(seq_len(n) %% 3L == 0L, sprintf("Town %02d RG", seq_len(n)), NA_character_),
    fffs_id = ifelse(seq_len(n) %% 2L == 0L, sprintf("FRG%02d", seq_len(n)), NA_character_),
    wiski_id = ifelse(seq_len(n) %% 2L == 0L, as.character(520000L + seq_len(n)), NA_character_),
    mm_24h = set$mm24)
  g[, mm_12h := round(mm_24h * 0.7, 1)][, mm_1h := round(mm_24h * 0.06, 1)]
  g[, n_24h := 96L][, n_bad := 0L][, last_time := now - 60 * (5 + (seq_len(.N) %% 9L) * 2)][, last_value := round(mm_1h / 4, 1)]
  # Heavy showers, for the rapid flood guidance: some under its polygons and two outside them.
  wet <- c(1L, 6L, 10L, 14L, 15L, 17L); g[wet, mm_1h := c(29, 9.6, 14.2, 31.6, 5.2, 27.4)][wet, mm_12h := round(mm_1h * 1.35, 1)][wet, mm_24h := pmax(mm_24h, round(mm_12h * 1.1, 1))][wet, last_value := round(mm_1h / 4, 1)]
  g[5L, `:=`(n_bad = 2L, n_24h = 94L, last_value = 19999999)]                  # a gauge that sent impossible readings, left out of its totals
  g[22L, `:=`(last_time = now - 3600 * 30, mm_1h = NA_real_, mm_12h = NA_real_, mm_24h = NA_real_, n_24h = NA_integer_, n_bad = NA_integer_, last_value = 0)]   # silent for 30 hours
  g[23L, `:=`(last_time = as.POSIXct(NA), mm_1h = NA_real_, mm_12h = NA_real_, mm_24h = NA_real_, n_24h = NA_integer_, n_bad = NA_integer_, last_value = NA_real_)]  # no reading at all
  g[7L, `:=`(mm_24h = 412.5, mm_12h = 380.2, mm_1h = 96)]                       # a total too large to believe, with no single bad reading
  g[, `:=`(easting = NA_real_, northing = NA_real_)]
  if (requireNamespace("sf", quietly = TRUE)) {                                  # gauge 8 gives only a grid position, as some real stations do
    en <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(g$long[8L], g$lat[8L])), crs = 4326), 27700))
    g[8L, `:=`(easting = en[1L, 1L], northing = en[1L, 2L], lat = NA_real_, long = NA_real_)]
  }
  g[24L, `:=`(lat = NA_real_, long = NA_real_)]                                  # and gauge 24 has no position at all
  inst <- copy(g[2:4])                                                          # the same stations also report instantaneous readings
  inst[, `:=`(measure_uri = sub("-t-", "-i-", measure_uri), value_type = "instantaneous", mm_24h = mm_24h * 1.1)]
  rbind(g, inst)
}

fetch_rain_gauges <- function(max_mm = 100) copy(demo_rain_gauges())

fetch_rt_register <- function() copy(demo_rt_register())

# The archive ends at midnight last night; everything after it is the live tail.
fetch_rt_boundary <- function() rt_boundary(Sys.Date() - 1L)

# The demo holds three years of readings.
fetch_rt_span <- function(measure_uris) as.POSIXct(Sys.time(), tz = "UTC") - 3 * 365 * 86400

# A period so far for one demo gauge: a believable run of rain days up to today's, the last one part-reported.
fetch_rain_period <- function(measure_uri, period_start, cap = 100) {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  today <- as.Date(now - 9 * 3600)
  days <- seq(as.Date(period_start), today, by = "day")
  set.seed(sum(utf8ToInt(as.character(measure_uri)[1L])) + as.integer(format(today, "%Y%m")))
  mm <- round(pmax(0, rgamma(length(days), shape = 0.5, rate = 0.22) * rbinom(length(days), 1, 0.55)), 1)
  n <- rep(96L, length(days))
  n[length(days)] <- as.integer(min(95L, max(1L, floor(as.numeric(difftime(now, as.POSIXct(paste(today, "09:00:00"), tz = "UTC"), units = "mins")) / 15))))
  data.table(day = days, mm = mm, n = n)
}

# Reference lines that rise through a period like real ones: a mean that climbs at about 2 mm a day, bands that widen with the days.
fetch_rain_reference <- function(wiski_id, start_month, n_months = 1L) {
  m <- as.integer(start_month)[1L]; n <- as.integer(n_months)[1L]
  start <- as.Date(sprintf("2001-%02d-01", m))
  n_days <- as.integer(seq(start, by = paste(n, "months"), length.out = 2L)[2L] - start)
  day <- seq_len(n_days)
  rate <- 1.6 + 0.12 * (m %% 5L)
  mean_ <- round(day * rate, 1)
  w <- 1 - exp(-day / (8 * sqrt(n)))
  data.table(start_month = m, n_months = n, day = day, mean = mean_, p5 = round(mean_ * (1 - 0.7 * w), 1), p10 = round(mean_ * (1 - 0.5 * w), 1),
             p90 = round(mean_ * (1 + 0.6 * w), 1), p95 = round(mean_ * (1 + 0.9 * w), 1),
             lowest = round(mean_ * (1 - 0.9 * w), 1), highest = round(mean_ * (1 + 1.6 * w), 1),
             years = 60L, normal_years = 30L, first_year = 1961L, last_year = 2025L)
}

fetch_rt_readings <- function(measure_uris, days, sum_uris = character()) {
  reg <- rbind(demo_rt_register()[, .(measure_uri, parameter)], demo_rain_gauges()[, .(measure_uri, parameter)])
  reg <- reg[measure_uri %in% measure_uris]
  if (nrow(reg) == 0L) return(data.table(measure_uri = character(), date_time = as.POSIXct(character(), tz = "UTC"), value = numeric()))
  now <- as.POSIXct(trunc(Sys.time(), "mins"), tz = "UTC")
  bucket <- rt_bucket_seconds(days)
  ts <- seq(now - as.integer(days) * 86400, now, by = bucket)
  rbindlist(lapply(seq_len(nrow(reg)), function(i) {
    h <- as.numeric(difftime(ts, now, units = "hours"))
    set.seed(sum(utf8ToInt(reg$measure_uri[i])))
    storm <- exp(-((h + 6) / 9)^2)
    v <- switch(reg$parameter[i],
      level    = 0.6 + 0.25 * sin(h / 11) + 1.4 * storm + rnorm(length(h), 0, 0.01),
      flow     = 3 + 1.5 * sin(h / 13) + 22 * storm + rnorm(length(h), 0, 0.15),
      rainfall = pmax(0, 2.5 * exp(-((h + 9) / 3)^2) + rnorm(length(h), 0, 0.03)))
    data.table(measure_uri = reg$measure_uri[i], date_time = ts, value = round(v, 3))
  }))
}

# Invented thresholds for the demonstration's level measures: an action level and a response level a little above the usual
# range, so the lines show on the chart and a storm crosses them.
fetch_fw_thresholds <- function(measure_uris) {
  if (any(startsWith(as.character(measure_uris), "demo:net:"))) return(demo_net_thresholds(measure_uris))
  reg <- demo_rt_register()[measure_uri %in% measure_uris & parameter %in% "level"]
  if (nrow(reg) == 0L) return(data.table(measure_uri = character(), type = character(), purpose = character(), season = character(),
                                         label_prefix = character(), target_area = character(), value = numeric(), unit_name = character(), unit_match = character()))
  rbindlist(lapply(seq_len(nrow(reg)), function(i) {
    set.seed(sum(utf8ToInt(reg$measure_uri[i])))
    data.table(measure_uri = reg$measure_uri[i], type = c("ACTCON", "RES"), purpose = "FW", season = "All",
               label_prefix = c("ACTCON FW", "RES FW"), target_area = sprintf("DEMO-FWA-%03d", i),
               value = round(c(1.2, 1.7) + runif(1, 0, 0.1), 2), unit_name = "m", unit_match = c("exact", "converted"))
  }))
}

# Two years of invented warnings and alerts, heavier where the demo's storms fall.
# Invented warnings and how the FGS covered them: two years, heavier in winter. The earliest covering
# statement comes more often before the warning for serious polygons than for Very Low ones.
demo_coverage <- function() demo_memo("coverage", demo_with_seed(717, {
  ea <- demo_ea_areas()$table
  n <- 1800L
  day <- Sys.Date() - sample.int(730L, n, replace = TRUE)
  month <- as.integer(format(day, "%m"))
  keep <- runif(n) < c(1, .9, .7, .4, .25, .15, .15, .25, .4, .7, .9, 1)[month]
  i <- sample(nrow(ea), sum(keep), replace = TRUE)
  x <- data.table(episode_id = sprintf("%s_%d", ea$ea_area_code[i], seq_along(i)), ea_area_code = ea$ea_area_code[i],
                  ea_area_name = ea$ea_area_name[i], area_type = ea$ea_area_type[i], issue_date = day[keep])
  x[, start_time := format(as.POSIXct(paste(issue_date, "00:00:00"), tz = "UTC") + sample.int(86000L, .N, replace = TRUE), "%Y-%m-%dT%H:%M:%S")]
  x[, end_time := format(as.POSIXct(start_time, tz = "UTC", format = "%Y-%m-%dT%H:%M:%S") + 3600 * (3 + rexp(.N, 1 / 20)), "%Y-%m-%dT%H:%M:%S")]
  x[, had_severe := area_type == "flood_warning" & runif(.N) < 0.1]
  x[, `:=`(peak_level = fifelse(had_severe, "severe_flood_warning", area_type), stale_open = FALSE)]
  # Lead in days for the issue day: positive is before the warning, 0 the same day, NA not covered on it.
  lead_for <- function(n, p_cover, p_ahead) {
    ok <- runif(n) < p_cover
    ahead <- runif(n) < p_ahead
    ifelse(!ok, NA_integer_, ifelse(ahead, sample(1:4, n, replace = TRUE, prob = c(.35, .3, .2, .15)), 0L))
  }
  l1 <- lead_for(nrow(x), 0.9, 0.62)
  step_down <- function(prev, keep) ifelse(runif(length(prev)) < keep & !is.na(prev), pmax(0L, prev - sample(0:1, length(prev), TRUE)), NA_integer_)
  l2 <- step_down(l1, 0.85); l3 <- step_down(l2, 0.7); l4 <- step_down(l3, 0.45)
  # A higher threshold is met by a later or equal statement, never an earlier one.
  l2 <- pmin(l2, l1); l3 <- pmin(l3, l2); l4 <- pmin(l4, l3)
  for (r in 1:4) x[[paste0("first_cover_ge", r)]] <- as.Date(x$issue_date) - get(paste0("l", r))
  x[, issue_day_rank := as.integer(fifelse(!is.na(l4), 4L, fifelse(!is.na(l3), 3L, fifelse(!is.na(l2), 2L, fifelse(!is.na(l1), 1L, 0L)))))]
  # The polygon stays for the duration of a warning, so a covered warning is covered on later days at least as seriously;
  # one not covered on the issue day is covered on later days about a third of the time.
  x[, later_rank := as.integer(fifelse(issue_day_rank > 0L, pmin(4L, issue_day_rank + sample(0:1, .N, TRUE)),
                                       fifelse(runif(.N) < 0.35, sample(1:3, .N, TRUE, prob = c(.6, .3, .1)), 0L)))]
  x[, max_rank := pmax(issue_day_rank, later_rank)]
  x[, sources := fifelse(max_rank == 0L, NA_character_, sample(c("river", "river,surface", "coastal", "river,coastal"), .N, replace = TRUE))]
  x[]
}))

fetch_coverage_summary <- function(from, to, type = "any") coverage_summary_counts(demo_coverage(), from, to, type)

fetch_coverage_warnings <- function(from, to, type = "any", min_rank = 1L, limit = 20000L) {
  x <- demo_coverage()[as.Date(issue_date) >= as.Date(from) & as.Date(issue_date) <= as.Date(to)]
  x <- x[coverage_type_rows(x, type)]
  x[, first_cover := get(paste0("first_cover_ge", as.integer(min_rank)))]
  x <- x[order(-as.numeric(as.POSIXct(start_time, tz = "UTC", format = "%Y-%m-%dT%H:%M:%S")))][seq_len(min(.N, limit))]
  x[, .(episode_id, ea_area_code, ea_area_name, area_type, start_time, end_time, peak_level, had_severe, stale_open, issue_date,
        max_rank, issue_day_rank, later_rank, first_cover, sources)]
}

# The statements behind one invented warning: one per issue day from the earliest covering one to the day of the
# warning, with the risk rising to the worst reached by then.
fetch_coverage_detail <- function(ea_area_code, from, to) {
  code <- ea_area_code; start <- as.Date(from)
  empty <- data.table(statement_id = integer(), issued_at = character(), forecast_date = character(), day_index = integer(),
                      source = character(), risk_level = character(), impact_label = character(), likelihood_label = character(),
                      intersection_pct = numeric(), link_type = character())
  w <- demo_coverage()[ea_area_code == code & as.Date(substr(start_time, 1L, 10L)) == start][1L]
  if (nrow(w) == 0L || is.na(w$first_cover_ge1)) return(empty)
  days <- seq(as.Date(w$first_cover_ge1), as.Date(w$issue_date), by = "day")
  src <- strsplit(w$sources, ",", fixed = TRUE)[[1L]]
  rbindlist(lapply(days, function(s) {
    reached <- vapply(1:4, function(r) { f <- w[[paste0("first_cover_ge", r)]]; !is.na(f) && as.Date(f) <= s }, logical(1))
    rk <- max(which(reached))
    data.table(statement_id = as.integer(s - as.Date("2020-01-01")), issued_at = paste0(format(s), "T09:30:00"),
               forecast_date = format(start), day_index = as.integer(start - s) + 1L, source = src,
               risk_level = RANK_LABELS[rk + 1L], impact_label = "Minor", likelihood_label = "Low",
               intersection_pct = round(runif(length(src), 0.3, 1), 2), link_type = "intersects")
  }))
}

fetch_coverage_span <- function() { v <- demo_coverage(); list(first = as.Date(min(v$issue_date)), last = as.Date(max(v$issue_date))) }

# Invented episodes for one constituency, so the Detailed table and the graph work in the demo.
fetch_warning_episodes <- function(constituency_id) {
  h <- { cid_ <- constituency_id; fetch_warning_history()[constituency_id == cid_] }
  h <- h[, .(ea_area_code, ea_area_name, ea_area_type, issued_date, n_issued, n_severe)]
  if (nrow(h) == 0L) return(data.table())
  set.seed(sum(utf8ToInt(as.character(constituency_id))))
  e <- h[rep(seq_len(.N), n_issued)]
  e[, `:=`(episode_id = sprintf("%s_%d", ea_area_code, seq_len(.N)),
           start_time = as.POSIXct(paste(issued_date, "00:00:00"), tz = "UTC") + sample.int(86000L, .N, replace = TRUE),
           duration_minutes = round(rexp(.N, 1 / ifelse(ea_area_type == "flood_alert", 2400, 900))) + 30)]
  e[, end_time := start_time + duration_minutes * 60]
  e[, `:=`(had_severe = ea_area_type == "flood_warning" & runif(.N) < 0.12, stale_open = FALSE)]
  e[, peak_level := fifelse(had_severe, "severe_flood_warning", ea_area_type)]
  e[end_time > Sys.time(), `:=`(end_time = as.POSIXct(NA, tz = "UTC"), duration_minutes = NA_real_)]
  e[, .(episode_id, ea_area_code, ea_area_name, ea_area_type, start_time, end_time, duration_minutes, peak_level, had_severe, stale_open)]
}

# ---- Rapid Flood Guidance ------------------------------------------------------------------------------------------------------
# A demo update in force (9003), an earlier one (9001), and a "no guidance" state between them, so the view, the banner and the history all show.
demo_rfg_updates <- function() {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  data.table(
    update_key = c("9003", "none_demo_2", "9001", "none_demo_1"), rfg_id = c(9003L, NA, 9001L, NA),
    status = c("Rapid Flooding Guidance Present", "No Rapid Flood Guidance at this time", "Rapid Flooding Guidance Present", "No Rapid Flood Guidance at this time"),
    is_present = c(TRUE, FALSE, TRUE, FALSE),
    issued_at = c(now - 3600, as.POSIXct(NA, tz = "UTC"), now - 3 * 86400, as.POSIXct(NA, tz = "UTC")),
    last_updated = c(now - 1800, now - 2 * 86400, now - 3 * 86400 + 7200, now - 10 * 86400),
    pdf_url = c("https://example.invalid/rfg9003.pdf", NA, "https://example.invalid/rfg9001.pdf", NA),
    national_summary = c("Intense showers are expected across parts of the Midlands this evening.", NA, "Showers have eased.", NA),
    n_polygons = c(3L, 0L, 1L, 0L), n_valid = c(3L, 0L, 0L, 0L))
}

# Three invented polygons over the demo rain gauges, uneven like the ones a forecaster draws, and one for the earlier guidance.
demo_rfg_polygons <- function(update_key) {
  if (!update_key %in% c("9003", "9001")) return(NULL)
  k <- if (update_key == "9003") 1:3 else 4L
  blob <- function(x, y, r, turn) { t <- seq(0, 2 * pi, length.out = 49L)[-49L]; q <- r * (1 + 0.14 * sin(2 * t + turn) + 0.07 * cos(3 * t - turn)); m <- cbind(x + q * cos(t), y + 0.8 * q * sin(t)); sf::st_polygon(list(rbind(m, m[1L, ]))) }
  disc <- sf::st_sfc(list(blob(455e3, 350e3, 15e3, 0.4), blob(402e3, 300e3, 12e3, 1.7), blob(492e3, 271e3, 11e3, 3), blob(385e3, 325e3, 13e3, 2))[k], crs = 27700)
  sf::st_sf(data.table(update_key = update_key, polygon_number = seq_along(k), is_valid = update_key == "9003",
                       updated_at = as.POSIXct(Sys.time() - 1800, tz = "UTC"),
                       latest_update = sprintf("Showers continue over this area. Surface water flooding is possible for the next %d hours.", 2L + seq_along(k)),
                       counties = c("Demo county", "Demo county, Other county", "Other county")[seq_along(k)]),
            geometry = sf::st_transform(sf::st_geometry(disc), 4326))
}

demo_rfg_exposure_all <- function(update_key) {
  p <- demo_rfg_polygons(update_key)
  if (is.null(p)) return(NULL)
  n <- nrow(p); set.seed(sum(utf8ToInt(update_key)))
  people <- as.numeric(round(runif(n, 800, 9000))); hm <- round(people * runif(n, .05, .3))
  data.table(polygon_key = sprintf("%s|%d", update_key, p$polygon_number), update_key = update_key, polygon_number = p$polygon_number, is_valid = p$is_valid,
             latest_update = p$latest_update, counties = p$counties, addresses = round(people / 2.4), people = people, households = round(people / 2.4),
             over65 = round(people * .2), people_rs_high_medium = hm, people_sw_high = round(people * .03), people_sw_medium = round(people * .04), people_sw_low = round(people * .1), people_sw_very_low = round(people * .2),
             people_sw_high_medium = round(people * .03) + round(people * .04),
             no_car_households = round(people / 2.4 * .2), people_bad_health = round(people * .05), people_limited_lot = round(people * .07))
}

fetch_rfg_updates <- function(limit = 50L) copy(demo_rfg_updates())[seq_len(min(.N, as.integer(limit)))]

fetch_rfg_totals <- function() rfg_totals(rbindlist(lapply(c("9003", "9001"), demo_rfg_exposure_all)))

fetch_rfg_check <- function() data.table(checked_at = as.POSIXct(Sys.time() - 420, tz = "UTC"), result = "no_change", latest_update_key = "9003", latest_last_updated = as.character(Sys.time() - 1800), latest_status = "Rapid Flooding Guidance Present")

fetch_rfg_polygons <- function(update_key) demo_rfg_polygons(update_key)

fetch_rfg_exposure <- function(update_key) demo_rfg_exposure_all(update_key)

# The demo target areas under each polygon, with a share of its people, and the demo constituencies.
fetch_rfg_areas <- function(update_key) {
  e <- demo_rfg_exposure_all(update_key)
  if (is.null(e)) return(data.table())
  d <- demo_ea_areas(); a <- d$table; hit <- sf::st_intersects(sf::st_transform(demo_rfg_polygons(update_key), sf::st_crs(d$geom_m)), d$geom_m)
  rbindlist(lapply(seq_len(nrow(e)), function(i) { k <- hit[[i]]; w <- 0.8 / (seq_along(k) + 0.5)
    data.table(polygon_key = rep(e$polygon_key[i], length(k)), update_key = rep(update_key, length(k)), is_valid = rep(e$is_valid[i], length(k)), kind = a$ea_area_type[k], area_id = a$ea_area_code[k], area_name = a$ea_area_name[k],
               addresses = round(e$addresses[i] * w), people = round(e$people[i] * w), people_rs_high_medium = round(e$people_rs_high_medium[i] * w)) }))
}

fetch_rfg_constituencies <- function(update_key) {
  e <- demo_rfg_exposure_all(update_key)
  if (is.null(e)) return(data.table())
  g <- demo_geometry()$table
  rbindlist(lapply(seq_len(nrow(e)), function(i) data.table(
    polygon_key = e$polygon_key[i], update_key = update_key, is_valid = e$is_valid[i], pcon = g$constituency_id[i], addresses = e$addresses[i], people = e$people[i], households = e$households[i],
    people_rs_high_medium = e$people_rs_high_medium[i])))
}

fetch_rfg_sites <- function(update_key) {
  e <- demo_rfg_exposure_all(update_key)
  if (is.null(e)) return(data.table())
  set.seed(5)
  rbindlist(lapply(seq_len(nrow(e)), function(i) data.table(
    polygon_key = e$polygon_key[i], update_key = update_key, is_valid = e$is_valid[i], site_id = sprintf("demo:rfg:%d", i), name = sprintf("Demo school %d", i), site_group = "education",
    site_type = "Primary", band = c("High", "Medium", "Low")[i %% 3L + 1L], rofrs_rank = 4L - i %% 3L)))
}

# Invented counts of what was issued in the last 12 months, for the Target Areas table.
fetch_area_issue_counts <- function(days = 365L) {
  a <- demo_ea_areas()$table
  set.seed(7)
  n <- nrow(a)
  data.table(area_id = a$ea_area_code, issued_12m = as.integer(ifelse(a$ea_area_type == "flood_warning", rpois(n, 1.5), rpois(n, 4))),
             severe_12m = as.integer(rbinom(n, 1L, .05)))
}

# Invented history for one demo area: a handful of episodes over the last two years, the busy ones in winter.
fetch_area_episodes <- function(area_id) {
  a <- demo_ea_areas()$table
  i <- match(area_id, a$ea_area_code)
  none <- data.table(episode_id = character(), ea_area_code = character(), ea_area_type = character(), start_time = as.POSIXct(character(), tz = "UTC"),
                     end_time = as.POSIXct(character(), tz = "UTC"), duration_minutes = numeric(), peak_level = character(), had_severe = logical(), stale_open = logical())
  if (is.na(i)) return(none)
  set.seed(sum(utf8ToInt(area_id)))
  type <- a$ea_area_type[i]
  n <- if (type == "flood_warning") sample(3:9, 1L) else sample(6:16, 1L)
  start <- as.POSIXct(Sys.time() - runif(n, 3600, 730 * 86400), tz = "UTC")
  keep <- ifelse(as.integer(format(start, "%m")) %in% c(10, 11, 12, 1, 2, 3), TRUE, runif(n) < 0.4)
  start <- sort(start[keep], decreasing = TRUE)
  if (length(start) == 0L) return(none)
  m <- length(start)
  dur <- round(rexp(m, 1 / ifelse(type == "flood_alert", 2400, 900))) + 30
  severe <- type == "flood_warning" & runif(m) < 0.15
  out <- data.table(episode_id = sprintf("%s_%d", area_id, seq_len(m)), ea_area_code = area_id, ea_area_type = type, start_time = start,
                    end_time = start + dur * 60, duration_minutes = dur, peak_level = ifelse(severe, "severe_flood_warning", type), had_severe = severe, stale_open = FALSE)
  out[end_time > Sys.time(), `:=`(end_time = as.POSIXct(NA, tz = "UTC"), duration_minutes = NA_real_)]
  out
}

# Invented threshold board rows: a dozen demo areas, each with a gauge, a threshold and a level somewhere near it.
fetch_threshold_board <- function() {
  d <- demo_area_exposure()
  set.seed(42)
  k <- sample(nrow(d), 14L)
  thr <- round(runif(14L, 1.5, 4), 2)
  head <- c(-0.2, 0.05, 0.1, 0.2, 0.3, 0.4, 0.6, 0.8, 1.1, 1.4, 1.8, 2.5, 0.15, 0.35)
  last <- round(thr - head, 2)
  now <- Sys.time()
  data.table(measure_uri = sprintf("demo:measure:%d", 1:14), target_area = d$area_id[k], type = ifelse(seq_len(14L) %% 5 == 0, "ACTCON", "RES"), label_prefix = "RES FW",
             value_in_measure_unit = thr, unit_name = "mAOD", unit_match = "match", link_status = "linked", last_value = last,
             last_time = now - sample(c(300, 900, 1200, 600), 14L, TRUE), value_3h_ago = round(last - c(0.12, -0.05, 0.2, 0.0, 0.15, 0.1, 0.02, -0.1, 0.08, 0.05, 0, 0.3, 0.06, 0.25), 2),
             gauge_station = sprintf("%s gauge", sub(" at .*", "", d$area_name[k])), gauge_river = sub(" at .*", "", d$area_name[k]),
             max_24h = round(last + c(0.3, 0.1, 0.25, 0.05, 0.2, 0.15, 0.1, 0.0, 0.12, 0.08, 0.02, 0.4, 0.1, 0.3), 2),
             gauge_qualifier = ifelse(seq_len(14L) %% 4 == 0, "Tidal Level", "Stage"))
}

# Demo traces for the last 24 hours: hourly levels that end at the gauge's newest level. Invented, for the demonstration only.
fetch_level_traces <- function(measure_uris) {
  b <- fetch_threshold_board()
  b <- b[measure_uri %in% measure_uris]
  if (nrow(b) == 0L) return(data.table(measure_uri = character(), hour = as.POSIXct(character(), tz = "UTC"), value = numeric()))
  now <- as.POSIXct(format(Sys.time(), "%Y-%m-%d %H:00:00", tz = "UTC"), tz = "UTC")
  rbindlist(lapply(seq_len(nrow(b)), function(i) {
    h <- 0:23; k <- 23 - h                                          # a river rises and falls smoothly: the slope is the gauge's own rate, easing off further back
    v <- b$last_value[i] - (b$last_value[i] - b$value_3h_ago[i]) / 3 * 12 * (1 - exp(-k / 12)) + 0.012 * sin(k / 3 + i) - 0.012 * sin(i)
    data.table(measure_uri = b$measure_uri[i], hour = now - (23 - h) * 3600, value = round(v, 2))
  }))
}

# A place for each demo river gauge, near the demo rain gauges, and a burst of rain that eased off through the day, adding up to the gauge's own total.
fetch_gauge_position <- function(measure_uri) {
  i <- suppressWarnings(as.integer(sub("^demo:measure:", "", as.character(measure_uri)[1L]))); if (is.na(i)) return(data.table(lat = numeric(), long = numeric()))
  g <- demo_rain_gauges()[!is.na(lat) & !is.na(mm_24h) & mm_24h > 5 & mm_24h < 100][order(-mm_24h)]; j <- (i - 1L) %% nrow(g) + 1L
  data.table(lat = g$lat[j] + 0.05, long = g$long[j] + 0.04)
}
fetch_rain_hours <- function(measure_uri, cap = 100) {
  g <- demo_rain_gauges(); mm <- g$mm_24h[match(as.character(measure_uri)[1L], g$measure_uri)]
  if (is.na(mm)) return(data.table(hour = as.POSIXct(character(), tz = "UTC"), mm = numeric()))
  now <- as.POSIXct(format(Sys.time(), "%Y-%m-%d %H:00:00", tz = "UTC"), tz = "UTC"); w <- c(0, 0, 0.2, 0.4, 0.8, 1.2, 1.6, 2.2, 2.8, 3.4, 3.8, 3.6, 3, 2.4, 1.8, 1.2, 0.8, 0.8, 0.6, 0.6, 0.4, 0.2, 0.2, 0.2)
  data.table(hour = now - (23:0) * 3600, mm = round(mm * w / sum(w), 1))
}

# The same gauges by quarter of an hour, for the map of where it is raining: showers that build through the day, the last hour adding up to the gauge's own. The newest quarter has
# not arrived from most of them, as on a real day.
RAIN_STEPS_BACK <- 110L
fetch_rain_steps <- function(last_step, cap = 100) {
  g <- demo_rain_gauges(); g <- g[value_type == "total" & !is.na(mm_24h) & mm_24h <= 200]
  k <- 0:RAIN_STEPS_BACK
  data.table(measure_uri = g$measure_uri, steps = vapply(seq_len(nrow(g)), function(i) {
    w <- pmax(0, sin((k + i * 5) / 9)) * k / RAIN_STEPS_BACK; w[k > RAIN_STEPS_BACK - 5L] <- 0
    mm <- if (sum(w) > 0) round(pmax(0, g$mm_24h[i] - g$mm_1h[i]) * w / sum(w) * 5) / 5 else w
    mm[k > RAIN_STEPS_BACK - 5L] <- round(g$mm_1h[i] / 4 * 5) / 5
    keep <- k < RAIN_STEPS_BACK | i %% 4L == 0L
    paste(sprintf("%d:%.1f", k[keep], mm[keep]), collapse = ",")
  }, character(1)))
}

# Invented radar, shaped as job 45 stores it: a few storms that move, stay or follow one another over a band of light rain. None on a quiet day. Each cell is a round hill of rain,
# so its rate at any point, and so every total here, comes from the same sum the picture is drawn from.
DEMO_STORMS <- list(      # x and n now (km), km a quarter east and north, first and last quarter counted back from now, and cells as (dx, dn, peak mm/h, radius km)
  list(at = "Demo Crookworth",  x = 402, n = 318, u = 0.4, v = 0.2,  from = 9L,  to = 0L, cells = list(c(0, 0, 38, 2.6), c(-10, 4, 24, 2.2))),
  list(at = "Demo Halverton",   x = 474, n = 352, u = 9,   v = 1.5,  from = 12L, to = 0L, cells = list(c(0, 0, 58, 3), c(9, -6, 40, 2.6), c(-8, -9, 30, 2.4))),
  list(at = "Demo Fennock",     x = 372, n = 252, u = 5,   v = -2.5,   from = 2L,  to = 0L, cells = list(c(0, 0, 44, 3.4))),
  list(at = "Demo Fennock",     x = 402, n = 237, u = 5,   v = -2.5,   from = 11L, to = 3L, cells = list(c(0, 0, 48, 3.4))),
  list(at = "Demo Garrowby",    x = 440, n = 440, u = 7,   v = 3,    from = 5L,  to = 0L, cells = list(c(0, 0, 24, 2.8))),
  list(at = "Demo Dunmere",     x = 520, n = 250, u = 10,  v = 2,    from = 20L, to = 6L, cells = list(c(0, 0, 36, 3), c(10, 3, 28, 2.6))))
demo_radar_end <- function() floor((as.numeric(Sys.time()) - 360) / 900) * 900
demo_radar_cells <- function(k) if (demo_current()$scenario == "quiet") NULL else demo_memo(paste("radar_cells", k), do.call(rbind, lapply(seq_along(DEMO_STORMS), function(s) { d <- DEMO_STORMS[[s]]; if (k > d$from || k < d$to) return(NULL); q <- do.call(rbind, d$cells); w <- min(1, (d$from - k + 1) / 3); data.frame(s = s, x = d$x - k * d$u + q[, 1L], n = d$n - k * d$v + q[, 2L], peak = round(q[, 3L] * w, 1), r = q[, 4L]) })))
demo_radar_rate <- function(x, n, k) { q <- demo_radar_cells(k); if (is.null(q)) rep(0, length(x)) else rowSums(vapply(seq_len(nrow(q)), function(i) q$peak[i] * exp(-((x - q$x[i])^2 + (n - q$n[i])^2) / (2 * q$r[i]^2)), numeric(length(x))) |> matrix(nrow = length(x))) }
demo_radar_clusters <- function(k, end) {
  q <- demo_radar_cells(k); q <- if (is.null(q)) NULL else q[q$peak >= 12, , drop = FALSE]; if (is.null(q) || nrow(q) == 0L) return(NULL)
  js <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = 1)); iso <- function(j) format(as.POSIXct(end - j * 900, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M"); hd <- c("north", "north east", "east", "south east", "south", "south west", "west", "north west")
  rbindlist(lapply(unique(q$s), function(s) {
    d <- DEMO_STORMS[[s]]; c1 <- q[q$s == s, , drop = FALSE]; km2 <- function(p) round(2 * pi * p$r^2 * log(p$peak / 10)); spots <- expand.grid(x = c1$x, j = 0:11); spots$n <- c1$n; mm <- function(x, n) sum(vapply(0:11, function(j) demo_radar_rate(x, n, k + j), numeric(1))) / 4
    try <- do.call(rbind, lapply(0:3, function(j) data.frame(x = c1$x - j * d$u, n = c1$n - j * d$v))); tot <- mapply(mm, try$x, try$n); b <- which.max(tot); x <- try$x[b]; n <- try$n[b]; l <- vapply(23:0, function(j) demo_radar_rate(x, n, k + j), numeric(1)); wet <- l[13:24] >= 10
    hits <- sum(wet); runs <- sum(wet & !c(FALSE, wet[-12L])); age <- d$from - k; sp <- if (age < 2L) NA_real_ else round(4 * sqrt(d$u^2 + d$v^2)); old <- demo_radar_cells(k + 2L); old <- old[old$s == s & old$peak > 10, , drop = FALSE]; a <- sum(km2(c1)); j <- min(age, 8L):0
    hull <- sf::st_coordinates(sf::st_simplify(sf::st_convex_hull(sf::st_union(sf::st_buffer(sf::st_sfc(lapply(seq_len(nrow(c1)), function(i) sf::st_point(c(c1$x[i], c1$n[i])))), c1$r + 5))), dTolerance = 0.4))[, 1:2]
    data.table(t = end - k * 900, cluster_id = sprintf("demo-%d", s), pattern = if ((hits >= 4L && runs == 1L) || (!is.na(sp) && sp < 12 && hits >= 3L)) "staying" else if (runs >= 2L && hits >= 3L) "repeating" else "moving", cells = js(unname(as.matrix(data.frame(round(c1$x, 1), round(c1$n, 1), c1$peak, km2(c1))))),
      outline = js(unname(round(hull, 1))), track = js(lapply(j, function(i) list(iso(k + i), round(d$x - (k + i) * d$u, 1), round(d$n - (k + i) * d$v, 1), a))), first_seen = end - d$from * 900, speed_kmh = sp, heading = if (is.na(sp)) NA_character_ else hd[(atan2(d$u, d$v) * 180 / pi + 382.5) %% 360 %/% 45 + 1],
      intense_km2 = a, area_ratio_30min = if (is.null(old) || nrow(old) == 0L) NA_real_ else round(a / sum(km2(old)), 2), peak_mm_h = max(c1$peak), spot_x = round(x, 1), spot_y = round(n, 1), spot_mm_3h = round(sum(l[13:24]) / 4, 1), spot_hits_3h = hits, spot_spells_3h = runs, pictures_3h = 12L, near_town = sub("^Demo ", "", d$at), near_town_km = 3.2 + s,
      spot_rates = js(lapply(23:0, function(i) list(iso(k + i), round(l[24L - i], 1)))))
  }))
}
demo_radar_all <- function() { end <- demo_radar_end(); demo_memo(paste("radar", end, demo_current()$scenario), { x <- rbindlist(lapply(0:35, demo_radar_clusters, end = end)); if (nrow(x) == 0L) data.table(t = numeric(), cluster_id = character(), pattern = character(), cells = character(), outline = character(), track = character(), first_seen = numeric(), speed_kmh = numeric(), heading = character(), intense_km2 = numeric(), area_ratio_30min = numeric(), peak_mm_h = numeric(), spot_x = numeric(), spot_y = numeric(), spot_mm_3h = numeric(), spot_hits_3h = integer(), spot_spells_3h = integer(), pictures_3h = integer(), near_town = character(), near_town_km = numeric(), spot_rates = character()) else x }) }
# A picture as job 45 makes it: an 8-bit grey PNG of codes, 0 for dry and c for 0.1 * 2 ^ ((c - 1) / 4) mm an hour.
demo_png <- function(m) {
  be <- function(v) as.raw(c(v %/% 16777216, v %/% 65536 %% 256, v %/% 256 %% 256, v %% 256)); crc <- function(b) { h <- digest::digest(b, "crc32", serialize = FALSE); h <- paste0(strrep("0", 8L - nchar(h)), h); as.raw(strtoi(substring(h, c(1, 3, 5, 7), c(2, 4, 6, 8)), 16L)) }
  chunk <- function(type, data) { b <- c(charToRaw(type), data); c(be(length(data)), b, crc(b)) }; rows <- rbind(as.raw(0), matrix(as.raw(t(m)), nrow = ncol(m)))
  jsonlite::base64_enc(c(as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)), chunk("IHDR", c(be(ncol(m)), be(nrow(m)), as.raw(c(8, 0, 0, 0, 0)))), chunk("IDAT", memCompress(as.vector(rows), "gzip")), chunk("IEND", raw())))
}
demo_radar_picture <- function(k) {
  x <- -149.5 + 0:979; n <- 759.5 - 0:819; q <- demo_radar_cells(k)
  band <- demo_memo("radar_band", { f <- outer(n, x, function(n, x) sin(x / 13 + n / 29) + sin(n / 11 - x / 37) + sin(x / 7 - n / 17) * .8 + sin((x + n) / 5) * .4); g <- outer(n, x, function(n, x) exp(-(((x - 430) + (n - 330) * .5) / 60)^2 - ((n - 330) / 170)^2)); v <- g * (1.6 + 1.3 * f) - .3; v[v < 0] <- 0; v })
  s <- (k * 5L) %% 980L; m <- band[, (seq_len(980L) - 1L + s) %% 980L + 1L]
  for (i in seq_len(NROW(q))) { r <- which(abs(n - q$n[i]) < 4 * q$r[i]); cc <- which(abs(x - q$x[i]) < 4 * q$r[i]); m[r, cc] <- m[r, cc] + outer(n[r], x[cc], function(a, b) q$peak[i] * exp(-((a - q$n[i])^2 + (b - q$x[i])^2) / (2 * q$r[i]^2))) }
  code <- integer(length(m)); w <- which(m >= .1); code[w] <- as.integer(1 + round(4 * log2(m[w] / .1))); code[code > 60L] <- 60L; dim(code) <- dim(m); demo_png(code)
}
fetch_radar_index <- function() { end <- demo_radar_end(); a <- demo_radar_all(); k <- 35:0; n <- vapply(k, function(i) as.integer(sum(lengths(regmatches(a$cells[a$t == end - i * 900], gregexpr("],[", a$cells[a$t == end - i * 900], fixed = TRUE))) + 1L)), integer(1)); data.table(t = end - k * 900, n_cells = n, n_clusters = vapply(k, function(i) sum(a$t == end - i * 900), integer(1)), wet_share = 0.21 - k * 0.002, no_data_share = 0) }
fetch_radar_pictures <- function(from, to) { end <- demo_radar_end(); k <- (35:0)[end - (35:0) * 900 >= from & end - (35:0) * 900 <= to]; s <- demo_current()$scenario; data.table(t = end - k * 900, picture = vapply(k, function(i) demo_memo(paste("radar_png", end - i * 900, end, s), demo_radar_picture(i)), "")) }
fetch_radar_clusters <- function(from, to) { a <- demo_radar_all(); a[a$t >= from & a$t <= to] }
fetch_radar_spots <- function(t) { a <- demo_radar_all(); k <- which(a$t == t); a[k, .(cluster_id, spot_rates)] }      # the rows first: inside a[] `t` would be the column
fetch_radar_areas <- function(t) {
  a <- demo_radar_all(); k <- which(a$t == t); a <- a[k]; e <- demo_ea_areas(); none <- data.table(cluster_id = character(), kind = character(), code = character(), name = character(), max_mm_3h = numeric()); if (nrow(a) == 0L) return(none)
  rbindlist(c(list(none), lapply(seq_len(nrow(a)), function(i) { p <- sf::st_buffer(sf::st_sfc(sf::st_point(1000 * c(a$spot_x[i], a$spot_y[i])), crs = 27700), 9000); k <- which(lengths(sf::st_intersects(sf::st_transform(e$geom_m, 27700), p)) > 0L); k <- k[!duplicated(e$table$ea_area_name[k])]; data.table(cluster_id = a$cluster_id[i], kind = e$table$ea_area_type[k], code = e$table$ea_area_code[k], name = e$table$ea_area_name[k], max_mm_3h = round(a$spot_mm_3h[i] / (1 + seq_along(k) / 3), 1)) })))
}

fetch_rain_month_totals <- function(from, to, cap = 100) {
  g <- demo_rain_gauges(); g <- g[value_type == "total"]
  rbindlist(lapply(g$measure_uri, function(u) { d <- fetch_rain_period(u, from, cap); d <- d[day < as.Date(to)]; data.table(measure_uri = u, mm = sum(d$mm), days = nrow(d)) }))
}
fetch_rain_month_means <- function(start_month, day) {
  g <- demo_rain_gauges(); r <- fetch_rain_reference("1", start_month, 1L); data.table(id = unique(stats::na.omit(g$wiski_id)), mean = r$mean[r$day == day])
}

# Demo boundaries for the areas in force, for the icons on the Overview map.
fetch_area_shapes <- function(area_ids) {
  a <- demo_ea_areas()
  i <- match(unique(area_ids), a$table$ea_area_code); i <- i[!is.na(i)]
  if (length(i) == 0L) return(NULL)
  sf::st_sf(ea_area_code = a$table$ea_area_code[i], geometry = sf::st_geometry(a$geom4326)[i], crs = 4326)
}

# Demo assumptions: the probabilities as the app expects them, and invented damage figures so the pound figures can be seen working. NOT real figures.
fetch_econ_assumptions <- function() {
  p <- list(high = c(0.033, 0.05, 0.10), medium = c(0.01, 0.0182, 0.033), low = c(0.001, 0.00316, 0.01), very_low = c(0.0001, 0.000316, 0.001))
  rbind(rbindlist(lapply(names(p), function(b) data.table(item = paste0("prob_", b), scenario = c("low", "central", "high"), value = p[[b]], unit = "annual probability",
                                                         source = "NaFRA2 band range", price_year = NA_character_, note = ""))),
        data.table(item = "damage_per_household", scenario = c("low", "central", "high"), value = c(12000, 28000, 55000), unit = "GBP per household per flood event",
                   source = "Demo figures, not real", price_year = "demo", note = ""))
}

# Demo links from gauges to areas: each demo threshold gauge drives its own area, one area has a second gauge, and one gauge drives a second area.
fetch_gauge_area_links <- function() {
  b <- fetch_threshold_board()
  l <- unique(b[, .(area_id = target_area, measure_uri, gauge = gauge_station, river = gauge_river)])
  d <- demo_area_exposure()
  extra <- rbind(data.table(area_id = l$area_id[1L], measure_uri = "demo:measure:99", gauge = "Demo second gauge", river = "Demo river"),
                 data.table(area_id = d$area_id[setdiff(seq_len(nrow(d)), match(l$area_id, d$area_id))[1L]], measure_uri = l$measure_uri[2L], gauge = l$gauge[2L], river = l$river[2L]))
  rbind(l, extra)
}

fetch_area_gauges <- function(area_id) {
  b <- fetch_threshold_board()
  b[target_area == area_id]
}

fetch_warning_history <- function() demo_memo("warning_history", demo_with_seed(515, {
  lk <- fetch_ea_constituency_mp()[constituency_overlap_pct >= TARGET_AREA_MIN_PCT]
  ea <- demo_ea_areas()$table
  lk <- merge(lk[, .(ea_area_code, constituency_id)], ea, by = "ea_area_code")
  rate <- ifelse(lk$ea_area_type == "flood_warning", 3, 7)
  lk[, n_days := pmin(60L, rpois(.N, rate * runif(.N, 0.3, 2)))]
  d <- lk[n_days > 0L, .(issued_date = as.Date(Sys.Date() - sample.int(730L, n_days, replace = TRUE))), by = .(constituency_id, ea_area_code, ea_area_name, ea_area_type)]
  d <- d[, .(n_issued = .N), by = .(constituency_id, ea_area_code, ea_area_name, ea_area_type, issued_date)]
  d[, n_severe := fifelse(ea_area_type == "flood_warning", as.integer(rbinom(.N, n_issued, 0.12)), 0L)]
  d[]
}))

# Invented history by area: each demo area issued a few times a year for a few hours, the warnings fewer and shorter than the alerts.
fetch_area_history <- function() demo_memo("area_history", demo_with_seed(616, {
  ea <- demo_ea_areas()$table
  rate <- ifelse(ea$ea_area_type == "flood_warning", 2.5, 6)
  rows <- rbindlist(lapply(seq_len(nrow(ea)), function(i) {
    n <- rpois(1L, rate[i] * 2)
    if (n == 0L) return(NULL)
    day <- as.Date(Sys.Date() - sample.int(730L, n, replace = TRUE))
    dur <- round(rexp(n, 1 / ifelse(ea$ea_area_type[i] == "flood_alert", 2400, 900))) + 30
    open <- as.integer(day >= Sys.Date() - 1L & runif(n) < .5)
    data.table(ea_area_code = ea$ea_area_code[i], ea_area_name = ea$ea_area_name[i], ea_area = ea$ea_area[i], ea_area_type = ea$ea_area_type[i], issued_date = day,
               dur = dur, sev = as.integer(ea$ea_area_type[i] == "flood_warning" & runif(n) < .12), open = open)
  }))
  rows[, .(n_issued = .N, n_severe = sum(sev), minutes_timed = sum(ifelse(open == 1L, 0, dur)), n_timed = sum(open == 0L),
           longest_minutes = if (any(open == 0L)) max(dur[open == 0L]) else NA_real_, n_open = sum(open)),
       by = .(ea_area_code, ea_area_name, ea_area, ea_area_type, issued_date)]
}))

fetch_area_owners <- function() { a <- demo_ea_areas()$table; data.table(area_id = a$ea_area_code, ea_area = a$ea_area) }

fetch_episodes_for_areas <- function(codes) {
  if (length(codes) == 0L) return(NULL)
  rbindlist(lapply(unique(codes), fetch_area_episodes), fill = TRUE)
}
fetch_ea_area_episodes <- function(ea_area) {
  a <- demo_ea_areas()$table
  ids <- a$ea_area_code[a$ea_area == ea_area]
  rbindlist(lapply(ids, fetch_area_episodes), fill = TRUE)
}

fetch_constituency_shape <- function(constituency_id) {
  g <- demo_geometry(); i <- match(constituency_id, g$table$constituency_id)
  if (is.na(i)) return(NULL)
  sf::st_sf(constituency_id = g$table$constituency_id[i], constituency_name = g$table$constituency_name[i],
            geometry = g$hex4326[i])
}

fetch_constituency_risk_geometry <- function() {
  s <- demo_situation(demo_current()$scenario)[fgs_worst_rank >= 1L]
  g <- demo_geometry()
  if (nrow(s) == 0L) {
    return(sf::st_sf(constituency_id = character(), constituency_name = character(), fgs_worst_rank = integer(),
                     fgs_worst_level = character(), fgs_worst_date = character(), fgs_worst_sources = character(),
                     fgs_escalated = logical(), severe_warnings = integer(), warnings = integer(), alerts = integer(),
                     mp_name = character(), geometry = sf::st_sfc(), crs = 4326))
  }
  sf::st_sf(s[, .(constituency_id, constituency_name, fgs_worst_rank, fgs_worst_level, fgs_worst_date,
                  fgs_worst_sources, fgs_escalated, severe_warnings, warnings, alerts, mp_name)],
            geometry = g$hex4326[match(s$constituency_id, g$table$constituency_id)])
}

fetch_data_signature <- function() {
  cur <- demo_current()
  paste("demo", cur$scenario, cur$problem, as.character(Sys.Date()), sep = "|")
}

# Warm the default scenario at start-up, so the first page load is quick.
invisible(demo_situation("developing"))


# ---- Data sources (the "data as of" notes and the Data health page) ---------------------------------------------------------
# Demo forecast history: each demo statement's risk for the constituency, from the same demo intersections the other views use.
fetch_constituency_forecast_history <- function(constituency_id, from, to) {
  st <- fetch_recent_statements(100L); cid_ <- as.character(constituency_id)
  rows <- lapply(seq_len(nrow(st)), function(i) {
    x <- fetch_constituency_intersections(st$statement_id[i]); if (is.null(x) || nrow(x) == 0L) return(NULL)
    x <- as.data.frame(x); x <- x[x$constituency_id == cid_, , drop = FALSE]
    if (nrow(x) == 0L) return(NULL)
    data.table(statement_id = st$statement_id[i], issued_at = as.character(st$issued_at[i]), forecast_date = as.Date(x$forecast_date), day_index = x$day_index, risk_level = x$risk_level)
  })
  out <- rbindlist(rows); if (nrow(out) == 0L) return(data.table(statement_id = integer(), issued_at = character(), forecast_date = as.Date(character()), day_index = integer(), risk_level = character()))
  out[]
}

# Demo storms: one that covers the demo statements, and an older one that covers none.
fetch_named_events <- function() {
  d <- Sys.Date()
  data.table(season = c("2026-27", "2025-26", "2025-26", "2025-26"), name = c("Demo", "Third demo", "Second demo", "Old demo"), named_date = c(d - 6L, d - 216L, d - 220L, d - 400L),
             impact_start = c(d - 4L, d - 215L, d - 218L, d - 399L), impact_end = c(d - 1L, d - 214L, d - 216L, d - 398L))
}

# Demo episodes: a spread of areas, each issued inside the window it is asked for, so the map and the list have something to show.
fetch_issued_between <- function(from, to) demo_with_seed(5521, {
  a <- demo_ea_areas()$table
  from <- as_utc(from); to <- as_utc(to)
  n <- min(14L, nrow(a)); k <- sample.int(nrow(a), n)
  span <- as.numeric(difftime(to, from, units = "secs"))
  st <- from + runif(n, -0.3, 0.9) * span
  data.table(episode_id = sprintf("demo_%d", seq_len(n)), ea_area_code = a$ea_area_code[k], ea_area_name = a$ea_area_name[k], ea_area_type = a$ea_area_type[k],
             start_time = st, end_time = st + runif(n, 3, 30) * 3600, peak_level = NA_character_, had_severe = a$ea_area_type[k] == "flood_warning" & runif(n) < .15, stale_open = FALSE)
})

# Demo alerts and warnings for Issued and forecast: a few on most days, many round each demo storm, with the risk the invented forecast showed. No forecast is held for one day of a storm.
demo_issued <- function() demo_memo("issued", demo_with_seed(6120, {
  a <- demo_ea_areas()$table; d0 <- Sys.Date(); s <- fetch_named_events(); day <- d0 - rep(0:430, rpois(431L, 1.6)); for (i in seq_len(nrow(s))) day <- c(day, s$impact_start[i] + round(rnorm(c(170L, 60L, 110L, 90L)[i], as.integer(s$impact_end[i] - s$impact_start[i]) / 2, 1.3))); day <- pmin(day, d0); n <- length(day)
  k <- sample.int(nrow(a), n, replace = TRUE); storm <- day %in% as.Date(unlist(lapply(seq_len(nrow(s)), function(i) as.integer(s$impact_start[i] - 1L):as.integer(s$impact_end[i] + 1L))), origin = "1970-01-01"); src <- sample(c("F", "C", "T", "B", "G"), nrow(a), replace = TRUE, prob = c(.66, .12, .08, .06, .08))[k]
  any <- ifelse(storm, sample(0:4, n, TRUE, c(.1, .12, .37, .32, .09)), sample(0:4, n, TRUE, c(.3, .3, .34, .05, .01))); lead <- ifelse(any >= 2L, sample(0:4, n, TRUE), NA); before <- ifelse(any > 0L & (is.na(lead) | lead > 0L), pmax(0L, any - rbinom(n, 1L, .3)), 0L); gap <- day == s$impact_start[4L]; warn <- a$ea_area_type[k] == "flood_warning"
  data.table(episode_id = sprintf("demo_i%05d", seq_len(n)), ea_area_code = a$ea_area_code[k], start_time = pmin(as.POSIXct(format(day), tz = "UTC") + runif(n, 0, 86000), Sys.time()), day = day, level = ifelse(!warn, 3L, ifelse(runif(n) < .06, 1L, 2L)), src = src, rank_any = ifelse(gap, 0L, any), rank_before = ifelse(gap, 0L, before),
             worked = as.integer(day < d0), current = as.integer(runif(n) > .01), ea_area_name = a$ea_area_name[k], first_cover = as.Date(ifelse(gap, NA, as.integer(day) - lead), origin = "1970-01-01"))
}))
fetch_issued_counts <- function() demo_issued()[, .(n = .N), by = .(day, level, src, rank_any, rank_before, worked, current)]
fetch_issued_rows <- function(from, to) utils::head(demo_issued()[day >= as.Date(from) & day <= as.Date(to)][order(-as.numeric(start_time))], NL_F_ROWS)
# Every season since 2013 for the season report: invented, busier in winter and in some years. The last months are the alerts and warnings of Issued and forecast.
fetch_season_counts <- function() demo_memo("season_counts", {
  r <- demo_issued(); old <- demo_with_seed(2013, { a <- demo_ea_areas()$table; d <- seq(as.Date("2013-03-01"), min(r$day) - 1L, by = 1); m <- as.integer(format(d, "%m")); y <- nl_q_year(d); k <- c(1.5, .7, 1.6, .6, .8, .7, 1.7, 1.1, .9, .7, 1.4, 1, 1, 1)[pmin(14L, pmax(1L, y - 2012L))]; day <- rep(d, rpois(length(d), c(5, 4, 2.4, 1.2, .6, .5, .5, .6, 1.2, 2.6, 4, 4.8)[m] * k * rexp(length(d)))); n <- length(day); i <- sample.int(nrow(a), n, replace = TRUE, prob = seq_len(nrow(a))); warn <- a$ea_area_type[i] == "flood_warning"
    data.table(day = day, ea_area_code = a$ea_area_code[i], level = ifelse(!warn, 3L, ifelse(runif(n) < .04, 1L, 2L)), src = sample(c("F", "C", "T", "B", "G"), nrow(a), TRUE, c(.7, .1, .08, .04, .08))[i], worked = 1L, current = 1L, ea_area_name = a$ea_area_name[i], first_cover = as.Date(ifelse(runif(n) < .3, NA, as.integer(day) - sample(0:3, n, TRUE)), origin = "1970-01-01")) })
  rbind(old, r[, names(old), with = FALSE])[, .(n = .N), by = .(day, code = ea_area_code, level, src, worked, current, ea_area_name, first_cover)]
})
fetch_forecast_days <- function() { d <- seq(as.Date("2013-01-01"), Sys.Date(), by = 1); g <- fetch_named_events()$impact_start[4L]; data.table(day = d[!(d %in% (g - 0:4))]) }

fetch_data_sources <- function() {
  at <- function(days_ago) format(Sys.time() - days_ago * 86400, "%Y-%m-%d %H:%M:%S")
  data.table(
    source_key = c("ea_flood_areas", "mp_contacts", "constituency_boundaries", "nafra2_grid", "nafra2_bands", "named_storms"),
    label = c("EA flood warning and alert areas", "MPs and their contact details", "Constituency boundaries", "NaFRA2 flood risk bands on the 100 m grid",
              "NaFRA2 flood risk bands inside each warning area", "Met Office named storms"),
    table_name = "demo", built_at = c(at(2), at(2), at(40), at(20), at(20), at(30)),
    source_detail = c("Environment Agency flood areas feed", "UK Parliament members API", "ONS constituency boundaries (generalised)", "NaFRA2 snapshot 2025-11-14", "NaFRA2 snapshot 2025-11-14", "Met Office UK Storm Centre"),
    refresh_days = c(8, 8, 100, NA, NA, 8), row_count = c(4225L, 650L, 650L, 7300000L, 15174L, 96L), job = c("03", "04", "05", "30", "39", "40"))
}
# Demo forums: the demo flood areas dealt into six groups by where they lie, each forum's shape the hull of its areas.
demo_lrfs <- function() demo_memo("lrfs", {
  a <- demo_ea_areas(); xy <- sf::st_coordinates(sf::st_centroid(a$geom4326))
  col <- findInterval(xy[, 1], stats::quantile(xy[, 1], c(1/3, 2/3)))
  row <- findInterval(xy[, 2], stats::quantile(xy[, 2], 1/2))
  grp <- col * 2L + row + 1L
  ids <- sprintf("DEMO-LRF-%d", 1:6); nms <- sprintf("Demo %s Forum", c("South West", "North West", "South Central", "North Central", "South East", "North East"))
  shapes <- do.call(c, lapply(1:6, function(k) sf::st_convex_hull(sf::st_union(sf::st_geometry(a$geom4326)[grp == k]))))
  list(links = data.table(ea_area_code = a$table$ea_area_code, lrf_id = ids[grp], lrf_name = nms[grp], intersection_pct = 1),
       shapes = sf::st_sf(lrf_id = ids, name = nms, geometry = shapes, crs = 4326))
})
# Invented sites: three to six in each demo area, placed at random inside its disc (national grid metres, as the real table holds them).
fetch_sites_in_areas <- function(area_codes) {
  a <- demo_ea_areas(); k <- which(a$table$ea_area_code %in% area_codes)
  types <- c(Hospital = "health", `Care home` = "health", School = "education", Electricity = "utilities", `Fire and rescue` = "emergency", `GP surgery` = "health")
  rows <- lapply(k, function(i) {
    set.seed(9100 + i); n <- 3L + i %% 4L
    ctr <- sf::st_coordinates(sf::st_transform(sf::st_centroid(a$geom_m[i]), 27700)); ty <- sample(names(types), n, TRUE); rk <- sample(0:4, n, TRUE, prob = c(.15, .15, .2, .25, .25))
    data.table(area_id = a$table$ea_area_code[i], site_id = sprintf("demo:%s:%d", a$table$ea_area_code[i], seq_len(n)), name = sprintf("Demo %s %d", tolower(ty), seq_len(n)),
               site_group = unname(types[ty]), site_type = ty, band = c("None", "Very Low", "Low", "Medium", "High")[rk + 1L], rofrs_rank = as.integer(rk),
               easting = ctr[1, 1] + runif(n, -6000, 6000), northing = ctr[1, 2] + runif(n, -6000, 6000))
  })
  if (length(rows) == 0L) return(data.table(area_id = character(), site_id = character(), name = character(), site_group = character(), site_type = character(),
                                            band = character(), rofrs_rank = integer(), easting = numeric(), northing = numeric()))
  rbindlist(rows)
}
# Twelve invented authorities, a 4 by 3 grid over the demo areas, each a convex hull of the areas in it.
demo_ctyuas <- function() demo_memo("ctyuas", {
  a <- demo_ea_areas(); xy <- sf::st_coordinates(sf::st_centroid(a$geom4326))
  col <- findInterval(xy[, 1], stats::quantile(xy[, 1], c(1, 2, 3) / 4))
  row <- findInterval(xy[, 2], stats::quantile(xy[, 2], c(1, 2) / 3))
  grp <- col * 3L + row + 1L
  ids <- sprintf("DEMO-CTYUA-%02d", 1:12); nms <- sprintf("Demo %s", c("Shire", "Borough", "City", "Unitary", "Riverside", "Marsh", "Heath", "Vale", "Wold", "Fen", "Coast", "Moor"))
  shapes <- do.call(c, lapply(1:12, function(k) { g <- sf::st_geometry(a$geom4326)[grp == k]; if (length(g) == 0L) sf::st_geometrycollection() else sf::st_convex_hull(sf::st_union(g)) }))
  keep <- vapply(seq_along(shapes), function(k) any(grp == k), logical(1))
  list(links = data.table(ea_area_code = a$table$ea_area_code, ctyua_id = ids[grp], ctyua_name = nms[grp], intersection_pct = 1),
       shapes = sf::st_sf(ctyua_id = ids[keep], name = nms[keep], geometry = shapes[keep], crs = 4326))
})
fetch_ctyua_links <- function() demo_ctyuas()$links
fetch_ctyua_shapes <- function() demo_ctyuas()$shapes
fetch_lrf_links <- function() demo_lrfs()$links
fetch_lrf_shapes <- function() demo_lrfs()$shapes

fetch_job_runs <- function() {
  at <- function(h) format(Sys.time() - h * 3600, "%Y-%m-%d %H:%M:%S")
  data.table(run_id = c("35_demo3", "34_demo2", "30_demo1", "33_demo1", "39_demo1", "39_demo0", "35_demo0"), job = c("35", "34", "30", "33", "39", "39", "35"),
             label = c("Warning area exposure and critical sites", "100 m exposure grid", "Hazard rasters from the NaFRA2 tiles", "Address points with census, deprivation and bands",
                       "NaFRA2 bands clipped to each warning area", "NaFRA2 bands clipped to each warning area", "Warning area exposure and critical sites"),
             started_at = c(at(1.5), at(30), at(200), at(210), at(20), at(400), at(500)),
             finished_at = c(NA, at(26), at(190), at(205), NA, at(392), at(496)),
             status = c("running", "failed", "succeeded", "succeeded", "running", "succeeded", "succeeded"),
             duration_seconds = c(NA, 4 * 3600, 10 * 3600, 5 * 3600, NA, 7 * 3600 + 43 * 60, 4 * 3600), row_count = c(NA, NA, 7300000L, 31000000L, NA, 15174L, 4225L),
             note = c(NA, "finished with failed tiles", NA, NA, NA, NA, NA))
}
fetch_table_counts <- function() data.table(label = names(HEALTH_COUNT_TABLES()), table_name = unname(HEALTH_COUNT_TABLES()),
                                            rows = c(2100, 2125, 14, 650, 650, 15174, 4225, 31000))
fetch_nafra_gaps <- function() data.table(area_id = c("DEMO_OFFSHORE_1", "DEMO_ESTUARY_2"), name = c("Demo offshore waters", "Demo estuary mouth"), kind = c("Flood alert", "Flood warning"))


# ---- My watchlist -------------------------------------------------------------------------------------------------------
# A demo site id is "demo:<area code>:<n>", so its area is in the id.
fetch_site_areas <- function(site_ids) {
  rows <- lapply(unique(as.character(site_ids)), function(id) {
    area <- sub("^demo:(.*):[0-9]+$", "\\1", id)
    s <- fetch_area_sites(area)
    s[s$site_id == id, .(site_id, area_id = area, name, site_type, band, rofrs_rank)]
  })
  rbindlist(rows, use.names = TRUE, fill = TRUE)
}
fetch_recent_withdrawals <- function(area_ids, hours = 24L) data.table(ea_area_code = character(), ended_at = character())

# ---- Explore: messages and critical sites ------------------------------------------------------------------------------------------------
# Invented messages: what is in force now, issued when the live feed says it was, and the ended episodes of the past year. The live log "began" 200 days ago.
demo_messages <- function() demo_memo(paste0("messages_", demo_current()$scenario), {
  f <- fetch_warnings_in_force(); a <- demo_ea_areas()$table; now <- Sys.time(); start <- now - 200 * 86400
  say <- function(name, level) ifelse(level == 4L, "Flooding is no longer expected. River levels are falling.", ifelse(level == 3L, sprintf("Flooding is possible for %s. Be prepared.", name), ifelse(level == 2L, sprintf("Flooding is expected at %s. Act now.", name), "There is a danger to life. Be ready to leave your home.")))
  more <- "River levels are expected to peak this evening and stay high until tomorrow."
  row <- function(code, time, type, level, extra = "") data.table(ea_area_code = code, event_time = time, change_type = type, severity_level = as.integer(level), message = trimws(paste(say(a$ea_area_name[match(code, a$ea_area_code)], level), extra)))
  e <- rbindlist(lapply(setdiff(a$ea_area_code, f$flood_area_id), fetch_area_episodes), fill = TRUE); e <- e[!is.na(end_time) & start_time > now - 380 * 86400]; base <- ifelse(e$ea_area_type == "flood_alert", 3L, 2L); mid <- function(k) e$start_time + k * (e$end_time - e$start_time); s <- which(e$had_severe)
  fb <- ifelse(f$severity_level == 1L, 2L, f$severity_level); fs <- which(f$severity_level == 1L)
  x <- rbind(row(e$ea_area_code, e$start_time, "NEW", base), row(e$ea_area_code, mid(.3), "MESSAGE_CHANGE", base, more), if (length(s) > 0L) row(e$ea_area_code[s], mid(.6)[s], "SEVERITY_CHANGE", 1L), row(e$ea_area_code, e$end_time, "SEVERITY_CHANGE", 4L),
             if (nrow(f) > 0L) rbind(row(f$flood_area_id, f$time_raised, "NEW", fb), row(f$flood_area_id, pmin(f$time_raised + 2400, now - 60), "MESSAGE_CHANGE", fb, more), if (length(fs) > 0L) row(f$flood_area_id[fs], pmin(f$time_raised[fs] + 5400, now - 30), "SEVERITY_CHANGE", 1L)))
  x <- x[order(ea_area_code, event_time)]; x[, `:=`(log_id = sprintf("demo-%05d", .I), prev_level = shift(severity_level), description = demo_ea_areas()$table$ea_area_name[match(ea_area_code[1L], demo_ea_areas()$table$ea_area_code)], prev_type = shift(change_type), prev_message = shift(message)), by = ea_area_code]; x[, log_id := sprintf("demo-%05d", seq_len(.N))]
  list(x = x, start = start)
})
demo_between <- function(x, from, to) x[event_time >= as.POSIXct(format(as.Date(from)), tz = "UTC") & event_time < as.POSIXct(format(as.Date(to) + 1L), tz = "UTC")]
fetch_message_log <- function(from, to) { m <- demo_messages(); demo_between(m$x[event_time >= m$start], from, to)[order(-as.numeric(event_time)), .(log_id, ea_area_code, description, change_type, severity_level, prev_level, prev_type, event_time)] }
fetch_message_file <- function(from, to) { m <- demo_messages(); w <- c("severe_flood_warning", "flood_warning", "flood_alert", "off"); demo_between(m$x[event_time < m$start], from, to)[, .(ea_area_code, event_time, level = w[severity_level], prev_level = w[prev_level])] }
fetch_message_span <- function() { m <- demo_messages(); data.table(log_start = m$start, file_end = m$start) }
fetch_message_text <- function(ids) demo_messages()$x[log_id %in% ids, .(log_id, message, prev_message)]
fetch_message_search <- function(words, from) demo_messages()$x[grepl(message_words(words), tolower(message), fixed = TRUE), .(log_id)]
fetch_forecast_notice <- function(from, to) { e <- fetch_issued_between(as.POSIXct(format(as.Date(from)), tz = "UTC"), as.POSIXct(format(as.Date(to) + 1L), tz = "UTC")); set.seed(12); d <- as.Date(e$start_time); k <- seq_len(nrow(e)) %% 9L > 0L; lead <- sample(c(NA, 0:3), nrow(e), TRUE, prob = c(.15, .2, .35, .2, .1)); data.table(episode_id = e$episode_id, issue_date = d, first_cover = d - lead)[k] }
# The same invented sites as fetch_sites_in_areas(), each with every demo area it lies in.
demo_critical_sites <- function() demo_memo("critical_sites", {
  a <- demo_ea_areas(); s <- fetch_sites_in_areas(a$table$ea_area_code); g <- fetch_area_constituency_links()
  h <- sf::st_intersects(sf::st_as_sf(s[, .(easting, northing)], coords = c("easting", "northing"), crs = 27700), sf::st_transform(a$geom_m, 27700)); k <- rep(seq_len(nrow(s)), lengths(h)); j <- unlist(h)
  out <- s[k][, `:=`(constituency_code = g$constituency_id[match(area_id, g$ea_area_code)])]; out[, area_id := a$table$ea_area_code[j]]; out[, kind := a$table$ea_area_type[j]][]
})
fetch_critical_sites <- function(area_codes = NULL) { s <- demo_critical_sites(); if (is.null(area_codes)) copy(s) else s[site_id %in% s$site_id[s$area_id %in% area_codes]] }
fetch_sites_no_warning <- function() {
  s <- demo_critical_sites()[rofrs_rank >= 3L]; s <- s[!site_id %in% s$site_id[s$kind == "flood_warning"]]; s[, areas := paste(area_id, collapse = "|"), by = site_id]; s <- s[!duplicated(site_id)]
  s[seq_len(.N) %% 4L == 0L, areas := NA_character_][, c("area_id", "kind") := NULL][]
}

# Invented rain and forecasts for Forecast and observed, shaped as jobs 46, 47 and 48 store them. The outlines are real ones from job 46 (demo_catchments.tsv, Environment Agency, Open Government Licence) under invented names; every millimetre is made up.
# A wet spell passed yesterday and another is due tomorrow. Early runs had too little of it, and each run is a little different.
DEMO_CATCHMENTS <- if (file.exists("demo_catchments.tsv")) fread("demo_catchments.tsv", sep = "\t", quote = "", colClasses = c(code = "character", downstream = "character"), na.strings = "") else NULL
demo_catch_hour <- function() floor(as.numeric(Sys.time()) / 3600) * 3600
demo_catch_size <- function() switch(demo_current()$scenario, quiet = 0.08, severe = 1.5, 1)
demo_wobble <- function(a, b) { v <- sin(a * 12.9898 + b * 78.233) * 43758.5453; v - floor(v) }      # the same number between 0 and 1 for the same two numbers, every time
# Rain at hour `h` before now (negative for hours to come) over catchment `i`, or over gauge `i`.
demo_catch_mm <- function(i, h) { k <- 0.55 + 0.9 * demo_wobble(i, 1); hill <- function(at, w, mm) mm * exp(-((h - at - i %% 5) / w)^2); round(demo_catch_size() * k * (hill(60, 4, 1.6) + hill(19, 5, 4.2) + hill(-22, 6, 2.6)) * (0.75 + 0.5 * demo_wobble(i, round(h))), 2) }
demo_catch_said <- function(i, h, lead, run) { late <- pmin(1, 1.15 - lead / 130); demo_catch_mm(i, h + 1) * late * (0.8 + 0.35 * demo_wobble(run / 3600 %% 997, 3)) * (0.7 + 0.5 * demo_wobble(i, 7)) }
demo_catch_reach <- function(r) { h <- (r / 3600) %% 24; ifelse(h %in% c(3, 15), 120, ifelse(h %% 3 == 0, 54, 12)) }
fetch_catchments <- function() copy(DEMO_CATCHMENTS)
# River network: the real gauges of one river, by reference, with the land each drains, under invented names. Every level and threshold is made up. High water is between the second gauge and
# the third, two gauges have no threshold, and one has sent nothing for eight hours. `peak` is when it is highest, in hours from now.
DEMO_NET <- fread("code|name|river|km2|quality|downstream|same|peak|rise|limit
760101|Stainrigg|River Garrow|67.1|checked|760112|DC04|-4.5|1.5|0.9
760112|Garrow Foot|River Garrow|221.6|unchecked|760115||-1.5|1.7|0.85
760115|Thornsby|River Garrow|341.1|unchecked|760502||1.5|1.9|0.75
760502|Thornsby Weir|River Garrow|618.7|checked|762505|DC05|5|1.9|1.1
762505|Great Aldby|River Garrow|1369.4|unchecked|762540|DC06|9|1.8|1.3
762540|Lingmoor|River Garrow|1793.9|unchecked|765512||12|1.8|1.35
765512|Garrow Mount|River Garrow|2276.0|checked||DC08|15|2.0|1.4
761605|Elder Bridge|River Elder|148.9|checked|761659||7|0.5|1.9
761659|Elder Mill|River Elder|218.4|unchecked|762007||6|0.7|1.6
762007|Hollin Bridge|River Elder|407.5|unchecked|762505|DC01|5|1.1|1.35
761706|Tarn Bridge|Tarn Beck|34.5|unchecked|761659||-3|0.8|1.5
761260|Lowan Grange|River Lowan|60.3|unchecked|761104||-2|1.4|1.1
761104|Lowmoor Bridge|River Lowan|153.9|checked|762007|DC23|1|1.4|1.05
765005|Gill Head|Gill Sike|34.9|doubtful|765052|DC18|-5|0.6|1.6
765052|Corrie Bridge|River Corrie|133.8|unchecked|765013||-2|1.0|1.15
765013|Cauldmoor|River Corrie|248.5|checked|765045|DC07|1|1.2|1.1
765045|Weaver Street|River Corrie|261.0|unchecked|765900||2|1.2|1.4
765900|Mill Race|Mill Race|262.0|unchecked|765512||2|1.0|
765850|Roan Dale|Roan Beck|64.1|unchecked|765013||-3|0.9|1.6
764050|Pettle Bridge|River Pettle|148.8|unchecked|764010||0|0.9|
764010|Harrow Green|River Pettle|161.6|unchecked|764070|DC10|1|0.9|1.5
764070|Carter Bridge|River Pettle|161.6|unchecked|765512||2|0.9|1.5
762510|Perch Bridge|Perch Beck|11.5|unchecked|762540||-6|0.5|1.5
763308|Heatherholme|River Irth|336.7|checked|762540|DC09|3|1.3|", sep = "|", colClasses = c(code = "character", downstream = "character", same = "character"), na.strings = "")
# What job 46 would lay out for that river, made by its own code: the largest gauges, and one big tributary on its own.
DEMO_DIAGRAMS <- fread("diagram_id|diagram_name|flows_to|gauges_traced|width|height|branch|branch_y|branch_x0|joins_branch|join_x|station_reference|stop_x|river_label|stands_for
765512|River Garrow||24|923|658|0|512|34|||760101|82|River Garrow|
765512|River Garrow||24|923|658|0|512|34|||760112|202||
765512|River Garrow||24|923|658|0|512|34|||760115|322||
765512|River Garrow||24|923|658|0|512|34|||760502|442||
765512|River Garrow||24|923|658|0|512|34|||762505|576||
765512|River Garrow||24|923|658|0|512|34|||762540|696||
765512|River Garrow||24|923|658|0|512|34|||765512|864||
765512|River Garrow||24|923|658|1|72|428|0|798|765005|476|Gill Sike|
765512|River Garrow||24|923|658|1|72|428|0|798|765052|596|River Corrie|
765512|River Garrow||24|923|658|1|72|428|0|798|765045|724||
765512|River Garrow||24|923|658|2|248|508|0|758|764050|556|River Pettle|
765512|River Garrow||24|923|658|2|248|508|0|758|764070|684||
765512|River Garrow||24|923|658|3|600|543|0|660|763308|591|River Irth|
765512|River Garrow||24|923|658|4|336|143|0|513|761605|191|River Elder|
765512|River Garrow||24|923|658|4|336|143|0|513|761659|320||
765512|River Garrow||24|923|658|4|336|143|0|513|762007|440||
765512|River Garrow||24|923|658|5|160|576|1|688|765850|624|Roan Beck|
765512|River Garrow||24|923|658|6|424|150|4|404|761260|198|River Lowan|
765512|River Garrow||24|923|658|6|424|150|4|404|761104|326||
765512|River Garrow||24|923|658|7|248|146|4|258|761706|194|Tarn Beck|
762007|River Elder|River Garrow|6|399|306|0|160|39|||761605|87|River Elder|
762007|River Elder|River Garrow|6|399|306|0|160|39|||761659|216||
762007|River Elder|River Garrow|6|399|306|0|160|39|||762007|336||
762007|River Elder|River Garrow|6|399|306|1|248|46|0|300|761260|94|River Lowan|
762007|River Elder|River Garrow|6|399|306|1|248|46|0|300|761104|222||
762007|River Elder|River Garrow|6|399|306|2|72|41|0|154|761706|89|Tarn Beck|", sep = "|", colClasses = c(diagram_id = "character", station_reference = "character", stands_for = "character"), na.strings = "")
fetch_river_diagrams <- function() copy(DEMO_DIAGRAMS)
demo_net_level <- function(i, h) { g <- DEMO_NET[i]; x <- -h - g$peak; round(0.35 + 0.1 * demo_wobble(i, 2) + demo_catch_size() * g$rise * exp(-(x / ifelse(x < 0, 7, 14))^2), 3) }      # `h` hours before now. It rises faster than it falls
demo_net_thresholds <- function(uris) { g <- DEMO_NET[sprintf("demo:net:%s", code) %in% uris & !is.na(limit)]; g[, .(measure_uri = sprintf("demo:net:%s", code), type = "RES", purpose = "FW", season = "All", label_prefix = "RES FW", target_area = paste0("DEMO-NET-", code), value = round(0.4 + rise * limit, 2), unit_name = "m", unit_match = "exact")] }
fetch_network_gauges <- function() DEMO_NET[, .(code, name, river, km2, quality, reason = ifelse(quality == "doubtful", "Two rivers are within 160 m of the gauge", ""), downstream)]
fetch_network_levels <- function(codes, last_step) { i <- which(DEMO_NET$code %in% codes); s <- 0:(NET_STEPS_BACK - 1L); rbindlist(lapply(i, function(k) { u <- if (DEMO_NET$code[k] == "762510") s[s < NET_STEPS_BACK - 32L] else s; data.table(measure_uri = paste0("demo:net:", DEMO_NET$code[k]), code = DEMO_NET$code[k], steps = paste(sprintf("%d:%.3f", u, demo_net_level(k, (NET_STEPS_BACK - u) / 4)), collapse = ",")) })) }
fetch_catchment_rain <- function() { e <- demo_catch_hour(); net <- DEMO_NET[, .(code, i = ifelse(is.na(same), 60L + .I, match(same, DEMO_CATCHMENTS$code)))]; rbind(demo_catchment_rain(), rbindlist(lapply(seq_len(nrow(net)), function(k) { mm <- demo_catch_mm(net$i[k], 74:0); data.table(t = e - (74:0) * 3600, code = net$code[k], mm = mm, radar = mm, by_radar = 0L, km = 4) }))) }
demo_catchment_rain <- function() { e <- demo_catch_hour(); rbindlist(lapply(seq_len(nrow(DEMO_CATCHMENTS)), function(i) { mm <- demo_catch_mm(i, 74:0); data.table(t = e - (74:0) * 3600, code = DEMO_CATCHMENTS$code[i], mm = mm, radar = round(mm * (0.55 + 0.5 * demo_wobble(i, 5)), 2), by_radar = as.integer(i %% 6L == 0L & 74:0 < 2), km = round(2 + 6 * demo_wobble(i, 9), 1)) })) }
fetch_catchment_gauge_rain <- function(box, frame, end, cap = 100) { n <- 40L; k <- 200L + seq_len(n); data.table(measure_uri = sprintf("http://demo.invalid/id/measures/CR%02d-rainfall-t-900", seq_len(n)), lat = 54.2 + 0.85 * demo_wobble(k, 1), long = -3.45 + 1.15 * demo_wobble(k, 2), steps = vapply(k, function(i) paste(sprintf("%d:%.1f", 74:0, demo_catch_mm(i, 74:0)), collapse = ","), "")) }
fetch_forecast_runs <- function(from, to) { r <- seq(ceiling(from / 3600) * 3600, min(to, demo_catch_hour() - 4 * 3600), by = 3600); data.table(r = r, a = r + 3.6 * 3600, reach = demo_catch_reach(r), missing = 0L) }
fetch_run_hours <- function(runs) { e <- demo_catch_hour(); rbindlist(lapply(runs, function(r) data.table(r = r, code = DEMO_CATCHMENTS$code, steps = vapply(seq_len(nrow(DEMO_CATCHMENTS)), function(i) paste(sprintf("%d:%.2f", 1:40, demo_catch_said(i, (e - r) / 3600 - 1:40, 1:40, r)), collapse = ","), "")))) }
# The maps: each cell takes the rain of the catchments round it, the nearest counting most, so that the maps and the averages tell the same story.
demo_map <- (function() { kept <- NULL; function() { if (is.null(kept)) {
  b <- vapply(DEMO_CATCHMENTS$geometry, function(g) as.numeric(sf::st_bbox(sf::st_transform(sf::st_read(g, quiet = TRUE), 27700))) / 1000, numeric(4)); mid <- c(min(b[1L, ]) + max(b[3L, ]), min(b[2L, ]) + max(b[4L, ])) / 2; half <- max(max(b[3L, ]) - min(b[1L, ]), max(b[4L, ]) - min(b[2L, ])) * 0.54 + 3
  n <- as.integer(ceiling(half) + 1); west <- floor((mid[1L] - half) / 2) * 2; south <- floor((mid[2L] - half) / 2) * 2; x <- rep(west + 2 * seq_len(n) - 1, n); y <- rep(south + 2 * (n:1) - 1, each = n)
  w <- 1 / (outer(x, (b[1L, ] + b[3L, ]) / 2, "-")^2 + outer(y, (b[2L, ] + b[4L, ]) / 2, "-")^2 + 30)^1.5; kept <<- list(west = west, south = south, n = n, w = w / rowSums(w)) }; kept } })()
demo_map_rows <- function(key, mm) { g <- demo_map(); v <- g$w %*% mm; data.table(key, west = g$west, south = g$south, cell = 2L, across = g$n, up = g$n, mm = vapply(seq_len(ncol(v)), function(j) jsonlite::base64_enc(memCompress(writeBin(as.integer(round(v[, j] * 100)), raw(), size = 2L, endian = "little"), "gzip")), "")) }
fetch_rain_maps <- function(end) demo_map_rows(data.table(t = end - (74:0) * 3600), t(vapply(seq_len(nrow(DEMO_CATCHMENTS)), function(i) demo_catch_mm(i, (demo_catch_hour() - end) / 3600 + 74:0), numeric(75))))
fetch_forecast_maps <- function(runs) { e <- demo_catch_hour(); rbindlist(lapply(runs, function(r) demo_map_rows(data.table(r = r, l = 3:40), t(vapply(seq_len(nrow(DEMO_CATCHMENTS)), function(i) demo_catch_said(i, (e - r) / 3600 - 3:40, 3:40, r), numeric(38)))))) }
fetch_catchment_runs <- function(code, from, to) {
  e <- demo_catch_hour(); i <- match(code, DEMO_CATCHMENTS$code); if (is.na(i)) return(data.table(r = numeric(), steps = character())); r <- fetch_forecast_runs(from - 120 * 3600, e)$r
  s <- vapply(r, function(q) { n <- demo_catch_reach(q); l <- seq_len(n); v <- demo_catch_said(i, (e - q) / 3600 - l, l, q); d <- data.frame(l = l[l <= 54], s = 1L, v = v[l <= 54]); if (n > 54) d <- rbind(d, data.frame(l = seq(57, n, 3), s = 3L, v = colSums(matrix(v[55:n], nrow = 3L)))); d <- d[q + d$l * 3600 > from & q + (d$l - d$s) * 3600 < to, ]; paste(sprintf("%d:%d:%.2f", as.integer(d$l), d$s, d$v), collapse = ",") }, "")
  data.table(r = r, steps = s)[nzchar(steps)]
}
fetch_catchment_record <- function(code) {
  i <- match(code, DEMO_CATCHMENTS$code); if (is.na(i)) return(data.table(day = character(), mm = numeric(), a = numeric(), b = numeric())); n <- 364L; d <- as.Date(as.POSIXct(demo_catch_hour(), origin = "1970-01-01", tz = "UTC")) - (n:1) - 1L; j <- as.numeric(d) %% 991
  mm <- round(pmax(0, 27 * demo_wobble(j, 4)^5 * (0.6 + 0.8 * demo_wobble(i, 1)) + 3 * demo_wobble(j, i) - 1), 1); data.table(day = format(d), mm = mm, a = round(mm * (0.6 + 0.6 * demo_wobble(j, i + 50)) + 1.5 * demo_wobble(j, 8), 1), b = round(mm * (0.35 + demo_wobble(j, i + 90)) + 2.5 * demo_wobble(j, 9), 1))
}
fetch_catchment_record_counts <- function() rbindlist(lapply(DEMO_CATCHMENTS$code, function(k) { d <- fetch_catchment_record(k); data.table(code = k, days = nrow(d), wet = sum(d$mm >= 20), hit = sum(d$mm >= 20 & d$a >= 20)) }))
