# =============================================================================
# newlook.R -- the draft of the new look: three pages, Now, Places, and Rivers and rain.
#
# Off unless FGS_NEW_LOOK=1. When it is on the app opens on Now, and the pages people have today stay behind "All pages", unchanged. Nothing here
# writes, and nothing here has a query of its own: every figure comes from the fetch functions the other pages use.
#
# In order: the wording and figures (plain functions, tested on their own), the drawings (SVG made on the server, so there are no map tiles to
# load), the page shell and its styles, then new_look_server(), which app_server.R calls with the values it already holds.
#
# The rule for all three pages: something that could not be read says so. It never shows as a nought or as "nothing in force".
# =============================================================================

NL_TABS  <- c("Now", "Places", "Rivers and rain")
NL_KINDS <- c(`Local Resilience Forum` = "lrf", `Local authority` = "ctyua", Constituency = "const", `EA area` = "ea")
NL_RISK_CLASS <- c("none", "vlow", "low", "med", "high")                              # rank 0 to 4
NL_RISK_WORD  <- c("Very low", "Very low", "Low", "Medium", "High")                   # no polygon over a place reads as Very low, as the statement defines it

# ---- Words and figures -------------------------------------------------------------------------------------------------------------------

nl_num   <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
nl_people <- function(v) if (length(v) != 1L || is.na(v)) "-" else nl_num(if (v > 100) round(v, -1L) else v)      # to the nearest 10 above 100, as on the Overview
nl_plural <- function(n, one, many = paste0(one, "s")) if (n == 1L) one else many
nl_short_name <- function(x) sub(" Forum$", "", as.character(x))
nl_list <- function(x) if (length(x) < 2L) paste(x) else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

# "today", "tomorrow", or "on Friday 25 December", for a forecast date read on `today`.
nl_day_phrase <- function(d, today = Sys.Date()) {
  k <- as.integer(as.Date(d) - as.Date(today))
  if (is.na(k)) "" else if (k == 0L) "today" else if (k == 1L) "tomorrow" else sub(" 0", " ", format(as.Date(d), "on %A %d %B"))
}

# The page's headline, from the five days' highest risk (`ranks`, 0 to 4, NA where a day could not be read) and the places at that risk on the first day it is
# reached (`places`, of `n_places`; NULL when they could not be read). It states only what the figures say: the Flood Forecasting Centre's words sit below it.
nl_headline <- function(ranks, dates, places = NULL, n_places = NA, today = Sys.Date()) {
  if (all(is.na(ranks))) return("The flood risk forecast could not be read")
  worst <- max(ranks, na.rm = TRUE)
  if (worst <= 1L) return(if (anyNA(ranks)) "No flood risk above Very low in the days that could be read" else "Flood risk is Very low for the next five days")
  day <- nl_day_phrase(dates[which(ranks == worst)[1L]], today)
  where <- if (length(places) == 0L) "" else if (length(places) == 1L) paste(" in", places) else if (length(places) == 2L) paste(" in", nl_list(places)) else
    sprintf(" in %d of %d forums", length(places), as.integer(n_places))
  sprintf("%s flood risk%s %s", NL_RISK_WORD[worst + 1L], where, day)
}

# The highest forecast rank over each place's target areas on one day. `areas` is fetch_ea_areas_for_statement() for the day (NULL when it could not be read, which
# gives NA) and `links` the area-to-place link, counted by the app's overlap rule.
nl_place_ranks <- function(areas, links, ids, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(areas) || is.null(links)) return(rep(NA_integer_, length(ids)))
  l <- as.data.frame(links); l <- l[is.na(l$intersection_pct) | l$intersection_pct >= min_pct, , drop = FALSE]
  rank <- match(tolower(areas$risk_level), c("very low", "low", "medium", "high")); rank[is.na(rank)] <- 0L
  vapply(ids, function(id) max(0L, rank[areas$ea_area_code %in% l$ea_area_code[l$lrf_id == id]]), integer(1), USE.NAMES = FALSE)
}

# The highest rank among a day's polygons, NA when they could not be read.
nl_poly_rank <- function(p) if (is.null(p)) NA_integer_ else { r <- match(tolower(p$risk_level), c("very low", "low", "medium", "high")); max(0L, r[!is.na(r)]) }

# What is in force, in a sentence: "One severe flood warning and two flood alerts are in force." `n` is severe, warnings, alerts, NA when not read.
nl_inforce_sentence <- function(n) {
  if (anyNA(n)) return("The warnings in force could not be read.")
  if (sum(n) == 0L) return("Nothing is in force.")
  word <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
  one <- function(k, w) if (k == 0L) NULL else paste(if (k <= 9L) word[k] else nl_num(k), if (k == 1L) w else paste0(w, "s"))
  p <- c(one(n[1L], "severe flood warning"), one(n[2L], "flood warning"), one(n[3L], "flood alert"))
  s <- paste0(nl_list(p), if (sum(n) == 1L) " is" else " are", " in force.")
  paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))
}

# The forecast for one place, in a sentence, from its five daily ranks.
nl_forecast_sentence <- function(ranks, dates, today = Sys.Date()) {
  if (all(is.na(ranks))) return("The forecast for it could not be read.")
  worst <- max(ranks, na.rm = TRUE)
  if (worst <= 1L) return(if (anyNA(ranks)) "The forecast could be read for some days only: those are Very low." else "The forecast stays Very low for the next five days.")
  hit <- which(ranks == worst)
  sprintf("The forecast reaches %s %s%s.", NL_RISK_WORD[worst + 1L], nl_day_phrase(dates[hit[1L]], today),
          if (length(hit) > 1L) sprintf(", and is at that level on %d of the five days", length(hit)) else "")
}

# What happened in the last `hours`, newest first: the statement and how it moved the forecast, rapid flood guidance, and the alerts and warnings raised or
# changed. Each source may be NULL (not read): `unread` then names it, so the page can say what is missing. A data frame of at (POSIXct) and text.
nl_changes <- function(stmt, changes, rfg, inforce, now = Sys.time(), hours = 24, max_rows = 5L) {
  out <- list(); unread <- character()
  add <- function(at, text) out[[length(out) + 1L]] <<- data.frame(at = as.POSIXct(at, tz = "UTC"), text = text, stringsAsFactors = FALSE)
  recent <- function(t) !is.na(t) & as.numeric(difftime(now, t, units = "hours")) <= hours & t <= now + 3600
  if (is.null(stmt)) unread <- c(unread, "the statement") else {
    at <- as_utc(stmt$issued_at)
    if (recent(at)) {
      moved <- if (is.null(changes)) "" else {
        ch <- as.data.frame(changes); ch$rank_change <- suppressWarnings(as.integer(ch$rank_change))
        up <- length(unique(ch$constituency_id[!is.na(ch$rank_change) & ch$rank_change > 0L]))
        down <- length(setdiff(unique(ch$constituency_id[!is.na(ch$rank_change) & ch$rank_change < 0L]), ch$constituency_id[!is.na(ch$rank_change) & ch$rank_change > 0L]))
        if (up + down == 0L) " No constituency's forecast changed." else
          sprintf(" The forecast rose in %d %s%s.", up, nl_plural(up, "constituency", "constituencies"), if (down > 0L) sprintf(" and fell in %d", down) else "")
      }
      add(at, sprintf("Statement %s issued.%s", stmt$statement_id, moved))
    }
  }
  if (is.null(changes)) unread <- c(unread, "how the forecast moved")
  if (is.null(rfg)) unread <- c(unread, "rapid flood guidance") else {
    cur <- rfg_current(rfg)
    if (!is.null(cur)) { at <- as_utc(cur$issued_at); if (recent(at)) add(at, "Rapid flood guidance came into force.") }
  }
  if (is.null(inforce)) unread <- c(unread, "the warnings in force") else if (nrow(inforce) > 0L) {
    f <- as.data.frame(inforce); f <- f[f$severity_level %in% 1:3, , drop = FALSE]
    t <- as_utc(f$time_severity_changed); k <- which(recent(t))
    for (i in k) add(t[i], sprintf("%s in force: %s.", IN_FORCE_LABELS[[as.character(f$severity_level[i])]], if (is.na(f$description[i]) || !nzchar(f$description[i])) f$flood_area_id[i] else f$description[i]))
  }
  x <- if (length(out) == 0L) data.frame(at = as.POSIXct(character(), tz = "UTC"), text = character(), stringsAsFactors = FALSE) else do.call(rbind, out)
  x <- x[order(-as.numeric(x$at)), , drop = FALSE]
  list(rows = utils::head(x, max_rows), more = max(0L, nrow(x) - max_rows), unread = unread)
}

# One row per gauge, nearest its threshold first. The board's rate divides by three hours whatever the age of the last reading, so a late gauge looks steadier than
# it is. Here the rate uses the time between the two readings, and is NA when the last reading is too old to give one.
nl_gauges <- function(raw, now = Sys.time()) {
  if (is.null(raw)) return(NULL)
  g <- levels_by_gauge(threshold_board_rows(raw, now = now, within_m = 1, keep_further = TRUE))
  if (nrow(g) == 0L) { g$name <- character(); return(g) }
  age <- as.numeric(difftime(now, g$last_time, units = "hours"))
  g$rate <- ifelse(is.na(g$rate) | age > 2, NA_real_, g$rate * 3 / pmax(3 - pmax(age, 0), 1))
  g$name <- ifelse(is.na(g$river) | !nzchar(g$river), ifelse(is.na(g$gauge) | !nzchar(g$gauge), "Unnamed gauge", g$gauge), g$river)
  g[order(g$headroom), , drop = FALSE]
}
# The gauges on the board with no reading in the last three hours: their level is unknown, not low.
nl_silent_gauges <- function(raw, now = Sys.time(), stale_hours = 3) {
  if (is.null(raw) || nrow(raw) == 0L) return(character())
  x <- as.data.frame(raw); x$last_time <- as.POSIXct(x$last_time, tz = "UTC")
  x <- x[!duplicated(x$measure_uri), , drop = FALSE]
  x <- x[is.na(x$last_time) | is.na(x$last_value) | as.numeric(difftime(now, x$last_time, units = "hours")) > stale_hours, , drop = FALSE]
  sort(unique(ifelse(is.na(x$gauge_station) | !nzchar(x$gauge_station), "an unnamed gauge", as.character(x$gauge_station))))
}
nl_station <- function(name, gauge) if (is.na(gauge) || !nzchar(gauge) || identical(gauge, name)) NULL else tags$small(gauge)
nl_headroom_text <- function(h) ifelse(h <= 0, sprintf("%.2f\u00a0m above", -h), sprintf("%.2f\u00a0m below", h))
nl_rate_text <- function(r) ifelse(is.na(r), "rate not known", ifelse(r > 0.01, sprintf("rising %.2f m an hour", r), ifelse(r < -0.01, sprintf("falling %.2f m an hour", -r), "steady")))
nl_gauge_tone <- function(h, r) ifelse(h <= 0, "sev", ifelse(h <= 1 & !is.na(r) & r > 0.01, "alert", "quiet"))

# The alerts and warnings of one place over a window, as bars. `ep` is fetch_episodes_for_areas(), NULL when not read. Rows are target areas, the most severe first;
# from and to are shares of the window (0 to 1). An episode the pipeline has marked as left open in error is dropped.
# The history is written after the live feed, so a warning in force can be missing from it. These rows add it, from the time it was raised.
nl_add_live <- function(ep, inforce) {
  if (is.null(ep) || is.null(inforce) || nrow(inforce) == 0L) return(ep)
  f <- as.data.frame(inforce); e <- as.data.frame(ep); if (!("stale_open" %in% names(e))) e$stale_open <- rep(FALSE, nrow(e))
  open <- if (nrow(e) == 0L) character() else e$ea_area_code[is.na(as_utc(e$end_time)) & !(e$stale_open %in% TRUE)]
  f <- f[f$severity_level %in% 1:3 & !duplicated(f$flood_area_id) & !(f$flood_area_id %in% open), , drop = FALSE]
  if (nrow(f) == 0L) return(ep)
  at <- as_utc(f$time_raised); changed <- as_utc(f$time_severity_changed); at[is.na(at)] <- changed[is.na(at)]
  live <- data.frame(ea_area_code = f$flood_area_id, ea_area_type = ifelse(f$severity_level == 3L, "flood_alert", "flood_warning"), start_time = at, end_time = as.POSIXct(NA, tz = "UTC"),
                     had_severe = f$severity_level == 1L, stale_open = FALSE, stringsAsFactors = FALSE)
  if (nrow(e) == 0L) return(live)
  e$start_time <- as_utc(e$start_time); e$end_time <- as_utc(e$end_time)
  rbind(e[names(live)], live)
}
nl_timeline <- function(ep, names_of = NULL, from, to, now = Sys.time(), max_rows = 6L) {
  none <- data.frame(code = character(), name = character(), level = integer(), x0 = numeric(), x1 = numeric(), start = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  if (is.null(ep) || nrow(ep) == 0L) return(list(rows = none, more = 0L))
  e <- as.data.frame(ep); e$start_time <- as_utc(e$start_time); e$end_time <- as_utc(e$end_time)
  if ("stale_open" %in% names(e)) e <- e[!(e$stale_open %in% TRUE), , drop = FALSE]
  end <- e$end_time; end[is.na(end)] <- now
  k <- !is.na(e$start_time) & e$start_time < now & end > from; e <- e[k, , drop = FALSE]; end <- end[k]
  if (nrow(e) == 0L) return(list(rows = none, more = 0L))
  span <- as.numeric(difftime(to, from, units = "secs")); at <- function(t) pmin(1, pmax(0, as.numeric(difftime(t, from, units = "secs")) / span))
  nm <- if (is.null(names_of)) NA_character_ else unname(names_of[e$ea_area_code])
  o <- data.frame(code = e$ea_area_code, name = ifelse(is.na(nm), e$ea_area_code, nm), level = ifelse(e$had_severe %in% TRUE, 1L, ifelse(e$ea_area_type == "flood_warning", 2L, 3L)),
                  x0 = at(e$start_time), x1 = at(end), start = e$start_time, stringsAsFactors = FALSE)
  codes <- unique(o$code[order(o$level, -as.numeric(o$start))])
  list(rows = o[o$code %in% utils::head(codes, max_rows), , drop = FALSE][order(match(o$code[o$code %in% utils::head(codes, max_rows)], codes)), , drop = FALSE], more = max(0L, length(codes) - max_rows))
}

# Alerts and warnings issued in each of the last twelve months, this one last. NULL when the history could not be read.
nl_months <- function(ep, today = Sys.Date()) {
  if (is.null(ep)) return(NULL)
  m0 <- seq(as.Date(format(as.Date(today), "%Y-%m-01")), by = "-1 month", length.out = 12L); m <- rev(m0)
  s <- if (nrow(ep) == 0L) character() else format(as_utc(ep$start_time), "%Y-%m")
  data.frame(month = m, n = vapply(format(m, "%Y-%m"), function(k) sum(s == k, na.rm = TRUE), integer(1), USE.NAMES = FALSE), stringsAsFactors = FALSE)
}

# ---- Drawings ---------------------------------------------------------------------------------------------------------------------------

.nl_cache <- new.env(parent = emptyenv())     # the outline of the country, worked out once in each process

# Rings of each feature as SVG path text, in kilometres with north up. Lines stay open.
nl_paths <- function(shape) {
  vapply(sf::st_geometry(shape), function(g) {
    if (sf::st_is_empty(g)) return("")
    closed <- inherits(g, c("POLYGON", "MULTIPOLYGON")) || sf::st_dimension(g) == 2L
    m <- sf::st_coordinates(g); if (is.null(dim(m)) || nrow(m) == 0L) return("")
    id <- if (ncol(m) > 2L) do.call(paste, as.data.frame(m[, -(1:2), drop = FALSE])) else rep("1", nrow(m))
    paste(vapply(split(seq_len(nrow(m)), factor(id, unique(id))), function(i)
      paste0("M", paste(sprintf("%.1f %.1f", m[i, 1L] / 1000, -m[i, 2L] / 1000), collapse = "L"), if (closed) "Z" else ""), character(1)), collapse = "")
  }, character(1))
}
nl_metric <- function(shape, tolerance = 400) {
  s <- sf::st_transform(sf::st_zm(shape), 27700)
  if (tolerance > 0) s <- suppressWarnings(sf::st_simplify(s, preserveTopology = TRUE, dTolerance = tolerance))
  s
}
# The forums as a base map: their ids, paths and extent. NULL when there are none.
nl_base <- function(lrf) {
  if (is.null(lrf) || nrow(lrf) == 0L) return(NULL)
  key <- rlang::hash(list(lrf$lrf_id, sf::st_bbox(lrf)))
  if (is.null(.nl_cache[[key]])) { s <- nl_metric(lrf); assign(key, list(id = as.character(s$lrf_id), d = nl_paths(s), box = as.numeric(sf::st_bbox(s)) / 1000), envir = .nl_cache) }
  .nl_cache[[key]]
}

# The risk map: the country, and one layer of forecast polygons for each day, all in the page so that changing day is instant. `days` is a list of five sf objects
# (NULL where a day could not be read). `focus` is an sf of one place: it is outlined and the map closes in on it.
nl_map <- function(base, days, day = 1L, focus = NULL, uid = "m", label = "Map of forecast flood risk") {
  if (is.null(base)) return(NULL)
  box <- base$box; fp <- ""
  if (!is.null(focus) && nrow(focus) > 0L) {
    f <- nl_metric(focus, 200); fp <- paste(nl_paths(f), collapse = ""); b <- as.numeric(sf::st_bbox(f)) / 1000
    pad <- max(b[3L] - b[1L], b[4L] - b[2L]) * 0.35; box <- c(b[1:2] - pad, b[3:4] + pad)
  }
  layer <- function(i) {
    p <- days[[i]]
    inner <- if (is.null(p) || nrow(p) == 0L) "" else {
      r <- match(tolower(p$risk_level), c("very low", "low", "medium", "high")); r[is.na(r)] <- 0L
      o <- order(r); line <- line_rows(p); d <- nl_paths(nl_metric(p, 200))
      paste(sprintf("<path class=\"%s-%s\" d=\"%s\"/>", ifelse(line[o], "l", "r"), NL_RISK_CLASS[r[o] + 1L], d[o]), collapse = "")
    }
    sprintf("<g class=\"nl-day\" data-day=\"%d\"%s>%s</g>", i, if (i == day) "" else " hidden", inner)
  }
  w <- box[3L] - box[1L]; h <- box[4L] - box[2L]
  htmltools::HTML(sprintf(
    "<svg class=\"nl-map\" viewBox=\"%.1f %.1f %.1f %.1f\" role=\"img\" aria-label=\"%s\"><defs><clipPath id=\"clip-%s\"><path d=\"%s\"/></clipPath></defs><path class=\"land\" d=\"%s\"/><g clip-path=\"url(#clip-%s)\">%s</g><path class=\"edge\" d=\"%s\"/>%s</svg>",
    box[1L] - w * 0.01, -box[4L] - h * 0.01, w * 1.02, h * 1.02, htmltools::htmlEscape(label, TRUE), uid, paste(base$d, collapse = ""), paste(base$d, collapse = ""), uid,
    paste(vapply(seq_along(days), layer, character(1)), collapse = ""), paste(base$d, collapse = ""), if (nzchar(fp)) sprintf("<path class=\"focus\" d=\"%s\"/>", fp) else ""))
}

# A small level trace: the last 24 hours, the threshold dashed. `tr` has hour and value.
nl_spark <- function(tr, threshold, name) {
  if (is.null(tr) || nrow(tr) < 2L) return(htmltools::tags$p(class = "nl-note", "No trace for the last 24 hours."))
  t <- as.numeric(tr$hour); r <- range(c(tr$value, threshold), na.rm = TRUE); if (diff(r) < 0.2) r <- mean(r) + c(-0.1, 0.1)
  x <- 4 + (t - min(t)) / max(diff(range(t)), 1) * 368; y <- function(v) 118 - (v - r[1L]) / diff(r) * 106
  htmltools::HTML(sprintf("<svg class=\"nl-spark\" viewBox=\"0 0 380 130\" role=\"img\" aria-label=\"%s\"><path class=\"thr\" d=\"M0 %.1fH380\"/><path class=\"lev\" d=\"M%s\"/><circle cx=\"%.1f\" cy=\"%.1f\" r=\"4\"/></svg>",
                          htmltools::htmlEscape(paste(name, "level over the last 24 hours"), TRUE), y(threshold), paste(sprintf("%.1f %.1f", x, y(tr$value)), collapse = "L"), x[length(x)], y(tr$value[nrow(tr)])))
}

# The large level chart for one gauge: hourly means, the threshold, the part above it shaded, and the latest reading.
nl_level_chart <- function(tr, g) {
  if (is.null(tr) || nrow(tr) < 2L) return(htmltools::tags$p(class = "nl-note", "The last 24 hours could not be drawn for this gauge."))
  tr <- tr[order(tr$hour), ]; t <- c(as.numeric(tr$hour) + 1800, as.numeric(g$last_time)); v <- c(tr$value, g$last_value)      # an hourly mean sits at the middle of its hour
  k <- order(t); k <- k[t[k] <= as.numeric(g$last_time)]; t <- t[k]; v <- v[k]
  tick <- pretty(c(v, g$threshold), 4); r <- range(tick)
  X <- function(z) 60 + (z - min(t)) / max(diff(range(t)), 1) * 730; Y <- function(z) 360 - (z - r[1L]) / diff(r) * 340
  hrs <- seq(ceiling(min(t) / 21600) * 21600, max(t), by = 21600)
  ty <- Y(g$threshold); near <- abs(Y(v[length(v)]) - ty) < 26
  gap <- function(k) min(abs(Y(v[k]) - ty)); q <- X(t); left <- gap(q < 250) >= gap(q > 610)       # the label goes at the end where the line is further from it
  htmltools::HTML(paste0(
    sprintf("<svg class=\"nl-level\" viewBox=\"0 0 860 400\" role=\"img\" aria-label=\"%s\">", htmltools::htmlEscape(sprintf("%s level over 24 hours, now %.2f m against a threshold of %.2f m", g$name, g$last_value, g$threshold), TRUE)),
    paste(sprintf("<path class=\"grid\" d=\"M60 %.1fH800\"/><text x=\"50\" y=\"%.1f\" text-anchor=\"end\">%.2f</text>", Y(tick), Y(tick) + 5, tick), collapse = ""),
    sprintf("<clipPath id=\"nl-over\"><path d=\"M60 0H800V%.1fH60Z\"/></clipPath><path class=\"over\" clip-path=\"url(#nl-over)\" d=\"M%s\"/>", ty,
            paste(c(sprintf("%.1f %.1f", X(t), Y(v)), sprintf("%.1f 360", X(max(t))), sprintf("%.1f 360", X(min(t)))), collapse = "L")),
    sprintf("<path class=\"thr\" d=\"M60 %.1fH800\"/>", ty),
    sprintf("<path class=\"lev\" d=\"M%s\"/><circle cx=\"%.1f\" cy=\"%.1f\" r=\"7\"/>", paste(sprintf("%.1f %.1f", X(t), Y(v)), collapse = "L"), X(max(t)), Y(v[length(v)])),
    sprintf("<text class=\"thr-t\" x=\"%d\" y=\"%.1f\" text-anchor=\"%s\">Threshold, %.2f m</text>", if (left) 68L else 792L, ty - 9, if (left) "start" else "end", g$threshold),
    sprintf("<text class=\"now-t\" x=\"800\" y=\"%.1f\" text-anchor=\"end\">%.2f m at %s</text>", max(22, Y(v[length(v)]) - if (near) 34 else 18), g$last_value, format(g$last_time, "%H:%M", tz = "UTC")),
    paste(sprintf("<text x=\"%.1f\" y=\"388\" text-anchor=\"middle\">%s</text>", pmin(770, pmax(90, X(hrs))), format(as.POSIXct(hrs, origin = "1970-01-01", tz = "UTC"), "%a %H:%M", tz = "UTC")), collapse = ""), "</svg>"))
}

# ---- The shell ---------------------------------------------------------------------------------------------------------------------------

new_look_tabs <- function() list(
  shiny::tabPanel("Now", tags$div(class = "nl", uiOutput("nl_now_top"), uiOutput("nl_now_table"), uiOutput("nl_now_rivers"))),
  shiny::tabPanel("Places", tags$div(class = "nl",
    tags$div(class = "nl-pick", selectInput("nl_kind", "Kind of place", NL_KINDS, selectize = FALSE, width = "260px"), selectInput("nl_place", "Place", character(), selectize = FALSE, width = "360px")),
    uiOutput("nl_place_top"), uiOutput("nl_place_time"), uiOutput("nl_place_who"), uiOutput("nl_place_months"))),
  shiny::tabPanel("Rivers and rain", tags$div(class = "nl", tags$div(class = "nl-split", tags$section(class = "nl-sec", uiOutput("nl_gauge")), tags$section(class = "nl-sec nl-tint", uiOutput("nl_gauge_list"))),
    uiOutput("nl_rain"))))

new_look_header <- function() tags$header(class = "nl nl-head",
  tags$a(href = "#main-content", class = "nl-brand", `data-view` = "Now", "Flood Intelligence Tool"),
  tags$nav(`aria-label` = "Main", lapply(NL_TABS, function(v) tags$a(href = "#", `data-view` = v, v)), tags$a(href = "#", `data-view` = "Overview", "All pages")),
  tags$div(class = "nl-find", selectizeInput("nl_find", "Find a place or gauge", NULL, width = "300px", options = list(placeholder = "Find a place or gauge", maxOptions = 30L))))

new_look_footer <- function() tags$footer(class = "nl nl-foot", uiOutput("nl_read_at", inline = TRUE),
  tags$p("This uses Environment Agency flood and river level data from the real-time data API (Beta). All content is available under the ",
         tags$a(href = "https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/", "Open Government Licence v3.0"),
         ", except where otherwise stated. Flood Guidance Statement text and risk areas are from the Met Office and the Environment Agency's Flood Forecasting Centre. ", HTML("&copy;"), " Crown copyright."))

# Switches the page between the two looks as the tab changes, and handles the day buttons and the links into a place or a gauge.
new_look_js <- function() sub("__TABS__", jsonlite::toJSON(NL_TABS), fixed = TRUE, r"---(
(function () {
  var TABS = __TABS__;
  function show(v) {
    var on = TABS.indexOf(v) > -1; document.body.classList.toggle('nl-on', on);
    document.querySelectorAll('.nl-head nav a').forEach(function (a) { if (a.getAttribute('data-view') === v) a.setAttribute('aria-current', 'page'); else a.removeAttribute('aria-current'); });
    if (on) window.scrollTo(0, 0);
  }
  function active() { var a = document.querySelector('#main_tabs li.active a, #main_tabs a.active'); return a ? a.getAttribute('data-value') : 'Now'; }
  document.addEventListener('DOMContentLoaded', function () {
    show(active());
    jQuery(document).on('shown.bs.tab', '#main_tabs a', function (e) { show(jQuery(e.target).attr('data-value')); });
  });
  document.addEventListener('click', function (e) {
    var d = e.target.closest && e.target.closest('[data-nl-day]');
    if (d) {
      var box = d.closest('.nl-mapbox'), n = d.getAttribute('data-nl-day');
      box.querySelectorAll('.nl-day').forEach(function (g) { if (g.getAttribute('data-day') === n) g.removeAttribute('hidden'); else g.setAttribute('hidden', ''); });
      box.querySelectorAll('[data-nl-day]').forEach(function (b) { b.setAttribute('aria-pressed', b === d ? 'true' : 'false'); });
      box.querySelector('.nl-dayname').textContent = d.getAttribute('data-name');
      return;
    }
    var g = e.target.closest && e.target.closest('[data-nl-go]');
    if (g) { e.preventDefault(); Shiny.setInputValue('nl_go', g.getAttribute('data-nl-go'), {priority: 'event'}); }
  });
})();
)---")

new_look_css <- function() r"---(
@font-face { font-family: 'Archivo'; src: url('fonts/archivo.woff2') format('woff2'); font-weight: 100 900; font-display: swap; }
.nl-head, .nl-foot { display: none; }
body.nl-on .app-masthead, body.nl-on .app-nav, body.nl-on .app-subnav, body.nl-on .app-footer, body.nl-on .data-as-of { display: none !important; }
body.nl-on .nl-head { display: flex; } body.nl-on .nl-foot { display: block; }
body.nl-on .app-main { max-width: none; padding: 0; }
body.nl-on .stale-banner, body.nl-on .gaps-banner { margin: 0; border-width: 0; border-left: 0; padding: 12px var(--nl-side); font-family: Archivo, Arial, sans-serif; font-size: 16px; }
body.nl-on .demo-ribbon { padding-left: var(--nl-side); padding-right: var(--nl-side); }
body.nl-on .demo-controls { margin-left: 0; margin-right: 0; padding-left: var(--nl-side); padding-right: var(--nl-side); }
:root { --nl-side: clamp(16px, 3.4vw, 48px); --nl-ink: #0B2545; --nl-bg: #FFFFFF; --nl-soft: #44566A; --nl-rule: #C9D1D9; --nl-tint: #E9EDF0; --nl-deep: #0B2545; --nl-deep2: #1B3A60; --nl-land: #24466C;
        --nl-sev: #B3151F; --nl-alert: #A84B06; --nl-over: #F3B9B4; --nl-hover: #0161BD; }
[data-theme="dark"] { --nl-ink: #EEF2F6; --nl-bg: #0A1522; --nl-soft: #B3C0CD; --nl-rule: #34475C; --nl-tint: #132334; --nl-deep: #061C38; --nl-sev: #FF8A85; --nl-alert: #FFB067; --nl-over: #6B2A2C; --nl-hover: #8CC8FF; }
body.nl-on { background: var(--nl-bg); }
.nl { font-family: Archivo, Arial, sans-serif; color: var(--nl-ink); background: var(--nl-bg); font-size: 17px; line-height: 1.5; }
.nl * { box-sizing: border-box; }
.nl p { margin: 0; font-size: inherit; max-width: none; }
.nl a { color: inherit; text-underline-offset: 4px; } .nl a:hover { color: var(--nl-hover); }
.nl :is(a, button, input, select):focus-visible { outline: 3px solid #FFDD00; outline-offset: 2px; box-shadow: none; background-color: revert-layer; }
.nl h1 { margin: 0; font-size: clamp(34px, 4vw, 58px); line-height: 1.04; font-weight: 700; letter-spacing: -.02em; color: inherit; text-wrap: balance; }
.nl h2 { margin: 0 0 6px; font-size: clamp(24px, 2.4vw, 32px); line-height: 1.12; font-weight: 700; letter-spacing: -.01em; color: inherit; }
.nl h3 { margin: 0 0 4px; font-size: 21px; line-height: 1.2; font-weight: 700; color: inherit; }
.nl .nl-note { color: var(--nl-soft); font-size: 16px; }
.nl .nl-soft { color: var(--nl-soft); } .nl .nl-lede { font-size: 21px; line-height: 1.45; max-width: 34em; }
.nl .t-sev { color: var(--nl-sev); } .nl .t-alert { color: var(--nl-alert); } .nl .t-quiet { color: var(--nl-soft); }
.nl-head { flex-wrap: wrap; align-items: center; gap: 8px 36px; padding: 14px var(--nl-side); }
.nl-head .nl-brand { font-weight: 700; font-size: 19px; text-decoration: none; }
.nl-head nav { display: flex; flex-wrap: wrap; gap: 0 28px; flex: 1 1 auto; }
.nl-head nav a { padding: 10px 0; text-decoration: none; }
.nl-head nav a[aria-current] { font-weight: 600; text-decoration: underline; text-decoration-thickness: 3px; text-underline-offset: 8px; }
.nl-find .form-group, .nl-pick .form-group { margin: 0; } .nl-find .control-label { position: absolute; width: 1px; height: 1px; overflow: hidden; clip-path: inset(50%); }
.nl-find .selectize-input, .nl-pick select.form-control { border: 0; border-bottom: 2px solid var(--nl-ink); border-radius: 0; background: var(--nl-bg) !important; color: var(--nl-ink) !important; box-shadow: none; font-family: inherit; font-size: 16px; min-height: 44px; padding: 10px 2px; }
.nl-find .selectize-input { padding-left: 12px !important; } .nl-pick select.form-control { appearance: auto; -webkit-appearance: auto; }
.nl-find .selectize-input input { color: var(--nl-ink); font-size: 16px; }
.nl-pick { display: flex; flex-wrap: wrap; gap: 12px 32px; padding: 6px var(--nl-side) 22px; border-top: 1px solid var(--nl-rule); }
.nl-pick .control-label { font-size: 15px; font-weight: 400; color: var(--nl-soft); margin: 10px 0 0; } .nl-pick select.form-control { font-weight: 600; }
.nl-sec { padding: clamp(32px, 4vw, 56px) var(--nl-side); } .nl-tint { background: var(--nl-tint); }
.nl-hero { display: flex; flex-wrap: wrap; }
.nl-hero > * { min-width: 0; flex: 1 1 460px; } .nl-hero > .nl-story { flex: 1.15 1 520px; padding: 36px var(--nl-side) 32px clamp(16px, 4vw, 56px); display: flex; flex-direction: column; gap: 22px; }
.nl-mapbox { background: var(--nl-deep); color: #FFFFFF; padding: 32px var(--nl-side); display: flex; flex-direction: column; gap: 18px; }
.nl-mapbox .nl-dayname { font-weight: 600; }
.nl-map { width: 100%; height: clamp(360px, 46vw, 640px); display: block; }
.nl-map .land { fill: var(--nl-land); } .nl-map .edge { fill: none; stroke: #0B2545; stroke-width: 1px; vector-effect: non-scaling-stroke; }
.nl-map .focus { fill: none; stroke: #FFFFFF; stroke-width: 3px; vector-effect: non-scaling-stroke; }
.nl-map .r-vlow { fill: #6F9A86; } .nl-map .r-low { fill: #F5D33B; } .nl-map .r-med { fill: #F0902B; } .nl-map .r-high { fill: #C2202A; } .nl-map .r-none { fill: none; }
.nl-map [class^="l-"] { fill: none; stroke-width: 5px; vector-effect: non-scaling-stroke; } .nl-map .l-vlow { stroke: #6F9A86; } .nl-map .l-low { stroke: #F5D33B; } .nl-map .l-med { stroke: #F0902B; } .nl-map .l-high { stroke: #C2202A; }
.nl-days { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 4px; }
.nl-days button { font: inherit; font-size: 15px; line-height: 1.35; font-weight: 600; text-align: left; border: 0; border-top: 6px solid var(--c, #8A99A8); border-radius: 0; background: var(--nl-deep2); color: #FFFFFF; padding: 10px; min-height: 64px; }
.nl-days button span { display: block; font-weight: 400; } .nl-days button[aria-pressed="true"] { background: #FFFFFF; color: #0B2545; }
.c-vlow, .c-none { --c: #6F9A86; } .c-low { --c: #F5D33B; } .c-med { --c: #F0902B; } .c-high { --c: #C2202A; } .c-na { --c: #8A99A8; }
.nl-three { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 0 12px; border-top: 2px solid var(--nl-ink); padding-top: 14px; }
.nl-three b { display: block; font-size: clamp(46px, 5vw, 68px); line-height: 1; font-weight: 700; } .nl-three span { display: block; font-weight: 600; margin-top: 8px; line-height: 1.25; }
.nl-log { display: grid; grid-template-columns: 5.6em minmax(0, 1fr); gap: 0 12px; margin: 0; }
.nl-log dt, .nl-log dd { margin: 0; padding: 11px 0; border-bottom: 1px solid var(--nl-rule); font-weight: 400; font-size: 17px; } .nl-log dt { font-weight: 600; } .nl-log :nth-last-child(-n+2) { border-bottom: 0; }
.nl-scroll { overflow-x: auto; margin-top: 18px; }
.nl table { width: 100%; border-collapse: separate; border-spacing: 0; font-size: 17px; color: inherit; }
.nl th, .nl td { border-bottom: 1px solid var(--nl-rule); text-align: left; padding: 13px 12px 13px 0; vertical-align: middle; } .nl tbody th { font-weight: 600; }
.nl thead th { border-bottom: 2px solid var(--nl-ink); font-weight: 600; font-size: 15px; vertical-align: bottom; }
.nl td.risk { padding: 2px 3px 2px 0; border-bottom: 0; } .nl-chip { display: block; padding: 13px 12px; font-weight: 600; font-size: 15px; color: #0B2545; }
.nl-chip.vlow, .nl-chip.none { background: #DCEBDD; } .nl-chip.low { background: #F5D33B; } .nl-chip.med { background: #F0902B; } .nl-chip.high { background: #C2202A; color: #FFFFFF; } .nl-chip.na { background: var(--nl-tint); color: var(--nl-soft); font-weight: 400; }
.nl-wide { min-width: 860px; }
.nl-rivers { display: grid; grid-template-columns: repeat(auto-fit, minmax(270px, 1fr)); gap: 32px 40px; margin-top: 18px; } .nl-rivers a { text-decoration: none; display: block; } .nl-rivers strong { font-size: 19px; }
.nl svg text { font-size: 15px; fill: var(--nl-soft); font-family: inherit; } .nl .thr { fill: none; stroke: var(--nl-sev); stroke-width: 1.8; stroke-dasharray: 6 5; } .nl .lev { fill: none; stroke: var(--nl-ink); stroke-width: 3.2; stroke-linejoin: round; stroke-linecap: round; }
.nl svg circle { fill: var(--nl-ink); } .nl .grid { stroke: var(--nl-rule); stroke-width: 1; } .nl .over { fill: var(--nl-over); } .nl svg .thr-t, .nl svg .now-t { paint-order: stroke; stroke: var(--nl-bg); stroke-width: 6px; stroke-linejoin: round; }
.nl svg .thr-t { fill: var(--nl-sev); font-weight: 600; font-size: 16px; } .nl svg .now-t { fill: var(--nl-ink); font-weight: 700; font-size: 21px; }
.nl small { display: block; font-size: 14px; font-weight: 400; color: var(--nl-soft); } .nl tr.on small { color: #D5DEE8 !important; }
.nl-spark { width: 100%; display: block; margin-top: 10px; } .nl-level { width: 100%; min-width: 620px; display: block; }
.nl-split { display: flex; flex-wrap: wrap; border-top: 1px solid var(--nl-rule); } .nl-split > * { min-width: 0; } .nl-split > :first-child { flex: 2 1 600px; } .nl-split > :last-child { flex: 1 1 360px; }
.nl-split tr.on > * { background: var(--nl-deep); color: #FFFFFF; } .nl-split td, .nl-split th { padding-left: 10px; }
.nl-placehero { background: var(--nl-deep); color: #FFFFFF; } .nl-placehero .nl-say { flex: 1.5 1 520px; padding: 56px var(--nl-side); display: flex; flex-direction: column; justify-content: center; gap: 20px; } .nl-placehero .nl-say p + p { color: #D5DEE8; } .nl-placehero .nl-mapbox { flex: 1 1 380px; padding-top: 24px; padding-bottom: 24px; } .nl-placehero .nl-map { height: 380px; }
.nl-time { min-width: 860px; display: grid; grid-template-columns: 230px minmax(0, 1fr); row-gap: 10px; align-items: center; position: relative; } .nl-time .lab { font-weight: 600; padding-right: 14px; line-height: 1.25; }
.nl-seven { display: grid; grid-template-columns: repeat(7, minmax(0, 1fr)); font-size: 15px; font-weight: 600; } .nl-seven .nl-chip { padding: 17px 12px; }
.nl-track { position: relative; height: 40px; background: var(--nl-tint); } .nl-track i { position: absolute; top: 0; bottom: 0; min-width: 4px; font-style: normal; font-size: 15px; font-weight: 600; line-height: 40px; padding-left: 8px; overflow: hidden; white-space: nowrap; color: #0B2545; }
.nl-track .v1 { background: #8E0F1A; color: #FFFFFF; } .nl-track .v2 { background: #E8604A; } .nl-track .v3 { background: #F0902B; } .nl-track u { position: absolute; top: -5px; bottom: -5px; border-left: 2px solid var(--nl-ink); }
.nl-two { display: flex; flex-wrap: wrap; gap: 48px 72px; } .nl-two > * { flex: 1 1 420px; min-width: 0; } .nl-big { font-size: clamp(52px, 6vw, 80px) !important; line-height: 1; font-weight: 700; letter-spacing: -.03em; margin-top: 14px !important; }
.nl-bar { display: flex; margin: 20px 0 12px; font-weight: 600; } .nl-bar span { padding: 14px; min-width: 0; overflow-wrap: anywhere; line-height: 1.25; } .nl-bar .in { background: var(--nl-deep); color: #FFFFFF; } .nl-bar .out { background: #C9D1D9; color: #0B2545; }
.nl-months { display: grid; grid-template-columns: repeat(12, minmax(0, 1fr)); gap: 8px; align-items: end; margin-top: 22px; text-align: center; font-size: 15px; } .nl-months i { display: block; background: var(--nl-ink); margin: 4px 0 8px; } .nl-months .now i { background: var(--nl-hover); } .nl-months b { font-weight: 600; }
.nl-rainrow { display: grid; grid-template-columns: minmax(130px, 260px) minmax(0, 1fr); gap: 4px 16px; align-items: center; padding: 7px 0; } .nl-rainrow i { display: flex; align-items: center; height: 30px; background: #3E8FCC; } .nl-rainrow div { display: flex; align-items: center; gap: 10px; } .nl-rainrow b { white-space: nowrap; }
.nl-foot { background: var(--nl-deep); color: #FFFFFF; padding: 24px var(--nl-side); font-size: 15px; } .nl-foot .nl-read { display: flex; flex-wrap: wrap; gap: 6px 36px; font-weight: 600; margin-bottom: 12px; } .nl-foot a, .nl-foot a:hover { color: #FFFFFF; } .nl-foot p { max-width: 80em; color: #D5DEE8; }
@media (max-width: 640px) {
  .nl .nl-lede { font-size: 18px; } .nl-head nav { gap: 0 20px; } .nl-find, .nl-find .shiny-input-container { width: 100% !important; } .nl-hero > .nl-story { order: -1; padding: 18px var(--nl-side) 26px; }
  .nl-days button { padding: 8px 6px; font-size: 13px; } .nl-map { height: 380px; } .nl-months { gap: 3px; font-size: 13px; } .nl-three span { font-size: 15px; } .nl-pick .shiny-input-container { width: 100% !important; }
  .nl-bar { flex-direction: column; }
  .nl-time { min-width: 0; grid-template-columns: minmax(0, 1fr); row-gap: 6px; } .nl-time > span:empty { display: none; } .nl-time .lab { margin-top: 6px; } .nl-seven { font-size: 12px; } .nl-seven .nl-chip { padding: 12px 3px; font-size: 12px; } .nl-track { height: 30px; } .nl-track i { line-height: 30px; font-size: 13px; }
  .nl-forums { min-width: 0; } .nl-forums, .nl-forums tbody { display: block; } .nl-forums tr { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); padding-bottom: 12px; } .nl-forums thead { display: block; } .nl-forums thead tr { padding: 0; } .nl-forums thead th:nth-child(-n+2) { display: none; }
  .nl-forums tbody th { grid-column: span 3; border: 0; } .nl-forums tbody td:nth-child(2) { grid-column: span 2; border: 0; } .nl-forums .nl-chip { padding: 9px 5px; font-size: 13px; height: 100%; }
}
)---"

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `app` holds what app_server.R already has: current_statement, inforce, situation and data_version (reactives) and read_at (a function of a feed's name).
new_look_server <- function(input, output, session, app) {
  quiet <- function(expr) tryCatch(expr, error = function(e) NULL)
  tbl <- function(expr) quiet(as.data.table(expr))
  DAY <- 1:5

  lrf_shapes <- reactive({ app$data_version(); quiet(fetch_lrf_shapes()) })
  base_map   <- reactive(quiet(nl_base(lrf_shapes())))
  sid        <- reactive({ s <- app$current_statement(); if (is.null(s)) NULL else as.integer(s$statement_id) })
  # The five days: day 1 is the day of issue.
  dates      <- reactive({ s <- app$current_statement(); if (is.null(s)) rep(as.Date(NA), 5L) else as.Date(as_utc(s$issued_at)) + 0:4 })
  day_polys  <- reactive({ app$data_version(); id <- sid(); lapply(DAY, function(d) if (is.null(id)) NULL else quiet(fetch_risk_polygons(id, d))) })
  day_ranks  <- reactive(vapply(day_polys(), nl_poly_rank, integer(1)))
  day_areas_raw <- reactive({ app$data_version(); id <- sid(); lapply(DAY, function(d) if (is.null(id)) NULL else tbl(fetch_ea_areas_for_statement(id, d))) })
  # The target area table is written after the polygons. When the statement has risk polygons and the table has no row for any day, it has not been written: not known.
  day_areas  <- reactive({ a <- day_areas_raw(); r <- day_ranks(); if (sum(vapply(a, NROW, integer(1))) == 0L && any(r > 1L, na.rm = TRUE)) rep(list(NULL), 5L) else a })
  worst_day  <- reactive({ r <- day_ranks(); if (all(is.na(r))) 1L else which.max(ifelse(is.na(r), -1L, r)) })

  # ---- places: for each kind, the places and the target areas in them, in the forum columns so that one set of functions serves all four
  links_of <- function(kind) {
    app$data_version()
    x <- switch(kind,
      lrf   = tbl(fetch_lrf_links()),
      ctyua = { l <- tbl(fetch_ctyua_links()); if (is.null(l)) NULL else setnames(l, c("ctyua_id", "ctyua_name"), c("lrf_id", "lrf_name")) },
      const = { l <- tbl(fetch_area_constituency_links()); if (is.null(l)) NULL else l[, .(ea_area_code, lrf_id = constituency_id, lrf_name = constituency_name, intersection_pct = share_of_area_in_constituency)] },
      ea    = { l <- tbl(fetch_area_owners()); if (is.null(l)) NULL else l[!is.na(ea_area) & nzchar(ea_area), .(ea_area_code = area_id, lrf_id = ea_area, lrf_name = ea_area, intersection_pct = 1)] })
    x
  }
  links <- lapply(stats::setNames(nm = unname(NL_KINDS)), function(k) reactive(links_of(k)))
  places_of <- function(kind) {
    l <- links[[kind]](); if (is.null(l) || nrow(l) == 0L) return(NULL)
    p <- unique(as.data.frame(l)[, c("lrf_id", "lrf_name")]); p <- p[!is.na(p$lrf_id) & !is.na(p$lrf_name), , drop = FALSE]; names(p) <- c("lrf_id", "name")
    p$name <- if (kind == "lrf") nl_short_name(p$name) else as.character(p$name); p$lrf_id <- as.character(p$lrf_id)
    p[!duplicated(p$lrf_id), , drop = FALSE][order(p$name[!duplicated(p$lrf_id)]), , drop = FALSE]
  }
  # Every forum with what is in force and its risk on each day, the most serious first. NULL when the forums could not be read.
  forums <- reactive({
    p <- places_of("lrf"); if (is.null(p)) return(NULL)
    r <- lrf_rollup(app$inforce(), NULL, links$lrf(), p)
    for (d in DAY) r[[paste0("d", d)]] <- nl_place_ranks(day_areas()[[d]], links$lrf(), r$lrf_id)
    m <- as.matrix(r[paste0("d", DAY)]); m[is.na(m)] <- -1L
    r[order(-ifelse(is.na(r$severe), 0L, r$severe), -apply(m, 1L, max), -rowSums(m), -ifelse(is.na(r$warnings), 0L, r$warnings), -ifelse(is.na(r$alerts), 0L, r$alerts), r$name), , drop = FALSE]
  })

  day_buttons <- function(ranks, on) tags$div(class = "nl-days", role = "group", `aria-label` = "Forecast day", lapply(DAY, function(i) {
    r <- ranks[i]; dt <- dates()[i]
    tags$button(type = "button", class = paste0("c-", if (is.na(r)) "na" else NL_RISK_CLASS[r + 1L]), `data-nl-day` = i, `data-name` = if (is.na(dt)) "" else sub(" 0", " ", format(dt, "%A %d %B")),
                `aria-pressed` = if (i == on) "true" else "false", if (is.na(dt)) paste("Day", i) else sub(" 0", " ", format(dt, "%a %d")), tags$span(if (is.na(r)) "Not read" else NL_RISK_WORD[r + 1L]))
  }))
  map_box <- function(ranks, focus = NULL, uid, label) {
    on <- worst_day(); dt <- dates()[on]
    if (!is.null(focus)) { r <- ranks; on <- if (all(is.na(r))) on else which.max(ifelse(is.na(r), -1L, r)); dt <- dates()[on] }
    svg <- quiet(nl_map(base_map(), day_polys(), on, focus, uid, label))
    tags$div(class = "nl-mapbox", tags$p("Forecast flood risk, ", tags$span(class = "nl-dayname", `aria-live` = "polite", if (is.na(dt)) "" else sub(" 0", " ", format(dt, "%A %d %B")))),
             if (is.null(svg)) tags$p("The map could not be drawn: the forum boundaries or the forecast could not be read.") else svg, day_buttons(ranks, on))
  }
  clock <- function(t, days = FALSE) format(as.POSIXct(t, tz = "UTC"), if (days) "%a %H:%M" else "%H:%M", tz = "UTC")

  # ---- Now --------------------------------------------------------------------------------------------------------------------------------
  output$nl_now_top <- renderUI({
    s <- app$current_statement(); r <- day_ranks(); fo <- forums(); w <- worst_day(); f <- app$inforce()
    at <- if (is.null(fo) || all(is.na(r)) || max(r, na.rm = TRUE) < 2L) NULL else fo$name[!is.na(fo[[paste0("d", w)]]) & fo[[paste0("d", w)]] == r[w]]
    ch <- nl_changes(s, if (is.null(sid())) NULL else quiet(fetch_changes(sid())), quiet(fetch_rfg_updates()), f)
    n <- if (is.null(f)) rep(NA_integer_, 3L) else vapply(1:3, function(l) length(unique(f$flood_area_id[f$severity_level == l])), integer(1))
    big <- function(v, one, tone) tags$div(tags$b(class = if (is.na(v) || v == 0L) "t-quiet" else tone, if (is.na(v)) "-" else nl_num(v)), tags$span(if (is.na(v)) paste0(one, "s, not read") else nl_plural(v, one)))
    hit <- if (is.null(fo) || anyNA(fo$severe)) NA_integer_ else sum(fo$severe + fo$warnings + fo$alerts > 0L)
    read <- app$read_at("inforce")
    tags$section(class = "nl-hero",
      map_box(r, NULL, "now", "Map of England shaded by forecast flood risk for the chosen day"),
      tags$div(class = "nl-story",
        tags$p(class = "nl-soft", if (is.null(s)) "The latest Flood Guidance Statement could not be read." else sprintf("Flood Guidance Statement %s, issued %s.", s$statement_id, fmt_statement_time(s$issued_at))),
        tags$h1(nl_headline(r, dates(), at, if (is.null(fo)) NA else nrow(fo))),
        if (!is.null(s) && !is.na(s$headline) && nzchar(s$headline)) tags$p(class = "nl-lede", s$headline),
        tags$div(tags$div(class = "nl-three", big(n[1L], "severe flood warning", "t-sev"), big(n[2L], "flood warning", "t-sev"), big(n[3L], "flood alert", "t-alert")),
          tags$p(class = "nl-note", style = "margin-top:14px", if (is.null(f)) "The warnings in force could not be read. Something may be in force." else
            paste0("In force", if (is.null(read)) "" else sprintf(" when read at %s UTC", clock(read)), if (is.na(hit) || is.null(fo)) "" else if (sum(n) == 0L) "" else sprintf(", across %d of %d forums", hit, nrow(fo)), "."))),
        tags$div(tags$h3("What changed in the last 24 hours"),
          if (nrow(ch$rows) > 0L) tags$dl(class = "nl-log", lapply(seq_len(nrow(ch$rows)), function(i) tagList(tags$dt(clock(ch$rows$at[i], as.Date(ch$rows$at[i]) != Sys.Date())), tags$dd(ch$rows$text[i])))),
          if (nrow(ch$rows) == 0L && length(ch$unread) == 0L) tags$p("Nothing has changed."),
          if (ch$more > 0L) tags$p(class = "nl-note", sprintf("And %d earlier.", ch$more)),
          if (length(ch$unread) > 0L) tags$p(class = "nl-note", sprintf("Not read: %s.", nl_list(ch$unread))))))
  })

  output$nl_now_table <- renderUI({
    fo <- forums()
    if (is.null(fo)) return(tags$section(class = "nl-sec", tags$h2("The forums"), tags$p("The Local Resilience Forums could not be read, or job 41 has not run.")))
    risk <- as.matrix(fo[paste0("d", DAY)]); known <- !all(is.na(risk)); med <- if (known) sum(apply(risk, 1L, function(v) any(v >= 3L, na.rm = TRUE))) else NA
    title <- if (!known) "The forums, with no forecast" else if (med == 0L) "No forum reaches Medium risk" else sprintf("%d of %d forums %s Medium risk or above", med, nrow(fo), if (med == 1L) "reaches" else "reach")
    chip <- function(v) tags$td(class = "risk", tags$span(class = paste("nl-chip", if (is.na(v)) "na" else NL_RISK_CLASS[v + 1L]), if (is.na(v)) "Not read" else NL_RISK_WORD[v + 1L]))
    tags$section(class = "nl-sec", tags$h2(title), tags$p(class = "nl-soft", "Highest forecast risk over the target areas in each Local Resilience Forum. Choose a forum for its page."),
      tags$div(class = "nl-scroll", tags$table(class = "nl-wide nl-forums",
        tags$thead(tags$tr(tags$th(scope = "col", style = "width:20%", "Forum"), tags$th(scope = "col", style = "width:22%", "In force now"),
                           lapply(DAY, function(i) tags$th(scope = "col", if (is.na(dates()[i])) paste("Day", i) else sub(" 0", " ", format(dates()[i], "%a %d")))))),
        tags$tbody(lapply(seq_len(nrow(fo)), function(i) {
          t <- inforce_words(fo$severe[i], fo$warnings[i], fo$alerts[i])
          tags$tr(tags$th(scope = "row", tags$a(href = "#", `data-nl-go` = paste0("lrf|", fo$lrf_id[i]), fo$name[i])),
                  tags$td(class = if (t %in% c("", "Not available")) "t-quiet" else if (fo$severe[i] + fo$warnings[i] > 0L) "t-sev" else "t-alert", if (nzchar(t)) t else "Nothing in force"),
                  lapply(DAY, function(d) chip(fo[[paste0("d", d)]][i])))
        })))))
  })

  # ---- Rivers ------------------------------------------------------------------------------------------------------------------------------
  board  <- reactive({ invalidateLater(120000, session); app$data_version(); tbl(fetch_threshold_board()) })
  gauges <- reactive(nl_gauges(board()))
  traces <- reactive({ g <- gauges(); if (is.null(g) || nrow(g) == 0L) return(list()); d <- tbl(fetch_level_traces(utils::head(g$measure_uri, 300L))); if (is.null(d) || nrow(d) == 0L) list() else split(d, d$measure_uri) })
  no_board <- "The river levels could not be read, so their state is unknown."

  output$nl_now_rivers <- renderUI({
    g <- gauges()
    tags$section(class = "nl-sec", style = "padding-top:0", tags$h2("Rivers closest to a threshold"),
      if (is.null(g)) tags$p(no_board) else if (nrow(g) == 0L) tags$p("No gauge with a threshold has a recent reading.") else tagList(
        tags$div(class = "nl-rivers", lapply(seq_len(min(3L, nrow(g))), function(i) tags$a(href = "#", `data-nl-go` = paste0("gauge|", g$measure_uri[i]), tags$strong(g$name[i]), nl_station(g$name[i], g$gauge[i]),
          tags$p(class = paste0("t-", nl_gauge_tone(g$headroom[i], g$rate[i])), style = "font-weight:600", paste0(nl_headroom_text(g$headroom[i]), ", ", nl_rate_text(g$rate[i]))),
          nl_spark(traces()[[g$measure_uri[i]]], g$threshold[i], g$name[i])))),
        tags$p(class = "nl-note", style = "margin-top:14px", "Last 24 hours. The dashed line is the warning threshold.")))
  })

  picked_gauge <- reactiveVal(NULL)
  gauge <- reactive({ g <- gauges(); if (is.null(g) || nrow(g) == 0L) return(NULL); k <- match(picked_gauge() %||% "", g$measure_uri); as.list(g[if (is.na(k)) 1L else k, , drop = FALSE]) })
  output$nl_gauge <- renderUI({
    g <- gauge(); if (is.null(g)) return(tagList(tags$h1("Rivers"), tags$p(class = "nl-lede", if (is.null(gauges())) no_board else "No gauge with a threshold has a recent reading.")))
    age <- round(as.numeric(difftime(Sys.time(), g$last_time, units = "mins"))); f <- app$inforce(); r <- nl_rate_text(g$rate)
    here <- if (is.null(f)) INFORCE_UNKNOWN else { k <- which(f$flood_area_id == g$area_id & f$severity_level %in% 1:3); if (length(k) == 0L) "Nothing is in force for the target area it is linked to." else sprintf("%s in force for the target area it is linked to.", IN_FORCE_LABELS[[as.character(min(f$severity_level[k]))]]) }
    tagList(tags$h1(sprintf("%s is %s its threshold", g$name, nl_headroom_text(g$headroom))),
      tags$p(class = "nl-lede", style = "margin:14px 0 26px", sprintf("It stands at %.2f m and is %s. %s", g$last_value, if (is.na(g$rate)) "reading too late to give a rate" else r, here)),
      tags$h3("Level, metres"), tags$div(class = "nl-scroll", nl_level_chart(traces()[[g$measure_uri]], g)),
      tags$p(class = "nl-note", style = "margin-top:16px", sprintf("%s. The last reading is %d %s old. The rate uses the time between readings, so a late gauge does not look steady. The line joins hourly means, so a short peak can be higher than it shows. All times UTC.",
                                       if (is.na(g$gauge) || !nzchar(g$gauge)) "Gauge name not held" else g$gauge, age, nl_plural(age, "minute"))),
      tags$p(style = "margin-top:14px", tags$a(href = "#", `data-view` = "River and Tidal Levels", "See every gauge, with filters")))
  })
  output$nl_gauge_list <- renderUI({
    g <- gauges(); if (is.null(g)) return(tags$p(no_board)); quietg <- nl_silent_gauges(board()); cur <- gauge()$measure_uri; top <- utils::head(g, 12L)
    tagList(tags$h2("Closest to a threshold"), tags$p(class = "nl-soft", sprintf("%d of %d gauges have a recent reading.", nrow(g), length(unique(board()$measure_uri)))),
      if (nrow(g) > 0L) tags$div(class = "nl-scroll", tags$table(tags$thead(tags$tr(tags$th(scope = "col", "River"), tags$th(scope = "col", "Threshold"), tags$th(scope = "col", "An hour"))),
        tags$tbody(lapply(seq_len(nrow(top)), function(i) tags$tr(class = if (identical(top$measure_uri[i], cur)) "on",
          tags$th(scope = "row", tags$a(href = "#", `data-nl-go` = paste0("gauge|", top$measure_uri[i]), top$name[i]), nl_station(top$name[i], top$gauge[i])), tags$td(sub("\u00a0m ", " ", nl_headroom_text(top$headroom[i]))),
          tags$td(if (is.na(top$rate[i])) "Not known" else if (abs(top$rate[i]) <= 0.01) "Steady" else sprintf("%+.2f m", top$rate[i]))))))),
      if (length(quietg) > 0L) tagList(tags$h3(style = "margin-top:28px", "No recent reading"),
        tags$p(class = "nl-soft", sprintf("%s%s last reported more than three hours ago. The level there is unknown, not safe.", nl_list(utils::head(quietg, 8L)), if (length(quietg) > 8L) sprintf(", and %d more,", length(quietg) - 8L) else ""))))
  })
  output$nl_rain <- renderUI({
    app$data_version(); r <- quiet(rain_prepare(as.data.table(fetch_rain_gauges(RAIN_MAX_READING))))
    x <- if (is.null(r)) NULL else { ok <- !r$stale & !rain_suspect(r, "mm_24h") & !is.na(r$mm_24h); utils::head(r[ok][order(-mm_24h)], 8L) }
    wet <- !is.null(x) && nrow(x) > 0L && x$mm_24h[1L] > 0
    tags$section(class = "nl-sec", style = "border-top:1px solid var(--nl-rule)",
      tags$h2(if (is.null(x)) "Rain" else if (!wet) "No rain at the gauges in the last 24 hours" else sprintf("%s has had the most rain: %.1f mm in 24 hours", x$station[1L], x$mm_24h[1L])),
      if (is.null(x)) tags$p("The rain gauges could not be read.") else if (nrow(x) == 0L) tags$p("No gauge has a usable total for the last 24 hours.") else if (wet) tagList(
        tags$div(style = "margin-top:14px", lapply(seq_len(nrow(x)), function(i) tags$div(class = "nl-rainrow", tags$span(x$station[i]), tags$div(tags$i(style = sprintf("width:%.1f%%", 82 * x$mm_24h[i] / x$mm_24h[1L])), tags$b(sprintf("%.1f mm", x$mm_24h[i])))))),
        tags$p(class = "nl-note", style = "margin-top:12px", "The eight wettest gauges with a recent reading. Gauges with readings too large to believe are left out.")),
      tags$p(style = "margin-top:14px", tags$a(href = "#", `data-view` = "Rain gauges", "See every rain gauge on a map")))
  })

  # ---- Places ------------------------------------------------------------------------------------------------------------------------------
  sel <- reactiveVal(list(kind = "lrf", id = NULL))
  place <- reactive({
    k <- sel()$kind; p <- places_of(k); if (is.null(p)) return(NULL)
    id <- sel()$id; if (is.null(id) || !(id %in% p$lrf_id)) id <- if (k == "lrf") forums()$lrf_id[1L] else p$lrf_id[1L]     # none chosen: the most serious forum, else the first by name
    l <- as.data.frame(links[[k]]()); min_pct <- get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)
    list(kind = k, id = id, name = p$name[p$lrf_id == id], codes = unique(l$ea_area_code[l$lrf_id == id & (is.na(l$intersection_pct) | l$intersection_pct >= min_pct)]), all = p)
  })
  observe({ p <- place(); req(!is.null(p)); updateSelectInput(session, "nl_place", choices = stats::setNames(p$all$lrf_id, p$all$name), selected = p$id) })
  observeEvent(input$nl_kind, { if (!identical(input$nl_kind, sel()$kind) && input$nl_kind %in% NL_KINDS) sel(list(kind = input$nl_kind, id = NULL)) }, ignoreInit = TRUE)
  observeEvent(input$nl_place, { p <- place(); if (!is.null(p) && input$nl_place %in% p$all$lrf_id && !identical(input$nl_place, p$id)) sel(list(kind = p$kind, id = input$nl_place)) }, ignoreInit = TRUE)
  go <- function(target) {
    kind <- sub("\\|.*$", "", target); id <- sub("^[^|]*\\|", "", target)
    if (identical(kind, "gauge")) { picked_gauge(id); updateTabsetPanel(session, "main_tabs", selected = "Rivers and rain") }
    else if (kind %in% NL_KINDS) { sel(list(kind = kind, id = id)); updateSelectInput(session, "nl_kind", selected = kind); updateTabsetPanel(session, "main_tabs", selected = "Places") }
  }
  observeEvent(input$nl_go, go(as.character(input$nl_go)))
  observeEvent(input$nl_find, { if (nzchar(input$nl_find %||% "")) { go(input$nl_find); updateSelectizeInput(session, "nl_find", selected = "") } }, ignoreInit = TRUE)
  found <- FALSE
  observe({
    req(input$main_tabs %in% NL_TABS, !found)
    p <- unlist(lapply(names(NL_KINDS), function(k) { x <- places_of(NL_KINDS[[k]]); if (is.null(x)) NULL else stats::setNames(paste0(NL_KINDS[[k]], "|", x$lrf_id), sprintf("%s (%s)", x$name, if (k == "EA area") k else tolower(sub("Local Resilience Forum", "forum", k)))) }))
    g <- isolate(gauges()); if (!is.null(g) && nrow(g) > 0L) p <- c(p, stats::setNames(paste0("gauge|", g$measure_uri), sprintf("%s (gauge%s)", g$name, ifelse(is.na(g$gauge), "", paste0(", ", g$gauge)))))
    req(length(p) > 0L); found <<- TRUE
    updateSelectizeInput(session, "nl_find", choices = c(stats::setNames("", ""), p), selected = "", server = TRUE)
  })

  place_shape <- reactive({
    p <- place(); if (is.null(p)) return(NULL)
    switch(p$kind, lrf = { s <- lrf_shapes(); if (is.null(s)) NULL else s[s$lrf_id == p$id, ] }, ctyua = { s <- quiet(fetch_ctyua_shapes()); if (is.null(s)) NULL else s[s$ctyua_id == p$id, ] },
           const = quiet(fetch_constituency_shape(p$id)), NULL)
  })
  place_ranks <- reactive({ p <- place(); if (is.null(p)) rep(NA_integer_, 5L) else vapply(DAY, function(d) nl_place_ranks(day_areas()[[d]], links[[p$kind]](), p$id), integer(1)) })
  place_inforce <- reactive({ p <- place(); f <- app$inforce(); if (is.null(p) || is.null(f)) NULL else as.data.frame(f)[f$flood_area_id %in% p$codes & f$severity_level %in% 1:3, , drop = FALSE] })
  place_eps <- reactive({ p <- place(); app$data_version(); if (is.null(p)) NULL else if (length(p$codes) == 0L) data.table(ea_area_code = character(), start_time = character()) else { e <- tbl(fetch_episodes_for_areas(p$codes)); if (is.null(e)) NULL else e } })
  exposure <- reactive({ app$data_version(); tbl(fetch_area_exposure()) })

  output$nl_place_top <- renderUI({
    p <- place(); if (is.null(p)) return(tags$section(class = "nl-sec", tags$h1("Places"), tags$p(class = "nl-lede", "These places could not be read. Choose another kind, or try again shortly.")))
    f <- place_inforce(); n <- if (is.null(f)) rep(NA_integer_, 3L) else vapply(1:3, function(l) length(unique(f$flood_area_id[f$severity_level == l])), integer(1)); read <- app$read_at("inforce")
    tags$section(class = "nl-hero nl-placehero",
      tags$div(class = "nl-say", tags$h1(p$name), tags$p(class = "nl-lede", nl_inforce_sentence(n), " ", nl_forecast_sentence(place_ranks(), dates())),
        tags$p(sprintf("%s, with %s target %s.%s", names(NL_KINDS)[NL_KINDS == p$kind], nl_num(length(p$codes)), nl_plural(length(p$codes), "area"), if (is.null(read) || is.null(f)) "" else sprintf(" Warnings read at %s UTC.", clock(read))))),
      map_box(place_ranks(), place_shape(), "place", sprintf("Map of forecast flood risk around %s", p$name)))
  })

  output$nl_place_time <- renderUI({
    p <- place(); req(!is.null(p)); now <- Sys.time(); d0 <- as.Date(now) - 2L; from <- as.POSIXct(format(d0), tz = "UTC"); to <- from + 7 * 86400; days <- d0 + 0:6
    ex <- exposure(); nm <- if (is.null(ex)) NULL else stats::setNames(as.character(ex$area_name), ex$area_id); tl <- nl_timeline(nl_add_live(place_eps(), place_inforce()), nm, from, to, now); at <- 100 * as.numeric(difftime(now, from, units = "secs")) / (7 * 86400)
    mark <- tags$u(style = sprintf("left:%.2f%%", at)); r <- place_ranks()[match(days, dates())]
    tags$section(class = "nl-sec", tags$h2("What has happened, and what comes next"),
      if (is.null(place_eps())) tags$p("The alerts and warnings of the last days could not be read, so only the forecast is shown.") else if (nrow(tl$rows) == 0L) tags$p(class = "nl-soft", "No alert or warning has been in force here in this window."),
      tags$div(class = "nl-scroll", tags$div(class = "nl-time",
        tags$span(), tags$div(class = "nl-seven", lapply(seq_along(days), function(i) tags$span(if (days[i] == as.Date(now)) "Today" else sub(" 0", " ", format(days[i], "%a %d"))))),
        lapply(unique(tl$rows$code), function(cd) { x <- tl$rows[tl$rows$code == cd, , drop = FALSE]
          tagList(tags$span(class = "lab", HTML(area_report_link(cd, htmltools::htmlEscape(x$name[1L])))), tags$div(class = "nl-track", lapply(seq_len(nrow(x)), function(i) tags$i(class = paste0("v", x$level[i]), style = sprintf("left:%.2f%%;width:%.2f%%", 100 * x$x0[i], 100 * (x$x1[i] - x$x0[i])),
            title = paste(c("Reached severe", "Flood warning", "Flood alert")[x$level[i]], "from", clock(x$start[i], TRUE)), if (x$x1[i] - x$x0[i] > 0.09) c("Severe", "Warning", "Alert")[x$level[i]])), mark)) }),
        tags$span(class = "lab", "Forecast risk"), tags$div(class = "nl-seven", lapply(seq_along(days), function(i) if (days[i] < min(dates(), na.rm = TRUE) || !(days[i] %in% dates())) tags$span() else tags$span(class = paste("nl-chip", if (is.na(r[i])) "na" else NL_RISK_CLASS[r[i] + 1L]), if (is.na(r[i])) "Not read" else NL_RISK_WORD[r[i] + 1L]))))),
      tags$p(class = "nl-note", style = "margin-top:14px", if (tl$more > 0L) sprintf("And %d more target %s. ", tl$more, nl_plural(tl$more, "area")), sprintf("The line marks now, %s UTC. A bar is marked severe for its whole length if it reached a severe flood warning at any time.", clock(now))))
  })

  output$nl_place_who <- renderUI({
    p <- place(); req(!is.null(p)); f <- place_inforce()
    who <- if (p$kind == "const") {
      cx <- tbl(fetch_constituency_exposure()); c <- if (is.null(cx)) NULL else cx[constituency_code == p$id]
      if (is.null(c) || nrow(c) != 1L || is.na(c$people_rs_high_medium)) NULL else list(n = c$people_rs_high_medium, text = "people live in a High or Medium band for rivers and the sea.",
        inside = c$people_rs_high_medium - c$people_high_medium_not_in_warning_area, outside = c$people_high_medium_not_in_warning_area, a = "in a flood warning area", b = "in none")
    } else {
      ex <- exposure(); e <- if (is.null(ex)) NULL else quiet(lrf_exposure(ex, links[[p$kind]](), p$all[p$all$lrf_id == p$id, ]))
      if (is.null(e) || nrow(e) != 1L) NULL else list(n = e$hm_warning, text = "people in its flood warning areas live in a High or Medium band for rivers and the sea.",
        inside = e$hm_warning, outside = max(0, e$people_warning - e$hm_warning), a = "High or Medium", b = "in a lower band or none")
    }
    codes <- if (is.null(f)) NULL else unique(as.character(f$flood_area_id)); st <- if (length(codes) == 0L) NULL else tryCatch(as.data.table(fetch_sites_in_areas(codes)), error = function(e) e)
    x <- if (is.null(st) || inherits(st, "error")) NULL else sites_at_risk(f, NULL, st)
    share <- if (is.null(who) || who$inside + who$outside <= 0) NA else 100 * who$inside / (who$inside + who$outside)
    tags$section(class = "nl-sec", style = "padding-top:0", tags$div(class = "nl-two",
      tags$div(tags$h2("Who is exposed"), if (is.null(who)) tags$p("The exposure figures could not be read.") else tagList(tags$p(class = "nl-big", nl_people(who$n)), tags$p(style = "font-size:19px;margin-top:8px", who$text),
        if (!is.na(share)) tags$div(class = "nl-bar", tags$span(class = "in", style = sprintf("flex:%.1f 1 0", max(share, 12)), paste(nl_people(who$inside), who$a)), tags$span(class = "out", style = sprintf("flex:%.1f 1 0", max(100 - share, 12)), paste(nl_people(who$outside), who$b))),
        tags$p(class = "nl-note", "This is who lives there, not a forecast of who will flood. People are Census 2021 output area totals shared among addresses, so small counts are estimates."))),
      tags$div(tags$h2("Critical sites under a warning or alert"),
        if (is.null(f)) tags$p("The warnings in force could not be read, so this page cannot say which sites are under one.") else if (length(codes) == 0L) tags$p("Nothing is in force here, so no site is under a warning.") else if (inherits(st, "error")) tags$p("The critical sites could not be read.") else if (nrow(x) == 0L) tags$p("No critical site is held for the target areas in force here.") else tagList(
          tags$div(class = "nl-scroll", tags$table(tags$thead(tags$tr(tags$th(scope = "col", "Site"), tags$th(scope = "col", "Type"), tags$th(scope = "col", "Level"))),
            tags$tbody(lapply(seq_len(min(6L, nrow(x))), function(i) tags$tr(tags$th(scope = "row", site_display_name(x$name[i], x$site_type[i])), tags$td(x$site_type[i]), tags$td(class = if (x$severity[i] == 3L) "t-alert" else "t-sev", tags$strong(c("Severe", "Warning", "Alert")[x$severity[i]]))))))),
          tags$p(class = "nl-note", style = "margin-top:12px", sprintf("%d %s in all. Restricted: handle as the data is classified. ", nrow(x), nl_plural(nrow(x), "site")), tags$a(href = "#", `data-view` = "Sites at risk", "See every site at risk"))))))
  })

  output$nl_place_months <- renderUI({
    p <- place(); req(!is.null(p)); m <- nl_months(place_eps())
    if (is.null(m)) return(tags$section(class = "nl-sec nl-tint", tags$h2("The last twelve months"), tags$p("The warning history could not be read.")))
    n <- sum(m$n); top <- max(m$n, 1L)
    tags$section(class = "nl-sec nl-tint", tags$h2(if (n == 0L) "No alerts or warnings in the last twelve months" else sprintf("%s %s in the last twelve months", nl_num(n), nl_plural(n, "alert or warning", "alerts and warnings"))),
      tags$p(class = "nl-soft", "Issued each month for the target areas here. The last month runs to today, and months before the history begins show nought."),
      tags$div(class = "nl-months", lapply(seq_len(12L), function(i) tags$div(class = if (i == 12L) "now", tags$b(m$n[i]), tags$i(style = sprintf("height:%dpx", round(2 + 170 * m$n[i] / top))), format(m$month[i], "%b")))))
  })

  output$nl_read_at <- renderUI({
    app$data_version(); app$inforce(); s <- app$current_statement(); t <- app$read_at("inforce")
    tags$div(class = "nl-read", tags$span(if (is.null(t)) "Warnings not read" else sprintf("Warnings read %s UTC", clock(t))), tags$span(if (is.null(s)) "Statement not read" else sprintf("Statement %s, issued %s", s$statement_id, fmt_statement_time(s$issued_at))), tags$span("Draft of the new look"))
  })
  invisible(NULL)
}
