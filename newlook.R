# =============================================================================
# newlook.R -- the draft of the new look: Now, Local, Rivers and rain, and a page for each target area.
# Rapid guidance is in newlook_rapid.R, and Explore in newlook_explore.R, newlook_messages.R and newlook_sites.R.
#
# Off unless FGS_NEW_LOOK=1. When it is on the app opens on Now, and the pages people have today stay behind "Record", unchanged. Nothing here
# writes, and nothing here has a query of its own: every figure comes from the fetch functions in data.R.
#
# In order: the wording and figures (plain functions, tested on their own), the drawings (SVG made on the server, so there are no map tiles to
# load), the page shell and its styles, then new_look_server(), which app_server.R calls with the values it already holds.
#
# The rule for every page: something that could not be read says so. It never shows as a nought or as "nothing in force".
# =============================================================================

NL_TABS  <- c("Now", "Local", "Rivers and rain", "Rapid guidance", "Explore")
NL_AREA  <- "Target area"      # one flood warning or alert area. Reached from a link or the search, so it has no place in the menu
NL_KINDS <- c(`Local Resilience Forum` = "lrf", `Local authority` = "ctyua", Constituency = "const", `EA area` = "ea")
NL_RISK_CLASS <- c("none", "vlow", "low", "med", "high")                              # rank 0 to 4
NL_RISK_WORD  <- c("Very low", "Very low", "Low", "Medium", "High")                   # no polygon over a place reads as Very low, as the statement defines it

# ---- Words and figures -------------------------------------------------------------------------------------------------------------------

nl_num   <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
nl_people <- function(v) if (length(v) != 1L || is.na(v)) "-" else nl_num(if (v > 100) round(v, -1L) else v)      # to the nearest 10 above 100, as on the Overview
nl_plural <- function(n, one, many = paste0(one, "s")) if (n == 1L) one else many
nl_short_name <- function(x) sub(" Forum$", "", sub("^Demo ", "", as.character(x)))
nl_list <- function(x) if (length(x) < 2L) paste(x) else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

nl_word <- function(n) if (!is.na(n) && n >= 1L && n <= 9L) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")[n] else nl_num(n)
nl_cap <- function(x) paste0(toupper(substr(x, 1L, 1L)), substring(x, 2L))
nl_day <- function(d, how = "%A %d %B") ifelse(is.na(d), "", gsub(" 0", " ", format(as.Date(d), how)))
# A time as UTC, however it is labelled. Every time in the app is UTC, and is shown as UTC.
nl_utc <- function(t = Sys.time()) as.POSIXct(as.numeric(as.POSIXct(t, tz = "UTC")), origin = "1970-01-01", tz = "UTC")

# "today", "tomorrow", or "on Friday 25 December", for a forecast date read on `today`.
# With today = NULL, for a day gone by, always the date.
nl_day_phrase <- function(d, today = Sys.Date()) {
  k <- if (is.null(today)) (if (is.na(d)) NA_integer_ else -1L) else as.integer(as.Date(d) - as.Date(today))
  if (is.na(k)) "" else if (k == 0L) "today" else if (k == 1L) "tomorrow" else sub(" 0", " ", format(as.Date(d), "on %A %d %B"))
}

# The page's headline, from the five days' highest risk (`ranks`, 0 to 4, NA where a day could not be read) and the places at that risk on any day (`places`, of
# `n_places`; NULL when they could not be read). It states only what the figures say: the Flood Forecasting Centre's words sit below it.
nl_headline <- function(ranks, dates, places = NULL, n_places = NA, today = Sys.Date()) {
  if (all(is.na(ranks))) return("The flood risk forecast could not be read")
  worst <- max(ranks, na.rm = TRUE)
  if (worst <= 1L) return(if (anyNA(ranks)) "No flood risk above Very low in the days that could be read" else if (is.null(today)) paste("Flood risk was Very low for the five days from", nl_day(dates[1L])) else "Flood risk is Very low for the next five days")
  hit <- which(ranks == worst); day <- nl_day_phrase(dates[hit[1L]], today)
  if (length(hit) > 1L && hit[2L] == hit[1L] + 1L) day <- paste("from", sub("^on ", "", day))
  where <- if (length(places) == 0L) "" else if (length(places) <= 2L) paste(" in", nl_list(places)) else sprintf(" in %d of %d forums", length(places), as.integer(n_places))
  sprintf("%s flood risk%s %s", NL_RISK_WORD[worst + 1L], where, day)
}

# The highest forecast rank over each place's target areas on one day. `areas` is fetch_ea_areas_for_statement() for the day (NULL when it could not be read, which
# gives NA) and `links` the area-to-place link, counted by the app's overlap rule.
nl_place_ranks <- function(areas, links, ids, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(areas) || is.null(links)) return(rep(NA_integer_, length(ids)))
  l <- as.data.frame(links); l <- l[is.na(l$intersection_pct) | l$intersection_pct >= min_pct, , drop = FALSE]
  rank <- match(tolower(areas$risk_level), c("very low", "low", "medium", "high")); rank[is.na(rank)] <- 0L; out <- rep(0L, length(ids)); if (length(rank) == 0L) return(out)
  o <- order(-rank); of <- rank[o][match(l$ea_area_code, areas$ea_area_code[o])]; k <- !is.na(of); if (!any(k)) return(out)      # each target area at its highest, then each place at the highest of its own
  top <- tapply(of[k], as.character(l$lrf_id[k]), max); v <- as.integer(top[as.character(ids)]); ifelse(is.na(v), 0L, v)
}

# The highest rank among a day's polygons, NA when they could not be read.
nl_poly_rank <- function(p) if (is.null(p)) NA_integer_ else { r <- match(tolower(p$risk_level), c("very low", "low", "medium", "high")); max(0L, r[!is.na(r)]) }

# What is in force, in a sentence: "One severe flood warning and two flood alerts are in force." `n` is severe, warnings, alerts, NA when not read.
nl_inforce_sentence <- function(n, past = FALSE) {
  if (anyNA(n)) return(if (past) "The warnings in force that day could not be read." else "The warnings in force could not be read.")
  if (sum(n) == 0L) return(if (past) "Nothing was in force that day." else "Nothing is in force.")
  one <- function(k, w) if (k == 0L) NULL else paste(nl_word(k), if (k == 1L) w else paste0(w, "s"))
  p <- c(one(n[1L], "severe flood warning"), one(n[2L], "flood warning"), one(n[3L], "flood alert"))
  nl_cap(paste0(nl_list(p), if (sum(n) == 1L) (if (past) " was" else " is") else (if (past) " were" else " are"), if (past) " in force that day." else " in force."))
}

# The forecast for one place, in a sentence, from its five daily ranks.
nl_forecast_sentence <- function(ranks, dates, today = Sys.Date()) {
  if (all(is.na(ranks))) return("The forecast for it could not be read.")
  worst <- max(ranks, na.rm = TRUE)
  if (worst <= 1L) return(if (anyNA(ranks)) "The forecast could be read for some days only: those are Very low." else if (is.null(today)) sprintf("The forecast was Very low for the five days from %s.", nl_day(dates[1L])) else "The forecast stays Very low for the next five days.")
  hit <- which(ranks == worst); run <- hit[seq_along(hit) == hit - hit[1L] + 1L]
  first <- nl_day_phrase(dates[hit[1L]], today); past <- is.null(today); stay <- if (past) " and stayed there" else " and stays there"
  sprintf("The forecast %s %s %s%s.", if (hit[1L] == 1L) (if (past) "was" else "is") else (if (past) "rose to" else "rises to"), NL_RISK_WORD[worst + 1L], first,
          if (length(run) == 2L) paste0(stay, " on ", format(as.Date(dates[run[2L]]), "%A")) else if (length(run) > 2L) paste0(stay, " until ", format(as.Date(dates[max(run)]), "%A")) else "")
}

# How the forecast moved between two statements, forum by forum: "Wednesday rose from Medium to High in North West." `now` and `was` are matrices of ranks, forums by
# days, with `dates` and `was_dates` naming the columns. The biggest risks first. NULL when the two cannot be compared.
nl_moves <- function(now, was, dates, was_dates, names, max_rows = 2L) {
  k <- match(as.Date(dates), as.Date(was_dates)); if (all(is.na(k)) || is.null(was)) return(NULL)
  out <- list()
  for (j in which(!is.na(k))) for (up in c(TRUE, FALSE)) {
    a <- pmax(was[, k[j]], 1L); b <- pmax(now[, j], 1L); hit <- which(if (up) b > a else b < a)
    for (h in split(hit, paste(a[hit], b[hit]))) out[[length(out) + 1L]] <- data.frame(w = max(a[h[1L]], b[h[1L]]) + (if (up) 0.5 else 0), n = length(h), text = sprintf("%s %s from %s to %s in %s.", format(as.Date(dates[j]), "%A"),
      if (up) "rose" else "fell", NL_RISK_WORD[a[h[1L]] + 1L], NL_RISK_WORD[b[h[1L]] + 1L], if (length(h) <= 3L) nl_list(names[h]) else paste(length(h), "forums")), stringsAsFactors = FALSE)
  }
  if (length(out) == 0L) return("No forum's forecast changed.")
  x <- do.call(rbind, out); utils::head(x$text[order(-x$w, -x$n)], max_rows)
}

# What happened in the last `hours`, newest first: how the new statement moved the forecast (`moves`, from nl_moves()), rapid flood guidance, and the alerts and
# warnings issued, counted by forum (`forum_of`, target area code to name). Times are UTC. Each source may be NULL (not read): `unread` names it.
# rfg = FALSE leaves rapid flood guidance out, for a day gone by.
nl_changes <- function(stmt, moves, rfg, inforce, now = nl_utc(), hours = 36, max_rows = 5L, forum_of = NULL, rfg_people = NA) {
  out <- list(); unread <- character()
  add <- function(at, text) out[[length(out) + 1L]] <<- data.frame(at = as.POSIXct(at, tz = "UTC"), text = text, stringsAsFactors = FALSE)
  recent <- function(t) !is.na(t) & as.numeric(difftime(now, t, units = "hours")) <= hours & t <= now + 3600
  if (is.null(stmt)) unread <- c(unread, "the statement") else {
    at <- as_utc(stmt$issued_at)
    if (recent(at)) for (m in if (is.null(moves)) sprintf("Statement %s issued.", stmt$statement_id) else moves) add(at, m)
  }
  if (is.null(moves)) unread <- c(unread, "how the forecast moved")
  if (is.null(rfg)) unread <- c(unread, "rapid flood guidance") else if (!isFALSE(rfg)) {
    cur <- rfg_current(rfg)
    if (!is.null(cur)) { at <- as_utc(cur$issued_at); if (recent(at)) add(at, paste0("Rapid flood guidance came into force", if (is.na(rfg_people)) "" else sprintf(", with about %s people under it", nl_people(rfg_people)), ".")) }
  }
  if (is.null(inforce)) unread <- c(unread, "the warnings in force") else if (nrow(inforce) > 0L) {
    f <- as.data.frame(inforce); f <- f[f$severity_level %in% 1:3, , drop = FALSE]
    t <- as_utc(f$time_severity_changed); k <- which(recent(t)); who <- if (is.null(forum_of)) rep(NA_character_, nrow(f)) else unname(forum_of[as.character(f$flood_area_id)])
    for (h in split(k, paste(f$severity_level[k], who[k]))) add(max(t[h]), sprintf("%s %s issued%s.", nl_cap(nl_word(length(h))), nl_plural(length(h), c("severe flood warning", "flood warning", "flood alert")[f$severity_level[h[1L]]]),
                                                                              if (is.na(who[h[1L]])) "" else paste(" in", who[h[1L]])))
  }
  x <- if (length(out) == 0L) data.frame(at = as.POSIXct(character(), tz = "UTC"), text = character(), stringsAsFactors = FALSE) else do.call(rbind, out)
  first <- grepl("severe flood warning", x$text, fixed = TRUE)                     # a severe flood warning is never the row that is cut
  x <- x[order(!first, -as.numeric(x$at)), , drop = FALSE]; top <- utils::head(x, max_rows)
  list(rows = top[order(-as.numeric(top$at)), , drop = FALSE], more = max(0L, nrow(x) - max_rows), unread = unread)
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
# When a level last rose through its threshold and stayed above it, from the hourly means: a UTC time, or NA when it was above throughout, or is not above now.
nl_crossed <- function(tr, threshold) {
  if (is.null(tr) || nrow(tr) < 2L) return(as.POSIXct(NA, tz = "UTC"))
  tr <- tr[order(tr$hour), ]; under <- which(tr$value < threshold); n <- nrow(tr)
  if (length(under) == 0L || max(under) == n) return(as.POSIXct(NA, tz = "UTC"))
  i <- max(under); t <- as.numeric(tr$hour) + 1800; v <- tr$value
  as.POSIXct(t[i] + (threshold - v[i]) / (v[i + 1L] - v[i]) * (t[i + 1L] - t[i]), origin = "1970-01-01", tz = "UTC")
}
# The gauge nearest its threshold on each river: two rows of one river say little more than one.
nl_by_river <- function(g) if (is.null(g)) NULL else g[!duplicated(g$name), , drop = FALSE]
# The nearest usable rain gauge to a point, within `within_km`: its row with km, or NULL.
nl_near_rain <- function(r, lat, long, within_km = 30) {
  if (is.null(r) || nrow(r) == 0L || length(lat) != 1L || is.na(lat) || is.na(long)) return(NULL)
  ok <- which(!is.na(r$lat) & !is.na(r$long) & !r$stale & !is.na(r$mm_24h) & !rain_suspect(r, "mm_24h")); if (length(ok) == 0L) return(NULL)
  km <- 111.2 * sqrt((r$lat[ok] - lat)^2 + ((r$long[ok] - long) * cos(lat * pi / 180))^2); i <- which.min(km)
  if (km[i] > within_km) NULL else c(as.list(r[ok[i]]), list(km = km[i]))
}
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
nl_timeline <- function(ep, names_of = NULL, from, to, now = nl_utc(), max_rows = 6L, severe_at = NULL) {
  none <- data.frame(code = character(), name = character(), level = integer(), x0 = numeric(), x1 = numeric(), start = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  if (is.null(ep) || nrow(ep) == 0L) return(list(rows = none, more = 0L))
  e <- as.data.frame(ep); e$start_time <- as_utc(e$start_time); e$end_time <- as_utc(e$end_time)
  if ("stale_open" %in% names(e)) e <- e[!(e$stale_open %in% TRUE), , drop = FALSE]
  end <- e$end_time; end[is.na(end)] <- now
  k <- !is.na(e$start_time) & e$start_time < min(now, to) & end > from; e <- e[k, , drop = FALSE]; end <- end[k]
  if (nrow(e) == 0L) return(list(rows = none, more = 0L))
  span <- as.numeric(difftime(to, from, units = "secs")); at <- function(t) pmin(1, pmax(0, as.numeric(difftime(t, from, units = "secs")) / span))
  nm <- if (is.null(names_of)) NA_character_ else unname(names_of[e$ea_area_code])
  o <- data.frame(code = e$ea_area_code, name = ifelse(is.na(nm), e$ea_area_code, nm), level = ifelse(e$had_severe %in% TRUE, 1L, ifelse(e$ea_area_type == "flood_warning", 2L, 3L)),
                  x0 = at(e$start_time), x1 = at(end), start = e$start_time, stringsAsFactors = FALSE)
  # where the live feed says when an area turned severe, the bar before that is the warning it was
  if (!is.null(severe_at) && nrow(o) > 0L) {
    s <- as_utc(unname(severe_at[o$code])); k <- which(o$level == 1L & !is.na(s) & s > o$start & is.na(e$end_time) & s < now)
    if (length(k) > 0L) { was <- o[k, , drop = FALSE]; was$level <- 2L; was$x1 <- at(s[k]); o$x0[k] <- at(s[k]); o$start[k] <- s[k]; o <- rbind(was, o) }
  }
  codes <- unique(o$code[order(o$level, -as.numeric(o$start))])
  list(rows = o[o$code %in% utils::head(codes, max_rows), , drop = FALSE][order(match(o$code[o$code %in% utils::head(codes, max_rows)], codes)), , drop = FALSE], more = max(0L, length(codes) - max_rows))
}

# The choices of the day picker: the latest statement, then every earlier one under its month, with the highest risk it forecast in England. `days` is
# fetch_statement_days(). A day with two statements shows their times.
nl_day_choices <- function(days, current_id = NA) {
  top <- list(Latest = c(`Latest statement` = "now")); if (is.null(days) || nrow(days) == 0L) return(top)
  d <- as.data.frame(days); at <- as_utc(d$issued_at); k <- !is.na(at) & !is.na(d$statement_id) & !duplicated(d$statement_id); d <- d[k, , drop = FALSE]; at <- at[k]
  o <- order(-as.numeric(at)); d <- d[o, , drop = FALSE]; at <- at[o]; twice <- as.Date(at) %in% as.Date(at)[duplicated(as.Date(at))]
  none <- if ("areas" %in% names(d)) d$areas %in% 0 else rep(TRUE, nrow(d))      # areas drawn, but none matched to England: say nothing
  risk <- if (!("worst" %in% names(d))) "" else ifelse(is.na(d$worst), ifelse(none, ", no risk areas", ""), paste0(", ", NL_RISK_WORD[pmax(0L, pmin(4L, as.integer(d$worst))) + 1L]))
  v <- stats::setNames(as.character(d$statement_id), paste0(nl_day(as.Date(at), "%a %d %b"), ifelse(twice, format(at, " at %H:%M", tz = "UTC"), ""), risk))
  keep <- !(d$statement_id %in% current_id); month <- format(at, "%B %Y", tz = "UTC")[keep]
  c(top, lapply(split(v[keep], factor(month, unique(month))), as.list))
}
# The alerts and warnings in force at any time on a day gone by, shaped like the live feed. `ep` is fetch_in_force_on(), NULL when not read. The history says that
# a warning turned severe, not when, so `issued_level` is the level it was first issued at.
nl_inforce_past <- function(ep) {
  if (is.null(ep)) return(NULL)
  e <- as.data.frame(ep); e <- e[!(e$stale_open %in% TRUE), , drop = FALSE]; at <- as_utc(e$start_time); base <- ifelse(e$ea_area_type == "flood_warning", 2L, 3L)
  data.frame(flood_area_id = as.character(e$ea_area_code), description = as.character(e$ea_area_name), issued_level = as.integer(base), severity_level = ifelse(e$had_severe %in% TRUE, 1L, as.integer(base)),
             time_raised = at, time_severity_changed = at, stringsAsFactors = FALSE)
}

# The history is written after the live feed, so for a recent day the warnings still in force are added from the live rows raised by the end of it (`to`). One that
# had turned severe by then counts as severe. `past` stays NULL when the history was not read.
nl_past_with_live <- function(past, live, to) {
  if (is.null(past) || is.null(live) || nrow(live) == 0L) return(past)
  f <- as.data.frame(live); f <- f[f$severity_level %in% 1:3 & !duplicated(f$flood_area_id), , drop = FALSE]; ch <- as_utc(f$time_severity_changed); at <- as_utc(f$time_raised); at[is.na(at)] <- ch[is.na(at)]
  k <- !is.na(at) & at < to; f <- f[k, , drop = FALSE]; at <- at[k]; ch <- ch[k]; if (nrow(f) == 0L) return(past)
  severe <- f$severity_level == 1L & (is.na(ch) | ch < to); past$severity_level[past$flood_area_id %in% f$flood_area_id[severe]] <- 1L
  base <- ifelse(f$severity_level == 3L, 3L, 2L); new <- !(f$flood_area_id %in% past$flood_area_id)
  rbind(past, data.frame(flood_area_id = as.character(f$flood_area_id), description = as.character(f$description), issued_level = base, severity_level = ifelse(severe, 1L, base), time_raised = at, time_severity_changed = at, stringsAsFactors = FALSE)[new, , drop = FALSE])
}

# Alerts and warnings issued in each of the last twelve months, this one last. NULL when the history could not be read.
nl_months <- function(ep, today = Sys.Date()) {
  if (is.null(ep)) return(NULL)
  m0 <- seq(as.Date(format(as.Date(today), "%Y-%m-01")), by = "-1 month", length.out = 12L); m <- rev(m0)
  s <- if (nrow(ep) == 0L) character() else format(as_utc(ep$start_time), "%Y-%m")
  data.frame(month = m, n = vapply(format(m, "%Y-%m"), function(k) sum(s == k, na.rm = TRUE), integer(1), USE.NAMES = FALSE), stringsAsFactors = FALSE)
}

# The worst day of one target area's forecast, in the statement's own matrix words. `days` is area_forecast_days(). NULL when nothing is above Very low.
nl_worst_day <- function(days, dates, today = Sys.Date()) {
  if (is.null(days) || max(days$rank) < 2L) return(NULL)
  i <- which.max(days$rank); if (is.na(dates[i]) || is.na(days$impact[i]) || is.na(days$likelihood[i])) return(NULL)
  one <- function(v) nl_list(tolower(strsplit(v, " / ", fixed = TRUE)[[1L]])); src <- if (is.na(days$sources[i])) character() else nl_sources(strsplit(days$sources[i], " / ", fixed = TRUE)[[1L]])
  sprintf("The most serious day is %s: %s likelihood of %s impacts%s.", nl_day(dates[i]), one(days$likelihood[i]), one(days$impact[i]), if (length(src) > 0L) paste0(", from ", nl_list(src)) else "")
}
nl_sources <- function(src) { src <- unique(tolower(src)); unique(ifelse(grepl("^river", src), "rivers", ifelse(grepl("coast|sea|tidal", src), "the sea", ifelse(grepl("^ground", src), "groundwater", ifelse(grepl("^surface", src), "surface water", src))))) }

# Squares by risk score in tens, 0 to 9 up to 90 to 100.
nl_score_bins <- function(score) { s <- as.numeric(score); s <- s[!is.na(s)]; tabulate(pmin(10L, 1L + as.integer(pmax(0, s) %/% 10)), 10L) }
# People by deprivation decile, 1 to 10. Those with no decile are left out.
nl_deciles <- function(people, decile) vapply(1:10, function(d) sum(people[decile %in% d], na.rm = TRUE), numeric(1))

# Whether the people at risk live in more deprived neighbourhoods than everyone in the target area. NULL when there are too few people to say (under 100 at risk).
nl_imd_finding <- function(n) {
  if (is.null(n) || nrow(n) == 0L) return(NULL)
  n <- as.data.frame(n)[!is.na(n$imd_decile), , drop = FALSE]; all <- sum(n$people, na.rm = TRUE); hm <- sum(n$people_rs_high_medium, na.rm = TRUE); if (hm < 100) return(NULL)
  k <- n$imd_decile <= 2; a <- round(100 * sum(n$people_rs_high_medium[k], na.rm = TRUE) / hm); b <- round(100 * sum(n$people[k], na.rm = TRUE) / all)
  if (!any(k)) return("None of its neighbourhoods is in the most deprived fifth of England.")
  paste0(if (a >= b + 5) "Its most deprived neighbourhoods carry more of the risk: " else if (a <= b - 5) "Its most deprived neighbourhoods carry less of the risk: " else "The risk falls about evenly on its deprived and other neighbourhoods: ",
         sprintf("%d%% of the people at High or Medium risk live in the most deprived fifth of England, against %d%% of everyone here.", a, b))
}

# Which of `shapes` lie over a target area: those that cover, or lie within it by, a tenth or more of the smaller of the two. Touching edges do not count.
nl_overlapping <- function(shape, shapes, share = 0.1) {
  if (is.null(shape) || is.null(shapes) || nrow(shape) == 0L || nrow(shapes) == 0L) return(character())
  a <- sf::st_union(sf::st_make_valid(sf::st_geometry(nl_metric(shape, 0)))); b <- sf::st_make_valid(sf::st_geometry(nl_metric(shapes, 0)))
  hit <- which(lengths(sf::st_intersects(b, a)) > 0L); if (length(hit) == 0L) return(character())
  over <- vapply(hit, function(i) { x <- suppressWarnings(sf::st_intersection(b[i], a)); if (length(x) == 0L) 0 else sum(as.numeric(sf::st_area(x))) }, numeric(1))
  small <- pmin(as.numeric(sf::st_area(b[hit])), as.numeric(sf::st_area(a))); as.character(shapes$ea_area_code[hit[small > 0 & over >= share * small]])
}

# A bar for each value, with its count above and its label below. `on` marks the ones to pick out.
nl_hist <- function(n, labels, on, label) {
  tags <- htmltools::tags; top <- max(n, 1)
  tags$div(class = "nl-hist", role = "img", `aria-label` = paste0(label, ": ", paste(labels, nl_num(n), sep = ", ", collapse = "; ")), lapply(seq_along(n), function(i)
    tags$div(tags$b(nl_num(n[i])), tags$i(class = if (i %in% on) "on", style = sprintf("height:%dpx", round(2 + 150 * n[i] / top))), labels[i])))
}

# ---- Drawings ---------------------------------------------------------------------------------------------------------------------------

.nl_cache <- new.env(parent = emptyenv())     # the outline of the country, worked out once in each process

# Rings of each feature as SVG path text, in kilometres with north up. Lines stay open.
nl_paths <- function(shape, digits = 1L) {
  xy <- sprintf("%%.%df %%.%df", digits, digits)
  vapply(sf::st_geometry(shape), function(g) {
    if (sf::st_is_empty(g)) return("")
    closed <- inherits(g, c("POLYGON", "MULTIPOLYGON")) || sf::st_dimension(g) == 2L
    m <- sf::st_coordinates(g); if (is.null(dim(m)) || nrow(m) == 0L) return("")
    id <- if (ncol(m) > 2L) do.call(paste, as.data.frame(m[, -(1:2), drop = FALSE])) else rep("1", nrow(m))
    paste(vapply(split(seq_len(nrow(m)), factor(id, unique(id))), function(i)
      paste0("M", paste(sprintf(xy, m[i, 1L] / 1000, -m[i, 2L] / 1000), collapse = "L"), if (closed) "Z" else ""), character(1)), collapse = "")
  }, character(1))
}
nl_metric <- function(shape, tolerance = 400) {
  s <- sf::st_transform(sf::st_zm(shape), 27700)
  if (tolerance > 0) s <- suppressWarnings(sf::st_simplify(s, preserveTopology = TRUE, dTolerance = tolerance))
  s
}
# England, and Scotland and Wales behind it, from outline.tsv, read once. NULL if the file is missing.
nl_outline <- function(file = "outline.tsv") {
  if (is.null(.nl_cache$outline) && file.exists(file)) { x <- strsplit(readLines(file, warn = FALSE)[-1L], "\t", fixed = TRUE); .nl_cache$outline <- stats::setNames(vapply(x, `[`, "", 2L), vapply(x, `[`, "", 1L)) }
  .nl_cache$outline
}
NL_OUTLINE <- nl_outline()       # read as the app starts, while the working folder is the app's
NL_BOX <- c(75, 2, 660, 662)      # England, in kilometres of National Grid

# The demo's risk areas are hexagons, so they are rounded into the kind of area a real statement draws: each level holds the ones above it. Real ones are never altered.
nl_round_demo <- function(p) {
  if (is.null(p) || nrow(p) == 0L) return(p)
  r <- match(tolower(p$risk_level), c("very low", "low", "medium", "high")); g <- sf::st_geometry(sf::st_transform(p, 27700)); lv <- (2:4)[2:4 <= max(r)]
  if (length(lv) == 0L) return(p[0, ])
  s <- lapply(lv, function(k) sf::st_buffer(sf::st_buffer(sf::st_buffer(sf::st_union(g[r >= k]), 45000), -62000), 26000))
  sf::st_sf(risk_level = c("", "Low", "Medium", "High")[lv], geometry = do.call(c, s))
}

# England as a shape, from the same outline, to tell which forecast areas are in it.
nl_land <- function(outline = NL_OUTLINE) {
  if (is.null(outline)) return(NULL)
  ring <- function(txt) { n <- as.numeric(strsplit(gsub("[MLZ]", " ", txt), "[ ,]+")[[1L]]); n <- n[!is.na(n)]; m <- matrix(n, ncol = 2L, byrow = TRUE) * 1000; m[, 2L] <- -m[, 2L]; sf::st_polygon(list(rbind(m, m[1L, ]))) }
  p <- strsplit(outline[["England"]], "Z", fixed = TRUE)[[1L]]; sf::st_union(sf::st_make_valid(sf::st_sfc(lapply(p[nzchar(p)], ring), crs = 27700)))
}
NL_LAND <- tryCatch(nl_land(), error = function(e) NULL)
# A day's forecast areas that are in England: the statement covers Wales too, and the service does not. An area counts with over 25 square km of England, so that a
# border drawn a little differently does not count, and a coastal line within 10 km. If this cannot be worked out every area is kept, so no risk is lost.
nl_england <- function(p, land = NL_LAND) {
  if (is.null(p) || nrow(p) == 0L || is.null(land)) return(p)
  keep <- tryCatch({ g <- sf::st_make_valid(sf::st_geometry(nl_metric(p, 200))); line <- line_rows(p)
    vapply(seq_along(g), function(i) if (line[i]) as.numeric(sf::st_distance(g[i], land)) <= 10000 else sum(as.numeric(sf::st_area(sf::st_intersection(g[i], land)))) > 25e6, logical(1)) }, error = function(e) rep(TRUE, nrow(p)))
  p[is.na(keep) | keep, ]
}

# The small map of England that marks a place: its path, its middle in km and the radius of the ring.
nl_corner <- function(path, mid, r, outline = NL_OUTLINE) {
  if (is.null(outline)) return("")
  sprintf("<svg class=\"nl-where\" viewBox=\"%.1f %.1f %.1f %.1f\" aria-hidden=\"true\"><path class=\"land\" d=\"%s\"/><path class=\"spot\" d=\"%s\"/><circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\"/></svg>",
          NL_BOX[1L], -NL_BOX[4L], NL_BOX[3L] - NL_BOX[1L], NL_BOX[4L] - NL_BOX[2L], outline[["England"]], path, mid[1L], -mid[2L], r)
}

# The risk map: England in white, Scotland and Wales behind it, with one layer of forecast areas for each day, all in the page so that changing
# day is instant. Very low is left white, as it is everywhere no area is drawn. Areas stop at the coast and run on, faded, over the
# borders, as catchments do (nl_england() has already left out those that are not in England); coastal lines are drawn whole, as they can lie off it. `days` is a list of five sf objects (NULL where a day could not be read). `focus` is an sf of one place, which the map closes in on.
# With a focus, that place is outlined and everything outside it is shaded back, with `borders` (sf lines or areas in National Grid) drawn thin for bearings and a
# small map of England in the corner to show where it is.
nl_map <- function(days, day = 1L, focus = NULL, uid = "m", label = "Map of forecast flood risk", outline = NL_OUTLINE, borders = NULL, marks = "") {
  if (is.null(outline)) return(NULL)
  box <- NL_BOX; fit <- "xMidYMid meet"; tol <- 200; dig <- 1L; fp <- ""; under <- over <- corner <- ""
  if (!is.null(focus) && nrow(focus) > 0L) {
    many <- nrow(focus) > 1L      # an EA area is many target areas, which thick lines would hide
    g <- sf::st_make_valid(sf::st_geometry(sf::st_transform(sf::st_zm(focus), 27700))); b <- as.numeric(sf::st_bbox(g)) / 1000; w <- b[3L] - b[1L]; h <- b[4L] - b[2L]
    half <- max(h, w * 0.62, 5) * 0.95; mid <- c(b[1L] + b[3L], b[2L] + b[4L]) / 2; box <- c(mid - half, mid + half); fit <- "xMidYMid slice"
    tol <- min(200, half * 4); dig <- if (half < 60) 2L else 1L                       # finer shapes as the map closes in
    g <- sf::st_simplify(g, preserveTopology = TRUE, dTolerance = tol); if (length(g) > 1L) g <- sf::st_union(sf::st_make_valid(g))
    fp <- paste(nl_paths(sf::st_sf(geometry = g), dig), collapse = "")
    if (nzchar(fp)) {
      wide <- c(mid - half * 4, mid + half * 4); frame <- sprintf("M%.1f %.1fH%.1fV%.1fH%.1fZ", wide[1L], -wide[4L], wide[3L], -wide[2L], wide[1L])
      lines <- if (is.null(borders)) "" else tryCatch({ v <- sf::st_as_sfc(sf::st_bbox(c(xmin = wide[1L], ymin = wide[2L], xmax = wide[3L], ymax = wide[4L]) * 1000, crs = 27700)); q <- sf::st_geometry(borders); q <- q[lengths(sf::st_intersects(q, v)) > 0L]
        if (length(q) == 0L) "" else paste(nl_paths(sf::st_sf(geometry = q), dig), collapse = "") }, error = function(e) "")
      under <- sprintf("<path class=\"land\" fill-rule=\"evenodd\" d=\"%s\"/>", fp)
      over <- sprintf("<path class=\"shade\" clip-path=\"url(#clip-%s)\" fill-rule=\"evenodd\" d=\"%s%s\"/><path class=\"lines\" d=\"%s\"/>%s<path class=\"focus%s\" d=\"%s\"/>", uid, frame, fp, lines, if (many) "" else sprintf("<path class=\"halo\" d=\"%s\"/>", fp), if (many) " many" else "", fp)
      corner <- nl_corner(fp, mid, max(sqrt(w^2 + h^2) / 2 + 10, 28), outline)
    }
  }
  layer <- function(i) {
    p <- days[[i]]
    inner <- if (is.null(p) || nrow(p) == 0L) "" else {
      r <- match(tolower(p$risk_level), c("very low", "low", "medium", "high")); k <- which(!is.na(r) & r >= 2L); k <- k[order(r[k])]
      if (length(k) == 0L) "" else { l <- line_rows(p)[k]; d <- sprintf("<path class=\"%s-%s\" d=\"%s\"/>", ifelse(l, "l", "r"), NL_RISK_CLASS[r[k] + 1L], nl_paths(nl_metric(p[k, ], tol), dig))
        # drawn once inside the coast and once inside the place, which can reach past this simple coast: one clip holding both shapes cancels out where they overlap
        # and faded over the border, so that it is plain where England ends
        paste0(paste0("<g", c(" class=\"beyond\"", "", if (nzchar(fp)) ""), " clip-path=\"url(#", c("out-", "clip-", if (nzchar(fp)) "in-"), uid, ")\">", paste(d[!l], collapse = ""), "</g>", collapse = ""), paste(d[l], collapse = "")) }
    }
    sprintf("<g class=\"nl-day\" data-day=\"%d\"%s>%s</g>", i, if (i == day) "" else " hidden", inner)
  }
  htmltools::HTML(paste0(sprintf("<svg class=\"nl-map\" viewBox=\"%.1f %.1f %.1f %.1f\" preserveAspectRatio=\"%s\" role=\"%s\" aria-label=\"%s\"><defs><clipPath id=\"clip-%s\"><path d=\"%s\"/></clipPath><clipPath id=\"out-%s\"><path d=\"%s%s\"/></clipPath>%s</defs>", box[1L], -box[4L], box[3L] - box[1L], box[4L] - box[2L], fit,
                                 if (nzchar(marks)) "group" else "img", htmltools::htmlEscape(label, TRUE), uid, outline[["England"]], uid, outline[["Scotland"]], outline[["Wales"]], if (nzchar(fp)) sprintf("<clipPath id=\"in-%s\"><path clip-rule=\"evenodd\" d=\"%s\"/></clipPath>", uid, fp) else ""),
    "<path class=\"near\" d=\"", outline[["Scotland"]], outline[["Wales"]], "\"/><path class=\"land\" d=\"", outline[["England"]], "\"/>", under, paste(vapply(seq_along(days), layer, character(1)), collapse = ""), "<path class=\"border\" d=\"", outline[["Scotland"]], outline[["Wales"]], "\"/>", over, marks, "</svg>", corner))
}

# What is in force, for the symbols on the map of England: one row for each target area that has a point, most serious first, with its place in kilometres of National
# Grid and the group it is drawn in. Target areas closer than `near` kilometres share one symbol, at the most serious of them, or a wet day would bury the map.
# `pts` is from area_marker_points(). The `unplaced` attribute counts the target areas with no point.
nl_marks <- function(f, pts, near = 46) {
  x <- as.data.frame(f); x <- x[x$severity_level %in% 1:3, , drop = FALSE]; x <- x[order(x$severity_level, as.character(x$description), x$flood_area_id), , drop = FALSE]; x <- x[!duplicated(x$flood_area_id), , drop = FALSE]
  m <- match(as.character(x$flood_area_id), if (is.null(pts)) character() else as.character(pts$ea_area_code)); ok <- !is.na(m); x <- x[ok, , drop = FALSE]
  o <- data.frame(code = as.character(x$flood_area_id), name = as.character(x$description), level = as.integer(x$severity_level), x = numeric(nrow(x)), y = numeric(nrow(x)), group = integer(nrow(x)), stringsAsFactors = FALSE)
  if (nrow(o) > 0L) {
    o$name <- ifelse(is.na(o$name) | !nzchar(o$name), o$code, o$name)
    xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(pts[m[ok], c("lng", "lat")], coords = c("lng", "lat"), crs = 4326), 27700)) / 1000; o$x <- unname(xy[, 1L]); o$y <- unname(xy[, 2L])
    lead <- integer()
    for (i in seq_len(nrow(o))) { d <- sqrt((o$x[lead] - o$x[i])^2 + (o$y[lead] - o$y[i])^2); if (length(d) > 0L && min(d) < near) o$group[i] <- which.min(d) else { lead <- c(lead, i); o$group[i] <- length(lead) } }
  }
  attr(o, "unplaced") <- sum(!ok); o
}
NL_MARK_FILE <- c("severe-flood-warning", "flood-warning", "flood-alert"); NL_MARK_WORD <- c("severe flood warning", "flood warning", "flood alert")

# "Two flood alerts and one severe flood warning", for the levels in one group.
nl_mark_words <- function(level) nl_cap(nl_list(unlist(lapply(3:1, function(l) { n <- sum(level == l); if (n > 0L) paste(nl_word(n), nl_plural(n, NL_MARK_WORD[l])) }))))

# The symbols themselves, as SVG for nl_map(): the most serious last, so that it is on top.
nl_mark_svg <- function(m) {
  if (is.null(m) || nrow(m) == 0L) return("")
  lead <- which(!duplicated(m$group)); lead <- lead[order(-m$level[lead], m$y[lead])]
  paste(vapply(lead, function(i) {
    k <- m$group == m$group[i]; n <- sum(k); h <- c(38, 34, 30)[m$level[i]]; w <- h * 152 / 144; say <- if (n == 1L) paste0(m$name[i], ", ", NL_MARK_WORD[m$level[i]]) else paste0(nl_mark_words(m$level[k]), " close together")
    sprintf("<g transform=\"translate(%.1f %.1f)\"><g class=\"nl-mark\" tabindex=\"0\" role=\"button\" aria-expanded=\"false\" data-nl-mark=\"%d\" aria-label=\"%s\"><title>%s</title><path class=\"back\" d=\"M0 %.1fL%.1f %.1fH%.1fZ\"/><image href=\"icons/%s.png\" x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\"/>%s</g></g>",
            m$x[i], -m$y[i], m$group[i], htmltools::htmlEscape(say, TRUE), htmltools::htmlEscape(say), -h * .42, w * .43, h * .42, -w * .43, NL_MARK_FILE[m$level[i]], -w / 2, -h / 2, w, h,
            if (n == 1L) "" else sprintf("<rect x=\"%.1f\" y=\"%.1f\" width=\"%d\" height=\"18\"/><text x=\"%.1f\" y=\"%.1f\">%d</text>", w * .3, -h / 2 - 5, 9L + 9L * nchar(n), w * .3 + (9 + 9 * nchar(n)) / 2, -h / 2 + 9, n))
  }, character(1)), collapse = "")
}

# A small level trace: the last 24 hours, the threshold dashed. `tr` has hour and value.
nl_spark <- function(tr, threshold, name) {
  if (is.null(tr) || nrow(tr) < 2L) return(htmltools::tags$p(class = "nl-note", "No trace for the last 24 hours."))
  t <- as.numeric(tr$hour); r <- range(c(tr$value, threshold), na.rm = TRUE); if (diff(r) < 0.2) r <- mean(r) + c(-0.1, 0.1)
  x <- 4 + (t - min(t)) / max(diff(range(t)), 1) * 368; y <- function(v) 118 - (v - r[1L]) / diff(r) * 106
  htmltools::HTML(sprintf("<svg class=\"nl-spark\" viewBox=\"0 0 380 130\" role=\"img\" aria-label=\"%s\"><path class=\"thr\" d=\"M0 %.1fH380\"/><path class=\"lev\" d=\"M%s\"/><circle cx=\"%.1f\" cy=\"%.1f\" r=\"4\"/></svg>",
                          htmltools::htmlEscape(paste(name, "level over the last 24 hours"), TRUE), y(threshold), paste(sprintf("%.1f %.1f", x, y(tr$value)), collapse = "L"), x[length(x)], y(tr$value[nrow(tr)])))
}

# The two charts for one gauge, on one time axis: rain in each hour hanging from the top, and the level under it with the threshold, the part above it shaded, and
# when it was crossed. `rain` has hour and mm, or is NULL.
nl_x_axis <- function(from, to) function(z) 60 + (as.numeric(z) - from) / (to - from) * 740
nl_rain_chart <- function(rain, X) {
  rain <- rain[order(rain$hour), ]; top <- max(rain$mm, 2); i <- which.max(rain$mm); h <- rain$mm / top * 64; x0 <- pmax(60, X(rain$hour)); w <- pmax(1, pmin(800, X(as.numeric(rain$hour) + 3600)) - x0 - 5)
  lab <- min(max(x0[i], 60), 660)
  htmltools::HTML(paste0(sprintf("<svg class=\"nl-rain\" viewBox=\"0 0 860 96\" role=\"img\" aria-label=\"Hourly rain, most %.1f mm\"><path class=\"axis\" d=\"M60 1H800\"/>", rain$mm[i]),
    paste(sprintf("<rect x=\"%.1f\" y=\"1\" width=\"%.1f\" height=\"%.1f\"/>", x0, w, h), collapse = ""),
    if (rain$mm[i] > 0) sprintf("<text class=\"ink\" x=\"%.1f\" y=\"86\">%.1f mm at %s</text>", lab, rain$mm[i], format(nl_utc(rain$hour[i]), "%H:%M", tz = "UTC")) else "", "</svg>"))
}
nl_level_chart <- function(tr, g, X, crossed = as.POSIXct(NA)) {
  tr <- tr[order(tr$hour), ]; t <- c(as.numeric(tr$hour) + 1800, as.numeric(g$last_time)); v <- c(tr$value, g$last_value)      # an hourly mean sits at the middle of its hour
  k <- order(t); k <- k[t[k] <= as.numeric(g$last_time)]; t <- t[k]; v <- v[k]
  all <- range(c(v, g$threshold)); pad <- max(0.35, diff(all) * 0.35); tick <- pretty(c(all[1L] - pad, all[2L] + pad), 3); r <- range(tick)
  Y <- function(z) 380 - (z - r[1L]) / diff(r) * 360; x <- X(t); y <- Y(v); ty <- Y(g$threshold); n <- length(x)
  hrs <- seq(ceiling(min(t) / 21600) * 21600, max(t), by = 21600); hrs <- hrs[X(hrs) < 770]; at <- nl_utc(as.POSIXct(hrs, origin = "1970-01-01", tz = "UTC"))
  line <- paste(sprintf("%.1f %.1f", x, y), collapse = "L"); gap <- function(k) min(abs(y[k] - ty)); left <- gap(x < 300) >= gap(x > 560)
  now_y <- if (y[n] <= ty) max(20, y[n] - 24) else if (y[n] - ty > 60) y[n] - 24 else min(372, y[n] + 40)
  htmltools::HTML(paste0(
    sprintf("<svg class=\"nl-level\" viewBox=\"0 0 860 412\" role=\"img\" aria-label=\"%s\">", htmltools::htmlEscape(sprintf("%s level over 24 hours, now %.2f m against a threshold of %.2f m", g$name, g$last_value, g$threshold), TRUE)),
    paste(sprintf("<path class=\"%s\" d=\"M60 %.1fH800\"/><text x=\"14\" y=\"%.1f\">%.2f</text>", ifelse(tick == r[1L], "axis", "grid"), Y(tick), Y(tick) + 5, tick), collapse = ""),
    sprintf("<clipPath id=\"nl-over\"><path d=\"M60 0H800V%.1fH60Z\"/></clipPath><path class=\"over\" clip-path=\"url(#nl-over)\" d=\"M%sL%.1f 380L%.1f 380Z\"/>", ty, line, x[n], x[1L]),
    sprintf("<path class=\"thr\" d=\"M60 %.1fH800\"/><path class=\"lev\" d=\"M%s\"/>", ty, line),
    if (is.na(crossed)) "" else sprintf("<circle class=\"hole\" cx=\"%.1f\" cy=\"%.1f\" r=\"6\"/><text class=\"ink\" x=\"%.1f\" y=\"%.1f\" text-anchor=\"%s\">Crossed at about %s</text>", X(crossed), ty, X(crossed) + if (X(crossed) > 640) -4 else 10, ty + 30,
                                        if (X(crossed) > 640) "end" else "start", format(round(nl_utc(crossed), "hours"), "%H:%M")),
    sprintf("<circle cx=\"%.1f\" cy=\"%.1f\" r=\"7\"/>", x[n], y[n]),
    sprintf("<text class=\"thr-t\" x=\"%d\" y=\"%.1f\" text-anchor=\"%s\">Warning threshold, %.2f m</text>", if (left) 68L else 792L, ty - 10, if (left) "start" else "end", g$threshold),
    sprintf("<text class=\"now-t\" x=\"800\" y=\"%.1f\" text-anchor=\"end\">%.2f m at %s</text>", now_y, g$last_value, format(nl_utc(g$last_time), "%H:%M", tz = "UTC")),
    paste(sprintf("<text x=\"%.1f\" y=\"406\"%s>%s</text>", X(hrs), "", ifelse(format(at, "%H") %in% c("00", "01") | seq_along(hrs) == 1L, format(at, "%a %H:%M"), format(at, "%H:%M"))), collapse = ""), "</svg>"))
}

# ---- The shell ---------------------------------------------------------------------------------------------------------------------------

new_look_tabs <- function() list(
  shiny::tabPanel("Now", tags$div(class = "nl nl-now", uiOutput("nl_now_rapid"), uiOutput("nl_now_top"), uiOutput("nl_now_table"), uiOutput("nl_now_rivers"))),
  shiny::tabPanel("Local", tags$div(class = "nl", uiOutput("nl_place_top"), uiOutput("nl_place_time"), uiOutput("nl_place_who"), uiOutput("nl_place_months"))),
  shiny::tabPanel(NL_AREA, tags$div(class = "nl nl-ta", tags$section(class = "nl-hero nl-placehero", uiOutput("nl_ta_say", class = "nl-say"),
      tags$div(class = "nl-bleed", leaflet::leafletOutput("nl_ta_map", width = "100%", height = "100%"), uiOutput("nl_ta_key"))),
    uiOutput("nl_ta_message"), uiOutput("nl_ta_time"), uiOutput("nl_ta_gauges"), uiOutput("nl_ta_who"), uiOutput("nl_ta_spread"), uiOutput("nl_ta_sites"), uiOutput("nl_ta_months"))),
  nl_rapid_tab(),
  nl_explore_tab(),
  shiny::tabPanel("Rivers and rain", tags$div(class = "nl nl-split", tags$section(class = "nl-river", uiOutput("nl_gauge")), tags$section(class = "nl-list", uiOutput("nl_gauge_list")))))

nl_icon <- function(d) HTML(sprintf("<svg width=\"22\" height=\"22\" viewBox=\"0 0 18 18\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" aria-hidden=\"true\">%s</svg>", d))
new_look_header <- function() tagList(tags$header(class = "nl nl-head",
  tags$a(href = "#main-content", class = "nl-brand", `data-view` = "Now", "Flood Intelligence Tool"),
  tags$button(type = "button", class = "nl-tog", `data-nl-tog` = "find", `aria-expanded` = "false", `aria-label` = "Search", nl_icon("<circle cx=\"7.5\" cy=\"7.5\" r=\"5.5\"/><path d=\"M12 12l5 5\"/>")),
  tags$button(type = "button", class = "nl-tog", `data-nl-tog` = "menu", `aria-expanded` = "false", `aria-label` = "Menu", nl_icon("<path d=\"M2 4h14M2 9h14M2 14h14\"/>")),
  tags$nav(`aria-label` = "Main", lapply(NL_TABS, function(v) tags$a(href = "#", `data-view` = v, v, if (v == NL_RAPID) uiOutput("nl_rg_dot", inline = TRUE))), tags$a(href = "#", `data-view` = "Overview", title = "The pages in use today", "Record")),
  tags$div(class = "nl-find", nl_icon("<circle cx=\"7.5\" cy=\"7.5\" r=\"5.5\"/><path d=\"M12 12l5 5\"/>"),
           selectizeInput("nl_find", "Find a geography, target area or gauge", NULL, width = "215px", options = list(placeholder = "Find a target area or gauge", maxOptions = 30L))),
  tags$div(class = "nl-day-pick", selectInput("nl_when", "Day of the statement", c(`Latest statement` = "now"), selectize = FALSE, width = "auto")),
  tags$div(class = "nl-pick", selectInput("nl_kind", "Type of geography", NL_KINDS, selectize = FALSE, width = "auto"), selectInput("nl_place", "Geography", character(), selectize = FALSE, width = "auto"))),
  tags$div(class = "nl nl-then", uiOutput("nl_then")))

new_look_footer <- function() tags$footer(class = "nl nl-foot", uiOutput("nl_read_at", inline = TRUE),
  tags$p("This uses Environment Agency flood and river level data from the real-time data API (Beta). Available under the ",
         tags$a(href = "https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/", "Open Government Licence v3.0", .noWS = "after"),
         ", except where otherwise stated. Flood Guidance Statement: Met Office and Environment Agency. ", HTML("&copy;"), " Crown copyright."))

# Switches the page between the two looks as the tab changes, and handles the day buttons, the phone menu and the links into a place or a gauge.
new_look_js <- function() sub("__TABS__", jsonlite::toJSON(c(NL_TABS, NL_AREA)), fixed = TRUE, r"---(
(function () {
  var TABS = __TABS__;
  function shut() { document.querySelectorAll('[data-nl-tog]').forEach(function (b) { b.setAttribute('aria-expanded', 'false'); document.body.classList.remove('nl-open-' + b.getAttribute('data-nl-tog')); }); }
  function show(v) {
    var on = TABS.indexOf(v) > -1; document.body.classList.toggle('nl-on', on); document.body.classList.toggle('nl-places', v === 'Local'); document.body.classList.toggle('nl-rivers-on', v === 'Rivers and rain'); document.body.classList.toggle('nl-rapid-on', v === 'Rapid guidance'); document.body.classList.toggle('nl-explore-on', v === 'Explore'); shut();
    document.querySelectorAll('.nl-head nav a').forEach(function (a) { if (a.getAttribute('data-view') === (v === 'Target area' ? 'Local' : v)) a.setAttribute('aria-current', 'page'); else a.removeAttribute('aria-current'); });
    if (on) window.scrollTo(0, 0);
  }
  function active() { var a = document.querySelector('#main_tabs li.active a, #main_tabs a.active'); return a ? a.getAttribute('data-value') : 'Now'; }
  document.addEventListener('DOMContentLoaded', function () {
    show(active());
    jQuery(document).on('shiny:connected', function () { Shiny.addCustomMessageHandler('nl_ticks', function (ids) { document.querySelectorAll('.nl-x-main .tk input').forEach(function (b) { b.checked = [].concat(ids).indexOf(b.getAttribute('data-nl-x').slice(5)) > -1; }); }); Shiny.addCustomMessageHandler('nl_show', function (id) { setTimeout(function () { var e = document.getElementById(id); if (e) e.scrollIntoView({block: 'center'}); }, 500); }); });
    // A button in the Explore table is drawn again after it is pressed: the keyboard goes back to it.
    var held = null;
    document.addEventListener('click', function (e) { var b = e.target.closest && e.target.closest('#nl_x_top button, #nl_x_above button, #nl_x_table button'); held = b ? b.getAttribute('data-nl-x') : null; });
    jQuery(document).on('shiny:value', '#nl_x_table, #nl_x_top, #nl_s_grid', function (e) { if (!held) return; var box = e.target; setTimeout(function () { if (document.activeElement && document.activeElement !== document.body) return; box.querySelectorAll('[data-nl-x]').forEach(function (b) { if (b.getAttribute('data-nl-x') === held) b.focus({preventScroll: true}); }); }, 0); });
    document.addEventListener('change', function (e) { var k = e.target.getAttribute && e.target.getAttribute('data-nl-xs'); if (k) Shiny.setInputValue('nl_x', k + '|' + e.target.value, {priority: 'event'}); });
    jQuery(document).on('shown.bs.tab', '#main_tabs a', function (e) { show(jQuery(e.target).attr('data-value')); });
  });
  function mark(m) {      // a symbol on the map opens the list of its target areas, or shuts it
    var box = m.closest('.nl-mapbox'), n = m.getAttribute('data-nl-mark'), open = m.getAttribute('aria-expanded') !== 'true';
    box.querySelectorAll('[data-nl-mark]').forEach(function (g) { g.setAttribute('aria-expanded', open && g === m ? 'true' : 'false'); });
    box.querySelectorAll('.nl-mark-list').forEach(function (l) { l.hidden = !(open && l.getAttribute('data-mark') === n); if (!l.hidden) l.scrollIntoView({block: 'nearest'}); });
  }
  document.addEventListener('keydown', function (e) { var m = (e.key === 'Enter' || e.key === ' ') && e.target.closest && e.target.closest('[data-nl-mark]'); if (m) { e.preventDefault(); mark(m); } });
  document.addEventListener('click', function (e) {
    var t = e.target.closest && e.target.closest('[data-nl-tog]');
    if (t) { var was = t.getAttribute('aria-expanded') === 'true'; shut(); if (!was) { t.setAttribute('aria-expanded', 'true'); document.body.classList.add('nl-open-' + t.getAttribute('data-nl-tog')); } return; }
    var m = e.target.closest && e.target.closest('[data-nl-mark]');
    if (m) { mark(m); return; }
    var d = e.target.closest && e.target.closest('[data-nl-day]');
    if (d) {
      var box = d.closest('.nl-mapbox'), n = d.getAttribute('data-nl-day');
      box.querySelectorAll('.nl-day').forEach(function (g) { if (g.getAttribute('data-day') === n) g.removeAttribute('hidden'); else g.setAttribute('hidden', ''); });
      box.querySelectorAll('[data-nl-day]').forEach(function (b) { b.setAttribute('aria-pressed', b === d ? 'true' : 'false'); });
      box.querySelector('.nl-dayname').textContent = d.getAttribute('data-name');
      return;
    }
    var p = e.target.closest && e.target.closest('[data-nl-rapid]');
    if (p) { e.preventDefault(); if (p.closest('#nl_rg_past')) window.scrollTo(0, 0); Shiny.setInputValue('nl_rapid', p.getAttribute('data-nl-rapid'), {priority: 'event'}); return; }
    var x = e.target.closest && e.target.closest('[data-nl-x]');
    if (x) { Shiny.setInputValue('nl_x', x.getAttribute('data-nl-x'), {priority: 'event'}); return; }
    var g = e.target.closest && e.target.closest('[data-nl-go]');
    if (g) { e.preventDefault(); Shiny.setInputValue('nl_go', g.getAttribute('data-nl-go'), {priority: 'event'}); }
  });
})();
)---")

new_look_css <- function() paste0(r"---(
@font-face { font-family: 'Archivo'; src: url('fonts/archivo.woff2') format('woff2'); font-weight: 100 900; font-display: swap; }
.nl-head, .nl-foot, .nl-then { display: none; }
body.nl-on .app-masthead, body.nl-on .app-nav, body.nl-on .app-subnav, body.nl-on .app-footer, body.nl-on .data-as-of { display: none !important; }
body.nl-on > .container-fluid { display: flex; flex-direction: column; } body.nl-on > .container-fluid > * { flex: none; }
body.nl-on .nl-head { display: flex; } body.nl-on .nl-then { display: block; } body.nl-on .nl-foot { display: block; }
body.nl-on .app-main { max-width: none; width: 100%; padding: 0; }
body.nl-on .demo-ribbon { order: 8; padding-left: var(--nl-side); } body.nl-on .demo-controls { order: 9; margin: 0; padding-left: var(--nl-side); padding-right: var(--nl-side); }
body.nl-on .stale-banner, body.nl-on .gaps-banner { margin: 0; border-width: 0; padding: 12px var(--nl-side); font-family: Archivo, Arial, sans-serif; font-size: 16px; }
:root { --nl-side: clamp(20px, 3.4vw, 48px); --nl-ink: #0B2545; --nl-bg: #FFFFFF; --nl-soft: #44566A; --nl-zero: #6B7988; --nl-rule: #C9D1D9; --nl-tint: #E9EDF0; --nl-track: #F1F3F5; --nl-deep: #0B2545; --nl-deep2: #1B3A60;
        --nl-sev: #B3151F; --nl-alert: #B4540A; --nl-over: #F3B9B4; --nl-hover: #0161BD; }
[data-theme="dark"] { --nl-ink: #EEF2F6; --nl-bg: #0A1522; --nl-soft: #B3C0CD; --nl-zero: #9AA8B6; --nl-rule: #34475C; --nl-tint: #132334; --nl-track: #132334; --nl-deep: #061C38; --nl-sev: #FF8A85; --nl-alert: #FFB067; --nl-over: #6B2A2C; --nl-hover: #8CC8FF; }
body.nl-on { background: var(--nl-bg); }
.nl { font-family: Archivo, Arial, sans-serif; color: var(--nl-ink); background: var(--nl-bg); font-size: 17px; line-height: 1.5; }
.nl * { box-sizing: border-box; } .nl p { margin: 0; font-size: inherit; max-width: none; }
.nl a { color: inherit; } .nl a:hover { color: var(--nl-hover); }
.nl :is(a, button, input, select):focus-visible { outline: 3px solid #FFDD00; outline-offset: 2px; box-shadow: none; }
.nl h1 { margin: 0; font-size: clamp(36px, 4vw, 58px); line-height: 1.04; font-weight: 700; letter-spacing: -.02em; color: inherit; text-wrap: balance; }
.nl h2 { margin: 0 0 6px; font-size: 32px; line-height: 1.1; font-weight: 700; letter-spacing: -.01em; color: inherit; }
.nl h3 { margin: 0 0 4px; font-size: 22px; line-height: 1.2; font-weight: 700; color: inherit; }
.nl .nl-soft { color: var(--nl-soft); } .nl .nl-note { color: var(--nl-soft); font-size: 15px; } .nl .nl-lede { font-size: 21px; line-height: 1.45; max-width: 36em; }
.nl .t-sev { color: var(--nl-sev); } .nl .t-alert { color: var(--nl-alert); } .nl .t-quiet { color: var(--nl-soft); } .nl .t-zero { color: var(--nl-zero); }

.nl-head { flex-wrap: wrap; align-items: center; gap: 12px 28px; padding: 18px var(--nl-side); }
.nl .nl-brand { font-weight: 700; font-size: 19px; text-decoration: none; } .nl-tog { display: none; }
.nl-head nav { display: flex; flex-wrap: wrap; gap: 4px 22px; flex: 1 1 auto; } .nl-head nav a { padding: 10px 0; text-decoration: none; }
.nl-head nav a[aria-current] { font-weight: 600; text-decoration: underline; text-decoration-thickness: 3px; text-underline-offset: 8px; }
.nl-head .form-group { margin: 0; } .nl-head .control-label { position: absolute; width: 1px; height: 1px; overflow: hidden; clip-path: inset(50%); }
.nl-find { display: flex; align-items: center; gap: 10px; border-bottom: 2px solid var(--nl-ink); padding-left: 2px; } .nl-find svg { width: 18px; height: 18px; flex: none; }
.nl.nl-head .nl-find .selectize-control .selectize-input { border: 0 !important; background: transparent !important; box-shadow: none !important; outline: 0; min-height: 42px; padding: 10px 0 !important; font-size: 16px; font-family: inherit; }
[data-theme="dark"] .nl.nl-head .nl-find .selectize-control.single .selectize-input { background-color: transparent !important; }
.nl-find:focus-within { outline: 3px solid #FFDD00; outline-offset: 2px; } .nl-find .selectize-input::after { display: none !important; }
.nl-find .selectize-input input { width: 100% !important; font-size: 16px; color: var(--nl-ink); } .nl-find .selectize-input input::placeholder { color: var(--nl-soft); opacity: 1; }
.nl-pick { display: none; gap: 12px; flex-wrap: wrap; } body.nl-places .nl-pick { display: flex; } body.nl-places .nl-find { display: none; }
body.nl-rivers-on .nl-day-pick { display: none; }
.nl-past { background: #FFDD00; color: #0B2545; padding: 12px var(--nl-side); display: flex; flex-wrap: wrap; gap: 6px 20px; align-items: center; } .nl-past p { flex: 1 1 320px; }
.nl .nl-past a { color: #0B2545; font-weight: 600; padding: 8px 0; } .nl .nl-past a:focus-visible { outline-color: #0B2545; }
.nl.nl-head :is(.nl-pick, .nl-day-pick) select { font-family: inherit; font-size: 16px; height: 44px; min-height: 0; width: auto; max-width: 100%; border: 0; border-bottom: 2px solid var(--nl-ink); border-radius: 0; background: var(--nl-bg) !important; color: var(--nl-ink) !important; box-shadow: none; padding: 0 4px 0 0; appearance: auto; -webkit-appearance: auto; }
.nl.nl-head .nl-pick #nl_place { font-weight: 600; }

.nl-hero { display: flex; flex-wrap: wrap; } .nl-hero > * { min-width: 0; }
.nl-mapbox { flex: 1 1 460px; background: var(--nl-deep); color: #FFFFFF; padding: 36px var(--nl-side) 32px; display: flex; flex-direction: column; gap: 20px; } .nl-mapbox > p { font-weight: 600; }
.nl-map { width: 100%; height: 640px; flex: 1 0 auto; display: block; } .nl-map .near { fill: #24466C; } .nl-map .land { fill: #FFFFFF; } .nl-map :is(.lines, .halo, .focus) { fill: none; stroke-linejoin: round; vector-effect: non-scaling-stroke; }
.nl-map .beyond { opacity: .6; } .nl-map .border { fill: none; stroke: #0B2545; stroke-width: 2.5px; stroke-linejoin: round; vector-effect: non-scaling-stroke; }
.nl-map .shade { fill: #0B2545; fill-opacity: .2; } .nl-map .lines { stroke: #5F7286; stroke-width: 1px; } .nl-map .halo { stroke: #FFFFFF; stroke-width: 7px; } .nl-map .focus { stroke: #0B2545; stroke-width: 3px; } .nl-map .focus.many { stroke-width: 1.5px; }
.nl-where { position: absolute; right: 12px; bottom: 12px; width: 116px; height: 116px; background: #0B2545; border: 2px solid #FFFFFF; } .nl-where .land { fill: #8FA3B7; } .nl-where .spot { fill: #FFDD00; } .nl-where circle { fill: none; stroke: #FFDD00; stroke-width: 3px; vector-effect: non-scaling-stroke; }
.nl .nl-bleed .nl-key { position: absolute; left: 0; bottom: 0; background: #0B2545; color: #FFFFFF; font-size: 14px; line-height: 1.4; padding: 6px 12px; max-width: calc(100% - 140px); }
.nl-map .r-low { fill: #F5D33B; } .nl-map .r-med { fill: #F0902B; } .nl-map .r-high { fill: #C2202A; }
.nl-map [class^="l-"] { fill: none; stroke-width: 6px; vector-effect: non-scaling-stroke; } .nl-map .l-low { stroke: #F5D33B; } .nl-map .l-med { stroke: #F0902B; } .nl-map .l-high { stroke: #C2202A; }
.nl-mark { cursor: pointer; outline: none; } .nl-mark .back { fill: #FFFFFF; stroke: #FFFFFF; stroke-width: 7px; stroke-linejoin: round; } .nl-mark:is(:hover, :focus-visible, [aria-expanded="true"]) .back { stroke: #0B2545; stroke-width: 10px; }
.nl-mark rect { fill: #0B2545; stroke: #FFFFFF; stroke-width: 1.5px; } .nl .nl-mark text { fill: #FFFFFF; font-size: 14px; font-weight: 700; text-anchor: middle; }
.nl-mark-key { display: flex; flex-wrap: wrap; gap: 6px 22px; font-weight: 600; } .nl-mark-key span { display: inline-flex; align-items: center; gap: 8px; } .nl-mapbox .warn-icon { width: 28px; height: auto; flex: none; margin: 0; }
.nl .nl-mapbox .nl-mark-say { font-weight: 400; font-size: 15px; margin: -10px 0 0; }
.nl-mark-list { background: #FFFFFF; color: #0B2545; padding: 14px 16px; max-height: 260px; overflow-y: auto; } .nl .nl-mark-list p { font-weight: 700; margin: 0 0 6px; } .nl-mark-list ul { list-style: none; margin: 0; padding: 0; }
.nl-mark-list li { display: flex; align-items: center; gap: 10px; padding: 8px 0; border-top: 1px solid #C9D2DB; } .nl .nl-mark-list a { color: #0B2545; font-weight: 600; min-width: 0; } .nl-mark-lev { margin-left: auto; text-align: right; font-size: 15px; }
.nl-days { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 4px; }
.nl-days button { font: inherit; font-size: 15px; font-weight: 600; text-align: left; border: 0; border-top: 6px solid var(--c, #8A99A8); border-radius: 0; background: var(--nl-deep2); color: #FFFFFF; padding: 10px 10px 12px; min-height: 64px; cursor: pointer; }
.nl-days button span { display: block; font-weight: 400; } .nl-days button[aria-pressed="true"] { background: #FFFFFF; color: #0B2545; }
.c-vlow, .c-none { --c: #DCEBDD; } .c-low { --c: #F5D33B; } .c-med { --c: #F0902B; } .c-high { --c: #C2202A; } .c-na { --c: #8A99A8; }
.nl-story { flex: 1.15 1 520px; padding: 36px var(--nl-side) 32px clamp(20px, 4vw, 56px); display: flex; flex-direction: column; gap: 24px; } .nl-story .nl-lede { max-width: 34em; }
.nl-three { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); border-top: 2px solid var(--nl-ink); margin-top: 8px; } .nl-three > div { padding: 14px 12px 0 0; }
.nl-three b { display: block; font-size: 68px; line-height: 1; font-weight: 700; } .nl-three span { display: block; font-weight: 600; margin-top: 8px; }
.nl-log { display: grid; grid-template-columns: 5.5em minmax(0, 1fr); gap: 0 12px; margin: 0; }
.nl-log dt, .nl-log dd { margin: 0; padding: 12px 0; border-bottom: 1px solid var(--nl-rule); font-weight: 400; font-size: 17px; line-height: 1.5; } .nl-log dt { font-weight: 600; } .nl-log :nth-last-child(-n+2) { border-bottom: 0; }
.nl-ph, .nl .short { display: none; }

.nl-scroll { overflow-x: auto; }
.nl table { width: 100%; border-collapse: separate; border-spacing: 0; font-size: 17px; color: inherit; }
.nl th, .nl td { border-bottom: 1px solid var(--nl-rule); text-align: left; padding: 14px 12px 14px 0; vertical-align: middle; font-weight: 400; } .nl tbody th { font-weight: 700; }
.nl thead th { border-bottom: 2px solid var(--nl-ink); font-weight: 600; font-size: 15px; vertical-align: bottom; }
.nl td.risk { padding: 3px 3px 3px 0; border-bottom: 0; } .nl-chip { display: block; padding: 14px 12px; font-weight: 600; font-size: 15px; color: #0B2545; }
.nl-chip.vlow, .nl-chip.none { background: #DCEBDD; } .nl-chip.low { background: #F5D33B; } .nl-chip.med { background: #F0902B; } .nl-chip.high { background: #C2202A; color: #FFFFFF; } .nl-chip.na { background: var(--nl-tint); color: var(--nl-soft); font-weight: 400; }
.nl-wide { min-width: 860px; }
.nl-rivers { display: grid; grid-template-columns: repeat(auto-fit, minmax(280px, 1fr)); gap: 32px 40px; } .nl-rivers a { text-decoration: none; display: block; } .nl-rivers strong { font-weight: 600; font-size: 19px; } .nl-rivers p { font-weight: 600; }
.nl svg text { font-size: 15px; fill: var(--nl-soft); font-family: inherit; } .nl svg text.ink { fill: var(--nl-ink); } .nl .thr { fill: none; stroke: var(--nl-sev); stroke-width: 2; stroke-dasharray: 7 5; } .nl .lev { fill: none; stroke: var(--nl-ink); stroke-width: 4; stroke-linejoin: round; stroke-linecap: round; }
.nl-spark { width: 100%; display: block; margin-top: 10px; } .nl-spark .lev { stroke-width: 3; } .nl-spark .thr { stroke-width: 1.5; stroke-dasharray: 5 4; }
.nl :is(.nl-spark, .nl-level) circle { fill: var(--nl-ink); } .nl .nl-level circle.hole { fill: var(--nl-bg); stroke: var(--nl-ink); stroke-width: 3; } .nl .grid { stroke: var(--nl-rule); stroke-width: 1; opacity: .7; } .nl .axis { stroke: var(--nl-ink); stroke-width: 1.5; } .nl .over { fill: var(--nl-over); } .nl-rain rect { fill: #3E8FCC; }
.nl-level text.ink, .nl svg .thr-t, .nl svg .now-t { paint-order: stroke; stroke: var(--nl-bg); stroke-width: 5px; stroke-linejoin: round; } .nl svg .thr-t { fill: var(--nl-sev); font-weight: 600; font-size: 16px; } .nl svg .now-t { fill: var(--nl-ink); font-weight: 700; font-size: 22px; }

.nl.nl-split { display: flex; flex-wrap: wrap; border-top: 1px solid var(--nl-rule); } .nl-split > * { min-width: 0; }
.nl-river { flex: 2.1 1 620px; padding: 40px var(--nl-side) 48px; } .nl-river h1 { font-size: clamp(34px, 3.6vw, 52px); line-height: 1.05; } .nl-river .nl-scroll { direction: rtl; } .nl-charts { min-width: 640px; direction: ltr; } .nl-charts p { font-weight: 600; margin: 0 0 4px; position: sticky; left: 0; width: max-content; } .nl-charts p + svg + p { margin-top: 14px; } .nl-charts svg { width: 100%; display: block; }
.nl-list { flex: 1 1 400px; background: var(--nl-tint); padding: 40px clamp(20px, 2.8vw, 40px) 48px; } .nl-list h2 { font-size: 26px; line-height: 1.15; } .nl-list h3 { margin: 28px 0 6px; font-size: 19px; } .nl-list th, .nl-list td { padding: 13px 10px; } .nl-list tbody th { font-weight: 400; }
.nl-list tr.on > * { background: var(--nl-deep); color: #FFFFFF; font-weight: 700; } .nl-list tr.on a { color: #FFFFFF; text-decoration: none; }

.nl-placehero { background: var(--nl-deep); color: #FFFFFF; } .nl-say { flex: 1.5 1 560px; padding: 56px var(--nl-side); display: flex; flex-direction: column; justify-content: center; gap: 22px; }
.nl .nl-say h1 { font-size: clamp(38px, 4.6vw, 66px); line-height: 1.02; } .nl .nl-say p { font-size: 24px; line-height: 1.4; max-width: 27em; } .nl .nl-say p + p { font-size: 17px; line-height: 1.5; color: #D5DEE8; max-width: none; }
.nl-bleed { flex: 1 1 380px; min-height: 400px; position: relative; } .nl-bleed .nl-map { position: absolute; inset: 0; height: 100%; }
.nl-sec { padding: 56px var(--nl-side) 48px; } .nl-sec.tight { padding-top: 0; } .nl-sec.tint { background: var(--nl-tint); padding-top: 48px; }
.nl-time { min-width: 900px; display: grid; grid-template-columns: 210px minmax(0, 1fr); row-gap: 10px; align-items: center; margin-top: 18px; } .nl-time .lab { font-weight: 600; padding-right: 14px; line-height: 1.25; } .nl-time .lab a { text-decoration: none; } .nl-time .lab a:hover { text-decoration: underline; }
.nl-seven { display: grid; grid-template-columns: repeat(7, minmax(0, 1fr)); font-size: 15px; font-weight: 600; } .nl-seven .nl-chip { padding: 0 0 0 12px; font-size: 17px; line-height: 60px; }
.nl-plot { position: relative; } .nl-plot > u { position: absolute; top: -10px; bottom: 0; border-left: 2px solid var(--nl-ink); z-index: 1; } .nl-plot.end { height: 34px; } .nl-plot.end span { position: absolute; top: 6px; padding-left: 10px; font-weight: 600; font-size: 15px; white-space: nowrap; }
.nl-track { position: relative; height: 40px; background: var(--nl-track); } .nl-track i { position: absolute; top: 0; bottom: 0; min-width: 4px; font-style: normal; font-size: 15px; font-weight: 600; line-height: 40px; padding-left: 10px; overflow: hidden; white-space: nowrap; color: #0B2545; } .nl-track i.slim { padding: 0; }
.nl-track .v1 { background: #8E0F1A; color: #FFFFFF; } .nl-track .v2 { background: #E8604A; } .nl-track .v3 { background: #F0902B; }
.nl-two { display: flex; flex-wrap: wrap; gap: 48px 72px; } .nl-two > * { min-width: 0; } .nl-two > :first-child { flex: 1 1 520px; } .nl-two > :last-child { flex: 1 1 480px; } .nl-two h2 { margin-bottom: 18px; } .nl-two td, .nl-two th { padding: 12px 12px 12px 0; }
.nl .nl-big { font-size: 80px; line-height: 1; font-weight: 700; letter-spacing: -.03em; } .nl .nl-of { margin: 8px 0 22px; font-size: 19px; max-width: 30em; }
.nl-bar { display: flex; height: 56px; font-weight: 600; line-height: 56px; margin-bottom: 14px; } .nl-bar span { padding-left: 14px; min-width: 0; white-space: nowrap; overflow: hidden; } .nl-bar .in { background: var(--nl-deep); color: #FFFFFF; } .nl-bar .out { background: #C9D1D9; color: #0B2545; }
[data-theme="dark"] .nl-bar .in { background: #2C5C93; }
.nl-months { display: grid; grid-template-columns: repeat(12, minmax(0, 1fr)); gap: 8px; align-items: end; margin-top: 24px; text-align: center; font-size: 15px; } .nl-months i { display: block; background: var(--nl-ink); margin: 4px 0 8px; } .nl-months .now i { background: var(--nl-hover); } .nl-months b { font-weight: 600; }
.nl-foot { background: var(--nl-deep); color: #FFFFFF; padding: 24px var(--nl-side); font-size: 15px; } .nl-read { display: flex; flex-wrap: wrap; gap: 8px 40px; } .nl-read span:last-child { flex: 1 1 auto; text-align: right; } .nl-foot a, .nl-foot a:hover { color: inherit; } .nl .nl-foot p, .nl-foot p { font-size: 13px; color: #B9C6D4; margin-top: 10px; }

.nl-ta .nl-placehero > .nl-say { flex: 1 1 520px; gap: 20px; padding-top: 44px; padding-bottom: 44px; } .nl-ta .nl-say h1 { font-size: clamp(34px, 4vw, 58px); overflow-wrap: anywhere; } .nl .nl-say p.nl-crumb { font-size: 16px; color: #D5DEE8; } .nl .nl-say p.nl-crumb + h1 { margin-top: -8px; }
.nl .nl-say .nl-crumb a:hover, .nl .nl-say p a:hover { color: #FFFFFF; } .nl-state { align-self: flex-start; font-weight: 700; font-size: 20px; padding: 10px 16px; color: #0B2545; background: #C9D1D9; } .nl-state.v1 { background: #C2202A; color: #FFFFFF; } .nl-state.v2 { background: #E8604A; } .nl-state.v3 { background: #F0902B; }
.nl-ta .nl-rivers { grid-template-columns: repeat(auto-fill, minmax(280px, 1fr)); }
.nl-ta .nl-bleed { flex: 1.25 1 560px; min-height: 560px; background: #E4E7EA; isolation: isolate; overflow: hidden; display: flex; flex-direction: column; } .nl-ta .nl-bleed .leaflet { flex: 1 1 auto; height: auto !important; } .nl-ta .nl-bleed .nl-where { top: 12px; bottom: auto; z-index: 1001; } .nl-ta .nl-bleed .nl-key { position: static; max-width: none; padding: 8px 12px; display: flex; flex-wrap: wrap; gap: 4px 16px; } .nl-key i { display: inline-block; width: 14px; height: 14px; margin-right: 6px; vertical-align: -2px; border: 1px solid #FFFFFF; }
.nl-msg p { font-size: 19px; line-height: 1.55; } .nl-msg p + p { margin-top: 12px; } .nl-who { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 24px 40px; } .nl .nl-who h3 { font-size: 17px; color: var(--nl-soft); font-weight: 600; margin-bottom: 8px; } .nl-who p { font-size: 19px; font-weight: 600; } .nl-who p span { font-weight: 400; color: var(--nl-soft); }
.nl-band { display: flex; height: 56px; margin-bottom: 10px; } .nl-band span { padding-left: 12px; font-weight: 600; line-height: 56px; white-space: nowrap; overflow: hidden; min-width: 0; } .nl-facts th { font-weight: 400 !important; } .nl .nl-facts td { font-weight: 700; font-size: 20px; text-align: right; padding-right: 0; }
.nl .nl-lead { font-size: 20px; max-width: 46em; } .nl h3 + p.nl-soft { margin-bottom: 18px; } .nl-hist { display: grid; grid-template-columns: repeat(10, minmax(0, 1fr)); gap: 6px; align-items: end; text-align: center; font-size: 15px; min-height: 212px; } .nl-hist b { font-weight: 600; } .nl-hist i { display: block; background: var(--nl-ink); margin: 4px 0 8px; } .nl-hist i.on { background: var(--nl-hover); }
.nl-imd { min-width: 760px; } .nl .nl-imd :is(td, th:not(:first-child)) { text-align: right; padding-left: 12px; } .nl-imd th:first-child { width: 28%; } .nl details summary { cursor: pointer; font-weight: 600; padding: 12px 0; text-decoration: underline; }

@media (max-width: 640px) {
  .nl-ta .nl-placehero > .nl-say { flex: none; padding: 32px 20px; } .nl-ta .nl-bleed { flex: none; min-height: 380px; } .nl-ta .nl-where { width: 84px; height: 84px; } .nl-hist { gap: 3px; font-size: 13px; } .nl .nl-lead, .nl-msg p { font-size: 17px; } .nl-band { font-size: 14px; }
  .nl-head { gap: 0 16px; padding: 14px 20px; flex-wrap: wrap; } .nl .nl-brand { flex: 1 1 auto; font-size: 17px; } .nl-tog { display: flex; align-items: center; justify-content: center; width: 44px; height: 32px; border: 0; background: transparent; color: inherit; padding: 0; margin-right: -10px; }
  .nl-head nav, body.nl-on .nl-find { display: none; flex-basis: 100%; } body.nl-open-menu .nl-head nav { display: grid; padding-top: 10px; } body.nl-open-find .nl-head .nl-find { display: flex; margin-top: 12px; } .nl-find .shiny-input-container { width: 100% !important; }
  body.nl-places .nl-pick, .nl-day-pick { flex-basis: 100%; margin-top: 8px; }
  .nl h2 { font-size: 24px; } .nl .nl-lede { font-size: 18px; } .nl-sec { padding: 32px 20px; } .nl-sec.tint { padding-top: 32px; }
  .nl-now .nl-hero { flex-direction: column; } .nl-story { display: contents; } .nl .nl-story > * { margin: 0 20px; } .nl-now .nl-hero > .nl-mapbox { order: 4; flex: none; padding: 16px 20px 20px; gap: 14px; }
  .nl-story > .s1 { order: 1; font-size: 15px; padding-top: 8px; } .nl-story > h1 { order: 2; font-size: 38px; letter-spacing: -.03em; } .nl .nl-story > .s3 { order: 3; margin: 18px 20px 24px; } .nl-story > .nl-lede, .nl-story .s3 .nl-soft, .nl .long, .nl .nl-soft-w { display: none; } .nl .short { display: block; } .nl .short.after { display: inline; font-weight: 400; }
  .nl-story .s5 { order: 6; padding-bottom: 28px; } .nl-ph { display: block; order: 5; padding: 22px 20px; } .nl-now #nl_now_table, .nl-now #nl_now_rivers { display: none !important; }
  .nl-three { margin-top: 0; } .nl-three b { font-size: 46px; } .nl-three span { margin-top: 2px; font-size: 15px; } .nl-map { height: 385px; } .nl-mark { transform: scale(1.35); } .nl-days { gap: 3px; } .nl-days button { padding: 6px 2px; min-height: 48px; text-align: center; } .nl-days button span, .nl-days button em { display: none; }
  .nl-log { display: block; } .nl-log dt { float: left; border: 0; margin-right: 6px; } .nl .nl-log dd { border-bottom: 1px solid var(--nl-rule); } .nl .nl-log dd:last-child { border: 0; }
  .nl-say { padding: 32px 20px; flex-basis: auto; } .nl .nl-say p { font-size: 20px; } .nl .nl-say p + p { font-size: 16px; } .nl-placehero { flex-direction: column; } .nl-bleed { flex: none; min-height: 320px; }
  .nl-time { min-width: 0; grid-template-columns: minmax(0, 1fr); row-gap: 6px; } .nl-time > span:empty { display: none; } .nl-time .lab { margin-top: 6px; } .nl-seven { font-size: 12px; } .nl-seven .nl-chip { padding-left: 4px; font-size: 12px; line-height: 44px; white-space: nowrap; overflow: hidden; } .nl-track { height: 30px; } .nl-track i { line-height: 30px; font-size: 13px; padding-left: 5px; } .nl-plot > u { top: 0; }
  .nl .nl-big { font-size: 60px; } .nl-two > * { flex-basis: 100% !important; } .nl-bar { font-size: 15px; } .nl-months { gap: 3px; font-size: 13px; } .nl-river { padding: 24px 20px 32px; flex-basis: 100%; } .nl-river h1 { font-size: 34px; } .nl-list { flex-basis: 100%; }
  .nl-read span:last-child { text-align: left; }
}
)---", nl_rapid_css(), nl_explore_css())

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `app` holds what app_server.R already has: current_statement, recent (the statements list), inforce and data_version (reactives), and read_at (a function of a feed's name).
new_look_server <- function(input, output, session, app) {
  quiet <- function(expr) tryCatch(expr, error = function(e) NULL)
  tbl <- function(expr) quiet(as.data.table(expr))
  DAY <- 1:5
  demo <- isTRUE(get0("DEMO_MODE", ifnotfound = FALSE))
  strip <- function(x) if (demo) sub("^Demo ", "", x) else x
  clock <- function(t, how = "%H:%M") format(nl_utc(t), how, tz = "UTC")
  today <- function() as.Date(nl_utc())

  # The day picker. A statement chosen there stands in for the current one on Now and Local, and the warnings are those in force that day. NULL means the latest.
  # The rivers are always live.
  days <- reactive({ app$data_version(); d <- tbl(fetch_statement_days()); if (is.null(d) || nrow(d) == 0L) { d <- copy(as.data.table(app$recent())); if (nrow(d) == 0L) NULL else d } else d })
  then <- reactive({
    id <- suppressWarnings(as.integer(input$nl_when %||% "now")); d <- days(); cur <- app$current_statement(); if (is.na(id) || is.null(d) || (!is.null(cur) && id == as.integer(cur$statement_id))) return(NULL)
    d <- as.data.frame(d); d <- d[d$statement_id %in% id, , drop = FALSE]; if (nrow(d) == 0L) NULL else as.list(d[1L, , drop = FALSE])
  })
  stmt     <- reactive(then() %||% app$current_statement())
  then_day <- reactive({ s <- then(); if (is.null(s)) NULL else as.Date(as_utc(s$issued_at)) })
  inforce  <- reactive({ d <- then_day(); if (is.null(d)) app$inforce() else { app$data_version(); nl_past_with_live(nl_inforce_past(tbl(fetch_in_force_on(d))), app$inforce(), as.POSIXct(format(d + 1L), tz = "UTC")) } })
  observe({ cur <- app$current_statement(); ch <- nl_day_choices(days(), if (is.null(cur)) NA else as.integer(cur$statement_id)); if (!is.null(cur)) names(ch$Latest) <- paste0("Latest, ", nl_day(as.Date(as_utc(cur$issued_at)), "%a %d %b"))
    was <- isolate(input$nl_when) %||% "now"; updateSelectInput(session, "nl_when", choices = ch, selected = if (was %in% unlist(ch)) was else "now") })
  output$nl_then <- renderUI({
    d <- then_day(); if (is.null(d)) return(NULL); f <- app$inforce(); n <- if (is.null(f)) rep(NA_integer_, 3L) else vapply(1:3, function(l) length(unique(f$flood_area_id[f$severity_level == l])), integer(1))
    tags$div(class = "nl-past", role = "status", tags$p(tags$strong(if (identical(input$main_tabs, "Rivers and rain")) "Rivers and rain are shown as they are now, not on the day you chose." else if (identical(input$main_tabs, NL_RAPID)) "This page shows guidance in force now, not on the day you chose." else sprintf("You are looking back at %s, not at today.", nl_day(d, "%A %d %B %Y"))),
      " ", if (anyNA(n)) "The warnings in force now could not be read." else sub("^Nothing is in force", "Nothing is in force now", sub(" in force\\.$", " in force now.", nl_inforce_sentence(n)))), tags$a(href = "#", `data-nl-go` = "when|now", "Back to the latest"))
  })

  sid        <- reactive({ s <- stmt(); if (is.null(s)) NULL else as.integer(s$statement_id) })
  # The five days: day 1 is the day of issue.
  dates      <- reactive({ s <- stmt(); if (is.null(s)) rep(as.Date(NA), 5L) else as.Date(as_utc(s$issued_at)) + 0:4 })
  all_polys  <- reactive({ app$data_version(); id <- sid(); lapply(DAY, function(d) if (is.null(id)) NULL else quiet(fetch_risk_polygons(id, d))) })
  day_polys  <- reactive(lapply(all_polys(), nl_england))      # England only
  map_polys  <- reactive(lapply(day_polys(), function(p) if (demo) quiet(nl_round_demo(p)) else p))
  day_ranks  <- reactive(vapply(day_polys(), nl_poly_rank, integer(1)))
  # The Flood Forecasting Centre's own words can name a higher risk than any here, when it is in Wales.
  higher_outside <- reactive({ a <- vapply(all_polys(), nl_poly_rank, integer(1)); r <- day_ranks(); !anyNA(a) && !anyNA(r) && max(a) >= 2L && max(a) > max(r) })
  areas_of   <- function(id) lapply(DAY, function(d) if (is.null(id)) NULL else tbl(fetch_ea_areas_for_statement(id, d)))
  # The target area table is written after the polygons. When the statement has risk polygons and the table has no row for any day, it has not been written: not known.
  day_areas  <- reactive({ app$data_version(); a <- areas_of(sid()); r <- day_ranks(); if (sum(vapply(a, NROW, integer(1))) == 0L && any(r > 1L, na.rm = TRUE)) rep(list(NULL), 5L) else a })
  worst_day  <- reactive({ r <- day_ranks(); if (all(is.na(r))) 1L else which.max(ifelse(is.na(r), -1L, r)) })

  # ---- places: for each kind, the places and the target areas in them, in the forum columns so that one set of functions serves all four
  links_of <- function(kind) {
    app$data_version()
    switch(kind,
      lrf   = tbl(fetch_lrf_links()),
      ctyua = { l <- tbl(fetch_ctyua_links()); if (is.null(l)) NULL else setnames(copy(l), c("ctyua_id", "ctyua_name"), c("lrf_id", "lrf_name")) },
      const = { l <- tbl(fetch_area_constituency_links()); if (is.null(l)) NULL else l[, .(ea_area_code, lrf_id = constituency_id, lrf_name = constituency_name, intersection_pct = share_of_area_in_constituency)] },
      ea    = { l <- tbl(fetch_area_owners()); if (is.null(l)) NULL else l[!is.na(ea_area) & nzchar(ea_area), .(ea_area_code = area_id, lrf_id = ea_area, lrf_name = ea_area, intersection_pct = 1)] })
  }
  links <- lapply(stats::setNames(nm = unname(NL_KINDS)), function(k) reactive(links_of(k)))
  places_of <- function(kind) {
    l <- links[[kind]](); if (is.null(l) || nrow(l) == 0L) return(NULL)
    p <- unique(as.data.frame(l)[, c("lrf_id", "lrf_name")]); p <- p[!is.na(p$lrf_id) & !is.na(p$lrf_name), , drop = FALSE]; names(p) <- c("lrf_id", "name")
    p$name <- if (kind == "lrf") nl_short_name(p$name) else strip(as.character(p$name)); p$lrf_id <- as.character(p$lrf_id)
    p <- p[!duplicated(p$lrf_id), , drop = FALSE]; p[order(p$name), , drop = FALSE]
  }
  # Every forum with what is in force and its risk on each day, the most serious first. NULL when the forums could not be read.
  forums <- reactive({
    p <- places_of("lrf"); if (is.null(p)) return(NULL)
    r <- lrf_rollup(inforce(), NULL, links$lrf(), p)
    for (d in DAY) r[[paste0("d", d)]] <- nl_place_ranks(day_areas()[[d]], links$lrf(), r$lrf_id)
    m <- as.matrix(r[paste0("d", DAY)]); m[is.na(m)] <- -1L
    r[order(-ifelse(is.na(r$severe), 0L, r$severe), -apply(m, 1L, max), -rowSums(m), -ifelse(is.na(r$warnings), 0L, r$warnings), -ifelse(is.na(r$alerts), 0L, r$alerts), r$name), , drop = FALSE]
  })
  # How the statement moved each forum's risk from the one before it.
  moves <- reactive({
    fo <- forums(); id <- sid(); x <- as.data.frame(days()); if (is.null(fo) || is.null(id) || nrow(x) == 0L) return(NULL)
    x <- x[!is.na(x$statement_id) & x$statement_id < id, , drop = FALSE]; if (nrow(x) == 0L) return(NULL)
    was <- x[which.max(x$statement_id), ]; a <- areas_of(as.integer(was$statement_id)); if (sum(vapply(a, NROW, integer(1))) == 0L) return(NULL)
    m <- vapply(DAY, function(d) nl_place_ranks(a[[d]], links$lrf(), fo$lrf_id), integer(nrow(fo))); n <- as.matrix(fo[paste0("d", DAY)]); if (anyNA(m) || anyNA(n)) return(NULL)
    nl_moves(matrix(n, ncol = 5L), matrix(m, ncol = 5L), dates(), as.Date(as_utc(was$issued_at)) + 0:4, fo$name)
  })
  forum_of <- reactive({ l <- links$lrf(); if (is.null(l)) return(NULL); l <- as.data.frame(l); l <- l[order(-ifelse(is.na(l$intersection_pct), 0, l$intersection_pct)), ]; l <- l[!duplicated(l$ea_area_code), ]; stats::setNames(nl_short_name(l$lrf_name), l$ea_area_code) })

  words <- function(severe, warnings, alerts) {      # "2 alerts, 1 severe", with only the severe and the warnings picked out
    if (anyNA(c(severe, warnings, alerts))) return(tags$span(class = "t-quiet", "Not available"))
    if (severe + warnings + alerts == 0L) return(tags$span(class = "t-quiet", "Nothing in force"))
    p <- list(if (alerts > 0L) sprintf("%d %s", alerts, nl_plural(alerts, "alert")), if (warnings > 0L) tags$strong(class = "t-sev", sprintf("%d %s", warnings, nl_plural(warnings, "warning"))), if (severe > 0L) tags$strong(class = "t-sev", sprintf("%d severe", severe)))
    p <- Filter(Negate(is.null), p); HTML(paste(vapply(p, as.character, ""), collapse = ", "))
  }

  # ---- Now --------------------------------------------------------------------------------------------------------------------------------
  mark_pts <- local({ had <- pts <- NULL; function(ids) { ids <- sort(unique(as.character(ids))); if (length(ids) == 0L) return(NULL); if (!identical(ids, had)) { p <- quiet(area_marker_points(fetch_area_shapes(ids))); if (is.null(p) || nrow(p) == 0L) return(NULL); pts <<- p; had <<- ids }; pts } })      # worked out again only when the target areas change
  marks <- reactive({ f <- inforce(); if (is.null(f)) return(NULL); f <- as.data.frame(f); f <- f[f$severity_level %in% 1:3, , drop = FALSE]; quiet(nl_marks(f, mark_pts(f$flood_area_id))) })
  mark_note <- function(f, mk, gone, on) {      # the key, what a symbol opens, and what could not be marked
    if (is.null(f)) return(tags$p(class = "nl-mark-say", if (gone) "The warnings in force that day could not be read, so none are marked." else "The warnings in force could not be read, so none are marked. Something may be in force."))
    if (!any(f$severity_level %in% 1:3)) return(NULL)
    if (is.null(mk)) return(tags$p(class = "nl-mark-say", "The alerts and warnings could not be placed on the map."))
    left <- attr(mk, "unplaced"); many <- anyDuplicated(mk$group) > 0L
    tagList(lapply(unique(mk$group), function(g) { k <- which(mk$group == g); tags$div(class = "nl-mark-list", `data-mark` = g, hidden = NA, tags$p(paste0(nl_mark_words(mk$level[k]), if (gone) " that day" else " in force")),
        tags$ul(lapply(k, function(i) tags$li(warning_icon(c("severe", "warning", "alert")[mk$level[i]]), tags$a(href = "#", `data-nl-go` = paste0("area|", mk$code[i]), mk$name[i]), tags$span(class = "nl-mark-lev", nl_cap(NL_MARK_WORD[mk$level[i]])))))) }),
      if (nrow(mk) > 0L) tags$div(class = "nl-mark-key", tags$span(warning_icon("alert"), "Alert"), tags$span(warning_icon("warning"), "Warning"), tags$span(warning_icon("severe"), "Severe")),
      tags$p(class = "nl-mark-say", paste0(if (nrow(mk) > 0L) paste0(if (gone) paste("Symbols show what was in force on", nl_day(on)) else "Symbols show what is in force now", ", whichever forecast day you choose. Select one for its target area", if (many) "s. A number means several are close together" else "", "."),
        if (left > 0L) sprintf("%s%s target %s in force could not be placed: no boundary is held.", if (nrow(mk) > 0L) " " else "", nl_cap(nl_word(left)), nl_plural(left, "area")) else "")))
  }

  output$nl_now_top <- renderUI({
    s <- stmt(); r <- day_ranks(); fo <- forums(); w <- worst_day(); f <- inforce(); past <- then_day(); gone <- !is.null(past); on <- if (gone) past else today(); top <- if (all(is.na(r))) NA else max(r, na.rm = TRUE)
    at <- if (is.null(fo) || is.na(top) || top < 2L) NULL else fo$name[apply(as.matrix(fo[paste0("d", DAY)]) == top, 1L, function(v) any(v, na.rm = TRUE))]
    upd <- if (gone) FALSE else quiet(fetch_rfg_updates()); cur <- if (is.null(upd) || gone) NULL else rfg_current(upd); tot <- if (is.null(cur)) NULL else quiet(rfg_totals(fetch_rfg_exposure(cur$update_key)))
    under <- if (is.null(tot) || nrow(tot) == 0L) NA else if (!is.na(tot$people_valid[1L])) tot$people_valid[1L] else tot$people[1L]
    ch <- if (!gone) nl_changes(s, moves(), upd, f, forum_of = forum_of(), rfg_people = under) else
      nl_changes(s, moves(), FALSE, if (is.null(f)) NULL else transform(f, severity_level = issued_level), now = as.POSIXct(format(past + 1L), tz = "UTC"), hours = 24, forum_of = forum_of())
    n <- if (is.null(f)) rep(NA_integer_, 3L) else vapply(1:3, function(l) length(unique(f$flood_area_id[f$severity_level == l])), integer(1))
    count <- function(v, long, short, tone) tags$div(tags$b(class = if (is.na(v)) "t-quiet" else if (v == 0L) "t-zero" else tone, if (is.na(v)) "-" else nl_num(v)), tags$span(class = "long", if (is.na(v)) paste0(long, "s, not read") else nl_plural(v, long)), tags$span(class = "short", short))
    hit <- if (is.null(fo) || anyNA(fo$severe)) NA_integer_ else sum(fo$severe + fo$warnings + fo$alerts > 0L); read <- app$read_at("inforce")
    mk <- marks(); svg <- quiet(nl_map(map_polys(), w, NULL, "now", if (is.null(mk) || nrow(mk) == 0L) "Map of England shaded by forecast flood risk for the chosen day" else "Map of England shaded by forecast flood risk for the chosen day, with symbols where alerts and warnings are in force", marks = nl_mark_svg(mk))); inf <- if (is.null(fo) || is.na(hit)) NULL else fo[fo$severe + fo$warnings + fo$alerts > 0L, , drop = FALSE]
    tags$section(class = "nl-hero",
      tags$div(class = "nl-mapbox", tags$p(tags$span(class = "nl-soft-w", "Flood risk forecast for "), tags$span(class = "nl-dayname", `aria-live` = "polite", nl_day(dates()[w]))),
        if (is.null(svg)) tags$p("The map could not be drawn.") else tagList(svg, mark_note(f, mk, gone, on)),
        if (anyNA(r)) tags$p(style = "font-weight:400", "The forecast could not be read for every day. White does not mean low risk on a day marked Not read."),
        tags$div(class = "nl-days", role = "group", `aria-label` = "Forecast day", lapply(DAY, function(i) tags$button(type = "button", class = paste0("c-", if (is.na(r[i])) "na" else NL_RISK_CLASS[r[i] + 1L]), `data-nl-day` = i, `data-name` = nl_day(dates()[i]),
          `aria-pressed` = if (i == w) "true" else "false", `aria-label` = paste0(nl_day(dates()[i]), ", ", if (is.na(r[i])) "not read" else NL_RISK_WORD[r[i] + 1L]), if (is.na(dates()[i])) paste("Day", i) else tagList(format(dates()[i], "%a"), tags$em(style = "font-style:normal", sub("^0", "", format(dates()[i], "%d")))), tags$span(if (is.na(r[i])) "Not read" else NL_RISK_WORD[r[i] + 1L]))))),
      tags$div(class = "nl-story",
        tags$p(class = "nl-soft s1", sprintf("%s. ", nl_day(on, if (gone) "%A %d %B %Y" else "%A %d %B")), tags$span(class = "long", if (is.null(s)) "The latest Flood Guidance Statement could not be read." else sprintf("Flood Guidance Statement %s, issued %s.", s$statement_id, fmt_statement_time(s$issued_at, if (as.Date(as_utc(s$issued_at)) == on) "%H:%M" else "%a %d %b %H:%M"))), if (demo) " Invented data, for demonstration."),
        tags$h1(nl_headline(r, dates(), at, if (is.null(fo)) NA else nrow(fo), if (gone) NULL else today())),
        if (!is.null(s) && !is.na(s$headline) && nzchar(s$headline)) tags$p(class = "nl-lede", s$headline),
        if (higher_outside()) tags$p(class = "nl-soft", "The statement also covers Wales, where its risk is higher. Everything else on this page is for England."),
        tags$div(class = "s3", tags$div(class = "nl-three", count(n[3L], "flood alert", "alerts", "t-alert"), count(n[2L], "flood warning", "warnings", "t-sev"), count(n[1L], "severe flood warning", "severe", "t-sev")),
          tags$p(class = if (is.null(f)) "" else "nl-soft", style = "margin-top:24px", if (is.null(f)) (if (gone) "The warnings in force that day could not be read. Something may have been in force." else "The warnings in force could not be read. Something may be in force.") else
            paste0(if (gone) paste("In force at some time on", nl_day(on)) else "In force", if (gone || is.null(read)) "" else paste(" at", clock(read)), if (is.na(hit) || is.null(fo) || sum(n) == 0L) "" else sprintf(", across %s of %s forums", nl_word(hit), nl_word(nrow(fo))), ".", if (gone && n[1L] > 0L) " A warning that was severe at any stage counts as severe." else ""))),
        tags$div(class = "s5", tags$h3(if (gone) "What changed that day" else "What changed since yesterday"),
          if (nrow(ch$rows) > 0L) tags$dl(class = "nl-log", lapply(seq_len(nrow(ch$rows)), function(i) tagList(tags$dt(format(ch$rows$at[i], if (as.Date(ch$rows$at[i]) == on) "%H:%M" else "%a %H:%M", tz = "UTC")), tags$dd(ch$rows$text[i])))),
          if (nrow(ch$rows) == 0L && length(ch$unread) == 0L) tags$p("Nothing has changed."),
          if (ch$more > 0L) tags$p(class = "nl-note", sprintf("And %d more.", ch$more)),
          if (length(ch$unread) > 0L) tags$p(class = "nl-note", sprintf("Not read: %s.", nl_list(ch$unread))),
          if (gone) tags$p(class = "nl-note", "Rapid flood guidance is not included for past days."))),
      tags$div(class = "nl-ph", tags$h2(if (gone) "Forums with warnings that day" else "Forums with warnings in force"),
        if (is.null(inf)) tags$p("The warnings in force could not be read.") else if (nrow(inf) == 0L) tags$p(if (gone) "No forum had a warning or alert in force." else "No forum has a warning or alert in force.") else tags$table(tags$tbody(lapply(seq_len(nrow(inf)), function(i)
          tags$tr(tags$th(scope = "row", tags$a(href = "#", `data-nl-go` = paste0("lrf|", inf$lrf_id[i]), inf$name[i])), tags$td(words(inf$severe[i], inf$warnings[i], inf$alerts[i]))))))))
  })

  output$nl_now_table <- renderUI({
    fo <- forums()
    if (is.null(fo)) return(tags$section(class = "nl-sec", tags$h2("The forums"), tags$p("The Local Resilience Forums could not be read, or job 41 has not run.")))
    risk <- as.matrix(fo[paste0("d", DAY)]); known <- !all(is.na(risk)); med <- if (known) sum(apply(risk, 1L, function(v) any(v >= 3L, na.rm = TRUE))) else NA
    title <- if (!known) "The forums, with no forecast" else if (med == 0L) "No forum reaches Medium risk" else sprintf("%s of %s forums %s Medium risk or above", nl_cap(nl_word(med)), nl_word(nrow(fo)), if (med == 1L) "reaches" else "reach")
    chip <- function(v) tags$td(class = "risk", tags$span(class = paste("nl-chip", if (is.na(v)) "na" else NL_RISK_CLASS[v + 1L]), if (is.na(v)) "Not read" else NL_RISK_WORD[v + 1L]))
    tags$section(class = "nl-sec", style = "padding-bottom:24px", tags$h2(title), tags$p(class = "nl-soft", style = "margin-bottom:20px", "Highest forecast risk over the target areas in each Local Resilience Forum. Open a forum for its full page."),
      tags$div(class = "nl-scroll", tags$table(class = "nl-wide",
        tags$thead(tags$tr(tags$th(scope = "col", style = "width:18%", "Forum"), tags$th(scope = "col", style = "width:22%", if (is.null(then_day())) "In force now" else "In force that day"),
                           lapply(DAY, function(i) tags$th(scope = "col", style = "width:12%", if (is.na(dates()[i])) paste("Day", i) else nl_day(dates()[i], "%a %d"))))),
        tags$tbody(lapply(seq_len(nrow(fo)), function(i) tags$tr(tags$th(scope = "row", tags$a(href = "#", `data-nl-go` = paste0("lrf|", fo$lrf_id[i]), fo$name[i])),
          tags$td(words(fo$severe[i], fo$warnings[i], fo$alerts[i])), lapply(DAY, function(d) chip(fo[[paste0("d", d)]][i]))))))))
  })

  # ---- Rivers ------------------------------------------------------------------------------------------------------------------------------
  board  <- reactive({ invalidateLater(120000, session); app$data_version(); tbl(fetch_threshold_board()) })
  gauges <- reactive(nl_gauges(board()))
  traces <- reactive({ g <- gauges(); if (is.null(g) || nrow(g) == 0L) return(list()); d <- tbl(fetch_level_traces(utils::head(g$measure_uri, 300L))); if (is.null(d) || nrow(d) == 0L) list() else split(d, d$measure_uri) })
  no_board <- "The river levels could not be read, so their state is unknown."

  output$nl_now_rivers <- renderUI({
    if (!is.null(then_day())) return(NULL)      # the rivers are live only
    g <- nl_by_river(gauges())
    tags$section(class = "nl-sec", style = "padding-top:40px", tags$h2(style = "margin-bottom:20px", "Rivers closest to a warning threshold"),
      if (is.null(g)) tags$p(no_board) else if (nrow(g) == 0L) tags$p("No gauge with a threshold has a recent reading.") else tagList(
        tags$div(class = "nl-rivers", lapply(seq_len(min(3L, nrow(g))), function(i) tags$a(href = "#", `data-nl-go` = paste0("gauge|", g$measure_uri[i]), tags$strong(g$name[i]),
          tags$p(class = paste0("t-", nl_gauge_tone(g$headroom[i], g$rate[i])), paste0(nl_headroom_text(g$headroom[i]), ", ", nl_rate_text(g$rate[i]))),
          nl_spark(traces()[[g$measure_uri[i]]], g$threshold[i], g$name[i])))),
        tags$p(class = "nl-note", style = "margin-top:14px", "Last 24 hours. The dashed line is the warning threshold.")))
  })

  picked_gauge <- reactiveVal(NULL)
  gauge <- reactive({ g <- gauges(); if (is.null(g) || nrow(g) == 0L) return(NULL); k <- match(picked_gauge() %||% "", g$measure_uri); as.list(g[if (is.na(k)) 1L else k, , drop = FALSE]) })
  rain_near <- reactive({
    g <- gauge(); if (is.null(g)) return(NULL); r <- quiet(rain_prepare(as.data.table(fetch_rain_gauges(RAIN_MAX_READING)))); if (is.null(r)) return(list(why = "The rain gauges could not be read."))
    p <- tbl(fetch_gauge_position(g$measure_uri)); if (is.null(p) || nrow(p) == 0L || is.na(p$lat[1L])) return(list(why = "This gauge has no position, so the nearest rain gauge is not known."))
    near <- nl_near_rain(r, as.numeric(p$lat[1L]), as.numeric(p$long[1L])); if (is.null(near)) return(list(why = "No rain gauge within 30 km has a usable reading."))
    h <- tbl(fetch_rain_hours(near$measure_uri, RAIN_MAX_READING)); list(near = near, hours = h, why = if (is.null(h) || nrow(h) == 0L) "The hourly rain could not be read.")
  })
  output$nl_gauge <- renderUI({
    g <- gauge(); if (is.null(g)) return(tagList(tags$h1("Rivers"), tags$p(class = "nl-lede", if (is.null(gauges())) no_board else "No gauge with a threshold has a recent reading.")))
    age <- round(as.numeric(difftime(Sys.time(), g$last_time, units = "mins"))); f <- app$inforce(); tr <- traces()[[g$measure_uri]]; rn <- rain_near()
    crossed <- if (g$headroom <= 0) nl_crossed(tr, g$threshold) else as.POSIXct(NA)
    here <- if (is.null(f)) INFORCE_UNKNOWN else { k <- which(f$flood_area_id == g$area_id & f$severity_level %in% 1:3); if (length(k) == 0L) "Nothing is in force for its target area." else sprintf("%s in force for its target area.", IN_FORCE_LABELS[[as.character(min(f$severity_level[k]))]]) }
    title <- if (g$headroom > 0) sprintf("%s is %s its threshold", g$name, nl_headroom_text(g$headroom)) else if (!is.na(crossed)) sprintf("%s passed its threshold at about %s", g$name, format(round(nl_utc(crossed), "hours"), "%H:%M")) else sprintf("%s has been above its threshold for a day", g$name)
    if (g$headroom <= 0 && is.na(crossed) && (is.null(tr) || nrow(tr) < 20L || any(tr$value < g$threshold))) title <- sprintf("%s is above its threshold", g$name)
    t0 <- if (is.null(tr) || nrow(tr) == 0L) as.numeric(g$last_time) - 86400 else as.numeric(min(tr$hour)) + 1800; X <- nl_x_axis(t0, as.numeric(g$last_time)); rh <- if (is.null(rn$why)) rn$hours[as.numeric(hour) + 3600 > t0 & as.numeric(hour) < as.numeric(g$last_time)] else NULL
    tagList(tags$h1(title),
      tags$p(class = "nl-lede", style = "margin:14px 0 28px", sprintf("It stands at %.2f\u00a0m, %s, and is %s. %s%s", g$last_value, nl_headroom_text(g$headroom), if (is.na(g$rate)) "reading too late to give a rate" else sub("^rising", if (g$headroom <= 0) "still rising by" else "rising by", sub("^falling", "falling by", nl_rate_text(g$rate))),
        if (is.null(rn$near)) "" else sprintf("The nearest rain gauge has had %.1f\u00a0mm in 24 hours. ", rn$near$mm_24h), here)),
      tags$div(class = "nl-scroll", tags$div(class = "nl-charts", tags$p("Rain, mm an hour"), if (is.null(rh) || nrow(rh) == 0L) tags$p(class = "nl-note", style = "font-weight:400", rn$why %||% "No hourly rain to draw.") else nl_rain_chart(rh, X),
        tags$p("Level, metres"), if (is.null(tr) || nrow(tr) < 2L) tags$p(class = "nl-note", style = "font-weight:400", "The last 24 hours could not be drawn for this gauge.") else nl_level_chart(tr, g, X, crossed))),
      tags$p(class = "nl-soft", style = "margin-top:18px", sprintf("The last reading is %d %s old. The rate uses the time between readings, so a late gauge does not look steady.%s", age, nl_plural(age, "minute"), if (is.null(rn$near)) "" else sprintf(" Rain is from %s, %.0f km away.", nl_cap(strip(rn$near$station)), max(1, rn$near$km)))),
      tags$p(class = "nl-soft", style = "margin-top:10px", tags$a(href = "#", `data-view` = "River and Tidal Levels", "Every river gauge"), " and ", tags$a(href = "#", `data-view` = "Rain gauges", "every rain gauge")))
  })
  output$nl_gauge_list <- renderUI({
    all <- gauges(); if (is.null(all)) return(tags$p(no_board)); quietg <- nl_silent_gauges(board()); cur <- gauge(); g <- nl_by_river(all); top <- utils::head(g, 10L)
    tagList(tags$h2("Closest to a threshold"), tags$p(class = "nl-soft", style = "margin-bottom:16px", sprintf("%d of %d gauges have a recent reading.", nrow(all), length(unique(board()$measure_uri)))),
      if (nrow(g) > 0L) tags$div(class = "nl-scroll", tags$table(tags$thead(tags$tr(tags$th(scope = "col", style = "width:42%", "River"), tags$th(scope = "col", style = "width:31%", "Threshold"), tags$th(scope = "col", style = "width:27%", "An hour"))),
        tags$tbody(lapply(seq_len(nrow(top)), function(i) tags$tr(class = if (identical(top$name[i], cur$name)) "on",
          tags$th(scope = "row", tags$a(href = "#", `data-nl-go` = paste0("gauge|", top$measure_uri[i]), sub("^River ", "", top$name[i]))), tags$td(sub("\u00a0m ", " ", nl_headroom_text(top$headroom[i]))),
          tags$td(if (is.na(top$rate[i])) "Not known" else if (abs(top$rate[i]) <= 0.01) "Steady" else sprintf("%+.2f m", top$rate[i]))))))),
      if (nrow(all) > nrow(g)) tags$p(class = "nl-note", style = "margin-top:12px", "The nearest gauge on each river. Search for any other."),
      if (length(quietg) > 0L) tagList(tags$h3("No recent reading"),
        tags$p(class = "nl-soft", sprintf("%s%s last reported more than three hours ago. The level there is unknown, not safe.", nl_list(utils::head(quietg, 8L)), if (length(quietg) > 8L) sprintf(", and %d more,", length(quietg) - 8L) else ""))))
  })

  # ---- Local ------------------------------------------------------------------------------------------------------------------------------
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
    if (identical(kind, "when")) updateSelectInput(session, "nl_when", selected = "now")
    else if (identical(kind, "gauge")) { picked_gauge(id); updateTabsetPanel(session, "main_tabs", selected = "Rivers and rain") }
    else if (identical(kind, "rapid")) { rapid$open(id); updateTabsetPanel(session, "main_tabs", selected = NL_RAPID) }
    else if (identical(kind, "area")) { ta(gsub("[^A-Za-z0-9_.-]", "", id)); updateTabsetPanel(session, "main_tabs", selected = NL_AREA) }
    else if (kind %in% NL_KINDS) { sel(list(kind = kind, id = id)); updateSelectInput(session, "nl_kind", selected = kind); updateTabsetPanel(session, "main_tabs", selected = "Local") }
  }
  observeEvent(input$nl_go, go(as.character(input$nl_go)))
  observeEvent(input$nl_find, { if (nzchar(input$nl_find %||% "")) { go(input$nl_find); updateSelectizeInput(session, "nl_find", selected = "") } }, ignoreInit = TRUE)
  ta <- reactiveVal(NULL)      # the target area whose page is open. A shared link carries it
  shiny::onBookmark(function(state) state$values$nl_ta <- isolate(ta())); shiny::onRestored(function(state) if (!is.null(state$values$nl_ta)) ta(gsub("[^A-Za-z0-9_.-]", "", as.character(state$values$nl_ta))))
  found <- FALSE
  observe({
    req(input$main_tabs %in% c(NL_TABS, NL_AREA), !found)
    p <- unlist(lapply(names(NL_KINDS), function(k) { x <- places_of(NL_KINDS[[k]]); if (is.null(x)) NULL else stats::setNames(paste0(NL_KINDS[[k]], "|", x$lrf_id), sprintf("%s (%s)", x$name, if (k == "EA area") k else tolower(sub("Local Resilience Forum", "forum", k)))) }))
    g <- isolate(gauges()); if (!is.null(g) && nrow(g) > 0L) p <- c(p, stats::setNames(paste0("gauge|", g$measure_uri), sprintf("%s (gauge%s)", g$name, ifelse(is.na(g$gauge), "", paste0(", ", g$gauge)))))
    ex <- isolate(exposure()); if (!is.null(ex) && nrow(ex) > 0L) p <- c(p, stats::setNames(paste0("area|", ex$area_id), sprintf("%s (%s area)", strip(as.character(ex$area_name)), ifelse(ex$kind == "flood_warning", "flood warning", "flood alert"))))
    req(length(p) > 0L); found <<- TRUE
    updateSelectizeInput(session, "nl_find", choices = c(stats::setNames("", ""), p), selected = "", server = TRUE)
  })

  # The shape the map closes in on. An EA area has no boundary in the app, so its map takes in the target areas it owns.
  place_shape <- reactive({
    p <- place(); if (is.null(p)) return(NULL)
    switch(p$kind, lrf = { s <- quiet(fetch_lrf_shapes()); if (is.null(s)) NULL else s[s$lrf_id == p$id, ] }, ctyua = { s <- quiet(fetch_ctyua_shapes()); if (is.null(s)) NULL else s[s$ctyua_id == p$id, ] },
           const = quiet(fetch_constituency_shape(p$id)), ea = { s <- quiet(fetch_area_shapes(p$codes)); if (is.null(s) || nrow(s) == 0L) NULL else s })
  })
  borders <- reactive({ app$data_version(); quiet(nl_metric(fetch_ctyua_shapes(), 100)) })      # the local authorities, for bearings on the map
  place_ranks <- reactive({ p <- place(); if (is.null(p)) rep(NA_integer_, 5L) else vapply(DAY, function(d) nl_place_ranks(day_areas()[[d]], links[[p$kind]](), p$id), integer(1)) })
  place_inforce <- reactive({ p <- place(); f <- inforce(); if (is.null(p) || is.null(f)) NULL else as.data.frame(f)[f$flood_area_id %in% p$codes & f$severity_level %in% 1:3, , drop = FALSE] })
  place_eps <- reactive({ p <- place(); app$data_version(); if (is.null(p)) NULL else if (length(p$codes) == 0L) data.table(ea_area_code = character(), start_time = character()) else tbl(fetch_episodes_for_areas(p$codes)) })
  exposure <- reactive({ app$data_version(); tbl(fetch_area_exposure()) })

  output$nl_place_top <- renderUI({
    p <- place(); if (is.null(p)) return(tags$section(class = "nl-sec", tags$h1("Local"), tags$p(class = "nl-lede", "These geographies could not be read. Choose another type, or try again shortly.")))
    f <- place_inforce(); n <- if (is.null(f)) rep(NA_integer_, 3L) else vapply(1:3, function(l) length(unique(f$flood_area_id[f$severity_level == l])), integer(1)); read <- app$read_at("inforce")
    r <- place_ranks(); on <- if (all(is.na(r))) worst_day() else which.max(ifelse(is.na(r), -1L, r)); src <- NULL
    if (!is.na(r[on]) && r[on] >= 2L) { a <- as.data.frame(day_areas()[[on]]); a <- a[a$ea_area_code %in% p$codes & tolower(a$risk_level) == tolower(NL_RISK_WORD[r[on] + 1L]), , drop = FALSE]; src <- nl_sources(a$source) }
    past <- then_day(); gone <- !is.null(past); say <- nl_forecast_sentence(r, dates(), if (gone) NULL else today()); if (length(src) > 0L) say <- sub("\\.$", paste0(", from ", nl_list(src), "."), say)
    shape <- place_shape(); edge <- !is.null(shape) && nrow(shape) > 0L; lines <- if (edge) borders()
    svg <- quiet(nl_map(map_polys(), on, shape, "place", sprintf("Map of %s, outlined, with the forecast flood risk around it on %s", p$name, nl_day(dates()[on])), borders = lines))
    key <- if (is.null(svg)) "The map could not be drawn." else if (!edge) "The boundary could not be read, so this is all of England." else paste0(if (p$kind == "ea") "Outlined: its target areas." else "Outlined: ", if (p$kind != "ea") paste0(p$name, "."), if (!is.null(lines)) " Thin lines: local authorities.")
    tags$section(class = "nl-hero nl-placehero",
      tags$div(class = "nl-say", tags$h1(p$name), tags$p(nl_inforce_sentence(n, gone), " ", say),
        tags$p(sprintf("%s. %s%s", names(NL_KINDS)[NL_KINDS == p$kind], if (gone) sprintf("From statement %s, issued %s. ", stmt()$statement_id, fmt_statement_time(stmt()$issued_at, "%a %d %b %H:%M")) else if (is.null(read) || is.null(f)) "" else sprintf("In force at %s on %s. ", clock(read), nl_day(as.Date(nl_utc(read)))), if (is.null(svg) || is.na(r[on])) "" else sprintf("The map shows %s.", format(dates()[on], "%A"))))),
      tags$div(class = "nl-bleed", svg, tags$p(class = "nl-key", key)))
  })

  output$nl_place_time <- renderUI({ p <- place(); req(!is.null(p)); time_section(place_eps(), p$codes, place_ranks()) })
  # Seven days: the alerts and warnings of some target areas as bars, over the forecast. `first` is the target area whose page this is: its row is always shown.
  time_section <- function(eps, codes, ranks, first = NULL, lede = NULL) {
    now <- nl_utc(); past <- then_day(); gone <- !is.null(past); d0 <- (if (gone) past else as.Date(now)) - 2L; from <- as.POSIXct(format(d0), tz = "UTC"); to <- from + 7 * 86400; days <- d0 + 0:6
    ex <- exposure(); nm <- if (is.null(ex)) NULL else stats::setNames(strip(as.character(ex$area_name)), ex$area_id); f <- if (gone) { x <- app$inforce(); if (is.null(x)) NULL else as.data.frame(x)[x$flood_area_id %in% codes & x$severity_level %in% 1:3, , drop = FALSE] } else { x <- inforce(); if (is.null(x)) NULL else as.data.frame(x)[x$flood_area_id %in% codes & x$severity_level %in% 1:3, , drop = FALSE] }
    sev <- if (is.null(f)) NULL else stats::setNames(as.character(f$time_severity_changed[f$severity_level == 1L]), f$flood_area_id[f$severity_level == 1L])
    tl <- nl_timeline(nl_add_live(eps, f), nm, from, to, now, severe_at = sev); mk <- if (gone) as_utc(stmt()$issued_at) else now; at <- 100 * as.numeric(difftime(mk, from, units = "secs")) / (7 * 86400)
    mark <- tags$u(style = sprintf("left:%.2f%%", at)); r <- ranks[match(days, dates())]
    bar <- function(x) { w <- 100 * (x$x1 - x$x0); tags$i(class = paste0("v", x$level, if (w < 4.6) " slim"), style = sprintf("left:%.2f%%;width:%.2f%%", 100 * x$x0, w), title = paste(c("Severe flood warning", "Flood warning", "Flood alert")[x$level], "from", format(x$start, "%a %H:%M", tz = "UTC")),
      if (x$level == 1L && w > 13 && !is.null(sev) && x$code %in% names(sev)) tagList("Severe", tags$span(class = "long", format(x$start, " from %H:%M", tz = "UTC"))) else if (w >= 4.6 && !(x$level == 2L && w < 7)) tags$span(class = "long", c("Severe", "Warning", "Alert")[x$level])) }
    tags$section(class = "nl-sec", tags$h2(if (gone) "What was forecast, and what happened" else "What has happened, and what comes next"), if (!is.null(lede)) tags$p(class = "nl-soft", lede),
      if (is.null(eps)) tags$p(if (gone) "The alerts and warnings of those days could not be read, so only the forecast is shown." else "The alerts and warnings of the last days could not be read, so only the forecast is shown.") else if (nrow(tl$rows) == 0L) tags$p(class = "nl-soft", if (gone) sprintf("No alert or warning was in force here from %s to %s.", nl_day(d0), nl_day(min(d0 + 6L, as.Date(now)))) else sprintf("No alert or warning has been in force here since %s.", format(d0, "%A"))),
      tags$div(class = "nl-scroll", tags$div(class = "nl-time",
        tags$span(), tags$div(class = "nl-seven", lapply(days, function(d) tags$span(nl_day(as.Date(d, origin = "1970-01-01"), "%a %d")))),
        lapply(union(if (!is.null(eps)) first, unique(tl$rows$code)), function(cd) { x <- tl$rows[tl$rows$code == cd, , drop = FALSE]
          tagList(tags$span(class = "lab", if (cd %in% first) "This target area" else tags$a(href = "#", `data-nl-go` = paste0("area|", cd), x$name[1L]), if (nrow(x) > 0L) tags$span(class = "short after", paste0(" (", c("severe", "warning", "alert")[min(x$level)], ")"))), tags$div(class = "nl-plot", mark, tags$div(class = "nl-track", lapply(seq_len(nrow(x)), function(i) bar(x[i, ]))))) }),
        tags$span(class = "lab", "Forecast risk"), tags$div(class = "nl-plot", mark, tags$div(class = "nl-seven", lapply(seq_along(days), function(i) if (!(days[i] %in% dates())) tags$span() else tags$span(class = paste("nl-chip", if (is.na(r[i])) "na" else NL_RISK_CLASS[r[i] + 1L]), if (is.na(r[i])) "Not read" else NL_RISK_WORD[r[i] + 1L])))),
        tags$span(), tags$div(class = "nl-plot end", mark, tags$span(style = sprintf("left:%.2f%%", at), sprintf(if (gone) "Issued, %s" else "Now, %s", format(mk, "%H:%M", tz = "UTC")))))),
      if (tl$more > 0L) tags$p(class = "nl-note", sprintf("And %d more target %s with an alert or warning %s.", tl$more, nl_plural(tl$more, "area"), if (gone) "in these seven days" else paste("since", format(d0, "%A")))))
  }

  output$nl_place_who <- renderUI({
    p <- place(); req(!is.null(p)); f <- place_inforce(); gone <- !is.null(then_day())
    who <- if (p$kind == "const") {
      cx <- tbl(fetch_constituency_exposure()); c <- if (is.null(cx)) NULL else cx[constituency_code == p$id]
      if (is.null(c) || nrow(c) != 1L || is.na(c$people_rs_high_medium)) NULL else list(n = c$people_rs_high_medium, text = "people live in a High or Medium band for rivers and the sea.",
        inside = c$people_rs_high_medium - c$people_high_medium_not_in_warning_area, outside = c$people_high_medium_not_in_warning_area, a = "in a warning area", b = "in none")
    } else {
      ex <- exposure(); e <- if (is.null(ex)) NULL else quiet(lrf_exposure(ex, links[[p$kind]](), p$all[p$all$lrf_id == p$id, ]))
      if (is.null(e) || nrow(e) != 1L) NULL else list(n = e$hm_warning, text = "people in its flood warning areas live in a High or Medium band for rivers and the sea.",
        inside = e$hm_warning, outside = max(0, e$people_warning - e$hm_warning), a = "High or Medium", b = "more in a lower band or none")
    }
    codes <- if (is.null(f)) NULL else unique(as.character(f$flood_area_id)); st <- if (length(codes) == 0L) NULL else tryCatch(as.data.table(fetch_sites_in_areas(codes)), error = function(e) e)
    x <- if (is.null(st) || inherits(st, "error")) NULL else sites_at_risk(f, NULL, st)
    share <- if (is.null(who) || who$inside + who$outside <= 0) NA else 100 * who$inside / (who$inside + who$outside)
    seg <- function(cls, pct, v, what) if (pct <= 0) NULL else tags$span(class = cls, style = sprintf("width:%.1f%%", pct), title = paste(nl_people(v), what), if (pct >= 30) paste(nl_people(v), what))
    tags$section(class = "nl-sec tight", tags$div(class = "nl-two",
      tags$div(tags$h2("Who is exposed"), if (is.null(who)) tags$p("The exposure figures could not be read.") else tagList(tags$p(class = "nl-big", nl_people(who$n)), tags$p(class = "nl-of", who$text),
        if (!is.na(share)) tags$div(class = "nl-bar", seg("in", share, who$inside, who$a), seg("out", 100 - share, who$outside, who$b)),
        tags$p(class = "nl-note", "This is who lives there, not who will flood. People come from the Census 2021 output areas, shared among addresses, so small counts are estimates."))),
      tags$div(tags$h2(style = "margin-bottom:14px", if (gone) "Critical sites under a warning that day" else "Critical sites under a warning"),
        if (is.null(f)) tags$p("The warnings in force could not be read, so this page cannot say which sites", if (gone) "were" else "are", "under one.") else if (length(codes) == 0L) tags$p(if (gone) "Nothing was in force here, so no site was under a warning." else "Nothing is in force here, so no site is under a warning.") else if (inherits(st, "error")) tags$p("The critical sites could not be read.") else if (nrow(x) == 0L) tags$p("No critical site is held for the target areas with a warning or alert here.") else tagList(
          tags$div(class = "nl-scroll", tags$table(tags$thead(tags$tr(tags$th(scope = "col", style = "width:46%", "Site"), tags$th(scope = "col", style = "width:27%", "Type"), tags$th(scope = "col", style = "width:27%", "Level"))),
            tags$tbody(lapply(seq_len(min(4L, nrow(x))), function(i) tags$tr(tags$th(scope = "row", sub("^Gp ", "GP ", nl_cap(strip(site_display_name(x$name[i], x$site_type[i]))))), tags$td(x$site_type[i]), tags$td(class = if (x$severity[i] == 3L) "t-alert" else "t-sev", tags$strong(c("Severe", "Warning", "Alert")[x$severity[i]]))))))),
          tags$p(style = "margin-top:14px", if (!gone) tags$a(href = "#", `data-view` = "Sites at risk", if (nrow(x) > 4L) sprintf("See all %d sites", nrow(x)) else "See the sites page") else if (nrow(x) > 4L) sprintf("And %d more.", nrow(x) - 4L), tags$span(class = "nl-note", " Restricted: handle as the data is classified."))))))
  })

  output$nl_place_months <- renderUI({ req(!is.null(place())); months_section(place_eps(), "here") })
  months_section <- function(eps, where) {
    m <- nl_months(eps, today())
    if (is.null(m)) return(tags$section(class = "nl-sec tint", tags$h2("The last twelve months"), tags$p("The warning history could not be read.")))
    n <- sum(m$n); top <- max(m$n, 1L)
    tags$section(class = "nl-sec tint", tags$h2(if (n == 0L) "No alerts or warnings in the last twelve months" else sprintf("%s %s in the last twelve months", nl_num(n), nl_plural(n, "alert or warning", "alerts and warnings"))),
      tags$p(class = "nl-soft", sprintf("Issued each month %s. %s runs to today.%s", where, format(m$month[12L], "%B"), if (m$n[1L] == 0L && n > 0L) " Months before the history begins show 0." else "")),
      tags$div(class = "nl-months", lapply(seq_len(12L), function(i) tags$div(class = if (i == 12L) "now", tags$b(m$n[i]), tags$i(style = sprintf("height:%dpx", round(2 + 182 * m$n[i] / top))), format(m$month[i], "%b")))))
  }

  # ---- One target area ---------------------------------------------------------------------------------------------------------------------
  ta_row <- reactive({ id <- ta(); ex <- exposure(); if (is.null(id) || is.null(ex)) return(NULL); x <- ex[ex$area_id == id]; if (nrow(x) == 0L) NULL else as.list(x[1L]) })
  ta_shape <- reactive({ id <- ta(); app$data_version(); if (is.null(id)) NULL else quiet(fetch_area_shape(id)) })
  ta_live  <- reactive({ id <- ta(); f <- inforce(); if (is.null(id) || is.null(f)) NULL else { f <- as.data.frame(f); f <- f[f$flood_area_id == id & f$severity_level %in% 1:3, , drop = FALSE]; f[order(f$severity_level), , drop = FALSE] } })
  ta_ranks <- reactive({ id <- ta(); req(!is.null(id)); l <- data.frame(ea_area_code = id, lrf_id = id, intersection_pct = 1); vapply(DAY, function(d) nl_place_ranks(day_areas()[[d]], l, id), integer(1)) })
  # The geographies a target area lies in, the largest share first. NULL when the links could not be read.
  ta_in <- function(kind) {
    l <- links[[kind]](); if (is.null(l)) return(NULL); l <- as.data.frame(l); l <- l[l$ea_area_code == ta() & (is.na(l$intersection_pct) | l$intersection_pct >= get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) & !is.na(l$lrf_id) & !duplicated(paste(l$ea_area_code, l$lrf_id)), , drop = FALSE]
    l <- l[order(-ifelse(is.na(l$intersection_pct), 0, l$intersection_pct)), , drop = FALSE]
    data.frame(id = as.character(l$lrf_id), name = if (kind == "lrf") nl_short_name(l$lrf_name) else strip(as.character(l$lrf_name)), stringsAsFactors = FALSE)
  }
  ta_kind <- function(a) if (identical(a$kind, "flood_warning")) "Flood warning area" else "Flood alert area"

  output$nl_ta_say <- renderUI({
    id <- ta(); a <- ta_row()
    if (is.null(id)) return(tagList(tags$h1("Target areas"), tags$p("Search for a flood warning area or a flood alert area at the top of the page, or open one from Local.")))
    if (is.null(a)) return(tagList(tags$h1(id), tags$p(if (is.null(exposure())) "The target areas could not be read. Try again shortly." else "No target area has this code.")))
    f <- ta_live(); past <- then_day(); gone <- !is.null(past); lv <- if (is.null(f) || nrow(f) == 0L) NA else f$severity_level[1L]; r <- ta_ranks(); read <- app$read_at("inforce"); up <- ta_in("lrf")
    when <- function(t) { t <- as_utc(t); if (is.na(t)) NULL else if (as.Date(t) == today()) paste(clock(t), "today") else format(t, "%H:%M on %A %d %B", tz = "UTC") }
    since <- if (is.na(lv)) NULL else when(f$time_raised[1L]); ch <- if (is.na(lv) || gone) NULL else when(f$time_severity_changed[1L])
    said <- if (is.null(f)) (if (gone) "The warnings in force that day could not be read." else "The warnings in force could not be read.") else if (is.na(lv) || is.null(since)) "" else if (gone) sprintf("Raised at %s.", since) else
      if (!is.null(ch) && !identical(ch, since)) sprintf("Raised at %s, and at this level since %s.", since, ch) else sprintf("In force since %s.", since)
    say <- nl_forecast_sentence(r, dates(), if (gone) NULL else today()); w <- which.max(ifelse(is.na(r), -1L, r)); if (!is.na(r[w]) && r[w] >= 2L) { x <- as.data.frame(day_areas()[[w]]); src <- nl_sources(x$source[x$ea_area_code == id & tolower(x$risk_level) == tolower(NL_RISK_WORD[r[w] + 1L])]); if (length(src) > 0L) say <- sub("\\.$", paste0(", from ", nl_list(src), "."), say) }
    tagList(tags$p(class = "nl-crumb", tags$a(href = "#", `data-view` = "Local", "Local"), if (!is.null(up) && nrow(up) > 0L) tagList(" / ", tags$a(href = "#", `data-nl-go` = paste0("lrf|", up$id[1L]), up$name[1L]))),
      tags$h1(strip(a$area_name)), tags$span(class = paste0("nl-state", if (!is.na(lv)) paste0(" v", lv)), if (is.null(f)) "Not known whether anything is in force" else if (is.na(lv)) (if (gone) "Nothing was in force" else "Nothing in force") else paste(c("Severe flood warning", "Flood warning", "Flood alert")[lv], if (gone) "was in force" else "in force")),
      tags$p(said, " ", say),
      tags$p(sprintf("%s %s. %s", ta_kind(a), a$area_id, if (gone) sprintf("From statement %s, issued %s.", stmt()$statement_id, fmt_statement_time(stmt()$issued_at, "%a %d %b %H:%M")) else if (is.null(read) || is.null(f)) "" else sprintf("Read at %s on %s.", clock(read), nl_day(as.Date(nl_utc(read)))))))
  })

  # The 100 m squares inside it. NULL with a reason when they were not read, or the target area is too large to read every square.
  ta_squares <- reactive({
    s <- ta_shape(); if (is.null(s) || nrow(s) == 0L) return(list(why = "The boundary could not be read, so its squares cannot be counted."))
    m <- nl_metric(s, 0); b <- as.numeric(sf::st_bbox(m)); d <- tryCatch(fetch_box_squares(b[1L], b[2L], b[3L], b[4L]), error = function(e) e)
    if (inherits(d, "error")) return(list(why = "The 100 m squares could not be read.")); if (is.null(d)) return(list(why = "This target area is too large to count square by square."))
    d <- as.data.frame(d); if (nrow(d) == 0L) return(list(why = "No 100 m square with people or flood risk is held here."))
    p <- sf::st_as_sf(data.frame(x = d$easting + 50, y = d$northing + 50), coords = c("x", "y"), crs = 27700); d <- d[lengths(sf::st_intersects(p, sf::st_union(sf::st_make_valid(sf::st_geometry(m))))) > 0L, , drop = FALSE]
    if (nrow(d) == 0L) list(why = "No 100 m square with people or flood risk is held here.") else list(d = d)
  })
  ta_bands <- reactive({ id <- ta(); app$data_version(); if (is.null(id)) NULL else tryCatch(fetch_area_nafra(id), error = function(e) FALSE) })      # NULL none held, FALSE not read

  output$nl_ta_map <- leaflet::renderLeaflet({
    m <- leaflet::addProviderTiles(leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25, scrollWheelZoom = FALSE)), leaflet::providers$Esri.WorldGrayCanvas)
    s <- ta_shape(); if (is.null(s) || nrow(s) == 0L) return(leaflet::fitBounds(m, -5.8, 49.9, 1.8, 55.8))
    b <- as.numeric(sf::st_bbox(s)); x <- ta_bands(); if (inherits(x, "sf") && nrow(x) > 0L) m <- add_nafra_bands(m, x)
    m <- leaflet::addPolygons(m, data = s, fill = FALSE, color = "#FFFFFF", weight = 8, opacity = 1, options = leaflet::pathOptions(interactive = FALSE)); m <- leaflet::addPolygons(m, data = s, fill = FALSE, color = "#0B2545", weight = 3.5, opacity = 1, options = leaflet::pathOptions(interactive = FALSE))
    leaflet::fitBounds(m, b[1L], b[2L], b[3L], b[4L], options = list(padding = c(36, 36)))
  })
  output$nl_ta_key <- renderUI({
    if (is.null(ta())) return(NULL); s <- ta_shape(); if (is.null(s) || nrow(s) == 0L) return(tags$p(class = "nl-key", "The boundary could not be read, so this is all of England.")); x <- ta_bands()
    g <- nl_metric(s, 200); b <- as.numeric(sf::st_bbox(g)) / 1000; at <- quiet(nl_corner(paste(nl_paths(g), collapse = ""), c(b[1L] + b[3L], b[2L] + b[4L]) / 2, max(sqrt((b[3L] - b[1L])^2 + (b[4L] - b[2L])^2) / 2 + 10, 28)))
    tagList(if (!is.null(at)) HTML(at), tags$p(class = "nl-key", if (isFALSE(x)) "The long-term flood risk could not be read." else if (is.null(x) || nrow(x) == 0L) "No long-term flood risk mapping is held for this target area." else
      tagList(lapply(seq_len(nrow(FLOOD_BANDS)), function(i) tags$span(tags$i(style = paste0("background:", FLOOD_BANDS$fill[i])), sub("^Very Low$", "Very low", FLOOD_BANDS$band[i]))), tags$span("Long-term risk, rivers and sea"))))
  })

  output$nl_ta_message <- renderUI({
    a <- ta_row(); req(!is.null(a)); f <- ta_live(); gone <- !is.null(then_day()); id <- a$area_id
    msg <- if (gone) tags$p("Messages are not kept, so there is none for a past day.") else if (is.null(f)) tags$p("The warnings in force could not be read, so any message is missing here.") else if (nrow(f) == 0L) tags$p("Nothing is in force here, so there is no message.") else {
      t <- trimws(strsplit(inforce_message_text(f$message[1L]), "\n+")[[1L]]); at <- if ("time_message_changed" %in% names(f)) as_utc(f$time_message_changed[1L]) else as.POSIXct(NA)
      tagList(tags$div(class = "nl-msg", lapply(t[nzchar(t)], tags$p)), if (!is.na(at)) tags$p(class = "nl-note", style = "margin-top:14px", sprintf("Message updated %s.", if (as.Date(at) == today()) paste(clock(at), "today") else format(at, "%H:%M on %a %d %b", tz = "UTC")))) }
    g <- tbl(fetch_area_geographies(id)); shares <- FALSE
    one <- function(kind) {
      x <- ta_in(kind); title <- names(NL_KINDS)[NL_KINDS == kind]; if (is.null(x)) return(tags$div(tags$h3(title), tags$p("Not read"))); if (nrow(x) == 0L) return(tags$div(tags$h3(title), tags$p(tags$span("None held"))))
      n <- if (is.null(g) || nrow(x) < 2L || !(kind %in% c("ctyua", "const"))) NULL else g[g$geography == c(ctyua = "county_or_unitary", const = "constituency")[[kind]], ]
      pct <- if (is.null(n)) rep(NA_real_, nrow(x)) else n$share_of_area_people[match(x$id, n$code)]; if (!anyNA(pct)) { shares <<- TRUE; o <- order(-pct); x <- x[o, , drop = FALSE]; pct <- pct[o] }
      k <- seq_len(min(4L, nrow(x))); tags$div(tags$h3(title), lapply(k, function(i) tags$p(tags$a(href = "#", `data-nl-go` = paste0(kind, "|", x$id[i]), x$name[i]), if (!anyNA(pct)) tags$span(if (pct[i] < 0.005) "under 1%" else sprintf("%.0f%%", 100 * pct[i])))), if (nrow(x) > 4L) tags$p(tags$span(sprintf("and %d more", nrow(x) - 4L))))
    }
    who <- lapply(c("lrf", "ctyua", "const", "ea"), one); o <- tbl(fetch_area_overlaps(id)); o <- if (is.null(o) || nrow(o) == 0L) NULL else o[o$kind == a$kind & o$people >= 1, ]
    tags$section(class = "nl-sec", style = "padding-bottom:0", tags$div(class = "nl-two", tags$div(tags$h2("What the Environment Agency says"), msg),
      tags$div(tags$h2("Who it concerns"), tags$div(class = "nl-who", who), tags$p(class = "nl-note", style = "margin-top:20px", if (shares) "Percentages are the share of its people. ",
        if (!is.null(o) && nrow(o) > 0L) { i <- which.max(o$people); b <- o$area_id_a[i] == id; tagList(nl_people(o$people[i]), if (round(o$people[i]) == 1) " of them is also in " else " of its people are also in ", tags$a(href = "#", `data-nl-go` = paste0("area|", if (b) o$area_id_b[i] else o$area_id_a[i]), strip(if (b) o$name_b[i] else o$name_a[i]), .noWS = "after"), ".") }))))
  })

  # Its own alerts and warnings, with those of the other target areas that lie over it. The candidates are the ones in the same forums with something in the seven days,
  # so only a few boundaries are read.
  ta_eps <- reactive({ id <- ta(); app$data_version(); if (is.null(id)) NULL else tbl(fetch_episodes_for_areas(id)) })
  ta_with <- reactive({
    id <- ta(); s <- ta_shape(); l <- links$lrf(); if (is.null(id) || is.null(s) || is.null(l)) return(NULL); l <- as.data.frame(l); near <- setdiff(unique(l$ea_area_code[l$lrf_id %in% l$lrf_id[l$ea_area_code == id]]), id); if (length(near) == 0L) return(NULL)
    e <- tbl(fetch_episodes_for_areas(near)); f <- app$inforce(); from <- as.POSIXct(format((then_day() %||% today()) - 2L), tz = "UTC"); on <- if (is.null(f)) character() else f$flood_area_id[f$severity_level %in% 1:3 & f$flood_area_id %in% near]
    if (!is.null(e) && nrow(e) > 0L) { end <- as_utc(e$end_time); on <- union(on, e$ea_area_code[!(e$stale_open %in% TRUE) & (is.na(end) | end > from) & as_utc(e$start_time) < from + 7 * 86400]) }
    if (length(on) == 0L) return(NULL); hit <- quiet(nl_overlapping(s, fetch_area_shapes(on))); if (length(hit) == 0L) NULL else list(codes = hit, eps = if (is.null(e)) NULL else e[e$ea_area_code %in% hit, ])
  })
  output$nl_ta_time <- renderUI({
    a <- ta_row(); req(!is.null(a)); o <- ta_with(); e <- ta_eps(); if (!is.null(e) && !is.null(o$eps)) e <- rbind(e, o$eps, fill = TRUE)
    d <- if (is.null(sid()) || anyNA(ta_ranks())) NULL else quiet(area_forecast_days(fetch_area_forecast(sid(), a$area_id)))
    time_section(e, c(a$area_id, o$codes), ta_ranks(), first = a$area_id, lede = nl_worst_day(d, dates()))
  })

  output$nl_ta_gauges <- renderUI({
    a <- ta_row(); req(!is.null(a), is.null(then_day())); invalidateLater(120000, session); app$data_version(); raw <- tbl(fetch_area_gauges(a$area_id)); g <- nl_gauges(raw); quietg <- nl_silent_gauges(raw)
    tr <- if (is.null(g) || nrow(g) == 0L) list() else { d <- tbl(fetch_level_traces(g$measure_uri)); if (is.null(d) || nrow(d) == 0L) list() else split(d, d$measure_uri) }
    tags$section(class = "nl-sec tint", tags$h2("Its river gauges"), if (is.null(g)) tags$p(no_board) else if (nrow(raw) == 0L) tags$p("No river gauge has a warning threshold for this target area.") else tagList(
      if (nrow(g) > 0L) tagList(tags$p(class = "nl-soft", style = "margin-bottom:22px", "The gauges with a warning threshold for this target area. Last 24 hours; the dashed line is the threshold."),
        tags$div(class = "nl-rivers", lapply(seq_len(min(6L, nrow(g))), function(i) { n <- if (is.na(g$gauge[i]) || !nzchar(g$gauge[i])) g$name[i] else strip(g$gauge[i]); tags$a(href = "#", `data-nl-go` = paste0("gauge|", g$measure_uri[i]), tags$strong(n),
          tags$p(class = paste0("t-", nl_gauge_tone(g$headroom[i], g$rate[i])), paste0(nl_headroom_text(g$headroom[i]), ", ", nl_rate_text(g$rate[i]))), nl_spark(tr[[g$measure_uri[i]]], g$threshold[i], n)) })),
        if (nrow(g) > 6L) tags$p(class = "nl-note", style = "margin-top:14px", sprintf("The six nearest their threshold, of %d.", nrow(g)))),
      if (length(quietg) > 0L) tags$p(style = "margin-top:14px", sprintf("%s last reported more than three hours ago. The level there is unknown, not safe.", nl_list(strip(utils::head(quietg, 8L)))))))
  })

  output$nl_ta_who <- renderUI({
    a <- ta_row(); req(!is.null(a)); v <- vapply(FLOOD_BANDS$col, function(k) as.numeric(a[[paste0("people_", k)]] %||% NA), numeric(1)); hm <- as.numeric(a$people_rs_high_medium %||% NA); all <- as.numeric(a$people %||% NA); none <- max(0, all - sum(v)); w <- 100 * c(v, none) / max(sum(v) + none, 1)
    fact <- function(label, key) tags$tr(tags$th(scope = "row", label), tags$td(nl_people(as.numeric(a[[key]] %||% NA))))
    tags$section(class = "nl-sec", tags$div(class = "nl-two",
      tags$div(tags$h2("Who lives here"), if (is.na(hm) || is.na(all)) tags$p("The number of people is not held for this target area.") else tagList(tags$p(class = "nl-big", nl_people(hm)), tags$p(class = "nl-of", sprintf("of its %s people live in a High or Medium band for rivers and the sea.", nl_people(all))),
        if (!anyNA(v) && all > 0) tags$div(class = "nl-band", lapply(which(w > 0), function(i) tags$span(style = sprintf("width:%.1f%%;background:%s;color:%s", w[i], c(FLOOD_BANDS$fill, "#C9D1D9")[i], c(FLOOD_BANDS$text, "#0B2545")[i]), title = paste(nl_people(c(v, none)[i]), c("High", "Medium", "Low", "Very low", "in no band")[i]), if (w[i] >= 11) nl_people(c(v, none)[i])))),
        tags$p(class = "nl-note", paste0("From dark to pale: High, Medium, Low, Very low", if (none >= 1) ", and grey for no band" else "", ". This is who lives there, not who will flood. Small counts are estimates.")))),
      tags$div(tags$h2("Who may need help"), tags$table(class = "nl-facts", tags$tbody(fact("Aged 65 or over", "over65"), fact("In bad or very bad health", "people_bad_health"), fact("Limited a lot by a health condition or disability", "people_limited_lot"), fact("Households with no car", "no_car_households"))),
        tags$p(class = "nl-note", style = "margin-top:12px", "Counts of people, except households with no car, for the whole target area. From the 2021 Census."))))
  })

  output$nl_ta_spread <- renderUI({
    a <- ta_row(); req(!is.null(a)); sq <- ta_squares(); n <- tryCatch(as.data.table(fetch_area_neighbourhoods(a$area_id)), error = function(e) e); unread <- inherits(n, "error"); built <- !unread || is.null(missing_table_info(conditionMessage(n))); if (unread) n <- NULL
    held <- !is.null(n) && nrow(n) > 0L; score <- as.numeric(a$risk_score %||% NA); ex <- exposure(); same <- as.numeric(ex$risk_score[ex$kind == a$kind]); same <- same[!is.na(same)]
    dec <- if (held) nl_deciles(n$people, n$imd_decile) else if (!is.null(sq$d)) nl_deciles(sq$d$people, sq$d$imd_decile) else NULL; if (!is.null(dec) && sum(dec) < 1) dec <- NULL
    round10 <- function(v) ifelse(v > 100, round(v, -1), round(v))
    tags$section(class = "nl-sec tint", tags$h2("How the risk is spread"), if (!is.null(nl_imd_finding(n))) tags$p(class = "nl-soft nl-lead", nl_imd_finding(n)),
      tags$div(class = "nl-two", style = "margin-top:32px",
        tags$div(tags$h3("Risk score, by 100 m square"), if (!is.na(score)) tags$p(class = "nl-soft", sprintf("Average %.0f%s.%s", score, if (length(same) > 20L) sprintf(", higher than %.0f%% of flood %s areas", floor(100 * mean(same < score)), if (a$kind == "flood_warning") "warning" else "alert") else "", if (is.na(a$risk_score_max %||% NA)) "" else sprintf(" The highest square scores %.0f.", a$risk_score_max))),
          if (is.null(sq$d)) tags$p(sq$why) else tagList(nl_hist(nl_score_bins(sq$d$risk_score), seq(0, 90, 10), 6:10, "Squares by risk score"), tags$p(class = "nl-note", sprintf("%s squares with people or flood risk, by score from 0 to 100, in tens. Blue marks 50 and over.", nl_num(nrow(sq$d)))))),
        tags$div(tags$h3("People, by deprivation decile"), if (is.null(dec)) tags$p("The deprivation of its people could not be read.") else tagList(tags$p(class = "nl-soft", sprintf("%s live in the most deprived fifth of England.", if (sum(dec[1:2]) < 0.5) "None of its people" else paste(nl_people(sum(dec[1:2])), "people"))),
          nl_hist(round10(dec), 1:10, 1:2, "People by deprivation decile"), tags$p(class = "nl-note", "1 is the most deprived tenth of England. Blue marks deciles 1 and 2.")))),
      if (held) { n <- n[order(n$imd_rank), ]; k <- utils::head(n, 5L); tagList(tags$h3(style = "margin-top:40px", if (nrow(n) > 5L) "Its most deprived neighbourhoods" else "Its neighbourhoods"), tags$div(class = "nl-scroll", tags$table(class = "nl-imd",
          tags$thead(tags$tr(lapply(c("Neighbourhood", "People here", "At High or Medium risk", "IMD score", "Rank in England", "Decile"), function(h) tags$th(scope = "col", h)))),
          tags$tbody(lapply(seq_len(nrow(k)), function(i) tags$tr(tags$th(scope = "row", if (is.na(k$lsoa_name[i])) k$lsoa[i] else strip(k$lsoa_name[i])), tags$td(nl_people(k$people[i])), tags$td(nl_people(k$people_rs_high_medium[i])), tags$td(tags$strong(if (is.na(k$imd_score[i])) "-" else sprintf("%.1f", k$imd_score[i]))), tags$td(if (is.na(k$imd_rank[i])) "-" else nl_num(k$imd_rank[i])), tags$td(if (is.na(k$imd_decile[i])) "-" else k$imd_decile[i])))))),
        tags$p(class = "nl-note", style = "margin-top:14px", if (nrow(n) > 5L) sprintf("Five of %s. ", nl_word(nrow(n))), "English Indices of Deprivation 2025: a higher score is more deprived, and rank 1 of 33,755 is the most deprived. The people are those inside this target area; the score is for the whole neighbourhood.")) } else
        tags$p(class = "nl-note", style = "margin-top:24px", if (!built) "The deprivation scores of its neighbourhoods appear here once job 35 has been run again." else if (unread) "The deprivation scores of its neighbourhoods could not be read." else "No neighbourhood is held for this target area."),
      tags$p(class = "nl-note", style = "margin-top:8px", "The risk score combines the rivers and sea band with people, deprivation and critical sites, so it runs higher in deprived places by design."))
  })

  output$nl_ta_sites <- renderUI({
    a <- ta_row(); req(!is.null(a)); x <- tbl(fetch_area_sites(a$area_id)); if (is.null(x)) return(tags$section(class = "nl-sec", tags$h2("Critical sites"), tags$p("The critical sites could not be read."))); if (nrow(x) == 0L) return(tags$section(class = "nl-sec", tags$h2("Critical sites"), tags$p("No critical site is held for this target area.")))
    x <- x[order(-ifelse(is.na(x$rofrs_rank), -1L, x$rofrs_rank), x$name), ]; line <- function(i) tags$tr(tags$th(scope = "row", style = "width:44%", sub("^Gp ", "GP ", nl_cap(strip(site_display_name(x$name[i], x$site_type[i]))))), tags$td(style = "width:30%", x$site_type[i]), tags$td(tags$strong(if (x$band[i] %in% FLOOD_BANDS$band) sub("^Very Low$", "Very low", x$band[i]) else "In no band")))
    tags$section(class = "nl-sec", tags$h2(style = "margin-bottom:16px", "Critical sites"), tags$div(class = "nl-scroll", tags$table(tags$thead(tags$tr(tags$th(scope = "col", "Site"), tags$th(scope = "col", "Type"), tags$th(scope = "col", "Long-term risk"))), tags$tbody(lapply(seq_len(min(5L, nrow(x))), line)))),
      if (nrow(x) > 5L) tags$details(tags$summary(sprintf("Show the other %s", nl_word(min(nrow(x), 205L) - 5L))), tags$div(class = "nl-scroll", tags$table(tags$tbody(lapply(6:min(nrow(x), 205L), line)))), if (nrow(x) > 205L) tags$p(class = "nl-note", sprintf("The 205 at highest risk, of %s.", nl_num(nrow(x))))),
      tags$p(class = "nl-note", style = "margin-top:12px", "Restricted: handle as the data is classified."))
  })

  output$nl_ta_months <- renderUI({ a <- ta_row(); req(!is.null(a)); tagList(months_section(ta_eps(), "for this target area"), tags$section(class = "nl-sec", style = "padding-top:28px;padding-bottom:32px", tags$p(HTML(paste0("Economics, responders and downloads are on ", area_open_link(a$area_id, "the full page for this target area"), "."))))) })

  rapid <- nl_rapid_server(input, output, session, list(quiet = quiet, tbl = tbl, strip = strip, clock = clock, today = today, then_day = then_day, links = links, app = app))

  nl_explore_server(input, output, session, list(quiet = quiet, tbl = tbl, strip = strip, today = today, then_day = then_day, links = links, app = app, inforce = inforce, day_areas = day_areas, dates = dates,
    places_of = places_of, forum_of = forum_of, exposure = exposure, board = board, gauges = gauges, traces = traces))

  output$nl_read_at <- renderUI({
    app$data_version(); app$inforce(); s <- app$current_statement(); t <- app$read_at("inforce"); g <- gauges()
    tags$div(class = "nl-read", tags$span(if (is.null(t)) "Warnings not read" else paste("Warnings read", clock(t))), tags$span(if (is.null(g)) "Gauges not read" else if (nrow(g) == 0L) "No recent gauge reading" else paste("Latest gauge reading", clock(max(g$last_time)))),
      tags$span(if (is.null(s)) "Statement not read" else sprintf("Statement %s, %s", s$statement_id, fmt_statement_time(s$issued_at, if (as.Date(as_utc(s$issued_at)) == today()) "%H:%M" else "%a %d %b %H:%M"))), tags$span("All times UTC"), tags$span(if (demo) "Draft of the new look, with invented data" else "Draft of the new look"))
  })
  invisible(NULL)
}
