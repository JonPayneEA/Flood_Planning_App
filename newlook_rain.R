# =============================================================================
# newlook_rain.R -- Rivers and rain in the new look: where it is raining now, a finder for every river gauge and one for every rain gauge.
#
# In order: the plain functions that work out the figures and draw the charts (tested on their own), the page, its styles and its script, then nl_rain_server(), which
# new_look_server() calls.
#
# The map and the two finders are drawn in the browser from three small feeds (JSON), so that searching, sorting and playing back the day never wait for the server. The page
# for one gauge is drawn on the server. The radar under the map is in newlook_radar.R, Forecast and observed in newlook_catch.R, and River network in newlook_net.R. A quarter of an hour with no reading is not known, and is never shown as dry.
# =============================================================================

NL_STEPS <- 96L; NL_LEAD <- 3L        # a day of quarters, and the three before it, so that the first hour drawn is a whole hour
NL_BACK  <- 12L                       # how far back, in quarters, the newest usable one may be

# ---- Figures -----------------------------------------------------------------------------------------------------------------------------

# fetch_rain_steps() as a matrix, one row for each of `uris` and one column for each quarter. NA where there is no reading.
nl_rain_matrix <- function(d, uris, n = RAIN_STEPS_BACK + 1L) {
  m <- matrix(NA_real_, length(uris), n)
  if (is.null(d) || nrow(d) == 0L) return(m)
  x <- strsplit(as.character(d$steps), ",", fixed = TRUE); row <- rep(match(as.character(d$measure_uri), uris), lengths(x)); p <- strsplit(unlist(x), ":", fixed = TRUE)
  k <- suppressWarnings(as.integer(vapply(p, `[`, "", 1L))) + 1L; v <- suppressWarnings(as.numeric(vapply(p, `[`, "", 2L)))
  ok <- !is.na(row) & !is.na(k) & k >= 1L & k <= n; m[cbind(row[ok], k[ok])] <- v[ok]; m
}
# The column to call now: the newest quarter that at least half of the gauges have sent, looking back three hours. When none has that many, the best of them. Gauges send at
# different times, so the newest quarter of all holds a handful. NA when nothing has come in three hours.
nl_rain_latest <- function(m, share = 0.5) {
  sent <- colSums(!is.na(m)); seen <- sum(rowSums(!is.na(m)) > 0L); if (seen == 0L) return(NA_integer_)
  k <- seq(max(1L, ncol(m) - NL_BACK + 1L), ncol(m)); s <- sent[k] / seen
  if (any(s >= share)) max(k[s >= share]) else if (max(s) > 0) max(k[s == max(s)]) else NA_integer_
}
# One gauge's quarters as text for the browser: tenths of a millimetre, "" for none, "-" for no reading.
nl_rain_text <- function(v) paste(ifelse(is.na(v), "-", ifelse(v <= 0, "", format(round(v * 10), scientific = FALSE, trim = TRUE))), collapse = ",")

# Longitude and latitude to kilometres of National Grid, as the outline is drawn. NA where there is no position.
nl_km <- function(lat, long) {
  o <- data.frame(x = rep(NA_real_, length(lat)), n = rep(NA_real_, length(lat))); k <- !is.na(lat) & !is.na(long)
  if (any(k)) { xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(data.frame(a = long[k], b = lat[k]), coords = c("a", "b"), crs = 4326), 27700)) / 1000; o$x[k] <- xy[, 1L]; o$n[k] <- xy[, 2L] }
  o
}
# The forum each point is in, from the forums' boundaries (sf). NA for a point in none. Worked out once for each set of points.
nl_forum_at <- function(lat, long, shapes) {
  out <- rep(NA_character_, length(lat)); k <- which(!is.na(lat) & !is.na(long)); if (is.null(shapes) || nrow(shapes) == 0L || length(k) == 0L) return(out)
  key <- paste0("forum_at_", rlang::hash(list(lat, long, shapes$name))); if (!is.null(.nl_cache[[key]])) return(.nl_cache[[key]])
  s <- nl_metric(shapes, 100); p <- sf::st_transform(sf::st_as_sf(data.frame(a = long[k], b = lat[k]), coords = c("a", "b"), crs = 4326), 27700)
  hit <- vapply(sf::st_intersects(p, sf::st_make_valid(s)), function(i) if (length(i) == 0L) NA_integer_ else i[1L], integer(1)); out[k] <- nl_short_name(s$name)[hit]
  .nl_cache[[key]] <- out; out
}

# The feed for the map and the rain gauge finder. `r` is rain_prepare()'s table, `d` is fetch_rain_steps() (NULL when not read) and `last` the quarter it was asked for.
# end is NA when the quarters were not read or none has come: the page then says that where it is raining is not known.
nl_rain_feed <- function(r, d, last, forum, now = nl_utc(), strip = identity) {
  m <- nl_rain_matrix(d, r$measure_uri); e <- if (is.null(d)) NA_integer_ else nl_rain_latest(m); km <- nl_km(r$lat, r$long); one <- function(v) ifelse(is.na(v), NA_real_, round(v, 1))
  bad <- rain_suspect(r, "mm_24h") | rain_suspect(r, "mm_1h"); cols <- if (is.na(e)) integer() else seq(e - NL_STEPS - NL_LEAD + 1L, e)
  list(read = !is.null(d), end = if (is.na(e)) NA_real_ else (floor(last) - RAIN_STEPS_BACK + e - 1) * 900, now = as.numeric(now), lead = NL_LEAD,
       gauges = data.frame(u = r$measure_uri, name = nl_cap(strip(as.character(r$station))), f = ifelse(is.na(forum), "", forum), x = round(km$x, 1), n = round(km$n, 1), h1 = one(r$mm_1h), h12 = one(r$mm_12h), h24 = one(r$mm_24h),
                           s = as.integer(bad), old = as.integer(r$stale), mm = if (length(cols) == 0L) rep("", nrow(r)) else vapply(seq_len(nrow(r)), function(i) nl_rain_text(m[i, cols]), ""), stringsAsFactors = FALSE))
}

# Every gauge on the threshold board for the river finder, those with no recent reading included and last. `pos` has measure_uri, lat and long.
nl_river_rows <- function(raw, g, pos, forum_of = NULL, shapes = NULL, strip = identity) {
  if (is.null(raw) || is.null(g)) return(NULL)
  x <- as.data.frame(raw); x <- x[!is.na(x$measure_uri) & !duplicated(x$measure_uri) & !(x$measure_uri %in% g$measure_uri), , drop = FALSE]; txt <- function(v) { v <- as.character(v); ifelse(is.na(v), "", v) }
  o <- data.frame(u = c(g$measure_uri, x$measure_uri), river = c(txt(g$river), txt(x$gauge_river)), at = c(txt(g$gauge), txt(x$gauge_station)), area = c(g$area_id, x$target_area), head = c(g$headroom, rep(NA_real_, nrow(x))),
                  rate = c(g$rate, rep(NA_real_, nrow(x))), level = c(g$last_value, rep(NA_real_, nrow(x))), stringsAsFactors = FALSE)
  k <- if (is.null(pos)) rep(NA_integer_, nrow(o)) else match(o$u, pos$measure_uri); lat <- if (is.null(pos)) rep(NA_real_, nrow(o)) else pos$lat[k]; long <- if (is.null(pos)) rep(NA_real_, nrow(o)) else pos$long[k]
  km <- nl_km(lat, long); f <- nl_forum_at(lat, long, shapes); if (!is.null(forum_of)) f <- ifelse(is.na(f), unname(forum_of[as.character(o$area)]), f)
  data.frame(u = o$u, name = strip(ifelse(nzchar(o$river), o$river, ifelse(nzchar(o$at), o$at, "Unnamed gauge"))), at = strip(ifelse(nzchar(o$river), o$at, "")), f = ifelse(is.na(f), "", f), x = round(km$x, 1), n = round(km$n, 1),
             head = round(o$head, 3), rate = round(o$rate, 3), level = round(o$level, 2), stringsAsFactors = FALSE)
}
# "River Garth at Crookworth", or the station alone when it names the river itself.
nl_gauge_title <- function(river, station) {
  river <- if (length(river) != 1L || is.na(river)) "" else river; station <- if (length(station) != 1L || is.na(station)) "" else station
  if (!nzchar(station)) (if (nzchar(river)) river else "Unnamed gauge") else if (!nzchar(river) || grepl(river, station, fixed = TRUE)) station else paste(river, "at", station)
}

# Each gauge's rain since the month began as a share of the HadUK-Grid mean for the same days, for the finder's wettest and driest orders. NA unless every day of the month so far
# has its readings: a gauge with days missing would look drier than it was.
nl_month_share <- function(r, totals, means, days) {
  if (is.null(totals) || is.null(means) || is.na(days) || days < 1L) return(NULL)
  t <- match(r$measure_uri, totals$measure_uri); id <- gsub("[^A-Za-z0-9]", "", rt_text(r$wiski_id)); m <- as.numeric(means$mean)[ifelse(nzchar(id), match(id, means$id), NA_integer_)]
  mm <- as.numeric(totals$mm)[t]; mm[is.na(t) | !(as.integer(totals$days)[t] >= days)] <- NA_real_
  data.frame(u = r$measure_uri, mm = round(mm, 1), pc = ifelse(is.na(m) | m <= 0, NA_real_, round(100 * mm / m)), stringsAsFactors = FALSE)
}

# ---- Drawings ----------------------------------------------------------------------------------------------------------------------------

# A gauge's rain through a period against the reference lines, in the colours of the Met Office's accumulation graphs. `ref` is fetch_rain_reference(), `run` is
# rain_period_running(). A line that counts days with too few readings is dotted and not shaded, since it is a minimum.
nl_period_chart <- function(ref, run, start, n, station) {
  ref <- as.data.frame(ref); ref <- ref[order(ref$day), ]; C <- RAIN_PERIOD_COLOURS; line <- as.data.frame(run$line); N <- max(ref$day); over <- isTRUE(run$override) && run$short > 0L
  tick <- pretty(c(0, max(ref$highest, line$cum, run$today$cum, na.rm = TRUE)), 4); top <- max(ref$highest, line$cum, run$today$cum, 1, na.rm = TRUE) * 1.03
  X <- function(d) 60 + 840 * (d - 1) / max(N - 1, 1); Y <- function(v) 330 - 316 * v / top; pts <- function(d, v) paste(sprintf("%.1f %.1f", X(d), Y(v)), collapse = "L")
  band <- function(lo, hi, fill) { k <- !is.na(ref[[lo]]) & !is.na(ref[[hi]]); if (!any(k)) "" else sprintf("<path fill=\"%s\" d=\"M%sL%sZ\"/>", fill, pts(ref$day[k], ref[[hi]][k]), pts(rev(ref$day[k]), rev(ref[[lo]][k]))) }
  path <- function(d, v, col, w, dash = "") { k <- !is.na(v); if (sum(k) < 2L) "" else sprintf("<path fill=\"none\" stroke=\"%s\" stroke-width=\"%s\" stroke-linejoin=\"round\"%s d=\"M%s\"/>", col, w, dash, pts(d[k], v[k])) }
  shade <- if (over || nrow(line) < 2L) "" else { cf <- rain_cross_fill(line$day, line$cum, ref$mean[match(line$day, ref$day)]); if (nrow(cf) < 2L) "" else paste0(
    sprintf("<path fill=\"%s\" d=\"M%sL%sZ\"/>", C$wetter, pts(cf$day, cf$hi), pts(rev(cf$day), rev(cf$mean))), sprintf("<path fill=\"%s\" d=\"M%sL%sZ\"/>", C$drier, pts(cf$day, cf$lo), pts(rev(cf$day), rev(cf$mean)))) }
  start <- as.Date(start); at <- if (n == 1L) c(1L, 8L, 15L, 22L, N) else as.integer(seq(start, by = if (n == 12L) "3 months" else "1 month", length.out = if (n == 12L) 4L else n) - start) + 1L
  say <- if (n == 1L) c(nl_md(start), 8L, 15L, 22L, N) else nl_md(start + at - 1L); anchor <- ifelse(at == 1L, "start", ifelse(at == N, "end", "middle"))
  tail <- function(v, w) { v <- v[length(v)]; if (is.na(v)) "" else sprintf("<text x=\"906\" y=\"%.1f\">%s</text>", max(14, Y(v) + 5), w) }; t <- run$today; end <- if (nrow(line) > 0L) line[nrow(line), ]
  htmltools::HTML(paste0(sprintf("<svg class=\"nl-period\" viewBox=\"0 0 960 362\" role=\"img\" aria-label=\"%s\">", htmltools::htmlEscape(paste("Rain so far at", station, "against the long-term pattern"), TRUE)),
    band("lowest", "highest", C$band_outer), band("p5", "p95", C$band_mid), band("p10", "p90", C$band_inner), path(ref$day, ref$lowest, C$lowest, 1.5), path(ref$day, ref$highest, C$highest, 1.5), shade, path(ref$day, ref$mean, C$mean, 1.8),
    path(line$day, line$cum, C$current, 3.2, if (over) " stroke-dasharray=\"2 6\" stroke-linecap=\"round\"" else ""),
    if (!is.null(end)) sprintf("<circle cx=\"%.1f\" cy=\"%.1f\" r=\"5\" fill=\"%s\"/>", X(end$day), Y(end$cum), C$current) else "",
    if (!is.null(t)) sprintf("<circle cx=\"%.1f\" cy=\"%.1f\" r=\"6\" fill=\"#FFFFFF\" stroke=\"%s\" stroke-width=\"3\"/>", X(t$day), Y(t$cum), C$current) else "", "<path d=\"M60 330H900\" stroke=\"#0B2545\" stroke-width=\"2\"/>",
    paste(sprintf("<text x=\"52\" y=\"%.1f\" text-anchor=\"end\">%s</text>", Y(tick[tick < top]) + 5, ifelse(tick[tick < top] == 0, "0 mm", format(tick[tick < top], trim = TRUE))), collapse = ""),
    paste(sprintf("<text x=\"%.1f\" y=\"354\" text-anchor=\"%s\">%s</text>", X(at), anchor, say), collapse = ""), tail(ref$highest, "Highest"), tail(ref$mean, "Mean"), tail(ref$lowest, "Lowest"), "</svg>"))
}
nl_md <- function(d) sub("^0", "", format(as.Date(d), "%d %b"))

# The last 24 hours at one rain gauge: each hour's rain, and the running total. `h` is fetch_rain_hours(). An hour with no reading is marked, and the total passes over it.
nl_day_chart <- function(h, now, station) {
  b <- rain_cumulative(data.table(t = h$hour, mm = h$mm), 3600L, as.POSIXct(as.numeric(now) - 86400, origin = "1970-01-01", tz = "UTC"), now); n <- nrow(b); w <- 840 / n; top <- max(2, b$mm, na.rm = TRUE); all <- max(1, b$cum); x <- 60 + w * (seq_len(n) - 1L)
  hr <- as.integer(format(b$t, "%H", tz = "UTC")); k <- which(hr %% 6L == 0L); k <- k[x[k] < 820]
  htmltools::HTML(paste0(sprintf("<svg class=\"nl-day24\" viewBox=\"0 0 960 205\" role=\"img\" aria-label=\"%s\">", htmltools::htmlEscape(sprintf("Rain in each hour at %s, and the running total, %.1f mm", station, max(b$cum)), TRUE)), "<path class=\"axis\" d=\"M60 170H900\"/>",
    paste(ifelse(b$missing, sprintf("<rect class=\"none\" x=\"%.1f\" y=\"164\" width=\"%.1f\" height=\"6\"><title>No reading in the hour from %s</title></rect>", x + 2, w - 4, format(b$t, "%H:%M", tz = "UTC")),
                 sprintf("<rect class=\"mm\" x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\"><title>%.1f mm in the hour from %s</title></rect>", x + 2, 170 - 130 * ifelse(is.na(b$mm), 0, b$mm) / top, w - 4, 130 * ifelse(is.na(b$mm), 0, b$mm) / top, ifelse(is.na(b$mm), 0, b$mm), format(b$t, "%H:%M", tz = "UTC"))), collapse = ""),
    sprintf("<path class=\"tot\" d=\"M60 170L%s\"/><text class=\"ink\" x=\"959\" y=\"%.1f\" text-anchor=\"end\">%.1f mm</text><text x=\"0\" y=\"45\">%.1f mm</text>", paste(sprintf("%.1f %.1f", x + w, 170 - 140 * b$cum / all), collapse = "L"), if (max(b$cum) > 0) 34 else 166, max(b$cum), top),
    paste(sprintf("<text x=\"%.1f\" y=\"194\">%s</text>", x[k], format(b$t[k], "%H:%M", tz = "UTC")), collapse = ""), "<text x=\"900\" y=\"194\" text-anchor=\"end\">Now</text></svg>"))
}

# ---- The page ----------------------------------------------------------------------------------------------------------------------------

nl_rain_tab <- function() {
  view <- function(v, label) tags$button(type = "button", `data-nl-view` = v, `aria-pressed` = if (v == "now") "true" else "false", label)
  finder <- function(v, what) tags$aside(class = "nl-r-find", `data-find` = v, `aria-label` = paste("Find a", what), tags$h2(paste("Find a", what)), tags$div(class = "body"))
  shiny::tabPanel("Rivers and rain", tags$div(class = "nl nl-r",
    tags$div(class = "nl-r-tabs", role = "group", `aria-label` = "Rivers and rain", view("now", "Raining now"), view("river", "River gauges"), view("rain", "Rain gauges"), view("fc", "Forecast and observed"), view("net", "River network")),
    tags$section(id = "nl_r_now",
      tags$div(class = "nl-r-hero", tags$canvas(id = "nl_r_cv", role = "img", `aria-label` = "Map of England with rain falling at each gauge that is recording it. The heaviest are listed beside it."),
        tags$div(class = "say", tags$h1(id = "nl_r_h1", "Reading the rain gauges"), tags$p(id = "nl_r_sub"), tags$div(class = "top5", id = "nl_r_topbox", hidden = NA, tags$h2(id = "nl_r_toph", "Heaviest at this moment"), tags$ol(id = "nl_r_top"))),
        tags$div(class = "side", tags$div(class = "look", tags$label(`for` = "nl_r_zoom", "Look at"), tags$select(id = "nl_r_zoom", tags$option(value = "all", "All of England"))), nl_radar_controls(),
        tags$div(class = "key", tags$div(class = "kg", tags$span(tags$i(class = "b0"), "Light, under 2 mm an hour"), tags$span(tags$i(class = "b1"), "Moderate, 2 to 10"), tags$span(tags$i(class = "b2"), "Heavy, over 10"), tags$span(tags$i(class = "dry"), "Dry gauge"), tags$span(tags$i(class = "gone"), "No reading for this time")),
          tags$button(type = "button", id = "nl_r_still", `aria-pressed` = "false", "Stop the movement"))),
        tags$div(class = "card", id = "nl_r_card", hidden = NA),
        tags$div(class = "time", style = "visibility:hidden", tags$button(type = "button", id = "nl_r_play", "Play the last 24 hours"),
          tags$div(class = "tl", HTML("<svg id=\"nl_r_bars\" viewBox=\"0 0 960 60\" preserveAspectRatio=\"none\" aria-hidden=\"true\"></svg>"), HTML("<input type=\"range\" id=\"nl_r_t\" min=\"0\" max=\"95\" step=\"1\" value=\"95\" aria-label=\"Time shown on the map, UTC\">"), tags$div(class = "ax", id = "nl_r_ax")),
          tags$b(id = "nl_r_clock"))),
      nl_radar_section(),
      tags$div(class = "nl-r-pad", tags$h2("Rain by forum"), tags$p(class = "nl-soft", id = "nl_r_ft"), tags$div(class = "nl-scroll", tags$table(id = "nl_r_forum")),
        tags$p(class = "nl-note", style = "margin-top:22px;max-width:56em", tags$span(id = "nl_r_barnote", "The bars under the map show the share of gauges with a reading that recorded rain. With the gauges alone, the map between them is blank because nothing measures it, not because it is dry."), " Gauges send their readings at different times, so the display stops at the newest quarter of an hour that at least half of them have sent. Readings are not quality controlled."), nl_radar_note())),
    tags$section(id = "nl_r_river", hidden = NA, tags$div(class = "split", finder("river", "river gauge"), tags$article(uiOutput("nl_gauge"), uiOutput("nl_river_long")))),
    tags$section(id = "nl_r_rain", hidden = NA, tags$div(class = "split", finder("rain", "rain gauge"), tags$article(uiOutput("nl_rain_gauge"), uiOutput("nl_rain_long"), uiOutput("nl_rain_day")))),
    nl_catch_section(),
    nl_net_section(),
    tags$div(hidden = NA, textOutput("nl_rr_rain"), textOutput("nl_rr_river"), textOutput("nl_rr_month"), textOutput("nl_rr_radar"), textOutput("nl_rr_det"), textOutput("nl_fc_over"), textOutput("nl_fc_det"), textOutput("nl_fc_rec"), textOutput("nl_fc_cnt"), textOutput("nl_fc_map"), textOutput("nl_nn_feed"))))
}

nl_rain_css <- function() r"---(
.nl-r [hidden] { display: none !important; } .nl-r button { font: inherit; cursor: pointer; border-radius: 0; }
.nl-r-tabs { background: var(--nl-deep); padding: 14px var(--nl-side) 0; display: flex; gap: 4px; flex-wrap: wrap; } .nl-r-tabs button { border: 0; background: none; color: #FFFFFF; padding: 12px 18px; min-height: 48px; } .nl-r-tabs button:hover { background: #FFFFFF1F; }
.nl-r-tabs button[aria-pressed="true"] { background: var(--nl-bg); color: var(--nl-ink); font-weight: 700; } .nl-r-tabs button:is([data-nl-view="now"], [data-nl-view="fc"], [data-nl-view="net"])[aria-pressed="true"] { background: #04101F; color: #FFFFFF; }
.nl-r-hero { position: relative; height: clamp(620px, calc(100vh - 150px), 960px); background: radial-gradient(ellipse at 66% 45%, #0E2F55 0, #071C36 45%, #04101F 85%); color: #FFFFFF; overflow: hidden; }
#nl_r_cv { position: absolute; inset: 0; width: 100%; height: 100%; cursor: pointer; }
.nl-r-hero::before { content: ''; position: absolute; inset: 0 auto 0 0; width: 640px; background: linear-gradient(90deg, #04101FF2 0, #04101FD9 68%, #04101F00); z-index: 1; pointer-events: none; }
.nl-r-hero::after { content: ''; position: absolute; left: 0; right: 0; bottom: 0; height: 170px; background: linear-gradient(0deg, #04101F 30%, #04101F00); pointer-events: none; }
.nl-r-hero :is(.say, .time, .look, .key) { position: absolute; z-index: 2; } .nl-r-hero .say { left: var(--nl-side); top: 40px; width: 430px; pointer-events: none; } .nl .nl-r-hero h1, .nl.nl-r .nl-r-hero h1 { font-size: 52px; line-height: 1.03; letter-spacing: -.025em; color: #FFFFFF; }
.nl.nl-r .say > p { font-size: 20px; line-height: 1.4; margin: 14px 0 28px; color: #D5E2F0; } .nl-r .top5 { pointer-events: auto; } .nl.nl-r .top5 h2 { font-size: 17px; margin: 0 0 8px; color: #FFFFFF; } .nl-r .top5 ol { list-style: none; margin: 0; padding: 0; }
.nl-r .top5 button { display: grid; grid-template-columns: minmax(0, 1fr) auto; gap: 0 12px; width: 100%; text-align: left; border: 0; border-top: 1px solid #34506F; background: none; color: #FFFFFF; padding: 8px 0; min-height: 52px; line-height: 1.35; } .nl-r .top5 button:hover { background: #FFFFFF1A; }
.nl-r .top5 small { color: #B4C6D9 !important; font-size: 14px; } .nl-r .top5 b { font-size: 22px; grid-row: 1 / 3; grid-column: 2; align-self: center; font-variant-numeric: tabular-nums; } .nl-r .top5 b span { font-size: 14px; font-weight: 400; }
.nl-r .look { right: var(--nl-side); top: 32px; width: 210px; } .nl-r .look label { font-size: 14px; color: #C5D4E4; margin: 0; font-weight: 400; } .nl.nl-r .look select { display: block; width: 100%; background: #0B2545 !important; color: #FFFFFF !important; border: 0; border-bottom: 2px solid #FFFFFF; border-radius: 0; height: 44px; padding: 0 6px; font: inherit; font-size: 16px; }
.nl-r .key { right: var(--nl-side); top: 128px; width: 210px; } .nl-r .key .kg { display: grid; gap: 6px; font-size: 14px; color: #D5E2F0; } .nl-r .key span { display: grid; grid-template-columns: 22px auto; align-items: center; } .nl-r .key i { border-radius: 50%; justify-self: center; margin-right: 6px; } .nl-r .key .b0 { width: 7px; height: 7px; background: #5FA8F5; } .nl-r .key .b1 { width: 10px; height: 10px; background: #7FE9FF; } .nl-r .key .b2 { width: 14px; height: 14px; background: #FFFFFF; } .nl-r .key .dry { width: 4px; height: 4px; background: #9DB1C8; } .nl-r .key .gone { width: 8px; height: 8px; border: 1px solid #8296AE; }
.nl-r .key button { justify-self: start; background: none; color: #FFFFFF; border: 0; padding: 8px 0; font-size: 14px; text-decoration: underline; min-height: 40px; }
.nl-r .card { position: absolute; background: #FFFFFF; color: #0B2545; padding: 14px 16px; width: 256px; z-index: 3; border: 0; border-radius: 0; font-size: 16px; display: block; } .nl-r .card b { display: block; font-size: 18px; line-height: 1.2; padding-right: 26px; } .nl-r .card dl { display: grid; grid-template-columns: 1fr auto; gap: 3px 10px; margin: 10px 0; } .nl-r .card dt { font-weight: 400; } .nl-r .card dd { margin: 0; font-weight: 700; text-align: right; }
.nl-r .card button { border: 0; background: #0B2545; color: #FFFFFF; padding: 10px 12px; width: 100%; min-height: 44px; font-weight: 600; } .nl-r .card button.x { position: absolute; top: 2px; right: 2px; width: 40px; min-height: 40px; padding: 0; background: none; color: #0B2545; font-size: 22px; font-weight: 400; }
.nl-r .time { left: var(--nl-side); right: var(--nl-side); bottom: 28px; display: grid; grid-template-columns: auto minmax(0, 1fr) auto; gap: 24px; align-items: center; } .nl-r .time > button { background: #FFFFFF; color: #0B2545; border: 0; padding: 12px 18px; min-height: 48px; min-width: 200px; font-weight: 700; } .nl-r .time > b { font-size: 30px; font-variant-numeric: tabular-nums; text-align: right; line-height: 1; min-width: 116px; } .nl-r .time > b span { display: block; font-size: 14px; font-weight: 400; margin-top: 5px; color: #C5D4E4; }
.nl-r .tl { position: relative; height: 84px; } #nl_r_bars { position: absolute; left: 0; top: 0; width: 100%; height: 60px; } #nl_r_t { position: absolute; left: 0; top: 0; width: 100%; height: 60px; margin: 0; opacity: 0; cursor: ew-resize; } #nl_r_t:focus-visible + .ax { outline: 3px solid #FFDD00; } .nl-r .ax { position: absolute; left: 0; right: 0; bottom: 0; display: flex; justify-content: space-between; font-size: 13px; color: #C5D4E4; }
.nl-r-pad { padding: 44px var(--nl-side); } .nl-r .n { text-align: right; font-variant-numeric: tabular-nums; } .nl-r td .bar { display: inline-block; height: 12px; background: #1580B0; vertical-align: middle; margin-right: 8px; } .nl-r .lk { border: 0; background: none; padding: 0; color: inherit; text-decoration: underline; text-underline-offset: 3px; font-weight: 600; text-align: left; }
.nl-r .split { display: grid; grid-template-columns: minmax(360px, 430px) minmax(0, 1fr); } .nl-r-find { background: var(--nl-tint); padding: 28px 24px 28px var(--nl-side); height: 1010px; display: flex; flex-direction: column; gap: 14px; } .nl-r-find .body { display: flex; flex-direction: column; gap: 14px; flex: 1; min-height: 0; } .nl.nl-r .nl-r-find h2 { font-size: 26px; margin: 0; }
.nl-r article { padding: 36px var(--nl-side) 48px; min-width: 0; } .nl.nl-r article h1 { font-size: clamp(32px, 3.4vw, 46px); line-height: 1.06; } .nl.nl-r article .nl-lede { margin: 12px 0 24px; } .nl.nl-r article h2 { font-size: 24px; margin: 0; }
.nl-r-find .f { display: grid; grid-template-columns: 1fr 1fr; gap: 12px; } .nl-r-find .f label { font-size: 14px; color: var(--nl-soft); font-weight: 400; margin: 0; min-width: 0; } .nl-r-find .f .w { grid-column: 1 / 3; } .nl.nl-r .nl-r-find :is(input, select) { display: block; width: 100%; border: 0; border-bottom: 2px solid var(--nl-ink); border-radius: 0; background: var(--nl-bg) !important; color: var(--nl-ink) !important; height: 46px; padding: 0 10px; font: inherit; font-size: 16px; }
.nl-r .seg { display: flex; flex-wrap: wrap; border: 2px solid var(--nl-ink); align-self: start; } .nl-r .seg button { border: 0; background: var(--nl-bg); color: var(--nl-ink); padding: 8px 16px; min-height: 42px; } .nl-r .seg button[aria-pressed="true"] { background: var(--nl-ink); color: var(--nl-bg); font-weight: 600; } .nl-r .row2 { display: flex; justify-content: space-between; align-items: center; gap: 10px; font-size: 15px; color: var(--nl-soft); } .nl-r .slot { flex: 1; min-height: 0; display: flex; }
.nl-r .list { overflow-y: auto; flex: 1; background: var(--nl-bg); margin: 0; padding: 0; list-style: none; } .nl-r .list button { display: grid; grid-template-columns: minmax(0, 1fr) auto; gap: 0 12px; width: 100%; text-align: left; border: 0; border-bottom: 1px solid var(--nl-rule); background: none; color: inherit; padding: 9px 14px; min-height: 60px; line-height: 1.35; } .nl-r .list button:focus-visible { outline-offset: -3px; } .nl-r .list button:hover { background: var(--nl-track); }
.nl-r .list button[aria-current="true"] { background: var(--nl-deep2); } .nl-r .list button[aria-current="true"], .nl-r .list button[aria-current="true"] :is(small, .v) { color: #FFFFFF !important; } .nl-r .list b { font-weight: 650; } .nl-r .list small { grid-column: 1; color: var(--nl-soft); font-size: 14px; } .nl-r .list .v { grid-column: 2; grid-row: 1; text-align: right; font-weight: 600; font-variant-numeric: tabular-nums; } .nl-r .list small.r { grid-column: 2; text-align: right; } .nl-r .list .none { padding: 16px; }
.nl-r .fm { flex: 1; width: 100%; min-height: 0; background: #0B2545; } .nl-r .fm .land { fill: #FFFFFF; } .nl-r .fm .near { fill: #24466C; } .nl-r .fm circle { cursor: pointer; }
.nl-r .four { display: grid; grid-template-columns: repeat(4, minmax(0, 1fr)); border-top: 2px solid var(--nl-ink); margin-bottom: 8px; } .nl-r .four div { padding: 12px 10px 0 0; } .nl-r .four b { display: block; font-size: 38px; line-height: 1; } .nl-r .four span { font-size: 15px; font-weight: 600; } .nl-r .hd { display: flex; justify-content: space-between; align-items: end; gap: 12px 16px; flex-wrap: wrap; margin-top: 36px; }
.nl-r .hd + p { font-size: 18px; margin: 10px 0 14px; } .nl-r .nl-period { width: 100%; height: auto; display: block; min-width: 620px; background: #FFFFFF; } .nl.nl-r .nl-period text { font-size: 14px; fill: #44566A; } .nl-r .nl-day24 { width: 100%; min-width: 620px; height: auto; display: block; margin-top: 8px; } .nl.nl-r .nl-day24 text { font-size: 14px; } .nl.nl-r .nl-day24 text.ink { font-weight: 600; } .nl-r .nl-day24 .mm { fill: #1580B0; } .nl-r .nl-day24 .none { fill: var(--nl-rule); } .nl-r .nl-day24 .tot { fill: none; stroke: var(--nl-ink); stroke-width: 2.5; }
.nl-r .kk { display: flex; gap: 6px 18px; flex-wrap: wrap; font-size: 14px; color: var(--nl-soft); margin-top: 8px; } .nl-r .kk i { display: inline-block; width: 16px; height: 12px; margin-right: 6px; vertical-align: -1px; } .nl-r .fewdays { display: flex; gap: 10px; align-items: center; font-size: 15px; font-weight: 400; margin: 12px 0 0; min-height: 40px; } .nl-r .fewdays input { width: 20px; height: 20px; margin: 0; flex: none; }
[data-theme="dark"] .nl-r .kk i { background-color: #FFFFFF; }
@media (min-width: 901px) { .nl-r .top5 li:nth-child(n+5) { display: none; } }
@media (max-height: 940px) and (min-width: 901px) { .nl-r .top5 li:nth-child(n+4) { display: none; } .nl.nl-r .nl-r-hero h1 { font-size: 44px; } .nl.nl-r .say > p { margin: 10px 0 18px; } }
@media (max-height: 820px) and (min-width: 901px) { .nl-r .top5 li:nth-child(n+3) { display: none; } }
@media (max-width: 1150px) { .nl-r .split { grid-template-columns: minmax(0, 1fr); } .nl-r-find { height: 560px; padding-right: var(--nl-side); } }
@media (max-width: 900px) {
  .nl-r-tabs button { padding: 12px 10px; font-size: 15px; } .nl-r-hero::before, .nl-r-hero::after { display: none; } .nl-r-hero { height: auto; display: grid; grid-template-columns: minmax(0, 1fr); padding: 24px 20px; } .nl-r-hero .say { display: contents; } .nl.nl-r .nl-r-hero h1 { font-size: 36px; order: 1; } .nl.nl-r .say > p { order: 2; font-size: 17px; margin: 10px 0 6px; }
  #nl_r_cv { position: relative; order: 4; height: 430px; margin: 0 -20px; width: calc(100% + 40px); touch-action: pan-y; } .nl-r-hero :is(.look, .key, .time) { position: static; width: auto; } .nl-r .look { order: 3; } .nl-r .time { order: 5; grid-template-columns: minmax(0, 1fr) auto; gap: 12px; } .nl-r .time > button { min-width: 0; } .nl-r .time > b { font-size: 26px; min-width: 0; } .nl-r .tl { grid-column: 1 / 3; grid-row: 2; }
  .nl-r .key { order: 6; margin-top: 16px; } .nl-r .key .kg { grid-template-columns: 1fr 1fr; } .nl-r .top5 { order: 7; margin-top: 22px; } .nl-r .card { left: 0 !important; top: 0 !important; width: auto; position: relative; order: 5; margin: 0 0 14px; } .nl-r .four { grid-template-columns: 1fr 1fr; } }
)---"

# The script: the moving map, the playback and the two finders. Every name from the feeds is escaped before it becomes markup.
nl_rain_js <- function(outline = NL_OUTLINE) sub("__RADAR__", nl_radar_js(), fixed = TRUE, sub("__OUTLINE__", if (is.null(outline)) "null" else as.character(jsonlite::toJSON(as.list(outline), auto_unbox = TRUE)), fixed = TRUE, r"---(
(function () {
  const OUT = __OUTLINE__, $ = s => document.querySelector(s), esc = s => String(s == null ? '' : s).replace(/[&<>"']/g, c => ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c]));
  const f1 = v => v.toFixed(1), N = 96, tell = v => { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('nl_rr', v, {priority: 'event'}); };
  const DAYS = ['Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday'];
  let view1 = 'now', rain = null, G = [], FO = [], T = N - 1, Tf = N - 1, playing = false, sel = null, count = [], heavy = [];

  // ---- the map: kilometres of National Grid, seen from the south at a slant
  const poly = d => d.split('M').filter(Boolean).map(p => p.replace('Z', '').split('L').map(q => q.trim().split(/[ ,]+/).map(Number)).map(q => [q[0], -q[1]]));
  const P = OUT ? {E: poly(OUT.England), S: poly(OUT.Scotland), W: poly(OUT.Wales)} : {E: [], S: [], W: []}, HOME = {x: 365, n: 328, s: 1};
  const CITY = [['Newcastle', 425, 565], ['Leeds', 430, 433], ['Manchester', 384, 398], ['Birmingham', 407, 287], ['Norwich', 623, 308], ['Bristol', 359, 173], ['London', 530, 180], ['Exeter', 292, 92], ['Carlisle', 340, 556], ['Lincoln', 498, 371], ['Southampton', 442, 112]];
  let cv, c, W = 0, H = 0, view = {...HOME}, goal = {...HOME}, base = null, dirty = true, running = false, last = 0, SP = null, still = matchMedia('(prefers-reduced-motion: reduce)').matches;
  const small = () => innerWidth <= 900, dpr = () => Math.min(2, devicePixelRatio || 1);
  const pr = (x, n) => { const k0 = (small() ? Math.min(H / 600, W / 600) : Math.min(H / 690, W / 1000)) * view.s, v = n - view.n, k = 1 - .13 * Math.max(-1.3, Math.min(1.3, v * view.s / 330)); return [(small() ? W * .5 : W * (W < 1300 ? .49 : .54)) + (x - view.x) * k0 * k, (small() ? H * .52 : H * .455) - v * k0 * .8 * k]; };
  const trace = (g, ps, dy) => { g.beginPath(); for (const p of ps) { p.forEach((q, i) => { const [a, b] = pr(q[0], q[1]); i ? g.lineTo(a, b + dy) : g.moveTo(a, b + dy); }); g.closePath(); } };
  function drawBase() {
    const d = dpr(); base = base || document.createElement('canvas'); base.width = W * d; base.height = H * d; const g = base.getContext('2d'); g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, W, H);
    trace(g, [...P.S, ...P.W], 0); g.fillStyle = '#0A213D'; g.fill();
    for (let i = 13; i > 0; i--) { trace(g, P.E, i); g.fillStyle = i > 11 ? '#02080F' : '#0A2A4C'; g.fill(); }
    trace(g, P.E, 0); const l = g.createLinearGradient(W * .4, 0, W * .85, H); l.addColorStop(0, '#1D4C7D'); l.addColorStop(1, '#12365E'); g.fillStyle = l; g.fill(); g.strokeStyle = '#6FA3D8'; g.lineWidth = 1.1; g.stroke();
  }
  const sprite = (col, r) => { const s = document.createElement('canvas'); s.width = s.height = r * 2; const g = s.getContext('2d'), q = g.createRadialGradient(r, r, 0, r, r, r); q.addColorStop(0, col + '70'); q.addColorStop(.35, col + '26'); q.addColorStop(1, col + '00'); g.fillStyle = q; g.fillRect(0, 0, r * 2, r * 2); return s; };
  const COL = ['#4F9BF0', '#6FE3FF', '#FFFFFF'], band = r => r > 10 ? 2 : r >= 2 ? 1 : 0;
  const run = () => { if (!running && W > 0) { running = true; last = performance.now(); requestAnimationFrame(frame); } };
  function frame(ts) { if (W === 0) { running = false; return; } const moved = step(ts); if (!still || moved || dirty || playing) { dirty = false; (isR() ? paintRadar : paint)(ts / 1000); } requestAnimationFrame(frame); }
  function step(ts) {
    const dt = Math.min(60, ts - last) / 1000; last = ts; let mv = false;
    for (const k of ['x', 'n', 's']) { const d = goal[k] - view[k]; if (Math.abs(d) > .002) { view[k] += still ? d : d * Math.min(1, dt * 4.5); mv = true; } }
    if (mv) { drawBase(); proj.clear(); if (sel) card(); }
    if (playing) { Tf += dt * (isR() ? 3 : 7); if (Tf >= N - 1) { Tf = N - 1; stop(); } const t = isR() ? Math.floor(Tf) : Math.round(Tf); if (t !== T || !playing) setT(t); }
    return mv;
  }
  function labels(g) {
    g.font = '500 ' + (small() ? 11 : 13) + 'px Archivo, Arial'; g.textAlign = 'center';
    for (const [n, x, y] of CITY) { if (small() && ['Lincoln', 'Southampton', 'Leeds', 'Carlisle'].includes(n)) continue; const [a, b] = pr(x, y); g.lineWidth = 3.5; g.lineJoin = 'round'; g.strokeStyle = '#0A2443CC'; g.strokeText(n, a, b + 4); g.fillStyle = '#E3EDF8'; g.fillText(n, a, b + 4); }
  }
  function paint(s) {
    SP = SP || [sprite('#3E8BE8', 24), sprite('#36B9E8', 34), sprite('#BFF4FF', 60)]; const d = dpr(); c.setTransform(1, 0, 0, 1, 0, 0); c.clearRect(0, 0, cv.width, cv.height); if (base) c.drawImage(base, 0, 0); c.setTransform(d, 0, 0, d, 0, 0);
    const z = Math.min(2.2, Math.sqrt(view.s)) * (small() ? .72 : 1), i0 = Math.floor(Tf), fr = Tf - i0, i1 = Math.min(N - 1, i0 + 1), wet = [];
    for (const g of G) {
      if (g.x == null || g.s) continue; const [x, y] = pr(g.x, g.n); if (x < -40 || y < -40 || x > W + 40 || y > H + 200) continue; const a = at(g, i0), b = at(g, i1);
      if (a == null) { c.globalAlpha = .4; c.strokeStyle = '#8296AE'; c.lineWidth = .8; c.beginPath(); c.arc(x, y, 1.7 * z, 0, 7); c.stroke(); continue; }
      const r = (a * (1 - fr) + (b == null ? a : b) * fr) * 4; if (r < .05) { c.globalAlpha = .5; c.fillStyle = '#9DB4CE'; c.fillRect(x - .8 * z, y - .7 * z, 1.6 * z, 1.4 * z); } else wet.push([g, r, x, y]);
    }
    c.globalAlpha = 1; c.globalCompositeOperation = 'lighter';
    for (const [g, r, x, y] of wet) { const b = band(r), q = SP[b], w = q.width * z * (.62 + Math.min(r, 24) / 50); c.globalAlpha = [.75, .8, 1][b]; c.drawImage(q, x - w / 2, y - w * .36, w, w * .72); }
    c.lineCap = 'round';
    for (const [g, r, x, y] of wet) {
      const b = band(r), n = [1, 2, 5][b], fall = [24, 46, 120][b] * z, len = [6, 11, 30][b] * z, sp = [.75, 1.05, 1.5][b], lw = [1, 1.35, 1.9][b] * Math.sqrt(z); c.strokeStyle = COL[b];
      for (let k = 0; k < n; k++) {
        const p = still ? .3 + .6 * ((k * .37 + g.ph) % 1) : (s * sp + g.ph + k / n + k * .13) % 1, ox = (((k * 37 + g.id * 13) % 17) - 8) * .55 * z * b, y1 = y - fall * (1 - p); c.lineWidth = lw; c.globalAlpha = Math.min(1, p * 2.2) * [.55, .75, 1][b];
        c.beginPath(); c.moveTo(x + ox + len * .12, y1 - len * Math.min(1, (1 - p) * 4)); c.lineTo(x + ox, y1); c.stroke();
        if (!still) { c.globalAlpha = (1 - p) * .55; c.lineWidth = .9; c.beginPath(); c.ellipse(x + ox, y, p * (4 + b * 4) * z, p * (2.6 + b * 2.6) * z, 0, 0, 7); c.stroke(); }
      }
      c.globalAlpha = 1; c.fillStyle = COL[b]; c.beginPath(); c.ellipse(x, y, (1.5 + b * .9) * z, (1.2 + b * .7) * z, 0, 0, 7); c.fill();
    }
    c.globalCompositeOperation = 'source-over'; c.globalAlpha = 1; labels(c);
    if (sel && sel.x != null) { const [x, y] = pr(sel.x, sel.n); c.strokeStyle = '#FFD400'; c.lineWidth = 2.5; c.beginPath(); c.ellipse(x, y, 13, 10, 0, 0, 7); c.stroke(); }
  }

  // ---- the figures at one quarter of an hour. A quarter with no reading is null, never nought
  // OFF is how many quarters the newest gauge readings are behind the end of the time line: the radar arrives first. lastQ() is the newest quarter the gauges have, up to t
  const gaugeOK = () => !!rain && rain.end != null, OFF = () => isR() && gaugeOK() ? Math.round((rad.end - rain.end) / 900) : 0, lastQ = t => Math.min(t, N - 1 - OFF());
  const at = (g, t) => { const v = g.mm[t + rain.lead + OFF()]; return v === undefined ? null : v; }, sum = (g, t, k) => { let s = 0, m = 0; for (let i = t - k + 1; i <= t; i++) { const v = at(g, i); if (v == null) m++; else s += v; } return {mm: s, miss: m, all: k}; };
  const amount = q => q.miss === q.all ? 'No reading' : (q.miss ? 'at least ' : '') + f1(q.mm) + ' mm', when = t => new Date(((isR() ? rad.end : rain.end) - (N - 1 - t) * 900) * 1000), clock = t => when(t).toISOString().slice(11, 16), known = () => isR() ? !!rad : gaugeOK();
  function say(h, p) { $('#nl_r_h1').textContent = h; $('#nl_r_sub').textContent = p; $('#nl_r_topbox').hidden = true; $('.nl-r .time').style.visibility = 'hidden'; $('#nl_r_ft').textContent = 'There is nothing to list.'; $('#nl_r_forum').innerHTML = ''; }
  const sayGone = () => { if (rain) say(rain.read === false ? 'The rain gauges could not be read' : 'No rain gauge has sent a reading in three hours', 'So ' + (rad ? 'only the radar shows where it is raining.' : 'where it is raining now is not known.')); };
__RADAR__
  function setT(t) {
    T = t; if (!playing) Tf = t; dirty = true; if (!known()) return; $('.nl-r .time').style.visibility = ''; $('#nl_r_t').value = t; $('#nl_r_t').setAttribute('aria-valuetext', DAYS[when(t).getUTCDay()] + ' ' + clock(t) + ' UTC'); if (isR()) { sayRadar(t); tick(t); return; }
    $('#nl_r_intense').hidden = true;
    const ok = G.filter(g => !g.s && at(g, t) != null), wet = ok.filter(g => at(g, t) > 0).map(g => [g, sum(g, t, 4)]).sort((a, b) => at(b[0], t) - at(a[0], t) || b[1].mm - a[1].mm), live = t === N - 1 && rain.now - rain.end <= 4500, top = [];
    for (const [g] of wet) if (g.f && !top.includes(g.f) && top.length < 2) top.push(g.f);
    const lead = live ? 'It is raining' : (t === N - 1 ? 'At ' + clock(t) + ' it was raining' : 'It was raining');
    $('#nl_r_h1').textContent = !wet.length ? (live ? 'No gauge is recording rain' : 'No gauge was recording rain') : lead + (top.length > 1 ? ' hardest in ' + top[0] + ' and ' + top[1] : top.length ? ' in ' + top[0] : '');
    $('#nl_r_sub').textContent = wet.length + ' of the ' + ok.length + ' gauges with a reading ' + (live ? 'recorded' : 'had recorded') + ' rain in the 15 minutes to ' + clock(t) + ' UTC' + (wet.length ? ', ' + (heavy[t] || 'none') + ' of them heavily.' : '.');
    $('#nl_r_topbox').hidden = !wet.length; $('#nl_r_toph').textContent = live ? 'Heaviest at this moment' : 'Heaviest at ' + clock(t);
    $('#nl_r_top').innerHTML = wet.slice(0, 5).map(([g, h]) => `<li><button type="button" data-rg="${g.id}"><span>${esc(g.name)}</span><small>${g.f ? esc(g.f) + ', ' : ''}${amount(h)} in the hour</small><b>${f1(at(g, t) * 4)} <span>mm/h</span></b></button></li>`).join('');
    tick(t);
  }
  function tick(t) {
    $('#nl_r_clock').innerHTML = clock(t) + '<span>' + (t === N - 1 ? 'Latest, ' : '') + (isR() && rad.old ? when(t).toLocaleDateString('en-GB', {day: 'numeric', month: 'short', timeZone: 'UTC'}) : DAYS[when(t).getUTCDay()]) + '</span>'; document.querySelectorAll('#nl_r_bars .b').forEach(b => b.setAttribute('opacity', +b.getAttribute('data-t') <= t ? 1 : .35)); const h = $('#nl_r_hand'); if (h) h.setAttribute('x', t * 10 + 3.4);
    if (!playing) table(); if (sel) card();
  }
  const now1 = () => T;
  function table() {
    if (!gaugeOK()) { $('#nl_r_ft').textContent = 'The rain gauges could not be read, so rain by forum is not known.'; $('#nl_r_forum').innerHTML = ''; return; }
    const T = lastQ(now1()), end = T + OFF() === N - 1, r = FO.map(f => { const g = G.filter(g => g.f === f && !g.s), ok = g.filter(q => at(q, T) != null), w = ok.filter(q => at(q, T) > 0), h = g.map(q => [q, sum(q, T, 4)]).filter(q => q[1].miss < 4).sort((a, b) => b[1].mm - a[1].mm)[0], d = g.map(q => q.h24).filter(v => v != null); return {f, n: ok.length, w: w.length, h, d: d.length ? d.reduce((a, b) => a + b, 0) / d.length : null}; })
      .filter(r => r.w > 0).sort((a, b) => (b.h ? b.h[1].mm : 0) - (a.h ? a.h[1].mm : 0));
    $('#nl_r_ft').textContent = r.length ? 'At ' + clock(T) + ' UTC. A forum is listed when any of its gauges recorded rain in the last 15 minutes, the wettest hour first.' : 'At ' + clock(T) + ' UTC no gauge in a forum had recorded rain in the last 15 minutes.';
    $('#nl_r_forum').innerHTML = !r.length ? '' : '<thead><tr><th scope="col">Forum</th><th scope="col">Gauges recording rain</th><th scope="col">Wettest gauge in the last hour</th><th scope="col" class="n">Last hour</th>' + (end ? '<th scope="col" class="n">24 hours, average</th>' : '') + '</tr></thead><tbody>' +
      r.map(r => `<tr><th scope="row">${esc(r.f)}</th><td><span class="bar" style="width:${Math.round(110 * r.w / r.n)}px"></span><span style="white-space:nowrap">${r.w} of ${r.n}</span></td><td>${r.h ? `<button type="button" class="lk" data-rg="${r.h[0].id}">${esc(r.h[0].name)}</button>` : ''}</td><td class="n">${r.h ? amount(r.h[1]) : ''}</td>${end ? `<td class="n">${r.d == null ? 'Not known' : f1(r.d) + ' mm'}</td>` : ''}</tr>`).join('') + '</tbody>';
  }
  function card() {
    const e = $('#nl_r_card'); if (!sel || !known() || !gaugeOK()) { e.hidden = true; return; } const T = lastQ(now1()), [x, y] = pr(sel.x, sel.n), v = at(sel, T); e.hidden = false; e.style.left = Math.max(500, Math.min(W - 280, x + 24)) + 'px'; e.style.top = Math.max(10, Math.min(H - 330, y - 60)) + 'px';
    const h = `<button type="button" class="x" aria-label="Close">&times;</button><b>${esc(sel.name)}</b>${esc(sel.f)}<dl><dt>At ${clock(T)}</dt><dd>${sel.s ? 'Suspect' : v == null ? 'No reading' : f1(v * 4) + ' mm/h'}</dd><dt>The hour to then</dt><dd>${amount(sum(sel, T, 4))}</dd>${T + OFF() === N - 1 ? `<dt>24 hours</dt><dd>${sel.h24 == null ? 'Not known' : f1(sel.h24) + ' mm'}</dd>` : ''}</dl><button type="button" data-ropen="${esc(sel.u)}">Open this rain gauge</button>`;
    if (e._h !== h) { e.innerHTML = h; e._h = h; }
  }
  const zoomTo = f => { const g = G.filter(g => g.f === f && g.x != null); if (!g.length) return {...HOME}; const xs = g.map(g => g.x), ns = g.map(g => g.n), a = Math.min(...xs), b = Math.max(...xs), m = Math.min(...ns), n = Math.max(...ns); return {x: (a + b) / 2, n: (m + n) / 2, s: Math.max(1.4, Math.min(5, 420 / Math.max(b - a, n - m, 60)))}; };
  function pick(g, fly) { sel = g; sc = null; dirty = true; if (fly && g.x != null) { goal = {x: g.x, n: g.n, s: 3}; $('#nl_r_zoom').value = ''; } card(); run(); }
  function clear(home) { sel = null; if (home) sc = null; dirty = true; $('#nl_r_card').hidden = true; if (home) { goal = {...HOME}; $('#nl_r_zoom').value = 'all'; } }
  function stop() { playing = false; waiting = false; $('#nl_r_play').textContent = playWord(); }
  function playWord() { return isR() ? (rad && rad.old ? 'Play those 6 hours' : 'Play the last 6 hours') : 'Play the last 24 hours'; }
  function start() { playing = true; if (Tf >= N - 1 || Tf < LOW()) Tf = LOW(); $('#nl_r_play').textContent = 'Pause'; setT(Math.floor(Tf)); run(); }
  // the bars: the share of gauges with rain (of those heard from, so that late readings do not look like rain easing off), or the intense cells in each radar picture
  function bars() {
    const lo = LOW(), ix = [...Array(N - lo).keys()].map(i => i + lo), cellsN = isR() && [...rad.at.values()].some(q => q.t >= rT(lo) && q.n > 0), v = !isR() ? count : Array.from({length: N}, (_, t) => { const q = t >= lo && has(t); return q ? (cellsN ? q.n : q.wet) : 0; }), mx = Math.max(cellsN ? 1 : .02, ...ix.map(t => v[t])), w = isR() ? 8.6 : 8;
    $('#nl_r_bars').setAttribute('viewBox', `${lo * 10} 0 ${(N - lo) * 10} 60`); $('#nl_r_bars').innerHTML = ix.map(t => `<rect class="b" data-t="${t}" x="${t * 10 + 1}" y="${60 - 54 * v[t] / mx}" width="${w}" height="${54 * v[t] / mx}" fill="${cellsN ? '#FF8A2A' : '#5FA8F5'}"/>`).join('') + `<rect id="nl_r_hand" y="0" width="${isR() ? 1.6 : 3.2}" height="60" fill="#FFD400"/>`;
    $('#nl_r_t').min = lo; $('#nl_r_ax').innerHTML = [0, .25, .5, .75, 1].map(f => `<span>${clock(Math.round(lo + (N - 1 - lo) * f))}</span>`).join('');
    $('#nl_r_barnote').textContent = !isR() ? 'The bars under the map show the share of gauges with a reading that recorded rain. With the gauges alone, the map between them is blank because nothing measures it, not because it is dry.' : cellsN ? 'The bars under the map show the number of intense rain cells in each radar picture.' : 'The bars under the map show how much of England had rain in each radar picture.';
  }
  function loadRain(d) {
    const had = gaugeOK(), was = T, name = sel && sel.u; rain = d; const enc = v => v === '' ? 0 : v === '-' ? null : v / 10;
    G = (d.gauges || []).map((g, i) => ({...g, id: i, ph: (i * .618034) % 1, mm: g.mm ? g.mm.split(',').map(enc) : []})); FO = [...new Set(G.map(g => g.f).filter(Boolean))].sort(); cfg.rain.all = G; cfg.rain.got = true; cfg.rain.read = G.length > 0; if (!gaugeOK()) { G.forEach(g => { g.mm = Array(N + d.lead).fill(null); }); if (isR()) setT(T); else if (rad) setLayer('both', true); else { stop(); clear(true); sayGone(); } dirty = true; if (view1 === 'rain') open('rain'); return; }
    count = []; heavy = []; for (let t = 0; t < N; t++) { const v = g => { const q = g.mm[t + rain.lead]; return q === undefined ? null : q; }, ok = G.filter(g => !g.s && v(g) != null), w = ok.filter(g => v(g) > 0); count.push(ok.length ? w.length / ok.length : 0); heavy.push(w.filter(g => v(g) * 4 > 10).length); }
    if (!isR()) bars(); const z = $('#nl_r_zoom'), zv = z.value;
    z.innerHTML = '<option value="all">All of England</option><option value="" hidden>Close up</option>' + FO.map(f => `<option value="${esc(f)}">${esc(f)}</option>`).join(''); z.value = zv; if (z.selectedIndex < 0) z.value = 'all';
    sel = name ? G.find(g => g.u === name) || null : null; if (!playing) setT(isR() || had && was < N - 1 ? was : N - 1); card(); if (view1 === 'rain') open('rain'); run();
  }

  // ---- the finders, one for rivers and one for rain
  const head = v => v.head == null ? 'No recent reading' : Math.abs(v.head).toFixed(2) + ' m ' + (v.head <= 0 ? 'above' : 'below'), rate = v => v.head == null ? 'Level not known' : v.rate == null ? 'Rate not known' : Math.abs(v.rate) <= .01 ? 'Steady' : (v.rate > 0 ? 'Rising ' : 'Falling ') + Math.abs(v.rate).toFixed(2) + ' m/h';
  const low = (a, b) => (a == null) - (b == null) || (a == null ? 0 : a - b), by = k => (a, b) => low(a[k] == null ? null : -a[k], b[k] == null ? null : -b[k]), mm = v => v == null ? 'No reading' : f1(v) + ' mm', az = (a, b) => (a.name + (a.at || '')).localeCompare(b.name + (b.at || ''));
  const cfg = {
    river: {all: [], what: 'river gauges', ph: 'River, gauge or forum', q: '', f: '', s: 'close', m: 'list', cur: null, show: {close: 'Near threshold', rise: 'Rising fastest', az: 'A to Z'}, sort: {close: (a, b) => low(a.head, b.head), rise: by('rate'), az},
      txt: v => [v.name, v.at, v.f].filter(Boolean).join(', '), row: v => `<b>${esc(v.name)}</b><span class="v ${v.head == null ? 't-quiet' : v.head <= 0 ? 't-sev' : v.head <= 1 && v.rate > .01 ? 't-alert' : ''}">${head(v)}</span><small>${esc([v.at, v.f].filter(Boolean).join(', '))}</small><small class="r">${rate(v)}</small>`,
      col: v => v.head == null ? '#C9D1D9' : v.head <= 0 ? '#C2202A' : v.head <= 1 && v.rate > .01 ? '#F0902B' : '#5B7FA6'},
    rain: {all: [], what: 'rain gauges', ph: 'Gauge or forum', q: '', f: '', s: 'h1', m: 'list', cur: null, show: {h1: 'Last hour', h24: 'Last 24 hours', wet: 'Wettest month', dry: 'Driest month', az: 'A to Z'}, sort: {h1: (a, b) => (a.s - b.s) || by('h1')(a, b) || by('h24')(a, b), h24: (a, b) => (a.s - b.s) || by('h24')(a, b), wet: by('pc'), dry: (a, b) => low(a.pc, b.pc), az},
      txt: v => [v.name, v.f].filter(Boolean).join(', '), row: v => { const mon = cfg.rain.s === 'wet' || cfg.rain.s === 'dry', a = mon ? (v.pc == null ? 'Not compared' : v.pc + '% of mean') : cfg.rain.s === 'h24' ? mm(v.h24) + (v.h24 == null ? '' : ' in 24 hours') : mm(v.h1) + (v.h1 == null ? '' : ' in the hour'), b = v.s ? 'Suspect readings' : mon ? (v.mo == null ? 'Days missing' : f1(v.mo) + ' mm this month') : cfg.rain.s === 'h24' ? mm(v.h1) + ' in the hour' : mm(v.h24) + ' in 24 hours'; return `<b>${esc(v.name)}</b><span class="v">${a}</span><small>${esc(v.f)}</small><small class="r">${b}</small>`; },
      col: v => { if (cfg.rain.s === 'wet' || cfg.rain.s === 'dry') return v.pc == null ? '#C9D1D9' : v.pc >= 150 ? '#0B5A80' : v.pc >= 110 ? '#1580B0' : v.pc > 90 ? '#9AA5B1' : v.pc > 50 ? '#D09A78' : '#B06234'; const h = v.h24; return h == null || v.s ? '#C9D1D9' : h > 20 ? '#053D7E' : h > 10 ? '#1B5FA8' : h > 5 ? '#3F8BD3' : h > .2 ? '#7FB1E3' : '#DCE3EA'; }}
  };
  let month = null;      // the comparison of every gauge's month, read only when somebody asks for it
  const wantMonth = () => { if (cfg.rain.s === 'wet' || cfg.rain.s === 'dry') { if (!month) tell('month|1'); } };
  const rows = o => { const q = o.q.toLowerCase().trim(); return o.all.filter(v => (!o.f || v.f === o.f) && (!q || o.txt(v).toLowerCase().includes(q))).sort(o.sort[o.s]); }, box = k => document.querySelector(`.nl-r-find[data-find="${k}"] .body`);
  function finder(k) {
    const o = cfg[k], e = box(k), fs = [...new Set(o.all.map(v => v.f).filter(Boolean))].sort(); if (o.f && !fs.includes(o.f)) o.f = '';
    e.innerHTML = `<div class="f"><label class="w">Search<input type="search" data-k="q" autocomplete="off" value="${esc(o.q)}" placeholder="${o.ph}"></label><label>Forum<select data-k="f"><option value="">All of England</option>${fs.map(f => `<option value="${esc(f)}"${o.f === f ? ' selected' : ''}>${esc(f)}</option>`).join('')}</select></label><label>Order by<select data-k="s">${Object.entries(o.show).map(([a, b]) => `<option value="${a}"${o.s === a ? ' selected' : ''}>${b}</option>`).join('')}</select></label></div><div class="row2"><div class="seg" role="group" aria-label="Show as"><button type="button" data-m="list" aria-pressed="${o.m === 'list'}">List</button><button type="button" data-m="map" aria-pressed="${o.m === 'map'}">Map</button></div><span class="ct" role="status"></span></div><div class="slot"></div>`; fill(k);
  }
  function fill(k, keep) {
    const o = cfg[k], r = rows(o), e = box(k), s = e.querySelector('.slot'); if (!s) return; const y = s.firstChild ? s.firstChild.scrollTop : 0, mon = k === 'rain' && (o.s === 'wet' || o.s === 'dry');
    e.querySelector('.ct').textContent = mon && !month ? 'Comparing every gauge with its mean' : mon && month.why ? month.why : o.all.length ? `${r.length} of ${o.all.length} ${o.what}` : '';
    if (o.m === 'list') s.innerHTML = `<ul class="list">${r.map(v => `<li><button type="button" data-r="${esc(v.u)}" aria-current="${v.u === o.cur}">${o.row(v)}</button></li>`).join('') || `<li class="none">${o.all.length ? 'No gauge matches.' : !o.got ? 'Reading the gauges.' : o.read ? 'There are no gauges to list.' : 'The gauges could not be read, so their state is not known.'}</li>`}</ul>`;
    else {
      const p = r.filter(v => v.x != null); let b = [70, -664, 595, 664]; if (o.f && p.length) { const g = o.all.filter(v => v.f === o.f && v.x != null), xs = g.map(v => v.x), ns = g.map(v => v.n), w = Math.max(40, Math.max(...xs) - Math.min(...xs)) * 1.3, h = Math.max(40, Math.max(...ns) - Math.min(...ns)) * 1.3; b = [(Math.max(...xs) + Math.min(...xs)) / 2 - w / 2, -(Math.max(...ns) + Math.min(...ns)) / 2 - h / 2, w, h]; }
      const u = Math.max(b[2] / 595, b[3] / 664), dot = v => `<circle data-r="${esc(v.u)}" cx="${v.x}" cy="${-v.n}" r="${(v.u === o.cur ? 11 : 5.5) * u}" fill="${o.col(v)}" stroke="${v.u === o.cur ? '#FFD400' : '#0B2545'}" stroke-width="${(v.u === o.cur ? 4 : .8) * u}"><title>${esc(o.txt(v))}</title></circle>`;
      s.innerHTML = `<svg class="fm" viewBox="${b.join(' ')}" role="img" aria-label="Map of the ${o.what}. The list holds the same gauges.">${OUT ? `<path class="near" d="${OUT.Scotland}${OUT.Wales}"/><path class="land" d="${OUT.England}"/>` : ''}${[...p].reverse().sort((a, b) => (a.u === o.cur) - (b.u === o.cur)).map(dot).join('')}</svg>`;
    }
    if (keep) s.firstChild.scrollTop = y;
  }
  function open(k) { const o = cfg[k]; if (!o.cur && o.all.length) { o.cur = rows({...o, q: '', f: ''})[0].u; tell(k + '|' + o.cur); } const a = document.activeElement, i = o.all.length && a && a.getAttribute && box(k).contains(a) ? a.getAttribute('data-k') : null; if (box(k).firstChild && box(k)._n === o.all.length) fill(k, true); else if (!i) { finder(k); box(k)._n = o.all.length; } else fill(k, true); }
  function go(k) {
    view1 = k; for (const s of ['now', 'river', 'rain', 'fc', 'net']) $('#nl_r_' + s).hidden = s !== k; document.querySelectorAll('[data-nl-view]').forEach(b => b.setAttribute('aria-pressed', b.getAttribute('data-nl-view') === k)); if (k !== 'now') { if (cfg[k]) open(k); if (playing) { stop(); setT(Math.round(Tf)); } }
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('nl_rr_view', k); if (window.jQuery) jQuery('#nl_r_' + k).find('.shiny-bound-output').addBack().trigger('shown'); if (k === 'now') run(); document.dispatchEvent(new CustomEvent('nl:view', {detail: k}));
  }
  const chosen = (k, u) => { cfg[k].cur = u; tell(k + '|' + u); if (box(k).firstChild) fill(k, true); };

  document.addEventListener('DOMContentLoaded', () => {
    cv = $('#nl_r_cv'); if (!cv) return; c = cv.getContext('2d');
    new ResizeObserver(() => { const b = cv.getBoundingClientRect(); W = b.width; H = b.height; if (!W) return; proj.clear(); const d = dpr(); cv.width = W * d; cv.height = H * d; drawBase(); dirty = true; if (sel) card(); run(); }).observe(cv);
    const wake = $('#nl_r_still'), words = () => { wake.textContent = still ? 'Start the movement' : 'Stop the movement'; wake.setAttribute('aria-pressed', still); dirty = true; }; words(); wake.onclick = () => { still = !still; words(); };
    cv.onclick = e => { if (!known()) return; const b = cv.getBoundingClientRect(), x = e.clientX - b.left, y = e.clientY - b.top;
      if (isR() && cells) { let o = null, d = 2500; for (const q of clusters(T)) { const [a, w] = pr(q.x, q.y), k = (a - x) ** 2 + (w - y) ** 2; if (k < d) { d = k; o = q; } } if (o) { pickC(o.i, true); return; } } if (layer === 'radar' || !gaugeOK()) { clear(); return; } let m = null, d = 24 * 24; for (const g of G) { if (g.x == null || g.s) continue; const [a, q] = pr(g.x, g.n), k = (a - x) ** 2 + (q - y) ** 2 - (at(g, lastQ(T)) > 0 ? 120 : 0); if (k < d) { d = k; m = g; } } if (m) pick(m); else clear(); };
    $('#nl_r_zoom').onchange = e => { goal = e.target.value === 'all' ? {...HOME} : zoomTo(e.target.value); clear(); if (sc) { sc = null; if (isR()) setT(T); } run(); };
    legend(); $('#nl_r_cells').onchange = e => { cells = e.target.checked; dirty = true; };
    document.querySelectorAll('[data-layer]').forEach(b => { b.onclick = () => setLayer(b.getAttribute('data-layer')); if (b.getAttribute('data-layer') !== 'gauge') b.disabled = true; });
    document.querySelectorAll('[data-tot]').forEach(b => { b.onclick = () => { if (playing) stop(); tot = +b.getAttribute('data-tot'); proj.clear(); document.querySelectorAll('[data-tot]').forEach(q => q.setAttribute('aria-pressed', q === b)); legend(); setT(T); }; });
    $('#nl_r_t').oninput = e => { stop(); setT(+e.target.value); };
    $('#nl_r_play').onclick = () => { if (playing) { const t = isR() ? Math.floor(Tf) : Math.round(Tf); stop(); setT(t); } else if (waiting) stop(); else if (isR() && [...rad.at.keys()].some(t => !R.has(t))) { waiting = true; $('#nl_r_play').textContent = 'Reading the pictures'; failed = false; want(); } else start(); };
    document.querySelectorAll('.nl-r-find').forEach(e => { const k = e.getAttribute('data-find'), o = cfg[k];
      e.addEventListener('input', x => { const a = x.target.getAttribute('data-k'); if (!a) return; o[a] = x.target.value; if (a === 's' && k === 'rain') wantMonth(); fill(k); });
      e.addEventListener('click', x => { const b = x.target.closest('[data-m]'), r = x.target.closest('[data-r]'); if (b) { o.m = b.getAttribute('data-m'); e.querySelectorAll('[data-m]').forEach(q => q.setAttribute('aria-pressed', q === b)); fill(k); } if (r) { const u = r.getAttribute('data-r'), l = r.tagName === 'BUTTON'; chosen(k, u); if (l) { const n = [...e.querySelectorAll('[data-r]')].find(q => q.getAttribute('data-r') === u); if (n) n.focus({preventScroll: true}); } if (innerWidth <= 1150) e.nextElementSibling.scrollIntoView(); } }); });
    document.addEventListener('click', e => { if (!e.target.closest) return; const v = e.target.closest('[data-nl-view]'), o = e.target.closest('[data-ropen]'), g = e.target.closest('[data-rg]'), p = e.target.closest('[data-rp]'), k = e.target.closest('[data-rc]');
      if (v) go(v.getAttribute('data-nl-view')); if (o) { chosen('rain', o.getAttribute('data-ropen')); go('rain'); fill('rain'); const on = box('rain').querySelector('[aria-current="true"]'); if (on) on.scrollIntoView({block: 'nearest'}); scrollTo(0, 0); }
      if (k) { pickC(k.getAttribute('data-rc'), true); if (small() || k.closest('#nl_r_all')) $('.nl-r-hero').scrollIntoView(); }
      if (g) { pick(G[+g.getAttribute('data-rg')], true); if (small() || g.closest('#nl_r_forum')) $('.nl-r-hero').scrollIntoView(); } if (p) tell('per|' + p.getAttribute('data-rp')); if (e.target.closest('.nl-r .card .x')) clear(true); });
    document.addEventListener('change', e => { if (e.target.getAttribute && e.target.getAttribute('data-rshort') != null) tell('short|' + (e.target.checked ? 1 : 0)); });
    if (!window.jQuery) return;
    const feed = {nl_rr_rain: loadRain, nl_rr_radar: loadRadar, nl_rr_det: d => { DET[d.t] = d; for (const k of Object.keys(DET)) if (rad && !rad.at.has(+k)) delete DET[k]; if (isR() && !playing) below(); }, nl_rr_river: d => { cfg.river.all = d.rows || []; cfg.river.got = true; cfg.river.read = d.read; if (view1 === 'river') open('river'); }, nl_rr_month: d => { month = d; const m = {}; (d.rows || []).forEach(r => { m[r.u] = r; }); G.forEach(g => { const r = m[g.u]; g.pc = r ? r.pc : null; g.mo = r ? r.mm : null; }); if (view1 === 'rain') fill('rain'); }};
    const put = feed.nl_rr_rain; feed.nl_rr_rain = d => { put(d); if (month) feed.nl_rr_month(month); };
    jQuery(document).on('shiny:value', e => { const f = feed[e.name]; if (!f) return; e.preventDefault(); if (e.value) f(JSON.parse(e.value)); });
    jQuery(document).on('shiny:connected', () => { Shiny.setInputValue('nl_rr_view', view1); Shiny.addCustomMessageHandler('nl_rr_pictures', m => loadPictures(m.fail ? m : {pictures: JSON.parse(m.pictures)})); Shiny.addCustomMessageHandler('nl_rr_open', m => { cfg[m.view].cur = m.u; go(m.view); if (box(m.view).firstChild) { fill(m.view); const on = box(m.view).querySelector('[aria-current="true"]'); if (on) on.scrollIntoView({block: 'nearest'}); } }); });
  });
})();
)---"))

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `nl` holds what new_look_server() already has: quiet, tbl and strip (functions), board, gauges, traces, links and forum_of (reactives), and app. Returns open(id), which
# shows one river gauge.
nl_rain_server <- function(input, output, session, nl) {
  quiet <- nl$quiet; tbl <- nl$tbl; strip <- nl$strip; app <- nl$app; no_board <- "The river levels could not be read, so their state is unknown."
  here   <- function() req(identical(input$main_tabs, "Rivers and rain"), cancelOutput = TRUE)
  json   <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", digits = NA))
  river  <- reactiveVal(NULL); rain <- reactiveVal(NULL); per <- reactiveVal(1L); short <- reactiveVal(FALSE); month <- reactiveVal(FALSE)
  shapes <- reactive({ app$data_version(); quiet(fetch_lrf_shapes()) })
  # One row for each rain gauge. NULL when they could not be read.
  gauges <- reactive({ invalidateLater(120000, session); app$data_version(); d <- quiet(rain_prepare(as.data.table(fetch_rain_gauges(RAIN_MAX_READING)))); if (is.null(d) || nrow(d) == 0L) NULL else d })
  forums <- reactive({ r <- gauges(); if (is.null(r)) NULL else quiet(nl_forum_at(r$lat, r$long, shapes())) %||% rep(NA_character_, nrow(r)) })
  row_of <- function(u) { r <- gauges(); if (is.null(r)) return(NULL); k <- match(u %||% "", r$measure_uri); if (is.na(k)) { v <- ifelse(rain_suspect(r, "mm_1h"), NA_real_, r$mm_1h); k <- order(-ifelse(is.na(v), -1, v))[1L] }; c(as.list(r[k]), list(forum = forums()[k])) }

  observeEvent(input$nl_rr, {
    k <- sub("\\|.*$", "", input$nl_rr); v <- sub("^[^|]*\\|", "", input$nl_rr)
    if (k == "river") river(v) else if (k == "rain") rain(v) else if (k == "month") month(TRUE) else if (k == "short") short(identical(v, "1")) else if (k == "per" && v %in% as.character(RAIN_PERIODS)) per(as.integer(v))
  })

  nl_radar_server(input, output, session, nl, here, json)
  nl_catch_server(input, output, session, nl, here, json)
  show <- function(id) { river(id); session$sendCustomMessage("nl_rr_open", list(view = "river", u = id)) }
  nl_net_server(input, output, session, nl, here, json, show)

  # The feeds. Each waits until its page is open, and is sent again only when it has changed.
  output$nl_rr_rain <- renderText({
    here(); invalidateLater(60000, session); r <- gauges(); if (is.null(r)) return(json(list(read = FALSE, end = NA, lead = NL_LEAD, gauges = list())))
    last <- floor(as.numeric(Sys.time()) / 900); json(nl_rain_feed(r, tbl(fetch_rain_steps(last, RAIN_MAX_READING)), last, forums(), now = last * 900, strip = strip))
  })
  rivers <- reactive({
    pos <- tbl(fetch_rt_register()); if (!is.null(pos) && "measure_uri" %in% names(pos)) { for (v in c("lat", "long", "easting", "northing")) if (!(v %in% names(pos))) pos[[v]] <- NA_real_; b <- nl$board(); pos <- pos[measure_uri %in% b$measure_uri & !duplicated(measure_uri)]; ll <- rain_latlong(pos$lat, pos$long, pos$easting, pos$northing); pos <- data.frame(measure_uri = pos$measure_uri, lat = ll$lat, long = ll$long) } else pos <- NULL
    quiet(nl_river_rows(nl$board(), nl$gauges(), pos, nl$forum_of(), shapes(), strip))
  })
  output$nl_rr_river <- renderText({ here(); req(identical(input$nl_rr_view, "river"), cancelOutput = TRUE); x <- rivers(); json(list(read = !is.null(x), rows = x %||% list())) })
  output$nl_rr_month <- renderText({
    here(); req(month(), cancelOutput = TRUE); r <- gauges(); today <- rain_day_of(nl_utc()); start <- as.Date(format(today, "%Y-%m-01")); days <- as.integer(today - start)
    if (is.null(r)) return(json(list(why = "The rain gauges could not be read"))); if (days < 1L) return(json(list(why = "The month has no whole day yet")))
    means <- tbl(fetch_rain_month_means(as.integer(format(start, "%m")), days)); if (is.null(means) || nrow(means) == 0L) return(json(list(why = "The long-term means are not in the warehouse yet")))
    x <- nl_month_share(r, tbl(fetch_rain_month_totals(start, today, RAIN_MAX_READING)), means, days); json(if (is.null(x)) list(why = "The month's rain could not be read") else list(rows = x))
  })
  for (o in c("nl_rr_rain", "nl_rr_river", "nl_rr_month")) outputOptions(output, o, suspendWhenHidden = FALSE)

  # ---- One river gauge
  gauge <- reactive({
    g <- nl$gauges(); if (is.null(g)) return(NULL); u <- river(); k <- match(u %||% "", g$measure_uri); if (!is.na(k)) return(as.list(g[k, , drop = FALSE]))
    b <- as.data.frame(nl$board()); i <- match(u %||% "", b$measure_uri)      # on the board but silent: shown as not known, not swapped for another
    if (!is.na(i)) return(list(silent = TRUE, measure_uri = b$measure_uri[i], river = b$gauge_river[i], gauge = b$gauge_station[i], last_value = as.numeric(b$last_value[i]), last_time = as.POSIXct(b$last_time[i], tz = "UTC")))
    if (nrow(g) == 0L) NULL else as.list(g[1L, , drop = FALSE])
  })
  near <- reactive({      # the nearest rain gauge, or why there is none
    g <- gauge(); if (is.null(g)) return(NULL); r <- gauges(); if (is.null(r)) return(list(why = "The rain gauges could not be read."))
    p <- tbl(fetch_gauge_position(g$measure_uri)); if (is.null(p) || nrow(p) == 0L || is.na(p$lat[1L])) return(list(why = "This gauge has no position, so the nearest rain gauge is not known."))
    n <- nl_near_rain(r, as.numeric(p$lat[1L]), as.numeric(p$long[1L])); if (is.null(n)) list(why = "No rain gauge within 30 km has a usable reading.") else list(near = n)
  })
  output$nl_gauge <- renderUI({
    g <- gauge(); if (is.null(g)) return(tagList(tags$h1("Rivers"), tags$p(class = "nl-lede", if (is.null(nl$gauges())) no_board else "No gauge with a threshold has a recent reading.")))
    title <- strip(nl_gauge_title(g$river, g$gauge))
    if (isTRUE(g$silent)) return(tagList(tags$h1(title), tags$p(class = "nl-lede", sprintf("It has sent no reading in the last three hours, so its level is unknown, not safe.%s", if (is.na(g$last_time) || is.na(g$last_value)) "" else sprintf(" It last read %.2f\u00a0m on %s UTC.", g$last_value, nl_cap(sub(" 0", " ", format(nl_utc(g$last_time), "%A %d %B at %H:%M"))))))))
    age <- round(as.numeric(difftime(Sys.time(), g$last_time, units = "mins"))); f <- app$inforce(); tr <- nl$traces()[[g$measure_uri]]; if (is.null(tr)) { tr <- tbl(fetch_level_traces(g$measure_uri)); if (!is.null(tr) && nrow(tr) == 0L) tr <- NULL }
    rn <- near(); hours <- if (is.null(rn$near)) NULL else tbl(fetch_rain_hours(rn$near$measure_uri, RAIN_MAX_READING)); why <- rn$why %||% if (is.null(hours) || nrow(hours) == 0L) "The hourly rain could not be read."
    crossed <- if (g$headroom <= 0) nl_crossed(tr, g$threshold) else as.POSIXct(NA)
    now <- if (is.null(f)) INFORCE_UNKNOWN else { k <- which(f$flood_area_id == g$area_id & f$severity_level %in% 1:3); if (length(k) == 0L) "Nothing is in force for its target area." else sprintf("%s in force for its target area.", IN_FORCE_LABELS[[as.character(min(f$severity_level[k]))]]) }
    t0 <- if (is.null(tr) || nrow(tr) == 0L) as.numeric(g$last_time) - 86400 else as.numeric(min(tr$hour)) + 1800; X <- nl_x_axis(t0, as.numeric(g$last_time)); rh <- if (is.null(why)) hours[as.numeric(hour) + 3600 > t0 & as.numeric(hour) < as.numeric(g$last_time)] else NULL
    tagList(tags$h1(title),
      tags$p(class = "nl-lede", sprintf("It stands at %.2f\u00a0m, %s its threshold, and is %s. %s%s", g$last_value, nl_headroom_text(g$headroom), if (is.na(g$rate)) "reading too late to give a rate" else sub("^rising", if (g$headroom <= 0) "still rising by" else "rising by", sub("^falling", "falling by", nl_rate_text(g$rate))),
        if (is.na(crossed)) "" else sprintf("It passed the threshold at about %s UTC. ", format(round(nl_utc(crossed), "hours"), "%H:%M")), now)),
      tags$div(class = "nl-scroll", tags$div(class = "nl-charts", tags$p(if (is.null(rn$near)) "Rain, mm an hour" else sprintf("Rain at %s, mm an hour", nl_cap(strip(rn$near$station)))), if (is.null(rh) || nrow(rh) == 0L) tags$p(class = "nl-note", style = "font-weight:400", why %||% "No hourly rain to draw.") else nl_rain_chart(rh, X),
        tags$p("Level, metres"), if (is.null(tr) || nrow(tr) < 2L) tags$p(class = "nl-note", style = "font-weight:400", "The last 24 hours could not be drawn for this gauge.") else nl_level_chart(tr, g, X, crossed))),
      tags$p(class = "nl-soft", style = "margin-top:18px", sprintf("The last reading is %d %s old. The rate uses the time between readings, so a late gauge does not look steady.%s", age, nl_plural(age, "minute"), if (is.null(rn$near)) "" else sprintf(" The rain gauge is %.0f km away and has had %s in 24 hours.", max(1, rn$near$km), rain_mm(rn$near$mm_24h)))))
  })

  # ---- One rain gauge
  output$nl_rain_gauge <- renderUI({
    g <- row_of(rain()); if (is.null(g)) return(tagList(tags$h1("Rain gauges"), tags$p(class = "nl-lede", "The rain gauges could not be read, so where it is raining is not known.")))
    age <- g$age_min; p <- suppressWarnings(as.numeric(g$period)); quarter <- !is.na(p) && p == 900; sus <- rain_suspect(as.data.table(g[names(g) != "forum"]), "mm_24h") || rain_suspect(as.data.table(g[names(g) != "forum"]), "mm_1h"); at <- if (is.na(g$last_time)) "" else format(nl_utc(g$last_time), "%H:%M")
    now <- if (is.na(age)) "It has sent no reading in the last few days, so whether it is raining here is not known." else if (g$stale) sprintf("Its last reading was %s, so whether it is raining here is not known.", rain_age_text(age)) else if (is.na(g$last_value)) "Its newest reading cannot be right, and is ignored." else if (!quarter) sprintf("Its newest reading, at %s UTC, is %s.", at, rain_mm(g$last_value)) else if (g$last_value > 0) sprintf("It %s here at %.1f\u00a0mm an hour, from the 15 minutes to %s UTC.", if (age <= 60) "is raining" else "was raining", g$last_value * 4, at) else sprintf("No rain in the 15 minutes to %s UTC.", at)
    fig <- function(v, w) tags$div(tags$b(if (is.na(v)) "-" else sprintf("%.1f", v)), tags$span(w)); n <- if (is.na(g$n_24h)) 0 else g$n_24h; full <- g$n_expected
    tagList(tags$h1(nl_cap(strip(g$station))), tags$p(class = "nl-lede", if (!is.na(g$forum)) paste0(g$forum, ". "), now),
      tags$div(class = "four", fig(g$mm_1h, "mm in the last hour"), fig(g$mm_12h, "mm in 12 hours"), fig(g$mm_24h, "mm in 24 hours"), tags$div(tags$b(sprintf("%d%%", as.integer(min(100, round(100 * n / full))))), tags$span("of the day's readings received"))),
      if (sus) tags$p(class = "t-sev", style = "margin-top:12px;font-weight:600", "Its readings are suspect: some are impossible, or a total is more than any UK gauge has recorded. It is left out of the map and the headline."))
  })
  output$nl_rain_day <- renderUI({
    g <- row_of(rain()); if (is.null(g)) return(NULL); h <- tbl(fetch_rain_hours(g$measure_uri, RAIN_MAX_READING)); now <- nl_utc()
    tagList(tags$div(class = "hd", tags$h2("The last 24 hours")), if (is.null(h)) tags$p("The hourly rain could not be read.") else if (nrow(h) == 0L) tags$p("It has sent no reading in the last 24 hours, so its rain is not known.")
      else tagList(tags$p(class = "nl-soft", "Rain in each hour, and the running total. A grey mark is an hour with no reading."), tags$div(class = "nl-scroll", nl_day_chart(h, now, nl_cap(strip(g$station))))))
  })

  # ---- The long-term pattern, for either page
  long <- function(g, title) {
    n <- per(); now <- nl_utc(); start <- rain_default_start(rain_period_starts(now, n), n); name <- nl_cap(strip(g$station))
    head <- tags$div(class = "hd", tags$h2(title), tags$div(class = "seg", role = "group", `aria-label` = "Period", lapply(names(RAIN_PERIODS), function(w) tags$button(type = "button", `data-rp` = RAIN_PERIODS[[w]], `aria-pressed` = if (RAIN_PERIODS[[w]] == n) "true" else "false", w))))
    no <- function(...) tagList(head, tags$p(...)); id <- rt_text(g$wiski_id)
    if (!nzchar(id)) return(no(name, " has no WISKI ID, so it cannot be matched to HadUK-Grid."))
    ref <- tbl(fetch_rain_reference(id, as.integer(format(start, "%m")), n)); if (is.null(ref)) return(no("The long-term pattern is not in the warehouse yet. It appears here once job 44 has run."))
    if (nrow(ref) == 0L) return(no("HadUK-Grid has no complete record for ", name, " over ", rain_period_label(start, n), "."))
    daily <- tbl(fetch_rain_period(g$measure_uri, start, RAIN_MAX_READING)); if (is.null(daily)) return(no("The rain at ", name, " since ", nl_md(start), " could not be read."))
    run <- rain_period_running(daily, now, start, short()); l <- run$line; day <- function(d) sub("^0", "", format(start + d - 1L, "%d %B")); over <- isTRUE(run$override) && run$short > 0L
    few <- tags$label(class = "fewdays", tags$input(type = "checkbox", `data-rshort` = "", checked = if (short()) NA), "Count days with too few readings. The total is then a minimum.")
    if (nrow(l) == 0L) return(tagList(head, tags$p(if (!is.na(run$gap)) sprintf("%s has too few readings on %s to total %s. A day counts only with 95%% of its readings.", name, day(run$gap), rain_period_label(start, n)) else sprintf("%s has only just begun, so there is no whole day to compare yet.", rain_period_label(start, n))), if (!is.na(run$gap)) few))
    end <- l[.N]; r <- as.data.table(ref)[ref$day == end$day]; share <- if (!over && nrow(r) > 0L && isTRUE(r$mean > 0)) sprintf("%.0f%% of the mean", 100 * end$cum / r$mean) else NULL; stand <- rain_standing(end$cum, r)
    key <- function(col, w) tags$span(tags$i(style = paste0("background-image:linear-gradient(", col, ",", col, ")")), w); C <- RAIN_PERIOD_COLOURS
    tagList(head, tags$p(tags$strong(sprintf("%s%.0f\u00a0mm since %s%s", if (over) "At least " else "", end$cum, day(1L), if (is.null(share)) "" else paste0(", ", share))), if (over) ". That is a minimum, so it is not compared with the lines." else if (is.null(share)) sprintf(", %s, to the end of %s.", stand, day(end$day)) else sprintf(" for the same days, and %s. That is to the end of %s.", stand, day(end$day))),
      tags$div(class = "nl-scroll", nl_period_chart(ref, run, start, n, name)),
      tags$div(class = "kk", key(C$wetter, "Wetter than the mean"), key(C$drier, "Drier"), key(C$band_inner, "Middle 80% of years"), key(C$band_mid, "Middle 90%"), key(C$band_outer, "Every year")),
      tags$p(class = "nl-note", style = "margin-top:12px", sprintf("Long-term pattern: HadUK-Grid at the gauge, %d complete years from %d to %d. The mean covers %s. %s%sRain days run from 09:00 to 09:00 UTC. HadUK-Grid is worked out from rain gauges, this one perhaps among them.", as.integer(ref$years[1L]), as.integer(ref$first_year[1L]), as.integer(ref$last_year[1L]), if (isTRUE(ref$normal_years[1L] > 0L)) "1991 to 2020" else "every complete year",
        if (over) sprintf("%d %s too few readings and still count. ", run$short, if (run$short == 1L) "day has" else "days have") else if (!is.na(run$gap)) sprintf("The line stops before %s, a day with too few readings. ", day(run$gap)) else "", if (is.null(run$today)) "" else "The open circle is today so far. ")),
      if (!is.na(run$gap) || short()) few)
  }
  output$nl_rain_long  <- renderUI({ g <- row_of(rain()); if (is.null(g)) NULL else long(g, "Against the long-term pattern") })
  output$nl_river_long <- renderUI({ n <- near(); if (is.null(n$near)) return(NULL); tagList(long(n$near, "Rain here against the long-term pattern"), tags$p(class = "nl-soft", style = "margin-top:14px", sprintf("This is %s, the nearest rain gauge. ", nl_cap(strip(n$near$station))), tags$button(type = "button", class = "lk", `data-ropen` = n$near$measure_uri, "Open it"))) })

  list(open = show)
}
