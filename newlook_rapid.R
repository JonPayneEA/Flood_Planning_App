# =============================================================================
# newlook_rapid.R -- the rapid flood guidance page of the new look, and its notice on Now.
#
# The guidance is a set of polygons drawn by the Flood Forecasting Centre when heavy showers threaten, read from the feed by job 36 and counted by job 37.
# In order: the plain functions (tested on their own), the page and its styles, then nl_rapid_server(), which new_look_server() calls.
#
# The rule of newlook.R holds here too: a feed that could not be read is "not known", never "none in force".
# =============================================================================

NL_RAPID <- "Rapid guidance"
NL_WET_FLOOR <- 4         # mm in the last hour. A gauge outside the polygons is not worth a line below this, however dry it is inside
NL_FEED_LATE <- 90        # minutes since the feed was last checked, after which the page says that it may be out of date

# The spells of guidance, newest first: one row for each unbroken run of updates that gave some. `upd` is fetch_rfg_updates(). `key` is the last update of the
# spell, whose polygons the page draws. `end` is when an update first said there was none, or the last update when the polygons ran out with no such word.
nl_spells <- function(upd) {
  none <- data.frame(key = character(), start = as.POSIXct(character(), tz = "UTC"), end = as.POSIXct(character(), tz = "UTC"), live = logical(), polygons = integer(), stringsAsFactors = FALSE)
  if (is.null(upd) || nrow(upd) == 0L) return(none)
  u <- as.data.frame(upd); u$last_updated <- as_utc(u$last_updated); u$issued_at <- as_utc(u$issued_at); live_key <- rfg_current(upd)$update_key; u <- u[order(u$last_updated), , drop = FALSE]
  on <- as.logical(u$is_present) %in% TRUE; run <- cumsum(c(TRUE, diff(on) != 0)); k <- split(seq_along(on), run); k <- k[vapply(k, function(i) on[i[1L]], logical(1))]
  if (length(k) == 0L) return(none)
  o <- do.call(rbind, lapply(k, function(i) {
    last <- i[length(i)]; live <- !is.null(live_key) && u$update_key[last] == live_key; t <- c(u$issued_at[i], u$last_updated[i[1L]])
    data.frame(key = as.character(u$update_key[last]), start = min(t, na.rm = TRUE), end = if (live) as.POSIXct(NA, tz = "UTC") else if (last < nrow(u)) u$last_updated[last + 1L] else u$last_updated[last],
               live = live, polygons = as.integer(u$n_polygons[last]), stringsAsFactors = FALSE)
  }))
  o <- o[rev(seq_len(nrow(o))), , drop = FALSE]; rownames(o) <- NULL; o
}

# "16 December, 13:10 to 21:45", or "22:10 on 16 December to 01:30 on 17 December".
nl_spell_text <- function(s) {
  a <- s$start; b <- s$end; d <- function(t) sub("^0", "", nl_day(as.Date(t), "%d %B")); h <- function(t) format(t, "%H:%M", tz = "UTC")
  if (is.na(b)) sprintf("%s, from %s", d(a), h(a)) else if (as.Date(a) == as.Date(b)) sprintf("%s, %s to %s", d(a), h(a), h(b)) else sprintf("%s on %s to %s on %s", h(a), d(a), h(b), d(b))
}

nl_compass <- function(dx, dy) c("east", "north east", "north", "north west", "west", "south west", "south", "south east")[round(atan2(dy, dx) / (pi / 4)) %% 8 + 1]

# The rain gauges under the polygons, and those outside every one of them that had more in the last hour than the wettest inside. `r` is rain_prepare(), `polys` the
# polygons, `pick` one polygon's number or NULL for all. With one picked, "inside" is that polygon alone; "outside" is still outside them all. NULL when either
# was not read. Gauges that are silent, or whose readings cannot be rain, are left out and counted in `left_out`.
nl_rapid_rain <- function(r, polys, pick = NULL, floor = NL_WET_FLOOR) {
  if (is.null(r) || nrow(r) == 0L || is.null(polys) || nrow(polys) == 0L) return(NULL)
  r <- as.data.frame(r); r <- r[r$placed %in% TRUE & !(r$stale %in% TRUE) & !is.na(r$mm_1h), , drop = FALSE]; bad <- rain_suspect(r, "mm_1h"); left <- sum(bad); r <- r[!bad, , drop = FALSE]
  cols <- function(d, polygon, km, side) data.frame(name = as.character(d$station), mm_1h = d$mm_1h, mm_12h = d$mm_12h, lat = d$lat, long = d$long, polygon = polygon, km = km, side = side, stringsAsFactors = FALSE)
  if (nrow(r) == 0L) { z <- cols(r, integer(), numeric(), character()); return(list(inside = z, outside = z, most = NA_real_, left_out = left)) }
  p <- sf::st_make_valid(sf::st_geometry(sf::st_transform(sf::st_zm(polys), 27700))); g <- sf::st_geometry(sf::st_transform(sf::st_as_sf(r[c("long", "lat")], coords = c("long", "lat"), crs = 4326), 27700))
  hit <- sf::st_intersects(g, p); inn <- lengths(hit) > 0L; no <- as.integer(polys$polygon_number)
  at <- if (is.null(pick)) inn else vapply(hit, function(h) pick %in% no[h], logical(1))
  inside <- cols(r[at, ], if (!any(at)) integer() else if (is.null(pick)) no[vapply(hit[at], `[`, integer(1), 1L)] else rep(as.integer(pick), sum(at)), rep(0, sum(at)), rep("", sum(at))); inside <- inside[order(-inside$mm_1h, -inside$mm_12h), , drop = FALSE]
  most <- if (nrow(inside) == 0L) NA_real_ else inside$mm_1h[1L]
  w <- which(!inn & r$mm_1h >= floor & (is.na(most) | r$mm_1h > most))
  outside <- if (length(w) == 0L) cols(r[0, ], integer(), numeric(), character()) else {
    d <- matrix(as.numeric(sf::st_distance(g[w], p)), nrow = length(w)); j <- apply(d, 1L, which.min); a <- sf::st_coordinates(g[w]); b <- sf::st_coordinates(suppressWarnings(sf::st_centroid(p)))[j, , drop = FALSE]
    x <- cols(r[w, ], no[j], d[cbind(seq_along(w), j)] / 1000, nl_compass(a[, 1L] - b[, 1L], a[, 2L] - b[, 2L])); x[order(-x$mm_1h, x$km), , drop = FALSE] }
  list(inside = inside, outside = outside, most = most, left_out = left)
}
nl_where_from <- function(o) sprintf("%s %s of polygon %d", ifelse(o$km < 1, "under 1 km", sprintf("%.0f km", o$km)), o$side, o$polygon)

# People by surface water band over some polygons, from the exposure table. NA where the table does not hold it.
nl_surface <- function(e) {
  add <- function(k) if (is.null(e) || nrow(e) == 0L || !(k %in% names(e)) || anyNA(e[[k]])) NA_real_ else sum(as.numeric(e[[k]]))
  v <- c(high = add("people_sw_high"), medium = add("people_sw_medium"), low = add("people_sw_low"), people = add("people")); hm <- add("people_sw_high_medium")
  c(v, hm = if (!is.na(hm)) hm else unname(v["high"] + v["medium"]))
}

# When the feed was last checked, and whether that was too long ago to rely on. `check` is fetch_rfg_check(), NULL when not read.
nl_feed_checked <- function(check, now = nl_utc()) {
  t <- if (is.null(check) || nrow(check) == 0L) as.POSIXct(NA) else as_utc(check$checked_at[1L]); if (is.na(t)) return(list(text = "It is not known when the feed was last checked.", late = TRUE))
  list(text = sprintf("Feed checked %s.", if (as.Date(t) == as.Date(now)) format(t, "%H:%M", tz = "UTC") else sub(" 0", " ", format(t, "%a %d %b %H:%M", tz = "UTC"))), late = as.numeric(difftime(now, t, units = "mins")) > NL_FEED_LATE)
}

# ---- The page ----------------------------------------------------------------------------------------------------------------------------

nl_rapid_tab <- function() shiny::tabPanel(NL_RAPID, tags$div(class = "nl nl-ta nl-rg", tags$section(class = "nl-hero nl-placehero", uiOutput("nl_rg_say", class = "nl-say"),
    tags$div(class = "nl-bleed", leaflet::leafletOutput("nl_rg_map", width = "100%", height = "100%"), uiOutput("nl_rg_key"))),
  uiOutput("nl_rg_cards"), uiOutput("nl_rg_rain"), uiOutput("nl_rg_who"), uiOutput("nl_rg_concerns"), uiOutput("nl_rg_past")))

nl_rapid_css <- function() r"---(
body.nl-rapid-on .nl-day-pick { display: none; }
.nl-dot { display: inline-block; width: 12px; height: 12px; background: #FFD400; border: 2px solid #0B2545; border-radius: 50%; margin-left: 7px; vertical-align: 0; } [data-theme="dark"] .nl-dot { border-color: #FFFFFF; }
.nl-sr { position: absolute; width: 1px; height: 1px; overflow: hidden; clip-path: inset(50%); }
.nl-alarm { background: #FFD400; color: #0B2545; padding: 20px var(--nl-side); display: grid; grid-template-columns: auto minmax(0, 1fr) auto; gap: 6px 28px; align-items: center; } .nl-alarm strong { font-size: 23px; line-height: 1.2; } .nl .nl-alarm a { font-weight: 700; padding: 10px 0; color: #0B2545; } .nl .nl-alarm a:focus-visible { outline-color: #0B2545; }
.nl-rg .nl-state.on { background: #FFD400; } .nl .nl-say p.nl-wetter { background: #FFFFFF; color: #0B2545; padding: 12px 16px; font-size: 18px; line-height: 1.45; } .nl .nl-say p.nl-read-on { font-size: 17px; color: #FFFFFF; } .nl .nl-say p.nl-late { color: #FFD400; font-weight: 600; }
.nl-rg .nl-key i { border-radius: 50%; } .nl-rg .nl-key i.ring { background: #0B2545; box-shadow: 0 0 0 2px #0B2545, 0 0 0 4px #FFFFFF; border: 0; width: 9px; height: 9px; margin: 0 10px 0 5px; vertical-align: 0; }
.nl .leaflet-bar a { color: #0B2545; } .leaflet-tooltip.nl-no { background: #0B2545; border: 0; border-radius: 0; box-shadow: none; padding: 0; min-width: 26px; text-align: center; color: #FFFFFF; font: 700 16px/26px Archivo, Arial, sans-serif !important; } .leaflet-tooltip.nl-no::before { display: none; }
.leaflet-tooltip.nl-mm { background: #FFFFFF; border: 0; border-radius: 0; box-shadow: none; padding: 2px 6px; color: #0B2545; font: 700 15px/1.3 Archivo, Arial, sans-serif !important; } .leaflet-tooltip.nl-mm::before { display: none; }
.nl-cards { display: grid; grid-template-columns: repeat(auto-fit, minmax(280px, 1fr)); border-top: 2px solid var(--nl-ink); margin-top: 22px; }
.nl-cards button { font: inherit; color: inherit; text-align: left; background: transparent; border: 0; border-right: 1px solid var(--nl-rule); border-bottom: 1px solid var(--nl-rule); border-radius: 0; padding: 20px 24px; display: flex; flex-direction: column; gap: 10px; cursor: pointer; white-space: normal; } .nl-cards button:last-child { border-right: 0; }
.nl-cards button:hover { background: var(--nl-tint); } .nl-cards button[aria-pressed="true"] { background: #FFF6C2; color: #0B2545; box-shadow: inset 0 5px 0 #FFD400; } .nl-cards button[aria-pressed="true"] :is(.nl-note, .nl-pair) { color: #44566A; } .nl-cards button[aria-pressed="true"] .nl-pair b { color: #0B2545; }
.nl-cards strong { font-size: 21px; line-height: 1.25; display: flex; gap: 12px; } .nl-cards strong i { font-style: normal; flex: none; width: 34px; height: 34px; line-height: 34px; text-align: center; background: #0B2545; color: #FFFFFF; } [data-theme="dark"] .nl-cards strong i { background: #2C5C93; } .nl-cards .nl-said { flex: 1; font-size: 16px; }
.nl-pair { display: flex; justify-content: space-between; gap: 14px; font-size: 15px; color: var(--nl-soft); } .nl-pair b { color: var(--nl-ink); }
.nl-lines { border-top: 1px solid var(--nl-rule); margin-top: 18px; } .nl-lines > div { display: flex; justify-content: space-between; align-items: center; gap: 20px; padding: 12px 0; border-bottom: 1px solid var(--nl-rule); } .nl-lines > div > :last-child { flex: none; } .nl-lines small { display: block; font-size: 15px; color: var(--nl-soft); } .nl-lines a { font-weight: 600; } .nl-lines b { font-size: 19px; }
.nl-tag { display: inline-block; padding: 6px 12px; font-weight: 600; font-size: 15px; color: #0B2545; background: #FFFFFF; } .nl-tag.v1 { background: #C2202A; color: #FFFFFF; } .nl-tag.v2 { background: #E8604A; } .nl-tag.v3 { background: #F0902B; }
.nl-soft + .nl-fall { margin-top: 12px; } .nl-fall { display: grid; grid-template-columns: minmax(100px, 190px) minmax(0, 1fr) 84px; gap: 14px; align-items: center; padding: 10px 0; border-bottom: 1px solid var(--nl-rule); line-height: 1.3; } .nl-fall small { display: block; font-size: 14px; color: var(--nl-soft); font-weight: 400; } .nl-fall > div { position: relative; height: 26px; } .nl-fall i { position: absolute; left: 0; top: 0; bottom: 0; background: #A9CBEA; } .nl-fall i + i { background: #0563C1; } .nl-fall b { text-align: right; font-variant-numeric: tabular-nums; }
.nl-rg .nl-two > * { flex: 1 1 440px; } .nl-rg .nl-two h2 { margin-bottom: 6px; } .nl-rg .nl-sec h3 { margin-top: 30px; } .nl-rg .nl-sec .nl-note { margin-top: 14px; }
.nl-water span { color: #FFFFFF; } .nl-water .w1 { background: #0A4486; } .nl-water .w2 { background: #2F6DB8; } .nl-water .w3 { background: #8DB9E6; color: #0B2545; }
.nl-days30 { position: relative; height: 46px; background: var(--nl-bg); margin: 20px 0 6px; } .nl-days30 button { position: absolute; top: 0; height: 46px; min-width: 12px; background: #7D8B9A; border: 0; border-radius: 0; padding: 0; cursor: pointer; } .nl-days30 button.live { background: #FFD400; box-shadow: inset 0 0 0 2px #0B2545; } .nl-days30 button[aria-pressed="true"] { outline: 3px solid var(--nl-ink); outline-offset: 2px; }
.nl-ends { display: flex; justify-content: space-between; font-size: 15px; }
@media (max-width: 640px) { .nl-alarm { grid-template-columns: minmax(0, 1fr); padding: 18px 20px; } .nl-cards { grid-template-columns: minmax(0, 1fr); } .nl-cards button { border-right: 0; padding: 18px 12px; } .nl-fall { grid-template-columns: 104px minmax(0, 1fr) 70px; gap: 10px; } .nl-rg .nl-key { font-size: 13px; } .nl-lines > div { gap: 12px; } }
)---"

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `nl` holds what new_look_server() already has: quiet, tbl, strip, clock and today (functions), then_day and links (reactives), and app.
nl_rapid_server <- function(input, output, session, nl) {
  quiet <- nl$quiet; tbl <- nl$tbl; strip <- nl$strip; clock <- nl$clock; today <- nl$today; app <- nl$app
  upd  <- reactive({ invalidateLater(60000, session); app$data_version(); tbl(fetch_rfg_updates(300L)) })
  cur  <- reactive(rfg_current(upd()))
  spells <- reactive({ s <- nl_spells(upd()); s[is.na(s$end) | s$end > nl_utc() - 30 * 86400, , drop = FALSE] })
  past <- reactiveVal(NULL); pick <- reactiveVal(NULL)      # an earlier spell opened from the list, and one polygon chosen on the page
  key  <- reactive({ s <- spells(); c0 <- cur(); if (!is.null(past()) && past() %in% s$key) past() else if (!is.null(c0)) as.character(c0$update_key) else NULL })
  live <- reactive({ c0 <- cur(); !is.null(c0) && identical(key(), as.character(c0$update_key)) })
  last_key <- reactive({ k <- key(); if (!is.null(k)) k else { d <- rfg_default_key(upd()); if (is.na(d)) NULL else d } })      # with none in force the map shows the last one, in grey
  observeEvent(input$nl_rapid, { v <- as.character(input$nl_rapid); id <- sub("^[^|]*\\|", "", v)
    if (startsWith(v, "polygon|")) { n <- suppressWarnings(as.integer(id)); pick(if (is.na(n) || identical(n, pick())) NULL else n) } else { pick(NULL); past(if (id %in% spells()$key && !identical(id, as.character(cur()$update_key))) id else NULL) } })
  observeEvent(input$nl_rg_map_shape_click, { n <- suppressWarnings(as.integer(input$nl_rg_map_shape_click$id)); if (!is.na(n) && !is.null(key())) pick(if (identical(n, pick())) NULL else n) })
  observeEvent(key(), pick(NULL), ignoreNULL = FALSE)

  valid <- function(x) if (inherits(x, "sf")) { if ("is_valid" %in% names(x)) x[x$is_valid %in% TRUE, ] else x } else only_valid_rfg(x)      # keeps the shapes
  still <- function(x) if (live()) valid(x) else x      # guidance in force leaves out the polygons that have run out
  polys_of <- function(k) if (is.null(k)) NULL else quiet(fetch_rfg_polygons(k))
  polys <- reactive({ p <- polys_of(key()); if (is.null(p)) NULL else still(p) })
  table_of <- function(f) reactive({ k <- key(); if (is.null(k)) return(NULL); d <- tbl(f(k)); if (is.null(d)) NULL else { d <- as.data.frame(still(d)); if (!("polygon_number" %in% names(d))) d$polygon_number <- suppressWarnings(as.integer(sub("^.*\\|", "", d$polygon_key))); d } })
  exposure <- table_of(function(k) fetch_rfg_exposure(k)); areas <- table_of(function(k) fetch_rfg_areas(k)); cons <- table_of(function(k) fetch_rfg_constituencies(k)); sites <- table_of(function(k) fetch_rfg_sites(k))
  mine <- function(d) if (is.null(d) || is.null(pick())) d else d[d$polygon_number %in% pick(), , drop = FALSE]
  # One row for each polygon with its words, from the polygons, or from the exposure table when they could not be read.
  cards <- reactive({ p <- polys(); d <- if (!is.null(p)) sf::st_drop_geometry(p) else exposure(); if (is.null(d) || nrow(d) == 0L) NULL else { d <- as.data.frame(d); d[order(d$polygon_number), , drop = FALSE] } })
  gauges <- reactive({ invalidateLater(300000, session); app$data_version(); d <- quiet(rain_prepare(as.data.table(fetch_rain_gauges(RAIN_MAX_READING)))); if (is.null(d) || nrow(d) == 0L) NULL else d })
  rain_all <- reactive(if (live()) quiet(nl_rapid_rain(gauges(), polys())) else NULL)
  rain <- reactive(if (is.null(pick())) rain_all() else if (live()) quiet(nl_rapid_rain(gauges(), polys(), pick())) else NULL)
  since <- function() { s <- spells(); t <- s$start[s$live]; if (length(t) == 0L) NULL else if (as.Date(t[1L]) == today()) clock(t[1L]) else paste(clock(t[1L]), "on", nl_day(as.Date(t[1L]))) }
  stamp <- function(t) { t <- as_utc(t); if (length(t) != 1L || is.na(t)) NULL else if (as.Date(t) == today()) clock(t) else format(t, "%H:%M on %a %d %b", tz = "UTC") }
  under <- function() { n <- NROW(cards()); if (!is.null(pick())) paste("in polygon", pick()) else if (n == 1L) "in the polygon" else sprintf("in the %s polygons", nl_word(n)) }
  counties <- function(d) { v <- unique(trimws(unlist(strsplit(as.character(d$counties), "[,;]")))); v[!is.na(v) & nzchar(v)] }
  gname <- function(x) nl_cap(strip(x))
  mm <- function(v) sprintf("%.1f\u00a0mm", v)
  outside_say <- function(r) if (is.null(r) || nrow(r$outside) == 0L) NULL else { n <- nrow(r$outside)
    if (is.na(r$most)) sprintf("%s outside it %s had %d mm or more in the last hour. No gauge inside has a reading.", nl_cap(paste(nl_word(n), nl_plural(n, "gauge"))), if (n == 1L) "has" else "have", NL_WET_FLOOR) else
      sprintf("%s outside it %s had more rain in the last hour than any inside.", nl_cap(paste(nl_word(n), nl_plural(n, "gauge"))), if (n == 1L) "has" else "have") }

  output$nl_rg_dot <- renderUI(if (is.null(cur())) NULL else tagList(tags$span(class = "nl-dot", `aria-hidden` = "true"), tags$span(class = "nl-sr", " (in force)")))
  outputOptions(output, "nl_rg_dot", suspendWhenHidden = FALSE)

  # Now says it above everything else, whichever guidance the page itself has open.
  output$nl_now_rapid <- renderUI({
    c0 <- cur(); if (is.null(c0) || !is.null(nl$then_day())) return(NULL); k <- as.character(c0$update_key); p <- valid(polys_of(k)); e <- valid(tbl(fetch_rfg_exposure(k)))
    hm <- nl_surface(e)[["hm"]]; d <- if (!is.null(p)) sf::st_drop_geometry(p) else e; at <- if (is.null(d)) character() else counties(as.data.frame(d)); if (length(at) > 6L) at <- c(at[1:5], sprintf("%d more", length(at) - 5L))
    tags$div(class = "nl-alarm", role = "status", tags$strong("Rapid flood guidance is in force"),
      tags$p(paste(c(if (length(at) > 0L) paste0(nl_list(at), "."), if (is.na(hm)) "The people there could not be counted." else sprintf("%s people there live at High or Medium risk of surface water flooding.", nl_people(hm)), outside_say(quiet(nl_rapid_rain(gauges(), p))),
                     if (!is.null(stamp(c0$last_updated))) sprintf("Updated %s.", stamp(c0$last_updated))), collapse = " ")),
      tags$a(href = "#", `data-nl-go` = "rapid|now", "See the guidance"))
  })

  output$nl_rg_say <- renderUI({
    u <- upd(); c0 <- cur(); k <- key(); chk <- nl_feed_checked(tbl(fetch_rfg_check())); late <- if (chk$late) tags$p(class = "nl-late", paste(chk$text, "This may be out of date.")); h <- tags$h1("Rapid flood guidance"); all <- nl_spells(u)
    if (is.null(u)) return(tagList(h, tags$span(class = "nl-state", "Not known whether any is in force"), tags$p("The rapid flood guidance could not be read. There may be some in force."), late))
    if (is.null(k)) return(tagList(h, tags$span(class = "nl-state", if (chk$late) "None in force when last checked" else "None in force"),
      tags$p(if (nrow(all) == 0L) "The Flood Forecasting Centre has none out, and none is on record here." else sprintf("The Flood Forecasting Centre has none out. It was last in force on %s.", nl_day(as.Date(all$start[1L]), if (as.Date(all$start[1L]) < today() - 300) "%A %d %B %Y" else "%A %d %B"))),
      tags$p(if (!chk$late) chk$text, " Guidance can come at any hour, when heavy showers threaten."), late))
    r <- as.list(as.data.frame(u)[match(k, u$update_key), ]); pdf <- as.character(r$pdf_url); pdf <- if (length(pdf) == 1L && !is.na(pdf) && grepl("^https://", pdf)) tags$p(class = "nl-read-on", tags$a(href = pdf, target = "_blank", rel = "noopener", "Read the guidance (PDF)"))
    text <- if (!is.na(r$national_summary) && nzchar(r$national_summary)) tags$p(r$national_summary)
    if (!live()) { s <- all[all$key == k, ]; return(tagList(h, tags$span(class = "nl-state", paste("Past guidance,", nl_spell_text(s))), text, tags$p(class = "nl-read-on", tags$a(href = "#", `data-nl-rapid` = "spell|now", if (is.null(c0)) "Back to today, with none in force" else "Back to the guidance in force")), pdf)) }
    a <- rain_all(); o <- a$outside; from <- since()
    tagList(h, tags$span(class = "nl-state on", if (is.null(from)) "In force" else paste("In force since", from)), text,
      if (!is.null(o) && nrow(o) > 0L) tags$p(class = "nl-wetter", tags$strong("Heavier rain outside. "), sprintf("%s, %s, has had %s in the last hour. %s", gname(o$name[1L]), nl_where_from(o[1L, ]), mm(o$mm_1h[1L]), if (is.na(a$most)) "No gauge inside has a reading." else sprintf("The most inside is %s.", mm(a$most)))),
      pdf, tags$p(sprintf("The Flood Forecasting Centre, updated %s.", stamp(r$last_updated) %||% "at an unknown time"), if (!chk$late) paste0(" ", chk$text)), late)
  })

  # ---- the map
  draw_polys <- function(m, p, sel, grey) {
    m <- leaflet::clearGroup(m, "pg"); if (is.null(p) || nrow(p) == 0L) return(m); s <- p$polygon_number %in% sel; n <- as.character(p$polygon_number)
    m <- leaflet::addPolygons(m, data = p, group = "pg", layerId = n, color = if (grey) "#5F6E7E" else "#0B2545", weight = ifelse(s, 5, 3), opacity = 1, dashArray = if (grey) "7 6", fillColor = if (grey) "#8B97A5" else "#FFD400", fillOpacity = ifelse(s, 0.65, 0.35))
    xy <- do.call(rbind, lapply(sf::st_geometry(p), function(g) { v <- sf::st_coordinates(g); v[which.max(v[, 2L]), 1:2, drop = FALSE] }))      # the number sits on the top edge, clear of the gauges
    leaflet::addLabelOnlyMarkers(m, lng = xy[, 1L], lat = xy[, 2L], label = n, group = "pg", labelOptions = leaflet::labelOptions(noHide = TRUE, direction = "center", className = "nl-no", interactive = FALSE))
  }
  draw_rain <- function(m, a) {
    m <- leaflet::clearGroup(m, "rain"); if (is.null(a)) return(m); size <- function(v) pmin(13, 5 + sqrt(pmax(0, v)) * 1.2); fill <- function(v) ifelse(v >= 16, "#0B2545", ifelse(v >= 4, "#0563C1", "#8DB9E6")); i <- a$inside; o <- a$outside
    if (nrow(i) > 0L) m <- leaflet::addCircleMarkers(m, lng = i$long, lat = i$lat, group = "rain", radius = size(i$mm_1h), stroke = TRUE, color = "#FFFFFF", weight = 2, opacity = 1, fillColor = fill(i$mm_1h), fillOpacity = 1, label = sprintf("%s: %.1f mm in the last hour", gname(i$name), i$mm_1h))
    if (nrow(o) > 0L) { m <- leaflet::addCircleMarkers(m, lng = o$long, lat = o$lat, group = "rain", radius = size(o$mm_1h) + 7, stroke = TRUE, color = "#0B2545", weight = 3, opacity = 1, fillColor = "#FFFFFF", fillOpacity = 1, options = leaflet::pathOptions(interactive = FALSE))
      m <- leaflet::addCircleMarkers(m, lng = o$long, lat = o$lat, group = "rain", radius = size(o$mm_1h), stroke = FALSE, fillColor = fill(o$mm_1h), fillOpacity = 1, label = sprintf("%s: %.1f mm in the last hour, %s", gname(o$name), o$mm_1h, nl_where_from(o)))
      for (k in seq_len(min(5L, nrow(o)))) { d <- if (grepl("west", o$side[k])) "left" else if (grepl("east", o$side[k])) "right" else if (o$side[k] == "north") "top" else "bottom"      # the label sits on the side away from the polygon
        m <- leaflet::addLabelOnlyMarkers(m, lng = o$long[k], lat = o$lat[k], group = "rain", label = sprintf("%.0f mm", o$mm_1h[k]), labelOptions = leaflet::labelOptions(noHide = TRUE, direction = d, offset = list(left = c(-20, 0), right = c(20, 0), top = c(0, -20), bottom = c(0, 20))[[d]], className = "nl-mm")) } }
    m
  }
  shown <- reactive({ p <- polys(); if (!is.null(key())) list(p = p, grey = !live()) else list(p = polys_of(last_key()), grey = TRUE) })
  output$nl_rg_map <- leaflet::renderLeaflet({
    s <- shown(); m <- leaflet::addProviderTiles(leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25, scrollWheelZoom = FALSE)), leaflet::providers$Esri.WorldGrayCanvas)
    if (is.null(s$p) || nrow(s$p) == 0L) return(leaflet::fitBounds(m, -5.8, 49.9, 1.8, 55.8)); a <- isolate(rain_all()); b <- as.numeric(sf::st_bbox(s$p))
    o <- a$outside; if (!is.null(o)) { o <- o[o$km <= 40, ]; if (nrow(o) > 0L) b <- c(min(b[1L], o$long), min(b[2L], o$lat), max(b[3L], o$long), max(b[4L], o$lat)) }      # one further off is on the page, and a drag away on the map
    leaflet::fitBounds(draw_rain(draw_polys(m, s$p, isolate(pick()), s$grey), a), b[1L], b[2L], b[3L], b[4L], options = list(padding = c(44, 44)))
  })
  observeEvent(pick(), quiet({ s <- shown(); draw_rain(draw_polys(leaflet::leafletProxy("nl_rg_map", session), s$p, pick(), s$grey), rain_all()) }), ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(rain_all(), quiet(draw_rain(leaflet::leafletProxy("nl_rg_map", session), rain_all())), ignoreNULL = FALSE, ignoreInit = TRUE)
  output$nl_rg_key <- renderUI({
    s <- shown(); if (is.null(s$p) || nrow(s$p) == 0L) return(tags$p(class = "nl-key", if (is.null(last_key()) && !is.null(upd())) "No guidance on record." else "The polygons could not be read, so this is all of England."))
    g <- nl_metric(s$p, 200); b <- as.numeric(sf::st_bbox(g)) / 1000; at <- quiet(nl_corner(paste(nl_paths(g), collapse = ""), c(b[1L] + b[3L], b[2L] + b[4L]) / 2, max(sqrt((b[3L] - b[1L])^2 + (b[4L] - b[2L])^2) / 2 + 10, 28)))
    dot <- function(col, text) tags$span(tags$i(style = paste0("background:", col)), text); a <- rain_all()
    tagList(if (!is.null(at)) HTML(at), tags$p(class = "nl-key", if (s$grey) (if (is.null(key())) "The last guidance, no longer in force." else "Past guidance, no longer in force.") else if (is.null(a)) "The rain gauges could not be read." else
      tagList(dot("#0B2545", "16 mm or more in the last hour"), dot("#0563C1", "4 mm or more"), dot("#8DB9E6", "Less"), if (nrow(a$outside) > 0L) tags$span(tags$i(class = "ring"), "Ringed: wetter than inside"))))
  })

  output$nl_rg_cards <- renderUI({
    req(!is.null(key())); d <- cards(); if (is.null(d)) return(tags$section(class = "nl-sec", tags$h2("Where, and what they say"), tags$p("The polygons could not be read, so this page cannot say where."))); e <- exposure(); a <- rain_all(); one <- nrow(d) == 1L
    tags$section(class = "nl-sec", tags$h2("Where, and what they say"), tags$p(class = "nl-soft", "Flooding may happen somewhere inside each polygon, not everywhere in it. ", if (!is.null(pick())) tagList(sprintf("Everything below is for polygon %d. ", pick()), tags$a(href = "#", `data-nl-rapid` = "polygon|", if (nrow(d) == 2L) "Show both" else paste("Show all", nl_word(nrow(d))))) else if (!one) "Select one to see only that polygon below."),
      tags$div(class = "nl-cards", lapply(seq_len(nrow(d)), function(i) { n <- d$polygon_number[i]; w <- nl_surface(e[e$polygon_number %in% n, , drop = FALSE]); g <- if (is.null(a)) NULL else quiet(nl_rapid_rain(gauges(), polys(), n)); at <- counties(d[i, , drop = FALSE])
        tags$button(type = "button", `data-nl-rapid` = paste0("polygon|", n), `aria-pressed` = if (identical(as.integer(n), pick())) "true" else "false", tags$strong(tags$i(n), tags$span(if (length(at) == 0L) paste("Polygon", n) else paste(at, collapse = ", "))),
          tags$span(class = "nl-said", if (is.na(d$latest_update[i])) "No words were given for this polygon." else d$latest_update[i]), if ("updated_at" %in% names(d) && !is.null(stamp(d$updated_at[i]))) tags$span(class = "nl-note", paste("Updated", stamp(d$updated_at[i]))),
          if (live()) tags$span(class = "nl-pair", "Most rain in the last hour", tags$b(if (is.null(g)) "Not read" else if (is.na(g$most)) "No gauge" else mm(g$most))),
          tags$span(class = "nl-pair", "At High or Medium surface water risk", tags$b(nl_people(w[["hm"]]))), tags$span(class = "nl-pair", "Everyone living there", tags$b(nl_people(w[["people"]])))) })))
  })

  output$nl_rg_rain <- renderUI({
    req(!is.null(key()), live()); a <- rain(); f <- app$inforce(); t <- mine(areas()); top <- if (is.null(a)) 1 else max(c(a$inside$mm_12h, a$outside$mm_12h, a$outside$mm_1h, a$inside$mm_1h, 1), na.rm = TRUE)
    bar <- function(x, note) tags$div(class = "nl-fall", tags$span(gname(x$name), tags$small(note)), tags$div(tags$i(style = sprintf("width:%.1f%%", 100 * max(x$mm_12h, x$mm_1h, na.rm = TRUE) / top)), tags$i(style = sprintf("width:%.1f%%", 100 * x$mm_1h / top))), tags$b(mm(x$mm_1h), tags$small(if (is.na(x$mm_12h)) "-" else sprintf("%.1f", x$mm_12h))))
    fell <- if (is.null(a)) tags$p("The rain gauges could not be read.") else { i <- a$inside; o <- a$outside; n <- nrow(o); tagList(
      tags$p(class = "nl-soft", if (nrow(i) == 0L) sprintf("No rain gauge %s has a recent reading.", under()) else sprintf("Rain gauges %s. Dark is the last hour, pale the last 12.", under())), lapply(seq_len(min(8L, nrow(i))), function(j) bar(i[j, ], paste("Polygon", i$polygon[j]))),
      if (nrow(i) > 8L) tags$details(tags$summary(sprintf("Show the other %s", nl_word(nrow(i) - 8L))), lapply(9:nrow(i), function(j) bar(i[j, ], paste("Polygon", i$polygon[j])))),
      if (n > 0L) tagList(tags$h3(if (nrow(i) == 0L) "Rain outside" else "Wetter than that, outside"), tags$p(class = "nl-soft", if (nrow(i) == 0L) sprintf("%s outside every polygon had %d mm or more in the last hour.", nl_cap(paste(nl_word(n), nl_plural(n, "gauge"))), NL_WET_FLOOR) else sprintf("%s outside every polygon had more in the last hour than any gauge %s.", nl_cap(paste(nl_word(n), nl_plural(n, "gauge"))), under())),
        lapply(seq_len(min(5L, n)), function(j) bar(o[j, ], nl_where_from(o[j, ]))), if (n > 5L) tags$p(class = "nl-note", sprintf("The five wettest, of %d.", n))) else tags$p(class = "nl-note", if (nrow(i) == 0L) sprintf("No gauge outside had %d mm or more.", NL_WET_FLOOR) else if (a$most < NL_WET_FLOOR) sprintf("No gauge outside had more than that and at least %d mm.", NL_WET_FLOOR) else "No gauge outside the polygons is wetter."),
      tags$p(class = "nl-note", "Showers can fall between gauges, so a low reading does not mean a dry street. Gauges can report late, so the last hour may be short of its full total.", if (a$left_out > 0L) sprintf(" %s left out across England, as %s readings cannot be right.", nl_cap(paste(nl_word(a$left_out), if (a$left_out == 1L) "gauge is" else "gauges are")), if (a$left_out == 1L) "its" else "their"))) }
    force <- if (is.null(t)) tags$p("The target areas there could not be read.") else if (nrow(t) == 0L) tags$p(sprintf("No target area lies %s.", under())) else {
      t <- t[order(-t$people), , drop = FALSE]; ppl <- vapply(split(t$people, t$area_id), sum, numeric(1)); t <- t[!duplicated(t$area_id), , drop = FALSE]; t$people <- unname(ppl[as.character(t$area_id)])
      lv <- if (is.null(f)) rep(NA_integer_, nrow(t)) else vapply(t$area_id, function(id) { s <- f$severity_level[f$flood_area_id == id & f$severity_level %in% 1:3]; if (length(s) == 0L) 4L else as.integer(min(s)) }, integer(1)); o <- order(ifelse(is.na(lv), 4L, lv), -t$people); t <- t[o, ]; lv <- lv[o]; n <- nrow(t); k <- sum(lv < 4L)
      line <- function(i) tags$div(tags$span(tags$a(href = "#", `data-nl-go` = paste0("area|", t$area_id[i]), strip(t$area_name[i])), tags$small(sprintf("%s, %s people under the guidance", if (t$kind[i] == "flood_warning") "Flood warning area" else "Flood alert area", nl_people(t$people[i])))), tags$span(class = paste0("nl-tag", if (!is.na(lv[i]) && lv[i] < 4L) paste0(" v", lv[i])), if (is.na(lv[i])) "Not read" else c("Severe", "Warning", "Alert", "Nothing in force")[lv[i]]))
      tagList(tags$p(class = "nl-soft", if (is.null(f)) "The warnings in force could not be read. Something may be in force there." else if (n == 1L) (if (k == 1L) "The one target area it reaches has an alert or warning." else "The one target area it reaches has nothing in force.") else sprintf("%s of the %s target areas it reaches %s an alert or warning.", if (k == 0L) "None" else nl_cap(nl_word(k)), nl_word(n), if (k == 1L || k == 0L) "has" else "have")),
        tags$div(class = "nl-lines", lapply(seq_len(min(8L, n)), line)), if (n > 8L) tags$details(tags$summary(sprintf("Show the other %s", nl_word(n - 8L))), tags$div(class = "nl-lines", lapply(9:n, line)))) }
    tags$section(class = "nl-sec tint", tags$div(class = "nl-two", tags$div(tags$h2("What has fallen"), fell), tags$div(tags$h2("What is already in force there"), force, tags$p(class = "nl-note", "Flood warnings are for rivers and the sea. Surface water flooding has none, which is why this guidance matters."))))
  })

  output$nl_rg_who <- renderUI({
    req(!is.null(key())); e <- mine(exposure()); w <- nl_surface(e); add <- function(k) if (is.null(e) || nrow(e) == 0L || !(k %in% names(e))) NA_real_ else sum(as.numeric(e[[k]])); rest <- w[["people"]] - w[["hm"]] - w[["low"]]
    fact <- function(label, k) tags$tr(tags$th(scope = "row", label), tags$td(nl_people(add(k)))); v <- w[c("high", "medium", "low")]
    tags$section(class = "nl-sec", tags$div(class = "nl-two", tags$div(tags$h2(style = "margin-bottom:14px", "Who is most exposed"), if (is.na(w[["hm"]])) tags$p("The people there have not been counted, or could not be read.") else tagList(tags$p(class = "nl-big", nl_people(w[["hm"]])), tags$p(class = "nl-of", sprintf("of the %s people %s live at High or Medium risk of surface water flooding.", nl_people(w[["people"]]), under())),
      if (!anyNA(v) && sum(v) > 0) tags$div(class = "nl-band nl-water", lapply(which(v > 0), function(i) tags$span(class = paste0("w", i), style = sprintf("width:%.2f%%", 100 * v[i] / sum(v)), title = paste(c("High", "Medium", "Low")[i], nl_people(v[[i]])), if (v[i] / sum(v) >= 0.12) nl_people(v[[i]])))),
      tags$p(class = "nl-note", if (!anyNA(v)) sprintf("From dark to pale: High, Medium, Low. The other %s are outside these bands. ", nl_people(max(0, rest))), "This is who lives there, not who will flood.", if (is.null(pick()) && NROW(e) > 1L) " Where polygons overlap, the same people count in each."))),
      tags$div(tags$h2(style = "margin-bottom:14px", "Who may need help"), tags$table(class = "nl-facts", tags$tbody(fact("Aged 65 or over", "over65"), fact("In bad or very bad health", "people_bad_health"), fact("Limited a lot by a health condition or disability", "people_limited_lot"), fact("Households with no car", "no_car_households"))),
        tags$p(class = "nl-note", sprintf("Everyone %s, from the 2021 Census. Counts of people, except households with no car.", under())))))
  })

  # The forums a polygon touches, by name: those that hold a hundredth or more of it.
  forums <- reactive({ p <- mine(polys()); f <- quiet(fetch_lrf_shapes()); if (is.null(p) || is.null(f) || nrow(p) == 0L) return(NULL)
    quiet({ a <- sf::st_make_valid(sf::st_geometry(nl_metric(p, 0))); b <- sf::st_make_valid(sf::st_geometry(nl_metric(f, 100))); hit <- which(lengths(sf::st_intersects(b, a)) > 0L)
      share <- vapply(hit, function(i) max(vapply(seq_along(a), function(j) { x <- suppressWarnings(sf::st_intersection(b[i], a[j])); if (length(x) == 0L) 0 else sum(as.numeric(sf::st_area(x))) / as.numeric(sf::st_area(a[j])) }, numeric(1))), numeric(1))
      hit <- hit[share >= 0.01]; data.frame(id = as.character(f$lrf_id[hit]), name = nl_short_name(f$name[hit]), stringsAsFactors = FALSE) }) })
  output$nl_rg_concerns <- renderUI({
    req(!is.null(key())); fo <- forums(); c <- mine(cons()); s <- mine(sites()); l <- as.data.frame(nl$links$const()); link <- function(i) tagList(if (i > 1L) ", ", tags$a(href = "#", `data-nl-go` = paste0("lrf|", fo$id[i]), fo$name[i], .noWS = "after"))
    who <- if (is.null(c)) tags$p("The constituencies could not be read.") else if (nrow(c) == 0L) tags$p("No constituency is held for this guidance.") else { n <- vapply(split(c$people, c$pcon), sum, numeric(1)); n <- sort(n, decreasing = TRUE); nm <- strip(as.character(l$lrf_name[match(names(n), l$lrf_id)])); nm[is.na(nm)] <- names(n)[is.na(nm)]
      line <- function(i) tags$div(tags$span(tags$a(href = "#", `data-nl-go` = paste0("const|", names(n)[i]), nm[i]), tags$small("Constituency")), tags$b(nl_people(n[[i]])))
      tagList(tags$div(class = "nl-lines", lapply(seq_len(min(8L, length(n))), line)), if (length(n) > 8L) tags$details(tags$summary(sprintf("Show the other %s", nl_word(length(n) - 8L))), tags$div(class = "nl-lines", lapply(9:length(n), line))), tags$p(class = "nl-note", "People under the guidance.")) }
    crit <- if (is.null(s)) tags$p("The critical sites could not be read.") else if (nrow(s) == 0L) tags$p(sprintf("No critical site is held %s.", under())) else { s <- s[order(-ifelse(is.na(s$rofrs_rank), -1, s$rofrs_rank), s$name), , drop = FALSE]; s <- s[!duplicated(s$site_id), , drop = FALSE]; n <- nrow(s); m <- min(n, 206L)
      line <- function(i) tags$div(tags$span(tags$strong(sub("^Gp ", "GP ", nl_cap(strip(site_display_name(s$name[i], s$site_type[i]))))), tags$small(sprintf("%s, polygon %d", s$site_type[i], s$polygon_number[i]))), tags$span(if (s$band[i] %in% FLOOD_BANDS$band) sub("^Very Low$", "Very low", s$band[i]) else "In no band"))
      tagList(tags$p(class = "nl-soft", sprintf("%s %s. The band is for rivers and the sea, not surface water.", nl_num(n), under())), tags$div(class = "nl-lines", lapply(seq_len(min(6L, n)), line)), if (n > 6L) tags$details(tags$summary(sprintf("Show the other %s", nl_word(m - 6L))), tags$div(class = "nl-lines", lapply(7:m, line)), if (n > m) tags$p(class = "nl-note", sprintf("The %d at highest risk, of %s.", m, nl_num(n)))), tags$p(class = "nl-note", "Restricted: handle as the data is classified.")) }
    tags$section(class = "nl-sec tint", tags$div(class = "nl-two", tags$div(tags$h2("Who it concerns"), tags$p(class = "nl-soft", if (is.null(fo)) "The forums it touches could not be worked out." else if (nrow(fo) == 0L) "It touches no forum." else tagList(if (nrow(fo) == 1L) "Forum it touches: " else "Forums it touches: ", lapply(seq_len(nrow(fo)), link), ".")), who), tags$div(tags$h2("Critical sites"), crit)))
  })

  output$nl_rg_past <- renderUI({
    u <- upd(); if (is.null(u)) return(tags$section(class = "nl-sec", tags$h2("The last 30 days"), tags$p("The earlier guidance could not be read."))); s <- spells(); now <- nl_utc(); from <- now - 30 * 86400; tot <- tbl(fetch_rfg_totals()); n <- nrow(s); k <- key(); at <- function(t) 100 * pmin(1, pmax(0, as.numeric(difftime(t, from, units = "days")) / 30))
    say <- function(i) { p <- if (is.null(tot)) NA else tot$people[match(s$key[i], tot$update_key)]; w <- s$polygons[i]; t <- if (s$live[i]) paste0("In force since ", since(), if (as.Date(s$start[i]) == today()) " today", ".") else paste0(nl_spell_text(s[i, ]), ".")
      paste0(t, if (!is.na(w)) sprintf(" %s%s.", nl_cap(paste(nl_word(w), nl_plural(w, "polygon"))), if (is.na(p)) "" else sprintf(", %s people under %s", nl_people(p), if (w == 1L) "it" else "them"))) }
    tags$section(class = "nl-sec", tags$h2("The last 30 days"), if (n == 0L) tags$p("No rapid flood guidance in the last 30 days.") else tagList(tags$p(class = "nl-soft", sprintf("In force for %s. Select one to see that guidance on this page.", paste(nl_word(n), nl_plural(n, "spell")))),
      tags$div(class = "nl-days30", style = "outline:1px solid var(--nl-rule)", lapply(seq_len(n), function(i) { a <- at(s$start[i]); b <- if (is.na(s$end[i])) 100 else at(s$end[i]); tags$button(type = "button", class = if (s$live[i]) "live", style = if (s$live[i]) sprintf("right:0;width:%.2f%%", 100 - a) else sprintf("left:min(%.2f%%, calc(100%% - 12px));width:%.2f%%", a, b - a), `data-nl-rapid` = paste0("spell|", s$key[i]), `aria-pressed` = if (identical(s$key[i], k)) "true" else "false", `aria-label` = say(i), title = say(i)) })),
      tags$div(class = "nl-ends", tags$span(nl_day(as.Date(from), "%d %B")), tags$span(nl_day(as.Date(now), "%d %B"))),
      tags$div(class = "nl-lines", lapply(seq_len(n), function(i) tags$div(tags$span(say(i)), if (identical(s$key[i], k)) tags$span(class = "nl-soft", "Shown above") else tags$a(href = "#", `data-nl-rapid` = paste0("spell|", s$key[i]), "See it", tags$span(class = "nl-sr", paste(":", say(i)))))))))
  })
  list(open = function(id) { pick(NULL); past(if (id %in% isolate(spells()$key)) id else NULL) }, live = reactive(!is.null(cur())))
}
