# =============================================================================
# newlook_sites.R -- Critical sites, one of the subjects on the Explore page.
#
# Hospitals, schools, fire stations, substations and the like (job 35, restricted): which have something in force where they are, which are only under the forecast, and
# which are at risk in no flood warning area. nl_explore_server() calls nl_sites_server() and draws the table; the grid and the map above it are drawn here.
#
# The rule of newlook.R holds here too: what could not be read is "Not read", never a nought.
# =============================================================================

NL_SITES    <- "Critical sites"
NL_S_SETS   <- c("Now", "Long-term risk", "Who to tell")
NL_S_SHOW   <- c(`In force or forecast` = "", `In force now` = "now", `Every site in a target area` = "all", `At risk, in no warning area` = "gap")
NL_S_GROUPS <- list(health = c("Health", "Hospitals, GPs, care homes", "H"), education = c("Education", "Schools and colleges", "E"), emergency = c("Emergency", "Fire, police, ambulance, prisons", "S"), utilities = c("Utilities", "Power, water, sewage", "U"))
NL_S_MAP    <- 3000L      # the most sites the map draws
NL_S_FILL   <- c("#C2202A", "#E8604A", "#F0902B", "#FFFFFF")

# ---- The figures -------------------------------------------------------------------------------------------------------------------------

nl_s_type <- function(t) sub("^[Gg]p\\b", "GP", nl_cap(trimws(ifelse(is.na(t) | !nzchar(t), "Site", as.character(t)))))
# One row for each site. `raw` has a row for each site and target area; `level` (1 severe to 4 nothing, NA not read) is named by target area; `ranks` is a matrix of the
# forecast's five days with a row for each target area. `top` is the target area at the highest level, and `areas` lists them all, highest first.
nl_s_rows <- function(raw, level, ranks) {
  d <- data.table::copy(as.data.table(raw)); d[, `:=`(area_id = as.character(area_id), lv = as.integer(level[as.character(area_id)]))]
  best <- if (length(ranks) == 0L) rep(-1L, nrow(d)) else { m <- ranks[match(d$area_id, rownames(ranks)), , drop = FALSE]; m[is.na(m)] <- -1L; apply(m, 1L, max) }
  d <- d[order(site_id, is.na(lv), lv, -best, area_id)]; one <- d[!duplicated(site_id)]; ag <- d[, .(areas = list(area_id), warn = any(kind == "flood_warning"), read = !anyNA(lv)), by = site_id]; m <- match(one$site_id, ag$site_id)
  lev <- ifelse(ag$read[m] | one$lv %in% 1L, one$lv, NA_integer_)
  k <- rep(seq_along(ag$areas), lengths(ag$areas)); a <- unlist(ag$areas); fr <- matrix(NA_integer_, nrow(one), 5L)
  if (length(ranks) > 0L && length(a) > 0L) for (j in 1:5) { v <- ranks[match(a, rownames(ranks)), j]; s <- tapply(v, k, function(z) if (all(is.na(z))) NA_integer_ else max(z, na.rm = TRUE)); fr[, j] <- as.integer(s[as.character(m)]) }
  list(rows = data.frame(id = one$site_id, name = one$name, group = one$site_group, type = nl_s_type(one$site_type), band = one$band, rank = as.integer(one$rofrs_rank), easting = one$easting, northing = one$northing, const = as.character(one$constituency_code), top = one$area_id, warn = ag$warn[m], level = as.integer(lev), stringsAsFactors = FALSE), areas = ag$areas[m], ranks = fr)
}
# The forecast reaches a site when any day is Low or above: TRUE, FALSE, or NA when no day was read.
nl_s_forecast <- function(ranks) { if (nrow(ranks) == 0L) return(logical()); m <- ranks; m[is.na(m)] <- -1L; ifelse(rowSums(!is.na(ranks)) == 0L, NA, apply(m, 1L, max) >= 2L) }
# The number of sites of each group at each level, with the forecast on its own as the fourth.
nl_s_grid <- function(group, level, forecast) { at <- ifelse(level %in% 1:3, level, ifelse(level %in% 4L & forecast %in% TRUE, 4L, NA)); table(factor(group, levels = names(NL_S_GROUPS)), factor(at, levels = 1:4)) }
nl_s_band <- function(b) ifelse(b %in% FLOOD_BANDS$band, sub("^Very Low$", "Very low", b), "In no band")
# The place each point lies in: the name from `shapes` (sf), or NA. `xy` is national grid.
nl_s_place <- function(xy, shapes, name) { k <- which(is.finite(xy[[1L]]) & is.finite(xy[[2L]])); out <- rep(NA_integer_, nrow(xy)); if (length(k) > 0L) { h <- sf::st_intersects(sf::st_as_sf(xy[k, ], coords = 1:2, crs = 27700), shapes); out[k] <- vapply(h, function(v) if (length(v) == 0L) NA_integer_ else v[1L], integer(1)) }; name[out] }

# ---- What it looks like ------------------------------------------------------------------------------------------------------------------

nl_s_pin <- function(letter, size = 20L) { svg <- sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 20 20"><rect x="1" y="1" width="18" height="18" fill="#0B2545" stroke="#fff" stroke-width="2"/><text x="10" y="14.6" text-anchor="middle" font-family="Arial,sans-serif" font-size="12.5" font-weight="700" fill="#fff">%s</text></svg>', size, size, letter); paste0("data:image/svg+xml,", utils::URLencode(svg, reserved = TRUE)) }

nl_sites_css <- function() r"---(
.nl-s-pick { display: grid; grid-template-columns: minmax(0, 1.05fr) minmax(0, 1fr); gap: 48px; padding: 6px var(--nl-side) 28px; align-items: start; } .nl .nl-s-pick h2 { font-size: 22px; margin: 0 0 2px; } .nl .nl-s-pick p { margin: 0 0 12px; font-size: 15px; color: var(--nl-soft); }
.nl .nl-s-grid { table-layout: fixed; border-collapse: separate; border-spacing: 3px; margin: 0 -3px; width: calc(100% + 6px); } .nl .nl-s-grid :is(td, th) { border: 0; padding: 0; } .nl .nl-s-grid thead th { text-align: center; font-size: 15px; font-weight: 600; padding: 6px 2px; vertical-align: bottom; } .nl .nl-s-grid tbody th { font-weight: 600; padding-right: 8px; vertical-align: middle; } .nl-s-grid :is(thead, tbody) th:first-child { width: 27%; } .nl-s-grid small { display: block; font-size: 14px; line-height: 1.3; font-weight: 400; color: var(--nl-soft); }
.nl.nl-x .nl-s-grid :is(button, span.v) { display: grid; place-items: center; width: 100%; height: 88px; border: 0; border-radius: 0; font: inherit; font-size: 24px; font-weight: 700; background: var(--nl-tint); color: var(--nl-ink); } .nl.nl-x .nl-s-grid button { cursor: pointer; } .nl.nl-x .nl-s-grid button.l1 { background: #C2202A; color: #FFFFFF; } .nl.nl-x .nl-s-grid button.l2 { background: #E8604A; color: #0B2545; } .nl.nl-x .nl-s-grid button.l3 { background: #F0902B; color: #0B2545; } .nl.nl-x .nl-s-grid button.l4 { background: var(--nl-bg); box-shadow: inset 0 0 0 2px var(--nl-ink); }
.nl.nl-x .nl-s-grid :is(button:disabled, span.v.q) { background: var(--nl-tint); color: var(--nl-soft); font-weight: 400; font-size: 18px; box-shadow: none; cursor: default; opacity: 1; } .nl.nl-x .nl-s-grid span.v.q { font-size: 15px; } .nl.nl-x .nl-s-grid button[aria-pressed="true"] { outline: 4px solid var(--nl-ink); outline-offset: 1px; position: relative; z-index: 1; }
.nl-s-map { height: 408px; isolation: isolate; background: #E4E7EA; } .nl-s-key { display: flex; flex-wrap: wrap; gap: 6px 18px; font-size: 14px; margin-top: 8px; color: var(--nl-soft); } .nl-s-key b { display: inline-grid; place-items: center; width: 20px; height: 20px; background: #0B2545; color: #FFFFFF; font-size: 12px; margin-right: 6px; }
.nl-x .marker-cluster, .nl-x .marker-cluster div { border-radius: 0; background: #0B2545; color: #FFFFFF; } .nl-x .marker-cluster { width: 28px !important; height: 28px !important; margin: -14px 0 0 -14px !important; box-shadow: 0 0 0 2px #FFFFFF; } .nl-x .marker-cluster div { width: 28px; height: 28px; margin: 0; line-height: 28px; } .nl-x .marker-cluster div { font: 700 13px/28px Archivo, Arial, sans-serif !important; }
.nl-s-gap { margin: 0 var(--nl-side) 26px; padding: 14px 20px; background: var(--nl-deep); color: #FFFFFF; display: flex; flex-wrap: wrap; justify-content: space-between; align-items: center; gap: 14px 20px; } .nl.nl-x .nl-s-gap button { font: inherit; font-weight: 600; background: transparent; color: #FFFFFF; border: 2px solid #FFFFFF; border-radius: 0; padding: 9px 16px; min-height: 44px; cursor: pointer; }
.nl .nl-x-main tr.site > td { background: var(--nl-tint); padding: 22px 20px 24px 46px; border-bottom: 2px solid var(--nl-ink); } .nl-s-in { display: grid; grid-template-columns: 300px minmax(0, 1fr) minmax(0, 1fr); gap: 36px; align-items: start; } .nl .nl-s-in h3 { font-size: 17px; margin: 0 0 6px; } .nl-s-in .m { height: 210px; isolation: isolate; background: #E4E7EA; } .nl-s-in dl { display: grid; grid-template-columns: auto minmax(0, 1fr); gap: 6px 18px; margin: 0; } .nl-s-in dt { font-weight: 400; color: var(--nl-soft); } .nl-s-in dd { margin: 0; text-align: right; font-weight: 600; } .nl-s-in ul { list-style: none; margin: 0; padding: 0; } .nl-s-in li { display: flex; justify-content: space-between; align-items: center; gap: 12px; padding: 8px 0; border-top: 1px solid var(--nl-rule); } .nl .nl-x-main .nl-s-in .nl-tag:not(.v1, .v2, .v3) { background: var(--nl-bg); }
@media (max-width: 760px) {
  .nl-s-pick { grid-template-columns: minmax(0, 1fr); padding: 4px 20px 22px; gap: 22px; } .nl .nl-s-grid thead th { font-size: 13px; } .nl .nl-s-grid tbody th { font-size: 15px; } .nl-s-grid small { font-size: 13px; } .nl.nl-x .nl-s-grid :is(button, span.v) { height: 56px; font-size: 20px; } .nl-s-map { height: 320px; } .nl-s-gap { margin: 0 20px 20px; }
  .nl .nl-x-main tr.site { padding: 0 0 14px; } .nl .nl-x-main tr.site > td { display: block; text-align: left; padding: 16px 14px !important; } .nl-x-main tr.site > td::before { content: none; } .nl-s-in { grid-template-columns: minmax(0, 1fr); gap: 18px; }
}
)---"

nl_sites_above <- function() tagList(tags$div(class = "nl-s-pick", uiOutput("nl_s_grid"), tags$section(uiOutput("nl_s_where"), tags$div(class = "nl-s-map", leaflet::leafletOutput("nl_s_map", width = "100%", height = "100%")), tags$div(class = "nl-s-key", lapply(NL_S_GROUPS, function(g) tags$span(tags$b(g[3L]), g[1L]))))), uiOutput("nl_s_gap"))

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `x` is as for nl_messages_server(), with ranks (the forecast for target areas) and history. Returns build (the table for a set of columns, as the other subjects have),
# base (the rows the filters keep), chosen (those of them in the selected square), finding, panel (what an opened name shows), open, act and reset.
nl_sites_server <- function(input, output, session, nl, x) {
  quiet <- nl$quiet; tbl <- nl$tbl; strip <- nl$strip; app <- nl$app; cell <- reactiveVal(NULL); open <- reactiveVal(NULL); reset <- function() { cell(NULL); open(NULL) }
  show <- reactive({ v <- input$nl_x_show %||% ""; if (v %in% NL_S_SHOW) v else "" }); type <- reactive(input$nl_x_type %||% "")
  observeEvent(list(show(), type(), input$nl_x_lrf, x$find()), { reset(); x$page() }, ignoreInit = TRUE)
  act <- function(what, id) if (what == "cell") { cell(if (identical(cell(), id) || !nzchar(id)) NULL else id); open(NULL); x$page() } else if (what == "open") open(if (identical(open(), id)) NULL else id) else if (what == "gap") updateSelectInput(session, "nl_x_show", selected = "gap")
  observeEvent(input$nl_s_map_marker_click, { id <- as.character(input$nl_s_map_marker_click$id); if (length(id) == 1L && id %in% data()$rows$id) { open(id); session$sendCustomMessage("nl_show", "nl-s-open") } })

  # ---- the sites
  under <- reactive({ a <- nl$day_areas(); ok <- vapply(a, Negate(is.null), logical(1)); if (!any(ok)) return(NULL); unique(unlist(lapply(a[ok], function(d) { u <- unique(as.character(as.data.frame(d)$ea_area_code)); if (length(u) == 0L) return(character()); r <- nl_place_ranks(d, data.frame(ea_area_code = u, lrf_id = u, intersection_pct = 1), u); u[r %in% 2:4] }))) })      # Low or above on any day; NULL when no day was read
  raw <- reactive({ req(x$on()); app$data_version(); s <- show(); if (s == "gap") return(tbl(fetch_sites_no_warning())); if (s == "all") return(tbl(fetch_critical_sites())); f <- nl$inforce(); u <- under(); if (is.null(f) && (s == "now" || is.null(u))) return(NULL); f <- as.data.frame(f); tbl(fetch_critical_sites(unique(c(if (nrow(f) > 0L) as.character(f$flood_area_id[f$severity_level %in% 1:3]), if (s == "") u)))) })
  shapes <- function(fetch) reactive({ req(x$on()); s <- quiet(fetch()); if (is.null(s)) NULL else quiet(sf::st_make_valid(nl_metric(s, 0))) }); forum_shapes <- shapes(function() fetch_lrf_shapes()); auth_shapes <- shapes(function() fetch_ctyua_shapes())
  data <- reactive({
    r <- raw(); if (is.null(r)) return(NULL); gap <- show() == "gap"; r <- as.data.table(r)
    if (gap) { d <- list(rows = data.frame(id = r$site_id, name = r$name, group = r$site_group, type = nl_s_type(r$site_type), band = r$band, rank = as.integer(r$rofrs_rank), easting = r$easting, northing = r$northing, const = as.character(r$constituency_code), top = rep(NA_character_, nrow(r)), warn = rep(FALSE, nrow(r)), level = rep(NA_integer_, nrow(r)), stringsAsFactors = FALSE), areas = lapply(strsplit(as.character(ifelse(is.na(r$areas), "", r$areas)), "|", fixed = TRUE), function(v) v[nzchar(v)]))
      k <- rep(seq_along(d$areas), lengths(d$areas)); a <- as.character(unlist(d$areas)); l <- nl_x_levels(nl$inforce(), a); d$rows$level <- if (is.null(nl$inforce())) rep(NA_integer_, nrow(r)) else { v <- rep(4L, nrow(r)); m <- tapply(l, k, min); v[as.integer(names(m))] <- as.integer(m); v }; d$rows$top[as.integer(unique(k))] <- a[!duplicated(k)]; u <- unique(a); rk <- if (length(u) > 0L) x$ranks(u) else matrix(NA_integer_, 0L, 5L); rownames(rk) <- u; d$ranks <- matrix(NA_integer_, nrow(r), 5L); if (length(a) > 0L) for (j in 1:5) { z <- tapply(rk[match(a, u), j], k, function(q) if (all(is.na(q))) NA_integer_ else max(q, na.rm = TRUE)); d$ranks[as.integer(names(z)), j] <- as.integer(z) }
    } else { a <- unique(as.character(r$area_id)); rk <- if (length(a) > 0L) x$ranks(a) else matrix(NA_integer_, 0L, 5L); rownames(rk) <- a; d <- nl_s_rows(r, stats::setNames(nl_x_levels(nl$inforce(), a), a), rk) }
    g <- d$rows; g$name <- sub("^Gp ", "GP ", nl_cap(strip(site_display_name(g$name, g$type)))); f <- forum_shapes(); g$forum <- if (is.null(f)) { fo <- nl$forum_of(); if (is.null(fo)) rep(NA_character_, nrow(g)) else unname(fo[g$top]) } else nl_s_place(g[c("easting", "northing")], f, nl_short_name(f$name))
    g$sub <- ifelse(is.na(g$forum), "", g$forum); g$kind <- g$type; g$go <- rep(NA_character_, nrow(g)); g$fc <- nl_s_forecast(d$ranks); d$rows <- g; d$gap <- gap; d
  })
  auth <- reactive({ g <- data()$rows; s <- auth_shapes(); if (is.null(s)) rep(NA_character_, nrow(g)) else nl_s_place(g[c("easting", "northing")], s, strip(as.character(s$name))) })
  auth_id <- function(name) { s <- auth_shapes(); if (is.null(s)) return(rep(NA_character_, length(name))); as.character(s$ctyua_id)[match(name, strip(as.character(s$name)))] }
  forum_id <- function(name) { p <- nl$places_of("lrf"); if (is.null(p)) rep(NA_character_, length(name)) else p$lrf_id[match(name, p$name)] }
  const <- reactive({ p <- nl$places_of("const"); g <- data()$rows; if (is.null(p)) rep(NA_character_, nrow(g)) else p$name[match(g$const, p$lrf_id)] })
  area_name <- function(id) { ex <- nl$exposure(); v <- if (is.null(ex)) rep(NA_character_, length(id)) else as.character(ex$area_name[match(id, ex$area_id)]); strip(ifelse(is.na(v), id, v)) }
  link <- function(kind, id, text) if (is.na(text)) "Not known" else if (is.na(id)) text else tags$a(href = "#", `data-nl-go` = paste0(kind, "|", id), text)
  types <- reactive({ d <- data(); if (is.null(d)) character() else sort(unique(d$rows$type)) })
  observeEvent(list(types(), input$nl_x_type), { t <- type(); updateSelectInput(session, "nl_x_type", choices = c(`Any type` = "", stats::setNames(nm = union(types(), t[nzchar(t)]))), selected = t) })

  keep <- reactive({ d <- data(); if (is.null(d)) return(integer()); s <- show(); g <- d$rows; lv <- g$level; which(switch(if (s == "") "any" else s, any = lv %in% 1:3 | g$fc %in% TRUE | is.na(lv), now = lv %in% 1:3, rep(TRUE, nrow(g)))) })
  base <- reactive({ d <- data(); if (is.null(d)) return(integer()); intersect(nl_x_pick(d$rows, list(), x$find(), input$nl_x_lrf %||% "", type(), "", 0L, FALSE), keep()) })
  chosen <- reactive({ i <- base(); v <- cell(); if (is.null(v)) return(i); p <- strsplit(v, "|", fixed = TRUE)[[1L]]; g <- data()$rows[i, , drop = FALSE]; i[g$group %in% p[1L] & (if (data()$gap) g$band %in% p[2L] else if (p[2L] == "4") g$level %in% 4L & g$fc %in% TRUE else g$level %in% as.integer(p[2L]))] })
  build <- function(s) {
    d <- data(); if (is.null(d)) return(list(why = if (is.null(nl$inforce()) && show() != "gap") "The warnings in force could not be read, so the sites under them are not known. Something may be in force." else "The critical sites could not be read.")); g <- d$rows; n <- nrow(g); lv <- g$level; lab <- c("Severe", "Warning", "Alert", "Nothing in force")
    force <- nl_col("In force", 4L - lv, function(i) nl_x_chip(lv[i]), FALSE, lab[lv]); ty <- nl_col("Type", g$type, function(i) g$type[i], FALSE); na <- lengths(d$areas); tn <- ifelse(is.na(g$top), NA_character_, area_name(g$top)); every <- rep("", n); if (sum(na) > 0L) { k <- rep(seq_len(n), na); e <- vapply(split(area_name(unlist(d$areas)), k), paste, character(1), collapse = "; "); every[as.integer(names(e))] <- unname(e) }
    cols <- switch(s, Now = list(force, nl_col_forecast(d$ranks, nl$dates()), ty, nl_col("Target area", tn, function(i) if (is.na(g$top[i])) "In none" else tagList(tags$a(href = "#", `data-nl-go` = paste0("area|", g$top[i]), tn[i]), if (na[i] > 1L) sprintf(" and %d more", na[i] - 1L)), FALSE, data.frame(`Target areas` = every, check.names = FALSE))),
      `Long-term risk` = { h <- history(); by <- if (is.null(h)) rep(NA_real_, n) else { k <- rep(seq_len(n), na); v <- unname(h$m[, "n"][match(unlist(d$areas), rownames(h$m))]); v[is.na(v)] <- 0; o <- rep(0, n); if (length(k) > 0L) { t <- rowsum(v, k); o[as.integer(rownames(t))] <- t[, 1L] }; o }
        list(nl_col("Rivers and the sea", as.numeric(g$rank), function(i) nl_s_band(g$band[i]), FALSE, nl_s_band(g$band)), nl_col("In a flood warning area", as.numeric(g$warn), function(i) if (g$warn[i]) "Yes" else "No", FALSE, ifelse(g$warn, "Yes", "No")), ty, nl_col_count("Target areas it is in", na), nl_col_count("Alerts and warnings there, 12 months", by)) },
      `Who to tell` = { a <- auth(); cn <- const(); ai <- auth_id(a); fi <- forum_id(g$forum); list(nl_col("LRF", g$forum, function(i) link("lrf", fi[i], g$forum[i]), FALSE), nl_col("Local authority", a, function(i) link("ctyua", ai[i], a[i]), FALSE), nl_col("Constituency", cn, function(i) link("const", g$const[i], cn[i]), FALSE), ty, force) })
    list(rows = g, cols = cols, tie = as.numeric(g$rank), open = open(), note = paste(if (show() != "gap") "Being in a target area does not mean that a site will flood.", if (s == "Long-term risk" || show() == "gap") "The long-term risk is for rivers and the sea, not surface water.", "The sites come from the Department for Education, the NHS and OpenStreetMap. The list of care homes is not complete, and hazardous industrial sites are not in it. Restricted: handle as the data is classified."))
  }
  history <- function() x$history()
  finding <- reactive({ d <- data(); g <- d$rows[base(), , drop = FALSE]; n <- nrow(g); s <- show(); many <- function(k) paste(nl_num(k), nl_plural(k, "critical site")); past <- !is.null(nl$then_day())
    if (d$gap) return(if (n == 0L) "No critical site at High or Medium risk outside a flood warning area matches these filters." else sprintf("%s %s at High or Medium risk from rivers and the sea, but in no flood warning area, so no flood warning covers %s.", many(n), nl_plural(n, "is", "are"), nl_plural(n, "it", "them")))
    un <- is.null(under()) || anyNA(g$fc); if (is.null(nl$inforce())) return(paste0("The warnings in force could not be read. Something may be in force.", if (s == "" && !un) sprintf(" %s %s under the forecast.", many(sum(g$fc)), nl_plural(sum(g$fc), "is", "are"))))
    k <- sum(g$level %in% 1:3); v <- sum(g$level %in% 1L); o <- sum(g$level %in% 4L & g$fc %in% TRUE); was <- if (past) c("was", "were") else c("is", "are")
    head <- if (k == 0L) sprintf("No critical site %s in a target area with an alert or warning in force.", if (nzchar(x$find()) || nzchar(type()) || nzchar(input$nl_x_lrf %||% "")) paste("that matches these filters", was[1L]) else was[1L]) else sprintf("%s %s in a target area with an alert or warning in force%s.", many(k), nl_plural(k, was[1L], was[2L]), if (v == 0L) "" else if (k == 1L) ", and it is severe" else sprintf(", %s of them under a severe warning", nl_word(v)))
    paste0(head, if (s == "now") "" else if (un) " The forecast could not be read." else if (o == 0L) "" else sprintf(" %s %s only under the forecast.", nl_cap(if (k > 0L) paste(nl_word(o), "more") else many(o)), nl_plural(o, was[1L], was[2L]))) })

  # ---- above the table
  output$nl_s_grid <- renderUI({
    d <- data(); if (is.null(d)) return(NULL); g <- d$rows[base(), , drop = FALSE]; gn <- names(NL_S_GROUPS); no_f <- is.null(nl$inforce()); no_u <- is.null(under())
    if (d$gap) { m <- table(factor(g$group, levels = gn), factor(g$band, levels = c("High", "Medium"))); ids <- c("High", "Medium"); heads <- ids; cl <- c("", "") } else { m <- nl_s_grid(g$group, g$level, g$fc); ids <- c(3:1, 4L); m <- m[, ids, drop = FALSE]; heads <- c("Alert", "Warning", "Severe", "Forecast only"); cl <- paste0("l", ids) }
    square <- function(r, j) { id <- paste0(gn[r], "|", ids[j]); if (!d$gap && (no_f || (ids[j] == 4L && no_u))) return(tags$span(class = "v q", "Not read")); n <- m[r, j]; tags$button(type = "button", class = cl[j], `data-nl-x` = paste0("cell|", id), disabled = if (n == 0L) NA, `aria-pressed` = if (identical(cell(), id)) "true" else "false", `aria-label` = sprintf("%s, %s: %d", NL_S_GROUPS[[r]][1L], tolower(heads[j]), n), nl_num(n)) }
    tags$section(tags$h2(if (d$gap) "Which kind" else "What is in force where they are"), tags$p(if (d$gap) "High or Medium long-term risk, in no flood warning area. Select a number to see only those sites." else "Each site counts once, at its highest level. Select a number to see only those sites."),
      tags$table(class = "nl-s-grid", tags$thead(tags$tr(tags$th(tags$span(class = "nl-sr", "Kind")), lapply(heads, function(h) tags$th(scope = "col", h)))), tags$tbody(lapply(seq_along(gn), function(r) tags$tr(tags$th(scope = "row", NL_S_GROUPS[[r]][1L], tags$small(NL_S_GROUPS[[r]][2L])), lapply(seq_along(ids), function(j) tags$td(square(r, j))))))))
  })
  output$nl_s_where <- renderUI({ d <- data(); if (is.null(d)) return(NULL); n <- length(chosen()); tagList(tags$h2("Where they are"), tags$p(paste(if (!d$gap && show() != "all") "Dashed target areas have nothing in force." else if (show() == "all") "Only target areas with something in force are drawn.", "Select a site to open it.", if (n > NL_S_MAP) sprintf("The map has %s of the %s: filter to see the rest.", nl_num(NL_S_MAP), nl_num(n))))) })
  output$nl_s_gap <- renderUI({ req(x$on()); if (show() == "gap") return(NULL); app$data_version(); g <- tbl(fetch_sites_no_warning()); if (is.null(g)) return(tags$div(class = "nl-s-gap", tags$span("The sites in no flood warning area could not be read."))); n <- nrow(g); if (n == 0L) return(NULL)
    tags$div(class = "nl-s-gap", tags$span(sprintf("%s %s at High or Medium long-term risk %s in no flood warning area, so no flood warning covers %s.", nl_num(n), nl_plural(n, "site"), nl_plural(n, "is", "are"), nl_plural(n, "it", "them"))), tags$button(type = "button", `data-nl-x` = "gap|", "See those sites")) })

  lonlat <- function(g) { k <- is.finite(g$easting) & is.finite(g$northing); g <- g[k, , drop = FALSE]; if (nrow(g) == 0L) return(cbind(g, lon = numeric(), lat = numeric())); xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(g[c("easting", "northing")], coords = 1:2, crs = 27700), 4326)); g$lon <- xy[, 1L]; g$lat <- xy[, 2L]; g }
  outlines <- function(ids, rough) { if (length(ids) == 0L) return(NULL); s <- quiet(fetch_area_shapes(ids)); if (is.null(s) || nrow(s) == 0L) return(NULL); s <- quiet(sf::st_transform(nl_metric(s, rough), 4326)) %||% s; s$lv <- nl_x_levels(nl$inforce(), s$ea_area_code); s$nm <- area_name(s$ea_area_code); s <- s[!sf::st_is_empty(s), ]; s[order(-ifelse(is.na(s$lv), 4L, s$lv)), ] }
  base_map <- function(zoom = TRUE) leaflet::addProviderTiles(leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25, scrollWheelZoom = FALSE, zoomControl = zoom)), leaflet::providers$Esri.WorldGrayCanvas)
  draw <- function(m, s, g, size, group) {
    if (!is.null(s) && nrow(s) > 0L) { on <- s$lv %in% 1:3; m <- leaflet::addPolygons(m, data = s, color = "#0B2545", weight = ifelse(on, 1.6, 1.2), opacity = 1, dashArray = ifelse(on, "", "5 4"), fillColor = NL_S_FILL[ifelse(on, s$lv, 4L)], fillOpacity = ifelse(on, 0.55, 0.35), label = paste0(s$nm, ": ", ifelse(is.na(s$lv), "not read", c("severe flood warning", "flood warning", "flood alert", "nothing in force")[ifelse(is.na(s$lv), 4L, s$lv)]))) }
    if (nrow(g) > 0L) { l <- vapply(NL_S_GROUPS, `[`, character(1), 3L)[g$group]; l[is.na(l)] <- "O"; pin <- vapply(unique(l), nl_s_pin, character(1), size = size); m <- leaflet::addMarkers(m, lng = g$lon, lat = g$lat, layerId = g$id, icon = leaflet::icons(iconUrl = unname(pin[l]), iconWidth = size, iconHeight = size), label = paste0(g$name, ", ", g$type), clusterOptions = if (group) leaflet::markerClusterOptions(maxClusterRadius = 26, showCoverageOnHover = FALSE, spiderfyOnMaxZoom = TRUE)) }
    m
  }
  output$nl_s_map <- leaflet::renderLeaflet({
    d <- data(); m <- base_map(); if (is.null(d)) return(leaflet::fitBounds(m, -5.8, 49.9, 1.8, 55.8)); i <- utils::head(chosen(), NL_S_MAP); g <- lonlat(d$rows[i, , drop = FALSE]); if (nrow(g) == 0L) return(leaflet::fitBounds(m, -5.8, 49.9, 1.8, 55.8)); lv <- unique(unlist(d$areas[i])); l <- nl_x_levels(nl$inforce(), lv); u <- under()
    ids <- if (d$gap) character() else lv[l %in% 1:3 | (show() != "all" & lv %in% u)]; draw(m, outlines(ids, if (length(ids) > 40L) 150 else 30), g, 20L, nrow(g) > 250L) |> leaflet::fitBounds(min(g$lon), min(g$lat), max(g$lon), max(g$lat), options = list(padding = c(24, 24), maxZoom = 13))
  })
  at_open <- reactive({ id <- open(); d <- data(); if (is.null(id) || is.null(d)) return(NULL); i <- match(id, d$rows$id); if (is.na(i)) NULL else i })
  output$nl_s_one <- leaflet::renderLeaflet({ i <- at_open(); req(!is.null(i)); d <- data(); g <- lonlat(d$rows[i, , drop = FALSE]); s <- outlines(d$areas[[i]], 10); m <- draw(base_map(FALSE), s, g, 26L, FALSE); b <- if (!is.null(s)) as.numeric(sf::st_bbox(s)); if (nrow(g) > 0L) b <- if (is.null(b)) c(g$lon - .02, g$lat - .012, g$lon + .02, g$lat + .012) else c(min(b[1L], g$lon), min(b[2L], g$lat), max(b[3L], g$lon), max(b[4L], g$lat)); if (is.null(b)) m else leaflet::fitBounds(m, b[1L], b[2L], b[3L], b[4L], options = list(padding = c(10, 10))) })
  panel <- function(i) {
    d <- data(); g <- d$rows[i, ]; a <- d$areas[[i]]; f <- nl$inforce(); lv <- nl_x_levels(f, a); a <- a[order(lv)]; lv <- sort(lv, na.last = TRUE); ex <- nl$exposure(); kd <- if (is.null(ex)) rep(NA, length(a)) else ex$kind[match(a, ex$area_id)]; f <- as.data.frame(f); f <- f[order(f$severity_level), , drop = FALSE]; at <- if (nrow(f) == 0L) as.POSIXct(rep(NA, length(a)), tz = "UTC") else as_utc(f$time_raised)[match(a, f$flood_area_id)]; k <- auth()[i]; cn <- const()[i]
    tags$div(class = "nl-s-in", id = "nl-s-open", tags$div(class = "m", leaflet::leafletOutput("nl_s_one", width = "100%", height = "100%")),
      tags$div(tags$h3(if (length(a) == 0L) "In no target area" else if (length(a) == 1L) "Its target area" else "Its target areas"), tags$ul(lapply(seq_along(a), function(j) tags$li(tags$span(tags$a(href = "#", `data-nl-go` = paste0("area|", a[j]), area_name(a[j])), tags$small(paste0(if (is.na(kd[j])) "Target area" else if (kd[j] == "flood_warning") "Warning area" else "Alert area", if (lv[j] %in% 1:3 && !is.na(at[j])) paste(", since", sub(", 0", ", ", format(at[j], "%H:%M, %d %b", tz = "UTC")))))), nl_x_chip(lv[j]))))),
      tags$div(tags$h3("The site"), tags$dl(tags$dt("Type"), tags$dd(g$type), tags$dt("Risk, rivers and the sea"), tags$dd(nl_s_band(g$band)), tags$dt("LRF"), tags$dd(link("lrf", forum_id(g$forum), g$forum)), tags$dt("Local authority"), tags$dd(link("ctyua", auth_id(k), k)), tags$dt("Constituency"), tags$dd(link("const", g$const, cn)))))
  }
  list(build = build, base = base, chosen = chosen, finding = finding, panel = panel, open = open, cell = cell, act = act, reset = reset)
}
