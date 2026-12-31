# =============================================================================
# newlook_net.R -- River network, on Rivers and rain in the new look: the gauges of one river system drawn as a line diagram, with the water moving down it.
#
# The Eden is placed by hand (NL_NETS). The other rivers are laid out by notebook job 46 (nl_net_stored). Which gauge leads to which comes from that job too, and the page refuses to draw
# a diagram that disagrees with it.
#
#   nl_net_stored()      the layouts job 46 stored, in the same shape as NL_NETS
#   nl_net_next()        the next stop below each stop, read from the layout itself
#   nl_net_check()       the stops whose stored links do not lead where the diagram says
#   nl_net_thresholds()  the threshold used for each measure: the same rule as River gauges
#   nl_net_feed()        everything the page needs, for the 48 hours it looks back
#
# A gauge with no reading in three hours is not known, never low. A gauge with no linked threshold is grey, never below. No travel time is given: nothing here works one out.
# Experimental, not for use in an incident.
# =============================================================================

NL_NET_BACK  <- 192L     # quarters of an hour the page looks back: 48 hours
NL_NET_LEAD  <- 24L      # quarters before those, so that the first ones have a trend
NL_NET_SHORT <- c("760112" = "Great Musgrave", "762007" = "Udford", "764010" = "Harraby Green", "764070" = "Botcherby Bridge", "765005" = "Caldbeck")      # used only where the stored name begins with it

# A branch is a level line at height `y` from `x0`, with its stops from left to right, that turns into branch `to` at `at`. The first branch is the main river.
NL_NETS <- list(eden = list(w = 1240, h = 610, branches = list(
  list(id = "eden",     y = 420, x0 = 36,  stops = c("760101" = 84, "760112" = 238, "760115" = 392, "760502" = 556, "762505" = 780, "762540" = 966, "765512" = 1182)),
  list(id = "eamont",   y = 190, x0 = 236, stops = c("761605" = 284, "761659" = 450, "762007" = 610), to = "eden", at = 684),
  list(id = "dacre",    y = 80,  x0 = 236, stops = c("761706" = 284), to = "eamont", at = 366),
  list(id = "lowther",  y = 300, x0 = 236, stops = c("761260" = 284, "761104" = 450), to = "eamont", at = 530),
  list(id = "trout",    y = 500, x0 = 632, stops = c("762510" = 680), to = "eden", at = 850),
  list(id = "irthing",  y = 574, x0 = 712, stops = c("763308" = 760), to = "eden", at = 904),
  list(id = "petteril", y = 290, x0 = 720, stops = c("764050" = 772, "764010" = 900, "764070" = 1022), to = "eden", at = 1066),
  list(id = "caldew",   y = 80,  x0 = 580, stops = c("765005" = 628, "765052" = 758, "765013" = 906, "765045" = 1034), to = "eden", at = 1102),
  list(id = "roe",      y = 184, x0 = 720, stops = c("765850" = 772), to = "caldew", at = 850))))

# `d` is fetch_river_diagrams(). NL_NETS plus one layout for each diagram in it, by id. A stored layout also has its name, the river it flows to, how many gauges its system has, the river
# names to write under its gauges, and `same`: the gauges on the same stretch as one that is drawn, each with the one that stands for it. A diagram with a missing figure is left out.
nl_net_stored <- function(d, nets = NL_NETS) {
  nets$eden <- c(nets$eden, list(name = "River Eden", flows = "The sea")); if (is.null(d) || nrow(d) == 0L) return(nets); d <- as.data.frame(d); txt <- function(v) { v <- as.character(v)[1L]; if (is.na(v)) "" else trimws(v) }; num <- c("width", "height", "branch", "branch_y", "branch_x0", "stop_x")
  for (k in c(num, "joins_branch", "join_x", "gauges_traced")) d[[k]] <- suppressWarnings(as.numeric(d[[k]]))
  for (p in split(d, d$diagram_id)) {
    if (!all(is.finite(as.matrix(p[num]))) || anyDuplicated(p$station_reference) || !(0 %in% p$branch) || any(!is.na(p$joins_branch) & !(p$joins_branch %in% p$branch))) next
    lists <- strsplit(ifelse(is.na(p$stands_for), "", as.character(p$stands_for)), ",", fixed = TRUE); foot <- txt(p$diagram_id); name <- txt(p$diagram_name)
    nets[[foot]] <- list(w = p$width[1L], h = p$height[1L], stored = TRUE, traced = p$gauges_traced[1L], flows = txt(p$flows_to), same = stats::setNames(rep(as.character(p$station_reference), lengths(lists)), unlist(lists)),
      name = if (foot == utils::tail(names(nets$eden$branches[[1L]]$stops), 1L)) paste0(name, " (automatic layout)") else name,
      branches = lapply(split(p, p$branch), function(b) { b <- b[order(b$stop_x), ]; at <- !is.na(b$river_label); c(list(id = paste0("b", b$branch[1L]), y = b$branch_y[1L], x0 = b$branch_x0[1L], stops = stats::setNames(b$stop_x, b$station_reference),
        labels = stats::setNames(as.character(b$river_label)[at], b$station_reference[at])), if (!is.na(b$joins_branch[1L])) list(to = paste0("b", b$joins_branch[1L]), at = b$join_x[1L])) }))
    names(nets[[foot]]$branches) <- NULL
  }
  c(nets["eden"], nets[-1L][order(vapply(nets[-1L], `[[`, "", "name"))])
}
# The name of a gauge as a stored layout left room for it: short_name() in the notebooks' utils/river_diagram.py.
nl_net_short <- function(name, most = 24L) vapply(name, function(n) { n <- trimws(strsplit(n, ",| \\(")[[1L]][1L]); if (is.na(n)) return(""); while (nchar(n) > most && grepl(" ", n, fixed = TRUE)) n <- sub(" [^ ]*$", "", n); n }, "", USE.NAMES = FALSE)

nl_net_codes <- function(net) unlist(lapply(net$branches, function(b) names(b$stops)))
# The stop below each stop: the next on its branch, or the first on the branch it joins after the join. NA for the last.
nl_net_next <- function(net) {
  id <- vapply(net$branches, `[[`, "", "id"); after <- function(b, x) { s <- b$stops[b$stops > x]; if (length(s) > 0L) names(s)[1L] else if (is.null(b$to)) NA_character_ else after(net$branches[[match(b$to, id)]], b$at) }
  unlist(lapply(net$branches, function(b) vapply(b$stops, function(x) after(b, x), "")))
}
# `d` is fetch_network_gauges(). Follows the stored links down from each stop, through gauges that are not on the diagram, to the next one that is. A sentence for each stop that is
# missing or leads somewhere else; none when all is well.
nl_net_check <- function(net, d) {
  want <- nl_net_next(net); down <- stats::setNames(as.character(d$downstream), d$code); name <- function(k) { v <- as.character(d$name)[match(k, d$code)]; ifelse(is.na(v), k, v) }
  unname(unlist(lapply(names(want), function(k) {
    if (!(k %in% d$code)) return(sprintf("Gauge %s is not in the stored network", k)); at <- k; seen <- character()
    repeat { seen <- c(seen, at); at <- unname(down[at]); if (at %in% names(net$same)) at <- unname(net$same[at]); if (is.na(at) || at %in% names(want)) break; if (at %in% seen) { at <- NA_character_; break } }
    if (identical(at, unname(want[k])) || (is.na(at) && is.na(want[k]))) NULL else sprintf("%s leads to %s, not %s", name(k), if (is.na(at)) "no gauge on the diagram" else name(at), if (is.na(want[k])) "the end of the river" else name(unname(want[k])))
  })))
}
# `d` is fetch_fw_thresholds(). For each target area its lowest Response threshold, or its lowest of any type where it has none; for the gauge the lowest of those. This is what
# threshold_board_rows() and levels_by_gauge() do, and a test holds the two together.
nl_net_thresholds <- function(d, uris) {
  out <- rep(NA_real_, length(uris)); if (is.null(d) || nrow(d) == 0L) return(out); d <- as.data.frame(d); d <- d[!is.na(d$target_area) & nzchar(d$target_area) & is.finite(d$value), , drop = FALSE]
  for (i in seq_along(uris)) { x <- d[d$measure_uri %in% uris[i], , drop = FALSE]; if (nrow(x) > 0L) out[i] <- min(vapply(split(x, x$target_area), function(a) { r <- a$value[!is.na(a$type) & toupper(a$type) == "RES"]; min(if (length(r) > 0L) r else a$value) }, 0)) }
  out
}
# Which measure each stop reads: the one with the most readings. `levels` is fetch_network_levels().
nl_net_measures <- function(levels, codes) {
  n <- if (is.null(levels) || nrow(levels) == 0L) integer() else lengths(regmatches(as.character(levels$steps), gregexpr(":", as.character(levels$steps), fixed = TRUE)))
  vapply(codes, function(k) { i <- which(levels$code == k); if (length(i) == 0L) NA_integer_ else i[which.max(n[i])] }, 0L, USE.NAMES = FALSE)
}
# `first` is the quarter that step 0 of `levels` stands for. The page ends at the newest quarter that half of the reporting gauges have sent: they do not all report together.
nl_net_feed <- function(net, d, levels, first, thr, rain, board = character(), now = as.numeric(nl_utc()), strip = identity) {
  if (is.null(d)) return(list(read = FALSE)); if (nrow(d) == 0L) return(list(read = TRUE, stops = list()))
  d <- as.data.frame(d); d <- d[!duplicated(d$code), , drop = FALSE]; bad <- nl_net_check(net, d); if (length(bad) > 0L) return(list(read = TRUE, bad = as.list(strip(bad))))
  codes <- nl_net_codes(net); g <- d[match(codes, d$code), ]; n <- NL_NET_BACK + NL_NET_LEAD + 1L; size <- n + 48L; txt <- function(v) { v <- as.character(v); ifelse(is.na(v), "", v) }
  i <- nl_net_measures(levels, codes); uri <- if (is.null(levels)) rep(NA_character_, length(codes)) else as.character(levels$measure_uri)[i]
  all <- matrix(NA_real_, length(codes), size)      # columns are the quarters from `first`
  for (k in which(!is.na(i))) { p <- strsplit(strsplit(txt(levels$steps[i[k]]), ",", fixed = TRUE)[[1L]], ":", fixed = TRUE); p <- p[lengths(p) == 2L]; if (length(p) == 0L) next; at <- suppressWarnings(as.integer(vapply(p, `[`, "", 1L))) + 1L; v <- suppressWarnings(as.numeric(vapply(p, `[`, "", 2L))); ok <- !is.na(at) & at >= 1L & at <= size; all[k, at[ok]] <- v[ok] }
  has <- colSums(!is.na(all)); live <- sum(rowSums(!is.na(all)) > 0L); end <- if (live == 0L) NA_integer_ else max(which(has >= live / 2), -1L); if (!is.na(end) && end < 1L) end <- max(which(has > 0L))
  v <- if (is.na(end)) matrix(NA_real_, length(codes), n) else { j <- end - (n - 1L):0; m <- matrix(NA_real_, length(codes), n); m[, j >= 1L] <- all[, j[j >= 1L]]; m }
  name <- strip(trimws(txt(g$name))); short <- NL_NET_SHORT[codes]; name <- ifelse(!is.na(short) & startsWith(name, ifelse(is.na(short), "", short)), short, name); name <- ifelse(nzchar(name), name, codes); full <- name; if (isTRUE(net$stored)) name <- nl_net_short(name)
  hours <- 75L; re <- if (is.null(rain) || nrow(rain) == 0L) NA_real_ else suppressWarnings(max(as.numeric(rain$t)[!is.na(rain$mm)])); if (!is.finite(re)) re <- NA_real_
  mm <- matrix(NA_real_, length(codes), hours); if (!is.na(re)) { a <- match(rain$code, codes); b <- hours - round((re - as.numeric(rain$t)) / 3600); ok <- !is.na(a) & b >= 1L & b <= hours; mm[cbind(a[ok], b[ok])] <- round(as.numeric(rain$mm)[ok], 2) }
  limit <- nl_net_thresholds(thr, uri); below <- nl_net_next(net)[codes]
  list(read = TRUE, now = now, end = if (is.na(end)) NA else (first + end - 1L) * 900, back = NL_NET_BACK, lead = NL_NET_LEAD, levels = !is.null(levels), limits = !is.null(thr), rain = if (is.na(re)) NA else re, w = net$w, h = net$h, flows = strip(net$flows %||% "The sea"), traced = net$traced %||% NA,
       river = if (isTRUE(net$stored)) sub(",.*| \\(.*", "", strip(net$name)) else strip(txt(g$river[match(utils::tail(names(net$branches[[1L]]$stops), 1L), codes)])),
       branches = lapply(net$branches, function(b) list(y = b$y, x0 = b$x0, id = b$id, to = b$to %||% NA, at = b$at %||% NA, stops = as.list(names(b$stops)), labels = if (is.null(b$labels)) NA else lapply(names(b$labels), function(k) list(k = k, t = strip(b$labels[[k]]))))),
       stops = lapply(seq_along(codes), function(k) list(k = codes[k], n = unname(name[k]), f = unname(full[k]), r = strip(txt(g$river[k])), x = unname(unlist(lapply(net$branches, `[[`, "stops"))[k]), km = as.numeric(g$km2[k]), q = txt(g$quality[k]), why = txt(g$reason[k]), nx = unname(below[k]),
         u = uri[k], page = uri[k] %in% board, lim = limit[k], v = round(v[k, ], 3), mm = mm[k, ])))
}

# ---- The parts of the page ---------------------------------------------------------------------------------------------------------------

nl_net_section <- function() {
  key <- function(c, label) tags$span(tags$i(class = c), label)
  tags$section(id = "nl_r_net", class = "nl-n idle", hidden = NA,
    tags$div(class = "nh",
      tags$div(class = "nt", tags$div(tags$h1(id = "nl_nn_h1", "Reading the river network"), tags$p(id = "nl_nn_sub"), tags$ul(id = "nl_nn_bad", hidden = NA)),
        tags$div(class = "pk", id = "nl_nn_pk", hidden = NA, tags$label(`for` = "nl_nn_pick", "River"), tags$select(id = "nl_nn_pick")),
        tags$div(class = "onn sw", role = "group", `aria-label` = "Figures on the diagram", tags$button(type = "button", `data-nnf` = "lev", `aria-pressed` = "true", "Level"), tags$button(type = "button", `data-nnf` = "rain", `aria-pressed` = "false", "Rain in 24 hours"))),
      tags$div(class = "onn", tags$div(class = "nm", tabindex = "0", role = "region", `aria-label` = "Diagram of the river and its gauges. The table below holds the same facts.", tags$div(id = "nl_nn_map")),
        tags$div(class = "nb", tags$button(type = "button", id = "nl_nn_play", "Play the last 48 hours"),
          tags$div(class = "tlx", HTML("<svg id=\"nl_nn_bars\" viewBox=\"0 0 193 40\" preserveAspectRatio=\"none\" aria-hidden=\"true\"></svg>"), HTML(sprintf("<input type=\"range\" id=\"nl_nn_t\" min=\"0\" max=\"%d\" step=\"1\" value=\"%d\" aria-label=\"Time shown on the diagram, UTC\">", NL_NET_BACK, NL_NET_BACK)), tags$div(id = "nl_nn_ax")),
          tags$b(id = "nl_nn_clock")),
        tags$div(class = "nk", key("ok", "Below its threshold"), key("near", "Within 0.3 m of it"), key("sev", "At or above it"), key("none", "No threshold to compare with"), key("gone", "No reading in 3 hours"), tags$span("A thicker line drains more land")),
        tags$p(class = "mk", id = "nl_nn_of", hidden = NA),
        tags$p(class = "mk", "The bars count the gauges within 0.3 m of their threshold or above it. Arrows show a level that has changed by more than 0.01 m an hour over 3 hours."))),
    tags$div(class = "onn", tags$div(class = "nl-r-pad two",
        tags$div(tags$h2(id = "nl_nn_wh"), tags$p(class = "nl-lede", id = "nl_nn_wp"), tags$div(id = "nl_nn_wb"), tags$div(class = "nl-scroll", tags$table(id = "nl_nn_wt")), tags$p(class = "nl-note", id = "nl_nn_wn"), tags$div(id = "nl_nn_go")),
        tags$div(tags$h2("Levels down the main river"), tags$p(class = "nl-soft", "The last 48 hours at each gauge, from the top of the river to the bottom. Each has its own scale. The dot is its highest level."), tags$div(id = "nl_nn_ch"))),
      tags$div(class = "nl-r-pad", style = "padding-top:0", tags$h2("Every gauge"), tags$p(class = "nl-soft", id = "nl_nn_tt"), tags$div(class = "nl-scroll", tags$table(id = "nl_nn_tb")),
        tags$p(class = "nl-note wide", "This is a diagram, not a map: distances mean nothing. Only streams with a gauge are drawn. The page does not say when high water will reach the next gauge. A threshold is the lowest flood warning threshold linked to the gauge, as on River gauges; a few may be measured from a different zero, which would put them at the wrong height. Which gauge leads to which, and the land each drains, are traced from flow lines and have not been checked by a hydrologist. Readings are not quality controlled. Experimental, not for use in an incident. Uses Environment Agency data under the Open Government Licence. The rain may include Met Office radar data, British Crown copyright, under the Creative Commons Attribution-ShareAlike 4.0 licence."))))
}

nl_net_css <- function() r"---(
.nl-n { --w1: #0B2545; --w2: #1580B0; --w3: #6DB7DA; --w4: #B4530A; } [data-theme="dark"] .nl-n { --w1: #8CC8FF; --w2: #3E8FCC; --w3: #2B6390; --w4: #FFA45C; } .nl-n.idle .onn { display: none !important; }
.nl-n .nh { background: radial-gradient(ellipse at 60% 45%, #0E2F55 0, #071C36 55%, #04101F 95%); color: #FFFFFF; padding: 34px var(--nl-side) 26px; } .nl-n.idle .nh { min-height: 320px; } .nl-n .nt { display: flex; justify-content: space-between; gap: 32px; align-items: start; flex-wrap: wrap; } .nl-n .nt > div:first-child { flex: 1 1 420px; max-width: 46em; }
.nl.nl-r .nl-n .nh h1 { font-size: 42px; line-height: 1.06; color: #FFFFFF; margin: 0; } .nl.nl-r .nl-n .nh #nl_nn_sub { font-size: 18px; line-height: 1.45; color: #D5E2F0; margin: 12px 0 0; min-height: 52px; } #nl_nn_bad { color: #D5E2F0; margin: 12px 0 0; padding-left: 20px; }
.nl-n .sw { display: flex; border: 2px solid #FFFFFF; } .nl-n .sw button { border: 0; background: none; color: #FFFFFF; padding: 8px 16px; min-height: 44px; } .nl-n .sw button[aria-pressed="true"] { background: #FFFFFF; color: #0B2545; font-weight: 700; }
.nl-n .pk label { display: block; font-size: 14px; color: #D5E2F0; margin-bottom: 4px; } .nl-n .pk select { background: #FFFFFF; color: #0B2545; border: 2px solid #FFFFFF; min-height: 44px; padding: 6px 12px; font: inherit; font-weight: 600; max-width: 100%; } .nl-n .pk select:focus-visible { outline: 3px solid #FFDD00; }
.nl-n .nm { overflow-x: auto; margin-top: 10px; } .nl-n .nm:focus-visible { outline: 3px solid #FFDD00; } #nl_nn_map svg { display: block; width: 100%; min-width: 1040px; height: auto; } #nl_nn_map path { fill: none; stroke: #2F6391; stroke-linejoin: round; } #nl_nn_map path.up { stroke: #5DB9EA; }
.nl.nl-r #nl_nn_map text { fill: #FFFFFF; text-anchor: middle; font-size: 15px; paint-order: stroke; stroke: #08203D; stroke-width: 4px; stroke-linejoin: round; } .nl.nl-r #nl_nn_map text.nm1 { font-weight: 700; } .nl.nl-r #nl_nn_map text.rv { fill: #A9C6E2; text-anchor: start; font-size: 14px; }
#nl_nn_map .st { cursor: pointer; } #nl_nn_map .st:focus { outline: none; } #nl_nn_map .st:focus-visible .hit { stroke: #FFDD00; stroke-width: 3; } #nl_nn_map .hit { fill: transparent; } #nl_nn_map .dot { stroke: #04101F; stroke-width: 2; } #nl_nn_map .ring { fill: none; stroke: none; } #nl_nn_map .st[aria-pressed="true"] .ring { stroke: #FFDD00; stroke-width: 3; }
#nl_nn_map .ok .dot { fill: #FFFFFF; } #nl_nn_map .near .dot { fill: #FFB23E; } #nl_nn_map .sev .dot { fill: #FF5A5F; } #nl_nn_map .none .dot { fill: #8FA3B8; } #nl_nn_map .gone .dot { fill: #08203D; stroke: #C5D4E4; stroke-dasharray: 3 2.5; } .nl.nl-r #nl_nn_map .near .fg { fill: #FFD08A; } .nl.nl-r #nl_nn_map .sev .fg { fill: #FFB0B2; font-weight: 700; } .nl.nl-r #nl_nn_map :is(.gone, .none) .fg { fill: #C5D4E4; } .nl.nl-r #nl_nn_map.rain .fg { fill: #9FE0F5; font-weight: 400; }
.nl-n .nb { display: grid; grid-template-columns: auto minmax(0, 1fr) 128px; gap: 22px; align-items: center; margin-top: 14px; border-top: 1px solid #34506F; padding-top: 16px; } .nl-n .nb > button { background: #FFFFFF; color: #0B2545; border: 0; padding: 12px 18px; min-height: 48px; min-width: 210px; font-weight: 700; } .nl-n .nb > b { font-size: 30px; text-align: right; line-height: 1; font-variant-numeric: tabular-nums; } .nl-n .nb > b span { display: block; font-size: 14px; font-weight: 400; margin-top: 5px; color: #BFD0E2; }
.nl-n .tlx { position: relative; } #nl_nn_bars { display: block; width: 100%; height: 56px; } #nl_nn_bars rect { fill: #FFB23E; } #nl_nn_bars rect.b { fill: #34506F; } #nl_nn_bars path { stroke: #FFFFFF; stroke-width: .7; } #nl_nn_t { position: absolute; left: 0; top: 0; width: 100%; height: 56px; margin: 0; opacity: 0; cursor: ew-resize; } .nl-n .tlx:focus-within #nl_nn_bars { outline: 3px solid #FFDD00; } #nl_nn_ax { position: relative; height: 20px; font-size: 13px; color: #BFD0E2; overflow: hidden; } #nl_nn_ax span { position: absolute; white-space: nowrap; }
.nl-n .nk { display: flex; flex-wrap: wrap; gap: 8px 24px; margin-top: 14px; font-size: 14px; color: #D5E2F0; } .nl-n .nk i { display: inline-block; width: 13px; height: 13px; border-radius: 50%; margin-right: 8px; vertical-align: -2px; } .nl-n .nk .ok { background: #FFFFFF; } .nl-n .nk .near { background: #FFB23E; } .nl-n .nk .sev { background: #FF5A5F; } .nl-n .nk .none { background: #8FA3B8; } .nl-n .nk .gone { border: 2px dashed #C5D4E4; } .nl.nl-r .nl-n .mk { font-size: 14px; color: #BFD0E2; margin: 10px 0 0; max-width: none; }
.nl-n .two { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: 56px; } .nl.nl-r .nl-n .nl-r-pad h2 { font-size: 26px; margin: 0 0 8px; } .nl.nl-r .nl-n .nl-r-pad .nl-lede { font-size: 18px; margin: 0 0 18px; } #nl_nn_wb { display: flex; height: 34px; margin-bottom: 14px; gap: 2px; } #nl_nn_wb:empty { display: none; } #nl_nn_wt i { display: inline-block; width: 12px; height: 12px; margin-right: 9px; } #nl_nn_go button { background: var(--nl-ink); color: var(--nl-bg); border: 0; padding: 10px 16px; min-height: 44px; font-weight: 600; margin-top: 14px; } .nl-n .wide { max-width: 70em; margin-top: 22px; }
#nl_nn_ch .c { display: grid; grid-template-columns: 170px minmax(0, 1fr); gap: 14px; align-items: center; border-bottom: 1px solid var(--nl-rule); padding: 6px 0; } #nl_nn_ch .c b, #nl_nn_ch .c span { display: block; line-height: 1.3; } #nl_nn_ch .c span { font-size: 14px; color: var(--nl-soft); } #nl_nn_ch svg { display: block; width: 100%; height: 54px; overflow: visible; } #nl_nn_ch path { fill: none; stroke: var(--w2); stroke-width: 2.5; vector-effect: non-scaling-stroke; } #nl_nn_ch path.t { stroke: var(--nl-soft); stroke-width: 1; stroke-dasharray: 3 3; }
#nl_nn_ch .p { position: relative; } #nl_nn_ch .p i { position: absolute; width: 11px; height: 11px; margin: -5.5px 0 0 -5.5px; border-radius: 50%; background: var(--nl-ink); } #nl_nn_ch .cx { display: flex; justify-content: space-between; margin-left: 184px; font-size: 13px; color: var(--nl-soft); padding-top: 4px; } .nl-n td, .nl-n thead th { white-space: nowrap; } .nl.nl-r .nl-n .n + :is(td, th):not(.n) { padding-left: 26px; }
@media (max-width: 1100px) { .nl-n .two { grid-template-columns: minmax(0, 1fr); gap: 36px; } }
@media (max-width: 900px) { .nl-n .nh { padding: 24px 20px; } .nl.nl-r .nl-n .nh h1 { font-size: 32px; } .nl-n .nm { margin-right: -20px; } .nl-n .nb { grid-template-columns: 1fr 1fr; gap: 14px; } .nl-n .nb > button { min-width: 0; } .nl-n .tlx { grid-column: 1 / 3; order: 3; } #nl_nn_ch .c { grid-template-columns: 118px minmax(0, 1fr); } #nl_nn_ch .cx { margin-left: 132px; } }
)---"

# The script. Every name from the feed is escaped before it becomes markup. T counts quarters of an hour from 48 hours back, NB for the newest.
nl_net_js <- function() r"---(
(function () {
  const $ = s => document.querySelector('#nl_nn_' + s), esc = s => String(s == null ? '' : s).replace(/[&<>"']/g, c => ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c]));
  const DN = ['Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday'], NUM = ['No', 'One', 'Two', 'Three', 'Four', 'Five', 'Six', 'Seven', 'Eight', 'Nine'], NEAR = .3, STEADY = .01;
  let D = null, S = {}, T = 0, NB = 192, sel = null, fig = 'lev', playing = 0, shown = false;
  const hm = e => new Date(e * 1000).toISOString().slice(11, 16), dn = e => DN[new Date(e * 1000).getUTCDay()], wh = e => dn(e).slice(0, 3) + ' ' + hm(e), when = t => D.end - (NB - t) * 900, num = n => NUM[n] || String(n), pl = (n, a, b) => n === 1 ? a : b, list = a => a.join(', ').replace(/, ([^,]*)$/, ' and $1'), km = v => v == null ? 'Not known' : (v < 10 ? v.toFixed(1) : Math.round(v).toLocaleString('en-GB')) + ' km\u00b2';
  // the newest reading up to three hours old; nothing older counts
  function lev(s, t) { for (let i = t + D.lead, k = 0; k <= 12 && i >= 0; k++, i--) if (s.v[i] != null) { const b = i >= 12 ? s.v[i - 12] : null; return {m: s.v[i], at: t - k, rate: b == null ? null : (s.v[i] - b) / 3}; } return null; }
  function state(s, t) { const l = lev(s, t); if (!l) return {c: 'gone'}; if (s.lim == null) return {...l, c: 'none'}; const h = s.lim - l.m; return {...l, h, c: h <= 0 ? 'sev' : h <= NEAR ? 'near' : 'ok'}; }
  const arrow = l => l.rate == null || Math.abs(l.rate) <= STEADY ? '' : l.rate > 0 ? ' \u2191' : ' \u2193', trend = l => !l.m && l.m !== 0 || l.rate == null ? 'Not known' : Math.abs(l.rate) <= STEADY ? 'Steady' : (l.rate > 0 ? 'Rising ' : 'Falling ') + Math.abs(l.rate).toFixed(2) + ' m an hour';
  const against = l => l.c === 'gone' ? 'Not known' : l.c === 'none' ? l.m.toFixed(2) + ' m' : Math.abs(l.h) < .005 ? 'At its threshold' : Math.abs(l.h).toFixed(2) + ' m ' + (l.h < 0 ? 'above' : 'below');
  // rain in the 24 hours to the last whole hour. When the newest rain is a little behind, the newest there is, up to three hours old
  const rainEnd = t => { if (D.rain == null) return null; const h = Math.floor(when(t) / 3600) * 3600; return h <= D.rain ? h : h - D.rain <= 3 * 3600 ? D.rain : null; };
  function rain(s, t) { const e = rainEnd(t); if (e == null) return null; const j = s.mm.length - 1 - (D.rain - e) / 3600; if (j < 23) return null; let a = 0; for (let i = j - 23; i <= j; i++) { if (s.mm[i] == null) return null; a += s.mm[i]; } return a; }
  const mm = v => v == null ? 'Not known' : v > 0 && v < 1 ? 'Under 1 mm' : Math.round(v) + ' mm', leads = (k, to) => { while (k != null) { if (k === to) return true; k = S[k].nx; } return false; };

  // ---- the diagram. Lines are drawn once, the figures at every step
  function draw() {
    const big = Math.max(...D.stops.map(s => s.km || 0)) || 1, wide = a => 2.5 + 11 * Math.sqrt(Math.max(0, a) / big), B = Object.fromEntries(D.branches.map(b => [b.id, b])), last = b => S[b.stops[b.stops.length - 1]]; let lines = '', names = '';
    const next = (b, x) => { const k = b.stops.find(k => S[k].x > x); return k || (b.to ? next(B[b.to], b.at) : null); };
    for (const b of [...D.branches].reverse()) {
      const ev = [...b.stops.map(k => ({x: S[k].x, a: S[k].km || 0, set: 1})), ...D.branches.filter(q => q.to === b.id).map(q => ({x: q.at, a: last(q).km || 0}))].sort((p, q) => p.x - q.x); let x = b.x0, a = (S[b.stops[0]].km || 0) * .6;
      const seg = (d, x0) => { lines += `<path data-to="${next(b, x0) || ''}" d="${d}" stroke-width="${wide(a).toFixed(1)}"/>`; };
      for (const v of ev) { seg(`M${x} ${b.y}H${v.x}`, x); x = v.x; a = v.set ? v.a : a + v.a; }
      if (b.to) { const y = B[b.to].y, s = y > b.y ? 1 : -1; seg(`M${x} ${b.y}H${b.at - 22}L${b.at} ${b.y + 22 * s}V${y}`, x); } else { seg(`M${x} ${b.y}H${D.w - 14}`, x); if (D.flows) names += `<text class="rv" x="${D.w - 14}" y="${b.y + 32}" style="text-anchor:end">To ${esc(D.flows.replace(/^The /, 'the '))}</text>`; }
      if (Array.isArray(b.labels)) for (const l of b.labels) names += `<text class="rv" x="${l.k === b.stops[0] ? b.x0 : S[l.k].x - 26}" y="${b.y + 28}">${esc(l.t)}</text>`; else names += `<text class="rv" x="${b.x0}" y="${b.y + 28}">${esc(S[b.stops[0]].r || last(b).r)}</text>`;
    }
    const y = {}; for (const b of D.branches) for (const k of b.stops) y[k] = b.y;
    $('map').innerHTML = `<svg viewBox="0 0 ${D.w} ${D.h}" style="min-width:${Math.round(D.w * .84)}px;max-width:${Math.round(D.w * 1.25)}px" role="group" aria-label="River network">${lines}${names}${D.stops.map(s => `<g class="st" data-nns="${esc(s.k)}" tabindex="0" role="button" aria-pressed="false"><circle class="hit" cx="${s.x}" cy="${y[s.k]}" r="22"/><circle class="ring" cx="${s.x}" cy="${y[s.k]}" r="14"/><circle class="dot" cx="${s.x}" cy="${y[s.k]}" r="8.5"/><text class="nm1" x="${s.x}" y="${y[s.k] - 37}">${esc(s.n)}</text><text class="fg" x="${s.x}" y="${y[s.k] - 19}"></text></g>`).join('')}</svg>`;
    let bars = ''; for (let t = 0; t <= NB; t++) { const n = D.stops.filter(s => ['near', 'sev'].includes(state(s, t).c)).length, h = n / D.stops.length * 36; bars += n ? `<rect x="${t}" y="${39 - h}" width="1.03" height="${h}"/>` : ''; }
    $('bars').innerHTML = `<rect class="b" x="0" y="39" width="${NB + 1}" height="1"/>${bars}<path id="nl_nn_now"/>`;
    let ax = ''; for (let t = 0; t <= NB; t++) { const e = when(t); if (e % 43200 === 0) ax += t > NB * (innerWidth > 900 ? .9 : .7) ? '' : `<span style="left:${t / (NB + 1) * 100}%">${wh(e)}</span>`; } $('ax').innerHTML = ax + '<span style="right:0">' + (fresh() ? 'Now' : 'Newest') + '</span>';
  }
  const unlinked = () => D.limits ? 'No threshold linked' : 'Threshold not read', fresh = () => D.now - D.end <= 4500, river = () => esc(D.river.replace(/^River /, '') || 'river');
  function words() {
    const now = T === NB && fresh(), Q = D.stops.map(s => ({s, l: state(s, T)})), up = Q.filter(q => q.l.c === 'sev').sort((a, b) => a.l.h - b.l.h), can = Q.filter(q => q.l.h != null).sort((a, b) => a.l.h - b.l.h), gone = Q.filter(q => q.l.c === 'gone'), none = Q.filter(q => q.l.c === 'none'), all = D.stops.length, be = (n) => now ? pl(n, 'is', 'are') : pl(n, 'was', 'were');
    const head = now ? '' : `At ${hm(when(T))} on ${dn(when(T))}, `, low = s => head ? head + s[0].toLowerCase() + s.slice(1) : s; let h, p = [];
    if (gone.length === all) h = low('No gauge' + (now ? ' has' : ' had') + ' a recent reading'), p.push('So the state of the river is not known.');
    else if (!can.length) h = D.limits ? 'No gauge can be set against a threshold' : 'The thresholds could not be read', p.push('Levels are shown, but not whether they are high.');
    else if (up.length) { h = low(`${num(up.length)} ${pl(up.length, 'gauge', 'gauges')} in the ${river()} network ${be(up.length)} at or above ${pl(up.length, 'its', 'their')} threshold`); p.push(list(up.slice(0, 3).map(q => esc(q.s.n) + (q.l.h < -.004 ? ' by ' + (-q.l.h).toFixed(2) + ' m' : ' exactly'))) + (up.length > 3 ? `, and ${up.length - 3} more` : '') + '.'); }
    else { h = can.length === all ? low(`No gauge in the ${river()} network ${now ? 'is' : 'was'} above its threshold`) : low(`None of the ${can.length} gauges that can be checked ${now ? 'is' : 'was'} above its threshold`); p.push(`${esc(can[0].s.n)} ${now ? 'is' : 'was'} the closest, ${can[0].l.h.toFixed(2)} m below.`); }
    if (can.length && can.length < all) p.push([gone.length ? `${num(gone.length)} ${pl(gone.length, 'gauge', 'gauges')} ${now ? pl(gone.length, 'has', 'have') : 'had'} no recent reading` : '', none.length ? `${gone.length ? num(none.length).toLowerCase() : num(none.length)} ${pl(none.length, 'has', 'have')} no threshold linked` : ''].filter(Boolean).join(' and ') + '.');
    if (T === NB && !fresh()) p.push(`The newest readings are from ${hm(D.end)} UTC on ${dn(D.end)}, so this is not the river now.`);
    $('h1').innerHTML = h; $('sub').innerHTML = p.join(' ');
  }
  const SW = ['var(--w1)', 'var(--w2)', 'var(--w3)', 'var(--nl-soft)'];
  function feeds() {
    const s = S[sel], up = D.stops.filter(q => q.nx === sel).sort((a, b) => (b.km || 0) - (a.km || 0)), e = rainEnd(T), sum = up.reduce((a, q) => a == null || q.km == null ? null : a + q.km, 0), rest = s.km == null || sum == null ? null : s.km - sum, off = rest != null && rest < -.02 * s.km, l = state(s, T);
    $('wh').textContent = 'What feeds ' + s.f; const own = `${esc(s.r || 'This river')}, level ${l.c === 'gone' ? 'not known' : l.m.toFixed(2) + ' m'}${s.lim == null || l.c === 'gone' ? '' : ', ' + against(l).toLowerCase() + (l.h && Math.abs(l.h) >= .005 ? ' its threshold' : '')}. `;
    $('wp').innerHTML = own + (!up.length ? `It drains ${km(s.km)}, with no gauge above it on this diagram.` : `It drains ${km(s.km)}. ${rest == null ? 'How much of that has a gauge is not known.' : off ? 'The gauges above it are stored as draining more than that, so the shares cannot be given.' : `The ${pl(up.length, 'gauge', num(up.length).toLowerCase() + ' gauges')} directly above ${pl(up.length, 'covers', 'cover')} ${km(sum)}. The other ${km(Math.max(0, rest))}, ${Math.round(Math.max(0, rest) / s.km * 100)}%, joins below ${pl(up.length, 'it', 'them')} and is not measured until here.`}`);
    const ok = up.length && rest != null && !off; $('wb').innerHTML = !ok ? '' : up.map((q, i) => `<div style="flex:${q.km} 1 0;background:${SW[i % 4]}" title="${esc(q.n)}, ${km(q.km)}"></div>`).join('') + (rest > 0 ? `<div style="flex:${rest} 1 0;background:var(--w4)" title="No gauge, ${km(rest)}"></div>` : '');
    $('wt').innerHTML = `<thead><tr><th scope="col">${up.length ? 'Source' : 'Gauge'}</th><th scope="col" class="n">Land drained</th><th scope="col" class="n">Rain, 24 hours</th><th scope="col">Level</th></tr></thead><tbody>` + (up.length ? up : [s]).map((q, i) => `<tr><th scope="row">${ok ? `<i style="background:${SW[i % 4]}"></i>` : ''}${up.length ? `<button type="button" class="lk" data-nns="${esc(q.k)}">${esc(q.n)}</button>` : esc(q.n)}${q.r && q.r !== s.r ? ', ' + esc(q.r) : ''}</th><td class="n">${km(q.km)}</td><td class="n">${mm(rain(q, T))}</td><td>${against(state(q, T))}</td></tr>`).join('') + (ok && rest > 0 ? `<tr><th scope="row"><i style="background:var(--w4)"></i>No gauge</th><td class="n">${km(rest)}</td><td class="n">Not worked out</td><td>No gauge</td></tr>` : '') + '</tbody>';
    $('wn').textContent = (e == null ? 'The rain for this time is not known. ' : `Rain is the average over all the land above the gauge, in the 24 hours to ${hm(e)} UTC on ${dn(e)}. `) + (s.q === 'doubtful' ? `The land drained by ${s.n} is doubtful: ${s.why}. ` : '') + up.filter(q => q.q === 'doubtful').map(q => `The land drained by ${q.n} is doubtful. `).join('');
    $('go').innerHTML = s.page ? '<button type="button" id="nl_nn_open">Open it on River gauges</button>' : '';
  }
  function charts() {
    const b = D.branches[0]; $('ch').innerHTML = b.stops.map(k => {
      const s = S[k], v = s.v.slice(D.lead), ok = v.filter(x => x != null); if (!ok.length) return `<div class="c"><div><b>${esc(s.n)}</b><span>No readings</span></div><div></div></div>`; let lo = Math.min(...ok), hi = Math.max(...ok), flat = hi - lo < .1; const pad = Math.max(0, .4 - (hi - lo)), y = x => 50 - (x - lo + pad / 2) / (hi - lo + pad || 1) * 44; let d = '', gap = 9;
      v.forEach((x, i) => { if (x == null) { gap++; return; } d += (gap > 4 ? 'M' : 'L') + i + ' ' + y(x).toFixed(1); gap = 0; }); const p = v.lastIndexOf(hi), end = v.reduce((a, x, i) => x == null ? a : i, 0);
      return `<div class="c"><div><b>${esc(s.n)}</b><span>${flat ? 'Little change, ' + hi.toFixed(2) + ' m' : `${hi.toFixed(2)} m, ${p === end ? 'at its highest now' : wh(when(p))}`}</span></div><div class="p"><svg viewBox="0 0 ${NB} 54" preserveAspectRatio="none" role="img" aria-label="${esc(s.n)}: ${lo.toFixed(2)} to ${hi.toFixed(2)} metres${flat ? '' : ', highest at ' + wh(when(p)) + ' UTC'}"><path d="${d}"/><path class="t" data-nnt="1"/></svg>${flat ? '' : `<i style="left:${p / NB * 100}%;top:${y(hi)}px"></i>`}</div></div>`;
    }).join('') + `<div class="cx"><span>${wh(when(0))}</span><span>${wh(when(NB / 2))}</span><span>${wh(when(NB))} UTC</span></div>`;
  }
  function table() {
    const e = rainEnd(T); $('tt').textContent = `At ${hm(when(T))} UTC on ${dn(when(T))}.` + (e == null ? ' The rain is not known.' : ` Rain in the 24 hours to ${hm(e)}.`);
    $('tb').innerHTML = '<thead><tr><th scope="col">Gauge</th><th scope="col">River</th><th scope="col">Leads to</th><th scope="col" class="n">Level</th><th scope="col">Against its threshold</th><th scope="col">Over 3 hours</th><th scope="col" class="n">Rain</th><th scope="col" class="n">Land drained</th></tr></thead><tbody>' + D.stops.map(s => { const l = state(s, T); return `<tr><th scope="row"><button type="button" class="lk" data-nns="${esc(s.k)}">${esc(s.f)}</button></th><td>${esc(s.r)}</td><td>${s.nx ? esc(S[s.nx].n) : esc(D.flows || 'No gauge below')}</td><td class="n">${l.c === 'gone' ? 'Not known' : l.m.toFixed(2) + ' m'}</td><td${l.c === 'sev' ? ' class="t-sev"' : ''}>${l.c === 'none' ? unlinked() : against(l)}</td><td>${trend(l)}</td><td class="n">${mm(rain(s, T))}</td><td class="n">${km(s.km)}${s.q === 'doubtful' ? ', doubtful' : ''}</td></tr>`; }).join('') + '</tbody>';
  }
  function set() {
    if (!D || D.end == null) return; const m = $('map'); m.classList.toggle('rain', fig === 'rain');
    m.querySelectorAll('.st').forEach(g => { const s = S[g.getAttribute('data-nns')], l = state(s, T); g.setAttribute('class', 'st ' + l.c); g.setAttribute('aria-pressed', s.k === sel); g.querySelector('.fg').textContent = fig === 'rain' ? mm(rain(s, T)) : against(l) + (l.c === 'gone' ? '' : arrow(l)); if (!playing) g.setAttribute('aria-label', `${s.n}${s.r ? ', ' + s.r : ''}. ${l.c === 'none' ? 'Level ' + against(l) + ', ' + unlinked().toLowerCase() : l.c === 'gone' ? 'Level not known' : against(l) + (Math.abs(l.h) < .005 ? '' : ' its threshold')}. ${trend(l)}. Rain in 24 hours: ${mm(rain(s, T))}`); });
    m.querySelectorAll('path').forEach(p => { const k = p.getAttribute('data-to'); p.classList.toggle('up', k ? leads(k, sel) : S[sel].nx == null); });
    const e = when(T); $('t').value = T; $('t').setAttribute('aria-valuetext', dn(e) + ' ' + hm(e) + ' UTC'); $('clock').innerHTML = hm(e) + '<span>' + dn(e) + ', UTC</span>'; $('now').setAttribute('d', `M${T + .5} 0V40`); document.querySelectorAll('[data-nnt]').forEach(p => p.setAttribute('d', `M${T} 0V54`)); words(); if (!playing) { feeds(); table(); }
  }
  function stop() { clearInterval(playing); playing = 0; $('play').textContent = 'Play the last 48 hours'; set(); }
  function play() { if (playing) return stop(); if (T >= NB) T = 0; $('play').textContent = 'Pause'; playing = setInterval(() => { T = Math.min(NB, T + 2); if (T >= NB) stop(); else set(); }, 160); set(); }
  // the rivers to choose from. Hidden while there is only one
  function rivers(d) {
    const p = $('pick'), n = d.nets || []; $('pk').hidden = n.length < 2; p.innerHTML = n.map(x => `<option value="${esc(x.id)}">${esc(x.name)}</option>`).join(''); p.value = d.net;
    const of = d.stops && d.stops.length && d.traced > d.stops.length; $('of').hidden = !of; $('of').textContent = of ? `${d.stops.length} of the ${d.traced} gauges traced on this river are drawn. Of gauges close together one is drawn, and then those that drain the most land.` : '';
  }
  function over(d) {
    rivers(d);
    const box = document.querySelector('#nl_r_net'), idle = (a, b, bad) => { D = null; box.classList.add('idle'); $('h1').textContent = a; $('sub').textContent = b; $('bad').hidden = !bad; $('bad').innerHTML = (bad || []).map(x => `<li>${esc(x)}</li>`).join(''); }; const keep = D && T < NB ? when(T) : null; if (playing) stop();
    if (!d.read) return idle('The river network could not be read', 'This page needs the table that notebook 46 builds. If it has been run, the warehouse may be out of reach.'); if (d.bad) return idle('The stored network does not match this diagram', 'Notebook 46 now links some gauges differently, so nothing is drawn. The diagram or the links need checking.', d.bad); if (!d.stops.length) return idle('No river network yet', 'Notebook 46 has not stored any gauges.');
    if (d.end == null) return idle(d.levels ? 'No gauge on this river has sent a level in the last two days' : 'The river levels could not be read', 'So the state of the river is not known.');
    $('bad').hidden = true; box.classList.remove('idle'); D = d; NB = d.back; S = Object.fromEntries(d.stops.map(s => [s.k, s])); if (!sel || !S[sel]) sel = d.stops.find(s => s.nx == null).k; T = keep == null ? NB : Math.max(0, Math.min(NB, Math.round(NB - (D.end - keep) / 900)));
    const f = document.activeElement, was = f && f.getAttribute && $('map').contains(f) ? f.getAttribute('data-nns') : null; draw(); charts(); set(); if (was) { const g = $('map').querySelector(`[data-nns="${was}"]`); if (g) g.focus({preventScroll: true}); }
  }
  function choose(k, from) { if (!S[k]) return; sel = k; if (playing) stop(); else set(); if (from && !$('map').contains(from)) { const w = $('wh'); if (from.closest('#nl_nn_wt')) { w.tabIndex = -1; w.focus({preventScroll: true}); } else w.scrollIntoView({block: 'center'}); } }
  document.addEventListener('nl:view', e => { shown = e.detail === 'net'; if (!shown && playing) stop(); });
  document.addEventListener('DOMContentLoaded', () => {
    if (!$('t')) return; $('pick').onchange = e => { if (playing) stop(); D = null; document.querySelector('#nl_r_net').classList.add('idle'); $('h1').textContent = 'Reading the ' + e.target.selectedOptions[0].textContent; $('sub').textContent = ''; $('bad').hidden = $('of').hidden = true; if (window.Shiny) Shiny.setInputValue('nl_nn_pick', e.target.value); }; $('t').oninput = e => { if (playing) stop(); T = +e.target.value; set(); }; $('play').onclick = play;
    document.addEventListener('click', e => { if (!e.target.closest) return; const k = e.target.closest('[data-nns]'), f = e.target.closest('[data-nnf]'); if (k) choose(k.getAttribute('data-nns'), k); if (f) { fig = f.getAttribute('data-nnf'); document.querySelectorAll('[data-nnf]').forEach(q => q.setAttribute('aria-pressed', q === f)); set(); } if (e.target.closest('#nl_nn_open') && window.Shiny) Shiny.setInputValue('nl_nn', 'open|' + S[sel].u, {priority: 'event'}); });
    $('map').addEventListener('keydown', e => { const g = e.target.closest('.st'); if (g && (e.key === 'Enter' || e.key === ' ')) { e.preventDefault(); choose(g.getAttribute('data-nns'), g); } });
    if (window.jQuery) jQuery(document).on('shiny:value', e => { if (e.name !== 'nl_nn_feed') return; e.preventDefault(); if (e.value) over(JSON.parse(e.value)); });
  });
})();
)---"

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `nl` is what nl_rain_server() was given, and `show` opens one gauge on River gauges. Nothing is read until the page is open.
nl_net_server <- function(input, output, session, nl, here, json, show) {
  open  <- function() { here(); req(identical(input$nl_rr_view, "net"), cancelOutput = TRUE) }
  nets <- reactive({ nl$app$data_version(); nl_net_stored(nl$tbl(fetch_river_diagrams())) })
  board <- reactive({ b <- nl$board(); if (is.null(b)) character() else unique(as.character(as.data.frame(b)$measure_uri)) })
  output$nl_nn_feed <- renderText({
    open(); invalidateLater(120000, session); nl$app$data_version(); last <- floor(as.numeric(nl_utc()) / 900)
    all <- nets(); pick <- as.character(input$nl_nn_pick %||% "eden")[1L]; if (!(pick %in% names(all))) pick <- "eden"; net <- all[[pick]]; codes <- nl_net_codes(net)
    json <- local({ j <- json; function(x) j(c(x, list(net = pick, nets = lapply(names(all), function(k) list(id = k, name = nl$strip(all[[k]]$name)))))) })
    d <- nl$tbl(fetch_network_gauges()); if (is.null(d) || nrow(d) == 0L) return(json(nl_net_feed(net, d, NULL, 0, NULL, NULL)))
    lev <- nl$tbl(fetch_network_levels(codes, last)); uri <- if (is.null(lev)) character() else stats::na.omit(as.character(lev$measure_uri)[nl_net_measures(lev, codes)]); thr <- if (length(uri) == 0L) NULL else nl$tbl(fetch_fw_thresholds(uri))
    json(nl_net_feed(net, d, lev, last - NET_STEPS_BACK, thr, nl$tbl(fetch_catchment_rain()), board(), strip = nl$strip))
  })
  observeEvent(input$nl_nn, { u <- sub("^open\\|", "", input$nl_nn); if (startsWith(input$nl_nn, "open|") && u %in% board()) show(u) })
  outputOptions(output, "nl_nn_feed", suspendWhenHidden = FALSE)
}
