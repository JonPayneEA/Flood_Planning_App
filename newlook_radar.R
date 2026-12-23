# =============================================================================
# newlook_radar.R -- The radar on Raining now in the new look: the pictures, and the cells and clusters of intense rain that notebook job 45 finds in them.
#
# In order: the plain functions that shape the feeds (tested on their own), the parts of the page, its styles, its script, then nl_radar_server(), which nl_rain_server() calls.
# The script is part of nl_rain_js(): it shares that map, its clock and its gauges.
#
# What the radar cannot say, the page must not: it shows intense rain and not its cause, it reads too high in hail, and nothing here is a forecast. A picture that is missing or
# late is said to be so. When the radar cannot be read the map shows the gauges alone, as it did before there was a radar.
# =============================================================================

NL_RADAR_BACK  <- 6                    # hours of radar the page can play back
NL_RADAR_STALE <- 60                   # minutes after which the newest picture is not "now"
NL_RADAR_CHUNK <- 8L                   # pictures sent at a time, so that one visitor pressing play does not hold up the others

# ---- Figures -----------------------------------------------------------------------------------------------------------------------------

# What the browser needs to know about the pictures there are. `ix` is fetch_radar_index() (NULL when not read). Times are seconds since 1970.
nl_radar_feed <- function(ix, now = nl_utc()) {
  if (is.null(ix)) return(list(read = FALSE)); ix <- as.data.frame(ix); ix <- ix[!is.na(ix$t) & !duplicated(ix$t), , drop = FALSE]
  if (nrow(ix) == 0L) return(list(read = TRUE, end = NA)); ix <- ix[order(ix$t), , drop = FALSE]; end <- max(ix$t); now <- as.numeric(now)
  list(read = TRUE, end = end, old = as.integer(now - end > NL_RADAR_STALE * 60), times = data.frame(t = ix$t, n = as.integer(ix$n_cells), k = as.integer(ix$n_clusters), wet = round(as.numeric(ix$wet_share), 4), gone = round(as.numeric(ix$no_data_share), 3)))
}
# The pictures to send next, newest first: only the newest until somebody asks for the rest.
nl_radar_next <- function(times, sent, all = FALSE, n = NL_RADAR_CHUNK) { times <- sort(times, decreasing = TRUE); if (!all) times <- utils::head(times, 1L); utils::head(times[!(times %in% sent)], n) }

# One message: the pictures at `times`, each with its clusters, most rain on one spot first. The lists job 45 stored as JSON go on as text, for the browser to read.
nl_radar_message <- function(times, pictures, clusters) {
  p <- as.data.frame(pictures); k <- as.data.frame(clusters); num <- function(v, d = 1L) { v <- as.numeric(v); ifelse(is.na(v), NA_real_, round(v, d)) }; txt <- function(v) { v <- as.character(v); ifelse(is.na(v), "", v) }
  lapply(times[times %in% p$t], function(t) {
    q <- k[k$t %in% t, , drop = FALSE]; q <- q[order(-as.numeric(q$spot_mm_3h)), , drop = FALSE]
    list(t = t, p = as.character(p$picture[match(t, p$t)]), o = if (nrow(q) == 0L) list() else data.frame(i = txt(q$cluster_id), kind = txt(q$pattern), c = txt(q$cells), h = txt(q$outline), tr = txt(q$track), fs = num(q$first_seen, 0L), sp = num(q$speed_kmh), dr = txt(q$heading),
      a = num(q$intense_km2), ch = num(q$area_ratio_30min, 2L), mx = num(q$peak_mm_h), x = num(q$spot_x), y = num(q$spot_y), m3 = num(q$spot_mm_3h), hits = num(q$spot_hits_3h), runs = num(q$spot_spells_3h), pics = num(q$pictures_3h), near = txt(q$near_town), nd = num(q$near_town_km), stringsAsFactors = FALSE))
  })
}
# What lies under the clusters of one picture, and the rain on each one's wettest spot. `level` is the alert or warning in force now (1 severe, 2 warning, 3 alert), 0 for none; NULL
# `inforce` is not known, and is said to be. `live` is FALSE for a picture that is not from now, when what is in force now has no bearing on it.
nl_radar_detail <- function(t, spots, areas, inforce, live, strip = identity) {
  a <- if (is.null(areas)) NULL else as.data.frame(areas); f <- if (is.null(inforce)) NULL else as.data.frame(inforce)
  lev <- if (is.null(a) || is.null(f) || !live) rep(0L, NROW(a)) else { f <- f[f$severity_level %in% 1:3, , drop = FALSE]; f <- f[order(f$severity_level), , drop = FALSE]; l <- as.integer(f$severity_level)[match(as.character(a$code), as.character(f$flood_area_id))]; ifelse(is.na(l), 0L, l) }
  list(t = t, spots = if (is.null(spots)) NULL else { s <- as.data.frame(spots); data.frame(i = as.character(s$cluster_id), l = as.character(s$spot_rates), stringsAsFactors = FALSE) }, read = !is.null(a), known = !live || !is.null(f),
       areas = if (is.null(a) || nrow(a) == 0L) list() else data.frame(i = as.character(a$cluster_id), code = as.character(a$code), name = strip(as.character(a$name)), alert = as.integer(a$kind == "flood_alert"), mm = round(as.numeric(a$max_mm_3h), 1), lev = lev, stringsAsFactors = FALSE))
}

# ---- The parts of the page ---------------------------------------------------------------------------------------------------------------

nl_radar_controls <- function() {
  seg <- function(attr, v, label, on = FALSE) { b <- tags$button(type = "button", `aria-pressed` = if (on) "true" else "false", label); b$attribs[[attr]] <- v; b }
  tagList(
    tags$div(class = "sg", role = "group", `aria-label` = "Show on the map", seg("data-layer", "both", "Both"), seg("data-layer", "radar", "Radar"), seg("data-layer", "gauge", "Gauges", TRUE)),
    tags$p(id = "nl_r_rnote", role = "status", "Reading the radar"),
    tags$div(class = "onr", hidden = NA,
      tags$div(class = "sg", role = "group", `aria-label` = "Rain over", seg("data-tot", "0", "Rate", TRUE), seg("data-tot", "4", "1 h"), seg("data-tot", "12", "3 h")),
      tags$div(class = "ramp", tags$b(id = "nl_r_unit"), tags$canvas(id = "nl_r_rc", width = "256", height = "1", `aria-hidden` = "true"), tags$div(id = "nl_r_rl")),
      tags$label(class = "tk", tags$input(type = "checkbox", id = "nl_r_cells", checked = NA), "Intense rain"),
      tags$div(class = "ky", tags$span(tags$i(class = "ring staying"), "Staying put"), tags$span(tags$i(class = "ring repeating"), "Passing over again"), tags$span(tags$i(class = "ring moving"), "Moving through"), tags$span(class = "ong", tags$i(class = "g1"), "Rain gauge, in the same colours"))))
}
nl_radar_section <- function() tags$div(id = "nl_r_intense", hidden = NA,
  tags$div(class = "nl-r-pad two", tags$div(tags$h1(id = "nl_r_dh"), tags$p(class = "nl-lede", id = "nl_r_dl"), tags$div(id = "nl_r_fx"), tags$p(id = "nl_r_gc")),
    tags$div(tags$h2("Rain on the wettest spot, mm an hour"), tags$div(id = "nl_r_sp"), tags$p(class = "nl-soft", "Orange bars are intense, 10 mm an hour or more. The line adds up the last 3 hours."), tags$h2("Target areas beneath it"), tags$div(id = "nl_r_ta"))),
  tags$div(class = "nl-r-pad all", tags$h2(id = "nl_r_ah"), tags$div(class = "nl-scroll", tags$table(id = "nl_r_all"))))
nl_radar_note <- function() tags$p(class = "nl-note", id = "nl_r_rfoot", hidden = NA, style = "margin-top:14px;max-width:56em",
  "An intense cell is at least 4 km\u00b2 of radar with 10 mm an hour or more, and three times heavier than the rain around it. Cells within 15 km of each other count as one cluster. These limits have not yet been tested against known floods. Radar shows intense rain, not its cause, so not every cell is a thunderstorm. In totals, rates over 100 mm an hour count as 100, because hail makes radar read too high. Arrows show where the rain has been heading, not where it will go. Pictures are 15 minutes apart, so short bursts can be missed. All times are UTC. Radar: contains Met Office data, British Crown copyright, ",
  tags$a(href = "https://creativecommons.org/licenses/by-sa/4.0/", target = "_blank", rel = "noopener", "CC BY-SA 4.0", .noWS = "after"), ".")

nl_radar_css <- function() r"---(
.nl-r-hero .side { position: absolute; z-index: 2; right: 32px; top: 18px; width: 264px; background: #04101FD9; padding: 12px 16px; display: grid; gap: 12px; } .nl-r .side :is(.look, .key) { position: static; width: auto; order: 0; }
.nl-r .sg { display: flex; border: 2px solid #FFFFFF; background: #071C36; } .nl-r .sg button { flex: 1; border: 0; background: none; color: #FFFFFF; min-height: 42px; padding: 0 4px; font-size: 15px; } .nl-r .sg button[aria-pressed="true"] { background: #FFFFFF; color: #0B2545; font-weight: 700; } .nl-r .sg button:disabled { color: #8296AE; cursor: default; }
.nl.nl-r #nl_r_rnote { font-size: 14px; line-height: 1.35; margin: 0; color: #FFE08A; } .nl.nl-r #nl_r_rnote:empty { display: none; } .nl-r .onr { display: grid; gap: 12px; }
.nl-r .ramp b { font-size: 14px; font-weight: 600; } .nl-r .ramp canvas { display: block; width: 100%; height: 14px; margin: 6px 0 4px; } #nl_r_rl { display: flex; justify-content: space-between; font-size: 13px; color: #D5E2F0; }
.nl.nl-r .tk { display: flex; gap: 8px; align-items: center; color: #FFFFFF; font-size: 16px; font-weight: 400; margin: 0; min-height: 28px; } .nl-r .tk input { width: 19px; height: 19px; margin: 0; } .nl-r .ky { display: grid; gap: 5px; font-size: 14px; color: #D5E2F0; } .nl-r .ky span { display: grid; grid-template-columns: 24px auto; align-items: center; }
.nl-r .ring { display: inline-block; width: 16px; height: 16px; border-radius: 50%; border: 3px solid #FFFFFF; vertical-align: -3px; } .nl-r .ring.staying { border-color: #FF4FA0; background: #FF4FA055; } .nl-r .ring.repeating { border-color: #FFD400; } .nl-r .ky .g1 { width: 11px; height: 11px; border-radius: 50%; background: #4FD2F5; border: 2px solid #04101F; box-shadow: 0 0 0 1.5px #FFFFFF; margin-left: 2px; }
.nl-r-pad .ring { margin-right: 6px; } .nl-r-pad .ring.moving { border-color: var(--nl-zero); } .nl-r-pad .ring.repeating { border-color: #D9A800; } .nl-r-pad .ring.staying { border-color: #D81B73; }
.nl-r .top5 button.rc { grid-template-columns: 26px minmax(0, 1fr) auto; } .nl-r .top5 .rc .ring { grid-column: 1; grid-row: 1 / 3; align-self: center; } .nl-r .top5 .rc > span, .nl-r .top5 .rc small { grid-column: 2; } .nl-r .top5 .rc b { grid-column: 3; text-align: right; } .nl-r .top5 .rc b span { display: block; } .nl-r .top5 button[aria-current="true"] { background: #FFFFFF26; }
.nl-r-pad.two { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: 56px; } .nl.nl-r .two h1 { font-size: 40px; line-height: 1.08; } .nl.nl-r .two .nl-lede { margin: 10px 0 20px; } .nl.nl-r .two h2 { font-size: 22px; margin: 22px 0 8px; } .nl.nl-r .two h2:first-child { margin-top: 10px; } .nl-r-pad.all { padding-top: 0; padding-bottom: 0; }
#nl_r_fx { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 0 20px; border-top: 2px solid var(--nl-ink); margin-bottom: 18px; } #nl_r_fx div { padding: 11px 0; border-bottom: 1px solid var(--nl-rule); } #nl_r_fx span { display: block; font-size: 14px; color: var(--nl-soft); } #nl_r_fx b { font-size: 20px; } .nl.nl-r #nl_r_gc { background: var(--nl-tint); padding: 14px 16px; margin: 0; }
#nl_r_sp svg { width: 100%; height: auto; display: block; } .nl.nl-r #nl_r_sp text { font-size: 14px; fill: var(--nl-soft); } .nl.nl-r #nl_r_sp .ink { fill: var(--nl-ink); font-weight: 700; font-size: 16px; } #nl_r_sp .grid { stroke: var(--nl-rule); } #nl_r_sp .base, #nl_r_sp .tot { stroke: var(--nl-ink); fill: none; } #nl_r_sp .tot { stroke-width: 2.5; } #nl_r_sp .hv { fill: #C2570C; } #nl_r_sp .lt { fill: #5FA8CB; }
#nl_r_ta ul { list-style: none; margin: 0; padding: 0; } #nl_r_ta li { display: flex; justify-content: space-between; gap: 16px; border-bottom: 1px solid var(--nl-rule); padding: 8px 0; } #nl_r_ta small { display: block; font-size: 14px; color: var(--nl-soft); } #nl_r_ta small.on { color: var(--nl-ink); font-weight: 700; } #nl_r_ta li > span:last-child { white-space: nowrap; font-variant-numeric: tabular-nums; }
#nl_r_all td { white-space: nowrap; }
@media (max-width: 900px) { .nl-r-hero .side { position: static; width: auto; background: none; padding: 0; order: 3; margin-bottom: 8px; } .nl-r .side :is(.look, .key) { margin-top: 0; order: 0; } .nl-r-pad.two { grid-template-columns: minmax(0, 1fr); gap: 20px; } .nl.nl-r .two h1 { font-size: 32px; } #nl_r_fx { grid-template-columns: 1fr 1fr; } .nl.nl-r #nl_r_sp text { font-size: 22px; } .nl.nl-r #nl_r_sp .ink { font-size: 24px; } }
)---"

# The script, set into nl_rain_js() after the map's own functions. rad is the feed, R the pictures read so far by time, sc the cluster chosen.
nl_radar_js <- function() r"---(
  // ---- the radar: rates on a 1 km grid, 980 by 820 km, its top left corner 150 km west and 760 km north of the National Grid's origin
  const GW = 980, GH = 820, RX = -150, RY = 760, DV = Float32Array.from({length: 256}, (_, q) => q && q < 255 ? .1 * 2 ** ((q - 1) / 4) : 0), KC = {staying: '#FF4FA0', repeating: '#FFD400', moving: '#FFFFFF'}, KN = {staying: 'Staying put', repeating: 'Passing over again', moving: 'Moving through'};
  const ST = [[0, 18, 58, 110, 0], [.03, 28, 86, 160, 150], [.22, 38, 130, 220, 205], [.45, 79, 210, 245, 230], [.62, 236, 252, 255, 245], [.76, 255, 222, 74, 250], [.88, 255, 128, 42, 255], [1, 255, 48, 96, 255]], TOP = {0: 100, 4: 64, 12: 64};
  const rgba = u => { for (let i = 1; i < ST.length; i++) if (u <= ST[i][0]) { const a = ST[i - 1], b = ST[i], f = (u - a[0]) / (b[0] - a[0]); return [1, 2, 3, 4].map(j => a[j] + (b[j] - a[j]) * f); } return ST[ST.length - 1].slice(1); }, LUT = Array.from({length: 512}, (_, i) => rgba(i / 511));
  const ramp = v => v <= .1 ? 0 : Math.min(1, Math.log2(v / .1) / Math.log2(TOP[tot] / .1)), css = v => `rgb(${rgba(Math.max(.06, ramp(v))).slice(0, 3).map(Math.round)})`;
  let failed = false, rad = null, layer = 'gauge', liked = 'both', tot = 0, cells = true, sc = null, asked = false, waiting = false, DET = {}, detT = 0, proj = new Map(), src = null, sx, im, ED, foot = '';
  const R = new Map(), isR = () => layer !== 'gauge', rT = t => rad.end - (N - 1 - t) * 900, pic = t => R.get(rT(t)), has = t => rad.at.get(rT(t)), clusters = t => { const p = pic(t); return p ? p.o : []; }, LOW = () => isR() ? N - 1 - 24 : 0;
  const span = t => Array.from({length: Math.max(1, tot)}, (_, i) => t - i), lacks = t => span(t).filter(q => !has(q)).length, loading = t => span(t).some(q => has(q) && !pic(q));
  const town = (o, cap) => !o.near ? (cap ? 'Spot with no town near' : 'a spot with no town near') : o.nd != null && o.nd > 6 ? Math.round(o.nd) + ' km from ' + o.near : o.near, atTown = o => !o.near ? 'in a spot with no town near' : o.nd != null && o.nd > 6 ? town(o) : 'near ' + o.near, mmh = v => v >= 100 ? 'Over 100' : String(Math.round(v));
  const date = s => new Date(s * 1000).toLocaleDateString('en-GB', {day: 'numeric', month: 'long', year: 'numeric', timeZone: 'UTC'}), hm = s => new Date(s * 1000).toISOString().slice(11, 16);
  const json = (s, d) => { try { return JSON.parse(s) || d; } catch (e) { return d; } };

  function loadRadar(d) {
    const had = rad, was = T, end0 = rad && rad.end; rad = d.read && d.end != null ? {...d, at: new Map(d.times.map(q => [q.t, q]))} : null; const n = $('#nl_r_rnote');
    foot = !d.read ? 'The radar could not be read, so the map shows the rain gauges alone.' : !rad ? 'No radar picture is stored, so the map shows the rain gauges alone.' : d.old ? 'The newest radar picture is from ' + date(d.end) + ' at ' + hm(d.end) + ' UTC.' : ''; n.textContent = foot;
    document.querySelectorAll('[data-layer]').forEach(b => { b.disabled = !rad && b.getAttribute('data-layer') !== 'gauge'; }); if (rad) for (const t of [...R.keys()]) if (!rad.at.has(t)) R.delete(t);
    proj.clear(); const to = !rad ? 'gauge' : had ? layer : d.old && gaugeOK() ? 'gauge' : liked; if (to !== layer) setLayer(to, true); else if (isR()) { bars(); if (!playing) setT(was < N - 1 && end0 ? Math.max(LOW(), was - Math.round((rad.end - end0) / 900)) : N - 1); }
  }
  async function loadPictures(m) {
    if (m.fail) { failed = true; asked = false; if (waiting) stop(); $('#nl_r_rnote').textContent = 'Some radar pictures could not be read. The page will try again.'; if (isR() && !playing) setT(T); return; }
    if (failed) { failed = false; $('#nl_r_rnote').textContent = foot; }
    for (const p of [].concat(m.pictures || [])) {
      try {
        const i = new Image(); i.src = 'data:image/png;base64,' + p.p; await i.decode(); const e = document.createElement('canvas'); e.width = GW; e.height = GH; const g = e.getContext('2d', {willReadFrequently: true}); g.drawImage(i, 0, 0); const px = g.getImageData(0, 0, GW, GH).data, u = new Uint8Array(GW * GH); for (let j = 0; j < u.length; j++) u[j] = px[j * 4];
        R.set(p.t, {u, o: [].concat(p.o || []).map(o => ({...o, kind: KN[o.kind] ? o.kind : 'moving', c: json(o.c, []), h: json(o.h, []), tr: json(o.tr, [])}))});
      } catch (e) { R.set(p.t, {u: new Uint8Array(GW * GH).fill(255), o: []}); }
    }
    if (!rad) return; proj.clear(); dirty = true; if (waiting && [...rad.at.keys()].every(t => R.has(t))) { waiting = false; start(); } else if (isR() && !playing) setT(T);
  }
  const want = () => { if (!asked && !failed) { asked = true; tell('radar|all'); } };

  // the rate at one picture, or the total over the quarters to it, as a function of the cell
  const acc = new Float32Array(GW * GH);
  function field(t) { if (!tot) { const p = pic(t); return p ? j => DV[p.u[j]] : () => 0; } acc.fill(0); for (const q of span(t)) { const p = pic(q); if (p) for (let j = 0, u = p.u; j < acc.length; j++) if (u[j]) acc[j] += Math.min(100, DV[u[j]]) * .25; } return j => acc[j]; }
  function flat(t) {
    if (proj.has(t)) return proj.get(t);
    if (!src) { src = document.createElement('canvas'); src.width = GW; src.height = GH; sx = src.getContext('2d'); im = sx.createImageData(GW, GH); ED = new Float32Array(GW * GH); const e = a => Math.max(0, Math.min(1, a / 75)); for (let y = 0; y < GH; y++) for (let x = 0; x < GW; x++) ED[y * GW + x] = e(y) * e(GH - 1 - y) * e(x) * e(GW - 1 - x); }
    const v = field(t), d = im.data, s = 511 / Math.log2(TOP[tot] / .1); for (let j = 0; j < GW * GH; j++) { const q = v(j), o = j * 4; if (q <= .1) { d[o + 3] = 0; continue; } const C = LUT[Math.min(511, Math.log2(q / .1) * s + 16 | 0)]; d[o] = C[0]; d[o + 1] = C[1]; d[o + 2] = C[2]; d[o + 3] = C[3] * ED[j]; } sx.putImageData(im, 0, 0);
    const r = devicePixelRatio > 1 && !small() ? 1.25 : 1, e = document.createElement('canvas'); e.width = W * r; e.height = H * r; const g = e.getContext('2d'); g.imageSmoothingEnabled = true;
    for (let y = 0; y < GH; y++) { const n = RY - y, [a, b] = pr(RX, n), [a2] = pr(RX + GW, n), [, b2] = pr(RX, n - 1), u0 = Math.round(b * r), u1 = Math.round(b2 * r); if (u1 < 0 || b > H + 2 || u1 <= u0) continue; g.drawImage(src, 0, y, GW, 1, a * r, u0, (a2 - a) * r, u1 - u0); }
    proj.set(t, e); if (proj.size > 4) proj.delete(proj.keys().next().value); return e;
  }
  function paintRadar(s) {
    const d = dpr(); c.setTransform(1, 0, 0, 1, 0, 0); c.clearRect(0, 0, cv.width, cv.height); if (base) c.drawImage(base, 0, 0); c.setTransform(d, 0, 0, d, 0, 0); const T0 = playing ? Math.min(N - 1, Math.floor(Tf)) : T;
    if (tot ? !loading(T0) : pic(T0)) { const f = playing && !still && !tot ? Tf - T0 : 0, L = [[flat(T0), 1 - f * .999]]; if (f > .02 && T0 < N - 1 && pic(T0 + 1)) L.push([flat(T0 + 1), f]); const put = m => L.forEach(([e, a]) => { c.globalAlpha = a * m; c.drawImage(e, 0, 0, W, H); }); put(.42); c.save(); trace(c, P.E, 0); c.clip(); put(.95); c.restore(); c.globalAlpha = 1; }
    trace(c, P.E, 0); c.strokeStyle = '#CFE4FA'; c.lineWidth = 1.2; c.stroke(); trace(c, [...P.S, ...P.W], 0); c.strokeStyle = '#4A6B8F'; c.lineWidth = .8; c.stroke();
    if (layer === 'both' && gaugeOK()) { const z = Math.min(2.4, view.s ** .6) * (small() ? .7 : 1), t = lastQ(T0); for (const g of G) { if (g.x == null || g.s) continue; const [x, y] = pr(g.x, g.n); if (x < -20 || y < -20 || x > W + 20 || y > H + 60) continue; const q = tot ? sum(g, t, tot) : null, a = tot ? (q.miss ? null : q.mm) : at(g, t), v = a == null ? null : tot ? a : a * 4; c.beginPath();
      if (v == null) { c.arc(x, y, 2.6 * z, 0, 7); c.strokeStyle = '#A9BDD3'; c.lineWidth = 1; c.stroke(); } else if (v <= .1) { c.arc(x, y, .9 * z, 0, 7); c.fillStyle = '#7F97B3'; c.fill(); } else { c.arc(x, y, (1.9 + ramp(v) * 2.4) * z, 0, 7); c.fillStyle = css(v); c.strokeStyle = '#04101F'; c.lineWidth = 1.6; c.stroke(); c.fill(); } } }
    labels(c); if (cells) rings(s, T0);
    if (sel && sel.x != null) { const [x, y] = pr(sel.x, sel.n); c.strokeStyle = '#FFD400'; c.lineWidth = 2.5; c.beginPath(); c.ellipse(x, y, 13, 10, 0, 0, 7); c.stroke(); }
  }
  function rings(s, t) {
    const O = clusters(t), zz = view.s > 2, kc = Math.min(H / 690, W / 600) * view.s; [...O].reverse().forEach((o, ri) => {
      const r = O.length - 1 - ri, on = o.i === sc, big = on || r < 5 || o.c.length > 2, C = KC[o.kind], line = (w, a, b) => { c.strokeStyle = a; c.lineWidth = w + 3.2; c.stroke(); c.strokeStyle = C; c.lineWidth = w; c.stroke(); }; if (sc != null && zz && !on && !big) c.globalAlpha = .5; c.lineJoin = c.lineCap = 'round';
      if (big && o.tr.length > 1) { c.beginPath(); o.tr.forEach((q, i) => { const [a, b] = pr(q[1], q[2]); i ? c.lineTo(a, b) : c.moveTo(a, b); }); c.setLineDash([2, 6]); line(2.2, '#04101F'); c.setLineDash([]); }
      if (o.h.length) { trace(c, [o.h], 0); line(on ? 3.4 : big ? 2.6 : 1.3, '#04101FD0'); }
      if (zz) for (const q of o.c) { const [a, b] = pr(q[0], q[1]); c.beginPath(); c.arc(a, b, Math.max(6, Math.sqrt(q[3] / Math.PI) * kc), 0, 7); c.strokeStyle = '#04101F'; c.lineWidth = 1.6; c.stroke(); }
      if (o.kind === 'staying' && big && !still) { const [a, b] = pr(o.x, o.y), u = (s * .55) % 1; c.beginPath(); c.arc(a, b, (6 + u * 26) * (zz ? 1.6 : 1), 0, 7); c.strokeStyle = C; c.globalAlpha = 1 - u; c.lineWidth = 3; c.stroke(); c.globalAlpha = 1; }
      if (big && o.sp >= 12 && o.tr.length > 1) { const e = o.tr[o.tr.length - 1], b0 = o.tr[Math.max(0, o.tr.length - 5)], [a, b] = pr(e[1], e[2]), [u, v] = pr(b0[1], b0[2]), g = Math.atan2(b - v, a - u), l = zz ? 46 : 24, x = a + Math.cos(g) * l, y = b + Math.sin(g) * l; c.beginPath(); c.moveTo(a, b); c.lineTo(x, y); c.moveTo(x - Math.cos(g - .55) * 10, y - Math.sin(g - .55) * 10); c.lineTo(x, y); c.lineTo(x - Math.cos(g + .55) * 10, y - Math.sin(g + .55) * 10); line(2.8, '#04101F'); }
      c.globalAlpha = 1; });
    const lab = zz && sc != null ? O.filter(o => o.i === sc) : O.slice(0, small() ? 1 : 3), used = []; c.textAlign = 'left';
    for (const o of lab) { const X = Math.max(...(o.h.length ? o.h : [[o.x, o.y]]).map(q => pr(q[0], q[1])[0])), Y = pr(o.x, o.y)[1]; if (Y < 20 || Y > H - 120 || used.some(u => Math.abs(u - Y) < 60)) continue; used.push(Y); const t1 = Math.round(o.m3) + ' mm on one spot', t2 = KN[o.kind] + ', ' + atTown(o); c.font = '500 13px Archivo, Arial'; const w = Math.max(c.measureText(t2).width, 130) + 20, x = Math.max(small() ? 4 : 490, Math.min(X + 8, W - w - (small() ? 6 : 306)));
      c.fillStyle = '#FFFFFF'; c.fillRect(x, Y - 23, w, 44); c.fillStyle = o.kind === 'moving' ? '#5FA8F5' : KC[o.kind]; c.fillRect(x, Y - 23, 5, 44); c.fillStyle = '#0B2545'; c.font = '700 15px Archivo, Arial'; c.fillText(t1, x + 12, Y - 5); c.font = '500 13px Archivo, Arial'; c.fillText(t2, x + 12, Y + 12); }
  }

  // ---- the words for one picture
  function sayRadar(t) {
    const O = clusters(t), q = has(t), n = O.reduce((a, o) => a + o.c.length, 0), many = O.filter(o => o.c.length > 1), live = t === N - 1 && !rad.old, at0 = (rad.old ? 'On ' + date(rT(t)) + ' at ' : 'At ') + clock(t) + ' UTC ', p = live ? 'is' : 'was', wait = loading(t);
    if (q && wait) want();
    const gl = layer === 'both' && gaugeOK() && lastQ(t) !== t ? ' The gauges shown are from ' + clock(lastQ(t)) + '.' : '', put = O.find(o => o.kind === 'staying' && o.m3 >= 15), gone = q && q.gone > .02 ? ' There is no radar data over ' + Math.round(q.gone * 100) + '% of England.' : '', wet = q ? Math.round(q.wet * 100) : 0, k = tot && lacks(t) ? ' ' + lacks(t) + ' of its ' + tot + ' pictures ' + (lacks(t) === 1 ? 'is' : 'are') + ' missing, so the total is too low.' : '';
    let h, s; if (!q) { h = 'No radar picture for ' + clock(t); s = 'It never came, so what was falling then is not known from the radar.'; }
    else if (!pic(t)) { h = failed ? 'The radar picture could not be read' : 'Reading the radar'; s = failed ? 'So what the radar showed at ' + clock(t) + ' UTC is not known.' : 'The picture for ' + clock(t) + ' UTC is on its way.'; }
    else if (tot) { h = (tot === 4 ? 'The last hour' : 'The last 3 hours') + ' of rain'; s = wait ? 'Reading the earlier pictures to add up the total.' : 'Totals to ' + clock(t) + ' UTC. The radar and the gauges use the same colours, so a dot that stands out is a gauge that disagrees.' + k; }
    else if (n) { h = put ? 'Intense rain ' + p + ' staying put ' + atTown(put) : n === 1 ? 'One intense rain cell over England' : n + ' intense rain cells over England'; s = at0 + 'the radar ' + (live ? 'shows ' : 'showed ') + n + ' intense cell' + (n > 1 ? 's' : '') + (many.length ? ', ' + many.reduce((a, o) => a + o.c.length, 0) + ' of them in ' + many.length + ' cluster' + (many.length > 1 ? 's' : '') : '') + '.'; }
    else { h = wet < 1 ? (live ? 'Hardly any rain over England' : 'There was hardly any rain') : 'Rain ' + (live ? 'covers ' : 'covered ') + wet + '% of England'; s = at0 + 'the radar ' + (live ? 'shows' : 'showed') + ' no intense rain.'; }
    $('#nl_r_h1').textContent = h; $('#nl_r_sub').textContent = s + gone + (q ? gl : '');
    $('#nl_r_topbox').hidden = !O.length; $('#nl_r_toph').textContent = 'Most rain on one spot'; $('#nl_r_top').innerHTML = O.slice(0, 5).map(o => `<li><button type="button" class="rc" data-rc="${esc(o.i)}" aria-current="${o.i === sc}"><i class="ring ${o.kind}"></i><span>${esc(town(o, 1))}</span><small>${KN[o.kind]}, ${o.c.length > 1 ? o.c.length + ' cells' : '1 cell'}</small><b>${Math.round(o.m3)}<span>mm in 3 h</span></b></button></li>`).join('');
    if (sc && !O.some(o => o.i === sc)) sc = null; if (!playing) below();
  }
  function below() {
    const e = $('#nl_r_intense'), O = isR() && rad ? clusters(T) : [], o = O.find(q => q.i === sc) || O[0]; e.hidden = !o; if (!o) return; const live = T === N - 1 && !rad.old, ep = rT(T), D = DET[ep], age = Math.round((ep - o.fs) / 60);
    $('#nl_r_dh').textContent = 'Intense rain ' + atTown(o);
    $('#nl_r_dl').innerHTML = {staying: `<b>It has hardly moved.</b> The same spot had intense rain in ${o.hits} of the last ${o.pics} radar pictures.`, repeating: `<b>Intense rain keeps returning to the same ground.</b> It has hit one spot ${o.runs} separate times in 3 hours.`, moving: `<b>It ${live ? 'is' : 'was'} moving through.</b> The wettest spot had intense rain in ${o.hits} of the last ${o.pics} radar pictures.`}[o.kind] + ` The radar puts the total there at about ${Math.round(o.m3)} mm.` + (o.pics < 12 ? ' Some pictures are missing, so it may be more.' : '');
    const box = (a, b) => `<div><span>${a}</span><b>${esc(b)}</b></div>`; $('#nl_r_fx').innerHTML = box(live ? 'Strongest rain now' : 'Strongest rain then', mmh(o.mx) + ' mm/h') + box('Cells', o.c.length) + box('Area of intense rain', Math.round(o.a) + ' km\u00b2') + box('Last 30 minutes', o.ch == null ? 'Not known yet' : o.ch > 1.25 ? 'Growing' : o.ch < .8 ? 'Shrinking' : 'Holding steady') + box('Movement', o.sp == null ? 'Not known yet' : o.sp < 12 ? 'Under 12 km/h' : o.dr.charAt(0).toUpperCase() + o.dr.slice(1) + ', ' + Math.round(o.sp) + ' km/h') + box('Followed for', age < 15 ? 'First seen in this picture' : age < 60 ? age + ' min' : Math.floor(age / 60) + ' h' + (age % 60 ? ' ' + age % 60 + ' min' : ''));
    const gs = gaugeOK() ? G.filter(g => g.x != null && !g.s).map(g => [Math.hypot(g.x - o.x, g.n - o.y), g]).sort((a, b) => a[0] - b[0])[0] : null, hail = o.mx >= 100 ? ' Rates over 100 mm an hour usually mean hail, so the radar total is probably too high.' : ''; let w;
    if (!gs) w = '<b>No gauge to check against.</b> The rain gauges could not be read.'; else if (gs[0] > 5) w = `<b>No gauge can confirm this.</b> The nearest is ${Math.round(gs[0])} km away, too far to measure rain this local.`;
    else { const t = lastQ(T), q = t < 0 ? {miss: 12} : sum(gs[1], t, 12), nm = `<button type="button" class="lk" data-ropen="${esc(gs[1].u)}">${esc(gs[1].name)}</button>, ${f1(gs[0])} km away,`; w = q.miss > 2 || T - t > 4 ? `<b>The nearest gauge cannot confirm this yet.</b> ${nm} has readings missing for these 3 hours.` : `<b>Check against a gauge.</b> ${nm} recorded ${amount(q)} in the 3 hours to ${clock(t)}.`; }
    $('#nl_r_gc').innerHTML = w + (hail || (gs && gs[0] <= 5 ? ' Rain this local can miss a gauge.' : ''));
    const L = D && D.spots && [].concat(D.spots).find(q => q.i === o.i); $('#nl_r_sp').innerHTML = L ? chart(json(L.l, []), o, ep) : `<p class="nl-soft">${D ? 'The rain on this spot could not be read.' : 'Reading the rain on this spot.'}</p>`;
    const A = D ? [].concat(D.areas || []).filter(a => a.i === o.i).sort((a, b) => (b.lev > 0) - (a.lev > 0) || (a.lev - b.lev) || b.mm - a.mm) : [], W3 = ['', 'Severe flood warning in force', 'Flood warning in force', 'Flood alert in force'];
    $('#nl_r_ta').innerHTML = !D ? '<p class="nl-soft">Reading the target areas.</p>' : !D.read ? '<p>The target areas beneath it could not be read, so which they are is not known.</p>' : !A.length ? '<p>None. Intense rain can still flood streets and small streams that no target area covers.</p>' :
      '<ul>' + A.slice(0, 8).map(a => `<li><span><a href="#" data-nl-go="area|${esc(a.code)}">${esc(a.name)}</a><small class="${a.lev ? 'on' : ''}">${a.lev ? W3[a.lev] : a.alert ? 'Flood alert area' : 'Flood warning area'}</small></span><span>${Math.round(a.mm) || 'Under 1'} mm in 3 h</span></li>`).join('') + '</ul><p class="nl-soft">' + (A.length > 8 ? 'And ' + (A.length - 8) + ' more. ' : '') + 'The figure is the most radar rain on any part of each target area under this cluster.' + (D.known ? '' : ' What is in force could not be read.') + '</p>';
    $('#nl_r_ah').textContent = 'All intense rain ' + (live ? 'now' : 'at ' + clock(T)) + ', wettest spot first'; $('#nl_r_all').innerHTML = '<thead><tr><th scope="col">Where</th><th scope="col">What it ' + (live ? 'is' : 'was') + ' doing</th><th scope="col" class="n">Cells</th><th scope="col" class="n">Strongest</th><th scope="col" class="n">Movement</th><th scope="col" class="n">On one spot, 3 h</th></tr></thead><tbody>' + O.slice(0, 12).map(q => `<tr><th scope="row"><button type="button" class="lk" data-rc="${esc(q.i)}">${esc(town(q, 1))}</button></th><td><i class="ring ${q.kind}"></i>${KN[q.kind]}</td><td class="n">${q.c.length}</td><td class="n">${mmh(q.mx)} mm/h</td><td class="n">${q.sp == null ? 'Not known yet' : q.sp < 12 ? 'Slow' : esc(q.dr) + ', ' + Math.round(q.sp) + ' km/h'}</td><td class="n"><b>${Math.round(q.m3)} mm</b></td></tr>`).join('') + '</tbody>';
    if (!D && !detT) detT = setTimeout(() => { detT = 0; if (rad && !DET[rT(T)]) tell('det|' + rT(T)); }, 250);
  }
  function chart(l, o, ep) {
    const v = new Map(l.map(q => [Date.parse(q[0] + ':00Z') / 1000, q[1]])), h = 270, x = i => 52 + i * 24, y = q => h - 34 - Math.min(100, q) / 100 * 200, mx = Math.max(40, o.m3), cy = q => h - 34 - q / mx * 200; let cu = 0, p = '', b = '';
    for (let i = 0; i < 24; i++) { const q = v.get(ep - (23 - i) * 900); if (i > 11) { cu += (q || 0) / 4; p += (p ? 'L' : 'M') + (x(i) + 11) + ' ' + cy(cu).toFixed(1); } if (q != null) b += `<rect class="${q >= 10 ? 'hv' : 'lt'}" x="${x(i) + 1}" y="${y(q).toFixed(1)}" width="21" height="${(h - 34 - y(q)).toFixed(1)}"><title>${f1(q)} mm/h at ${hm(ep - (23 - i) * 900)}</title></rect>`; }
    return `<svg viewBox="0 0 640 ${h}" role="img" aria-label="Rain rate at the wettest spot over 6 hours, adding up to ${Math.round(o.m3)} mm in the last 3">${[10, 50, 100].map(q => `<line class="grid" x1="48" x2="${x(24)}" y1="${y(q)}" y2="${y(q)}"${q === 10 ? ' stroke-dasharray="4 4"' : ''}/><text x="42" y="${y(q) + 5}" text-anchor="end">${q}</text>`).join('')}${b}<path class="tot" d="${p}"/><line class="base" x1="48" x2="${x(24)}" y1="${h - 34}" y2="${h - 34}"/><text class="ink" x="${x(24) + 6}" y="${Math.max(16, cy(cu) - 8)}" text-anchor="end">${Math.round(o.m3)} mm</text>${[0, 8, 16, 23].map(i => `<text x="${x(i) + (i === 23 ? 24 : 11)}" y="${h - 10}" text-anchor="${i === 23 ? 'end' : 'middle'}">${hm(ep - (23 - i) * 900)}</text>`).join('')}</svg>`;
  }
  function legend() { const g = $('#nl_r_rc').getContext('2d'); for (let i = 0; i < 256; i++) { const q = rgba(i / 255); g.fillStyle = '#123258'; g.fillRect(i, 0, 1, 1); g.fillStyle = `rgba(${q.slice(0, 3).map(Math.round)},${q[3] / 255})`; g.fillRect(i, 0, 1, 1); } $('#nl_r_unit').textContent = tot ? 'Total, mm' : 'Rate, mm an hour'; $('#nl_r_rl').innerHTML = (tot ? [.1, .5, 2.5, 13, '64+'] : [.1, .6, 3, 18, '100+']).map(v => `<span>${v}</span>`).join(''); }
  function setLayer(l, auto) {
    if (l !== 'gauge' && !rad) return; if (!auto) liked = l; const was = isR(), t0 = known() ? when(T).getTime() / 1000 : null, latest = T === N - 1; if (playing) stop(); waiting = false; layer = l; if (sel) clear(); if (!isR()) sc = null;
    document.querySelectorAll('[data-layer]').forEach(b => b.setAttribute('aria-pressed', b.getAttribute('data-layer') === l)); $('.nl-r .onr').hidden = !isR(); $('.nl-r .key .kg').hidden = isR(); $('.nl-r .ong').hidden = l !== 'both'; $('#nl_r_rfoot').hidden = !isR(); $('#nl_r_play').textContent = playWord(); proj.clear(); dirty = true;
    if (!known()) { $('#nl_r_intense').hidden = true; sayGone(); return; } bars(); setT(latest || t0 == null || was === isR() ? (was === isR() ? T : N - 1) : Math.max(LOW(), Math.min(N - 1, N - 1 + Math.round((t0 - (isR() ? rad.end : rain.end)) / 900)))); run();
  }
  const pickC = (i, fly) => { sc = i; sel = null; $('#nl_r_card').hidden = true; const o = clusters(T).find(q => q.i === i); if (o && fly) { goal = {x: o.x - (small() ? 0 : 12), n: o.y, s: 5}; $('#nl_r_zoom').value = ''; } setT(T); run(); };
)---"

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `nl` is what nl_rain_server() was given. `here` stops anything that is drawn before Rivers and rain is open.
nl_radar_server <- function(input, output, session, nl, here, json) {
  all <- reactiveVal(FALSE); at <- reactiveVal(NULL); sent <- numeric(); inforce <- nl$app$inforce
  index <- reactive({ invalidateLater(60000, session); nl$app$data_version(); nl$tbl(fetch_radar_index()) })
  observeEvent(input$nl_rr, { k <- sub("\\|.*$", "", input$nl_rr); v <- sub("^[^|]*\\|", "", input$nl_rr); if (k == "radar") all(all() + 1L) else if (k == "det" && grepl("^[0-9]{9,11}$", v)) at(list(t = as.numeric(v), n = input$nl_rr)) })
  if (DEMO_MODE) observeEvent(nl$app$data_version(), sent <<- numeric(), priority = 10)                       # another scenario has other storms
  output$nl_rr_radar <- renderText({ here(); json(nl_radar_feed(index())) })
  # The pictures, a few at a time and newest first. One is sent once; the browser keeps it.
  observe({
    here(); req(identical(input$nl_rr_view %||% "now", "now")); ix <- index(); if (is.null(ix) || nrow(ix) == 0L) return(); todo <- nl_radar_next(ix$t, sent, all() > 0L); if (length(todo) == 0L) return()
    p <- nl$tbl(fetch_radar_pictures(min(todo), max(todo))); k <- nl$tbl(fetch_radar_clusters(min(todo), max(todo)))
    if (is.null(p) || is.null(k)) { session$sendCustomMessage("nl_rr_pictures", list(fail = TRUE)); return() }      # asked again when the index is next read, or when somebody presses play
    sent <<- c(sent, todo); session$sendCustomMessage("nl_rr_pictures", list(pictures = json(nl_radar_message(todo, p, k)))); if (all() > 0L) invalidateLater(50, session)
  })
  output$nl_rr_det <- renderText({
    here(); t <- at()$t; req(!is.null(t), cancelOutput = TRUE); nl$app$data_version(); live <- as.numeric(nl_utc()) - t <= NL_RADAR_STALE * 60
    json(nl_radar_detail(t, nl$tbl(fetch_radar_spots(t)), nl$tbl(fetch_radar_areas(t)), if (live) nl$quiet(inforce()) else NULL, live, nl$strip))
  })
  for (o in c("nl_rr_radar", "nl_rr_det")) outputOptions(output, o, suspendWhenHidden = FALSE)
}
