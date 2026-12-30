# =============================================================================
# newlook_issued.R -- Issued and forecast, the third view of Warnings and messages on the Explore page.
#
# What was issued in a named storm, with days added either side, or between two dates: by day, by flood source, and by the risk the Flood Guidance Statement showed over
# each target area on the day of issue. nl_explore_server() calls nl_issued_server() and draws what it returns.
#
#   nl_f_risk()     the risk on the day: 4 High to 1 Very Low, 0 a forecast is held and showed nothing there, -1 not known
#   nl_f_counts()   the counts as read (fetch_issued_counts) with the source and both risks worked out
#   nl_f_storms()   the storms, newest first, with their first and last day
#   nl_f_compare()  one row for each storm with the same days either side
#
# An alert or warning counts once, on the day it was issued, at the highest level it reached. "Before" counts only forecasts issued on an earlier day.
# Job 26 stores nought both where a forecast showed nothing and where none is held. The two are told apart here, by the days a statement is held for.
# =============================================================================

NL_F_SET    <- "Issued and forecast"
NL_F_SRC    <- c("River", "Coastal and tidal", "River and tidal", "Groundwater", "Source not known")
NL_F_RISK   <- c(`4` = "High", `3` = "Medium", `2` = "Low", `1` = "Very Low", `0` = "No risk area", `-1` = "Not known")
NL_F_KINDS  <- c(`Alerts and warnings` = "all", `Warnings only` = "w", `Alerts only` = "a", `Severe warnings only` = "s")
NL_F_BUFFER <- 14L        # the most days either side of a storm
NL_F_STORMS <- 12L        # storms listed before "Show every storm"
NL_F_REACH  <- 4L         # a statement covers the day it is issued and this many after

# ---- The figures -------------------------------------------------------------------------------------------------------------------------

# The sixth character of an Environment Agency area code: F river, C coastal, T tidal, B both river and tidal, G groundwater.
nl_f_source <- function(letter) { v <- unname(c(F = 1L, C = 2L, T = 2L, B = 3L, G = 4L)[as.character(letter)]); ifelse(is.na(v), 5L, v) }
# `worked` is FALSE where job 26 has not reached it yet, `current` FALSE where the target area has been withdrawn, and `held` whether a forecast is held for the day.
nl_f_risk <- function(rank, worked, current, held) { rank <- as.integer(rank); ifelse(!(worked %in% TRUE) | is.na(rank), -1L, ifelse(rank > 0L, rank, ifelse(current %in% TRUE & held %in% TRUE, 0L, -1L))) }
# Is a statement held that covers each day? `days` are the days statements were issued, NULL when they could not be read: then nothing is known to be held.
nl_f_held <- function(day, days, before = FALSE) { if (is.null(days)) return(rep(FALSE, length(day))); s <- as.integer(as.Date(days)); as.integer(as.Date(day)) %in% unique(unlist(lapply((if (before) 1L else 0L):NL_F_REACH, function(k) s + k))) }
nl_f_counts <- function(d, days) {
  if (is.null(d)) return(NULL); d <- as.data.frame(d); d$day <- as.Date(d$day); d$src <- nl_f_source(d$src); yes <- function(v) as.integer(v) == 1L
  d$any <- nl_f_risk(d$rank_any, yes(d$worked), yes(d$current), nl_f_held(d$day, days)); d$before <- nl_f_risk(d$rank_before, yes(d$worked), yes(d$current), nl_f_held(d$day, days, TRUE)); d
}
nl_f_kind <- function(level, kind) switch(kind, w = level <= 2L, a = level == 3L, s = level == 1L, rep(TRUE, length(level)))
nl_f_noun <- function(n, kind) { v <- switch(kind, w = c("warning", "warnings"), a = c("alert", "alerts"), s = c("severe warning", "severe warnings"), c("alert or warning", "alerts and warnings")); if (n == 1L) v[1L] else v[2L] }
# The days of a period: single days, or weeks beyond 45 of them, or months beyond 300. A data frame of from and to.
nl_f_bins <- function(from, to) {
  n <- as.integer(to - from) + 1L; if (n <= 45L) return(data.frame(from = from + 0:(n - 1L), to = from + 0:(n - 1L)))
  a <- if (n <= 300L) seq(from, to, by = 7) else { m <- seq(as.Date(format(from, "%Y-%m-01")), to, by = "1 month"); m[1L] <- from; m }; data.frame(from = a, to = c(a[-1L] - 1, to))
}
nl_f_storms <- function(ev, today) {
  if (is.null(ev)) return(NULL); v <- as.data.frame(ev, stringsAsFactors = FALSE); a <- as.Date(v$impact_start); b <- as.Date(v$impact_end); b[is.na(b)] <- a[is.na(b)]
  s <- data.frame(key = paste(v$season, v$name, sep = "|"), season = as.character(v$season), name = as.character(v$name), from = a, to = b, stringsAsFactors = FALSE); s <- s[!is.na(s$from) & s$from <= today & !duplicated(s$key), , drop = FALSE]; s[order(-as.integer(s$from), s$name), , drop = FALSE]
}
# "8 to 10 December 2026", "30 January to 2 February 2026".
nl_f_span <- function(a, b, how = "%B") { d <- function(x, f) sub("^0", "", format(x, f)); if (a == b) d(a, paste("%d", how, "%Y")) else paste(d(a, if (format(a, "%Y%m") == format(b, "%Y%m")) "%d" else if (format(a, "%Y") == format(b, "%Y")) paste("%d", how) else paste("%d", how, "%Y")), "to", d(b, paste("%d", how, "%Y"))) }
nl_f_pc <- function(a, b) if (b == 0L) "-" else sprintf("%.0f%%", 100 * a / b)
# Counts by source (rows) and risk (columns).
nl_f_table <- function(d, basis) { m <- matrix(0L, length(NL_F_SRC), length(NL_F_RISK), dimnames = list(NULL, names(NL_F_RISK))); if (nrow(d) > 0L) { x <- tapply(d$n, list(factor(d$src, levels = seq_along(NL_F_SRC)), factor(d[[basis]], levels = names(NL_F_RISK))), sum); x[is.na(x)] <- 0; m[] <- as.integer(x) }; m }
nl_f_compare <- function(d, storms, buffer, kind, basis) {
  d <- d[nl_f_kind(d$level, kind), , drop = FALSE]
  lapply(seq_len(nrow(storms)), function(i) { m <- nl_f_table(d[d$day >= storms$from[i] - buffer & d$day <= storms$to[i] + buffer, , drop = FALSE], basis); k <- sum(m[, 1:5]); list(n = sum(m), src = rowSums(m), risk = colSums(m), low = sum(m[, 1:3]), known = k) })
}

# ---- What it looks like ------------------------------------------------------------------------------------------------------------------

nl_issued_css <- function() r"---(
.nl-i { --r4: #C2202A; --r3: #F0902B; --r2: #F5D33B; --r1: #8CC093; --r0: #8494A5; --heat: 21, 128, 176; --l1: #8E1420; --l2: #E0452F; --l3: #F0A04B; } [data-theme="dark"] .nl-i { --heat: 70, 169, 216; --l1: #FF6B76; --l2: #E8604A; --l3: #F0B060; } .nl-i :is(button, select, input) { font: inherit; font-size: 16px; border-radius: 0; } .nl-i button { cursor: pointer; }
.nl-i .hatch { background: repeating-linear-gradient(45deg, var(--nl-rule) 0 3px, transparent 3px 7px) !important; } .nl-i-sets { padding: 26px var(--nl-side) 14px; display: flex; flex-wrap: wrap; gap: 14px; justify-content: space-between; } .nl-i-hero { background: var(--nl-deep); color: #FFFFFF; padding: 26px var(--nl-side) 0; } .nl-i-hero.b { padding: 28px var(--nl-side) 30px; --l1: #FFFFFF; --l2: #E8604A; --l3: #F7BC72; }
.nl-i-ctl { display: flex; flex-wrap: wrap; gap: 16px 28px; align-items: end; } .nl-i-ctl > div { max-width: 100%; } .nl.nl-x .nl-i-ctl :is(label, .l) { display: block; font-size: 14px; font-weight: 400; color: #C5D4E4; margin: 0 0 5px; } .nl.nl-x .nl-i-ctl :is(select, input) { background: var(--nl-deep) !important; color: #FFFFFF !important; color-scheme: dark; border: 0; border-bottom: 2px solid #FFFFFF; height: 44px; padding: 0 8px; max-width: 100%; } .nl-i-ctl select.st { width: 350px; }
.nl-i .seg { display: flex; border: 2px solid currentColor; width: max-content; max-width: 100%; } .nl-i .seg button { border: 0; background: none; color: inherit; padding: 0 14px; min-height: 40px; } .nl-i-hero .seg button[aria-pressed="true"] { background: #FFFFFF; color: #0B2545; font-weight: 600; } .nl-i-sec .seg button[aria-pressed="true"] { background: var(--nl-ink); color: var(--nl-bg); font-weight: 600; }
.nl-i .step { display: flex; align-items: center; border: 2px solid #FFFFFF; width: max-content; } .nl-i .step button { width: 44px; height: 40px; border: 0; background: none; color: #FFFFFF; font-size: 22px; line-height: 1; } .nl-i .step button:disabled { opacity: .35; cursor: default; } .nl-i .step b { min-width: 78px; text-align: center; font-weight: 600; }
.nl .nl-i-hero h2 { font-size: clamp(28px, 3.4vw, 44px); line-height: 1.08; letter-spacing: -.02em; max-width: 24em; margin: 0; color: #FFFFFF; } .nl .nl-i-hero p.sub { font-size: 18px; color: #D5E2F0; margin: 12px 0 0; max-width: 46em; }
.nl-i-cols { display: flex; align-items: stretch; gap: 3px; height: 236px; margin-top: 24px; } .nl.nl-x .nl-i-cols button { flex: 1; min-width: 0; border: 0; background: none; color: #FFFFFF; padding: 26px 0 0; display: flex; flex-direction: column; justify-content: flex-end; } .nl.nl-x .nl-i-cols button.in { background: #FFFFFF1F; } .nl.nl-x .nl-i-cols button:hover { background: #FFFFFF33; } .nl.nl-x .nl-i-cols button[aria-pressed="true"] { box-shadow: inset 0 0 0 3px #FFDD00; } .nl-i-cols i { display: block; width: min(82%, 64px); margin: 0 auto 2px; flex: none; } .nl-i-cols em { font-style: normal; font-size: 14px; font-weight: 600; text-align: center; line-height: 1.5; }
.nl-i .l1 { background: var(--l1); } .nl-i .l2 { background: var(--l2); } .nl-i .l3 { background: var(--l3); } .nl-i-ax { display: flex; overflow: hidden; gap: 3px; border-top: 2px solid #FFFFFF; font-size: 13px; color: #D5E2F0; text-align: center; } .nl-i-ax span { flex: 1; min-width: 0; padding-top: 4px; line-height: 1.25; white-space: nowrap; }
.nl-i-key { display: flex; flex-wrap: wrap; gap: 6px 22px; font-size: 14px; margin-top: 14px; } .nl-i-hero .nl-i-key { color: #D5E2F0; } .nl-i-key i { display: inline-block; width: 13px; height: 13px; margin-right: 7px; vertical-align: -1px; } .nl-i-key i.in { background: #FFFFFF40; }
.nl-i-sec { padding: 44px var(--nl-side) 8px; } .nl .nl-i-sec h2 { font-size: 28px; line-height: 1.15; margin: 0; } .nl .nl-i-sec > p { color: var(--nl-soft); max-width: 48em; margin: 6px 0 0; } .nl-i-sec .l { font-size: 14px; color: var(--nl-soft); margin: 20px 0 5px; display: block; } .nl-i-scroll { overflow-x: auto; margin-top: 20px; } .nl-i-scroll:focus-visible { outline: 3px solid #FFDD00; }
.nl .nl-i-mx { min-width: 820px; table-layout: fixed; width: 100%; } .nl .nl-i-mx th:first-child { width: 190px; } .nl .nl-i-mx :is(thead th:not(:first-child), td) { text-align: center; padding: 0 2px; } .nl .nl-i-mx thead th { padding-bottom: 8px; vertical-align: bottom; } .nl-i .nl-x-note p + p { margin-top: 8px; } .nl-i-mx .c { display: block; height: 9px; margin-bottom: 7px; } .nl .nl-i-mx td { height: 60px; border-bottom: 2px solid var(--nl-bg); } .nl.nl-x .nl-i-mx td button { width: 100%; height: 58px; border: 0; color: var(--nl-ink); font-size: 21px; font-weight: 600; line-height: 1.1; font-variant-numeric: tabular-nums; } .nl-i-mx small { display: block; font-size: 13px; font-weight: 400; } .nl.nl-x .nl-i-mx button[aria-pressed="true"] { box-shadow: inset 0 0 0 3px var(--nl-ink); } .nl-i-mx .z { color: var(--nl-soft); } .nl-i-mx .sum { font-weight: 700; font-size: 19px; } .nl .nl-i-mx tr.t :is(th, td) { border-top: 2px solid var(--nl-ink); }
.nl-i-chip { display: inline-block; padding: 2px 10px; font-size: 15px; white-space: nowrap; background: var(--nl-tint); border-left: 9px solid var(--nl-rule); } .nl.nl-x .nl-i-go { border: 2px solid var(--nl-ink); background: none; color: inherit; padding: 8px 16px; min-height: 44px; font-weight: 600; margin-top: 16px; } .nl-i-sec .nl-x-wrap { padding: 0; margin-top: 16px; } .nl.nl-x .nl-i-sec .nl-more { margin: 16px 0 0; }
.nl-i-mix { display: flex; height: 22px; gap: 2px; min-width: 200px; } .nl-i-mix i { display: block; min-width: 0; } .nl .nl-i-cmp { min-width: 960px; } .nl .nl-i-cmp tr.on > * { background: var(--nl-tint); } .nl .nl-i-cmp tr.on th { padding-left: 10px; } .nl .nl-i-cmp :is(th, td) { padding: 9px 14px 9px 0; } .nl .nl-i-cmp .n { text-align: right; font-variant-numeric: tabular-nums; } .nl .nl-i-cmp td { white-space: nowrap; }
@media (max-width: 760px) { .nl-i-sets { padding: 18px 20px 12px; } .nl-i-sets .nl-sets { flex-wrap: wrap; } .nl-i-hero { padding: 20px 20px 0; } .nl-i-hero.b { padding: 24px 20px; } .nl-i-ctl select.st { width: 100%; } .nl-i-cols, .nl-i-ax { gap: 1px; } .nl-i-cols em { font-size: 11px; } .nl-i-ax .w { visibility: hidden; } .nl-i-sec { padding: 34px 20px 8px; } .nl .nl-i-sec h2 { font-size: 25px; } }
)---"

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `x` is what nl_messages_server() is given. Returns finding, tools (the controls), ui, csv, act and reset. Nothing is read until the view is open.
nl_issued_server <- function(input, output, session, nl, x) {
  tbl <- nl$tbl; strip <- nl$strip; app <- nl$app; on <- reactive({ req(x$on(), x$set() == NL_F_SET); TRUE }); today <- reactive(as.Date(nl$today()))
  mode <- reactiveVal(NULL); storm <- reactiveVal(NULL); buf <- reactiveVal(1L); from <- reactiveVal(NULL); to <- reactiveVal(NULL); kind <- reactiveVal("all"); basis <- reactiveVal("any")
  bin <- reactiveVal(NULL); cell <- reactiveVal(NULL); every <- reactiveVal(FALSE); wipe <- function() { bin(NULL); cell(NULL); x$page() }; reset <- function() { bin(NULL); cell(NULL); every(FALSE) }

  # ---- what is read
  storms <- reactive({ on(); nl_f_storms(tbl(fetch_named_events()), today()) }); days <- reactive({ on(); app$data_version(); d <- tbl(fetch_forecast_days()); if (is.null(d)) NULL else as.Date(d$day) })
  counts <- reactive({ on(); app$data_version(); nl_f_counts(tbl(fetch_issued_counts()), days()) })
  now_storm <- reactive({ s <- storms(); if (is.null(s) || nrow(s) == 0L) return(NULL); i <- match(storm() %||% "", s$key); s[if (is.na(i)) 1L else i, , drop = FALSE] })
  now_mode  <- reactive(if (is.null(now_storm())) "dates" else mode() %||% "storm")
  range <- reactive({ s <- now_storm(); if (now_mode() == "storm") c(s$from - buf(), min(s$to + buf(), max(today(), s$to))) else sort(c(from() %||% (today() - 29L), to() %||% today())) })
  bins  <- reactive(nl_f_bins(range()[1L], range()[2L])); now_bin <- reactive({ i <- match(bin() %||% "", as.character(bins()$from)); if (is.na(i)) NULL else c(bins()$from[i], bins()$to[i]) })
  whole <- reactive({ d <- counts(); if (is.null(d)) return(NULL); r <- range(); d[d$day >= r[1L] & d$day <= r[2L] & nl_f_kind(d$level, kind()), , drop = FALSE] })
  part  <- reactive({ d <- whole(); b <- now_bin(); if (is.null(d) || is.null(b)) d else d[d$day >= b[1L] & d$day <= b[2L], , drop = FALSE] })
  # The list itself: read for the days shown, then cut to the source and risk chosen.
  rows <- reactive({
    on(); app$data_version(); r <- now_bin() %||% range(); d <- tbl(fetch_issued_rows(r[1L], r[2L])); if (is.null(d)) return(NULL); d <- nl_f_counts(d, days()); d <- d[nl_f_kind(d$level, kind()), , drop = FALSE]; k <- cell()
    if (!is.null(k)) d <- d[(k[1L] == 0L | d$src == k[1L]) & d[[basis()]] == k[2L], , drop = FALSE]; d$at <- as_utc(d$start_time); d$name <- strip(ifelse(is.na(d$ea_area_name) | !nzchar(d$ea_area_name), d$ea_area_code, as.character(d$ea_area_name)))
    d$notice <- ifelse(d$any < 0L, "Not known", nl_m_notice(d$day, as.Date(d$first_cover))); d[order(-as.numeric(d$at), d$name), , drop = FALSE]
  })

  act <- function(what, id) {
    day <- function(v) { d <- suppressWarnings(tryCatch(as.Date(v, "%Y-%m-%d"), error = function(e) NA)); if (length(d) != 1L || is.na(d) || d < as.Date("2000-01-01") || d > today()) NULL else d }
    if (what == "fmode" && id %in% c("storm", "dates")) { mode(id); wipe() } else if (what == "fstorm" && id %in% storms()$key) { mode("storm"); storm(id); wipe() }
    else if (what == "fbuf" && id %in% c("less", "more")) { buf(min(NL_F_BUFFER, max(0L, buf() + (if (id == "more") 1L else -1L)))); wipe() }
    else if (what == "ffrom" && !is.null(day(id))) { from(day(id)); wipe() } else if (what == "fto" && !is.null(day(id))) { to(day(id)); wipe() }
    else if (what == "fkind" && id %in% NL_F_KINDS) { kind(id); cell(NULL); x$page() } else if (what == "fbasis" && id %in% c("any", "before")) { basis(id); cell(NULL); x$page() }
    else if (what == "fbin") { bin(if (identical(bin(), id) || !(id %in% as.character(bins()$from))) NULL else id); cell(NULL); x$page() }
    else if (what == "fcell" && grepl("^[0-5],-?[0-4]$", id)) { k <- as.integer(strsplit(id, ",", fixed = TRUE)[[1L]]); cell(if (identical(cell(), k)) NULL else k); x$page() }
    else if (what == "fclear") wipe() else if (what == "fevery") every(!every())
  }

  # ---- the words
  when <- reactive({ b <- now_bin(); d <- function(v) sub("^0", "", format(v, "%d %B")); if (!is.null(b)) (if (b[1L] == b[2L]) paste("on", d(b[1L])) else paste("from", d(b[1L]), "to", d(b[2L]))) else if (now_mode() == "storm") paste("around Storm", now_storm()$name) else { s <- nl_f_span(range()[1L], range()[2L]); if (range()[1L] == range()[2L]) paste("on", s) else paste("from", s) } })
  finding <- function() if (is.null(counts())) "The alerts and warnings issued could not be read. Some may have been." else "What was issued in a named storm or between two dates, where the water came from, and the risk the forecast showed there that day."
  headline <- function() {
    m <- nl_f_table(part(), basis()); n <- sum(m); if (n == 0L) return(sprintf("No %s issued %s", nl_f_noun(2L, kind()), when())); k <- sum(m[, 1:5])
    paste0(sprintf("%s %s issued %s", nl_num(n), nl_f_noun(n, kind()), when()), if (k > 0L) sprintf(", %s where %s forecast showed Low risk or higher", nl_f_pc(sum(m[, 1:3]), k), if (basis() == "any") "the" else "an earlier"))
  }
  under <- function() {
    d <- part(); r <- range(); of <- function(l) sum(d$n[d$level == l]); m <- nl_f_table(d, basis()); s <- storms(); near <- if (is.null(s)) character() else s$name[s$from <= r[2L] & s$to >= r[1L] & !(now_mode() == "storm" & s$key == now_storm()$key)]; un <- sum(m[, 6L]); word <- function(n, one) paste(nl_num(n), nl_plural(n, one))
    paste(c(paste0(nl_f_span(r[1L], r[2L]), "."), if (kind() == "all" && nrow(d) > 0L) sprintf("%s, %s and %s.", word(of(3L), "alert"), word(of(2L), "warning"), word(of(1L), "severe warning")),
      if (length(near) > 0L) (if (now_mode() == "storm") sprintf("These dates also take in %s, so some of these belong to both.", nl_list(paste("Storm", near))) else if (length(near) > 6L) sprintf("Takes in %s named storms.", nl_num(length(near))) else sprintf("Takes in %s.", nl_list(paste("Storm", near)))),
      if (un > 0L) sprintf("The forecast is not known for %s, left out of the percentage.", nl_num(un)), if (is.null(days())) "The days a forecast is held for could not be read, so nothing is shown as having no risk area."), collapse = " ")
  }

  # ---- the page
  button <- function(ev, ..., on = NULL, class = NULL) tags$button(type = "button", class = class, `data-nl-x` = ev, `aria-pressed` = if (!is.null(on)) (if (isTRUE(on)) "true" else "false"), ...); fill <- function(r) if (r < 0L) NULL else sprintf("background:var(--r%d)", r)
  chip <- function(label, colour) tags$span(class = "nl-i-chip", style = if (!is.null(colour)) sprintf("border-left-color:var(--%s)", colour), label); td <- function(l, ..., num = FALSE) tags$td(class = if (num) "n", `data-l` = l, ...)
  tools <- function() {
    s <- storms(); m <- now_mode(); k <- now_storm(); a <- isolate(range()); date <- function(id, label, v) tags$div(tags$label(`for` = paste0("nl_f_", id), label), tags$input(type = "date", id = paste0("nl_f_", id), `data-nl-xs` = paste0("f", id), value = format(v), min = "2000-01-01", max = format(today())))
    sel <- function(id, label, ev, now, opts, class = NULL) tags$div(tags$label(`for` = id, label), tags$select(id = id, class = class, `data-nl-xs` = ev, opts(now))); opt <- function(v, l, now) tags$option(value = v, selected = if (identical(v, now)) NA, l)
    tags$div(class = "nl-i", tags$div(class = "nl-i-sets", nl_m_sets(x$set()), downloadLink("nl_x_csv", "Download CSV", class = "nl-csv")),
      tags$div(class = "nl-i-hero", tags$div(class = "nl-i-ctl",
        tags$div(tags$span(class = "l", id = "nl_f_ml", "Look at"), tags$div(class = "seg", role = "group", `aria-labelledby` = "nl_f_ml", if (!is.null(k)) button("fmode|storm", "A named storm", on = m == "storm"), button("fmode|dates", "Chosen dates", on = m == "dates"))),
        if (m == "storm") tagList(sel("nl_f_storm", "Storm", "fstorm", k$key, function(now) lapply(unique(s$season), function(y) { i <- which(s$season == y); tags$optgroup(label = y, lapply(i, function(j) opt(s$key[j], sprintf("Storm %s, %s", s$name[j], nl_f_span(s$from[j], s$to[j], "%b")), now))) }), "st"),
          tags$div(tags$span(class = "l", "Days either side"), tags$div(class = "step", tags$button(type = "button", `data-nl-x` = "fbuf|less", `aria-label` = "One day fewer either side", disabled = if (buf() == 0L) NA, HTML("&minus;")), tags$b(`aria-live` = "polite", if (buf() == 0L) "None" else paste(buf(), nl_plural(buf(), "day"))), tags$button(type = "button", `data-nl-x` = "fbuf|more", `aria-label` = "One day more either side", disabled = if (buf() == NL_F_BUFFER) NA, "+")))) else tagList(date("from", "From", a[1L]), date("to", "To", a[2L])),
        sel("nl_f_kind", "Count", "fkind", kind(), function(now) lapply(names(NL_F_KINDS), function(l) opt(NL_F_KINDS[[l]], l, now))), if (is.null(k)) tags$div(tags$span(class = "l", if (is.null(s)) "The named storms could not be read." else "No named storm is stored yet.")))))
  }
  chart <- function() {
    d <- whole(); b <- bins(); s <- storms(); if (now_mode() == "storm") s <- now_storm(); i <- findInterval(as.integer(d$day), as.integer(b$from)); m <- matrix(0L, nrow(b), 3L); if (nrow(d) > 0L) { v <- tapply(d$n, list(factor(i, levels = seq_len(nrow(b))), factor(d$level, levels = 1:3)), sum); v[is.na(v)] <- 0; m[] <- as.integer(v) }
    top <- max(1L, rowSums(m)); one <- b$from == b$to; long <- as.integer(range()[2L] - range()[1L]) > 300L; name <- ifelse(one, nl_day(b$from), paste(sub("^0", "", format(b$from, "%d %B")), "to", sub("^0", "", format(b$to, "%d %B %Y")))); every <- max(1L, ceiling(nrow(b) / 14)); inside <- lapply(seq_len(nrow(b)), function(j) if (is.null(s)) character() else s$name[s$from <= b$to[j] & s$to >= b$from[j]])
    say <- sprintf("%s: %d %s, %d %s, %d severe", name, m[, 3L], ifelse(m[, 3L] == 1L, "alert", "alerts"), m[, 2L], ifelse(m[, 2L] == 1L, "warning", "warnings"), m[, 1L]); storm_say <- vapply(inside, function(v) if (length(v) > 0L) paste0(". ", nl_list(paste("Storm", v))) else "", "")
    tagList(tags$div(class = "nl-i-cols", role = "group", `aria-label` = if (all(one)) "Days" else if (long) "Months" else "Weeks", lapply(seq_len(nrow(b)), function(j) tags$button(type = "button", `data-nl-x` = paste0("fbin|", b$from[j]), class = if (length(inside[[j]]) > 0L) "in", `aria-pressed` = if (identical(bin(), as.character(b$from[j]))) "true" else "false", `aria-label` = paste0(say[j], storm_say[j]), title = paste0(say[j], storm_say[j]),
        if (nrow(b) < 34L) tags$em(nl_num(sum(m[j, ]))), lapply(which(m[j, ] > 0L), function(l) tags$i(class = paste0("l", l), style = sprintf("height:%.0fpx", max(2, 180 * m[j, l] / top))))))),
      tags$div(class = "nl-i-ax", `aria-hidden` = "true", lapply(seq_len(nrow(b)), function(j) tags$span(class = if (nrow(b) > 7L && ((j - 1L) %/% every) %% 3L != 0L) "w", if ((j - 1L) %% every == 0L) (if (long) format(b$from[j], if (nrow(b) > 24L) "%b %Y" else "%b") else tagList(if (every == 1L && one[j]) tagList(format(b$from[j], "%a"), tags$br()), sub("^0", "", format(b$from[j], "%d %b"))))))),
      tags$div(class = "nl-i-key", tags$span(tags$i(class = "l1"), "Became severe"), tags$span(tags$i(class = "l2"), "Flood warning"), tags$span(tags$i(class = "l3"), "Flood alert"), if (any(lengths(inside) > 0L)) tags$span(tags$i(class = "in"), "Storm days"), tags$span("Choose a column to look at it alone")))
  }
  grid <- function() {
    m <- nl_f_table(part(), basis()); use <- which(seq_along(NL_F_SRC) < 5L | rowSums(m) > 0L); top <- max(1L, m); r <- as.integer(names(NL_F_RISK))
    one <- function(s, j, n, all) tags$td(if (n == 0L) tags$span(class = "z", "0") else tagAppendAttributes(button(sprintf("fcell|%d,%d", s, r[j]), on = identical(cell(), c(s, r[j])), nl_num(n), tags$small(nl_f_pc(n, all))), `aria-label` = sprintf("%s, %s: %d", if (s == 0L) "All sources" else NL_F_SRC[s], NL_F_RISK[j], n), style = if (s == 0L) "background:none" else sprintf("background:rgba(var(--heat),%.2f)", 0.08 + 0.62 * n / top)))
    tags$div(class = "nl-i-scroll", tabindex = "0", role = "region", `aria-label` = "Source against forecast risk", tags$table(class = "nl-i-mx", tags$thead(tags$tr(tags$th(scope = "col", "Source"), lapply(seq_along(r), function(j) tags$th(scope = "col", tags$span(class = if (r[j] < 0L) "c hatch" else "c", style = fill(r[j])), NL_F_RISK[[j]])), tags$th(scope = "col", "All"))),
      tags$tbody(lapply(use, function(s) tags$tr(tags$th(scope = "row", NL_F_SRC[s]), lapply(seq_along(r), function(j) one(s, j, m[s, j], sum(m[s, ]))), tags$td(class = "sum", nl_num(sum(m[s, ]))))), tags$tr(class = "t", tags$th(scope = "row", "All sources"), lapply(seq_along(r), function(j) one(0L, j, sum(m[, j]), sum(m))), tags$td(class = "sum", nl_num(sum(m)))))))
  }
  listed <- function() {
    d <- rows(); k <- cell(); pick <- !is.null(k) || !is.null(now_bin()); if (is.null(d)) return(tagList(tags$h2("The list could not be read"), tags$p("The counts above still hold."))); n <- nrow(d); v <- utils::head(d, x$shown()); m <- nl_f_table(part(), basis()); all <- if (is.null(k)) sum(m) else if (k[1L] == 0L) sum(m[, as.character(k[2L])]) else m[k[1L], as.character(k[2L])]
    what <- c(if (!is.null(k)) paste0(if (k[1L] == 0L) "All sources" else NL_F_SRC[k[1L]], ", ", tolower(NL_F_RISK[[as.character(k[2L])]]), if (k[2L] > 0L) " risk"), if (!is.null(now_bin())) when())
    tagList(tags$h2(if (pick) sprintf("The %s you chose", nl_num(all)) else sprintf("All %s, newest first", nl_num(all))), tags$p(paste(c(if (length(what) > 0L) paste0(paste(what, collapse = ", "), "."), if (all > n) sprintf("Only the newest %s of the period are listed. Choose a shorter period or a column to see the rest.", nl_num(NL_F_ROWS))), collapse = " ")), if (pick) button("fclear|", "Show everything in the period", class = "nl-i-go"),
      if (n > 0L) tags$div(class = "nl-x-wrap", tags$table(class = "nl-x-main", tags$thead(tags$tr(lapply(c("Target area", "Issued", "Level", "Source", "Forecast risk that day", "Low or higher first shown"), function(h) tags$th(scope = "col", h)))), tags$tbody(lapply(seq_len(nrow(v)), function(i) tags$tr(tags$th(scope = "row", tags$a(href = "#", `data-nl-go` = paste0("area|", v$ea_area_code[i]), v$name[i])),
        td("Issued", paste0(nl_day(v$day[i], "%a %d %b %Y"), format(nl_utc(v$at[i]), ", %H:%M", tz = "UTC"))), td("Level", chip(c("Severe flood warning", "Flood warning", "Flood alert")[v$level[i]], paste0("l", v$level[i]))), td("Source", NL_F_SRC[v$src[i]]), td("Forecast risk that day", { r <- v[[basis()]][i]; chip(NL_F_RISK[[as.character(r)]], if (r >= 0L) paste0("r", r)) }), td("Low or higher first shown", v$notice[i])))))),
      if (n > nrow(v)) tags$button(type = "button", class = "nl-more", `data-nl-x` = "more|", sprintf("Show %d more of %s", min(NL_X_PAGE, n - nrow(v)), nl_num(n))))
  }
  compare <- function() {
    s <- storms(); if (is.null(s) || nrow(s) == 0L) return(NULL); d <- counts(); s <- s[s$to >= (if (nrow(d) > 0L) min(d$day) else today()), , drop = FALSE]; if (nrow(s) == 0L) return(NULL); more <- nrow(s) > NL_F_STORMS; if (!every()) s <- utils::head(s, NL_F_STORMS); f <- nl_f_compare(d, s, buf(), kind(), basis()); r <- names(NL_F_RISK); src <- which(seq_along(NL_F_SRC) < 5L | Reduce(`+`, lapply(f, `[[`, "src")) > 0L)
    tags$section(class = "nl-i-sec", tags$h2("Every storm, side by side"), tags$p(sprintf("%s for each storm with %s either side. Two storms close together can share some.", nl_cap(nl_f_noun(2L, kind())), if (buf() == 0L) "no days" else paste(buf(), nl_plural(buf(), "day")))), tags$div(class = "nl-i-key", lapply(r, function(k) tags$span(tags$i(class = if (k == "-1") "hatch", style = fill(as.integer(k))), NL_F_RISK[[k]]))),
      tags$div(class = "nl-i-scroll", tabindex = "0", role = "region", `aria-label` = "Storm comparison", tags$table(class = "nl-i-cmp", tags$thead(tags$tr(tags$th(scope = "col", "Storm"), tags$th(scope = "col", "Storm days"), lapply(c("Issued", NL_F_SRC[src], "Low or higher"), function(h) tags$th(scope = "col", class = "n", h)), tags$th(scope = "col", "Forecast risk on the day"))),
        tags$tbody(lapply(seq_len(nrow(s)), function(i) { v <- f[[i]]; tags$tr(class = if (now_mode() == "storm" && s$key[i] == now_storm()$key) "on", tags$th(scope = "row", button(paste0("fstorm|", s$key[i]), s$name[i], class = "nl-link")), tags$td(nl_f_span(s$from[i], s$to[i], "%b")), tags$td(class = "n", nl_num(v$n)), lapply(src, function(k) tags$td(class = "n", nl_num(v$src[k]))), tags$td(class = "n", nl_f_pc(v$low, v$known)),
          tags$td(tags$div(class = "nl-i-mix", role = "img", `aria-label` = paste(NL_F_RISK, v$risk, collapse = ", "), lapply(r[v$risk > 0L], function(k) tags$i(class = if (k == "-1") "hatch", style = paste0(sprintf("flex:%d;", v$risk[[k]]), fill(as.integer(k))), title = sprintf("%s: %d, %s", NL_F_RISK[[k]], v$risk[[k]], nl_f_pc(v$risk[[k]], v$n))))))) })))),
      if (more) button("fevery|", if (every()) "Show fewer storms" else "Show every storm", class = "nl-i-go"))
  }
  ui <- reactive({
    on(); if (is.null(counts())) return(tags$p(class = "nl-x-note", finding()))
    tags$div(class = "nl-i", tags$section(class = "nl-i-hero b", tags$h2(`aria-live` = "polite", headline()), tags$p(class = "sub", under()), chart()),
      tags$section(class = "nl-i-sec", tags$h2("Where the water came from, and what the forecast showed there"), tags$p(sprintf("Each %s %s, by its source and the highest risk the Flood Guidance Statement showed over its target area for the day it was issued. Choose a number to list them.", nl_f_noun(1L, kind()), when())),
        tags$span(class = "l", id = "nl_f_bl", "Use forecasts issued"), tags$div(class = "seg", role = "group", `aria-labelledby` = "nl_f_bl", button("fbasis|any", "Up to and on the day", on = basis() == "any"), button("fbasis|before", "Before the day only", on = basis() == "before")), grid()),
      tags$section(class = "nl-i-sec", listed()), compare(),
      tags$div(class = "nl-x-note", style = "padding-top:28px", tags$p("An alert or warning counts on the day it was issued. One that was raised to severe counts once, as severe. The forecast risk is the highest shown over that target area, for that day, by a forecast for the same source. Areas coded as both river and tidal are compared with either. Storm days are the days of impact the Met Office gives."),
        tags$p("\"No risk area\" means a forecast was held and showed nothing there. \"Not known\" means no forecast is held for that day, it is not worked out yet, or the target area has since been withdrawn. The Flood Guidance Statement forecasts risk across regions, and warnings are for particular rivers and coasts, so a warning with no risk area over it is a disagreement, not always a miss. Times are UTC.")))
  })
  csv <- function() { d <- rows(); if (is.null(d)) return(data.frame(Note = "The alerts and warnings issued could not be read. Some may have been.")); w <- function(r) unname(NL_F_RISK[as.character(r)])
    data.frame(`Issued, UTC` = format(nl_utc(d$at), "%Y-%m-%d %H:%M", tz = "UTC"), `Target area` = d$name, Code = d$ea_area_code, Level = c("Severe flood warning", "Flood warning", "Flood alert")[d$level], Source = NL_F_SRC[d$src], `Forecast risk that day` = w(d$any), `From forecasts before the day` = w(d$before), `Low or higher first shown` = d$notice, check.names = FALSE, stringsAsFactors = FALSE) }
  list(finding = finding, tools = tools, ui = ui, csv = csv, act = act, reset = reset)
}
