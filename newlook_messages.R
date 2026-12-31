# =============================================================================
# newlook_messages.R -- Warnings and messages, one of the subjects on the Explore page.
#
# Every message for every target area, from the live log (job 11) and, before the log began, the history file (job 25), which holds a time and a level but no
# wording. Each time issued comes from the warning episodes. nl_explore_server() calls nl_messages_server() and draws what it returns.
#
# Issued and forecast is on Reports (newlook_issued.R). Its button here opens it there.
#
# The rule of newlook.R holds here too: what could not be read is said to be so, and never shown as nothing.
# =============================================================================

NL_MESSAGES <- "Warnings and messages"
NL_M_SETS   <- c("Every message", "Each time issued")
NL_M_LEVEL  <- c("Severe", "Warning", "Alert", "Ended")
NL_M_TEXT   <- 2000L      # a download of more messages than this leaves the wording out

# ---- The figures -------------------------------------------------------------------------------------------------------------------------

# What a message did, from the level before it: 1 severe, 2 warning, 3 alert, 4 no longer in force, NA for no message before.
nl_m_change <- function(type, level, before) {
  type <- rep_len(type, length(level))
  up <- c("Raised to severe", "Raised to warning", "Raised to alert", ""); down <- c("", "Lowered to warning", "Lowered to alert", "")
  ifelse(level == 4L, "Ended", ifelse(type == "NEW", "Issued", ifelse(type == "MESSAGE_CHANGE" | (type == "HISTORY" & level %in% 1:3 & !is.na(before) & before == level), "Wording updated",
         ifelse(is.na(before) | before == 4L, "Issued", ifelse(level < before, up[level], ifelse(level > before, down[level], "Reissued"))))))
}
# One row for each message, newest first: id (NA from the file), code, name, at, level, before, change and worded. `log` and `file` are as fetch_message_log() and
# fetch_message_file() give them, either NULL when not read. A target area that left the live feed closes in the log: that is an end, unless it had ended already.
nl_m_rows <- function(log, file, log_start = NA) {
  none <- data.frame(id = character(), code = character(), name = character(), at = as.POSIXct(character(), tz = "UTC"), level = integer(), before = integer(), change = character(), worded = logical(), stringsAsFactors = FALSE); a <- b <- none
  if (!is.null(log) && nrow(log) > 0L) {
    l <- as.data.frame(log); before <- ifelse(l$prev_type %in% "CLOSED", 4L, as.integer(l$prev_level)); shut <- l$change_type == "CLOSED"; k <- !(shut & before %in% 4L); level <- ifelse(shut, 4L, as.integer(l$severity_level))
    a <- data.frame(id = l$log_id, code = l$ea_area_code, name = if ("description" %in% names(l)) as.character(l$description) else NA_character_, at = as_utc(l$event_time), level = level, before = before, change = nl_m_change(l$change_type, level, before), worded = !shut, stringsAsFactors = FALSE)[k & level %in% 1:4, , drop = FALSE]
  }
  if (!is.null(file) && nrow(file) > 0L) {
    f <- as.data.frame(file); num <- c(severe_flood_warning = 1L, flood_warning = 2L, flood_alert = 3L, off = 4L); level <- unname(num[f$level]); before <- unname(num[f$prev_level]); at <- as_utc(f$event_time); s <- as_utc(log_start)
    k <- !is.na(level) & (is.na(s) | at < s) & !(paste(f$ea_area_code, format(at, "%Y%m%d%H%M")) %in% paste(a$code, format(a$at, "%Y%m%d%H%M")))      # what was in force when the log began is in both
    b <- data.frame(id = NA_character_, code = f$ea_area_code, name = NA_character_, at = at, level = level, before = before, change = nl_m_change("HISTORY", level, before), worded = FALSE, stringsAsFactors = FALSE)[k, , drop = FALSE]
  }
  x <- rbind(a, b); x <- x[order(-as.numeric(x$at), x$code), , drop = FALSE]; rownames(x) <- NULL; x
}
# The sentences of a message, in its paragraphs, and whether each is new since the message before. `before` is NA when there is none to compare with.
nl_m_sentences <- function(text, before = NA_character_) {
  cut <- function(v) unlist(strsplit(trimws(v), "(?<=[.!?])\\s+", perl = TRUE)); p <- trimws(unlist(strsplit(if (is.na(text)) "" else text, "\\s*\n\\s*"))); p <- p[nzchar(p)]; s <- lapply(p, cut)
  same <- function(v) gsub("[^a-z0-9]+", " ", tolower(v)); old <- if (is.na(before)) character() else same(unlist(lapply(strsplit(before, "\\s*\n\\s*")[[1L]], cut)))
  data.frame(para = rep(seq_along(s), lengths(s)), text = as.character(unlist(s)), new = if (is.na(before)) rep(FALSE, sum(lengths(s))) else !(same(as.character(unlist(s))) %in% old), stringsAsFactors = FALSE)
}
# The days, or for a year the months, that the chart counts: a key for each, oldest first.
nl_m_bins <- function(end, days) if (days > 60L) format(rev(seq(as.Date(format(as.Date(end), "%Y-%m-01")), by = "-1 month", length.out = 12L)), "%Y-%m") else format(as.Date(end) - (days - 1L):0)
nl_m_from <- function(end, days) { b <- nl_m_bins(end, days)[1L]; as.Date(if (nchar(b) == 7L) paste0(b, "-01") else b) }
nl_m_bin  <- function(at, days) format(as_utc(at), if (days > 60L) "%Y-%m" else "%Y-%m-%d", tz = "UTC")
nl_m_bin_name <- function(b) if (nchar(b[1L]) == 7L) format(as.Date(paste0(b, "-01")), "%B %Y") else nl_day(as.Date(b))
# How long the forecast's notice was: `day` is the day of issue and `first` the day of the first statement at Low risk or higher there. `known` is FALSE when it was not looked up.
nl_m_notice <- function(day, first, known = TRUE) {
  n <- as.integer(as.Date(day) - as.Date(first)); ifelse(!known, "Not worked out", ifelse(is.na(n), "Not forecast there", ifelse(n == 0L, "On the day", ifelse(n < 0L, "After it was issued", paste(n, ifelse(n == 1L, "day before", "days before"))))))
}
nl_m_hours <- function(h) ifelse(is.na(h), "-", ifelse(h < 1, "Under an hour", ifelse(h < 48, sprintf("%.0f h", h), sprintf("%.0f days", h / 24))))
# The level in one target area over a period, as steps: from, to (seconds) and level. `x` is its messages; with none, `now` (its level) held throughout.
nl_m_steps <- function(x, from, to, now = NA_integer_) {
  x <- x[order(as.numeric(x$at)), , drop = FALSE]; t <- pmin(pmax(as.numeric(x$at), as.numeric(from)), as.numeric(to)); first <- if (nrow(x) > 0L) (if (is.na(x$before[1L])) 4L else x$before[1L]) else now
  s <- data.frame(from = c(as.numeric(from), t), to = c(t, as.numeric(to)), level = c(first, x$level)); s[!is.na(s$level) & s$level < 4L & s$to > s$from, , drop = FALSE]
}

# The views, as buttons, and the way to Issued and forecast on Reports.
nl_m_sets <- function(now) tags$div(class = "nl-sets", role = "group", `aria-label` = "Rows", lapply(NL_M_SETS, function(k) tags$button(type = "button", `data-nl-x` = paste0("set|", k), `aria-pressed` = if (k == now) "true" else "false", k)), tags$button(type = "button", `data-nl-rep` = "issued", NL_F_SET))

# ---- What it looks like ------------------------------------------------------------------------------------------------------------------

nl_messages_css <- function() r"---(
.nl-m-chart { padding: 6px var(--nl-side) 22px; } .nl-m-cols { display: flex; align-items: flex-end; gap: 4px; height: 124px; border-bottom: 2px solid var(--nl-ink); } .nl.nl-x .nl-m-cols button { flex: 1; min-width: 0; min-height: 0; height: 100%; border: 0; border-radius: 0; padding: 0; background: none; display: flex; flex-direction: column; justify-content: flex-end; cursor: pointer; } .nl.nl-x .nl-m-cols button:hover { background: var(--nl-tint); } .nl.nl-x .nl-m-cols button[aria-pressed="true"] { background: var(--nl-tint); box-shadow: 0 0 0 2px var(--nl-ink); } .nl-m-cols i { display: block; }
.nl-m :is(.l1) { background: #C2202A; } .nl-m .l2 { background: #E8604A; } .nl-m .l3 { background: #F0902B; } .nl-m .l4 { background: #A9B5C2; } .nl-m-ax { display: flex; justify-content: space-between; gap: 8px 20px; font-size: 14px; margin-top: 6px; } .nl-m-ax .k { display: flex; gap: 16px; color: var(--nl-soft); } .nl-m-ax .k i { display: inline-block; width: 12px; height: 12px; margin-right: 6px; }
.nl .nl-m h2.nl-m-day { font-size: 21px; margin: 0 var(--nl-side); padding: 26px 0 8px; border-bottom: 2px solid var(--nl-ink); }
.nl .nl-m details { margin: 0 var(--nl-side); border-bottom: 1px solid var(--nl-rule); } .nl .nl-m details summary { display: grid; grid-template-columns: 56px 104px 330px minmax(0, 1fr) 20px; gap: 18px; align-items: center; padding: 12px 0; font-weight: 400; text-decoration: none; list-style: none; cursor: pointer; } .nl-m summary::-webkit-details-marker { display: none; } .nl-m summary::after { content: "+"; font-size: 24px; line-height: 1; } .nl-m details[open] summary::after { content: "\2212"; } .nl .nl-m summary:hover { background: color-mix(in srgb, var(--nl-tint) 55%, transparent); }
.nl-m summary b { font-weight: 600; } .nl-m small { display: block; font-size: 15px; color: var(--nl-soft); } .nl-m .one { color: var(--nl-soft); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; } .nl-m details[open] .one { visibility: hidden; } .nl-m .nl-tag { padding: 4px 10px; } .nl-m .nl-tag.v4 { background: var(--nl-tint); color: var(--nl-ink); }
.nl-m .body { padding: 2px 0 24px 196px; max-width: 980px; } .nl .nl-m .body p { margin: 0 0 12px; } .nl-m mark { background: #FFE98A; color: #0B2545; padding: 1px 3px; } .nl .nl-m .body p.k { font-size: 15px; color: var(--nl-soft); } .nl-m .lk { display: flex; flex-wrap: wrap; gap: 8px 24px; }
.nl.nl-x button.nl-link { font: inherit; border: 0; background: none; color: inherit; padding: 0; min-height: 24px; text-align: left; text-decoration: underline; text-underline-offset: 3px; cursor: pointer; } .nl.nl-x th button.nl-link { font-weight: 600; }
.nl-m-one { padding: 2px var(--nl-side) 10px; } .nl .nl-m-one h2 { font-size: 30px; margin: 10px 0 2px; } .nl .nl-m-one p { margin: 0 0 14px; color: var(--nl-soft); } .nl-m-step { display: grid; grid-template-columns: 90px minmax(0, 1fr); font-size: 15px; } .nl-m-step .y { position: relative; height: 112px; } .nl-m-step .y span { position: absolute; transform: translateY(-50%); } .nl-m-step .p { position: relative; height: 112px; border-bottom: 2px solid var(--nl-ink); } .nl-m-step .p > * { position: absolute; } .nl-m-step .g { left: 0; right: 0; border-top: 1px solid var(--nl-rule); } .nl-m-step .s { bottom: 0; min-width: 3px; } .nl-m-step .o { width: 12px; height: 12px; margin: 0 0 -7px -6px; bottom: 0; border: 2px solid var(--nl-ink); border-radius: 50%; background: var(--nl-bg); } .nl-m-step .nl-m-ax { grid-column: 2; margin-top: 10px; }
@media (max-width: 760px) {
  .nl-m-cols { gap: 2px; } .nl-m-chart { padding: 6px 20px 16px; } .nl-m-ax { flex-wrap: wrap; } .nl-m-ax .k { order: 3; width: 100%; } .nl .nl-m :is(h2.nl-m-day, details) { margin: 0 20px; } .nl .nl-m details summary { grid-template-columns: auto minmax(0, 1fr) 20px; gap: 6px 12px; } .nl-m .who { grid-column: 1 / 3; grid-row: 2; } .nl-m summary::after { grid-column: 3; grid-row: 1; } .nl .nl-m .one { display: none; } .nl-m .body { padding-left: 0; } .nl-m-one { padding: 2px 20px 14px; } .nl .nl-m-one h2 { font-size: 24px; } .nl-m-step { grid-template-columns: 70px minmax(0, 1fr); }
}
)---"

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `x` holds what nl_explore_server() keeps for every subject: on (a reactive, TRUE while this one is open), set, shown, find and page (a function that goes back to the
# first page). Returns finding, ui, csv, act (which takes the page's own events) and reset.
nl_messages_server <- function(input, output, session, nl, x) {
  quiet <- nl$quiet; tbl <- nl$tbl; strip <- nl$strip; app <- nl$app
  day <- reactiveVal(NULL); one <- reactiveVal(NULL); reset <- function() { day(NULL); one(NULL) }
  act <- function(what, id) if (what == "day") { day(if (identical(day(), id) || !nzchar(id)) NULL else id); x$page() } else if (what == "one") { one(if (nzchar(id)) id else NULL); day(NULL); x$page() }
  pick <- function(k) input[[k]] %||% ""; days <- reactive({ d <- suppressWarnings(as.integer(pick("nl_x_period"))); if (d %in% c(14L, 30L, 365L)) d else 14L })
  observeEvent(days(), day(NULL)); observeEvent(list(input$nl_x_level, input$nl_x_change), x$page(), ignoreInit = TRUE)
  end <- reactive(nl$then_day() %||% nl$today()); from <- reactive(nl_m_from(end(), days()))
  period <- reactive({ w <- if (days() == 365L) "twelve months" else paste(days(), "days"); if (is.null(nl$then_day())) paste("the last", w) else sprintf("the %s to %s", w, nl_day(end(), "%d %B %Y")) })
  every <- reactive(x$set() == NL_M_SETS[1L] || !is.null(one()))
  names_of <- function(code, other = NA_character_) { ex <- nl$exposure(); v <- if (is.null(ex)) rep(NA_character_, length(code)) else as.character(ex$area_name[match(code, ex$area_id)]); v <- ifelse(is.na(v), other, v); strip(ifelse(is.na(v) | !nzchar(v), code, v)) }
  forums <- function(code) { f <- nl$forum_of(); if (is.null(f)) rep(NA_character_, length(code)) else unname(f[code]) }

  # ---- the rows
  raw <- reactive({ req(x$on()); app$data_version(); l <- tbl(fetch_message_log(from(), end())); f <- tbl(fetch_message_file(from(), end())); s <- tbl(fetch_message_span()); start <- if (is.null(s) || nrow(s) == 0L) NA else s$log_start[1L]; stop <- if (is.null(s) || nrow(s) == 0L) NA else s$file_end[1L]
    r <- if (is.null(l) && is.null(f)) NULL else nl_m_rows(l, f, start); if (!is.null(r)) { r$name <- names_of(r$code, r$name); r$forum <- forums(r$code) }
    list(rows = r, log = !is.null(l), file = !is.null(f), start = as_utc(start), stop = as_utc(stop)) })
  worded <- reactive({ w <- message_words(x$find()); if (nchar(w) < 3L) return(character()); s <- tbl(fetch_message_search(w, from())); if (is.null(s)) NULL else s$log_id })      # NULL when the wording could not be searched
  msgs <- reactive({ r <- raw()$rows; if (is.null(r)) return(NULL); k <- rep(TRUE, nrow(r)); w <- tolower(trimws(x$find())); lv <- pick("nl_x_level"); ch <- pick("nl_x_change")
    if (!is.null(one())) k <- r$code == one() else { if (nzchar(w)) k <- k & (grepl(w, tolower(paste(r$name, r$code)), fixed = TRUE) | (!is.na(r$id) & r$id %in% worded())); if (nzchar(pick("nl_x_lrf"))) k <- k & r$forum %in% pick("nl_x_lrf") }
    if (nzchar(lv)) k <- k & r$level == as.integer(lv); if (nzchar(ch)) k <- k & (r$change == "Wording updated") == (ch == "wording"); r[k, , drop = FALSE] })
  eps_raw <- reactive({ req(x$on()); app$data_version(); a <- as.POSIXct(format(from()), tz = "UTC"); b <- as.POSIXct(format(end() + 1L), tz = "UTC"); e <- tbl(fetch_issued_between(a, b)); if (is.null(e)) return(NULL); e <- as.data.frame(e); e$at <- as_utc(e$start_time); e <- e[e$at >= a & e$at < b, , drop = FALSE]
    n <- tbl(fetch_forecast_notice(from(), end())); i <- if (is.null(n)) rep(NA_integer_, nrow(e)) else match(e$episode_id, n$episode_id); first <- if (is.null(n)) rep(as.Date(NA), nrow(e)) else as.Date(n$first_cover)[i]
    level <- ifelse(e$had_severe %in% TRUE | e$peak_level %in% "severe_flood_warning", 1L, ifelse(e$peak_level %in% "flood_warning" | (is.na(e$peak_level) & e$ea_area_type == "flood_warning"), 2L, 3L)); fin <- as_utc(e$end_time)
    r <- data.frame(code = e$ea_area_code, name = names_of(e$ea_area_code, e$ea_area_name), forum = forums(e$ea_area_code), kind = ifelse(e$ea_area_type == "flood_warning", "Warning area", "Alert area"), level = level, at = e$at, end = fin, stale = e$stale_open %in% TRUE, stringsAsFactors = FALSE)
    r$hours <- as.numeric(difftime(ifelse(is.na(r$end), nl_utc(), r$end), as.numeric(r$at), units = "secs")) / 3600; r$hours[r$stale] <- NA; r$ahead <- as.integer(as.Date(r$at) - first); r$known <- !is.na(i); r$notice <- nl_m_notice(as.Date(r$at), first, r$known); r[order(-as.numeric(r$at), r$name), , drop = FALSE] })
  eps <- reactive({ r <- eps_raw(); if (is.null(r)) return(NULL); w <- tolower(trimws(x$find())); k <- rep(TRUE, nrow(r)); if (nzchar(w)) k <- k & grepl(w, tolower(paste(r$name, r$code)), fixed = TRUE); if (nzchar(pick("nl_x_lrf"))) k <- k & r$forum %in% pick("nl_x_lrf"); if (nzchar(pick("nl_x_level"))) k <- k & r$level == as.integer(pick("nl_x_level")); r[k, , drop = FALSE] })
  now_rows <- reactive({ r <- if (every()) msgs() else eps(); if (is.null(r) || is.null(day())) r else r[nl_m_bin(r$at, days()) == day(), , drop = FALSE] })

  # ---- the words
  gaps <- reactive({ v <- raw(); a <- as.POSIXct(format(from()), tz = "UTC"); when <- function(t) nl_day(as.Date(t), "%d %B %Y"); needs <- is.na(v$start) || v$start > a      # does the period reach back before the log?
    c(if (!v$log) "The live record of messages could not be read, so recent messages are missing.", if (!v$file && needs) "The older messages could not be read, so there may have been more.",
      if (v$log && v$file && needs && !is.na(v$start) && !is.na(v$stop) && v$stop < v$start - 86400) sprintf("No message is held between %s and %s, when the live record began.", when(max(v$stop, a)), when(v$start)),
      if (v$log && needs && !is.na(v$start)) sprintf("The wording is held from %s, when the live record began. Before that only the time and level are.", when(v$start)), if (is.null(worded())) "The wording could not be searched, so this is a search of names only.") })
  finding <- reactive({
    r <- if (every()) msgs() else eps(); if (is.null(r)) return(if (every()) "The messages could not be read. Some may have been sent." else "The alerts and warnings issued could not be read. Some may have been."); n <- nrow(r); part <- every() && !(raw()$log)
    if (n == 0L) return(if (part) "The live record of messages could not be read. Some may have been sent." else sprintf("No %s in %s matches these filters.", if (every()) "message" else "alert or warning", period()))
    if (!is.null(one())) return(sprintf("%s for %s in %s.", nl_cap(paste(nl_word(n), nl_plural(n, "message"))), names_of(one(), r$name[1L]), period()))
    if (every()) { s <- sum(r$change == "Raised to severe" | (r$change == "Issued" & r$level == 1L)); a <- length(unique(r$code)); return(paste0(sprintf("%s in %s, for %s.", nl_cap(paste(nl_num(n), nl_plural(n, "message"))), period(), paste(nl_num(a), nl_plural(a, "target area"))), if (s > 0L) sprintf(" %s raised a warning to severe.", nl_cap(nl_word(s))), if (part) " The live record could not be read, so recent messages are missing.")) }
    k <- sum(r$known); paste0(sprintf("%s issued in %s.", paste(nl_num(n), nl_plural(n, "alert or warning", "alerts and warnings")), period()), if (k > 0L) { g <- sum(r$known & r$ahead >= 1L, na.rm = TRUE); sprintf(" The forecast gave notice, a day or more ahead, of %s.", if (g == 0L) "none" else if (k < n) sprintf("%s of the %s worked out", nl_num(g), nl_num(k)) else if (g == n) (if (n == 1L) "it" else "them all") else paste(nl_word(g), "of them")) } else " How much notice the forecast gave is not worked out.")
  })

  # ---- the page
  stamp <- function(t) sub(", 0", ", ", format(nl_utc(t), "%H:%M, %d %b", tz = "UTC")); button <- function(ev, ...) tags$button(type = "button", class = "nl-link", `data-nl-x` = ev, ...); tag <- function(l) tags$span(class = paste0("nl-tag v", l), NL_M_LEVEL[l])
  chart <- function(r) { b <- nl_m_bins(end(), days()); m <- table(factor(nl_m_bin(r$at, days()), levels = b), factor(r$level, levels = 1:4)); top <- max(1, rowSums(m)); nm <- nl_m_bin_name(b)
    tags$div(class = "nl-m-chart", tags$div(class = "nl-m-cols", role = "group", `aria-label` = if (days() == 365L) "Months" else "Days", lapply(seq_along(b), function(i) tags$button(type = "button", `data-nl-x` = paste0("day|", b[i]), `aria-pressed` = if (identical(day(), b[i])) "true" else "false", `aria-label` = sprintf("%s, %d", nm[i], sum(m[i, ])), title = sprintf("%s: %s", nm[i], if (sum(m[i, ]) == 0L) "none" else { l <- c(3:1, 4L); l <- l[m[i, l] > 0L]; paste(m[i, l], tolower(NL_M_LEVEL[l]), collapse = ", ") }),
        lapply(which(m[i, ] > 0L), function(l) tags$i(class = paste0("l", l), style = sprintf("height:%.2f%%", 100 * m[i, l] / top)))))),
      tags$div(class = "nl-m-ax", tags$span(nm[1L]), tags$span(class = "k", lapply(if (every()) c(3:1, 4L) else 3:1, function(l) tags$span(tags$i(class = paste0("l", l)), NL_M_LEVEL[l]))), tags$span(nm[length(nm)]))) }
  steps <- function() { a <- as.POSIXct(format(from()), tz = "UTC"); live <- is.null(nl$then_day()); z <- if (live) nl_utc() else as.POSIXct(format(end() + 1L), tz = "UTC"); r <- raw()$rows; r <- r[r$code == one() & r$at >= a & r$at <= z, , drop = FALSE]; s <- nl_m_steps(r, a, z, nl_x_levels(nl$inforce(), one())); w <- as.numeric(z) - as.numeric(a); pc <- function(t) sprintf("%.2f%%", 100 * (as.numeric(t) - as.numeric(a)) / w); y <- c(8, 40, 72)
    tags$div(class = "nl-m-step", role = "img", `aria-label` = "The level in force over the period", tags$div(class = "y", lapply(1:3, function(l) tags$span(style = sprintf("top:%dpx", y[l]), NL_M_LEVEL[l]))),
      tags$div(class = "p", lapply(y, function(v) tags$i(class = "g", style = sprintf("top:%dpx", v))), lapply(seq_len(nrow(s)), function(i) tags$i(class = paste0("s l", s$level[i]), style = sprintf("left:%s;width:%.2f%%;top:%dpx", pc(s$from[i]), 100 * (s$to[i] - s$from[i]) / w, y[s$level[i]]))), lapply(as.numeric(r$at), function(t) tags$i(class = "o", style = paste0("left:", pc(t))))),
      tags$div(class = "nl-m-ax", tags$span(nl_day(from(), "%d %B")), tags$span(if (live) "Now" else paste("End of", nl_day(end(), "%d %B"))))) }
  texts <- function(ids) { ids <- ids[!is.na(ids)]; if (length(ids) == 0L) return(data.frame(log_id = character(), message = character(), prev_message = character())); p <- lapply(split(ids, ceiling(seq_along(ids) / 500)), function(k) tbl(fetch_message_text(k))); if (any(vapply(p, is.null, logical(1)))) NULL else as.data.frame(rbindlist(p)) }
  message_ui <- function(r, tx) {
    w <- if (is.null(tx) || is.na(r$id)) NA_character_ else tx$message[match(r$id, tx$log_id)]; has <- !is.na(w) && nzchar(trimws(w)); old <- if (has && !(r$change %in% "Issued") && r$level < 4L) tx$prev_message[match(r$id, tx$log_id)] else NA_character_
    s <- if (has) nl_m_sentences(w, old) else NULL; new <- has && any(s$new) && !all(s$new); first <- if (has) (if (new) s$text[s$new][1L] else s$text[1L]) else if (!is.na(r$id) && is.null(tx)) "Wording not read" else if (r$worded) "No wording was given" else "Wording not held"
    say <- if (has) tagList(lapply(split(s, s$para), function(p) tags$p(lapply(seq_len(nrow(p)), function(i) tagList(if (new && p$new[i]) tags$mark(p$text[i]) else p$text[i], " ")))), if (new) tags$p(class = "k", "Marked: new since the message before.")) else tags$p(switch(first, `Wording not read` = "The wording could not be read.", `No wording was given` = "This message came with no wording.", if (is.na(r$id)) "Only the time and level are held for this message. The wording is held from when the live record began." else "It left the live record without a last message."))
    tags$details(tags$summary(tags$span(clock(r$at)), tags$span(tag(r$level)), tags$span(class = "who", tags$b(r$name), tags$small(paste(c(r$change, if (!is.na(r$forum)) r$forum), collapse = ", "))), tags$span(class = "one", first)), tags$div(class = "body", say, tags$div(class = "lk", tags$a(href = "#", `data-nl-go` = paste0("area|", r$code), "Open the target area"), if (is.null(one())) button(paste0("one|", r$code), "All its messages"))))
  }
  clock <- function(t) format(nl_utc(t), "%H:%M", tz = "UTC")
  ui <- reactive({
    r <- if (every()) msgs() else eps(); unit <- if (days() == 365L) "month" else "day"; sets <- nl_m_sets(x$set())
    if (is.null(r)) return(tagList(if (is.null(one())) tags$div(class = "nl-x-bar", sets) else button("one|", "Every target area"), tags$p(class = "nl-x-note", finding())))
    head <- if (is.null(one())) tagList(tags$div(class = "nl-x-bar", sets, tags$span(class = "nl-soft", if (is.null(day())) sprintf("Select a %s to see only that %s.", unit, unit) else tagList(nl_m_bin_name(day()), " only. ", button("day|", "Show the whole period")))), chart(r))
      else { lv <- nl_x_levels(nl$inforce(), one()); fo <- forums(one()); all <- raw()$rows; tags$div(class = "nl-m-one", button("one|", "Every target area"), tags$h2(names_of(one(), all$name[match(one(), all$code)])), tags$p(paste0(if (is.na(fo)) "" else paste0(fo, ". "), if (is.na(lv)) "What is in force could not be read." else c("Severe flood warning in force.", "Flood warning in force.", "Flood alert in force.", "Nothing in force.")[lv], " Each ring is a message.")), steps()) }
    r <- now_rows(); n <- nrow(r); k <- utils::head(r, x$shown()); notes <- if (every()) gaps() else c("Forecast notice is how long before the alert or warning a flood guidance statement first showed Low risk or higher over that target area.", if (any(r$stale)) "Where no end is recorded, the time in force is not known.")
    body <- if (n == 0L) tags$p(class = "nl-x-note", "Nothing matches these filters.") else if (every()) { tx <- texts(k$id); d <- nl_day(as.Date(k$at)); lapply(seq_len(nrow(k)), function(i) tagList(if (i == 1L || d[i] != d[i - 1L]) tags$h2(class = "nl-m-day", d[i]), message_ui(k[i, ], tx))) }
      else { td <- function(l, ..., num = FALSE) tags$td(class = if (num) "n", `data-l` = l, ...); tags$div(class = "nl-x-wrap", tags$table(class = "nl-x-main", tags$thead(tags$tr(lapply(c("Target area", "Highest level", "Issued", "Ended"), function(h) tags$th(scope = "col", h)), tags$th(scope = "col", class = "n", "In force for"), tags$th(scope = "col", "Forecast notice"))),
        tags$tbody(lapply(seq_len(nrow(k)), function(i) tags$tr(tags$th(scope = "row", button(paste0("one|", k$code[i]), k$name[i]), tags$small(paste(c(k$kind[i], if (!is.na(k$forum[i])) paste("in", k$forum[i])), collapse = " "))), td("Highest level", tag(k$level[i])), td("Issued", stamp(k$at[i])), td("Ended", if (!is.na(k$end[i])) stamp(k$end[i]) else if (k$stale[i]) "No end recorded" else tags$strong("Still in force")), td("In force for", nl_m_hours(k$hours[i]), num = TRUE), td("Forecast notice", k$notice[i])))))) }
    tagList(head, body, if (n > nrow(k)) tags$button(type = "button", class = "nl-more", `data-nl-x` = "more|", sprintf("Show %d more of %s", min(NL_X_PAGE, n - nrow(k)), nl_num(n))), tags$p(class = "nl-x-note", paste(notes, collapse = " ")))
  })
  csv <- function() { r <- now_rows(); if (is.null(r)) return(data.frame(Note = finding())); at <- function(t) format(nl_utc(t), "%Y-%m-%d %H:%M", tz = "UTC")
    if (!every()) return(data.frame(`Target area` = r$name, Code = r$code, Kind = r$kind, LRF = r$forum, `Highest level` = NL_M_LEVEL[r$level], `Issued, UTC` = at(r$at), `Ended, UTC` = ifelse(is.na(r$end), ifelse(r$stale, "No end recorded", "Still in force"), at(r$end)), `Hours in force` = round(r$hours, 1), `Forecast notice` = r$notice, check.names = FALSE, stringsAsFactors = FALSE))
    ids <- r$id[!is.na(r$id)]; tx <- if (length(ids) > NL_M_TEXT) NULL else texts(ids); w <- if (is.null(tx)) ifelse(is.na(r$id), "Not held", if (length(ids) > NL_M_TEXT) "Too many to include: choose a shorter period" else "Not read") else { v <- tx$message[match(r$id, tx$log_id)]; ifelse(is.na(v), "Not held", v) }
    data.frame(`Time, UTC` = at(r$at), `Target area` = r$name, Code = r$code, LRF = r$forum, Level = NL_M_LEVEL[r$level], Change = r$change, Wording = w, check.names = FALSE, stringsAsFactors = FALSE) }
  list(finding = finding, ui = ui, csv = csv, act = act, reset = reset)
}
