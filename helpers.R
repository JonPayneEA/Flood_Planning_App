# =============================================================================
# helpers.R
# Pure functions used by app_server.R. No Shiny, no database, no globals beyond
# the constants in global.R (RANK_HEX, RANK_LABELS), so each can be unit
# tested on plain data. Sourced by app.R after global.R.
# =============================================================================


# -----------------------------------------------------------------------------
# rank_fill()
#
# Fill colour for a forecast risk rank (0 none to 4 High). Anything missing
# or out of range reads as "none".
# -----------------------------------------------------------------------------

rank_fill <- function(rank) {
  r <- suppressWarnings(as.integer(rank))
  r[is.na(r) | r < 0L | r > 4L] <- 0L
  unname(RANK_HEX[r + 1L])
}


# -----------------------------------------------------------------------------
# risk_layer_popup()
#
# One popup string per row of the constituency risk layer. Every value that
# comes from the warehouse is HTML-escaped: names and MPs are free text.
# -----------------------------------------------------------------------------

risk_layer_popup <- function(shape) {
  esc <- htmltools::htmlEscape
  r   <- suppressWarnings(as.integer(shape$fgs_worst_rank))
  r[is.na(r) | r < 0L | r > 4L] <- 0L
  mp  <- ifelse(is.na(shape$mp_name), "vacant or unmatched", esc(shape$mp_name))
  warn_bits <- function(n, label) ifelse(n > 0L, paste0(n, " ", label), "")
  inforce <- paste0(warn_bits(shape$severe_warnings, "severe warning(s)"), " ",
                    warn_bits(shape$warnings,        "warning(s)"), " ",
                    warn_bits(shape$alerts,          "alert(s)"))
  inforce <- trimws(gsub("\\s+", " ", inforce))
  paste0(
    "<strong>", esc(shape$constituency_name), "</strong><br>",
    "Forecast: ", RANK_LABELS[r + 1L],
    " (", esc(shape$fgs_worst_date), "; ", esc(shape$fgs_worst_sources), ")",
    ifelse(as.logical(shape$fgs_escalated), " <em>escalated</em>", ""), "<br>",
    "In force: ", ifelse(nzchar(inforce), inforce, "none"), "<br>",
    "MP: ", mp
  )
}


# -----------------------------------------------------------------------------
# parse_utc()
#
# ISO-8601 timestamp string (with T, optional offset or Z) to POSIXct UTC.
# Returns NA for anything unparseable, never an error.
# -----------------------------------------------------------------------------

parse_utc <- function(x) {
  x <- sub(" ", "T", substr(as.character(x), 1L, 19L), fixed = TRUE)
  x <- ifelse(nchar(x) == 10L, paste0(x, "T00:00:00"), x)       # a bare date is midnight
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

# as_utc(): a statement time from the warehouse as POSIXct, whatever form it
# arrives in. The warehouse can hand back text ("2026-10-15T09:30:00"), and
# as.POSIXct() on ISO text with a "T" silently drops the time and returns
# midnight, which is how a 09:30 statement was shown as 00:00. Always use this.
as_utc <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (inherits(x, "Date"))    return(as.POSIXct(format(x), tz = "UTC"))
  parse_utc(x)
}

# fmt_statement_time(): "Thu 15 Oct 09:30", or a calm "unknown time" if the
# value cannot be read. The time is UTC, like every time in the app, and is
# never moved to the summer clock.
fmt_statement_time <- function(x, format = "%a %d %b %H:%M") {
  t <- as_utc(x)
  ifelse(is.na(t), "unknown time", base::format(t, format))
}


# -----------------------------------------------------------------------------
# group_statement_choices()   POC-ONLY: remove with the look-back picker.
#
# Choices for the look-back picker, older statements only. A day with several
# statements becomes a group headed "Thu 02 Oct (3 statements)", so a busy day
# reads as one block. A day with one statement stays a flat entry.
# -----------------------------------------------------------------------------
group_statement_choices <- function(older) {
  if (nrow(older) == 0L) return(list())
  t    <- as_utc(older$issued_at)
  day  <- ifelse(is.na(t), "unknown date", base::format(t, "%a %d %b"))
  lab  <- sprintf("%s (#%d)", fmt_statement_time(older$issued_at), older$statement_id)
  ids  <- as.character(older$statement_id)
  out  <- list()
  for (d in unique(day)) {
    k <- which(day == d)
    if (length(k) == 1L) out[[lab[k]]] <- ids[k]
    else out[[sprintf("%s (%d statements)", d, length(k))]] <- setNames(ids[k], lab[k])
  }
  out
}


# -----------------------------------------------------------------------------
# stale_status()
#
# Decide what the stale-data banner should say, from the pipeline_health
# table (check_name, status, value, detail, checked_at).
#
# Returns list(level, message). level is one of:
#   "ok"      nothing to show
#   "warn"    one or more checks need attention
#   "fail"    one or more checks are failing
#   "stale"   the health table itself has stopped updating, so the pipeline
#             may not be running at all (the quiet failure)
#   "unknown" the health table could not be read
# Precedence: unknown, then stale, then fail, then warn. "info" is not a
# problem and never raises a banner.
# -----------------------------------------------------------------------------

# Checks about side features. They show in the pipeline status panel but never raise the app-wide banner, so a feature that is not running (rapid flood
# guidance, say) cannot put a warning on every page.
OPTIONAL_HEALTH_CHECKS <- c("rfg_uncounted")

stale_status <- function(health, now = Sys.time(), stale_hours = 3) {
  if (is.null(health) || nrow(health) == 0L) {
    return(list(level = "unknown",
                message = "Pipeline health could not be read. Figures may be out of date."))
  }

  health  <- as.data.frame(health, stringsAsFactors = FALSE)
  checks  <- health[health$check_name != "overall", , drop = FALSE]
  overall <- health[health$check_name == "overall", , drop = FALSE]

  stamp <- parse_utc(if (nrow(overall) > 0L) overall$checked_at[1L] else max(health$checked_at))
  if (!is.na(stamp)) {
    age <- as.numeric(difftime(now, stamp, units = "hours"))
    if (age > stale_hours) {
      return(list(level = "stale", message = sprintf(
        "Pipeline health has not updated for %.0f hours (last at %s UTC). The pipeline may have stopped, so figures may be out of date.",
        age, format(stamp, "%Y-%m-%d %H:%M"))))
    }
  }

  checks  <- checks[!(checks$check_name %in% OPTIONAL_HEALTH_CHECKS), , drop = FALSE]
  failing <- checks$check_name[checks$status == "fail"]
  warning <- checks$check_name[checks$status == "warn"]
  if (length(failing) > 0L) {
    return(list(level = "fail", message = sprintf(
      "Pipeline checks failing: %s. Figures may be out of date.", paste(failing, collapse = ", "))))
  }
  if (nrow(overall) > 0L && overall$status[1L] == "fail") {
    return(list(level = "fail", message = "Pipeline reports a failure. Figures may be out of date."))
  }
  if (length(warning) > 0L) {
    return(list(level = "warn", message = sprintf(
      "Pipeline checks need attention: %s.", paste(warning, collapse = ", "))))
  }
  list(level = "ok", message = "")
}


# -----------------------------------------------------------------------------
# choose_selected_statement()
#
# Which statement the picker should show after the list is (re)loaded.
#   choices      named character vector of statement ids, newest first
#   current      what the picker shows now (NULL on a fresh session)
#   prev_newest  the newest id the session knew about before this load
#                (NULL on the first load)
#   keep_selected  FALSE forces the newest
# A user on the newest statement follows to the new newest. A user who chose an
# older one stays on it. A restored bookmark (prev_newest NULL) is kept.
# -----------------------------------------------------------------------------

choose_selected_statement <- function(choices, current, prev_newest, keep_selected = TRUE) {
  newest <- unname(choices[1L])
  if (!keep_selected || is.null(current) || !(current %in% choices)) return(newest)
  if (!is.null(prev_newest) && identical(current, prev_newest)) return(newest)
  current
}


# -----------------------------------------------------------------------------
# summarise_changes()
#
# The pipeline stores one row per constituency, forecast day and flood source.
# People talk about a constituency ("Carlisle went from Medium to High on
# Friday"), so this reduces the rows to one per constituency: its highest new
# risk, whether that was a rise or a fall, and how many other cells changed.
# Rises come first. Used by the changes strip and the Overview.
# -----------------------------------------------------------------------------

summarise_changes <- function(ch) {
  empty <- data.table::data.table(
    constituency_id = character(), constituency_name = character(), forecast_date = character(),
    source = character(), previous_rank = integer(), new_rank = integer(), up = logical(), n_cells = integer())
  if (is.null(ch) || nrow(ch) == 0L) return(empty)
  ch <- data.table::as.data.table(ch)
  per <- ch[order(-new_rank, forecast_date)][, list(
    constituency_name = constituency_name[1L],
    forecast_date     = as.character(forecast_date[1L]),
    source            = source[1L],
    previous_rank     = previous_rank[1L],
    new_rank          = new_rank[1L],
    up                = change_type[1L] %in% c("new", "escalated"),
    n_cells           = .N
  ), by = constituency_id]
  per[order(-up, -new_rank, constituency_name)]
}


# -----------------------------------------------------------------------------
# no_change_message()
#
# Said when the changes table holds no rows for a statement. The pipeline stores
# differences only, so no rows means every constituency, day and source holds
# the same risk as in the statement before. A calm "nothing moved" is a result,
# so it names the statement it was compared with. `recent` is the statement
# list, newest first. With no earlier statement in it, nothing was compared.
# `log` (fetch_changes_log) says whether job 18 really made the comparison.
# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------
# headline_counts_message()
#
# The day-by-day comparison only covers days both statements share, so a forecast
# that sits on a day that has rolled off shows no change there. "30 constituencies
# at Very Low yesterday, none today" is still a real change in the forecast, so job
# 18 also logs how many constituencies each statement flags over all five of its own
# days. This turns that log row into one line. NULL when the log, or those columns
# (an older pipeline), are not there. `n_changes` is the number of day-by-day
# changes found: when it is zero and the counts differ, the line says why.
# -----------------------------------------------------------------------------
headline_counts_message <- function(log, n_changes = NA_integer_) {
  need <- c("flagged_previous", "flagged_new", "medium_plus_previous", "medium_plus_new")
  if (is.null(log) || nrow(log) == 0L || !all(c(need, "previous_statement_id") %in% names(log))) return(NULL)
  lg <- log[1L]
  v  <- vapply(need, function(n) suppressWarnings(as.integer(lg[[n]])), integer(1))
  if (anyNA(v)) return(NULL)
  num  <- function(x) if (x == 0L) "none" else as.character(x)
  text <- sprintf("Constituencies with a forecast risk: %s in statement #%s, %s in this one. At Medium or above: %s and %s.",
                  num(v[["flagged_previous"]]), lg$previous_statement_id, num(v[["flagged_new"]]),
                  num(v[["medium_plus_previous"]]), num(v[["medium_plus_new"]]))
  differs <- v[["flagged_previous"]] != v[["flagged_new"]] || v[["medium_plus_previous"]] != v[["medium_plus_new"]]
  if (isTRUE(n_changes == 0L) && differs)
    text <- paste(text, "The difference is on days this statement no longer covers, so no individual change is listed.")
  text
}


no_change_message <- function(recent, statement_id, log = NULL) {
  none <- "No earlier statement to compare with, so no changes are recorded."
  if (is.null(recent) || nrow(recent) == 0L || is.null(statement_id)) return(none)
  pos <- match(as.character(statement_id), as.character(recent$statement_id))
  if (is.na(pos) || pos >= nrow(recent)) return(none)
  prev <- recent[pos + 1L]
  # `log` is job 18's record of the comparison: NULL when that table is not
  # there to ask, no rows when 18 has not compared this statement yet.
  if (!is.null(log)) {
    if (nrow(log) == 0L)
      return(sprintf("Not yet compared with statement #%s. Notebook 18 has not run for this statement.", prev$statement_id))
    lg <- log[1L]
    if (identical(as.character(lg$status), "no_shared_days"))
      return(sprintf("Not compared: this statement and #%s share no forecast days.", lg$previous_statement_id))
    days <- if (!is.na(lg$days_compared_from) && !is.na(lg$days_compared_to))
      sprintf(", %s to %s", format(as.Date(lg$days_compared_from), "%a %d"), format(as.Date(lg$days_compared_to), "%a %d")) else ""
    return(sprintf("No change since statement #%s (issued %s%s). Every constituency, day and source holds the same risk.",
                   lg$previous_statement_id, fmt_statement_time(lg$previous_issued_at), days))
  }
  sprintf("No change since statement #%s (issued %s). Every constituency, day and source holds the same risk.",
          prev$statement_id, fmt_statement_time(prev$issued_at))
}


# -----------------------------------------------------------------------------
# with_layer_guard()
#
# Runs one map layer's drawing code so that its "busy" flag is ALWAYS cleared,
# whichever way it ends: normally, by an early return(), by req() halting
# silently, or by an error. Before this, each layer cleared its flag on its last
# line, so any error in the query or the geometry parse left the spinner on the
# map forever, and the reason only reached the R console. Now the flag clears
# and a real error is shown to the user.
#
#   label   the layer's name, for the message
#   busy    the layer's reactiveVal flag
#   expr    the drawing code (return() inside it returns from the caller)
#   notify  how to tell the user; a function of one string
# -----------------------------------------------------------------------------

with_layer_guard <- function(label, busy, expr, notify = function(msg) invisible(NULL)) {
  tryCatch(
    expr,
    error = function(e) {
      if (inherits(e, "shiny.silent.error")) return(invisible(NULL))   # req(): not a failure
      msg <- sprintf("The %s layer could not be drawn: %s", label, conditionMessage(e))
      message(sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), msg))
      notify(msg)
      invisible(NULL)
    },
    finally = busy(FALSE)
  )
}


# -----------------------------------------------------------------------------
# notification_id()
#
# A pop-up with an id REPLACES an earlier pop-up with the same id, where one without an id
# stacks. A layer that fails on every filter change used to pile up a new red box each time.
# The id comes from the message's opening words, so the same failure shows once and a
# different failure still gets its own box.
# -----------------------------------------------------------------------------

notification_id <- function(msg, prefix = "note_") {
  paste0(prefix, substr(gsub("[^A-Za-z]", "", as.character(msg)[1L]), 1L, 30L))
}


# -----------------------------------------------------------------------------
# in_nations()
#
# Which constituencies are in the chosen nations. A constituency's ID is its ONS code, and its
# first three characters give the nation (E14 England, W07 Wales, S14 Scotland, N06 Northern
# Ireland). An ID that starts with none of the known nation codes (the demonstration's, or
# anything unexpected) is always kept, so such data is never hidden by the filter. No chosen
# nation means all of them.
# -----------------------------------------------------------------------------

in_nations <- function(ids, codes, known = c("E14", "W07", "S14", "N06")) {
  ids <- as.character(ids)
  if (length(codes) == 0L) return(rep(TRUE, length(ids)))
  prefix <- substr(ids, 1L, 3L)
  !(prefix %in% known) | prefix %in% codes
}


# -----------------------------------------------------------------------------
# Exports tab: the three tables people take away. Pure functions, so the columns and the
# row rules are tested without a session. Each returns a data.table with readable column names.
# -----------------------------------------------------------------------------

# The nation a constituency belongs to, from its ONS code ("" for an id that has none, such as the demonstration's).
nation_label <- function(ids) {
  p <- substr(as.character(ids), 1L, 3L)
  out <- c(E14 = "England", W07 = "Wales", S14 = "Scotland", N06 = "Northern Ireland")[p]
  unname(ifelse(is.na(out), "", out))
}

# Flood warning and flood alert areas linked to constituencies. `links` is fetch_area_constituency_links(): one row per area
# and constituency, with the share of the area (0 to 1) that lies in the constituency. By default only overlaps at or above the
# app's minimum (TARGET_AREA_MIN_PCT, as Warning history uses); include_all keeps every overlap, slivers too.
exp_links_table <- function(links, include_all = FALSE, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(links) || nrow(links) == 0L) return(data.table::data.table())
  d <- data.table::as.data.table(links)
  if (!isTRUE(include_all)) d <- d[!is.na(share_of_area_in_constituency) & share_of_area_in_constituency >= min_pct]
  d[order(area_kind, ea_area_name, -share_of_area_in_constituency, constituency_name), .(
    `Area code` = ea_area_code, `Area name` = ea_area_name, Kind = area_kind, Type = type_text, County = county,
    `River or sea` = river_or_sea, `Constituency ID` = constituency_id, Constituency = constituency_name,
    `Share of the area in the constituency (%)` = round(100 * share_of_area_in_constituency, 1),
    MP = mp_name, Party = mp_party, `MP email` = mp_email)]
}

# Every constituency with its MP and contact details, from the situation table (one row per constituency).
exp_constituency_table <- function(sit) {
  if (is.null(sit) || nrow(sit) == 0L) return(data.table::data.table())
  d <- data.table::as.data.table(sit)
  d[order(constituency_name), .(
    `Constituency ID` = constituency_id, Constituency = constituency_name, Nation = nation_label(constituency_id),
    MP = data.table::fifelse(is.na(mp_name), "(vacant or unmatched)", mp_name), Party = mp_party,
    Email = mp_email, Phone = mp_phone)]
}

# The briefing drafts for the latest statement as a mail-merge table: who it is for, what it says and where it stands.
# Drafts only: nothing here has been sent.
exp_email_table <- function(b) {
  if (is.null(b) || nrow(b) == 0L) return(data.table::data.table())
  d <- data.table::as.data.table(b)
  # One row per email, in a stable column order. The four fields a mail merge needs come first (constituency, recipient, subject, body); the identifiers
  # and the state of the draft follow as fields of their own, never inside the text.
  d[order(-worst_rank, constituency_name), .(
    Constituency = constituency_name, MP = mp_name, `To (MP email)` = mp_email, Subject = subject, Body = body,
    `Constituency ID` = constituency_id, Nation = nation_label(constituency_id), `Statement` = statement_id, `Worst risk` = worst_level,
    `On` = ifelse(is.na(worst_date) | !nzchar(as.character(worst_date)), "", format(as.Date(worst_date), "%Y-%m-%d")),
    Escalated = data.table::fifelse(is.na(is_escalation), "", data.table::fifelse(as.logical(is_escalation), "Yes", "No")),
    `Warning in force` = data.table::fifelse(is.na(has_active_warning), "", data.table::fifelse(as.logical(has_active_warning), "Yes", "No")),
    Status = status)]
}


# -----------------------------------------------------------------------------
# Warning history by constituency
#
# h is the output of fetch_warning_history(): one row per constituency, area and
# day of issue, with n_issued (alerts or warnings switched on that day) and
# n_severe (how many of those went on to severe). An "issue" is one episode: a
# run of an area being in force, whatever level it reached. A warning that goes
# severe and back is one issue, counted once in Warnings and once in Severe, so
# Severe is a subset of Warnings and the total is alerts plus warnings.
# -----------------------------------------------------------------------------

warning_history_window <- function(h, from, to) {
  if (is.null(h) || nrow(h) == 0L) return(h)
  h[as.Date(issued_date) >= as.Date(from) & as.Date(issued_date) <= as.Date(to)]
}

# fmt_span(): a length of time given in minutes, in the largest sensible units: "45 min", "3 h 20 min", "2 d 4 h". NA gives an empty string.
fmt_span <- function(minutes) {
  m <- as.numeric(minutes)
  vapply(m, function(x) {
    if (is.na(x)) return("")
    x <- round(x)
    if (x < 60) return(sprintf("%d min", x))
    if (x < 2880) return(sprintf("%d h %d min", x %/% 60, x %% 60))
    sprintf("%d d %d h", x %/% 1440, (x %% 1440) %/% 60)
  }, character(1))
}

# area_history_summary(): from fetch_area_history() (counts by area and day of issue), per area in the period: how many times it was issued, how many
#   reached severe, the total time in force, the mean and longest time of those that ended, and when it was last issued. Areas with no issue in
#   the period are absent. Episodes with no end message count in `issued` and `open` but not in the times. Newest-heavy areas first.
area_history_summary <- function(h, from = NULL, to = NULL) {
  empty <- data.table::data.table(ea_area_code = character(), ea_area_name = character(), kind = character(), issued = integer(), severe = integer(),
                                  total_minutes = numeric(), mean_minutes = numeric(), longest_minutes = numeric(), open = integer(), last_issued = as.Date(character()))
  if (is.null(h) || nrow(h) == 0L) return(empty)
  x <- data.table::as.data.table(h)
  d <- as.Date(x$issued_date)
  if (!is.null(from)) x <- x[d >= as.Date(from)]
  d <- as.Date(x$issued_date)
  if (!is.null(to)) x <- x[d <= as.Date(to)]
  if (nrow(x) == 0L) return(empty)
  out <- x[, list(ea_area_name = { n <- ea_area_name[!is.na(ea_area_name)]; if (length(n)) n[1L] else NA_character_ }, kind = ea_area_type[1L],
                  issued = sum(as.integer(n_issued)), severe = sum(as.integer(n_severe)),
                  total_minutes = sum(as.numeric(minutes_timed), na.rm = TRUE), n_timed = sum(as.integer(n_timed)),
                  longest_minutes = if (all(is.na(longest_minutes))) NA_real_ else max(as.numeric(longest_minutes), na.rm = TRUE),
                  open = sum(as.integer(n_open)), last_issued = max(as.Date(issued_date))), by = ea_area_code]
  out[, mean_minutes := ifelse(n_timed > 0L, total_minutes / n_timed, NA_real_)][, n_timed := NULL]
  out[is.na(ea_area_name), ea_area_name := ea_area_code]
  data.table::setcolorder(out, names(empty))
  out[order(-issued, -total_minutes, ea_area_name)]
}

# ea_area_history_summary(): from fetch_area_history(), per Environment Agency area (the feed's ea_area) in the period: how many Target Areas were issued,
#   how many alerts and warnings were issued, how many reached severe, the time in force, and when one was last issued. Areas the feed gives no EA area
#   are grouped as "Not recorded". `kind` narrows to "flood_alert" or "flood_warning". Busiest first.
EA_AREA_NOT_RECORDED <- "Not recorded"
ea_area_history_summary <- function(h, from = NULL, to = NULL, kind = "both") {
  empty <- data.table::data.table(ea_area = character(), areas = integer(), alerts = integer(), warnings = integer(), severe = integer(),
                                  total_minutes = numeric(), mean_minutes = numeric(), longest_minutes = numeric(), open = integer(), last_issued = as.Date(character()))
  if (is.null(h) || nrow(h) == 0L) return(empty)
  x <- data.table::as.data.table(h)
  if (!"ea_area" %in% names(x)) x[, ea_area := NA_character_]
  d <- as.Date(x$issued_date)
  keep <- rep(TRUE, nrow(x))
  if (!is.null(from)) keep <- keep & d >= as.Date(from)
  if (!is.null(to)) keep <- keep & d <= as.Date(to)
  if (!identical(kind, "both")) keep <- keep & x$ea_area_type == kind
  x <- x[keep]
  if (nrow(x) == 0L) return(empty)
  x[is.na(ea_area) | !nzchar(trimws(ea_area)), ea_area := EA_AREA_NOT_RECORDED]
  out <- x[, list(areas = data.table::uniqueN(ea_area_code),
                  alerts = sum(as.integer(n_issued)[ea_area_type == "flood_alert"]), warnings = sum(as.integer(n_issued)[ea_area_type == "flood_warning"]),
                  severe = sum(as.integer(n_severe)), total_minutes = sum(as.numeric(minutes_timed), na.rm = TRUE), n_timed = sum(as.integer(n_timed)),
                  longest_minutes = if (all(is.na(longest_minutes))) NA_real_ else max(as.numeric(longest_minutes), na.rm = TRUE),
                  open = sum(as.integer(n_open)), last_issued = max(as.Date(issued_date))), by = ea_area]
  out[, mean_minutes := ifelse(n_timed > 0L, total_minutes / n_timed, NA_real_)][, n_timed := NULL]
  data.table::setcolorder(out, names(empty))
  out[order(-(alerts + warnings), -total_minutes, ea_area)]
}

# add_ea_area(): the Environment Agency area that manages each row's warning or alert area, as a column "EA area" placed after the area id column, for the
#   exports and downloads. `owners` is fetch_area_owners() (area_id, ea_area). Unchanged when the owners are not available or the id column is missing.
add_ea_area <- function(d, id_col, owners, label = "EA area") {
  if (is.null(d) || nrow(d) == 0L || is.null(owners) || nrow(owners) == 0L || !(id_col %in% names(d))) return(d)
  d <- data.table::copy(data.table::as.data.table(d))
  o <- owners$ea_area[match(as.character(d[[id_col]]), owners$area_id)]
  d[, (label) := ifelse(is.na(o) | !nzchar(trimws(o)), "", trimws(o))]
  keep <- setdiff(names(d), label)
  pos <- match(id_col, keep)
  data.table::setcolorder(d, c(keep[seq_len(pos)], label, keep[-seq_len(pos)]))
  d[]
}

# area_owner_text(): "Managed by the Environment Agency's Wessex area." for one area code, from fetch_area_owners(); "" when unknown.
area_owner_text <- function(owners, area_id) {
  if (is.null(owners) || nrow(owners) == 0L) return("")
  o <- owners$ea_area[match(area_id, owners$area_id)]
  if (length(o) != 1L || is.na(o) || !nzchar(trimws(o))) return("")
  sprintf("Managed by the Environment Agency's %s area.", trimws(o))
}

warning_constituency_counts <- function(h) {
  empty <- data.table(constituency_id = character(), alerts = integer(), warnings = integer(),
                      severe = integer(), total = integer())
  if (is.null(h) || nrow(h) == 0L) return(empty)
  h[, .(alerts   = sum(as.integer(n_issued)[ea_area_type == "flood_alert"]),
        warnings = sum(as.integer(n_issued)[ea_area_type == "flood_warning"]),
        severe   = sum(as.integer(n_severe)[ea_area_type == "flood_warning"])),
    by = constituency_id][, total := alerts + warnings][order(-total, constituency_id)]
}

warning_area_counts <- function(h, constituency_id) {
  empty <- data.table(ea_area_code = character(), ea_area_name = character(), ea_area_type = character(),
                      issued = integer(), severe = integer(), last_issued = as.Date(character()))
  if (is.null(h) || nrow(h) == 0L) return(empty)
  cid <- constituency_id
  x <- h[constituency_id == cid]
  if (nrow(x) == 0L) return(empty)
  x[, .(ea_area_name = ea_area_name[1L], issued = sum(as.integer(n_issued)),
        severe = sum(as.integer(n_severe)), last_issued = max(as.Date(issued_date))),
    by = .(ea_area_code, ea_area_type)][order(-issued, ea_area_code),
    .(ea_area_code, ea_area_name, ea_area_type, issued, severe, last_issued)]
}


# -----------------------------------------------------------------------------
# Warnings against the FGS (ea_warning_fgs_coverage, job 26)
#
# Each row is one alert or warning. The reference is the day it was issued: where there is an impact
# the FGS keeps a coloured polygon over the area for the whole warning, so polygons on later days say
# nothing about timing. first_cover_ge1 to first_cover_ge4 are the days the earliest FGS statement was
# issued whose polygon over the warning's area FOR THE ISSUE DAY was at risk rank 1 (Very Low) to 4
# (High) or higher, NA where none was. later_rank is the worst rank over the later days it was in force.
#   before    that statement was issued on an earlier day: the FGS gave notice
#   same_day  it was issued on the issue day
#   later     no polygon covered the issue day at that rank, but one covered a later day in force
#   none      no polygon covered the area on any day the warning was in force
# -----------------------------------------------------------------------------

COVERAGE_RISKS <- c("Any polygon (Very Low or above)" = 1L, "Low or above" = 2L, "Medium or above" = 3L, "High" = 4L)
COVERAGE_TYPES <- c("Alerts and warnings" = "any", "Flood alerts" = "alerts", "Flood warnings" = "warnings",
                    "Severe flood warnings" = "severe")
COVERAGE_CATEGORIES <- c("before", "same_day", "later", "none")
COVERAGE_NAMES <- c(before = "Before", same_day = "Same day", later = "Later days only", none = "Not covered")

# SQL for the chosen kind of warning. Only the four known types can reach a query.
coverage_type_sql <- function(type) {
  switch(match.arg(type, unname(COVERAGE_TYPES)),
         any = "1 = 1", alerts = "area_type = 'flood_alert'", warnings = "area_type = 'flood_warning'", severe = "had_severe = TRUE")
}

coverage_type_rows <- function(x, type) {
  switch(match.arg(type, unname(COVERAGE_TYPES)),
         any = rep(TRUE, nrow(x)), alerts = x$area_type == "flood_alert", warnings = x$area_type == "flood_warning",
         severe = as.logical(x$had_severe) %in% TRUE)
}

coverage_category <- function(issue_date, first_cover, later_rank = 0L, rank = 1L) {
  i <- as.Date(issue_date); f <- as.Date(first_cover)
  lr <- suppressWarnings(as.integer(later_rank))
  out <- ifelse(!is.na(f), ifelse(f < i, "before", "same_day"), ifelse(!is.na(lr) & lr >= as.integer(rank), "later", "none"))
  out[is.na(i)] <- NA_character_
  out
}

# Whole days the covering statement was issued before the warning (NA unless it was before).
coverage_lead_days <- function(issue_date, first_cover) {
  d <- as.integer(as.Date(issue_date) - as.Date(first_cover))
  ifelse(!is.na(d) & d > 0L, d, NA_integer_)
}

# "Before (3 days)", "Same day", "Later days only", "Not covered".
coverage_label <- function(issue_date, first_cover, later_rank = 0L, rank = 1L) {
  cat <- coverage_category(issue_date, first_cover, later_rank, rank)
  d <- as.integer(as.Date(issue_date) - as.Date(first_cover))
  plural <- function(n) paste0(n, if (n == 1L) " day" else " days")
  vapply(seq_along(cat), function(k) {
    switch(if (is.na(cat[k])) "none" else cat[k],
           before = paste0("Before (", plural(d[k]), ")"), same_day = "Same day", later = "Later days only", none = "Not covered")
  }, character(1))
}

# The counts the warehouse query gives, in R: used by the demo and the tests, which hold the query to the
# same answer. One row per risk threshold, category and (for "before") lead in days.
coverage_summary_counts <- function(x, from, to, type = "any") {
  x <- x[as.Date(issue_date) >= as.Date(from) & as.Date(issue_date) <= as.Date(to)]
  x <- x[coverage_type_rows(x, type)]
  out <- rbindlist(lapply(1:4, function(r) {
    col <- x[[paste0("first_cover_ge", r)]]
    d <- data.table(category = coverage_category(x$issue_date, col, x$later_rank, r), lead_days = coverage_lead_days(x$issue_date, col))
    d[, .(n = .N), by = .(category, lead_days)][, threshold := r]
  }))
  if (nrow(out) == 0L) return(data.table(threshold = integer(), category = character(), lead_days = integer(), n = integer()))
  out[, n := as.integer(n)]
  out[, .(threshold, category, lead_days, n)]
}

# One row per threshold with the number and share in each category.
coverage_shares <- function(counts) {
  out <- data.table(threshold = 1:4)
  for (cat in COVERAGE_CATEGORIES) {
    out[[cat]] <- vapply(1:4, function(r) sum(counts$n[counts$threshold == r & counts$category == cat]), numeric(1))
  }
  out[, total := before + same_day + later + none]
  for (cat in COVERAGE_CATEGORIES) out[[paste0(cat, "_pct")]] <- ifelse(out$total > 0, out[[cat]] / out$total, NA_real_)
  out[, covered_pct := ifelse(total > 0, (before + same_day) / total, NA_real_)]     # covered on the issue day
  out[]
}

# How long before or after the warning a statement was issued: "3 d 2 h before", "4 h after".
relative_timing <- function(issued_at, warning_time) {
  a <- as.POSIXct(issued_at, tz = "UTC", tryFormats = c("%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M:%S", "%Y-%m-%d"))
  w <- as.POSIXct(warning_time, tz = "UTC", tryFormats = c("%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M:%S", "%Y-%m-%d"))
  m <- as.numeric(difftime(w, a, units = "mins"))
  ifelse(is.na(m), "", ifelse(abs(m) < 1, "at the same time",
         paste(duration_label(abs(m)), ifelse(m > 0, "before", "after"))))
}


# -----------------------------------------------------------------------------
# Warning episodes for one constituency (the Detailed table and the concurrency graph)
#
# ep is the output of fetch_warning_episodes(): one row per alert or warning, from the
# time it was switched on to the time it ended, with end_time NA while still in force.
# Times are as the message history gives them, read as UTC.
# -----------------------------------------------------------------------------

duration_label <- function(minutes) {
  m <- suppressWarnings(as.numeric(minutes))
  vapply(m, function(x) {
    if (is.na(x)) return("")
    x <- round(x)
    d <- x %/% 1440; h <- (x %% 1440) %/% 60; mi <- x %% 60
    if (d > 0) sprintf("%d d %d h", d, h) else if (h > 0) sprintf("%d h %d min", h, mi) else sprintf("%d min", mi)
  }, character(1))
}

level_label <- function(level) {
  labels <- c(flood_alert = "Flood alert", flood_warning = "Flood warning", severe_flood_warning = "Severe flood warning")
  out <- unname(labels[as.character(level)])
  ifelse(is.na(out), as.character(level), out)
}

# One row per episode, newest first, for the Detailed table. Episodes that began in
# [from, to] are kept. An episode open for over 30 days is marked, because it most
# likely never received its "no longer in force" message.
warning_episode_rows <- function(ep, from, to) {
  if (is.null(ep) || nrow(ep) == 0L) return(data.table())
  x <- copy(ep)
  x[, start_time := as.POSIXct(start_time, tz = "UTC")]
  x <- x[as.Date(start_time) >= as.Date(from) & as.Date(start_time) <= as.Date(to)]
  if (nrow(x) == 0L) return(data.table())
  x[, end_time := as.POSIXct(end_time, tz = "UTC")]
  open <- is.na(x$end_time)
  stale <- open & !is.na(x$stale_open) & as.logical(x$stale_open)
  x[order(-as.numeric(start_time)), .(
    Area = ea_area_name, Code = ea_area_code,
    Type = ifelse(ea_area_type == "flood_alert", "Flood alert", "Flood warning"),
    Issued = format(start_time, "%d %b %Y %H:%M", tz = "UTC"),
    Ended = ifelse(is.na(end_time), ifelse(stale, "Still open (over 30 days)", "In force"), format(end_time, "%d %b %Y %H:%M", tz = "UTC")),
    Duration = ifelse(is.na(end_time), "", duration_label(duration_minutes)),
    `Highest level` = level_label(peak_level),
    Severe = ifelse(as.logical(had_severe), "Yes", ""))]
}

# Alerts and warnings in force at the same time: a step series of how many were on at
# each moment. Open episodes run to `now`, except those open over 30 days, which are
# left out because they most likely never received an end message.
concurrent_counts <- function(ep, now) {
  empty <- data.table(time = as.POSIXct(character(), tz = "UTC"), alerts = integer(), warnings = integer())
  if (is.null(ep) || nrow(ep) == 0L) return(empty)
  x <- copy(ep)
  x[, start_time := as.POSIXct(start_time, tz = "UTC")]
  x[, end_time := as.POSIXct(end_time, tz = "UTC")]
  stale <- is.na(x$end_time) & !is.na(x$stale_open) & as.logical(x$stale_open)
  x <- x[!stale]
  if (nrow(x) == 0L) return(empty)
  x[is.na(end_time), end_time := as.POSIXct(now, tz = "UTC")]
  ev <- rbind(data.table(time = x$start_time, type = x$ea_area_type, d = 1L),
              data.table(time = x$end_time,   type = x$ea_area_type, d = -1L))
  ev <- ev[, .(d = sum(d)), by = .(time, type)]
  w <- dcast(ev, time ~ type, value.var = "d", fill = 0L)
  for (col in c("flood_alert", "flood_warning")) if (!(col %in% names(w))) w[, (col) := 0L]
  setorder(w, time)
  w[, `:=`(alerts = cumsum(flood_alert), warnings = cumsum(flood_warning))]
  w[, .(time, alerts = as.integer(alerts), warnings = as.integer(warnings))]
}


# concurrent_window(): concurrent_counts() cut to a span for drawing. The count in force at the start of the span is carried in as the first step,
# and the line is closed at the end, so a span that opens in the middle of an episode does not start at zero.
concurrent_window <- function(ep, from, to, now = as.POSIXct(Sys.time(), tz = "UTC")) {
  cc <- concurrent_counts(ep, now)
  if (nrow(cc) == 0L) return(cc)
  from <- as.POSIXct(from, tz = "UTC"); to <- as.POSIXct(to, tz = "UTC")
  before <- cc[time <= from]
  start_row <- if (nrow(before)) before[.N, .(time = from, alerts, warnings)] else data.table(time = from, alerts = 0L, warnings = 0L)
  inside <- cc[time > from & time <= to]
  last <- if (nrow(inside)) inside[.N] else start_row
  rbind(start_row, inside, data.table(time = to, alerts = last$alerts, warnings = last$warnings))
}

# place_area_codes(): the codes of the Target Areas that count in one place (at least min_pct of the area inside it).
place_area_codes <- function(links, place, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(links) || nrow(links) == 0L) return(character())
  l <- data.table::as.data.table(links); l[is.na(intersection_pct), intersection_pct := 1]
  unique(l[lrf_name == place & intersection_pct >= min_pct]$ea_area_code)
}


# -----------------------------------------------------------------------------
# Hydrometrics: the measure register and the readings chart
#
# Port of explore/Explore_live_readings in FGS_Notebooks. The register has one row
# per measure (level, flow or rainfall at a gauge). All of this is plain data.table
# so it is tested without a warehouse; only the drawing needs plotly.
# -----------------------------------------------------------------------------

RT_ALL <- "All"
RT_MAX_MEASURES <- 8L
# -----------------------------------------------------------------------------
# Rain gauges tab (constants).
#
# The map colours each gauge by its rainfall total over the chosen window. The breaks are in millimetres, one set per
# window, and give six bands (under the first break, between breaks, over the last). A gauge with no reading for
# RAIN_STALE_HOURS is drawn grey whatever it last read, so a silent gauge is not mistaken for a dry one.
# -----------------------------------------------------------------------------
RAIN_METRICS      <- c("Past 1 hour" = "mm_1h", "Past 12 hours" = "mm_12h", "Past 24 hours" = "mm_24h")
RAIN_METRIC_HOURS <- c(mm_1h = 1, mm_12h = 12, mm_24h = 24)
RAIN_BREAKS       <- list(mm_1h = c(0.1, 0.5, 2, 5, 10), mm_12h = c(0.2, 2, 5, 10, 25), mm_24h = c(0.2, 5, 10, 20, 40))
RAIN_COLOURS      <- c("#DCE9F7", "#B3D1EE", "#7FB1E3", "#3F8BD3", "#1B5FA8", "#053D7E")   # light to dark, from the app's navy
RAIN_STALE_COLOUR <- "#9AA5B1"
RAIN_STALE_HOURS  <- 3
RAIN_MAX_CHARTED  <- 6        # gauges charted beside the map at once
RAIN_MAX_READING  <- 100     # mm in one reading; more (or below zero) is an error. The query leaves these out of the totals (data.R)

# -----------------------------------------------------------------------------
# A gauge's month so far against HadUK-Grid.
#
# The month's rain comes from the gauge's live readings, summed over rain days (09:00 to 09:00 UTC, named by the day they start). A day counts only with
# 95% of its 96 readings, and the running total stops at the first day that falls short, so a gap is never read as a dry spell. The day still in progress
# is kept apart: it is part reported by nature, not by a fault.
# -----------------------------------------------------------------------------
RAIN_DAY_READINGS <- 96L
RAIN_MIN_COMPLETE <- 0.95

# rain_day_of(): the rain day (a Date) a moment falls in.
rain_day_of <- function(now) as.Date(as.POSIXct(now, tz = "UTC") - 9 * 3600)

# The periods the page offers, by length in months; a month, 3 months and 6 months from the start month chosen, and the water year (October to September).
# The colours of the month-so-far chart, taken from the Met Office's rainfall accumulation graphs.
RAIN_PERIOD_COLOURS <- list(band_outer = "rgba(120,120,120,0.14)", band_mid = "rgba(110,110,110,0.28)", band_inner = "rgba(90,90,90,0.50)",
                     lowest = "#8CBDBD", highest = "#E0A596", mean = "#3A3A3A", current = "#0B2E59",
                     wetter = "rgba(21,128,176,0.75)", drier = "rgba(176,98,52,0.75)")

RAIN_PERIODS <- c("Month" = 1L, "3 months" = 3L, "6 months" = 6L, "Water year" = 12L)

# rain_period_starts(): the start dates (the 1st of a month) of the periods of `n` months that hold the rain day `now` falls in, most recent first.
#   The water year starts only in October.
rain_period_starts <- function(now, n) {
  today <- rain_day_of(now)
  first <- as.Date(format(today, "%Y-%m-01"))
  cand <- seq(first, by = "-1 month", length.out = n)
  if (n == 12L) cand <- cand[as.integer(format(cand, "%m")) == 10L]
  cand[vapply(seq_along(cand), function(i) seq(cand[i], by = paste(n, "months"), length.out = 2L)[2L] > today, logical(1L))]
}

# rain_default_start(): the natural start among those offered: the meteorological season for 3 months, the winter or summer half-year for 6, else the most recent.
rain_default_start <- function(starts, n) {
  if (length(starts) == 0L) return(as.Date(NA))
  mon <- as.integer(format(starts, "%m"))
  nat <- if (n == 3L) c(3L, 6L, 9L, 12L) else if (n == 6L) c(4L, 10L) else seq_len(12L)
  hit <- starts[mon %in% nat]
  if (length(hit)) hit[1L] else starts[1L]
}

# rain_period_end(): the last day of the period that starts on `start` and lasts n months.
rain_period_end <- function(start, n) seq(as.Date(start), by = paste(n, "months"), length.out = 2L)[2L] - 1L

# rain_period_label(): the period in words, for the heading.
rain_period_label <- function(start, n) {
  start <- as.Date(start)
  if (n == 1L) return(format(start, "%B %Y"))
  sprintf("%s to %s", format(start, "%B %Y"), format(rain_period_end(start, n), "%B %Y"))
}

# rain_period_running(): from the daily totals (day, mm, n) for a period so far, the running total through the last complete day.
#   $line has day (of the period, 1 on its first day) and cum; $today is the rain day in progress with its running total so far (NULL if none or the period has
#   just begun); $gap is the first day with too few readings that is not the day in progress (NA if none), where the line stops. With override, a day with
#   fewer readings than needed still counts (a day with none counts as no rain), the line carries on, and $short is how many such days it holds: the total is then
#   a minimum, not a measurement.
rain_period_running <- function(daily, now, period_start, override = FALSE) {
  today <- rain_day_of(now)
  period_start <- as.Date(period_start)
  none <- list(line = data.table(day = integer(), cum = numeric()), today = NULL, gap = NA_integer_, short = 0L, period_start = period_start,
               today_day = as.integer(today - period_start) + 1L, override = isTRUE(override))
  if (is.na(period_start) || today < period_start) return(none)
  d <- if (is.null(daily) || nrow(daily) == 0L) data.table(day = as.Date(character()), mm = numeric(), n = integer())
       else data.table::as.data.table(daily)[, .(day = as.Date(day), mm = as.numeric(mm), n = as.integer(n))]
  d <- d[day >= period_start & day <= today]
  all_days <- data.table(day = seq(period_start, today, by = "day"))
  d <- merge(all_days, d, by = "day", all.x = TRUE)
  d[is.na(n), n := 0L]
  d[, idx := as.integer(day - period_start) + 1L]
  need <- if (isTRUE(override)) 0L else RAIN_MIN_COMPLETE * RAIN_DAY_READINGS      # the override lets every day count, even one with no readings
  d[, complete := n >= need]
  d[, full := n >= RAIN_MIN_COMPLETE * RAIN_DAY_READINGS]
  d[is.na(mm), mm := 0]
  td_idx <- as.integer(today - period_start) + 1L
  past <- d[idx < td_idx]
  bad <- which(!past$complete)
  gap <- if (length(bad)) past$idx[bad[1L]] else NA_integer_
  keep <- if (length(bad)) past[seq_len(bad[1L] - 1L)] else past
  short <- if (isTRUE(override)) as.integer(sum(!keep$full)) else 0L
  line <- data.table(day = keep$idx, cum = cumsum(keep$mm))
  td <- d[idx == td_idx]
  today_row <- if (nrow(td) && is.na(gap) && td$n[1L] > 0L) data.table(day = td_idx, cum = (if (nrow(line)) max(line$cum) else 0) + td$mm[1L], readings = td$n[1L]) else NULL
  list(line = line, today = today_row, gap = gap, short = short, period_start = period_start, today_day = td_idx, override = isTRUE(override))
}

# rain_cross_fill(): the points that bound the shading between a running total and the mean, so the shading can change colour where the two lines cross.
#   day, cur and mean are the same length. Returns day (with the crossing points added), mean, hi (the higher of the two) and lo (the lower).
rain_cross_fill <- function(day, cur, mean) {
  keep <- !is.na(day) & !is.na(cur) & !is.na(mean)
  day <- as.numeric(day[keep]); cur <- as.numeric(cur[keep]); mean <- as.numeric(mean[keep])
  if (length(day) == 0L) return(data.table(day = numeric(), mean = numeric(), hi = numeric(), lo = numeric()))
  d <- cur - mean
  xs <- day; ms <- mean; cs <- cur
  if (length(day) > 1L) {
    cross <- which(d[-length(d)] * d[-1L] < 0)
    if (length(cross)) {
      t <- d[cross] / (d[cross] - d[cross + 1L])
      xc <- day[cross] + t * (day[cross + 1L] - day[cross])
      mc <- mean[cross] + t * (mean[cross + 1L] - mean[cross])
      xs <- c(xs, xc); ms <- c(ms, mc); cs <- c(cs, mc)
    }
  }
  o <- order(xs)
  data.table(day = xs[o], mean = ms[o], hi = pmax(cs[o], ms[o]), lo = pmin(cs[o], ms[o]))
}

# rain_standing(): where a running total stands against the reference lines for the same day, in the pipeline's words.
rain_standing <- function(total, ref) {
  if (is.null(total) || length(total) == 0L || is.na(total) || is.null(ref) || nrow(ref) == 0L) return("not compared")
  r <- ref[1L]
  if (!is.na(r$lowest) && total < r$lowest) return("lowest on record")
  if (!is.na(r$highest) && total > r$highest) return("highest on record")
  if (!is.na(r$p5) && total < r$p5) return("below the 5% line")
  if (!is.na(r$p10) && total < r$p10) return("below the 10% line")
  if (!is.na(r$p95) && total > r$p95) return("above the 95% line")
  if (!is.na(r$p90) && total > r$p90) return("above the 90% line")
  "within the normal range"
}

# A window total above this is not believed: no UK gauge has recorded more than about 280 mm in a day or 100 mm in an hour.
RAIN_SUSPECT_TOTALS <- c(mm_1h = 80, mm_12h = 200, mm_24h = 300)

# How far back the chart can look. 0 means everything held for the chosen measures.
RT_WINDOWS <- c("1 day" = 1L, "3 days" = 3L, "7 days" = 7L, "14 days" = 14L, "30 days" = 30L, "90 days" = 90L,
                "6 months" = 183L, "1 year" = 365L, "2 years" = 730L, "5 years" = 1826L, "All available" = 0L)
RT_POINT_TARGET <- 1500L     # points drawn per measure; longer windows are summarised in the warehouse

# The seconds each plotted point covers. Readings are every 900 s (15 min), so a window of up to
# about 15 days is drawn as it is and anything longer is bucketed to keep the chart quick.
rt_bucket_seconds <- function(days, target = RT_POINT_TARGET, step = 900L) {
  raw <- as.numeric(days) * 86400 / target
  if (is.na(raw) || raw <= step) return(as.integer(step))
  as.integer(ceiling(raw / step) * step)
}

rt_bucket_label <- function(seconds) {
  if (seconds <= 900L) return("")
  m <- seconds / 60
  if (m < 120) sprintf("%d minute", as.integer(m)) else if (m < 1440) sprintf("%g hour", m / 60) else sprintf("%g day", round(m / 1440, 1))
}

rt_text <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  trimws(x)
}

rt_clashes <- function(names, key) {
  d <- data.table(n = names, k = key)
  d[, clash := uniqueN(k) > 1L, by = n]
  d$clash
}

# Makes names unique per key. Where one name belongs to several keys (every rain gauge
# called "Rainfall station"), appends the first detail that helps, then the key's tail.
rt_disambiguate <- function(names, key, extras) {
  clash <- rt_clashes(names, key)
  for (extra in extras) {
    if (!any(clash)) return(names)
    add <- rt_text(extra)
    trial <- ifelse(clash & nzchar(add), paste0(names, " (", add, ")"), names)
    now <- rt_clashes(trial, key)
    if (sum(now) < sum(clash)) { names <- trial; clash <- now }
  }
  if (any(clash)) names[clash] <- paste0(names[clash], " [", sub("^.*/", "", sub("/+$", "", key[clash])), "]")
  names
}

# TRUE for a station name that names no place: blank, or "Rainfall station" and its kind. Every rain gauge the
# API calls that is told apart by the real gauge name when the telemetry mapping holds one.
rt_generic_name <- function(x) {
  t <- tolower(trimws(as.character(x)))
  is.na(t) | !nzchar(t) | grepl("^(rainfall|rain|level|flow|river|groundwater)? ?(station|gauge|raingauge|rain gauge)$", t)
}

rt_prepare_register <- function(register) {
  r <- as.data.table(copy(register))
  for (col in c("station_label", "label", "station_reference", "station_uri", "measure_uri", "parameter", "qualifier",
                "unit_name", "value_type", "river_name", "ea_area_name", "period", "town", "catchment_name",
                "gauge_name", "fffs_id", "wiski_id")) {
    if (!(col %in% names(r))) r[, (col) := NA_character_]
    r[, (col) := as.character(get(col))]
  }
  if (nrow(r) == 0L) return(r[, `:=`(station = character(), measure_name = character(), measure_label = character())])
  st <- rt_text(r$station_label)
  st <- ifelse(nzchar(st), st, rt_text(r$label))
  # The mapped gauge name replaces a name that names no place ("Rainfall station").
  gauge <- rt_text(r$gauge_name)
  st <- ifelse(rt_generic_name(st) & nzchar(gauge), gauge, st)
  st <- ifelse(nzchar(st), st, rt_text(r$station_reference))
  st <- ifelse(nzchar(st), st, "(unnamed station)")
  skey <- ifelse(nzchar(rt_text(r$station_uri)), rt_text(r$station_uri),
                 ifelse(nzchar(rt_text(r$station_reference)), rt_text(r$station_reference), as.character(seq_len(nrow(r)))))
  r[, station := rt_disambiguate(st, skey, list(r$station_reference, r$town, r$river_name, r$catchment_name))]
  param <- ifelse(nzchar(rt_text(r$parameter)), rt_text(r$parameter), "measure")
  qual  <- ifelse(nzchar(rt_text(r$qualifier)), paste0(", ", rt_text(r$qualifier)), "")
  unit  <- ifelse(nzchar(rt_text(r$unit_name)), paste0(" (", rt_text(r$unit_name), ")"), "")
  r[, measure_name := paste0(param, qual, unit)]
  mkey <- ifelse(nzchar(rt_text(r$measure_uri)), rt_text(r$measure_uri), as.character(seq_len(nrow(r))))
  base <- paste0(r$station, ": ", r$measure_name)
  # Where the mapping gives them, the WISKI and FFFS ids go on the label, so a measure can be found by either.
  ids <- paste0(ifelse(nzchar(rt_text(r$wiski_id)), paste0(" \u00b7 WISKI ", rt_text(r$wiski_id)), ""),
                ifelse(nzchar(rt_text(r$fffs_id)), paste0(" \u00b7 FFFS ", rt_text(r$fffs_id)), ""))
  # Measures that differ only by value type (a rain gauge's instantaneous and total readings) are told apart by it first.
  r[, measure_label := paste0(rt_disambiguate(base, mkey, list(r$value_type, r$period)), ids)]
  r[]
}

rt_filter_register <- function(r, area = RT_ALL, river = RT_ALL, param = RT_ALL, stn = RT_ALL, fffs = RT_ALL) {
  if (!identical(area, RT_ALL))  r <- r[r$ea_area_name %in% area]
  if (!identical(river, RT_ALL)) r <- r[r$river_name %in% river]
  if (!identical(param, RT_ALL)) r <- r[r$parameter %in% param]
  if (!identical(stn, RT_ALL))   r <- r[r$station %in% stn]
  if (!identical(fffs, RT_ALL))  r <- r[r$fffs_id %in% fffs]
  r
}

rt_values <- function(r, column) c(RT_ALL, sort(unique(as.character(stats::na.omit(r[[column]])))))

# The choices for each drop-down, each narrowed by the other choices, so a selection
# can never lead to an empty list. Stations are narrowed by all of them. The FFFS ids (the mapping's key to the
# thresholds) are narrowed by area, river and parameter, and every other drop-down is narrowed by a chosen FFFS id.
rt_options <- function(r, area = RT_ALL, river = RT_ALL, param = RT_ALL, fffs = RT_ALL) {
  list(
    areas      = rt_values(rt_filter_register(r, river = river, param = param, fffs = fffs), "ea_area_name"),
    rivers     = rt_values(rt_filter_register(r, area = area, param = param, fffs = fffs),    "river_name"),
    parameters = rt_values(rt_filter_register(r, area = area, river = river, fffs = fffs),    "parameter"),
    stations   = rt_values(rt_filter_register(r, area = area, river = river, param = param, fffs = fffs), "station"),
    fffs       = rt_values(rt_filter_register(r, area = area, river = river, param = param), "fffs_id"))
}

# Midnight UTC at the end of the last day held in the archive, or NULL when nothing is archived.
rt_boundary <- function(max_archive_date) {
  if (is.null(max_archive_date) || length(max_archive_date) == 0L || is.na(max_archive_date[1L])) return(NULL)
  d <- as.Date(max_archive_date[1L])
  as.POSIXct(paste(format(d + 1L, "%Y-%m-%d"), "00:00:00"), tz = "UTC")
}

# Facts for under the chart: readings in the archive and in the live tail, and the newest.
rt_summary <- function(readings, boundary, now) {
  if (is.null(readings) || nrow(readings) == 0L) return(list(readings = 0L, archive = 0L, live = 0L, newest = NULL, age_minutes = NA_real_))
  t <- readings$date_time
  live <- if (is.null(boundary)) 0L else sum(t >= boundary)
  newest <- max(t)
  list(readings = nrow(readings), archive = nrow(readings) - live, live = live, newest = newest,
       age_minutes = round(as.numeric(difftime(now, newest, units = "mins")), 1))
}

# One panel per unit (metres and cubic metres a second do not share an axis).
rt_panels <- function(readings, chosen) {
  m <- chosen[!duplicated(chosen$measure_uri)]
  unit <- ifelse(nzchar(rt_text(m$unit_name)), rt_text(m$unit_name), "(no unit)")
  names(unit) <- m$measure_uri
  list(units = sort(unique(unit[unique(readings$measure_uri)])), unit_of = unit,
       label_of = stats::setNames(m$measure_label, m$measure_uri))
}

# The threshold lines for one measure as a table (value, hover label and the short label written on the line), from fetch_fw_thresholds(). The label is the file's own
# Type and Purpose (RES / FW, ACTCON / FW) and the value, starred where job 28 moved it to the gauge's datum with z.
rt_threshold_lines <- function(thr, uri, res_only = FALSE) {
  none <- data.table::data.table(value = numeric(), label = character(), short = character())
  if (is.null(thr) || nrow(thr) == 0L) return(none)
  d <- data.table::as.data.table(thr)[measure_uri == uri & is.finite(value)]
  if (isTRUE(res_only)) d <- d[toupper(trimws(rt_text(type))) == "RES"]          # only the RES thresholds: where impacts are expected
  if (nrow(d) == 0L) return(none)
  for (cn in c("label_prefix", "target_area", "unit_match")) if (!(cn %in% names(d))) d[, (cn) := NA_character_]
  # The name of a line: the file's label description prefix and the target area id (RES FW 065FWF3007). Without a prefix, Type and Purpose
  # stand in; without a target area, the prefix is used alone.
  prefix <- data.table::fifelse(nzchar(rt_text(d$label_prefix)), rt_text(d$label_prefix), trimws(paste(rt_text(d$type), rt_text(d$purpose))))
  d[, name := trimws(paste(prefix, rt_text(target_area)))]
  d <- unique(d, by = c("name", "value"))
  conv <- rt_text(d$unit_match) == "converted"
  d[, label := sprintf("%s: %s%s", name, format(round(value, 3), nsmall = 0, trim = TRUE),
                      data.table::fifelse(conv, " (converted to this gauge's datum)", ""))]
  d[, short := paste0(name, data.table::fifelse(conv, "*", ""))]
  d[order(value), .(value, label, short)]
}

# The shaded live band and the dashed archive | live line, as plotly layout shapes.
rt_live_shapes <- function(boundary, start, now) {
  if (is.null(boundary) || boundary >= now) return(list())
  fmt <- function(x) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  shapes <- list(list(type = "rect", xref = "x", yref = "paper", x0 = fmt(max(boundary, start)), x1 = fmt(now),
                      y0 = 0, y1 = 1, fillcolor = "#9ED8F8", opacity = 0.3, line = list(width = 0), layer = "below"))
  if (start < boundary) {
    shapes[[2L]] <- list(type = "line", xref = "x", yref = "paper", x0 = fmt(boundary), x1 = fmt(boundary),
                         y0 = 0, y1 = 1, line = list(color = "#053D7E", dash = "dash", width = 1.5))
  }
  shapes
}


# -----------------------------------------------------------------------------
# polygons_only()
#
# The polygon layers (EA flood areas, constituencies) are drawn with
# leaflet::addPolygons(), which only understands POLYGON and MULTIPOLYGON. A
# source geometry can arrive as a GEOMETRYCOLLECTION (a polygon with a stray line
# or point beside it), and one such row stops the whole layer with "Don't know how
# to get polygon data from object of class XY,GEOMETRYCOLLECTION,sfg". Collections
# are reduced to their polygon parts and every other non-polygon row is dropped, so
# one odd shape cannot take the layer down.
# -----------------------------------------------------------------------------

polygons_only <- function(shape) {
  if (is.null(shape) || nrow(shape) == 0L) return(shape)
  # An empty geometry (including an empty collection) cannot be drawn, and one empty
  # collection in the batch makes sf::st_collection_extract return nothing at all for
  # the rest, so empties go first.
  shape <- shape[!sf::st_is_empty(shape), ]
  if (nrow(shape) == 0L) return(shape)
  type <- as.character(sf::st_geometry_type(shape))
  coll <- type == "GEOMETRYCOLLECTION"
  if (any(coll)) {
    parts <- suppressWarnings(sf::st_collection_extract(shape[coll, ], "POLYGON"))
    shape <- rbind(shape[!coll, ], parts)
    type  <- as.character(sf::st_geometry_type(shape))
  }
  shape[type %in% c("POLYGON", "MULTIPOLYGON"), ]
}


# -----------------------------------------------------------------------------
# clears_threshold() and intersection_label()
#
# intersection_pct is the share of an area covered by a forecast polygon. A coastal
# forecast geometry is a line, which has no area, so the pipeline stores NULL for it
# and keeps the row whatever the threshold (job 07). The threshold slider therefore
# applies to areas only. Comparing NA with >= gives NA, which data.table silently
# drops and which sf turns into an all-NA row (an empty geometry the map cannot draw),
# so a coastal area either vanished or broke the layer. A missing share passes.
# -----------------------------------------------------------------------------

clears_threshold <- function(pct, minimum) {
  is.na(pct) | pct >= minimum
}

intersection_label <- function(pct) {
  ifelse(is.na(pct), "crossed by a coastal line", paste0(round(pct * 100), "%"))
}


# -----------------------------------------------------------------------------
# line_rows()
#
# TRUE for the rows of an sf object whose geometry is a line. Coastal FGS
# geometries are lines along the coast, not areas. Drawn with addPolygons() a line
# is closed into a filled shape, so the layer draws them with addPolylines() instead.
# -----------------------------------------------------------------------------

line_rows <- function(shape) {
  if (is.null(shape) || nrow(shape) == 0L) return(logical())
  as.character(sf::st_geometry_type(shape)) %in% c("LINESTRING", "MULTILINESTRING")
}


# -----------------------------------------------------------------------------
# normalise_name()                                              POC-ONLY
#
# Key for matching a constituency name to an MP record, where the two tables
# share no id. Lower case, "&" as "and", punctuation and spacing removed.
# -----------------------------------------------------------------------------

normalise_name <- function(x) {  # POC-ONLY
  x <- tolower(as.character(x))
  x <- gsub("&", "and", x, fixed = TRUE)
  gsub("[^a-z0-9]", "", x)
}


# -----------------------------------------------------------------------------
# aggregate_situation()                                         POC-ONLY
# (statement look-back: remove with the other POC-ONLY blocks when live)
#
# Rebuilds one row per constituency for ANY statement, from the intersection
# rows the pipeline keeps for every statement. The live constituency_flood_
# situation table only ever holds the latest one, so this is what makes a
# look-back possible. It mirrors what job 19 does for the forecast half:
#
#   - polygons covering less than min_pct of a constituency are ignored
#   - the worst rank per constituency, forecast day and source, then per day
#   - worst rank over the five days, the first date it occurs, the sources
#   - escalation from the changes table for that statement
#
# What it CANNOT rebuild, and so leaves NA: warnings and alerts in force
# (the pipeline does not keep a history of them).
#
#   inter      constituency_id, constituency_name, forecast_date, day_index,
#              source, risk_level, intersection_pct
#   changes    the statement's fgs_constituency_changes rows (or NULL)
#   changes_available  FALSE if that table does not exist: escalation is then NA
#   mp         constituency_name, mp_name, mp_party, mp_email, mp_phone
#   all_const  every constituency (id, name), so quiet ones still get a row
# -----------------------------------------------------------------------------

POC_RANK_LEVELS <- c("Very Low", "Low", "Medium", "High")   # POC-ONLY

aggregate_situation <- function(inter, changes, mp, all_const, statement_id, issued_at, min_pct = 0.01,
                                 changes_available = TRUE) {  # POC-ONLY
  inter <- data.table::as.data.table(inter)
  all_const <- data.table::as.data.table(all_const)[, list(constituency_id, constituency_name)]
  out <- data.table::copy(all_const)

  if (nrow(inter) > 0L) {
    inter <- inter[is.na(intersection_pct) | intersection_pct >= min_pct]
    inter[, rk := match(risk_level, POC_RANK_LEVELS)]
    inter <- inter[!is.na(rk)]
  }
  for (d in 1:5) out[, (paste0("fgs_rank_day", d)) := 0L]
  out[, `:=`(fgs_worst_rank = 0L, fgs_worst_date = NA_character_, fgs_worst_sources = NA_character_)]

  if (nrow(inter) > 0L) {
    cell <- inter[, list(rk = max(rk)), by = list(constituency_id, forecast_date, day_index, source)]
    byday <- cell[, list(rk = max(rk)), by = list(constituency_id, day_index)]
    for (d in 1:5) {
      v <- byday[day_index == d]
      if (nrow(v) > 0L) out[v, (paste0("fgs_rank_day", d)) := i.rk, on = "constituency_id"]
    }
    worst <- cell[, list(w = max(rk)), by = constituency_id]
    out[worst, fgs_worst_rank := i.w, on = "constituency_id"]
    top <- cell[worst, on = list(constituency_id), nomatch = NULL][rk == w]
    first <- top[, list(fgs_worst_date = as.character(min(as.Date(forecast_date))),
                        fgs_worst_sources = paste(sort(unique(source)), collapse = ", ")),
                 by = constituency_id]
    out[first, `:=`(fgs_worst_date = i.fgs_worst_date, fgs_worst_sources = i.fgs_worst_sources), on = "constituency_id"]
  }
  out[, fgs_worst_level := ifelse(fgs_worst_rank == 0L, "None", POC_RANK_LEVELS[pmax(1L, fgs_worst_rank)])]

  ch <- if (is.null(changes)) data.table::data.table(constituency_id = character(), change_type = character()) else data.table::as.data.table(changes)
  out[, `:=`(fgs_changed   = constituency_id %in% ch$constituency_id,
             fgs_escalated = constituency_id %in% ch[change_type %in% c("new", "escalated"), constituency_id])]
  # If the changes table is not there, escalation is UNKNOWN, not "none".
  if (!changes_available) out[, `:=`(fgs_changed = NA, fgs_escalated = NA)]

  # MP details are today's, matched on a normalised name.
  mp <- data.table::as.data.table(mp)
  out[, key := normalise_name(constituency_name)]
  if (nrow(mp) > 0L) {
    mp <- data.table::copy(mp)[, key := normalise_name(constituency_name)][!duplicated(key)]
    out[mp, `:=`(mp_name = i.mp_name, mp_party = i.mp_party, mp_email = i.mp_email, mp_phone = i.mp_phone), on = "key"]
  } else {
    out[, `:=`(mp_name = NA_character_, mp_party = NA_character_, mp_email = NA_character_, mp_phone = NA_character_)]
  }
  out[, key := NULL]
  out[, mp_matched := !is.na(mp_name)]

  # Not held for past statements.
  out[, `:=`(severe_warnings = NA_integer_, warnings = NA_integer_, alerts = NA_integer_, has_active_warning = NA)]
  out[, `:=`(fgs_statement_id = as.integer(statement_id), fgs_issued_at = as.character(issued_at))]
  data.table::setcolorder(out, c("constituency_id", "constituency_name", "mp_matched", "mp_name", "mp_party",
    "mp_email", "mp_phone", "fgs_statement_id", "fgs_issued_at", "fgs_worst_rank", "fgs_worst_level",
    "fgs_worst_date", "fgs_worst_sources", paste0("fgs_rank_day", 1:5), "fgs_changed", "fgs_escalated",
    "severe_warnings", "warnings", "alerts", "has_active_warning"))
  out[]
}


# -----------------------------------------------------------------------------
# situation_detail() and apply_situation_detail()
#
# The Constituency situation table can be narrowed to some flood sources, and shows the
# impact and likelihood behind each constituency's worst risk. Neither is held in
# constituency_flood_situation (job 19), which folds every source together, so both are
# worked out here from the stored intersections, for any statement.
#
# situation_detail() gives, per constituency, over the chosen sources only:
#   the worst rank on each of days 1 to 5, the worst rank over the five days, the first
#   date it occurs, the sources at that rank on any day (as job 19 does), and the impact
#   and likelihood on that first worst day. Where several polygons share the worst rank
#   on that day, the one with the highest impact is shown, then the highest likelihood.
#   Overlaps below min_pct of a constituency are ignored, as job 14 ignores them.
#   Constituencies with nothing under the chosen sources are absent from the result.
#
#   inter    constituency_id, forecast_date, day_index, source, risk_level, risk_x, risk_y,
#            impact_label, likelihood_label, intersection_pct (one statement)
#   sources  character vector of flood sources, or NULL for all
#
# apply_situation_detail() adds the impact and likelihood columns to a situation table. When
# `narrow` is TRUE (a source filter is on) it also replaces the risk columns with the
# detail's, so a constituency with nothing under the chosen sources drops to none.
# -----------------------------------------------------------------------------

SITUATION_DETAIL_COLUMNS <- c("fgs_worst_rank", "fgs_worst_date", "fgs_worst_sources",
                              "fgs_worst_impact", "fgs_worst_likelihood",
                              "fgs_worst_impact_x", "fgs_worst_likelihood_y")

situation_detail <- function(inter, sources = NULL, min_pct = 0.01) {
  none <- data.table::data.table(
    constituency_id = character(), fgs_worst_rank = integer(), fgs_worst_date = character(),
    fgs_worst_sources = character(), fgs_worst_impact = character(), fgs_worst_likelihood = character(),
    fgs_worst_impact_x = integer(), fgs_worst_likelihood_y = integer())
  for (d in 1:5) none[, (paste0("fgs_rank_day", d)) := integer()]
  if (is.null(inter) || nrow(inter) == 0L) return(none)

  x <- data.table::copy(data.table::as.data.table(inter))
  # Older or reduced callers may not carry the impact columns: they then show as n/a.
  for (col in c("risk_x", "risk_y")) if (!(col %in% names(x))) x[, (col) := NA_integer_]
  for (col in c("impact_label", "likelihood_label")) if (!(col %in% names(x))) x[, (col) := NA_character_]
  x <- x[is.na(intersection_pct) | intersection_pct >= min_pct]
  if (length(sources) > 0L) x <- x[tolower(source) %in% tolower(sources)]
  x[, rk := match(risk_level, POC_RANK_LEVELS)]
  x <- x[!is.na(rk)]
  if (nrow(x) == 0L) return(none)
  x[, `:=`(day = as.integer(day_index), fdate = as.Date(forecast_date),
           ix = suppressWarnings(as.integer(risk_x)), ly = suppressWarnings(as.integer(risk_y)))]

  out <- data.table::data.table(constituency_id = unique(x$constituency_id))
  byday <- x[, list(rk = max(rk)), by = list(constituency_id, day)]
  for (d in 1:5) {
    out[, (paste0("fgs_rank_day", d)) := 0L]
    v <- byday[day == d]
    if (nrow(v) > 0L) out[v, (paste0("fgs_rank_day", d)) := i.rk, on = "constituency_id"]
  }
  worst <- x[, list(fgs_worst_rank = max(rk)), by = constituency_id]
  out[worst, fgs_worst_rank := i.fgs_worst_rank, on = "constituency_id"]

  top <- x[worst, on = "constituency_id"][rk == fgs_worst_rank]
  first <- top[, list(first_date = min(fdate),
                      fgs_worst_sources = paste(sort(unique(source)), collapse = ", ")), by = constituency_id]
  out[first, `:=`(fgs_worst_date = as.character(i.first_date), fgs_worst_sources = i.fgs_worst_sources),
      on = "constituency_id"]

  on_day <- top[first, on = "constituency_id"][fdate == first_date]
  data.table::setorder(on_day, constituency_id, -ix, -ly, na.last = TRUE)
  pick <- on_day[, .SD[1L], by = constituency_id]
  pick[, `:=`(imp = data.table::fifelse(is.na(impact_label) | impact_label == "", NA_character_, as.character(impact_label)),
              lik = data.table::fifelse(is.na(likelihood_label) | likelihood_label == "", NA_character_, as.character(likelihood_label)))]
  out[pick, `:=`(fgs_worst_impact = i.imp, fgs_worst_likelihood = i.lik,
                 fgs_worst_impact_x = i.ix, fgs_worst_likelihood_y = i.ly), on = "constituency_id"]
  out[]
}

apply_situation_detail <- function(d, detail, narrow = FALSE) {
  d <- data.table::copy(d)
  d[, `:=`(fgs_worst_impact = NA_character_, fgs_worst_likelihood = NA_character_,
           fgs_worst_impact_x = NA_integer_, fgs_worst_likelihood_y = NA_integer_)]
  if (is.null(detail)) return(d[])
  m <- match(d$constituency_id, detail$constituency_id)
  d[, `:=`(fgs_worst_impact       = detail$fgs_worst_impact[m],
           fgs_worst_likelihood   = detail$fgs_worst_likelihood[m],
           fgs_worst_impact_x     = detail$fgs_worst_impact_x[m],
           fgs_worst_likelihood_y = detail$fgs_worst_likelihood_y[m])]
  if (narrow) {
    for (k in 1:5) {
      col <- paste0("fgs_rank_day", k)
      d[, (col) := data.table::fcoalesce(as.integer(detail[[col]][m]), 0L)]
    }
    d[, `:=`(fgs_worst_rank    = data.table::fcoalesce(as.integer(detail$fgs_worst_rank[m]), 0L),
             fgs_worst_date    = detail$fgs_worst_date[m],
             fgs_worst_sources = detail$fgs_worst_sources[m])]
    d[, fgs_worst_level := data.table::fifelse(fgs_worst_rank == 0L, "None", POC_RANK_LEVELS[pmax(1L, fgs_worst_rank)])]
  }
  d[]
}


# -----------------------------------------------------------------------------
# empty_situation_message()
#
# What the Constituency situation table says when no row survives the filters.
# On a quiet statement the default floor (Medium) hides everything, and a bare
# "no match" reads as a broken page. If the only reason is the risk floor, say
# so and say how many sit below it.
#
#   ranks          fgs_worst_rank for every constituency in the statement
#   floor          the minimum rank chosen (0 to 4)
#   other_filters  TRUE if a search, escalated or warning filter is also on
# -----------------------------------------------------------------------------

empty_situation_message <- function(ranks, floor, other_filters = FALSE) {
  generic <- "No constituency matches these filters."
  if (other_filters || floor <= 0L) return(generic)
  lower <- sum(ranks >= 1L & ranks < floor, na.rm = TRUE)
  if (lower == 0L) {
    return(sprintf("Nothing in this statement is forecast at %s or above, and no constituency is flagged at any risk or has a warning or alert in force.",
                   RANK_LABELS[floor + 1L]))
  }
  sprintf("Nothing in this statement is forecast at %s or above. %d constituenc%s forecast at a lower risk: lower \"Minimum forecast risk\" to see %s.",
          RANK_LABELS[floor + 1L], lower, if (lower == 1L) "y is" else "ies are", if (lower == 1L) "it" else "them")
}


# -----------------------------------------------------------------------------
# Warehouse errors the app can explain
#
# missing_table_info(): if an error message says a table does not exist, which
# table, and which pipeline notebook builds it. Returns NULL for any other error.
# is_connection_error(): the warehouse could not be reached at all.
# -----------------------------------------------------------------------------

PIPELINE_TABLE_JOBS <- c(
  fgs_constituency_changes = 18L, constituency_flood_situation = 19L, mp_briefing_drafts = 20L,
  fgs_constituency_exposure = 21L, pipeline_health = 22L, flood_warnings_current = 11L, ea_fw_threshold_gauge_links = 28L, ea_warning_episodes = 25L, ea_warning_fgs_coverage = 26L, ea_rt_measure_register = 9L, ea_rt_readings_all = 23L, ea_rt_latest = 23L, ea_rt_readings_bronze = 10L, fgs_constituency_mp_contacts = 14L,
  flood_warning_constituency_contacts = 13L, fgs_constituency_intersections = 7L,
  gauge_catchments = 46L, gauge_catchment_cells = 46L, catchment_rain_forecast = 47L, catchment_rain_forecast_runs = 47L, catchment_rain_observed = 48L, rain_map_forecast = 47L, rain_map_observed = 48L, radar_pictures = 45L, radar_clusters = 45L, radar_cluster_areas = 45L, economics_assumptions = 38L, rfg_checks = 36L, rfg_updates = 36L, rfg_polygons = 36L, rfg_polygon_exposure = 37L, rfg_polygon_constituencies = 37L, rfg_polygon_areas = 37L, rfg_polygon_sites = 37L,
  fgs_ea_area_intersections = 7L, fgs_intersections_log = 7L, ea_area_constituency_lookup = 6L, ea_area_exposure = 35L, ea_area_overlaps = 35L, ea_area_coverage = 35L, constituency_sites = 35L, ea_area_sites = 35L, ea_area_geographies = 35L, ea_area_neighbourhoods = 35L, flood_warnings_log = 11L, ea_warning_messages_history = 25L, exposure_grid_100m = 34L, constituency_flood_exposure = 35L)

missing_table_info <- function(msg) {
  msg <- paste(as.character(msg), collapse = " ")
  if (!grepl("TABLE_OR_VIEW_NOT_FOUND|table or view .* cannot be found", msg)) return(NULL)
  m <- regmatches(msg, regexec("table or view `[^`]*`\\.`[^`]*`\\.`([^`]+)`", msg))[[1]]
  tbl <- if (length(m) == 2L) m[2L] else "(unknown table)"
  job <- unname(PIPELINE_TABLE_JOBS[tbl])
  list(table = tbl, job = if (length(job) == 0L || is.na(job)) NA_integer_ else job)
}

is_connection_error <- function(msg) {
  grepl("Failed to connect to warehouse|Failed to perform HTTP request|Could not resolve host|Timeout was reached|Connection (refused|reset)|Failed to parse error body|Unexpected content type .?text/html",
        paste(as.character(msg), collapse = " "))
}

# What a page says in place of "nothing in force" when the warnings feed has not been read.
INFORCE_UNKNOWN <- "The warnings in force could not be read, so this page cannot say what is in force."

FEED_LABELS <- c(inforce = "warnings in force", statements = "list of statements", situation = "constituency situation", health = "pipeline health", briefing = "briefing drafts",
                 exposure = "exposure history", history = "warning history", sources = "data sources", lookup = "constituency and MP list")

# feeds_message(): what to tell the reader while feeds are failing. `failed` is a list of list(name, read_at); read_at is NA when the feed has never loaded.
# The warnings in force come first and in full, because an empty page there could be taken for a quiet day.
feeds_message <- function(failed) {
  if (length(failed) == 0L) return("")
  nm <- vapply(failed, function(x) x$name, character(1)); lab <- unname(FEED_LABELS[nm])
  at <- vapply(failed, function(x) if (is.na(x$read_at)) NA_character_ else format(x$read_at, "%d %b %H:%M", tz = "UTC"), character(1))
  i <- nm == "inforce"
  first <- if (!any(i)) NULL else if (is.na(at[i])) "The warnings in force could not be read. Something may be in force that this app is not showing." else
    sprintf("The warnings in force could not be refreshed. Those shown were read at %s UTC and may have changed.", at[i])
  rest <- if (all(i)) NULL else sprintf("%s: %s.", if (any(i)) "Also not read" else "Some data could not be read",
                                        paste0(lab[!i], ifelse(is.na(at[!i]), "", sprintf(" (showing %s UTC)", at[!i])), collapse = ", "))
  paste(c(first, rest, "The app is trying again every minute."), collapse = " ")
}

# gaps_message(): one sentence naming the missing tables and the notebook to run.
gaps_message <- function(gaps, location = NULL) {
  if (length(gaps) == 0L) return("")
  one <- vapply(names(gaps), function(t) {
    j <- gaps[[t]]
    if (is.null(j) || is.na(j)) t else sprintf("%s (pipeline notebook %d)", t, as.integer(j))
  }, character(1))
  sprintf("Some pipeline tables are not %syet, so parts of the app are limited: %s. Press Check for a new statement to retry.",
          if (is.null(location)) "available " else paste0("in ", location, " "), paste(one, collapse = "; "))
}


# -----------------------------------------------------------------------------
# with_retries()
#
# Runs fn(), and if it fails with an error that retry_if accepts, waits and tries
# again, up to `retries` more times. Any other error is raised at once, so a bad
# query or a missing table is never retried. The final error is raised as it
# came, with its class, so callers see the real message.
#
# Safe here because the app only reads. Do not use it around anything that
# writes.
#
#   pauses     seconds to wait before each retry (the last is reused)
#   sleep      how to wait; replaceable so tests need not
#   on_failure called after every failed attempt:
#              function(attempt, total, msg, will_retry, pause)
# -----------------------------------------------------------------------------

with_retries <- function(fn, retries = 2L, pauses = c(1.5, 3), retry_if = is_connection_error,
                         sleep = Sys.sleep, on_failure = function(attempt, total, msg, will_retry, pause) NULL) {
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    res <- tryCatch(list(value = fn()), error = function(e) e)
    if (!inherits(res, "error")) return(res$value)
    msg <- conditionMessage(res)
    will_retry <- attempt <= retries && isTRUE(retry_if(msg))
    pause <- if (will_retry) pauses[min(attempt, length(pauses))] else NA_real_
    on_failure(attempt, retries + 1L, msg, will_retry, pause)
    if (!will_retry) stop(res)
    sleep(pause)
  }
}


# -----------------------------------------------------------------------------
# The outage log
#
# A console that prints each failure once cannot say how long a drop lasted, and
# one that prints every failure floods. These keep one state and return the line
# to print, if any: the first failure, then at most one reminder a minute while
# it continues, then one line when the warehouse answers again.
#
# outage_new()                      a fresh state
# outage_failure(state, now, msg)   -> list(state, log)
# outage_success(state, now)        -> list(state, log)
# -----------------------------------------------------------------------------

outage_new <- function() list(since = NULL, failures = 0L, last_logged = NULL)

fmt_duration <- function(secs) {
  secs <- as.numeric(secs)
  if (secs < 60) return(sprintf("%d s", as.integer(round(secs))))
  if (secs < 3600) return(sprintf("%d min %d s", as.integer(secs %/% 60), as.integer(round(secs %% 60))))
  sprintf("%d h %d min", as.integer(secs %/% 3600), as.integer((secs %% 3600) %/% 60))
}

outage_failure <- function(state, now, msg, quiet_secs = 60) {
  first <- is.null(state$since)
  if (first) state$since <- now
  state$failures <- state$failures + 1L
  log <- NULL
  if (first) {
    log <- sprintf("Databricks warehouse unreachable: %s", substr(gsub("\\s+", " ", msg), 1L, 200L))
  } else if (as.numeric(difftime(now, state$last_logged, units = "secs")) >= quiet_secs) {
    log <- sprintf("Databricks warehouse still unreachable since %s (%d failed requests so far)",
                   format(state$since, "%H:%M:%S"), state$failures)
  }
  if (!is.null(log)) state$last_logged <- now
  list(state = state, log = log)
}

outage_success <- function(state, now) {
  if (is.null(state$since)) return(list(state = state, log = NULL))
  log <- sprintf("Databricks warehouse reachable again after %s (%d failed request%s)",
                 fmt_duration(difftime(now, state$since, units = "secs")), state$failures,
                 if (state$failures == 1L) "" else "s")
  list(state = outage_new(), log = log)
}


# -----------------------------------------------------------------------------
# Rain gauges tab. Pure functions, so they can be tested without a map or a warehouse.
#
# rain_prepare():  one row per gauge from fetch_rain_gauges(): a gauge that reports both 15-minute totals and
#                  instantaneous readings is drawn once, on its totals; gets a readable name, the age of its newest
#                  reading, and whether it is stale.
# rain_band(), rain_fill(): the colour band of a rainfall total, and the fill colour (grey for a stale gauge).
# rain_popup():    what a click shows: name, ids, latest reading, 1, 12 and 24 hour totals, completeness.
# rain_filter(), rain_summary(): the area and stale filters, and the line of facts above the map.
# -----------------------------------------------------------------------------

rain_mm <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "no readings", paste0(formatC(round(x, 1), format = "f", digits = 1), " mm"))
}

# One word or the other by a count: "1 reading was", "3 readings were".
if_else_s <- function(n, one, many) ifelse(n == 1, one, many)

rain_age_text <- function(minutes) {
  minutes <- suppressWarnings(as.numeric(minutes))
  ifelse(is.na(minutes), "",
         ifelse(minutes < 90, sprintf("%d min ago", as.integer(round(minutes))),
                ifelse(minutes < 2880, sprintf("%.1f h ago", minutes / 60), sprintf("%d days ago", as.integer(round(minutes / 1440))))))
}

rain_band <- function(v, metric) {
  b <- RAIN_BREAKS[[metric]]
  out <- findInterval(suppressWarnings(as.numeric(v)), b) + 1L
  out[is.na(v)] <- NA_integer_
  out
}

rain_band_labels <- function(metric) {
  b <- RAIN_BREAKS[[metric]]
  c(sprintf("Under %s mm", b[1L]), sprintf("%s to %s mm", b[-length(b)], b[-1L]), sprintf("%s mm or more", b[length(b)]))
}

# Latitude and longitude for gauges the register gives only as an OSGB easting and northing (the API leaves lat and long out for
# some stations). Rows with a latitude and longitude are untouched; rows with neither stay NA.
rain_latlong <- function(lat, long, easting, northing) {
  lat <- suppressWarnings(as.numeric(lat)); long <- suppressWarnings(as.numeric(long))
  e <- suppressWarnings(as.numeric(easting)); n <- suppressWarnings(as.numeric(northing))
  need <- (is.na(lat) | is.na(long)) & !is.na(e) & !is.na(n)
  if (any(need) && requireNamespace("sf", quietly = TRUE)) {
    pts <- sf::st_as_sf(data.frame(x = e[need], y = n[need]), coords = c("x", "y"), crs = 27700)
    xy <- sf::st_coordinates(sf::st_transform(pts, 4326))
    long[need] <- xy[, 1L]; lat[need] <- xy[, 2L]
  }
  list(lat = lat, long = long)
}

rain_prepare <- function(d, now = Sys.time(), max_mm = RAIN_MAX_READING) {
  if (is.null(d) || nrow(d) == 0L) return(data.table())
  r <- rt_prepare_register(d)
  for (col in c("lat", "long", "mm_1h", "mm_12h", "mm_24h", "n_24h", "n_bad", "last_value")) {
    if (!(col %in% names(r))) r[, (col) := NA_real_]
    r[, (col) := suppressWarnings(as.numeric(get(col)))]
  }
  if (!("last_time" %in% names(r))) r[, last_time := as.POSIXct(NA)]
  r[, last_time := as.POSIXct(last_time, tz = "UTC")]
  for (col in c("easting", "northing")) if (!(col %in% names(r))) r[, (col) := NA_real_]
  ll <- rain_latlong(r$lat, r$long, r$easting, r$northing)
  r[, `:=`(lat = ll$lat, long = ll$long)]
  r[, placed := !is.na(lat) & !is.na(long)]          # a gauge with no position is kept for the count but cannot be drawn
  # A newest reading that cannot be rain is kept for the popup but not shown as a value.
  r[, last_raw := last_value]
  r[, last_bad := !is.na(last_value) & (last_value < 0 | last_value > max_mm)]
  r[last_bad == TRUE, last_value := NA_real_]
  rank <- c(total = 1L, instantaneous = 2L)
  r[, vt_rank := { v <- unname(rank[tolower(rt_text(value_type))]); v[is.na(v)] <- 3L; v }]
  r[, key := ifelse(nzchar(rt_text(station_uri)), rt_text(station_uri),
                    ifelse(nzchar(rt_text(station_reference)), rt_text(station_reference), measure_uri))]
  data.table::setorder(r, key, vt_rank, measure_uri)
  r <- r[!duplicated(key)]
  r[, age_min := as.numeric(difftime(now, last_time, units = "mins"))]
  r[, stale := is.na(age_min) | age_min > RAIN_STALE_HOURS * 60]
  p <- suppressWarnings(as.numeric(r$period))
  r[, n_expected := ifelse(is.na(p) | p <= 0, 96, round(86400 / p))]
  r[, max_mm := max_mm]
  r[]
}

# TRUE for a gauge whose values cannot be trusted over this window: it sent impossible readings (left out of its totals),
# or its total for the window is above RAIN_SUSPECT_TOTALS. A suspect gauge is outlined, not counted in the wettest, and
# can be hidden.
rain_suspect <- function(r, metric) {
  if (nrow(r) == 0L) return(logical())
  v <- r[[metric]]
  (!is.na(r$n_bad) & r$n_bad > 0) | (!is.na(v) & v > RAIN_SUSPECT_TOTALS[[metric]]) | (r$last_bad %in% TRUE)
}

# The reasons, for the popup, as one line per gauge ("" for a gauge with none).
rain_suspect_text <- function(r) {
  big <- vapply(names(RAIN_SUSPECT_TOTALS), function(m) {
    v <- r[[m]]; ifelse(!is.na(v) & v > RAIN_SUSPECT_TOTALS[[m]],
      sprintf("the %s total (%s) is above %s mm", tolower(names(RAIN_METRICS)[RAIN_METRICS == m]), rain_mm(v), RAIN_SUSPECT_TOTALS[[m]]), "")
  }, character(nrow(r)))
  if (nrow(r) == 1L) big <- matrix(big, nrow = 1L)
  why <- apply(big, 1L, function(x) paste(x[nzchar(x)], collapse = "; "))
  ifelse(nzchar(why), paste0("<br><em>Suspect: ", why, ".</em>"), "")
}

rain_fill <- function(r, metric) {
  out <- RAIN_COLOURS[rain_band(r[[metric]], metric)]
  out[is.na(out) | r$stale] <- RAIN_STALE_COLOUR
  out
}

rain_popup <- function(r) {
  esc <- htmltools::htmlEscape
  ids <- paste0(esc(rt_text(r$station_reference)),
                ifelse(nzchar(rt_text(r$fffs_id)),  paste0(" &middot; FFFS ",  esc(rt_text(r$fffs_id))),  ""),
                ifelse(nzchar(rt_text(r$wiski_id)), paste0(" &middot; WISKI ", esc(rt_text(r$wiski_id))), ""))
  shown <- ifelse(r$last_bad %in% TRUE, paste0("an impossible reading (", trimws(format(round(r$last_raw), big.mark = ",", scientific = FALSE)), " mm), ignored"), rain_mm(r$last_value))
  latest <- ifelse(is.na(r$last_time), "no reading in the last few days",
                   paste0(shown, " at ", format(r$last_time, "%a %d %b %H:%M", tz = "UTC"), " UTC (", rain_age_text(r$age_min), ")"))
  nbad <- ifelse(is.na(r$n_bad), 0, r$n_bad)
  vt <- tolower(rt_text(r$value_type))
  kind <- ifelse(vt == "total", " &middot; 15-minute totals", ifelse(vt == "instantaneous", " &middot; instantaneous readings", ""))
  n24 <- ifelse(is.na(r$n_24h), 0, r$n_24h)
  paste0("<strong>", esc(r$station), "</strong><br><small>", ids, "</small><br>",
         ifelse(r$stale, "<em>No recent reading</em><br>", ""),
         "Latest: ", latest, "<br>",
         "Past 1 hour: ",   rain_mm(r$mm_1h),  "<br>",
         "Past 12 hours: ", rain_mm(r$mm_12h), "<br>",
         "Past 24 hours: ", rain_mm(r$mm_24h), "<br>",
         "<small>", as.character(n24), " of ", r$n_expected, " readings in 24 hours", kind, "</small>",
         ifelse(nbad > 0, paste0("<br><em>", as.character(nbad), if_else_s(nbad, " reading was", " readings were"),
                                 " ignored as impossible (below zero or over ", r$max_mm, " mm).</em>"), ""),
         rain_suspect_text(r))
}

rain_filter <- function(r, area = RT_ALL, hide_stale = FALSE, hide_suspect = FALSE, metric = "mm_24h") {
  if (nrow(r) == 0L) return(r)
  r <- r[r$placed]                                  # only gauges with a position can be drawn
  if (nrow(r) == 0L) return(r)
  if (!identical(area, RT_ALL)) r <- r[r$ea_area_name %in% area]
  if (isTRUE(hide_stale)) r <- r[!r$stale]
  if (isTRUE(hide_suspect) && nrow(r) > 0L) r <- r[!rain_suspect(r, metric)]
  r
}

# The facts above the map: gauges drawn, how many reported recently, how many had rain in the window, the wettest.
rain_summary <- function(r, metric) {
  if (nrow(r) == 0L) return(list(n = 0L, recent = 0L, wet = 0L, suspect = 0L, wettest = NULL, newest = NULL))
  sus <- rain_suspect(r, metric)
  ok <- !r$stale & !sus                                    # a suspect gauge is not counted as wet or wettest
  v <- r[[metric]]
  top <- if (any(ok & !is.na(v))) which.max(ifelse(ok & !is.na(v), v, -Inf)) else NA_integer_
  list(n = nrow(r), recent = sum(!r$stale), wet = sum(ok & !is.na(v) & v > 0), suspect = sum(sus),
       wettest = if (is.na(top)) NULL else list(name = r$station[top], mm = v[top]),
       newest = if (all(is.na(r$last_time))) NULL else max(r$last_time, na.rm = TRUE))
}


# TRUE for each row whose (risk_x, risk_y) is one of the ticked cells of the risk matrix (cells has columns x and y).
# No ticked cell keeps nothing. Used so the EA areas on the map and in the list follow the matrix like the FGS polygons do.
in_selected_cells <- function(risk_x, risk_y, cells) {
  if (is.null(cells) || nrow(cells) == 0L) return(rep(FALSE, length(risk_x)))
  paste(risk_x, risk_y) %in% paste(cells$x, cells$y)
}


# The bars of the Rain gauges chart: one gauge's readings (date_time, value) summed into step-second buckets (900 for 15
# minutes, 3600 for an hour), each bucket labelled by its start. A reading below zero or over max_mm is left
# out and counted, as in the totals. Returns list(bars = data.table(t, mm), ignored = n).
rain_bars <- function(readings, step = 3600L, max_mm = RAIN_MAX_READING) {
  empty <- data.table(t = as.POSIXct(character(), tz = "UTC"), mm = numeric())
  if (is.null(readings) || nrow(readings) == 0L) return(list(bars = empty, ignored = 0L))
  d <- as.data.table(readings)[!is.na(date_time) & !is.na(value)]
  bad <- d$value < 0 | d$value > max_mm
  d <- d[!bad]
  if (nrow(d) == 0L) return(list(bars = empty, ignored = sum(bad)))
  step <- as.integer(step)
  d[, t := as.POSIXct(floor(as.numeric(date_time) / step) * step, origin = "1970-01-01", tz = "UTC")]
  list(bars = d[, .(mm = sum(value)), by = t][order(t)], ignored = sum(bad))
}


# The running total for one gauge over the window, given rain_bars()' bars. Every bin from `from` to `to` is listed, and a bin with no
# reading is NOT counted as dry: it adds nothing to the total (so the total carries forward) and is flagged `missing`, because
# a gauge that reported nothing may have had rain. The total is therefore a minimum whenever any bin is missing.
# Returns a table t, mm (NA where missing), cum, missing.
rain_cumulative <- function(bars, step = 3600L, from, to) {
  step <- as.integer(step)
  first <- floor(as.numeric(from) / step) * step
  last  <- floor(as.numeric(to) / step) * step
  grid <- data.table(t = as.POSIXct(seq(first, last, by = step), origin = "1970-01-01", tz = "UTC"))
  if (!is.null(bars) && nrow(bars) > 0L) grid[, mm := bars$mm[match(as.numeric(t), as.numeric(bars$t))]] else grid[, mm := NA_real_]
  grid[, missing := is.na(mm)]
  grid[, cum := cumsum(fifelse(is.na(mm), 0, mm))]
  grid[]
}


# Adds a gauge to the charted set: unknown keys and keys already there change nothing; when the set is full the oldest goes.
rain_add_pick <- function(current, key, valid, max = RAIN_MAX_CHARTED) {
  current <- as.character(current)
  if (length(key) != 1L || is.na(key) || !nzchar(key) || !(key %in% valid) || key %in% current) return(current)
  utils::tail(c(current, key), max)
}


# The colour of the i-th charted gauge: the app's series palette (theme.R), with the same colours as a fallback so the helper
# works wherever helpers.R is loaded without the theme.
rain_series_colour <- function(i) {
  pal <- get0("APP_SERIES", ifnotfound = c("#053D7E", "#BE0553", "#038CF4", "#475A70", "#7A2E8E", "#0B7A75", "#5B7FA6", "#8A5A00"))
  pal[(as.integer(i) - 1L) %% length(pal) + 1L]
}


# ---- Risk grid layer (exposure_grid_100m, FGS_Notebooks job 34) -----------------------------------------------------------
# Cells are 100 m squares on the British National Grid; easting and northing are the south-west corner.

GRID_MIN_ZOOM  <- 13L      # below this a viewport holds too many cells to read or draw
GRID_CELL_LIMIT <- 4000L
GRID_BREAKS    <- c(0, 10, 25, 50, 75, 100.0001)
GRID_COLOURS   <- c("#FAE9F3", "#E3A9CB", "#BE5B9A", "#9A2A78", "#7A0E5A")
GRID_LABELS    <- c("Under 10", "10 to 25", "25 to 50", "50 to 75", "75 to 100")

# The British National Grid box that holds a longitude and latitude box, so the warehouse can be asked by easting and northing.
bbox_to_bng <- function(west, south, east, north) {
  pts <- sf::st_as_sf(data.frame(x = c(west, east, west, east), y = c(south, south, north, north)), coords = c("x", "y"), crs = 4326)
  xy <- sf::st_coordinates(sf::st_transform(pts, 27700))
  list(xmin = floor(min(xy[, 1L])), xmax = ceiling(max(xy[, 1L])), ymin = floor(min(xy[, 2L])), ymax = ceiling(max(xy[, 2L])))
}

# Adds the corners of each cell (a square of `size` metres, easting and northing the south-west corner) in longitude and latitude.
# These are the box that holds the cell, good for finding its centre. Draw cells with grid_cells_sf(): British National Grid north is
# not map north, so an axis-aligned box leaves slivers between neighbours.
grid_cell_corners <- function(cells, size = 100) {
  cells <- as.data.frame(cells)
  if (nrow(cells) == 0L) return(cbind(cells, lng1 = numeric(), lat1 = numeric(), lng2 = numeric(), lat2 = numeric()))
  sw <- sf::st_as_sf(data.frame(x = cells$easting, y = cells$northing), coords = c("x", "y"), crs = 27700)
  ne <- sf::st_as_sf(data.frame(x = cells$easting + size, y = cells$northing + size), coords = c("x", "y"), crs = 27700)
  a <- sf::st_coordinates(sf::st_transform(sw, 4326)); b <- sf::st_coordinates(sf::st_transform(ne, 4326))
  cells$lng1 <- a[, 1L]; cells$lat1 <- a[, 2L]; cells$lng2 <- b[, 1L]; cells$lat2 <- b[, 2L]
  cells
}

# The cells as true squares on the British National Grid, projected to longitude and latitude, one polygon each, with the cell's columns.
grid_cells_sf <- function(cells, size = 100) {
  cells <- as.data.frame(cells)
  n <- nrow(cells)
  if (n == 0L) return(sf::st_sf(cells, geometry = sf::st_sfc(crs = 4326)))
  x <- cells$easting; y <- cells$northing
  polys <- lapply(seq_len(n), function(i)
    sf::st_polygon(list(cbind(c(x[i], x[i] + size, x[i] + size, x[i], x[i]), c(y[i], y[i], y[i] + size, y[i] + size, y[i])))))
  g <- sf::st_transform(sf::st_sfc(polys, crs = 27700), 4326)
  sf::st_sf(cells, geometry = g)
}

# The size to read a box of the grid at, so no more than about `target` cells come back: 100 m, then 200, 500 and 1,000 m.
grid_step_for <- function(n_cells, target = 15000L) {
  steps <- c(100, 200, 500, 1000, 2000)
  i <- which(n_cells / (steps / 100)^2 <= target)[1L]
  if (is.na(i)) steps[length(steps)] else steps[i]
}

grid_colour <- function(score) {
  i <- findInterval(as.numeric(score), GRID_BREAKS, rightmost.closed = FALSE)
  GRID_COLOURS[pmin(pmax(i, 1L), length(GRID_COLOURS))]
}

grid_popup <- function(cells) {
  n <- function(v) ifelse(is.na(v), "none", formatC(round(v), format = "d", big.mark = ","))
  paste0("<strong>Risk score ", formatC(cells$risk_score, format = "f", digits = 0), " of 100</strong><br>",
         "People: ", n(cells$people), "<br>",
         "Rivers and sea band (0 to 4): ", formatC(cells$haz_rs, format = "f", digits = 1), "<br>",
         "Deprivation decile: ", ifelse(is.na(cells$imd_decile) | cells$imd_decile == 0, "unknown", cells$imd_decile), " (1 is most deprived)<br>",
         "Critical sites: ", n(cells$critical_sites), "<br>",
         guide_link_html("risk-grid", "How the risk score is calculated"))
}


# NULL-default operator (base R has it from 4.4).
if (!exists("%||%", mode = "function")) `%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Warning areas: the bands, the bar, the popup ----------------------------------------------------------------------
# Rivers and sea bands (NaFRA2) in the order the page draws them, darkest first.
FLOOD_BANDS <- data.frame(
  band   = c("High", "Medium", "Low", "Very Low"),
  col    = c("rs_high", "rs_medium", "rs_low", "rs_very_low"),
  fill   = c("#053D7E", "#2F6FB5", "#91BCE6", "#CFE3F6"),
  text   = c("#FFFFFF", "#FFFFFF", "#0B0C0C", "#0B0C0C"),
  range  = c("over 3.3% a year", "1 to 3.3%", "0.1 to 1%", "under 0.1%"),
  stringsAsFactors = FALSE)

# ---- Economics: indicative expected annual damage -------------------------------------------------------------------------------
# expected annual damage = households in each rivers and sea band x the band's annual probability x the damage per household per flood event, summed
# over the four bands, in three scenarios (low, central, high) that vary together. No flood depth, property type or value is used, so it is indicative.
# The probabilities and damage figures come from the economics_assumptions table (FGS_Notebooks job 38); the damage figures are set by hand.
ECON_BANDS <- c("high", "medium", "low", "very_low")
ECON_SCENARIOS <- c("low", "central", "high")

# econ_params(): the assumptions table (item, scenario, value, source, price_year) as a list: prob (4 bands x 3 scenarios), damage (3, after the price uplift),
#   damage_base (before it), uplift, whether each is complete, and the source and price year of the damage figure. Anything missing stays NA, so nothing is guessed.
econ_params <- function(assump) {
  prob <- matrix(NA_real_, 4L, 3L, dimnames = list(ECON_BANDS, ECON_SCENARIOS))
  damage <- stats::setNames(rep(NA_real_, 3L), ECON_SCENARIOS)
  source <- NA_character_; price_year <- NA_character_
  uplift <- stats::setNames(rep(1, 3L), ECON_SCENARIOS); uplift_year <- NA_character_
  if (!is.null(assump) && nrow(assump) > 0L) {
    a <- as.data.frame(assump)
    a$value <- suppressWarnings(as.numeric(a$value))
    for (b in ECON_BANDS) for (s in ECON_SCENARIOS) {
      v <- a$value[a$item == paste0("prob_", b) & a$scenario == s]
      if (length(v) >= 1L) prob[b, s] <- v[1L]
    }
    for (s in ECON_SCENARIOS) {
      v <- a$value[a$item == "damage_per_household" & a$scenario == s]
      if (length(v) >= 1L) damage[[s]] <- v[1L]
    }
    d <- a[a$item == "damage_per_household" & a$scenario == "central", , drop = FALSE]
    if (nrow(d) > 0L) { source <- as.character(d$source[1L]); price_year <- as.character(d$price_year[1L]) }
    # a price uplift per scenario (default 1, no change), to bring the damage figures to today's prices; its price_year says which year's prices result
    for (s in ECON_SCENARIOS) {
      v <- a$value[a$item == "price_uplift" & a$scenario == s]
      if (length(v) >= 1L && !is.na(v[1L]) && v[1L] > 0) uplift[[s]] <- v[1L]
    }
    uy <- a[a$item == "price_uplift" & a$scenario == "central", , drop = FALSE]
    if (nrow(uy) > 0L && !is.na(uy$price_year[1L]) && nzchar(as.character(uy$price_year[1L]))) uplift_year <- as.character(uy$price_year[1L])
  }
  damage_base <- damage
  damage <- damage * uplift
  list(prob = prob, damage = damage, damage_base = damage_base, uplift = uplift, uplift_year = uplift_year, has_prob = !anyNA(prob), has_damage = !anyNA(damage),
       source = source, price_year = price_year)
}

# PROVISIONAL damage per household per flood event, in pounds. Used only while the assumptions table has no damage figures, so the pounds and the range can be
# seen. They are round planning values chosen for the right order of magnitude; they are NOT from the Multi-Coloured Handbook and have not been agreed. Every
# figure that uses them says so. Setting the three damage rows in the assumptions table (FGS_Notebooks job 38) replaces them with no change to the app.
ECON_PROVISIONAL_DAMAGE <- c(low = 15000, central = 30000, high = 60000)

econ_with_provisional <- function(params) {
  if (!isTRUE(params$has_prob) || isTRUE(params$has_damage)) return(params)
  params$damage <- ECON_PROVISIONAL_DAMAGE; params$damage_base <- ECON_PROVISIONAL_DAMAGE      # taken as they stand: no price uplift
  params$uplift <- stats::setNames(rep(1, 3L), ECON_SCENARIOS); params$uplift_year <- NA_character_
  params$has_damage <- TRUE
  params$provisional <- TRUE
  params$source <- "provisional planning values"; params$price_year <- NA_character_
  params
}

# econ_try_validate(): the three damage figures typed into the "try your own figures" box. Each must be a number, not negative, and they must run low,
#   central, high in order. Returns list(ok, msg, damage) with damage a named vector.
econ_try_validate <- function(low, central, high) {
  v <- suppressWarnings(as.numeric(c(low = low, central = central, high = high)))
  if (anyNA(v)) return(list(ok = FALSE, msg = "Enter a number for each of low, central and high.", damage = NULL))
  if (any(v < 0)) return(list(ok = FALSE, msg = "A damage figure cannot be negative.", damage = NULL))
  if (!(v[[1L]] <= v[[2L]] && v[[2L]] <= v[[3L]])) return(list(ok = FALSE, msg = "The figures must run from low to central to high.", damage = NULL))
  list(ok = TRUE, msg = "", damage = stats::setNames(v, c("low", "central", "high")))
}

# econ_apply_override(): the assumptions with the user's own damage figures in place of the saved ones. Nothing is saved; the flag lets every figure say so.
econ_apply_override <- function(params, damage) {
  if (is.null(damage) || !isTRUE(params$has_prob)) return(params)
  params$damage <- damage[c("low", "central", "high")]; params$damage_base <- params$damage       # taken as typed: no price uplift
  params$uplift <- stats::setNames(rep(1, 3L), ECON_SCENARIOS); params$uplift_year <- NA_character_
  params$has_damage <- TRUE
  params$source <- NA_character_; params$price_year <- NA_character_
  params$override <- TRUE
  params$provisional <- FALSE
  params
}

# econ_area(): per area, the expected number of households flooded in a year (ehh_*) and the expected annual damage in pounds (ead_*), low, central and high.
#   `ex` is the exposure table (area_id and households_rs_high, _medium, _low, _very_low). ead_* is NA until the damage figures are set; ehh_* needs only
#   the probabilities, so a ranking is possible before then.
econ_area <- function(ex, params) {
  cols <- paste0("households_rs_", ECON_BANDS)
  out <- data.table::data.table(area_id = character(), ehh_low = numeric(), ehh_central = numeric(), ehh_high = numeric(),
                                ead_low = numeric(), ead_central = numeric(), ead_high = numeric())
  if (is.null(ex) || nrow(ex) == 0L || !all(cols %in% names(ex))) return(out)
  x <- data.table::as.data.table(ex)
  H <- as.matrix(x[, cols, with = FALSE]); H[is.na(H)] <- 0
  ehh <- if (isTRUE(params$has_prob)) H %*% params$prob else matrix(NA_real_, nrow(H), 3L)
  ead <- if (isTRUE(params$has_prob) && isTRUE(params$has_damage)) sweep(ehh, 2L, params$damage, `*`) else matrix(NA_real_, nrow(H), 3L)
  data.table::data.table(area_id = as.character(x$area_id), ehh_low = ehh[, 1L], ehh_central = ehh[, 2L], ehh_high = ehh[, 3L],
                         ead_low = ead[, 1L], ead_central = ead[, 2L], ead_high = ead[, 3L])
}

# fmt_gbp(): pounds in a short form: 850 -> "£850", 12300 -> "£12k", 1250000 -> "£1.3m". NA gives an empty string.
fmt_gbp <- function(x) {
  x <- as.numeric(x)
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (v < 1000) return(sprintf("\u00a3%d", as.integer(round(v))))
    if (v < 100000) return(sprintf("\u00a3%.1fk", v / 1000))
    if (v < 1e6) return(sprintf("\u00a3%dk", as.integer(round(v / 1000))))
    sprintf("\u00a3%.1fm", v / 1e6)
  }, character(1))
}

# econ_range_text(): "£1.2m (range £0.4m to £3.1m)", or the expected flooded households when the damage figures are not set.
econ_range_text <- function(low, central, high, ehh_central = NA_real_) {
  ifelse(is.na(central),
         ifelse(is.na(ehh_central), "", sprintf("%s households a year (no pound figure yet)", format(signif(ehh_central, 2), trim = TRUE))),
         sprintf("%s (range %s to %s)", fmt_gbp(central), fmt_gbp(low), fmt_gbp(high)))
}

# econ_basis_text(): one sentence naming the basis, for the foot of every figure.
econ_basis_text <- function(params) {
  if (!isTRUE(params$has_prob)) return("The assumptions are not available yet (pipeline notebook 38).")
  p <- params$prob
  paste0(if (isTRUE(params$override)) "YOUR OWN DAMAGE FIGURES, NOT SAVED OR AGREED. " else if (isTRUE(params$provisional)) "PROVISIONAL DAMAGE FIGURES, NOT AGREED OR SOURCED. " else "", "Indicative. Households in each rivers and sea band x the band's annual chance (High ", sprintf("%.1f%%", 100 * p["high", "central"]), ", Medium ", sprintf("%.1f%%", 100 * p["medium", "central"]),
         ", Low ", sprintf("%.2f%%", 100 * p["low", "central"]), ", Very Low ", sprintf("%.3f%%", 100 * p["very_low", "central"]), " in the central case) x damage per household per flood event",
         if (isTRUE(params$has_damage)) sprintf(" (%s central; %s%s)", fmt_gbp(params$damage[["central"]]), if (isTRUE(params$override)) "typed in for this session" else if (isTRUE(params$provisional)) "provisional planning values, not from the Multi-Coloured Handbook" else if (is.na(params$source) || !nzchar(params$source)) "source not recorded" else params$source,
                                                if (is.na(params$price_year) || !nzchar(params$price_year)) "" else paste0(", ", params$price_year)) else " (not set yet)",
         if (isTRUE(params$has_damage) && !isTRUE(params$override) && !isTRUE(params$provisional) && !isTRUE(all.equal(unname(params$uplift), c(1, 1, 1))))
           sprintf(" The damage figures include a price uplift of %.2f (central)%s.", params$uplift[["central"]], if (is.na(params$uplift_year)) "" else paste0(", to ", params$uplift_year, " prices")) else "",
         ". The low and high figures use the bottom and top of each band's range with the low and high damage together. No flood depth, property type or value is used.")
}

# econ_gauge_value(): what each gauge stands behind. `links` is fetch_gauge_area_links() (area_id, measure_uri, gauge, river): the warning areas each gauge's
#   thresholds belong to. `ea` is econ_area(), `ex` the exposure table (area_id, people). Gross is the full value of every area the gauge drives; split shares
#   an area's value equally between the gauges that drive it, so split figures add up. Rank by split.
econ_gauge_value <- function(links, ea, ex) {
  empty <- data.table::data.table(measure_uri = character(), gauge = character(), river = character(), areas = integer(), sole_areas = integer(), people = numeric(),
                                  gross_low = numeric(), gross_central = numeric(), gross_high = numeric(), split_low = numeric(), split_central = numeric(), split_high = numeric(),
                                  ehh_gross = numeric(), ehh_split = numeric())
  if (is.null(links) || nrow(links) == 0L || is.null(ea) || nrow(ea) == 0L) return(empty)
  l <- unique(data.table::as.data.table(links)[!is.na(area_id) & !is.na(measure_uri), .(area_id, measure_uri, gauge, river)], by = c("area_id", "measure_uri"))
  l[, n_g := .N, by = area_id]
  l <- merge(l, ea, by = "area_id", all = FALSE)
  if (nrow(l) == 0L) return(empty)
  e <- data.table::as.data.table(ex)
  l[, people := e$people[match(area_id, e$area_id)]]
  out <- l[, list(gauge = { g <- gauge[!is.na(gauge) & nzchar(gauge)]; if (length(g)) g[1L] else NA_character_ },
                  river = { r <- river[!is.na(river) & nzchar(river)]; if (length(r)) r[1L] else NA_character_ },
                  areas = .N, sole_areas = sum(n_g == 1L), people = sum(people, na.rm = TRUE),
                  gross_low = sum(ead_low), gross_central = sum(ead_central), gross_high = sum(ead_high),
                  split_low = sum(ead_low / n_g), split_central = sum(ead_central / n_g), split_high = sum(ead_high / n_g),
                  ehh_gross = sum(ehh_central), ehh_split = sum(ehh_central / n_g)), by = measure_uri]
  out[order(-(if (all(is.na(out$split_central))) ehh_split else split_central), -areas)]
}

# ---- Rapid Flood Guidance ----------------------------------------------------------------------------------------------------
# rfg_current(): the newest update as a one-row list when guidance is in force (is_present), else NULL. `upd` is fetch_rfg_updates(), newest first.
rfg_current <- function(upd) {
  if (is.null(upd) || nrow(upd) == 0L) return(NULL)
  u <- as.data.frame(upd)[1L, , drop = FALSE]
  still <- !("n_valid" %in% names(u)) || isTRUE(as.numeric(u$n_valid) > 0)       # guidance whose polygons have all expired is not in force
  if (isTRUE(as.logical(u$is_present)) && still) u else NULL
}

# rfg_totals(): what job 37 counted, added up per update. `x` is the exposure table (one row per polygon: update_key, addresses, people, households,
#   people_rs_high_medium, and is_valid when the table has it). people_valid and the other *_valid figures count only the polygons still in force; NA when
#   the table predates the flag.
rfg_totals <- function(x) {
  empty <- data.table::data.table(update_key = character(), polygons_counted = integer(), addresses = numeric(), people = numeric(), households = numeric(),
                                  people_rs_high_medium = numeric(), people_valid = numeric(), households_valid = numeric())
  if (is.null(x) || nrow(x) == 0L) return(empty)
  d <- data.table::as.data.table(x)
  d[, .valid := if ("is_valid" %in% names(d)) as.logical(is_valid) else NA]
  out <- d[, list(polygons_counted = .N, addresses = sum(addresses, na.rm = TRUE), people = sum(people, na.rm = TRUE), households = sum(households, na.rm = TRUE),
                  people_rs_high_medium = sum(people_rs_high_medium, na.rm = TRUE),
                  people_valid = if (all(is.na(.valid))) NA_real_ else sum(people[.valid %in% TRUE], na.rm = TRUE),
                  households_valid = if (all(is.na(.valid))) NA_real_ else sum(households[.valid %in% TRUE], na.rm = TRUE)), by = update_key]
  out[]
}

# only_valid_rfg(): the rows of a per-polygon table that belong to polygons still in force; all rows when the table has no is_valid column yet.
only_valid_rfg <- function(x) {
  if (is.null(x) || nrow(x) == 0L || !("is_valid" %in% names(x))) return(x)
  x <- as.data.frame(x); x[x$is_valid %in% TRUE, , drop = FALSE]
}

# rfg_check_text(): one sentence about the feed. The updates table grows only when guidance changes, so its newest row can be weeks old on a quiet feed; the
#   check row is the heartbeat of the polling job. `latest` is the newest update row (last_updated), `check` the one-row heartbeat (checked_at, result).
rfg_check_text <- function(latest, check, now = Sys.time()) {
  rec <- if (is.null(latest) || nrow(latest) == 0L) NULL else sprintf("The latest guidance state was recorded on %s.", format(as.POSIXct(latest$last_updated[1L], tz = "UTC"), "%d %b %Y %H:%M"))
  chk <- NULL
  if (!is.null(check) && nrow(check) > 0L && !is.na(check$checked_at[1L])) {
    t <- as.POSIXct(check$checked_at[1L], tz = "UTC")
    mins <- as.numeric(difftime(now, t, units = "mins"))
    chk <- if (mins <= 90) sprintf("The feed was last checked at %s UTC, %s.", format(t, "%H:%M"), if (mins < 2) "just now" else sprintf("%d minutes ago", as.integer(round(mins))))
           else sprintf("The feed was last checked at %s UTC on %s, which is over an hour and a half ago: the polling job may not be running.", format(t, "%H:%M"), format(t, "%d %b"))
  } else chk <- "It is not recorded when the feed was last checked."
  paste(c(rec, chk), collapse = " ")
}

# rfg_default_key(): the update the Rapid Flood Guidance view opens on: the one in force, else the newest that ever had guidance, else NA.
rfg_default_key <- function(upd) {
  if (is.null(upd) || nrow(upd) == 0L) return(NA_character_)
  u <- as.data.frame(upd)
  cur <- rfg_current(u)
  if (!is.null(cur)) return(as.character(cur$update_key))
  had <- u[as.logical(u$is_present), , drop = FALSE]
  if (nrow(had) == 0L) NA_character_ else as.character(had$update_key[1L])
}

# rfg_area_flag(): how many of an area's people lie under the polygons of an update. `areas` is fetch_rfg_areas() (area_id, people, polygon_key). One polygon
#   can overlap another, so the sum is capped at the area's own people. NULL when no polygon reaches it.
rfg_area_flag <- function(areas, area_id, area_people = NA_real_) {
  areas <- only_valid_rfg(areas)
  if (is.null(areas) || nrow(areas) == 0L) return(NULL)
  x <- as.data.frame(areas); x <- x[x$area_id == area_id & x$people > 0, , drop = FALSE]
  if (nrow(x) == 0L) return(NULL)
  p <- sum(x$people); if (!is.na(area_people)) p <- min(p, area_people)
  list(people = p, polygons = length(unique(x$polygon_key)), share = if (is.na(area_people) || area_people <= 0) NA_real_ else p / area_people)
}

# rfg_constituency_flag(): the same for a constituency. `cons` is fetch_rfg_constituencies() (pcon, people, polygon_key).
rfg_constituency_flag <- function(cons, code, people_in_constituency = NA_real_) {
  cons <- only_valid_rfg(cons)
  if (is.null(cons) || nrow(cons) == 0L) return(NULL)
  x <- as.data.frame(cons); x <- x[x$pcon == code & x$people > 0, , drop = FALSE]
  if (nrow(x) == 0L) return(NULL)
  p <- sum(x$people); if (!is.na(people_in_constituency)) p <- min(p, people_in_constituency)
  list(people = p, polygons = length(unique(x$polygon_key)), share = if (is.na(people_in_constituency) || people_in_constituency <= 0) NA_real_ else p / people_in_constituency)
}

# rfg_flag_text(): one sentence for a flag from rfg_area_flag() or rfg_constituency_flag().
rfg_flag_text <- function(flag, what = "area") {
  if (is.null(flag)) return(NULL)
  n <- formatC(round(flag$people), format = "d", big.mark = ",")
  sprintf("Under Rapid Flood Guidance: %s people of this %s%s lie inside %d guidance polygon%s.", n, what,
          if (is.na(flag$share)) "" else sprintf(" (%.0f%%)", 100 * flag$share), flag$polygons, if (flag$polygons == 1L) "" else "s")
}

# forecast_people_rows(): people in the areas under a forecast, by kind. `ex` is the exposure table (area_id, kind, people, people_split, people_rs_high_medium),
#   `pot` the potential areas (ea_area_code). people_low sums each area's split people (overlapping areas share a person), people_high the whole areas;
#   hm_high is the gross count in a High or Medium band. One row per kind present, warnings first.
forecast_people_rows <- function(ex, pot) {
  ex <- data.table::as.data.table(ex); pot <- data.table::as.data.table(pot)
  x <- ex[area_id %in% pot$ea_area_code]
  if (nrow(x) == 0L) return(data.table::data.table(Kind = character(), areas = integer(), people_low = numeric(), people_high = numeric(), hm_high = numeric()))
  out <- x[, list(areas = .N, people_low = sum(people_split, na.rm = TRUE), people_high = sum(people, na.rm = TRUE), hm_high = sum(people_rs_high_medium, na.rm = TRUE)), by = kind]
  out[, Kind := ifelse(kind == "flood_warning", "Flood warning areas", "Flood alert areas")]
  out[order(kind == "flood_alert"), list(Kind, areas, people_low, people_high, hm_high)]
}

# site_display_name(): the site's name, or "Unnamed <type>" where the source gives none (some fire and police stations have no name).
site_display_name <- function(name, type) {
  blank <- is.na(name) | !nzchar(trimws(name))
  t <- ifelse(is.na(type) | !nzchar(trimws(type)), "site", as.character(type))
  ifelse(blank, paste("Unnamed", t), as.character(name))
}

band_chip <- function(band) {
  i <- match(band, FLOOD_BANDS$band)
  sprintf("<span class=\"band-chip\" style=\"background:%s;color:%s\">%s</span>", FLOOD_BANDS$fill[i], FLOOD_BANDS$text[i], band)
}

# A stacked bar of a row's people by band, as a share of its people (the rest live outside every band). `x` has people and people_rs_*.
band_bar_html <- function(x) {
  tot <- pmax(as.numeric(x$people), 1)
  segs <- vapply(seq_len(nrow(x)), function(i) {
    w <- vapply(FLOOD_BANDS$col, function(cc) 100 * as.numeric(x[[paste0("people_", cc)]][i]) / tot[i], numeric(1))
    w[is.na(w)] <- 0
    paste0("<div class=\"band-bar\" role=\"img\" aria-label=\"", paste(sprintf("%s %.0f%%", FLOOD_BANDS$band, w), collapse = ", "), "\">",
           paste(sprintf("<i style=\"width:%.2f%%;background:%s\"></i>", w, FLOOD_BANDS$fill), collapse = ""), "</div>")
  }, character(1))
  segs
}

# A link that opens an area's detail page (the server handles input$area_open).
# The same link, but to the short Target Area Summary in Current Situation. The Overview list and map use this one; the full page keeps area_open_link().
area_report_link <- function(id, label, class = NULL) {
  sprintf("<a href=\"#\"%s onclick=\"Shiny.setInputValue('area_report','%s',{priority:'event'});return false;\">%s</a>",
          if (is.null(class)) "" else sprintf(" class=\"%s\"", htmltools::htmlEscape(class)),
          gsub("[^A-Za-z0-9_.-]", "", id), htmltools::htmlEscape(label))
}

# The in-force row for one area, or NULL. `f` is fetch_warnings_in_force(); an area with two rows (it should not happen) gives the severest.
inforce_pick <- function(f, id) {
  if (is.null(f) || nrow(f) == 0L || is.null(id) || !nzchar(id %||% "")) return(NULL)
  x <- as.data.frame(f, stringsAsFactors = FALSE)
  x <- x[x$flood_area_id == id, , drop = FALSE]
  if (nrow(x) == 0L) return(NULL)
  x[order(x$severity_level)[1L], , drop = FALSE]
}

# The EA's message text, safe to show: escaped, with its line breaks kept by CSS. A missing or empty message says so, never a blank.
inforce_message_text <- function(msg) {
  m <- if (is.null(msg) || length(msg) == 0L || is.na(msg[1L])) "" else trimws(as.character(msg[1L]))
  if (!nzchar(m)) "The Environment Agency has not published a message for this area." else m
}

area_open_link <- function(id, label) {
  sprintf("<a href=\"#\" onclick=\"Shiny.setInputValue('area_open','%s',{priority:'event'});return false;\">%s</a>",
          gsub("[^A-Za-z0-9_.-]", "", id), htmltools::htmlEscape(label))
}

# Constituency names per area code, joined, from the area to constituency links (the overlaps at or above the app's minimum).
area_constituency_names <- function(links, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(links) || nrow(links) == 0L) return(character())
  l <- as.data.frame(links)
  l <- l[is.na(l$share_of_area_in_constituency) | l$share_of_area_in_constituency >= min_pct, , drop = FALSE]
  l <- l[order(-l$share_of_area_in_constituency), , drop = FALSE]
  vapply(split(l$constituency_name, l$ea_area_code), function(v) paste(unique(v), collapse = ", "), character(1))
}

# The map popup block for warning or alert areas: the figures from the exposure table, in the layout of the design. One string per code,
# empty where the table has no row, so the popup is unchanged when the figures are not built yet.
area_exposure_popup <- function(codes, exposure, constituencies = NULL) {
  if (is.null(exposure) || nrow(exposure) == 0L) return(rep("", length(codes)))
  i <- match(codes, exposure$area_id)
  n <- function(v) ifelse(is.na(v), "none", formatC(round(v), format = "d", big.mark = ","))
  row <- function(k, v) sprintf("<tr><td>%s</td><td class=\"n\">%s</td></tr>", k, v)
  cons <- if (is.null(constituencies)) rep(NA_character_, length(codes)) else unname(constituencies[codes])
  out <- paste0(
    "<table class=\"popup-figs\">",
    row("People", sprintf("<b>%s</b>", n(exposure$people[i]))),
    row("Aged 65 or over", n(exposure$over65[i])),
    row("In High or Medium bands (rivers and sea)", sprintf("<b>%s</b> people, <b>%s</b> households", n(exposure$people_rs_high_medium[i]), n(exposure$households_rs_high_medium[i]))),
    row("Critical sites", sprintf("<b>%s</b> (%s in High or Medium)", n(exposure$sites[i]), n(exposure$sites_rs_high_medium[i]))),
    ifelse(is.na(cons) | !nzchar(cons), "", row("Constituencies", htmltools::htmlEscape(cons))),
    "</table>", "<div>", ifelse(is.na(i), "", area_open_link(codes, "Open the Target Area page")), "</div>")
  out[is.na(i)] <- ""
  out
}

# The cells whose centre lies inside a shape (sf, longitude and latitude). `cells` has the corner columns from grid_cell_corners().
cells_in_shape <- function(cells, shape) {
  if (nrow(cells) == 0L) return(cells)
  pts <- sf::st_as_sf(data.frame(x = (cells$lng1 + cells$lng2) / 2, y = (cells$lat1 + cells$lat2) / 2), coords = c("x", "y"), crs = 4326)
  hit <- lengths(suppressMessages(sf::st_intersects(pts, sf::st_union(sf::st_make_valid(sf::st_geometry(shape)))))) > 0L
  cells[hit, , drop = FALSE]
}

# Colours for the flood band view of a cell: the rivers and sea band from 0 (none) to 4 (High).
grid_band_colour <- function(haz) {
  cols <- c("#F3F2F1", FLOOD_BANDS$fill[c(4L, 3L, 2L, 1L)])
  cols[pmin(pmax(round(as.numeric(haz)), 0L), 4L) + 1L]
}


# The geographies responders work to, in the order the Target Area page lists them, with the heading each gets. Ward is in the export only:
# an area can touch dozens, which would swamp the page.
RESPONDER_GEOGRAPHIES <- c(police_force_area = "Police force", fire_and_rescue_authority = "Fire and rescue authority",
                           combined_authority = "Combined authority", local_authority_district = "District or unitary authority",
                           county_or_unitary = "County or unitary authority", constituency = "Constituency", region = "Region")


# A link that opens the Guide and scrolls to one entry (the cards have the id guide-<id>). The Guide may still be drawing when the tab opens,
# so the scroll retries for about two seconds. Used where a figure needs a route to how it was made.
guide_link_html <- function(entry, label) {
  entry <- gsub("[^A-Za-z0-9_-]", "", entry)
  sprintf(paste0("<a href=\"#\" onclick=\"Shiny.setInputValue('nav_to','Guide',{priority:'event'});var n=0,t=setInterval(function(){",
                 "var e=document.getElementById('guide-%s');n++;if(e){e.scrollIntoView({behavior:'smooth'});clearInterval(t);}else if(n>10){clearInterval(t);}},200);return false;\">%s</a>"),
          entry, htmltools::htmlEscape(label))
}


# ---- Shareable links -------------------------------------------------------------------------------------------------
# URL bookmarking writes every input into the address. The tables and maps add inputs of their own (the selected rows, every row in the
# current order, the paging state, the map bounds, zoom and last click), and a table of thousands of areas puts thousands of numbers in the
# link. A link past about 2,000 characters fails in a browser, a proxy or a chat tool. These are view mechanics, not the view, so they are
# left out. A text box that happens to end in _search is kept: only a DT's own search input, which sits beside a _state input, is dropped.
bookmark_noise <- function(input_names) {
  tbl <- grepl("_(rows_selected|rows_current|rows_all|row_last_clicked|cell_clicked|cells_selected|columns_selected|search_columns|state)$", input_names)
  state_ids <- sub("_state$", "", input_names[grepl("_state$", input_names)])
  dt_search <- grepl("_search$", input_names) & sub("_search$", "", input_names) %in% state_ids
  map <- grepl("_(bounds|center|zoom|click|shape_click|shape_mouseover|shape_mouseout|marker_click|marker_mouseover|marker_mouseout|groups|geojson_click)$", input_names)
  input_names[tbl | dt_search | map]
}


# ---- The one-page area brief ----------------------------------------------------------------------------------------------
# A one-page PDF for one warning or alert area: the figures, the people by band, the critical sites in a High or Medium band, who responds, the
# constituencies. area_brief_content() turns the area's rows into plain text (tested without drawing anything); area_brief_pdf() draws it with
# the grid package that ships with R, so no extra package or browser is needed on the server. `a` is the area's row from the exposure table,
# `sites` its sites (name, site_type, band, rofrs_rank; NULL when not built), `geos` its responder rows (geography, name, code, people; NULL when
# not built) and `cons` its constituency names as one string.
area_brief_content <- function(a, sites = NULL, geos = NULL, cons = NA_character_, generated = Sys.time(), econ = NULL) {
  n <- function(v) ifelse(is.na(v), "none", formatC(round(as.numeric(v)), format = "d", big.mark = ","))
  pct <- function(v) sprintf("%.0f%%", 100 * as.numeric(v))
  has <- function(col) length(a[[col]]) == 1L && !is.na(a[[col]])
  bands <- do.call(rbind, lapply(seq_len(nrow(FLOOD_BANDS)), function(i) {
    cc <- FLOOD_BANDS$col[i]
    data.frame(band = FLOOD_BANDS$band[i], range = FLOOD_BANDS$range[i], share = pct(a[[paste0("people_", cc)]] / max(a$people, 1)),
               people = n(a[[paste0("people_", cc)]]), households = n(a[[paste0("households_", cc)]]), stringsAsFactors = FALSE)
  }))
  site_rows <- NULL; sites_note <- NULL
  if (is.null(sites)) sites_note <- "The list of named sites is not available."
  else {
    s <- as.data.frame(sites); s <- s[!is.na(s$rofrs_rank) & s$rofrs_rank >= 3, , drop = FALSE]
    if (nrow(s) == 0L) sites_note <- "None of the critical sites is in a High or Medium band."
    else {
      k <- seq_len(min(nrow(s), 18L))
      site_rows <- data.frame(name = site_display_name(s$name[k], s$site_type[k]), type = s$site_type[k], band = s$band[k], stringsAsFactors = FALSE)
      if (nrow(s) > 18L) sites_note <- sprintf("The first 18 of %d. The area page has them all.", nrow(s))
    }
  }
  resp <- NULL; resp_note <- NULL
  if (is.null(geos) || nrow(geos) == 0L) resp_note <- "Who responds is not available."
  else {
    g <- as.data.frame(geos)
    resp <- do.call(rbind, lapply(names(RESPONDER_GEOGRAPHIES), function(geo) {
      x <- g[g$geography == geo, , drop = FALSE]
      if (nrow(x) == 0L) return(NULL)
      x <- x[order(-x$people), , drop = FALSE]; x <- x[seq_len(min(nrow(x), 4L)), , drop = FALSE]
      nm <- ifelse(is.na(x$name) | !nzchar(x$name), x$code, x$name)
      data.frame(what = RESPONDER_GEOGRAPHIES[[geo]], who = paste0(nm, " (", n(x$people), ")", collapse = "; "), stringsAsFactors = FALSE)
    }))
  }
  list(
    title = as.character(a$area_name),
    subtitle = paste0(a$type_text, " ", a$area_id, if (has("county")) paste0(" - ", a$county) else "",
                      if (has("risk_score")) sprintf(" - risk score %.1f of 100", a$risk_score) else ""),
    kpis = data.frame(value = c(n(a$people), n(a$households), n(a$over65), pct(a$share_people_imd_1_2), n(a$sites)),
                      label = c("people", "households", sprintf("aged 65 or over (%s)", pct(a$over65 / max(a$people, 1))),
                                "in the most deprived 20% of neighbourhoods", "critical sites"), stringsAsFactors = FALSE),
    summary = paste0(n(a$people_rs_high_medium), " people (", pct(a$share_people_high_medium), ") and ", n(a$households_rs_high_medium),
                     " households are in a High or Medium band for flooding from rivers and the sea. ", n(a$people_shared), " people are also in another area of this kind.",
                     if (!is.null(econ) && nzchar(econ)) paste0(" ", econ) else ""),
    bands = bands, sites = site_rows, sites_note = sites_note, responders = resp, responders_note = resp_note,
    constituencies = if (is.na(cons) || !nzchar(cons)) "Not available." else cons,
    footer = paste0("Rivers and the sea only: surface water is not counted. People are the Census 2021 output area total shared among the addresses in it, ",
                    "so small counts are estimates. Areas of one kind overlap, so a person can be in more than one area. Prepared ", format(generated, "%d %b %Y %H:%M"), "."))
}

# Draws the content on A4 with grid and writes it to `file`. One page for a normal area; a long list simply starts a second page.
# cairo_pdf handles any characters in names; without cairo the plain pdf device is used with names reduced to ASCII.
brief_pdf <- function(file, title, subtitle, kpis, blocks, footer, banner = "Restricted: built from address-level data. Handle as the data is classified.") {
  use_cairo <- isTRUE(capabilities("cairo"))
  txt <- if (use_cairo) function(x) as.character(x) else function(x) iconv(as.character(x), to = "ASCII//TRANSLIT", sub = "?")
  if (use_cairo) grDevices::cairo_pdf(file, width = 8.27, height = 11.69, family = "sans") else grDevices::pdf(file, width = 8.27, height = 11.69)
  on.exit(grDevices::dev.off(), add = TRUE)
  W <- 8.27; H <- 11.69; M <- 0.6; X1 <- W - M
  ink <- "#0B0C0C"; grey <- "#505A5F"; navy <- "#053D7E"; line <- "#B1B4B6"
  grid::grid.newpage()
  y <- M                                                   # inches from the top
  gp <- function(size, bold = FALSE, col = ink) grid::gpar(fontsize = size, fontface = if (bold) "bold" else "plain", col = col, lineheight = 1.15)
  u <- function(v) grid::unit(v, "inches")
  yy <- function(v) u(H - v)                               # a y from the top as a grid y from the bottom
  pages <- 1L
  room <- function(need) { if (y + need > H - M) { grid::grid.newpage(); y <<- M; pages <<- pages + 1L } }
  put <- function(label, x, size = 9, bold = FALSE, col = ink, just = "left", at = y) {
    grid::grid.text(txt(label), x = u(x), y = yy(at), just = c(just, "top"), gp = gp(size, bold, col))
  }
  wrap <- function(label, width, size = 9, bold = FALSE) {
    w <- function(s) grid::convertWidth(grid::grobWidth(grid::textGrob(txt(s), gp = gp(size, bold))), "inches", valueOnly = TRUE)
    out <- character()
    for (para in strsplit(as.character(label), "\n", fixed = TRUE)[[1L]]) {
      words <- strsplit(para, " ", fixed = TRUE)[[1L]]; cur <- ""
      for (wd in words) {
        try_ <- if (nzchar(cur)) paste(cur, wd) else wd
        if (w(try_) > width && nzchar(cur)) { out <- c(out, cur); cur <- wd } else cur <- try_
      }
      out <- c(out, cur)
    }
    out
  }
  para <- function(label, size = 9, col = ink, width = X1 - M, gap = 0.06) {
    ls <- wrap(label, width, size); lh <- size * 1.25 / 72; h <- length(ls) * lh
    if (h + gap <= H - 2 * M) {                         # a paragraph that fits on a page is kept together
      room(h + gap); for (i in seq_along(ls)) put(ls[i], M, size, col = col, at = y + (i - 1L) * lh); y <<- y + h + gap
    } else {                                            # one longer than a page runs on, line by line, over as many pages as it needs
      for (i in seq_along(ls)) { room(lh); put(ls[i], M, size, col = col, at = y); y <<- y + lh }
      y <<- y + gap
    }
  }
  heading <- function(label) {
    room(0.45); y <<- y + 0.12; put(label, M, 11, TRUE); y <<- y + 0.2
    grid::grid.lines(x = u(c(M, X1)), y = yy(c(y, y)), gp = grid::gpar(col = navy, lwd = 1.6)); y <<- y + 0.07
  }
  chip <- function(band, x, at = y) {
    i <- match(band, FLOOD_BANDS$band); if (is.na(i)) { put(band, x, 8, at = at); return(invisible()) }
    wd <- grid::convertWidth(grid::grobWidth(grid::textGrob(band, gp = gp(7.5, TRUE))), "inches", valueOnly = TRUE) + 0.12
    grid::grid.rect(x = u(x), y = yy(at - 0.02), width = u(wd), height = u(0.15), just = c("left", "top"), gp = grid::gpar(fill = FLOOD_BANDS$fill[i], col = NA))
    grid::grid.text(band, x = u(x + 0.06), y = yy(at - 0.012), just = c("left", "top"), gp = gp(7.5, TRUE, FLOOD_BANDS$text[i]))
  }
  table <- function(head, rows, xs, aligns, chips = integer(), rh = 0.205) {
    room(rh * (nrow(rows) + 1L) + 0.05)
    for (j in seq_along(head)) put(head[j], if (aligns[j] == "right") xs[j + 1L] else xs[j], 8, TRUE, just = aligns[j])
    y <<- y + rh; grid::grid.lines(x = u(c(M, X1)), y = yy(c(y - 0.03, y - 0.03)), gp = grid::gpar(col = ink, lwd = 1.4))
    for (i in seq_len(nrow(rows))) {
      room(rh)
      for (j in seq_along(head)) {
        if (j %in% chips) chip(rows[i, j], xs[j]) else put(rows[i, j], if (aligns[j] == "right") xs[j + 1L] else xs[j], 8.5, just = aligns[j])
      }
      y <<- y + rh; grid::grid.lines(x = u(c(M, X1)), y = yy(c(y - 0.03, y - 0.03)), gp = grid::gpar(col = line, lwd = 0.6))
    }
    y <<- y + 0.03
  }

  # banner
  if (!is.null(banner)) {
    grid::grid.rect(x = u(M), y = yy(y), width = u(X1 - M), height = u(0.24), just = c("left", "top"), gp = grid::gpar(fill = "#FFF4D6", col = "#8A5A00", lwd = 0.8))
    put(banner, M + 0.08, 8, at = y + 0.055); y <- y + 0.42
  }
  for (l in wrap(title, X1 - M, 21, TRUE)) { put(l, M, 21, TRUE); y <- y + 0.36 }
  para(subtitle, 9.5, grey, gap = 0.12)
  # figures
  k <- kpis; cw <- if (is.null(k)) 1 else (X1 - M) / nrow(k)
  for (i in seq_len(if (is.null(k)) 0L else nrow(k))) {
    x0 <- M + (i - 1L) * cw
    grid::grid.rect(x = u(x0), y = yy(y), width = u(cw - 0.12), height = u(0.045), just = c("left", "top"), gp = grid::gpar(fill = navy, col = NA))
    put(k$value[i], x0, 17, TRUE, at = y + 0.08)
    ls <- wrap(k$label[i], cw - 0.15, 7.5); for (j in seq_along(ls)) put(ls[j], x0, 7.5, col = grey, at = y + 0.42 + (j - 1L) * 0.12)
  }
  if (!is.null(k)) y <- y + 0.88
  for (bl in blocks) {
    if (is.null(bl)) next
    switch(bl$type,
      para = para(bl$text, bl$size %||% 9.5, bl$col %||% ink),
      note = para(bl$text, 8.5, grey),
      heading = heading(bl$text),
      table = table(bl$head, as.matrix(bl$rows), xs = c(M + bl$xs, X1), aligns = bl$aligns, chips = bl$chips %||% integer()),
      kv = for (i in seq_len(nrow(bl$rows))) {
        ls <- wrap(bl$rows$who[i], X1 - M - 2.1, 8.5); h <- max(length(ls) * 0.15, 0.2); room(h + 0.04)
        put(bl$rows$what[i], M, 8.5, TRUE)
        for (j in seq_along(ls)) put(ls[j], M + 2.1, 8.5, at = y + (j - 1L) * 0.15)
        y <- y + h + 0.04; grid::grid.lines(x = u(c(M, X1)), y = yy(c(y - 0.025, y - 0.025)), gp = grid::gpar(col = line, lwd = 0.6))
      })
  }
  room(0.7); y <- y + 0.1
  grid::grid.lines(x = u(c(M, X1)), y = yy(c(y, y)), gp = grid::gpar(col = line, lwd = 0.6)); y <- y + 0.06
  para(footer, 7.5, grey)
  invisible(structure(file, pages = pages))          # the number of pages is returned so a test can see a long text run on
}

# The area brief: the figures, the bands, the sites in a High or Medium band, who responds, the constituencies (see area_brief_content()).
area_brief_pdf <- function(file, content) {
  b <- content$bands
  brief_pdf(file, content$title, content$subtitle, content$kpis, footer = content$footer, blocks = list(
    list(type = "para", text = content$summary),
    list(type = "heading", text = "By flood band"),
    list(type = "table", head = c("Band", "", "Share of people", "People", "Households"), rows = cbind(b$band, b$range, b$share, b$people, b$households),
         xs = c(0, 0.9, 3.3, 4.5, 5.8), aligns = c("left", "left", "right", "right", "right"), chips = 1L),
    list(type = "heading", text = "Critical sites in a High or Medium band"),
    if (!is.null(content$sites)) list(type = "table", head = c("Site", "Type", "Band"), rows = cbind(content$sites$name, content$sites$type, content$sites$band),
                                      xs = c(0, 3.9, 5.5), aligns = rep("left", 3), chips = 3L),
    if (!is.null(content$sites_note)) list(type = "note", text = content$sites_note),
    list(type = "heading", text = "Who responds"),
    if (!is.null(content$responders)) list(type = "kv", rows = content$responders),
    if (!is.null(content$responders_note)) list(type = "note", text = content$responders_note),
    list(type = "heading", text = "Constituencies"),
    list(type = "para", text = content$constituencies, size = 9)))
}

# Columns the area pages read that an older ea_area_exposure may not have yet. Missing ones are added empty (NA), so a page built before the
# column existed still draws, and says nothing rather than failing.
AREA_OPTIONAL_COLUMNS <- c("risk_score", "risk_score_max", "grid_cells")
ensure_area_columns <- function(x) {
  x <- data.table::as.data.table(x)
  for (cn in setdiff(AREA_OPTIONAL_COLUMNS, names(x))) data.table::set(x, j = cn, value = NA_real_)
  x
}

# The score bar in the Warning areas table: the number, and a bar from pale to deep magenta that fills with the score (0 to 100). "-" when blank.
score_bar_html <- function(score) {
  s <- suppressWarnings(as.numeric(score))
  w <- pmin(pmax(ifelse(is.na(s), 0, s), 0), 100)
  ifelse(is.na(s), "-", sprintf("<div class=\"score-cell\"><b>%.1f</b><div class=\"score-bar\"><i style=\"width:%.0f%%\"></i></div></div>", s, w))
}

# ---- Who is in the areas in force now -----------------------------------------------------------------------------------
# `f` is the areas in force (flood_area_id, severity_level 1 severe, 2 warning, 3 alert), `ex` the exposure table (kind, area_id, people,
# households, people_rs_high_medium) and `pairs` the pairs of areas of one kind that share people (kind, area_id_a, area_id_b, people).
# Warnings (severity 1 and 2) are counted against warning areas and alerts against alert areas, never added together. A person in two
# areas in force would be counted twice by a plain sum, so the people shared between pairs that are both in force are taken off once. That is
# exact for people in two areas and close for the rare person in three or more, hence "about". People at risk and households are scaled by the
# same share, because the pairs hold people only.
inforce_exposure_summary <- function(f, ex, pairs = NULL) {
  key <- inforce_summary_key(f, ex, pairs)
  hit <- .inforce_memo[[key]]
  if (!is.null(hit)) return(hit)
  out <- inforce_exposure_summary_calc(f, ex, pairs)
  if (length(ls(.inforce_memo, all.names = TRUE)) >= 20L) rm(list = ls(.inforce_memo, all.names = TRUE), envir = .inforce_memo)
  assign(key, out, envir = .inforce_memo)
  out
}

# The summary depends on the set of areas in force and on the two tables. The key is the sorted set of (area, level) and the size and total
# people of each table, so a new warning, a withdrawn one, or a rebuilt table gives a new key and the sum is done again. Twenty keys at most.
.inforce_memo <- new.env(parent = emptyenv())
inforce_summary_key <- function(f, ex, pairs) {
  fk <- if (is.null(f) || nrow(f) == 0L) "" else paste(sort(paste(f$flood_area_id, f$severity_level, sep = ":")), collapse = ",")
  tot <- function(x) if (is.null(x) || nrow(x) == 0L) "0" else paste(nrow(x), sum(as.numeric(x$people), na.rm = TRUE))
  paste(fk, tot(ex), tot(pairs), sep = "|")
}

inforce_exposure_summary_calc <- function(f, ex, pairs = NULL) {
  empty <- data.frame(kind = character(), areas = integer(), matched = integer(), people = numeric(), households = numeric(),
                      people_at_risk = numeric(), stringsAsFactors = FALSE)
  if (is.null(f) || nrow(f) == 0L || is.null(ex) || nrow(ex) == 0L) return(empty)
  f <- as.data.frame(f); ex <- as.data.frame(ex)
  rows <- lapply(c("flood_warning", "flood_alert"), function(k) {
    ids <- unique(f$flood_area_id[if (k == "flood_warning") f$severity_level %in% c(1L, 2L) else f$severity_level == 3L])
    if (length(ids) == 0L) return(NULL)
    e <- ex[ex$kind == k & ex$area_id %in% ids, , drop = FALSE]
    gross <- sum(e$people, na.rm = TRUE)
    shared <- 0
    if (!is.null(pairs) && nrow(pairs) > 0L) {
      p <- as.data.frame(pairs)
      p <- p[p$kind == k & p$area_id_a %in% e$area_id & p$area_id_b %in% e$area_id, , drop = FALSE]
      shared <- min(sum(p$people, na.rm = TRUE), gross)
    }
    keep <- if (gross > 0) (gross - shared) / gross else 1
    data.frame(kind = k, areas = length(ids), matched = nrow(e), people = (gross - shared),
               households = sum(e$households, na.rm = TRUE) * keep, people_at_risk = sum(e$people_rs_high_medium, na.rm = TRUE) * keep,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) empty else out
}


# The "Who responds" tables on the Target Area page: one per geography in RESPONDER_GEOGRAPHIES, biggest first, up to `top` rows each. `g` has
# geography, code, name, people, share_of_area_people and people_rs_high_medium. A geography the area has no rows for is left out; NULL when none.
# The tables are passed as unnamed children: a named child would be written as an HTML attribute and the section would draw empty.
responder_tables_ui <- function(g, top = 12L) {
  g <- as.data.frame(g)
  n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
  one <- function(geo, heading) {
    x <- g[g$geography == geo, , drop = FALSE]
    if (nrow(x) == 0L) return(NULL)
    x <- x[order(-x$people), , drop = FALSE]
    k <- seq_len(min(nrow(x), top))
    htmltools::tags$div(
      htmltools::tags$h3(heading),
      htmltools::tags$table(class = "responder-table",
        htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Name"), htmltools::tags$th(class = "n", "People"),
                                                 htmltools::tags$th(class = "n", "Share of the area"), htmltools::tags$th(class = "n", "At risk (High or Medium)"))),
        htmltools::tags$tbody(lapply(k, function(i)
          htmltools::tags$tr(htmltools::tags$td(if (is.na(x$name[i]) || !nzchar(x$name[i])) x$code[i] else x$name[i]), htmltools::tags$td(class = "n", n(x$people[i])),
                             htmltools::tags$td(class = "n", sprintf("%.0f%%", 100 * x$share_of_area_people[i])), htmltools::tags$td(class = "n", n(x$people_rs_high_medium[i])))))),
      if (nrow(x) > top) htmltools::tags$p(class = "app-caption", sprintf("The first %d of %d. The export has the rest.", top, nrow(x))))
  }
  tables <- unname(Filter(Negate(is.null), Map(one, names(RESPONDER_GEOGRAPHIES), unname(RESPONDER_GEOGRAPHIES))))
  if (length(tables) == 0L) return(NULL)
  do.call(htmltools::tags$div, c(list(class = "responder-grid"), tables))
}


# ---- Warning issue history for one area ---------------------------------------------------------------------------------
# `ep` is the area's episodes (start_time, end_time, duration_minutes, peak_level, had_severe, stale_open), as fetch_area_episodes() returns them.
area_issue_summary <- function(ep, now = Sys.time()) {
  empty <- list(total = 0L, last12 = 0L, severe = 0L, median_minutes = NA_real_, latest = as.POSIXct(NA, tz = "UTC"), in_force_since = as.POSIXct(NA, tz = "UTC"))
  if (is.null(ep) || nrow(ep) == 0L) return(empty)
  x <- data.table::as.data.table(ep)
  start <- as.POSIXct(x$start_time, tz = "UTC"); end <- as.POSIXct(x$end_time, tz = "UTC")
  stale <- is.na(end) & !is.na(x$stale_open) & as.logical(x$stale_open)
  open <- is.na(end) & !stale
  now <- as.POSIXct(now, tz = "UTC")
  list(total = nrow(x), last12 = sum(as.Date(start) > as.Date(now) - 365L), severe = sum(as.logical(x$had_severe), na.rm = TRUE),
       median_minutes = if (any(!is.na(x$duration_minutes))) stats::median(as.numeric(x$duration_minutes), na.rm = TRUE) else NA_real_,
       latest = max(start), in_force_since = if (any(open)) min(start[open]) else as.POSIXct(NA, tz = "UTC"))
}

# Issues per calendar month for the last `months` months, split into alerts, warnings and severe warnings, with zero months kept so the chart has no gaps.
issue_counts_by_month <- function(ep, now = Sys.time(), months = 36L) {
  first <- seq(as.Date(format(as.Date(as.POSIXct(now, tz = "UTC")), "%Y-%m-01")), by = "-1 month", length.out = months)
  grid <- data.table::CJ(month = rev(first), level = c("Flood alert", "Flood warning", "Severe flood warning"), sorted = FALSE)
  grid[, n := 0L]
  if (!is.null(ep) && nrow(ep) > 0L) {
    x <- data.table::as.data.table(ep)
    lv <- ifelse(as.logical(x$had_severe) %in% TRUE, "Severe flood warning", ifelse(x$ea_area_type == "flood_alert", "Flood alert", "Flood warning"))
    m <- as.Date(format(as.POSIXct(x$start_time, tz = "UTC"), "%Y-%m-01"))
    cnt <- data.table::data.table(month = m, level = lv)[, .N, by = .(month, level)]
    grid <- merge(grid[, .(month, level)], cnt, by = c("month", "level"), all.x = TRUE)
    grid[is.na(N), N := 0L]; data.table::setnames(grid, "N", "n")
  }
  grid[order(month, level)]
}


# ---- Gauges near thresholds ------------------------------------------------------------------------------------------------
# `raw` is fetch_threshold_board(): one row per Observed flood warning threshold linked to a gauge measure, with the newest level (last_value,
# last_time) and the level two to four hours ago (value_3h_ago). For each warning area and gauge the lowest Response (RES) threshold is the one that
# matters; where an area has none, its lowest threshold of any type is used. Headroom is the threshold minus the level in metres, so it needs no
# datum. A rate of rise comes from the two readings, in metres an hour, and an estimated time to the threshold only when the level is rising.
# `ex` is the exposure table (area_id, area_name, people, people_rs_high_medium) so rows can be ranked by who is below them.
threshold_board_rows <- function(raw, ex = NULL, now = Sys.time(), within_m = 1, rising_only = FALSE, stale_hours = 3, inforce = NULL, potential = NULL, keep_further = FALSE) {
  empty <- data.frame(area_id = character(), area_name = character(), measure_uri = character(), gauge = character(), river = character(), last_value = numeric(), last_time = as.POSIXct(character(), tz = "UTC"),
                      threshold = numeric(), label = character(), headroom = numeric(), rate = numeric(), eta_hours = numeric(), status = character(),
                      people_at_risk = numeric(), people = numeric(), in_force = character(), potential = character(), tidal = logical(), max_24h = numeric(), stringsAsFactors = FALSE)
  if (is.null(raw) || nrow(raw) == 0L) return(empty)
  x <- as.data.frame(raw, stringsAsFactors = FALSE)
  for (cn in c("target_area", "type", "label_prefix", "gauge_station", "gauge_river", "gauge_qualifier")) if (!(cn %in% names(x))) x[[cn]] <- NA_character_
  if (!("max_24h" %in% names(x))) x$max_24h <- NA_real_
  x$threshold <- as.numeric(x$value_in_measure_unit); x$last_value <- as.numeric(x$last_value); x$value_3h_ago <- as.numeric(x$value_3h_ago)
  x$last_time <- as.POSIXct(x$last_time, tz = "UTC")
  now <- as.POSIXct(now, tz = "UTC")
  x <- x[!is.na(x$target_area) & nzchar(x$target_area) & !is.na(x$last_value) & !is.na(x$last_time) &
         as.numeric(difftime(now, x$last_time, units = "hours")) <= stale_hours, , drop = FALSE]
  if (nrow(x) == 0L) return(empty)
  key <- paste(x$target_area, x$measure_uri, sep = "\r")
  keep <- unlist(lapply(split(seq_len(nrow(x)), key), function(i) {
    res <- i[!is.na(x$type[i]) & toupper(x$type[i]) == "RES"]
    use <- if (length(res) > 0L) res else i
    use[which.min(x$threshold[use])]
  }))
  y <- x[keep, , drop = FALSE]
  y$headroom <- y$threshold - y$last_value
  hrs <- 3
  y$rate <- ifelse(is.na(y$value_3h_ago), NA_real_, (y$last_value - y$value_3h_ago) / hrs)
  y$eta_hours <- ifelse(!is.na(y$rate) & y$rate > 0.01 & y$headroom > 0, y$headroom / y$rate, NA_real_)
  rising <- !is.na(y$rate) & y$rate > 0.01
  y$status <- ifelse(y$headroom <= 0, "At or above", ifelse(y$headroom <= within_m & rising, "Close and rising", ifelse(y$headroom <= within_m, "Close", "Further")))
  if (!isTRUE(keep_further)) y <- y[y$status != "Further", , drop = FALSE]
  if (isTRUE(rising_only)) y <- y[y$status %in% c("At or above", "Close and rising"), , drop = FALSE]
  if (nrow(y) == 0L) return(empty)
  e <- if (is.null(ex)) NULL else as.data.frame(ex)
  m <- if (is.null(e)) rep(NA_integer_, nrow(y)) else match(y$target_area, e$area_id)
  out <- data.frame(area_id = y$target_area, area_name = ifelse(is.na(m), y$target_area, e$area_name[m]), measure_uri = y$measure_uri,
                    gauge = y$gauge_station, river = y$gauge_river, last_value = y$last_value, last_time = y$last_time, threshold = y$threshold,
                    label = ifelse(is.na(y$label_prefix), ifelse(is.na(y$type), "", y$type), y$label_prefix), headroom = y$headroom, rate = y$rate, eta_hours = y$eta_hours,
                    status = y$status, people_at_risk = if (is.null(e)) NA_real_ else e$people_rs_high_medium[m], people = if (is.null(e)) NA_real_ else e$people[m],
                    in_force = "", potential = "", tidal = is_tidal_gauge(y$gauge_qualifier), max_24h = suppressWarnings(as.numeric(y$max_24h)), stringsAsFactors = FALSE)
  # flags: what the Environment Agency has in force for the area now (the severest if more than one), and, where nothing is, what the latest forecast
  # puts a risk polygon over (the highest risk and the first day)
  if (!is.null(inforce) && nrow(inforce) > 0L) {
    f <- as.data.frame(inforce); f <- f[f$severity_level %in% 1:3, , drop = FALSE]
    sev <- tapply(f$severity_level, f$flood_area_id, min)
    s <- sev[out$area_id]
    out$in_force <- ifelse(is.na(s), "", unname(IN_FORCE_LABELS[as.character(s)]))
  }
  if (!is.null(potential) && nrow(potential) > 0L) {
    p <- as.data.frame(potential)
    worst <- tapply(p$worst_rank, p$ea_area_code, max); first <- tapply(p$first_day, p$ea_area_code, min)
    w <- worst[out$area_id]; d <- first[out$area_id]
    out$potential <- ifelse(is.na(w) | out$in_force != "", "", sprintf("%s risk, from day %d", RANK_LABELS[w + 1L], as.integer(d)))
  }
  rank <- c(`At or above` = 1L, `Close and rising` = 2L, Close = 3L, Further = 4L)[out$status]
  out[order(rank, ifelse(is.na(out$eta_hours), Inf, out$eta_hours), out$headroom, -ifelse(is.na(out$people_at_risk), 0, out$people_at_risk)), , drop = FALSE]
}

# "+0.12 m/h" with an arrow, or "steady", or a dash when there is no earlier reading.
trend_label <- function(rate) {
  ifelse(is.na(rate), "-", ifelse(rate > 0.01, sprintf("\u2191 %+.2f m/h", rate), ifelse(rate < -0.01, sprintf("\u2193 %+.2f m/h", rate), "steady")))
}

# ---- Constituency brief and the flags -------------------------------------------------------------------------------------
CONST_OPTIONAL_COLUMNS <- c("sites", "sites_health", "sites_education", "sites_emergency", "sites_utilities", "sites_rs_high_medium")
ensure_const_columns <- function(x) {
  x <- data.table::as.data.table(x)
  for (cn in setdiff(CONST_OPTIONAL_COLUMNS, names(x))) data.table::set(x, j = cn, value = NA_real_)
  x
}

IN_FORCE_LABELS <- c(`1` = "Severe flood warning", `2` = "Flood warning", `3` = "Flood alert")

# The areas in force now, and the potential ones under the latest forecast, that belong to one constituency by the app's overlap rule (an area is in a
# constituency when at least min_pct of it lies inside). `f` is fetch_warnings_in_force() (flood_area_id, severity_level, description, time_raised),
# `pot` is fetch_potential_area_list() (ea_area_code, ea_area_name, ea_area_type, worst_rank, first_day) and `links` is fetch_area_constituency_links().
# Both are sorted: severest first, then the highest risk and the soonest day.
constituency_flags <- function(f, pot, links, constituency_id, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  codes <- if (is.null(links) || nrow(links) == 0L) character() else {
    l <- as.data.frame(links); l <- l[l$constituency_id == constituency_id & (is.na(l$share_of_area_in_constituency) | l$share_of_area_in_constituency >= min_pct), , drop = FALSE]
    unique(l$ea_area_code)
  }
  inf <- data.frame(area = character(), level = character(), since = as.POSIXct(character(), tz = "UTC"), severity = integer(), stringsAsFactors = FALSE)
  if (!is.null(f) && nrow(f) > 0L) {
    x <- as.data.frame(f); x <- x[x$flood_area_id %in% codes & x$severity_level %in% 1:3, , drop = FALSE]
    if (nrow(x) > 0L) {
      inf <- data.frame(area = ifelse(is.na(x$description) | !nzchar(x$description), x$flood_area_id, x$description), level = unname(IN_FORCE_LABELS[as.character(x$severity_level)]),
                        since = as.POSIXct(x$time_raised, tz = "UTC"), severity = as.integer(x$severity_level), stringsAsFactors = FALSE)
      inf <- inf[order(inf$severity, inf$area), , drop = FALSE]
    }
  }
  potd <- data.frame(area = character(), type = character(), risk = character(), first_day = integer(), rank = integer(), stringsAsFactors = FALSE)
  if (!is.null(pot) && nrow(pot) > 0L) {
    y <- as.data.frame(pot); y <- y[y$ea_area_code %in% codes & !(y$ea_area_code %in% (if (!is.null(f) && nrow(f) > 0L) f$flood_area_id[f$severity_level %in% 1:3] else character())), , drop = FALSE]
    if (nrow(y) > 0L) {
      potd <- data.frame(area = y$ea_area_name, type = ifelse(y$ea_area_type == "flood_alert", "Flood alert", "Flood warning"), risk = RANK_LABELS[y$worst_rank + 1L],
                         first_day = as.integer(y$first_day), rank = as.integer(y$worst_rank), stringsAsFactors = FALSE)
      potd <- potd[order(-potd$rank, potd$first_day, potd$area), , drop = FALSE]
    }
  }
  # Without the feed, or the links that place an area in a constituency, an empty table means "not known" and not "none".
  list(in_force = inf, potential = potd, in_force_known = !is.null(f) && !is.null(links), potential_known = !is.null(pot) && !is.null(links))
}

# Plain text for one constituency's brief. `c` is its row of the constituency exposure table, `sit` its row of the situation table (MP, five day
# forecast, counts in force), `inforce_read_at` when the warnings were last read if they can no longer be refreshed, `sites` its sites, `flags` from constituency_flags(), `hist` from area_issue_summary() over its episodes.
constituency_brief_content <- function(c, sit = NULL, sites = NULL, flags = NULL, hist = NULL, statement_label = NA_character_, pot_label = "Low",
                                       generated = Sys.time(), inforce_read_at = NULL) {
  n <- function(v) ifelse(is.na(v), "none", formatC(round(as.numeric(v)), format = "d", big.mark = ","))
  pct <- function(v) sprintf("%.0f%%", 100 * as.numeric(v))
  has <- function(x, col) !is.null(x) && length(x[[col]]) == 1L && !is.na(x[[col]])
  gap_w <- c$people_high_medium_not_in_warning_area; gap_a <- c$people_high_medium_not_in_alert_area
  mp <- if (has(sit, "mp_name")) paste0(" - MP: ", sit$mp_name, if (has(sit, "mp_party")) paste0(" (", sit$mp_party, ")") else "") else ""
  site_rows <- NULL; sites_note <- NULL
  if (is.null(sites)) sites_note <- "The list of named sites is not available."
  else {
    s <- as.data.frame(sites); s <- s[!is.na(s$rofrs_rank) & s$rofrs_rank >= 3, , drop = FALSE]
    if (nrow(s) == 0L) sites_note <- "None of the critical sites is in a High or Medium band."
    else {
      k <- seq_len(min(nrow(s), 14L))
      site_rows <- data.frame(name = site_display_name(s$name[k], s$site_type[k]), type = s$site_type[k], band = s$band[k], stringsAsFactors = FALSE)
      if (nrow(s) > 14L) sites_note <- sprintf("The first 14 of %d.", nrow(s))
    }
  }
  forecast <- NULL
  if (!is.null(sit) && all(paste0("fgs_rank_day", 1:5) %in% names(sit))) {
    r <- vapply(1:5, function(d) { v <- suppressWarnings(as.integer(sit[[paste0("fgs_rank_day", d)]])); if (is.na(v)) 0L else v }, integer(1))
    base <- tryCatch(as.Date(substr(sit$fgs_issued_at[1L], 1L, 10L)), error = function(e) NA)
    forecast <- data.frame(day = paste("Day", 1:5), date = if (is.na(base)) "" else format(base + 0:4, "%a %d %b"), risk = RANK_LABELS[r + 1L], stringsAsFactors = FALSE)
  }
  list(
    title = as.character(c$constituency_name),
    subtitle = paste0("Constituency ", c$constituency_code, mp),
    kpis = data.frame(value = c(n(c$people), n(c$people_rs_high_medium), n(gap_w), n(c$sites), if (is.null(hist)) "-" else as.character(hist$last12)),
                      label = c("people", sprintf("in a High or Medium band for rivers and the sea (%s)", pct(c$people_rs_high_medium / max(c$people, 1))),
                                "of those in no flood warning area", "critical sites", "alerts or warnings issued in the last 12 months"), stringsAsFactors = FALSE),
    summary = paste0(n(c$people_rs_high_medium), " people are in a High or Medium band, and ", n(gap_w), " of them (", pct(gap_w / max(c$people_rs_high_medium, 1)),
                     ") are in no flood warning area; ", n(gap_a), " are in no flood alert area. ", n(c$people_fz3), " people are in Flood Zone 3."),
    in_force = flags$in_force, potential = flags$potential, in_force_known = !isFALSE(flags$in_force_known), potential_known = !isFALSE(flags$potential_known),
    in_force_note = if (is.null(inforce_read_at) || is.na(inforce_read_at)) NULL else
      sprintf("The warnings in force could not be refreshed when this was prepared. These were read at %s UTC and may have changed.", format(inforce_read_at, "%d %b %H:%M", tz = "UTC")),
    pot_label = pot_label, statement_label = statement_label, forecast = forecast,
    sites = site_rows, sites_note = sites_note,
    history = if (is.null(hist)) "The warning history is not available." else
      sprintf("%d alerts or warnings were issued for the areas in this constituency in the last 12 months and %d in all; %d reached a severe flood warning.", hist$last12, hist$total, hist$severe),
    footer = paste0("Rivers and the sea only: surface water is not counted. People are the Census 2021 output area total shared among the addresses in it, so small counts ",
                    "are estimates. In force is as the Environment Agency feed reports it. Potential means an area lies under a forecast risk polygon, not that a warning will be issued. ",
                    "Prepared ", format(generated, "%d %b %Y %H:%M"), "."))
}

constituency_brief_pdf <- function(file, content) {
  inf <- content$in_force; pot <- content$potential; f <- content$forecast
  brief_pdf(file, content$title, content$subtitle, content$kpis, footer = content$footer, blocks = list(
    list(type = "para", text = content$summary),
    list(type = "heading", text = "In force now"),
    if (nrow(inf) > 0L) list(type = "table", head = c("Area", "Level", "Since"), rows = cbind(inf$area, inf$level, format(inf$since, "%d %b %H:%M", tz = "UTC")),
                             xs = c(0, 4.0, 5.6), aligns = rep("left", 3))
    else list(type = "note", text = if (isFALSE(content$in_force_known)) "The warnings in force could not be read when this was prepared, so some may be in force. Check before relying on this page."
                                    else "No flood alert or flood warning is in force in this constituency."),
    if (!is.null(content$in_force_note)) list(type = "note", text = content$in_force_note),
    list(type = "heading", text = "Potential: under the latest forecast"),
    if (nrow(pot) > 0L) list(type = "table", head = c("Area", "Type", "Highest risk", "From day"), rows = cbind(pot$area, pot$type, pot$risk, pot$first_day),
                             xs = c(0, 3.4, 4.9, 6.3), aligns = rep("left", 4))
    else if (isFALSE(content$potential_known)) list(type = "note", text = "The areas under the forecast could not be read when this was prepared.")
    else list(type = "note", text = sprintf("No flood alert or flood warning area lies under a risk polygon of %s or above.", content$pot_label)),
    list(type = "note", text = sprintf("Areas in this constituency under a forecast risk polygon of %s or above%s, not already in force.", content$pot_label,
                                       if (!is.na(content$statement_label)) paste0(" (", content$statement_label, ")") else "")),
    if (!is.null(f)) list(type = "heading", text = "Forecast for the constituency"),
    if (!is.null(f)) list(type = "kv", rows = data.frame(what = paste(f$day, f$date), who = f$risk, stringsAsFactors = FALSE)),
    list(type = "heading", text = "Critical sites in a High or Medium band"),
    if (!is.null(content$sites)) list(type = "table", head = c("Site", "Type", "Band"), rows = cbind(content$sites$name, content$sites$type, content$sites$band),
                                      xs = c(0, 3.9, 5.5), aligns = rep("left", 3), chips = 3L),
    if (!is.null(content$sites_note)) list(type = "note", text = content$sites_note),
    list(type = "heading", text = "Warning history"),
    list(type = "para", text = content$history, size = 9)))
}


# ---- The gauges linked to one warning area -----------------------------------------------------------------------------------
# A link that sends the app to River levels and flows with that gauge's station chosen (the server handles input$goto_gauge).
gauge_open_link <- function(measure_uri, label) {
  sprintf("<a href=\"#\" onclick=\"Shiny.setInputValue('goto_gauge','%s',{priority:'event'});return false;\">%s</a>",
          gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uri)), htmltools::htmlEscape(label))
}

# `raw` is fetch_area_gauges(): one row per threshold linked to a gauge for the area. Every threshold is kept (the board keeps only the lowest Response
# one), so the page can show the whole ladder: where the level is now against each. Status: at or above, close and rising, close (within 1 m), or further.
area_gauge_rows <- function(raw, now = Sys.time(), stale_hours = 3, within_m = 1) {
  empty <- data.frame(measure_uri = character(), gauge = character(), river = character(), label = character(), threshold = numeric(), last_value = numeric(),
                      last_time = as.POSIXct(character(), tz = "UTC"), headroom = numeric(), rate = numeric(), status = character(), stale = logical(), stringsAsFactors = FALSE)
  if (is.null(raw) || nrow(raw) == 0L) return(empty)
  x <- as.data.frame(raw, stringsAsFactors = FALSE)
  for (cn in c("type", "label_prefix", "gauge_station", "gauge_river", "last_value", "last_time", "value_3h_ago")) if (!(cn %in% names(x))) x[[cn]] <- NA
  now <- as.POSIXct(now, tz = "UTC")
  thr <- as.numeric(x$value_in_measure_unit); lv <- as.numeric(x$last_value); lt <- as.POSIXct(x$last_time, tz = "UTC")
  head <- thr - lv
  rate <- ifelse(is.na(x$value_3h_ago), NA_real_, (lv - as.numeric(x$value_3h_ago)) / 3)
  stale <- is.na(lt) | as.numeric(difftime(now, lt, units = "hours")) > stale_hours
  status <- ifelse(stale | is.na(lv), "No recent reading", ifelse(head <= 0, "At or above",
              ifelse(head <= within_m & !is.na(rate) & rate > 0.01, "Close and rising", ifelse(head <= within_m, "Close", "Further"))))
  out <- data.frame(measure_uri = x$measure_uri, gauge = ifelse(is.na(x$gauge_station), "", x$gauge_station), river = ifelse(is.na(x$gauge_river), "", x$gauge_river),
                    label = ifelse(is.na(x$label_prefix) | !nzchar(x$label_prefix), ifelse(is.na(x$type), "", x$type), x$label_prefix), threshold = thr, last_value = lv, last_time = lt,
                    headroom = head, rate = rate, status = status, stale = stale, stringsAsFactors = FALSE)
  out[order(out$gauge, out$measure_uri, out$threshold), , drop = FALSE]
}


# ---- The current statement -------------------------------------------------------------------------------------------------
# newest_statement(): the newest row of the statements list (fetch_recent_statements()) as a list, by issue time and then by id, or NULL when there are
# none. The Current Situation pages are built on this statement and no other. Earlier ones live under History.
newest_statement <- function(r) {
  if (is.null(r) || nrow(r) == 0L) return(NULL)
  d <- data.table::as.data.table(r)
  t <- suppressWarnings(as.numeric(as.POSIXct(substr(sub("T", " ", as.character(d$issued_at), fixed = TRUE), 1L, 19L), tz = "UTC")))
  t[is.na(t)] <- -Inf
  as.list(d[order(-t, -as.numeric(statement_id))][1L])
}

# statement_alignment(): how the statement a table was built from compares with the current one. "same": use the table. "behind": the table is for an
# earlier statement, because the pipeline has not finished the newest (its figures must not sit beside the current map). "unknown": one of the ids is missing.
statement_alignment <- function(current_id, table_id) {
  c_id <- suppressWarnings(as.numeric(current_id)[1L]); t_id <- suppressWarnings(as.numeric(table_id)[1L])
  if (length(c_id) == 0L || length(t_id) == 0L || is.na(c_id) || is.na(t_id)) return("unknown")
  if (c_id == t_id) "same" else if (t_id < c_id) "behind" else "ahead"
}


# ---- Alerts and warnings on the map ---------------------------------------------------------------------------------------
# area_marker_points(): one point for each Target Area, at the centre of its boundary, for the alert and warning icons on the Overview map. `shape` is an
# sf object with ea_area_code in longitude and latitude. The centre is worked out on the British National Grid, where distances are plain and a boundary
# the globe geometry rejects still works, and returned in longitude and latitude. centroid_inside says whether that centre lies inside the boundary: for a
# multipart or curved area it can fall outside, and that is left to be seen and reported, not worked around.
area_marker_points <- function(shape) {
  empty <- data.frame(ea_area_code = character(), lng = numeric(), lat = numeric(), centroid_inside = logical(), stringsAsFactors = FALSE)
  if (is.null(shape) || nrow(shape) == 0L) return(empty)
  geom <- sf::st_geometry(shape)
  if (is.na(sf::st_crs(geom))) sf::st_crs(geom) <- 4326
  planar <- sf::st_transform(geom, 27700)
  planar <- tryCatch(sf::st_make_valid(planar), error = function(e) planar)
  cen <- suppressWarnings(sf::st_centroid(planar))
  ok <- !sf::st_is_empty(cen)
  if (!any(ok)) return(empty)
  inside <- vapply(seq_along(cen), function(i) {
    if (!ok[i]) return(NA)
    length(tryCatch(sf::st_intersects(cen[i], planar[i], sparse = TRUE)[[1L]], error = function(e) integer())) > 0L
  }, logical(1))
  ll <- sf::st_coordinates(sf::st_transform(cen[ok], 4326))
  data.frame(ea_area_code = as.character(shape$ea_area_code)[ok], lng = unname(ll[, 1L]), lat = unname(ll[, 2L]), centroid_inside = inside[ok], stringsAsFactors = FALSE)
}

MARKER_LEVELS <- c(`1` = "severe", `2` = "warning", `3` = "alert")

# inforce_markers(): the areas in force (fetch_warnings_in_force()) joined to their marker points (area_marker_points()), for the levels chosen (a vector of
# 1, 2 and 3). Alerts come first and severe warnings last, so the most serious is drawn on top. Areas with no point are left out and counted in the
# `unplaced` attribute, so a missing boundary is reported, not silent.
inforce_markers <- function(f, pts, levels = 1:3) {
  empty <- data.frame(ea_area_code = character(), severity_level = integer(), description = character(), river_or_sea = character(), county = character(),
                      time_raised = character(), time_severity_changed = character(), lng = numeric(), lat = numeric(), centroid_inside = logical(), stringsAsFactors = FALSE)
  if (is.null(f) || nrow(f) == 0L) return(empty)
  x <- as.data.frame(f, stringsAsFactors = FALSE)
  x <- x[x$severity_level %in% levels, , drop = FALSE]
  if (nrow(x) == 0L) return(empty)
  m <- if (is.null(pts) || nrow(pts) == 0L) rep(NA_integer_, nrow(x)) else match(x$flood_area_id, pts$ea_area_code)
  placed <- !is.na(m)
  out <- data.frame(ea_area_code = x$flood_area_id[placed], severity_level = as.integer(x$severity_level[placed]), description = as.character(x$description[placed]),
                    river_or_sea = as.character(x$river_or_sea[placed]), county = as.character(x$county[placed]),
                    time_raised = as.character(x$time_raised[placed]), time_severity_changed = as.character(x$time_severity_changed[placed]),
                    lng = pts$lng[m[placed]], lat = pts$lat[m[placed]], centroid_inside = pts$centroid_inside[m[placed]], stringsAsFactors = FALSE)
  out <- out[order(-out$severity_level), , drop = FALSE]
  attr(out, "unplaced") <- sum(!placed)
  out
}

# The popup for one marker: the area, its level and times, and a link to its Target Area page by the area's id.
inforce_marker_popup <- function(m) {
  if (nrow(m) == 0L) return(character())
  fmt <- function(x) ifelse(is.na(x) | !nzchar(as.character(x)), "-", format(as.POSIXct(x, tz = "UTC"), "%a %d %b %H:%M"))
  paste0("<strong>", vapply(m$description, function(s) htmltools::htmlEscape(ifelse(is.na(s) || !nzchar(s), "Target Area", s)), character(1)), "</strong><br>",
         unname(IN_FORCE_LABELS[as.character(m$severity_level)]), "<br>",
         "<small>", htmltools::htmlEscape(ifelse(is.na(m$river_or_sea), "", m$river_or_sea)), ifelse(is.na(m$county) | !nzchar(m$county), "", paste0(" &middot; ", htmltools::htmlEscape(m$county))), "</small><br>",
         "<small>Raised ", fmt(m$time_raised), ". At this level since ", fmt(m$time_severity_changed), ".</small><br>",
         "<small>Target Area ID: ", htmltools::htmlEscape(m$ea_area_code), "</small><br>",
         vapply(m$ea_area_code, function(id) area_report_link(id, "Open the Target Area summary"), character(1)))
}


# ---- A briefing draft as a PDF --------------------------------------------------------------------------------------------
# email_draft_content(): the readable parts of one briefing draft (a row of fetch_briefing_drafts()), as plain text, for the PDF. Nothing here is sent.
email_draft_content <- function(d, generated = Sys.time()) {
  d <- as.list(d)
  s <- function(x) if (is.null(x) || length(x) == 0L || is.na(x[1L]) || !nzchar(as.character(x[1L]))) NA_character_ else as.character(x[1L])
  body <- s(d$body); if (is.na(body)) body <- ""
  paras <- trimws(unlist(strsplit(gsub("\r\n?", "\n", body), "\n[ \t]*\n+", perl = TRUE)))
  paras <- paras[nzchar(paras)]
  who <- c(if (!is.na(s(d$mp_name))) paste0("For ", s(d$mp_name), if (!is.na(s(d$mp_party))) paste0(" (", s(d$mp_party), ")")),
           if (!is.na(s(d$mp_email))) paste0("To: ", s(d$mp_email)) else "No email address held",
           if (!is.na(s(d$status))) paste0("Status: ", s(d$status)))
  list(title = paste0("Briefing draft: ", if (!is.na(s(d$constituency_name))) s(d$constituency_name) else "constituency"),
       subtitle = paste(c(who, if (!is.na(s(d$statement_id))) paste0("Flood Guidance Statement #", s(d$statement_id))), collapse = "   |   "),
       subject = if (!is.na(s(d$subject))) s(d$subject) else "(no subject)",
       paragraphs = if (length(paras)) paras else "(no message text)",
       footer = paste0("Draft only. Nothing has been sent from this app. Prepared ", format(generated, "%d %b %Y %H:%M"), "."))
}

# email_draft_pdf(): writes the draft to `file` as a clean A4 page (no screenshot of the app): the subject, then the message in its own paragraphs.
email_draft_pdf <- function(file, content) {
  blocks <- c(list(list(type = "heading", text = "Subject"), list(type = "para", text = content$subject, size = 11),
                   list(type = "heading", text = "Message")),
              lapply(content$paragraphs, function(p) list(type = "para", text = p, size = 10)))
  brief_pdf(file, content$title, content$subtitle, kpis = NULL, blocks = blocks, footer = content$footer, banner = NULL)
}


# ---- Level traces ---------------------------------------------------------------------------------------------------------
# level_sparkline(): a small SVG line of recent levels, newest on the right, with the threshold as a dotted line when it falls inside the range drawn.
# `values` are levels in time order (NA allowed), `threshold` a level or NA. Returns "" when there are fewer than two values.
level_sparkline <- function(values, threshold = NA_real_, width = 120, height = 28) {
  v <- suppressWarnings(as.numeric(values)); v <- v[is.finite(v)]
  if (length(v) < 2L) return("")
  lo <- min(v); hi <- max(v)
  if (is.finite(threshold)) { lo <- min(lo, threshold); hi <- max(hi, threshold) }
  span <- max(hi - lo, 0.05)
  pad <- 2
  y <- function(z) height - pad - (z - lo) / span * (height - 2 * pad)
  x <- seq(pad, width - pad, length.out = length(v))
  pts <- paste(sprintf("%.1f,%.1f", x, y(v)), collapse = " ")
  thr <- if (is.finite(threshold)) sprintf("<line x1=\"0\" x2=\"%d\" y1=\"%.1f\" y2=\"%.1f\" stroke=\"#BE0553\" stroke-width=\"1\" stroke-dasharray=\"3 2\"/>", width, y(threshold), y(threshold)) else ""
  sprintf("<svg class=\"level-trace\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\" role=\"img\" aria-label=\"Level over the last 24 hours, from %.2f to %.2f metres\">%s<polyline points=\"%s\" fill=\"none\" stroke=\"#053D7E\" stroke-width=\"1.6\"/><circle cx=\"%.1f\" cy=\"%.1f\" r=\"2.2\" fill=\"#053D7E\"/></svg>",
          as.integer(width), as.integer(height), as.integer(width), as.integer(height), v[1L], v[length(v)], thr, pts, x[length(x)], y(v[length(v)]))
}

# A tidal gauge is one whose measure carries a tidal qualifier in the register (the Environment Agency's "Tidal Level"). Anything else is a river gauge.
is_tidal_gauge <- function(qualifier) !is.na(qualifier) & grepl("tidal", as.character(qualifier), ignore.case = TRUE)


# levels_by_gauge(): threshold_board_rows() gives one row per Target Area and gauge. River and Tidal Levels is one row per gauge: the row whose threshold is
# nearest the level (smallest headroom), with the number of Target Areas the gauge's thresholds belong to and the severest warning in force on any of them.
levels_by_gauge <- function(rows) {
  if (is.null(rows) || nrow(rows) == 0L) { rows$n_areas <- integer(); return(rows) }
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  idx <- split(seq_len(nrow(rows)), rows$measure_uri)
  pick <- vapply(idx, function(i) i[which.min(ifelse(is.na(rows$headroom[i]), Inf, rows$headroom[i]))], integer(1))
  out <- rows[pick, , drop = FALSE]
  out$n_areas <- vapply(idx, function(i) length(unique(rows$area_id[i])), integer(1))[names(pick)]
  out$in_force <- vapply(idx, function(i) {
    f <- rows$in_force[i]; f <- f[nzchar(f)]
    if (length(f) == 0L) "" else IN_FORCE_LABELS[min(match(f, IN_FORCE_LABELS), na.rm = TRUE)]
  }, character(1))[names(pick)]
  rank <- c(`At or above` = 1L, `Close and rising` = 2L, Close = 3L, Further = 4L)[out$status]
  out <- out[order(rank, ifelse(is.na(out$eta_hours), Inf, out$eta_hours), out$headroom), , drop = FALSE]
  rownames(out) <- NULL
  out
}


# add_fgs_shapes(): draws the FGS risk shapes of one statement and day on a leaflet proxy, in the risk colour of each. Coastal shapes are lines and are drawn as lines;
# areas as polygons. Used by the Overview map and by the map of a previous statement, so the two read the same.
add_fgs_shapes <- function(proxy, shape, group = "polygons", palette = get("RISK_COLOUR_HEX", envir = globalenv())) {
  if (is.null(shape) || nrow(shape) == 0L) return(proxy)
  fill_hex <- unname(palette[trimws(tolower(shape$risk_colour))])
  fill_hex[is.na(fill_hex)] <- "#ff00ff"   # magenta flags any unmatched colour values
  popup_html <- paste0("<strong>", shape$source, " - ", shape$risk_level, "</strong><br>",
                       "Likelihood: ", shape$likelihood_label, "<br>", "Impact: ", shape$impact_label)
  is_line <- line_rows(shape)
  if (any(!is_line)) {
    proxy <- leaflet::addPolygons(proxy, data = shape[!is_line, ], group = group, color = fill_hex[!is_line], weight = 3, fillColor = fill_hex[!is_line],
                                  fillOpacity = 0.60, popup = popup_html[!is_line],
                                  highlightOptions = leaflet::highlightOptions(weight = 3, fillOpacity = 0.65, bringToFront = TRUE))
  }
  if (any(is_line)) {
    proxy <- leaflet::addPolylines(proxy, data = shape[is_line, ], group = group, color = fill_hex[is_line], weight = 6, opacity = 0.9,
                                   popup = popup_html[is_line], highlightOptions = leaflet::highlightOptions(weight = 8, bringToFront = TRUE))
  }
  proxy
}

# TRUE only where the value is TRUE; NA and non-logical values count as FALSE. For filters over a logical column that may hold NA.
isTRUE_vec <- function(x) !is.na(x) & as.logical(x)


# ---- Target Area Summary ---------------------------------------------------------------------------------------------------------
# risk_score_histogram(): how an area's 100 m cells spread across the risk score classes (the same classes and colours as the risk grid map). `scores` are the
# cells' risk scores. Always five rows, so an empty class shows as an empty bar and the shape of the spread is plain. n is cells, share is of all cells.
risk_score_histogram <- function(scores) {
  s <- suppressWarnings(as.numeric(scores)); s <- s[!is.na(s)]
  i <- findInterval(s, GRID_BREAKS, rightmost.closed = FALSE)
  i <- pmin(pmax(i, 1L), length(GRID_LABELS))
  n <- tabulate(i, nbins = length(GRID_LABELS))
  data.frame(label = GRID_LABELS, colour = GRID_COLOURS, n = n, share = if (length(s)) n / length(s) else rep(0, length(n)), stringsAsFactors = FALSE)
}

# The histogram as plain HTML bars (no plotting package): a label, a bar as wide as the class's share of the busiest class, the count and the share.
risk_histogram_html <- function(h) {
  if (is.null(h) || sum(h$n) == 0L) return(htmltools::tags$p(class = "text-muted", "No 100 m cells to count."))
  top <- max(h$n)
  rows <- lapply(seq_len(nrow(h)), function(i) htmltools::tags$div(
    class = "hist-row",
    htmltools::tags$span(class = "hist-label", h$label[i]),
    htmltools::tags$span(class = "hist-track", htmltools::tags$span(class = "hist-bar", style = sprintf("width:%.1f%%;background:%s;", 100 * h$n[i] / top, h$colour[i]))),
    htmltools::tags$span(class = "hist-n", formatC(h$n[i], format = "d", big.mark = ","), htmltools::tags$small(sprintf(" (%.0f%%)", 100 * h$share[i])))))
  htmltools::tags$div(class = "hist", role = "img",
                      `aria-label` = paste("Number of 100 m cells in each risk score class:", paste(sprintf("%s, %d", h$label, h$n), collapse = "; ")), rows)
}

# area_forecast_days(): the worst forecast risk over one area on each of the five days, from its rows in fgs_ea_area_intersections for ONE statement
# (day_index, source, risk_level, impact_label, likelihood_label). Always five rows. A day with no polygon over the area has rank 0 ("No risk flagged").
# The impact and likelihood are those of the worst-risk rows on the day, joined where sources differ.
area_forecast_days <- function(rows) {
  out <- data.frame(day = 1:5, rank = 0L, level = "No risk flagged", impact = NA_character_, likelihood = NA_character_, sources = NA_character_, stringsAsFactors = FALSE)
  if (is.null(rows) || nrow(rows) == 0L) return(out)
  r <- as.data.frame(rows)
  r$rk <- match(r$risk_level, RANK_LABELS) - 1L
  r <- r[!is.na(r$rk) & r$rk >= 1L & as.integer(r$day_index) %in% 1:5, , drop = FALSE]
  for (d in unique(as.integer(r$day_index))) {
    x <- r[as.integer(r$day_index) == d, , drop = FALSE]
    w <- x[x$rk == max(x$rk), , drop = FALSE]
    j <- match(d, out$day)
    uniq <- function(v) { v <- unique(as.character(v[!is.na(v) & nzchar(as.character(v))])); if (length(v)) paste(v, collapse = " / ") else NA_character_ }
    out$rank[j] <- as.integer(max(x$rk)); out$level[j] <- RANK_LABELS[max(x$rk) + 1L]
    out$impact[j] <- uniq(w$impact_label); out$likelihood[j] <- uniq(w$likelihood_label)
    out$sources[j] <- uniq(tools::toTitleCase(as.character(w$source)))
  }
  out
}

# The five-day strip as HTML: one block per day, coloured by the risk level, with the impact and likelihood underneath. `dates` are the five dates (or NULL).
forecast_strip_html <- function(days, dates = NULL) {
  blocks <- lapply(seq_len(nrow(days)), function(i) {
    colour <- RANK_HEX[days$rank[i] + 1L]
    dark <- days$rank[i] >= 3L
    htmltools::tags$div(
      class = "fc-day", style = sprintf("background:%s;color:%s;", colour, if (dark) "#fff" else "#0B0C0C"),
      htmltools::tags$div(class = "fc-name", if (i == 1L) "Day 1 (today)" else paste("Day", days$day[i]),
                          if (!is.null(dates) && !is.na(dates[i])) htmltools::tags$small(format(as.Date(dates[i]), " %a %d %b"))),
      htmltools::tags$div(class = "fc-level", days$level[i]),
      htmltools::tags$div(class = "fc-matrix", if (is.na(days$impact[i])) "" else sprintf("%s impact, %s likelihood", days$impact[i], tolower(days$likelihood[i]))))
  })
  htmltools::tags$div(class = "fc-strip", blocks)
}

# The NaFRA2 band polygons of one area (sf with band and band_rank), drawn Very Low first so the worst band shows on top. `m` is a leaflet map.
add_nafra_bands <- function(m, bands) {
  bands <- bands[order(bands$band_rank), , drop = FALSE]
  for (i in seq_len(nrow(bands))) {
    k <- match(bands$band[i], FLOOD_BANDS$band)
    m <- leaflet::addPolygons(m, data = bands[i, ], stroke = FALSE, fillColor = FLOOD_BANDS$fill[k], fillOpacity = 0.85,
                              popup = sprintf("<strong>%s</strong> flood risk band (NaFRA2)<br><small>%s</small>", bands$band[i], FLOOD_BANDS$range[k]))
  }
  m
}


# ---- Data sources: how old is what is shown --------------------------------------------------------------------------------
# The jobs record what each build came from and when it finished in data_sources (source_key, label, table_name, built_at, source_detail,
# refresh_days, row_count, job). refresh_days is how often the source should refresh; it is empty for a source rebuilt by hand, which is never
# called overdue because nobody promised a date.

SOURCE_STATUS_LABELS <- c(ok = "Up to date", late = "Late", overdue = "Overdue", manual = "Rebuilt by hand", unknown = "Not recorded")

# up to the interval: ok. Up to twice the interval: late. Beyond that: overdue.
source_status <- function(built_at, refresh_days, now = Sys.time()) {
  built <- parse_utc(built_at)
  days <- suppressWarnings(as.numeric(refresh_days))
  age <- as.numeric(difftime(now, built, units = "days"))
  ifelse(is.na(built), "unknown", ifelse(is.na(days) | days <= 0, "manual", ifelse(age <= days, "ok", ifelse(age <= 2 * days, "late", "overdue"))))
}

# "3 days ago", "5 hours ago", "just now": the age of a build in words.
age_text <- function(built_at, now = Sys.time()) {
  built <- parse_utc(built_at)
  mins <- as.numeric(difftime(now, built, units = "mins"))
  ifelse(is.na(mins), "not recorded", ifelse(mins < 2, "just now", ifelse(mins < 120, sprintf("%.0f minutes ago", mins),
         ifelse(mins < 48 * 60, sprintf("%.0f hours ago", mins / 60), sprintf("%.0f days ago", mins / 1440)))))
}

# The sources each view draws on, by the tab's value. A view not listed shows no note.
FRESHNESS_VIEWS <- list(
  `Overview`               = c("ea_flood_areas", "nafra2_grid"),
  `Target Area Summary`    = c("ea_flood_areas", "nafra2_bands", "nafra2_grid"),
  `Warning areas`          = c("ea_flood_areas", "nafra2_grid"),
  `Target Area`            = c("ea_flood_areas", "nafra2_bands", "nafra2_grid"),
  `Constituency exposure`  = c("constituency_boundaries", "nafra2_grid"),
  `Constituency situation` = c("constituency_boundaries", "mp_contacts"),
  `Exports`                = c("ea_flood_areas", "nafra2_grid", "mp_contacts"),
  `Warning history`        = c("ea_flood_areas"),
  `LRF Situation`          = c("lrf_boundaries", "ea_flood_areas"),
  `Local authorities`      = c("ctyua_boundaries", "ea_flood_areas"),
  `Frequently warned`      = c("ea_flood_areas"),
  `Coverage gaps`          = c("ea_flood_areas", "nafra2_grid"),
  `Sites at risk`          = c("ea_flood_areas"))

# The "data as of" line for one view: each source it draws on, what it came from and when it was built. A source with no row says so. NULL when
# nothing has been recorded at all (the table is not there yet), so that a deployment that has not run the jobs shows no line, not a wall of "not recorded".
data_as_of_ui <- function(sources, view, now = Sys.time()) {
  keys <- FRESHNESS_VIEWS[[view]]
  if (is.null(keys) || is.null(sources) || nrow(sources) == 0L) return(NULL)
  s <- as.data.frame(sources, stringsAsFactors = FALSE)
  items <- lapply(keys, function(k) {
    r <- s[s$source_key == k, , drop = FALSE]
    esc <- htmltools::htmlEscape
    if (nrow(r) == 0L) return(htmltools::tags$span(class = "dao-item dao-unknown", sprintf("%s: not recorded.", FRESHNESS_LABELS[[k]] %||% k)))
    st <- source_status(r$built_at[1L], r$refresh_days[1L], now)
    built <- format(parse_utc(r$built_at[1L]), "%d %b %Y")
    detail <- if (is.na(r$source_detail[1L]) || !nzchar(r$source_detail[1L])) "" else paste0(esc(r$source_detail[1L]), ", ")
    flag <- if (st %in% c("late", "overdue")) paste0(" <span class=\"dao-flag\">(", tolower(SOURCE_STATUS_LABELS[[st]]), ")</span>") else ""
    # One piece of text per item: separate children are written on separate lines, which shows as a space before the full stop.
    htmltools::tags$span(class = paste("dao-item", paste0("dao-", st)),
      htmltools::HTML(sprintf("<b>%s:</b> %sbuilt %s%s.", esc(r$label[1L]), detail, built, flag)))
  })
  htmltools::tags$p(class = "data-as-of", role = "note", htmltools::tags$span(class = "dao-lead", "Data as of: "), items)
}

# The names shown when a source has no row yet.
FRESHNESS_LABELS <- list(
  ea_flood_areas = "EA flood warning and alert areas", nafra2_grid = "NaFRA2 flood risk bands on the 100 m grid",
  nafra2_bands = "NaFRA2 flood risk bands inside each warning area", constituency_boundaries = "Constituency boundaries",
  mp_contacts = "MPs and their contact details", named_storms = "Met Office named storms", lrf_boundaries = "Local Resilience Forum boundaries", ctyua_boundaries = "County and unitary authority boundaries")

# The Freshness table on the Data health page: one row per recorded source with its age and status, the worst first.
freshness_table_ui <- function(sources, now = Sys.time()) {
  if (is.null(sources) || nrow(sources) == 0L) {
    return(htmltools::tags$p(class = "text-muted", "No source has been recorded yet. Each job records its build when it finishes, so this fills in as the jobs run."))
  }
  s <- as.data.frame(sources, stringsAsFactors = FALSE)
  s$status <- source_status(s$built_at, s$refresh_days, now)
  s <- s[order(match(s$status, c("overdue", "late", "unknown", "manual", "ok")), s$label), , drop = FALSE]
  htmltools::tags$table(class = "table table-sm dh-table",
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Source"), htmltools::tags$th("What it came from"), htmltools::tags$th("Built"), htmltools::tags$th("Age"),
                                             htmltools::tags$th("Should refresh"), htmltools::tags$th(class = "n", "Rows"), htmltools::tags$th("Status"))),
    htmltools::tags$tbody(lapply(seq_len(nrow(s)), function(i) htmltools::tags$tr(
      htmltools::tags$td(s$label[i]), htmltools::tags$td(if (is.na(s$source_detail[i])) "" else s$source_detail[i]),
      htmltools::tags$td(format(parse_utc(s$built_at[i]), "%d %b %Y %H:%M")), htmltools::tags$td(age_text(s$built_at[i], now)),
      htmltools::tags$td(if (is.na(s$refresh_days[i])) "By hand" else sprintf("every %s days", format(s$refresh_days[i], trim = TRUE))),
      htmltools::tags$td(class = "n", if (is.na(s$row_count[i])) "" else formatC(as.numeric(s$row_count[i]), format = "d", big.mark = ",")),
      htmltools::tags$td(htmltools::tags$span(class = paste("health-badge", paste0("health-", c(ok = "ok", late = "warn", overdue = "fail", manual = "info", unknown = "info")[[s$status[i]]])),
                                              htmltools::tags$span(class = "dot"), SOURCE_STATUS_LABELS[[s$status[i]]]))))))
}

# The Completeness part of the Data health page. `counts` is fetch_table_counts() (label, table_name, rows); NA rows means missing or unreadable.
completeness_table_ui <- function(counts) {
  if (is.null(counts) || nrow(counts) == 0L) return(htmltools::tags$p(class = "text-muted", "The table counts could not be read."))
  cn <- as.data.frame(counts, stringsAsFactors = FALSE)
  htmltools::tags$table(class = "table table-sm dh-table",
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Table"), htmltools::tags$th(class = "n", "Rows"), htmltools::tags$th("Status"))),
    htmltools::tags$tbody(lapply(seq_len(nrow(cn)), function(i) {
      miss <- is.na(cn$rows[i]); empty <- !miss && cn$rows[i] == 0
      cls <- if (miss || empty) "fail" else "ok"
      htmltools::tags$tr(htmltools::tags$td(cn$label[i]),
        htmltools::tags$td(class = "n", if (miss) "" else formatC(cn$rows[i], format = "d", big.mark = ",")),
        htmltools::tags$td(htmltools::tags$span(class = paste("health-badge", paste0("health-", cls)), htmltools::tags$span(class = "dot"),
                                                if (miss) "Missing or unreadable" else if (empty) "Empty" else "Has rows")))
    })))
}

# The sentence and the list of areas with no NaFRA2 band polygons. `gaps` is fetch_nafra_gaps(); `total` the number of areas (warning plus alert). NULL gaps: not readable.
nafra_gaps_ui <- function(gaps, total = NA_real_) {
  if (is.null(gaps)) return(htmltools::tags$p(class = "text-muted", "The NaFRA2 band table could not be read, so the areas without bands are not known."))
  n <- nrow(gaps)
  lead <- if (is.na(total)) sprintf("%s area%s with no NaFRA2 band polygons.", format(n, big.mark = ","), if (n == 1L) "" else "s")
          else sprintf("%s of %s areas have no NaFRA2 band polygons.", format(n, big.mark = ","), format(total, big.mark = ","))
  if (n == 0L) return(htmltools::tags$p(lead, " Every area has its bands."))
  g <- as.data.frame(gaps, stringsAsFactors = FALSE)
  htmltools::tagList(
    htmltools::tags$p(lead, " A target area with none is drawn as 100 m squares, and the page says so. The usual cause is an area with no flood risk band inside it, such as one wholly offshore or outside England. A boundary the clip could not handle is the other."),
    htmltools::tags$table(class = "table table-sm dh-table",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Area"), htmltools::tags$th("Kind"), htmltools::tags$th("Code"))),
      htmltools::tags$tbody(lapply(seq_len(min(n, 200L)), function(i) htmltools::tags$tr(htmltools::tags$td(g$name[i]), htmltools::tags$td(g$kind[i]), htmltools::tags$td(htmltools::tags$code(g$area_id[i])))))),
    if (n > 200L) htmltools::tags$p(class = "app-caption", sprintf("The first 200 of %d.", n)))
}


# ---- My watchlist ----------------------------------------------------------------------------------------------------------
# A watchlist is kept in the browser (local storage) and sent to the app as JSON: an array of {k, id, n} for kind, id and the name seen when it was
# added. Three kinds: "area" (a target area, by its EA code), "constituency" (ONS code) and "site" (a critical site's id).

WATCH_KINDS  <- c("area", "constituency", "site")
WATCH_MAX    <- 200L
WATCH_LEVELS <- c(`1` = "Severe flood warning", `2` = "Flood warning", `3` = "Flood alert")

# Ids come from the browser, so they are cut to a safe set of characters before they reach SQL or the page.
watch_clean_id <- function(x) substr(gsub("[^A-Za-z0-9_.:|/#() -]", "", as.character(x)), 1L, 100L)

# The JSON from the browser as a data frame (kind, id, name). Anything malformed, an unknown kind or a duplicate is dropped; at most WATCH_MAX items.
parse_watchlist <- function(json) {
  empty <- data.frame(kind = character(), id = character(), name = character(), stringsAsFactors = FALSE)
  if (is.null(json) || !is.character(json) || length(json) != 1L || !nzchar(json)) return(empty)
  x <- tryCatch(jsonlite::fromJSON(json, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (!is.data.frame(x) || !all(c("k", "id") %in% names(x))) return(empty)
  out <- data.frame(kind = as.character(x$k), id = watch_clean_id(x$id),
                    name = if ("n" %in% names(x)) substr(as.character(x$n), 1L, 200L) else NA_character_, stringsAsFactors = FALSE)
  out$name[is.na(out$name) | !nzchar(out$name)] <- out$id[is.na(out$name) | !nzchar(out$name)]
  out <- out[out$kind %in% WATCH_KINDS & nzchar(out$id) & !duplicated(paste(out$kind, out$id)), , drop = FALSE]
  rownames(out) <- NULL
  utils::head(out, WATCH_MAX)
}

# The star that adds or removes one item. The page's script sets its look and its state from the saved list.
watch_star <- function(kind, id, name = id) {
  stopifnot(kind %in% WATCH_KINDS)
  htmltools::tags$button(type = "button", class = "watch-star", `data-kind` = kind, `data-id` = as.character(id), `data-name` = as.character(name),
    `aria-pressed` = "false", `aria-label` = sprintf("Add %s to my watchlist", name),
    htmltools::tags$span(class = "ws-icon", `aria-hidden` = "true", "☆"), htmltools::tags$span(class = "ws-text", "Watch"))
}

# What changed for a target area in force in the last `hours`, from the Environment Agency's own times: time_raised (when the current warning or alert was
# first raised) and time_severity_changed (when its level last changed). The direction of a level change is not in the feed, so it says "changed".
warning_change_text <- function(time_raised, time_severity_changed, now = Sys.time(), hours = 24) {
  raised <- parse_utc(time_raised); changed <- parse_utc(time_severity_changed)
  cut <- now - hours * 3600
  new <- !is.na(raised) & raised >= cut
  lvl <- !new & !is.na(changed) & changed >= cut & (is.na(raised) | changed > raised)
  ifelse(new, paste0("New: raised ", format(raised, "%d %b %H:%M"), " UTC"),
         ifelse(lvl, paste0("Level changed ", format(changed, "%d %b %H:%M"), " UTC"), "No change"))
}

# The worst forecast risk over the days, per target area. `fc` has ea_area_code, day_index, risk_colour, risk_level. Red over Amber over Yellow over Green; the earliest day breaks a tie.
watch_forecast_worst <- function(fc) {
  if (is.null(fc) || nrow(fc) == 0L) return(data.frame(ea_area_code = character(), forecast = character(), stringsAsFactors = FALSE))
  f <- as.data.frame(fc, stringsAsFactors = FALSE)
  f$ord <- match(f$risk_colour, c("Red", "Amber", "Yellow", "Green")); f$ord[is.na(f$ord)] <- 9L
  f <- f[order(f$ea_area_code, f$ord, f$day_index), , drop = FALSE]
  f <- f[!duplicated(f$ea_area_code), , drop = FALSE]
  data.frame(ea_area_code = f$ea_area_code, forecast = sprintf("%s risk, day %d", f$risk_level, as.integer(f$day_index)), stringsAsFactors = FALSE)
}

# One row per watched target area: the level in force now, the worst forecast over the next five days, and what changed in 24 hours (a withdrawal too).
# `inforce` is fetch_warnings_in_force(), `forecast` is watch_forecast_worst(), `withdrawn` has ea_area_code and ended_at.
# Any of the three is NULL when it could not be read, and the cells that rest on it then say "Not available".
watch_area_rows <- function(w, inforce = NULL, forecast = NULL, withdrawn = NULL, now = Sys.time()) {
  if (nrow(w) == 0L) return(NULL)
  inf <- if (is.null(inforce)) data.frame() else as.data.frame(inforce, stringsAsFactors = FALSE)
  k <- match(w$id, inf$flood_area_id)
  level <- ifelse(is.na(k), if (is.null(inforce)) "Not available" else "Nothing in force", unname(WATCH_LEVELS[as.character(inf$severity_level[k])]))
  chg <- ifelse(is.na(k), if (is.null(inforce) || is.null(withdrawn)) "Not available" else "No change", warning_change_text(inf$time_raised[k], inf$time_severity_changed[k], now))
  if (!is.null(inforce) && !is.null(withdrawn) && nrow(withdrawn) > 0L) {
    wd <- as.data.frame(withdrawn, stringsAsFactors = FALSE); j <- match(w$id, wd$ea_area_code)
    chg <- ifelse(is.na(k) & !is.na(j), paste0("Withdrawn ", format(parse_utc(wd$ended_at[j]), "%d %b %H:%M"), " UTC"), chg)
  }
  fc <- rep(if (is.null(forecast)) "Not available" else "None flagged", nrow(w))
  if (!is.null(forecast) && nrow(forecast) > 0L) { m <- match(w$id, forecast$ea_area_code); fc[!is.na(m)] <- forecast$forecast[m[!is.na(m)]] }
  data.frame(kind = "area", id = w$id, name = w$name, now = level, forecast = fc, change = chg, stringsAsFactors = FALSE)
}

# One row per watched constituency from the situation table: the worst forecast risk and its day, the warnings in force, and whether the forecast moved against the previous statement.
watch_constituency_rows <- function(w, situation = NULL) {
  if (nrow(w) == 0L) return(NULL)
  if (is.null(situation)) return(data.frame(kind = "constituency", id = w$id, name = w$name, now = "Not available", forecast = "Not available", change = "Not available", stringsAsFactors = FALSE))
  s <- as.data.frame(situation, stringsAsFactors = FALSE)
  k <- match(w$id, s$constituency_id)
  has <- !is.na(k)
  count <- function(col) if (col %in% names(s)) as.integer(s[[col]][k]) else rep(NA_integer_, length(k))
  sev <- count("severe_warnings"); wrn <- count("warnings"); alt <- count("alerts")
  inforce <- vapply(seq_along(k), function(i) {
    if (!has[i]) return("Not in the latest statement")
    parts <- c(if_n(sev[i], "severe flood warning"), if_n(wrn[i], "flood warning"), if_n(alt[i], "flood alert"))
    if (length(parts) == 0L) "Nothing in force" else paste(parts, collapse = ", ")
  }, character(1))
  lvl <- if ("fgs_worst_level" %in% names(s)) as.character(s$fgs_worst_level[k]) else rep(NA_character_, length(k))
  day <- if ("fgs_worst_date" %in% names(s)) as.character(s$fgs_worst_date[k]) else rep(NA_character_, length(k))
  fc <- ifelse(!has | is.na(lvl) | lvl %in% c("None", ""), ifelse(has, "No risk flagged", "Not in the latest statement"), ifelse(is.na(day), lvl, paste0(lvl, ", ", substr(day, 1L, 10L))))
  esc <- if ("fgs_escalated" %in% names(s)) as.logical(s$fgs_escalated[k]) else rep(NA, length(k))
  chd <- if ("fgs_changed" %in% names(s)) as.logical(s$fgs_changed[k]) else rep(NA, length(k))
  chg <- ifelse(!has, "Not known", ifelse(isTRUE_vec(esc), "Forecast risk rose", ifelse(isTRUE_vec(chd), "Forecast risk changed", "No change")))
  iss <- if ("fgs_issued_at" %in% names(s)) substr(sub("T", " ", as.character(s$fgs_issued_at[k])), 1L, 16L) else rep(NA_character_, length(k))
  data.frame(kind = "constituency", id = w$id, name = ifelse(has & "constituency_name" %in% names(s), s$constituency_name[k], w$name), now = inforce, forecast = fc,
             change = ifelse(has & !is.na(iss), paste0(chg, " (since the previous statement, issued ", iss, ")"), chg), stringsAsFactors = FALSE)
}
if_n <- function(n, word) if (is.na(n) || n == 0L) character() else sprintf("%d %s%s", n, word, if (n == 1L) "" else "s")
isTRUE_vec <- function(x) !is.na(x) & x

# One row per watched site. A site has no warning of its own, so it shows the status of the target area it lies in (the highest level where it lies in more than one),
# and its own rivers and sea band. `site_areas` has site_id, area_id, name, site_type, band; `area_rows` is watch_area_rows() for the areas those sites lie in.
watch_site_rows <- function(w, site_areas = NULL, area_rows = NULL) {
  if (nrow(w) == 0L) return(NULL)
  sa <- if (is.null(site_areas)) data.frame() else as.data.frame(site_areas, stringsAsFactors = FALSE)
  ar <- if (is.null(area_rows)) data.frame() else as.data.frame(area_rows, stringsAsFactors = FALSE)
  lv <- c("Severe flood warning", "Flood warning", "Flood alert", "Nothing in force")
  one <- lapply(w$id, function(id) {
    r <- sa[sa$site_id == id, , drop = FALSE]
    if (nrow(r) == 0L) return(list(name = NA, now = if (is.null(site_areas)) "Not available" else "Not found", forecast = "", change = "", band = ""))
    a <- ar[ar$id %in% r$area_id, , drop = FALSE]
    if (nrow(a) == 0L) return(list(name = r$name[1L], now = "Target area status not available", forecast = "", change = "", band = r$band[1L]))
    a <- a[order(match(a$now, lv)), , drop = FALSE][1L, ]
    list(name = r$name[1L], now = paste0(a$now, " (target area: ", a$name, ")"), forecast = a$forecast, change = a$change, band = r$band[1L])
  })
  data.frame(kind = "site", id = w$id, name = ifelse(vapply(one, function(o) is.na(o$name), logical(1)), w$name, vapply(one, function(o) as.character(o$name), character(1))),
             now = vapply(one, `[[`, "", "now"), forecast = vapply(one, `[[`, "", "forecast"), change = vapply(one, `[[`, "", "change"),
             band = ifelse(is.na(vapply(one, function(o) as.character(o$band), character(1))), "", vapply(one, function(o) as.character(o$band), character(1))), stringsAsFactors = FALSE)
}

# A watchlist table: a heading row per kind is the caller's business. `rows` as the three builders return them; `with_band` adds the site's own band.
watch_table_ui <- function(rows, with_band = FALSE, first = "Name") {
  if (is.null(rows) || nrow(rows) == 0L) return(NULL)
  htmltools::tags$table(class = "table table-sm watch-table",
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(first), htmltools::tags$th("Now"), htmltools::tags$th("Forecast"), if (with_band) htmltools::tags$th("Rivers and sea band"),
                                             htmltools::tags$th("Change"), htmltools::tags$th(htmltools::tags$span(class = "visually-hidden", "Remove")))),
    htmltools::tags$tbody(lapply(seq_len(nrow(rows)), function(i) htmltools::tags$tr(
      htmltools::tags$td(rows$name[i]), htmltools::tags$td(rows$now[i]), htmltools::tags$td(rows$forecast[i]),
      if (with_band) htmltools::tags$td(rows$band[i]),
      htmltools::tags$td(rows$change[i]), htmltools::tags$td(watch_star(rows$kind[i], rows$id[i], rows$name[i]))))))
}


# ---- Compare two constituencies ------------------------------------------------------------------------------------------
# One constituency, described for the side by side view. `sit` is its row of the situation table, `ex` its row of the exposure table, `flags` is
# constituency_flags() and `hist` is area_issue_summary() over its episodes. Any of them can be NULL: the field then reads NA and the view says "not available".
# The figures sit in three blocks. "now" moves with the forecast. "baseline" does not: it is the NaFRA2 exposure. "history" is the last 12 months.
compare_profile <- function(id, name, sit = NULL, ex = NULL, flags = NULL, hist = NULL) {
  one <- function(x, col, default = NA) if (!is.null(x) && nrow(x) == 1L && col %in% names(x)) x[[col]][1L] else default
  ranks <- vapply(1:5, function(d) suppressWarnings(as.integer(one(sit, paste0("fgs_rank_day", d), NA_integer_))), integer(1))
  issued <- one(sit, "fgs_issued_at", NA_character_)
  list(id = id, name = name,
       now = list(ranks = ranks, worst = if (all(is.na(ranks))) NA_integer_ else max(ranks, na.rm = TRUE),
                  rose = isTRUE(as.logical(one(sit, "fgs_escalated", NA))), changed = isTRUE(as.logical(one(sit, "fgs_changed", NA))), known = !is.null(sit) && nrow(sit) == 1L,
                  issued = if (is.na(issued)) NA_character_ else substr(sub("T", " ", as.character(issued)), 1L, 16L),
                  severe = suppressWarnings(as.integer(one(sit, "severe_warnings", NA_integer_))), warnings = suppressWarnings(as.integer(one(sit, "warnings", NA_integer_))),
                  alerts = suppressWarnings(as.integer(one(sit, "alerts", NA_integer_))),
                  potential = if (is.null(flags) || isFALSE(flags$potential_known)) NA_integer_ else nrow(flags$potential)),
       baseline = list(people = suppressWarnings(as.numeric(one(ex, "people", NA_real_))), hm = suppressWarnings(as.numeric(one(ex, "people_rs_high_medium", NA_real_))),
                       gap = suppressWarnings(as.numeric(one(ex, "people_high_medium_not_in_warning_area", NA_real_))),
                       sites = suppressWarnings(as.numeric(one(ex, "sites", NA_real_))), sites_hm = suppressWarnings(as.numeric(one(ex, "sites_rs_high_medium", NA_real_)))),
       history = list(last12 = if (is.null(hist)) NA_integer_ else as.integer(hist$last12), severe = if (is.null(hist)) NA_integer_ else as.integer(hist$severe)))
}

# The two profiles as rows: block, measure, a, b, and a plain difference (b minus a, "same" when equal, blank when either side is unknown).
compare_rows <- function(a, b) {
  num <- function(v) ifelse(is.na(v), "not available", formatC(round(v), format = "d", big.mark = ","))
  diff_of <- function(x, y) if (is.na(x) || is.na(y)) "" else if (round(x) == round(y)) "same" else sprintf("%s%s", if (y > x) "+" else "-", formatC(abs(round(y - x)), format = "d", big.mark = ","))
  pct <- function(h, p) if (is.na(h) || is.na(p) || p <= 0) NA_real_ else 100 * h / p
  pct_txt <- function(v) ifelse(is.na(v), "not available", sprintf("%.1f%%", v))
  row <- function(block, measure, x, y, fmt = num, diff = TRUE) data.frame(block = block, measure = measure, a = fmt(x), b = fmt(y),
                                                                          diff = if (diff) diff_of(x, y) else "", stringsAsFactors = FALSE)
  step_diff <- function(x, y) if (is.na(x) || is.na(y)) "" else if (x == y) "same" else sprintf("%d step%s %s", abs(y - x), if (abs(y - x) == 1L) "" else "s", if (y > x) "higher" else "lower")
  change <- function(p) if (!p$now$known) "not in the latest statement" else if (p$now$rose) "forecast risk rose" else if (p$now$changed) "forecast risk changed" else "no change"
  worst_txt <- function(p) if (is.na(p$now$worst)) "not available" else RANK_LABELS[p$now$worst + 1L]
  out <- rbind(
    data.frame(block = "now", measure = "Highest forecast risk, days 1 to 5", a = worst_txt(a), b = worst_txt(b), diff = step_diff(a$now$worst, b$now$worst), stringsAsFactors = FALSE),
    data.frame(block = "now", measure = "Against the previous statement", a = change(a), b = change(b), diff = "", stringsAsFactors = FALSE),
    row("now", "Severe flood warnings in force", a$now$severe, b$now$severe),
    row("now", "Flood warnings in force", a$now$warnings, b$now$warnings),
    row("now", "Flood alerts in force", a$now$alerts, b$now$alerts),
    row("now", "Target areas under a forecast risk polygon that could still become warnings", a$now$potential, b$now$potential),
    row("baseline", "People", a$baseline$people, b$baseline$people),
    row("baseline", "People in a High or Medium band, rivers and the sea", a$baseline$hm, b$baseline$hm),
    row("baseline", "Share of people in a High or Medium band", pct(a$baseline$hm, a$baseline$people), pct(b$baseline$hm, b$baseline$people), pct_txt, diff = FALSE),
    row("baseline", "People in a High or Medium band, in no flood warning area", a$baseline$gap, b$baseline$gap),
    row("baseline", "Critical sites", a$baseline$sites, b$baseline$sites),
    row("baseline", "Critical sites in a High or Medium band", a$baseline$sites_hm, b$baseline$sites_hm),
    row("history", "Warnings and alerts issued in the last 12 months", a$history$last12, b$history$last12),
    row("history", "Of which severe flood warnings", a$history$severe, b$history$severe))
  rownames(out) <- NULL
  out
}

# The page for the two profiles: a forecast strip for each, then three tables (now, baseline, history) with a difference column.
compare_ui <- function(a, b) {
  tg <- htmltools::tags
  rows <- compare_rows(a, b)
  chip <- function(r) { r <- suppressWarnings(as.integer(r)); if (is.na(r) || r < 0L || r > 4L) return(tg$span(class = "rank-chip cmp-na", "n/a"))
    tg$span(class = "rank-chip", style = sprintf("background:%s;color:%s;", RANK_HEX[r + 1L], if (r %in% c(1L, 4L)) "#ffffff" else "#212529"), RANK_LABELS[r + 1L]) }
  strip <- function(p) tg$div(class = "cmp-strip", tg$strong(p$name),
    tg$div(class = "cmp-days", lapply(1:5, function(d) tg$span(class = "cmp-day", tg$span(class = "cmp-dlab", paste("Day", d)), chip(p$now$ranks[d])))),
    tg$p(class = "app-caption", if (is.na(p$now$issued)) "Latest statement: not available." else paste0("Latest statement issued ", p$now$issued, ".")))
  block <- function(key, title, note = NULL) {
    r <- rows[rows$block == key, , drop = FALSE]
    tg$section(class = paste("cmp-block", paste0("cmp-", key)), tg$h2(title), if (!is.null(note)) tg$p(class = "app-caption", note),
      tg$table(class = "table table-sm cmp-table",
        tg$thead(tg$tr(tg$th(tg$span(class = "visually-hidden", "Measure")), tg$th(a$name), tg$th(b$name), tg$th(paste("Difference,", b$name, "minus", a$name)))),
        tg$tbody(lapply(seq_len(nrow(r)), function(i) tg$tr(tg$th(scope = "row", r$measure[i]), tg$td(r$a[i]), tg$td(r$b[i]), tg$td(r$diff[i]))))))
  }
  tg$div(class = "cmp-page",
    tg$div(class = "cmp-strips", strip(a), strip(b)),
    block("now", "Now, from the latest statement", "This block moves with the forecast. The change is against the previous Flood Guidance Statement, not against yesterday."),
    block("baseline", "Baseline, does not change with the forecast", "NaFRA2 exposure and the critical sites. It is built by hand, so it holds until NaFRA2 is rebuilt."),
    block("history", "History"))
}


# ---- Named storms on the Previous forecast statements page --------------------------------------------------------------
# `ev` is fetch_named_events(): name, season, impact_start, impact_end. The picker's values are "season|name" so two storms with one name stay apart.
storm_choices <- function(ev) {
  if (is.null(ev) || nrow(ev) == 0L) return(c(`All statements` = ""))
  x <- as.data.frame(ev, stringsAsFactors = FALSE)
  s <- as.Date(x$impact_start); e <- as.Date(x$impact_end)
  span <- ifelse(s == e, format(s, "%d %b %Y"), ifelse(format(s, "%Y") == format(e, "%Y"), paste0(format(s, "%d %b"), " to ", format(e, "%d %b %Y")), paste0(format(s, "%d %b %Y"), " to ", format(e, "%d %b %Y"))))
  c(`All statements` = "", stats::setNames(paste(x$season, x$name, sep = "|"), sprintf("Storm %s, %s", x$name, span)))
}

# The storm's window as two dates, or NULL for no storm or an unknown one.
storm_window <- function(ev, key) {
  if (is.null(ev) || nrow(ev) == 0L || is.null(key) || !nzchar(key)) return(NULL)
  x <- as.data.frame(ev, stringsAsFactors = FALSE)
  i <- match(key, paste(x$season, x$name, sep = "|"))
  if (is.na(i)) return(NULL)
  list(name = x$name[i], start = as.Date(x$impact_start[i]), end = as.Date(x$impact_end[i]))
}

# The statements that bear on a storm: issued from `lead_days` before the impact window to the end of its last day. With no window every statement stays.
storm_filter_statements <- function(st, win, lead_days = 3L) {
  if (is.null(win) || is.null(st) || nrow(st) == 0L) return(st)
  t <- as.Date(as_utc(st$issued_at))
  st[!is.na(t) & t >= win$start - lead_days & t <= win$end, ]
}

# The storm a statement's issue date falls in (impact window and the lead days), as a name, or NA.
storm_of_statement <- function(issued_at, ev, lead_days = 3L) {
  if (is.null(ev) || nrow(ev) == 0L) return(rep(NA_character_, length(issued_at)))
  t <- as.Date(as_utc(issued_at)); x <- as.data.frame(ev, stringsAsFactors = FALSE)
  vapply(t, function(d) { h <- which(!is.na(d) & d >= as.Date(x$impact_start) - lead_days & d <= as.Date(x$impact_end)); if (length(h)) x$name[h[1L]] else NA_character_ }, character(1))
}

# The alerts and warnings in force at any time on one UTC day, one row per area at its highest level. `ep` has ea_area_code, ea_area_name, ea_area_type,
# start_time, end_time, had_severe. Severe first, then warnings, then alerts, then by name. A still-open episode counts as in force through the day.
ISSUED_LEVELS <- c(`1` = "Severe flood warning", `2` = "Flood warning", `3` = "Flood alert")
ISSUED_COLOURS <- c(`Severe flood warning` = "#B00020", `Flood warning` = "#D4351C", `Flood alert` = "#F47738")
issued_on_day <- function(ep, day) {
  empty <- data.frame(area_code = character(), area = character(), level = character(), severity = integer(), from = as.POSIXct(character(), tz = "UTC"), to = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  if (is.null(ep) || nrow(ep) == 0L || is.na(day)) return(empty)
  x <- as.data.frame(ep, stringsAsFactors = FALSE)
  d0 <- as.POSIXct(format(as.Date(day)), tz = "UTC"); d1 <- d0 + 86400
  st <- as.POSIXct(x$start_time, tz = "UTC"); en <- as.POSIXct(x$end_time, tz = "UTC")
  keep <- !is.na(st) & st < d1 & (is.na(en) | en >= d0)
  x <- x[keep, , drop = FALSE]; st <- st[keep]; en <- en[keep]
  if (nrow(x) == 0L) return(empty)
  sev <- ifelse(as.logical(x$had_severe) %in% TRUE, 1L, ifelse(x$ea_area_type == "flood_warning", 2L, 3L))
  nm <- if ("ea_area_name" %in% names(x)) ifelse(is.na(x$ea_area_name) | !nzchar(x$ea_area_name), x$ea_area_code, x$ea_area_name) else x$ea_area_code
  o <- data.frame(area_code = x$ea_area_code, area = nm, severity = sev, from = st, to = en, stringsAsFactors = FALSE)
  o <- o[order(o$area_code, o$severity, o$from), , drop = FALSE]
  o <- o[!duplicated(o$area_code), , drop = FALSE]
  o$level <- unname(ISSUED_LEVELS[as.character(o$severity)])
  o <- o[order(o$severity, o$area), c("area_code", "area", "level", "severity", "from", "to")]
  rownames(o) <- NULL
  o
}


# ---- Event replay ---------------------------------------------------------------------------------------------------------
# One constituency over a window, stepped through in time. `ep` is its warning episodes (fetch_warning_episodes: ea_area_code, ea_area_name, ea_area_type,
# start_time, end_time, had_severe, stale_open). `fc` is its forecast history (fetch_constituency_forecast_history: statement_id, issued_at, forecast_date,
# day_index, risk_level), one row per statement, day and the highest risk that day. Both are what the pipeline kept: nothing here is rebuilt from today.

# The instants to step through: every `by_hours` from the start of `from` to the end of `to`. Capped so a long window cannot freeze the page.
replay_steps <- function(from, to, by_hours = 6, max_steps = 400L) {
  a <- as.POSIXct(format(as.Date(from)), tz = "UTC"); b <- as.POSIXct(format(as.Date(to)), tz = "UTC") + 86400
  if (is.na(a) || is.na(b) || b <= a) return(as.POSIXct(character(), tz = "UTC"))
  s <- seq(a, b, by = by_hours * 3600)
  head(s, max_steps)
}

# What was in force at one instant, by level, and the forecast then current: the newest statement issued at or before it, and what it said about that day and
# about its whole five days. A still-open episode counts as in force; a stale one (never closed by the feed) does not.
replay_state <- function(t, ep, fc) {
  t <- as.POSIXct(t, tz = "UTC")
  out <- list(time = t, severe = 0L, warnings = 0L, alerts = 0L, areas = data.frame(area = character(), level = character(), code = character(), stringsAsFactors = FALSE),
              statement = NA_integer_, issued = as.POSIXct(NA, tz = "UTC"), risk_today = NA_integer_, risk_worst = NA_integer_)
  if (!is.null(ep) && nrow(ep) > 0L) {
    x <- as.data.frame(ep, stringsAsFactors = FALSE)
    st <- as.POSIXct(x$start_time, tz = "UTC"); en <- as.POSIXct(x$end_time, tz = "UTC")
    stale <- !is.na(x$stale_open) & as.logical(x$stale_open)
    on <- !is.na(st) & st <= t & (is.na(en) | en > t) & !(is.na(en) & stale)
    x <- x[on, , drop = FALSE]
    if (nrow(x) > 0L) {
      sev <- ifelse(as.logical(x$had_severe) %in% TRUE, 1L, ifelse(x$ea_area_type == "flood_warning", 2L, 3L))
      nm <- if ("ea_area_name" %in% names(x)) ifelse(is.na(x$ea_area_name) | !nzchar(x$ea_area_name), x$ea_area_code, x$ea_area_name) else x$ea_area_code
      o <- order(x$ea_area_code, sev); keep <- !duplicated(x$ea_area_code[o]); i <- o[keep]
      out$severe <- sum(sev[i] == 1L); out$warnings <- sum(sev[i] == 2L); out$alerts <- sum(sev[i] == 3L)
      a <- data.frame(area = nm[i], level = unname(ISSUED_LEVELS[as.character(sev[i])]), code = x$ea_area_code[i], sev = sev[i], stringsAsFactors = FALSE)
      out$areas <- a[order(a$sev, a$area), c("area", "level", "code"), drop = FALSE]; rownames(out$areas) <- NULL
    }
  }
  if (!is.null(fc) && nrow(fc) > 0L) {
    f <- as.data.frame(fc, stringsAsFactors = FALSE)
    iss <- as.POSIXct(f$issued_at, tz = "UTC")
    ok <- !is.na(iss) & iss <= t
    if (any(ok)) {
      newest <- max(iss[ok]); g <- f[ok & iss == newest, , drop = FALSE]
      rk <- match(g$risk_level, POC_RANK_LEVELS)
      out$statement <- as.integer(g$statement_id[1L]); out$issued <- newest
      day <- as.Date(g$forecast_date) == as.Date(t)
      out$risk_today <- if (any(day, na.rm = TRUE)) max(rk[day], na.rm = TRUE) else 0L
      out$risk_worst <- if (all(is.na(rk))) 0L else max(rk, na.rm = TRUE)
    }
  }
  out
}

# One row per step: the figures the page and the CSV share.
# With forecast = FALSE (the national replay) the risk columns are left blank: a constituency's risk means nothing for the whole country, and the statement still shows.
replay_table <- function(steps, ep, fc, forecast = TRUE) {
  if (length(steps) == 0L) return(data.frame())
  rows <- lapply(steps, function(t) { s <- replay_state(t, ep, fc)
    data.frame(time_utc = format(s$time, "%Y-%m-%d %H:%M"), severe_flood_warnings = s$severe, flood_warnings = s$warnings, flood_alerts = s$alerts,
               statement_id = s$statement, statement_issued_utc = if (is.na(s$issued)) NA_character_ else format(s$issued, "%Y-%m-%d %H:%M"),
               forecast_risk_this_day = if (is.na(s$risk_today)) NA_character_ else if (s$risk_today == 0L) "None" else RANK_LABELS[s$risk_today + 1L],
               forecast_risk_five_days = if (is.na(s$risk_worst)) NA_character_ else if (s$risk_worst == 0L) "None" else RANK_LABELS[s$risk_worst + 1L], stringsAsFactors = FALSE) })
  out <- do.call(rbind, rows)
  if (!forecast) out[, c("forecast_risk_this_day", "forecast_risk_five_days")] <- NA_character_
  out
}

# The statements as a forecast table with no risk, for the national replay: replay_state() then reports which statement was current and nothing else.
replay_statements_frame <- function(st) {
  if (is.null(st) || nrow(st) == 0L) return(data.frame(statement_id = integer(), issued_at = character(), forecast_date = as.Date(character()), risk_level = character(), stringsAsFactors = FALSE))
  data.frame(statement_id = as.integer(st$statement_id), issued_at = format(as_utc(st$issued_at), "%Y-%m-%d %H:%M:%S", tz = "UTC"), forecast_date = as.Date(NA), risk_level = NA_character_, stringsAsFactors = FALSE)
}

# Which forecast day of a statement a given instant falls on (1 to 5), or NA when it is before the statement or past its fifth day.
replay_forecast_day <- function(t, issued) {
  if (is.na(issued)) return(NA_integer_)
  d <- as.integer(as.Date(t) - as.Date(issued)) + 1L
  if (d < 1L || d > 5L) NA_integer_ else d
}

# The window for a named storm (five days before its impact to five days after: the statements look five days ahead, and responses lag) or for a custom pair
# of dates; NULL when neither is usable.
REPLAY_LEAD_DAYS <- 5L
replay_window <- function(ev, storm_key, custom = NULL, max_days = 30L) {
  w <- storm_window(ev, storm_key)
  a <- if (!is.null(w)) w$start - REPLAY_LEAD_DAYS else if (!is.null(custom) && length(custom) == 2L) as.Date(custom[1L]) else NA
  b <- if (!is.null(w)) w$end + REPLAY_LEAD_DAYS else if (!is.null(custom) && length(custom) == 2L) as.Date(custom[2L]) else NA
  if (is.na(a) || is.na(b) || b < a) return(NULL)
  list(from = a, to = min(b, a + max_days - 1L), name = if (!is.null(w)) w$name else NA_character_, capped = b > a + max_days - 1L)
}


# ---- Job runs on the Data health page ----------------------------------------------------------------------------------------
# The long jobs record each run in job_runs (run_id, job, label, started_at, finished_at, status, duration_seconds, row_count, note). A run still "running"
# after JOB_RUN_STALE_HOURS has stopped without ending (the longest job, 39, takes under 8 hours), so it is called unfinished, not running.
JOB_RUN_STALE_HOURS <- 12
JOB_RUN_JOBS <- c(`30` = "Hazard rasters from the NaFRA2 tiles", `33` = "Address points with census, deprivation and bands", `34` = "100 m exposure grid",
                  `35` = "Warning area exposure and critical sites", `39` = "NaFRA2 bands clipped to each warning area")
JOB_RUN_STATUS_LABELS <- c(ok = "Succeeded", failed = "Failed", running = "Running", unfinished = "Did not finish", none = "No run recorded")

job_run_status <- function(status, started_at, now = Sys.time(), stale_hours = JOB_RUN_STALE_HOURS) {
  age <- as.numeric(difftime(now, parse_utc(started_at), units = "hours"))
  ifelse(is.na(status), "none", ifelse(status == "succeeded", "ok", ifelse(status == "failed", "failed",
         ifelse(status == "running", ifelse(!is.na(age) & age > stale_hours, "unfinished", "running"), "none"))))
}

# "7 h 43 min", "45 min", "2 days 3 h": a length of time in words.
duration_text <- function(seconds) {
  s <- suppressWarnings(as.numeric(seconds))
  vapply(s, function(x) {
    if (is.na(x)) return("")
    m <- round(x / 60)
    if (m < 60) sprintf("%d min", m) else if (m < 48 * 60) sprintf("%d h %02d min", m %/% 60, m %% 60) else sprintf("%d days %d h", m %/% 1440, (m %% 1440) %/% 60)
  }, character(1))
}

job_run_badge <- function(st) htmltools::tags$span(class = paste("health-badge", paste0("health-", c(ok = "ok", failed = "fail", running = "info", unfinished = "fail", none = "info")[[st]])),
                                                   htmltools::tags$span(class = "dot"), JOB_RUN_STATUS_LABELS[[st]])

# One row per long job: its latest run, how it ended, how long it took (or has been running), and when it last succeeded. Then the last ten runs.
job_runs_ui <- function(runs, now = Sys.time()) {
  if (is.null(runs)) return(htmltools::tags$p(class = "text-muted", "The job run table is not there yet. Jobs 30, 33, 34, 35 and 39 record each run in it, so it fills in as they next run."))
  r <- as.data.frame(runs, stringsAsFactors = FALSE)
  r$st <- job_run_status(r$status, r$started_at, now)
  r <- r[order(parse_utc(r$started_at), decreasing = TRUE), , drop = FALSE]
  when <- function(x) ifelse(is.na(parse_utc(x)), "", format(parse_utc(x), "%d %b %Y %H:%M"))
  per_job <- lapply(names(JOB_RUN_JOBS), function(j) {
    x <- r[r$job == j, , drop = FALSE]
    if (nrow(x) == 0L) return(htmltools::tags$tr(htmltools::tags$td(paste0("Job ", j, ": ", JOB_RUN_JOBS[[j]])), htmltools::tags$td("", colspan = 4), htmltools::tags$td(job_run_badge("none"))))
    l <- x[1L, ]; ok <- x[x$st == "ok", , drop = FALSE]
    len <- if (l$st %in% c("running", "unfinished")) paste0("running for ", duration_text(as.numeric(difftime(now, parse_utc(l$started_at), units = "secs")))) else duration_text(l$duration_seconds)
    htmltools::tags$tr(htmltools::tags$td(paste0("Job ", j, ": ", JOB_RUN_JOBS[[j]])), htmltools::tags$td(when(l$started_at)), htmltools::tags$td(len),
                       htmltools::tags$td(if (nrow(ok) == 0L) "never recorded" else when(ok$started_at[1L])),
                       htmltools::tags$td(if (is.na(l$note) || !nzchar(l$note)) "" else l$note), htmltools::tags$td(job_run_badge(l$st)))
  })
  htmltools::tagList(
    htmltools::tags$table(class = "table table-sm dh-table",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Job"), htmltools::tags$th("Latest run started"), htmltools::tags$th("Length"), htmltools::tags$th("Last success started"),
                                               htmltools::tags$th("Note"), htmltools::tags$th("Status"))),
      htmltools::tags$tbody(per_job)),
    htmltools::tags$p(class = "app-caption", sprintf("A run still marked running after %d hours is called Did not finish: it stopped without recording its end.", as.integer(JOB_RUN_STALE_HOURS))))
}


# ---- Saved views ----------------------------------------------------------------------------------------------------------
# The name a view is shown under in the navigation, for a tab's value: "Warning areas" is shown as "Target Areas". An unknown value is returned as it is.
view_title <- function(value) {
  if (is.null(value) || length(value) != 1L || is.na(value) || !nzchar(value)) return("Overview")
  for (s in APP_SECTIONS) for (v in s$views) if (identical(v$value, value)) return(v$label)
  as.character(value)
}

# The name a saved view is kept under: what was typed, trimmed, with control characters removed and cut to 60 characters. Blank falls back to the view's own name.
clean_view_name <- function(name, view = "View", max_chars = 60L) {
  x <- if (is.null(name) || length(name) != 1L || is.na(name)) "" else as.character(name)
  x <- trimws(gsub("[[:cntrl:]]", " ", x)); x <- gsub("[[:space:]]+", " ", x)
  if (!nzchar(x)) x <- view
  substr(x, 1L, max_chars)
}


# ---- Local Resilience Forums ---------------------------------------------------------------------------------------------------
# `links` is fetch_lrf_links() (ea_area_code, lrf_id, lrf_name, intersection_pct): an area belongs to a forum when at least min_pct of it lies inside. `f` is
# fetch_warnings_in_force() (flood_area_id, severity_level, description, time_raised) and `pot` fetch_potential_area_list() (ea_area_code, worst_rank, first_day).
# With `f` NULL (the feed could not be read) the counts in force are NA and `worst` is "Not available"; with `pot` NULL `potential` is NA.
# One row per forum: the target areas in it, what is in force by level, and how many more lie under a forecast risk polygon.
lrf_areas <- function(links, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(links) || nrow(links) == 0L) return(data.frame(ea_area_code = character(), lrf_id = character(), stringsAsFactors = FALSE))
  l <- as.data.frame(links, stringsAsFactors = FALSE)
  l[is.na(l$intersection_pct) | l$intersection_pct >= min_pct, c("ea_area_code", "lrf_id"), drop = FALSE]
}

lrf_rollup <- function(f, pot, links, lrfs, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  la <- lrf_areas(links, min_pct)
  ids <- as.character(lrfs$lrf_id)
  inf <- if (is.null(f) || nrow(f) == 0L) data.frame(flood_area_id = character(), severity_level = integer(), stringsAsFactors = FALSE) else as.data.frame(f, stringsAsFactors = FALSE)
  inf <- inf[inf$severity_level %in% 1:3, , drop = FALSE]
  in_force_codes <- unique(inf$flood_area_id)
  pt <- if (is.null(pot) || nrow(pot) == 0L) character() else as.character(pot$ea_area_code)
  out <- data.frame(lrf_id = ids, name = as.character(lrfs$name), areas = 0L, severe = 0L, warnings = 0L, alerts = 0L, potential = 0L, stringsAsFactors = FALSE)
  for (i in seq_along(ids)) {
    codes <- unique(la$ea_area_code[la$lrf_id == ids[i]])
    out$areas[i] <- length(codes)
    x <- inf[inf$flood_area_id %in% codes, , drop = FALSE]
    x <- x[order(x$flood_area_id, x$severity_level), , drop = FALSE]; x <- x[!duplicated(x$flood_area_id), , drop = FALSE]   # an area counts once, at its highest level
    out$severe[i] <- sum(x$severity_level == 1L); out$warnings[i] <- sum(x$severity_level == 2L); out$alerts[i] <- sum(x$severity_level == 3L)
    out$potential[i] <- length(setdiff(intersect(codes, pt), in_force_codes))
  }
  out$worst <- ifelse(out$severe > 0L, "Severe flood warning", ifelse(out$warnings > 0L, "Flood warning", ifelse(out$alerts > 0L, "Flood alert", "Nothing in force")))
  if (is.null(f)) { out[c("severe", "warnings", "alerts")] <- NA_integer_; out$worst <- "Not available" }
  if (is.null(pot)) out$potential <- NA_integer_
  out[order(-out$severe, -out$warnings, -out$alerts, -out$potential, out$name), , drop = FALSE]
}

# The target areas warned most often in a period. `h` is fetch_area_history(); `kind` is "flood_warning", "flood_alert" or "both"; `in_force` is the codes of the areas
# in force now. Ranked by issues, then by how many reached severe, then by name. Each row carries its rank (ties share the lower rank number) and whether it is in force now.
hotspot_rank <- function(h, from = NULL, to = NULL, kind = "flood_warning", in_force = character(), n = 20L) {
  x <- area_history_summary(h, from, to)
  if (nrow(x) == 0L) return(cbind(x, data.table::data.table(rank = integer(), in_force = logical())))
  want <- kind   # not `kind`: inside x[...] that name is the column
  if (!identical(want, "both")) x <- x[x$kind == want]
  x <- x[order(-issued, -severe, ea_area_name)]
  x[, rank := data.table::frank(-issued, ties.method = "min")]
  now <- if (is.null(in_force)) rep(NA, nrow(x)) else x$ea_area_code %in% in_force     # NULL: the feed could not be read
  x[, in_force := now]
  head(x, n)
}

# The rivers and sea bands, highest first, as the column stems job 35 uses.
COVERAGE_BANDS <- c(High = "high", Medium = "medium", Low = "low", `Very Low` = "very_low")

# The national coverage by band. `cv` is fetch_coverage_bands(): rows kind all, flood_warning, flood_alert and any. Per band: everyone in it, those a warning area covers,
# those an alert area covers, those either covers, and those neither does (the gap), with the gap as a share. NULL when a row or a band column is missing (job 35 not rerun).
coverage_band_table <- function(cv) {
  if (is.null(cv) || nrow(cv) == 0L) return(NULL)
  cv <- as.data.frame(cv, stringsAsFactors = FALSE)
  need <- paste0("people_rs_", COVERAGE_BANDS)
  if (!all(c("all", "flood_warning", "flood_alert", "any") %in% cv$kind) || !all(need %in% names(cv))) return(NULL)
  g <- function(kind, col) as.numeric(cv[[col]][cv$kind == kind][1L])
  out <- do.call(rbind, lapply(names(COVERAGE_BANDS), function(lab) {
    col <- paste0("people_rs_", COVERAGE_BANDS[[lab]])
    tot <- g("all", col); any <- g("any", col)
    data.frame(band = lab, total = tot, in_warning = g("flood_warning", col), in_alert = g("flood_alert", col), in_any = any, neither = tot - any,
               share_neither = if (is.na(tot) || tot <= 0) NA_real_ else (tot - any) / tot, stringsAsFactors = FALSE)
  }))
  out
}

# Constituencies ranked by the people in a band that no warning or alert area covers. `band` is high, medium, low, very_low or high_medium. NULL when the columns
# are missing. Ties break by constituency name.
constituency_gap_rank <- function(ex, band = "high_medium", n = 25L) {
  if (is.null(ex) || nrow(ex) == 0L) return(NULL)
  ex <- as.data.frame(ex, stringsAsFactors = FALSE)
  tot_col <- paste0("people_rs_", band)
  gap_col <- if (identical(band, "high_medium")) "people_high_medium_not_in_any_area" else paste0("people_rs_", band, "_not_in_any_area")
  if (!all(c(tot_col, gap_col, "constituency_code") %in% names(ex))) return(NULL)
  o <- data.frame(constituency_code = as.character(ex$constituency_code), name = as.character(ex$constituency_name %||% ex$constituency_code),
                  in_band = as.numeric(ex[[tot_col]]), neither = as.numeric(ex[[gap_col]]), stringsAsFactors = FALSE)
  o$share <- ifelse(is.na(o$in_band) | o$in_band <= 0, NA_real_, o$neither / o$in_band)
  o <- o[!is.na(o$neither) & o$neither > 0, , drop = FALSE]
  o <- o[order(-o$neither, o$name), , drop = FALSE]; rownames(o) <- NULL
  head(o, n)
}

# TRUE when no constituency is at Medium or above on any of the five days of the current statement. `sit` is the situation row (fgs_rank_day1 to 5, ranks 0 to 5,
# Medium is 3). FALSE when the ranks are missing, so a statement still being prepared never reads as quiet.
outlook_is_quiet <- function(sit) {
  if (is.null(sit) || nrow(sit) == 0L) return(FALSE)
  ranks <- lapply(1:5, function(k) sit[[paste0("fgs_rank_day", k)]])
  if (any(vapply(ranks, is.null, logical(1)))) return(FALSE)
  all(vapply(ranks, function(r) !any(r >= 3L, na.rm = TRUE), logical(1)))
}

# TRUE when no flood alert, flood warning or severe flood warning is in force. `f` is the in-force table (severity_level 1 severe, 2 warning, 3 alert).
inforce_is_quiet <- function(f) !is.null(f) && (nrow(f) == 0L || !any(f$severity_level %in% 1:3))

# A row of KPI cards. `items` is a list of list(label, value, tone, of): tone is navy, sev, warn, alert or fc; `of` is an optional "of N" after the value.
kpi_cards <- function(items) {
  htmltools::tags$div(class = "kpi-cards", lapply(items, function(i) {
    htmltools::tags$div(class = paste("kpi-card", paste0("tone-", i$tone %||% "navy")),
      htmltools::tags$div(class = "kpi-label", i$label),
      htmltools::tags$div(class = "kpi-value", i$value, if (!is.null(i$of)) htmltools::tags$span(class = "kpi-of", paste("of", i$of))))
  }))
}

# The pieces the forum and authority pages share. A count that could not be read shows as a dash, never as a nought.
kpi_total <- function(v) if (anyNA(v)) "-" else formatC(sum(v), format = "d", big.mark = ",")
places_affected <- function(worst) if (any(worst == "Not available")) "-" else sum(worst != "Nothing in force")
level_colour <- function(worst) ifelse(worst == "Nothing in force", "#B1B4B6", ifelse(worst == "Not available", "#FFFFFF", unname(ISSUED_COLOURS[worst])))
rollup_popup <- function(r) {
  now <- ifelse(is.na(r$severe), "Warnings in force: not available", sprintf("%s<br>%d severe, %d warnings, %d alerts in force", r$worst, r$severe, r$warnings, r$alerts))
  sprintf("<strong>%s</strong><br>%s; %s", htmltools::htmlEscape(r$name), now, ifelse(is.na(r$potential), "potential not available", paste(r$potential, "potential")))
}

# The "highest in force" cell of the forum and authority tables: a coloured dot and the words. HTML, built from fixed labels only.
level_cell <- function(worst) {
  col <- level_colour(worst)
  short <- c(`Severe flood warning` = "Severe", `Flood warning` = "Warning", `Flood alert` = "Alert", `Nothing in force` = "None", `Not available` = "Not available")
  sprintf("<span class=\"lv\" title=\"%s\"><i style=\"background:%s\"></i>%s</span>", worst, col, unname(short[worst]))
}

# Critical sites at risk now. `f` is fetch_warnings_in_force(), `pot` the potential areas (fetch_potential_area_list) and `sites` fetch_sites_in_areas(). A site is at risk
# at the highest level in force over any area it lies in (1 severe flood warning, 2 flood warning, 3 flood alert); a site in no area in force, but in one under a forecast
# risk polygon, is Forecast (4). Each site appears once.
SITE_LEVELS <- c("Severe flood warning", "Flood warning", "Flood alert", "Forecast")
sites_at_risk <- function(f, pot, sites) {
  empty <- data.frame(site_id = character(), name = character(), site_group = character(), site_type = character(), band = character(), rofrs_rank = integer(),
                      easting = numeric(), northing = numeric(), area_code = character(), area = character(), level = character(), severity = integer(),
                      since = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  if (is.null(sites) || nrow(sites) == 0L) return(empty)
  inf <- if (is.null(f) || nrow(f) == 0L) NULL else { x <- as.data.frame(f, stringsAsFactors = FALSE); x[x$severity_level %in% 1:3, , drop = FALSE] }
  a <- data.frame(code = character(), name = character(), severity = integer(), since = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  if (!is.null(inf) && nrow(inf) > 0L) {
    inf <- inf[order(inf$flood_area_id, inf$severity_level), , drop = FALSE]; inf <- inf[!duplicated(inf$flood_area_id), , drop = FALSE]
    a <- data.frame(code = as.character(inf$flood_area_id), name = ifelse(is.na(inf$description) | !nzchar(inf$description), as.character(inf$flood_area_id), inf$description),
                    severity = as.integer(inf$severity_level), since = as.POSIXct(inf$time_raised, tz = "UTC"), stringsAsFactors = FALSE)
  }
  if (!is.null(pot) && nrow(pot) > 0L) {
    p <- as.data.frame(pot, stringsAsFactors = FALSE); p <- p[!p$ea_area_code %in% a$code, , drop = FALSE]
    if (nrow(p) > 0L) a <- rbind(a, data.frame(code = as.character(p$ea_area_code), name = as.character(p$ea_area_name), severity = 4L, since = as.POSIXct(NA, tz = "UTC"), stringsAsFactors = FALSE))
  }
  s <- as.data.frame(sites, stringsAsFactors = FALSE); s <- s[s$area_id %in% a$code, , drop = FALSE]
  if (nrow(s) == 0L) return(empty)
  k <- match(s$area_id, a$code)
  s$area_code <- s$area_id; s$area <- a$name[k]; s$severity <- a$severity[k]; s$since <- a$since[k]; s$level <- SITE_LEVELS[s$severity]
  s <- s[order(s$site_id, s$severity, -s$rofrs_rank), , drop = FALSE]; s <- s[!duplicated(s$site_id), , drop = FALSE]
  s <- s[order(s$severity, -s$rofrs_rank, s$name), , drop = FALSE]
  rownames(s) <- NULL
  s[, names(empty), drop = FALSE]
}

# Sites at risk counted by site group and level, with a total. Groups with most sites at risk first.
sites_risk_counts <- function(x) {
  if (is.null(x) || nrow(x) == 0L) return(data.frame(group = character(), severe = integer(), warnings = integer(), alerts = integer(), forecast = integer(), total = integer(), stringsAsFactors = FALSE))
  g <- sort(unique(as.character(x$site_group)))
  o <- data.frame(group = g, severe = vapply(g, function(z) sum(x$site_group == z & x$severity == 1L), integer(1)),
                  warnings = vapply(g, function(z) sum(x$site_group == z & x$severity == 2L), integer(1)),
                  alerts = vapply(g, function(z) sum(x$site_group == z & x$severity == 3L), integer(1)),
                  forecast = vapply(g, function(z) sum(x$site_group == z & x$severity == 4L), integer(1)), stringsAsFactors = FALSE)
  o$total <- o$severe + o$warnings + o$alerts + o$forecast
  o <- o[order(-o$total, o$group), , drop = FALSE]; rownames(o) <- NULL; o
}

# The target areas in force inside one forum, severest first.
lrf_in_force_areas <- function(f, links, lrf_id, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  empty <- data.frame(area = character(), level = character(), since = as.POSIXct(character(), tz = "UTC"), severity = integer(), stringsAsFactors = FALSE)
  la <- lrf_areas(links, min_pct); codes <- unique(la$ea_area_code[la$lrf_id == lrf_id])
  if (is.null(f) || nrow(f) == 0L || length(codes) == 0L) return(empty)
  x <- as.data.frame(f, stringsAsFactors = FALSE); x <- x[x$flood_area_id %in% codes & x$severity_level %in% 1:3, , drop = FALSE]
  if (nrow(x) == 0L) return(empty)
  x <- x[order(x$flood_area_id, x$severity_level), , drop = FALSE]; x <- x[!duplicated(x$flood_area_id), , drop = FALSE]
  o <- data.frame(area = ifelse(is.na(x$description) | !nzchar(x$description), x$flood_area_id, x$description), level = unname(IN_FORCE_LABELS[as.character(x$severity_level)]),
                  since = as.POSIXct(x$time_raised, tz = "UTC"), severity = as.integer(x$severity_level), stringsAsFactors = FALSE)
  o[order(o$severity, o$area), , drop = FALSE]
}

# "See also" links under a page's lead: the same place seen through another question. `pairs` is c(label = tab value).
see_also <- function(pairs) tags$p(class = "see-also", "See also: ",
  lapply(seq_along(pairs), function(i) tagList(if (i > 1L) " | ", tags$a(href = "#", `data-view` = unname(pairs)[i], names(pairs)[i]))))

# ---- exposure by Local Resilience Forum ----------------------------------------------------------------------------------------------
# `expo` is fetch_area_exposure() (one row per flood warning or flood alert area: kind, people, people_rs_high_medium, households_rs_high_medium, sites_rs_high_medium).
# `links` is fetch_lrf_links() (ea_area_code, lrf_id, lrf_name, intersection_pct) and `lrfs` the forums (lrf_id, name).
# An area that lies in more than one forum is shared between them by the share of it in each, so the people are not counted twice and the forum totals add up to the
# national figure. The shares are scaled to sum to one for each area, so an area partly over the sea still gives all of its people to the forums on land.
# Flood warning areas and flood alert areas are kept apart, as everywhere else: they overlap, so their people must not be added together.
lrf_exposure_weights <- function(links, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(links) || nrow(links) == 0L) return(data.frame(ea_area_code = character(), lrf_id = character(), w = numeric(), stringsAsFactors = FALSE))
  l <- as.data.frame(links, stringsAsFactors = FALSE)[, c("ea_area_code", "lrf_id", "intersection_pct")]
  l$intersection_pct[is.na(l$intersection_pct)] <- 1
  l <- l[l$intersection_pct >= min_pct, , drop = FALSE]
  tot <- tapply(l$intersection_pct, l$ea_area_code, sum)
  l$w <- l$intersection_pct / as.numeric(tot[l$ea_area_code])
  l[, c("ea_area_code", "lrf_id", "w"), drop = FALSE]
}

lrf_exposure <- function(expo, links, lrfs, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  ids <- as.character(lrfs$lrf_id)
  cols <- c("areas_warning", "areas_alert", "people_warning", "hm_warning", "people_alert", "hm_alert", "households_hm_warning", "households_hm_alert", "sites_hm_warning", "sites_hm_alert")
  out <- data.frame(lrf_id = ids, name = as.character(lrfs$name), stringsAsFactors = FALSE)
  for (cn in cols) out[[cn]] <- 0
  if (is.null(expo) || nrow(expo) == 0L || length(ids) == 0L) { out$people_hm <- 0; return(out) }
  e <- as.data.frame(expo, stringsAsFactors = FALSE)
  num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
  e <- data.frame(ea_area_code = as.character(e$area_id), warning = e$kind == "flood_warning", people = num(e$people), hm = num(e$people_rs_high_medium),
                  hh = num(e$households_rs_high_medium), sites = num(e$sites_rs_high_medium), stringsAsFactors = FALSE)
  w <- lrf_exposure_weights(links, min_pct)
  m <- merge(e, w, by = "ea_area_code")
  for (i in seq_along(ids)) {
    x <- m[m$lrf_id == ids[i], , drop = FALSE]; if (nrow(x) == 0L) next
    for (k in c(TRUE, FALSE)) {
      y <- x[x$warning == k, , drop = FALSE]; s <- if (k) "warning" else "alert"
      out[[paste0("areas_", s)]][i] <- nrow(y)                  # an area on a border counts in each forum, as on LRF Situation; only its people are shared
      out[[paste0("people_", s)]][i] <- sum(y$people * y$w); out[[paste0("hm_", s)]][i] <- sum(y$hm * y$w)
      out[[paste0("households_hm_", s)]][i] <- sum(y$hh * y$w); out[[paste0("sites_hm_", s)]][i] <- sum(y$sites * y$w)
    }
  }
  out$people_hm <- out$hm_warning + out$hm_alert    # for ordering and the map only: a person in both kinds of area is counted in each
  out[order(-out$hm_warning, -out$hm_alert, out$name), , drop = FALSE]
}

# One forum's own areas, for the detail panel: the area, its kind, how much of it lies in the forum, and the people (and the High or Medium share) that gives the forum.
lrf_exposure_areas <- function(expo, links, lrf_id, min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01), f = NULL) {
  empty <- data.frame(area = character(), kind = character(), level = character(), share = numeric(), people = numeric(), hm = numeric(), stringsAsFactors = FALSE)
  if (is.null(expo) || nrow(expo) == 0L) return(empty)
  w <- lrf_exposure_weights(links, min_pct); w <- w[w$lrf_id == lrf_id, , drop = FALSE]
  if (nrow(w) == 0L) return(empty)
  e <- as.data.frame(expo, stringsAsFactors = FALSE); k <- match(w$ea_area_code, as.character(e$area_id)); keep <- !is.na(k)
  w <- w[keep, , drop = FALSE]; e <- e[k[keep], , drop = FALSE]
  num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
  o <- data.frame(area = ifelse(is.na(e$area_name) | !nzchar(e$area_name), as.character(e$area_id), as.character(e$area_name)),
                  kind = ifelse(e$kind == "flood_warning", "Flood warning area", "Flood alert area"), level = "", share = w$w,
                  people = num(e$people) * w$w, hm = num(e$people_rs_high_medium) * w$w, sev = NA_integer_, stringsAsFactors = FALSE)
  # What is in force now over each area, at its highest level (1 severe flood warning, 2 flood warning, 3 flood alert).
  if (!is.null(f) && nrow(f) > 0L) {
    ff <- as.data.frame(f, stringsAsFactors = FALSE); ff <- ff[ff$severity_level %in% 1:3, , drop = FALSE]
    sv <- tapply(ff$severity_level, ff$flood_area_id, min)
    o$sev <- as.integer(sv[as.character(e$area_id)])
    o$level <- c("Severe flood warning", "Flood warning", "Flood alert")[o$sev]; o$level[is.na(o$level)] <- ""
  }
  o <- o[order(is.na(o$sev), o$sev, -o$hm, -o$people, o$area), , drop = FALSE]
  o$sev <- NULL; o
}

# The words for what is in force in a place, and what is only forecast, as in the constituency tables: "1 severe, 2 warnings, 3 alerts" and "4 areas".
inforce_words <- function(severe, warnings, alerts) {
  one <- function(n, w, pl = paste0(w, "s")) ifelse(n > 0L, paste(n, ifelse(n == 1L, w, pl)), NA_character_)
  p <- cbind(ifelse(is.na(severe), "Not available", NA_character_), one(severe, "severe", "severe"), one(warnings, "warning"), one(alerts, "alert"))
  apply(p, 1L, function(r) paste(r[!is.na(r)], collapse = ", "))
}
potential_words <- function(n) ifelse(is.na(n), "Not available", ifelse(n > 0L, paste(n, ifelse(n == 1L, "area", "areas")), ""))

# ---- warning history by Local Resilience Forum and by county or unitary authority --------------------------------------------------------
# `h` is fetch_area_history() and `links` the area-to-place link (ea_area_code, lrf_id, lrf_name, intersection_pct; the authority link is renamed to the same columns).
# Each row of the history is copied to every place the area counts in (at least min_pct of it inside), so an area on a border counts in each place, as on the situation
# pages: these are counts of issues, not people, so nothing is shared. Areas in no place are left out. The result is ea_area_history_summary() with the place in `ea_area`.
place_history_summary <- function(h, links, from = NULL, to = NULL, kind = "both", min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  none <- ea_area_history_summary(NULL)
  if (is.null(h) || nrow(h) == 0L || is.null(links) || nrow(links) == 0L) return(none)
  l <- data.table::as.data.table(links)[, .(ea_area_code, place = lrf_name, pct = intersection_pct)]
  l[is.na(pct), pct := 1]
  l <- unique(l[pct >= min_pct, .(ea_area_code, place)])
  x <- data.table::as.data.table(h)
  x <- merge(x[, !"ea_area", with = FALSE], l, by = "ea_area_code", allow.cartesian = TRUE)
  if (nrow(x) == 0L) return(none)
  data.table::setnames(x, "place", "ea_area")
  ea_area_history_summary(x, from, to, kind)
}

# One place's own areas, for the detail table: the history rows of the areas that count in it, summarised per area.
place_history_areas <- function(h, links, place, from = NULL, to = NULL, kind = "both", min_pct = get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)) {
  if (is.null(h) || nrow(h) == 0L || is.null(links) || nrow(links) == 0L) return(area_history_summary(NULL))
  l <- data.table::as.data.table(links); l[is.na(intersection_pct), intersection_pct := 1]
  codes <- place_area_codes(l, place, min_pct)
  x <- area_history_summary(data.table::as.data.table(h)[ea_area_code %in% codes], from, to)
  k <- kind                                                              # not `kind` inside x[...], which would be the column
  if (!identical(k, "both")) x <- x[x$kind == k]
  x
}
