# =============================================================================
# newlook_explore.R -- the Explore page of the new look: one table that takes eight subjects.
#
# Target areas, constituencies, LRFs, local authorities, EA areas, gauges and critical sites each have a few sets of columns (Now, People, History and so on). The page
# filters, sorts, compares up to three rows and downloads what it shows. Critical sites (newlook_sites.R) adds a grid and a map above the table. Warnings and messages
# (newlook_messages.R) is a list by day in its place.
#
# In order: the plain functions that work out the figures (tested on their own), the columns, the page and its styles, then nl_explore_server(), which
# new_look_server() calls.
#
# The rule of newlook.R holds here too: what could not be read is "Not read", never a nought.
# =============================================================================

NL_EXPLORE  <- "Explore"
NL_SUBJECTS <- c("Target areas", "Constituencies", "LRFs", "Local authorities", "EA areas", "Gauges", NL_MESSAGES, NL_SITES)
NL_X_KIND   <- c(Constituencies = "const", LRFs = "lrf", `Local authorities` = "ctyua", `EA areas` = "ea")      # the subjects that are groups of target areas
NL_X_SETS   <- list(`Target areas` = c("Now", "People", "History", "Damage"), Constituencies = c("Now", "People", "History", "MP"), LRFs = c("Now", "People", "History"),
                    `Local authorities` = c("Now", "People", "History"), `EA areas` = c("Now", "People", "History"), Gauges = c("River and tidal", "Rain", "Value"), `Warnings and messages` = NL_M_SETS, `Critical sites` = NL_S_SETS)
NL_X_PAGE   <- 12L
NL_X_TICKS  <- 3L

# ---- The figures -------------------------------------------------------------------------------------------------------------------------

# The highest level in force in each target area: 1 severe, 2 warning, 3 alert, 4 nothing, NA when the warnings were not read.
nl_x_levels <- function(f, codes) {
  if (is.null(f)) return(rep(NA_integer_, length(codes)))
  f <- as.data.frame(f); f <- f[f$severity_level %in% 1:3, , drop = FALSE]; f <- f[order(f$severity_level), , drop = FALSE]
  v <- f$severity_level[match(codes, f$flood_area_id)]; as.integer(ifelse(is.na(v), 4L, v))
}
# How many target areas of each group are at each level. `members` has ea_area_code and lrf_id (the group). NA when the warnings were not read.
nl_x_counts <- function(f, members, ids) {
  lv <- nl_x_levels(f, members$ea_area_code); n <- function(k) if (is.null(f)) rep(NA_integer_, length(ids)) else as.integer(table(factor(members$lrf_id[lv == k], levels = ids)))
  data.frame(severe = n(1L), warnings = n(2L), alerts = n(3L), areas = as.integer(table(factor(members$lrf_id, levels = ids))))
}
# Each target area's last twelve months, this one last, from fetch_area_history() (a row for each target area and day of issue): how many alerts and warnings were
# issued, how many turned severe, the minutes in force (those with an end recorded), the last day of issue, and the count in each month. NULL when not read.
nl_x_history <- function(h, today = Sys.Date()) {
  if (is.null(h)) return(NULL)
  m0 <- as.Date(format(as.Date(today), "%Y-%m-01")); months <- format(rev(seq(m0, by = "-1 month", length.out = 12L)), "%Y-%m"); h <- as.data.frame(h); d <- as.Date(h$issued_date); mon <- match(format(d, "%Y-%m"), months); k <- !is.na(mon); h <- h[k, , drop = FALSE]; d <- d[k]; mon <- mon[k]
  z <- matrix(0, nrow(h), 12L); z[cbind(seq_along(mon), mon)] <- h$n_issued; num <- function(v) ifelse(is.na(v), 0, as.numeric(v))
  m <- cbind(n = num(h$n_issued), severe = num(h$n_severe), minutes = num(h$minutes_timed), z); colnames(m)[4:15] <- months
  if (nrow(h) == 0L) return(list(m = matrix(0, 0L, 15L, dimnames = list(NULL, colnames(m))), last = stats::setNames(as.Date(character()), character()), months = months))
  last <- tapply(as.numeric(d), h$ea_area_code, max); list(m = rowsum(m, h$ea_area_code), last = stats::setNames(as.Date(as.numeric(last), origin = "1970-01-01"), names(last)), months = months)
}
# The same for the rows of a table: `ids` are target areas, or groups when `members` says what lies in each.
nl_x_history_for <- function(h, ids, members = NULL) {
  if (is.null(h)) return(NULL)
  if (is.null(members)) members <- data.frame(ea_area_code = ids, lrf_id = ids, stringsAsFactors = FALSE)
  k <- members$ea_area_code %in% rownames(h$m) & members$lrf_id %in% ids; mm <- members[k, , drop = FALSE]
  out <- matrix(0, length(ids), 15L, dimnames = list(ids, colnames(h$m))); last <- rep(as.Date(NA), length(ids))
  if (nrow(mm) > 0L) { s <- rowsum(h$m[mm$ea_area_code, , drop = FALSE], mm$lrf_id); out[rownames(s), ] <- s; l <- tapply(as.numeric(h$last[mm$ea_area_code]), mm$lrf_id, max); last[match(names(l), ids)] <- as.Date(as.numeric(l), origin = "1970-01-01") }
  list(m = out, last = last)
}
# The people in the flood warning areas of each group, by band. A target area on a border gives each group its share of it, as on the exposure pages. `links` has
# ea_area_code, lrf_id and intersection_pct.
nl_x_people <- function(ex, links, ids) {
  cols <- c("people", "people_rs_high_medium", "people_rs_high", "people_rs_medium", "people_rs_low", "people_rs_very_low", "people_imd_1_2", "sites_rs_high_medium")
  if (is.null(ex)) return(NULL)
  e <- as.data.frame(ex); e <- e[e$kind == "flood_warning", , drop = FALSE]; w <- lrf_exposure_weights(links); w <- w[w$lrf_id %in% ids & w$ea_area_code %in% e$area_id, , drop = FALSE]
  m <- vapply(cols, function(k) { v <- if (k %in% names(e)) suppressWarnings(as.numeric(e[[k]])) else rep(NA_real_, nrow(e)); if (length(v) > 0L && all(is.na(v))) v else ifelse(is.na(v), 0, v) }, numeric(nrow(e))); m <- matrix(m, ncol = length(cols), dimnames = list(e$area_id, cols))
  out <- matrix(0, length(ids), length(cols), dimnames = list(ids, cols)); if (nrow(w) > 0L) { s <- rowsum(m[w$ea_area_code, , drop = FALSE] * w$w, w$lrf_id); out[rownames(s), ] <- s }
  as.data.frame(out)
}
# The forum that holds the most of each group's target areas, for the line under its name and the LRF filter.
nl_x_main <- function(members, forum_of, ids) {
  if (is.null(forum_of)) return(rep(NA_character_, length(ids))); f <- unname(forum_of[members$ea_area_code]); k <- !is.na(f); n <- as.data.frame(table(id = members$lrf_id[k], f = f[k]), stringsAsFactors = FALSE)
  n <- n[order(-n$Freq, n$f), , drop = FALSE]; n$f[match(ids, n$id)]
}
# What the damage behind each gauge is: shared between the gauges of a target area, whole, and for the target areas no other gauge covers.
nl_x_value <- function(links, ex, params) {
  if (is.null(links) || is.null(ex)) return(NULL)
  ea <- econ_area(ex, params); g <- as.data.frame(econ_gauge_value(links, ea, ex)); if (nrow(g) == 0L) return(g)
  l <- unique(as.data.frame(links)[c("area_id", "measure_uri")]); l <- l[!is.na(l$area_id) & !is.na(l$measure_uri) & l$area_id %in% ea$area_id, , drop = FALSE]; one <- l[l$area_id %in% names(which(table(l$area_id) == 1L)), , drop = FALSE]
  s <- tapply(ea$ead_central[match(one$area_id, ea$area_id)], one$measure_uri, sum); g$alone <- as.numeric(s[g$measure_uri]); g$alone[is.na(g$alone)] <- 0; g
}
# Text that a spreadsheet would run as a formula is made plain.
nl_x_plain <- function(v) if (is.character(v)) ifelse(grepl("^[=+@\t\r-]", v), paste0("'", v), v) else v

# ---- The columns -------------------------------------------------------------------------------------------------------------------------

# One column. `sort` is what it orders by, `cell` draws row i, `csv` is what the download holds (a vector, or a data frame for several columns).
nl_col <- function(label, sort, cell, num = TRUE, csv = sort, head = NULL) list(label = label, sort = sort, cell = cell, num = num, csv = csv, head = head)
nl_col_n <- function(label, v) nl_col(label, v, function(i) if (is.na(v[i])) "-" else nl_people(v[i]), csv = round(v))
nl_col_count <- function(label, v) nl_col(label, v, function(i) if (is.na(v[i])) "Not read" else nl_num(v[i]))
nl_col_bar <- function(label, v, text, csv = v) { top <- suppressWarnings(max(v, na.rm = TRUE)); nl_col(label, v, function(i) if (is.na(v[i])) "-" else tags$div(class = "nl-hb", tags$i(style = sprintf("width:%.0fpx", if (top > 0) max(2, 90 * v[i] / top) else 2)), text(v[i])), csv = csv) }
nl_x_chip <- function(l) tags$span(class = paste0("nl-tag", if (!is.na(l) && l < 4L) paste0(" v", l)), if (is.na(l)) "Not read" else c("Severe", "Warning", "Alert", "Nothing in force")[l])
nl_x_strip <- function(r) tags$span(class = "nl-five", lapply(r, function(v) tags$i(class = if (is.na(v)) "na" else NL_RISK_CLASS[v + 1L], title = if (is.na(v)) "Not read" else NL_RISK_WORD[v + 1L], if (is.na(v)) "-" else c("V low", "V low", "Low", "Med", "High")[v + 1L])))
nl_col_forecast <- function(ranks, dates) {
  known <- ifelse(is.na(ranks), -1L, ranks); s <- apply(known, 1L, max) * 100 + rowSums(known); s[rowSums(!is.na(ranks)) == 0L] <- NA; day <- ifelse(is.na(dates), paste("Day", 1:5), format(dates, "%a")); w <- matrix(c(NL_RISK_WORD, NA)[ifelse(is.na(ranks), 6L, ranks + 1L)], ncol = 5L)
  nl_col("Forecast", s, function(i) nl_x_strip(ranks[i, ]), FALSE, stats::setNames(as.data.frame(w, stringsAsFactors = FALSE), ifelse(is.na(dates), paste("Forecast day", 1:5), paste("Forecast", dates))), tags$span(class = "nl-five head", lapply(day, function(d) tags$span(d))))
}
nl_x_bands <- function(d) { b <- as.matrix(d[paste0("people_", FLOOD_BANDS$col)]); b[is.na(b)] <- 0; tot <- as.numeric(d$people); share <- ifelse(tot > 0, (b[, 1L] + b[, 2L]) / tot, NA)
  nl_col("Spread across the bands", share, function(i) if (is.na(tot[i]) || tot[i] <= 0) "-" else tags$span(class = "nl-bands", title = paste(sub("Very Low", "Very low", FLOOD_BANDS$band), nl_num(b[i, ]), collapse = ", "), lapply(1:4, function(k) tags$i(style = sprintf("width:%.1f%%;background:%s", 100 * min(1, b[i, k] / tot[i]), FLOOD_BANDS$fill[k])))), FALSE,
         stats::setNames(as.data.frame(round(b)), paste("People,", sub("Very Low", "Very low", FLOOD_BANDS$band)))) }
nl_x_share <- function(v) nl_col("In the most deprived fifth", v, function(i) if (is.na(v[i])) "-" else sprintf("%.0f%%", 100 * v[i]), csv = round(v, 3))
nl_x_hist_cols <- function(h) {
  n <- if (is.null(h)) NULL else h$m; if (is.null(n)) return(NULL); hrs <- n[, "minutes"] / 60; mon <- n[, 4:15, drop = FALSE]; top <- pmax(1, apply(mon, 1L, max)); mn <- format(as.Date(paste0(colnames(mon), "-01")), "%b")
  list(nl_col("Issued, 12 months", n[, "n"], function(i) nl_num(n[i, "n"])), nl_col("Turned severe", n[, "severe"], function(i) nl_num(n[i, "severe"])),
       nl_col("Time in force", hrs, function(i) if (hrs[i] == 0) "-" else if (hrs[i] < 48) sprintf("%.0f h", hrs[i]) else sprintf("%s days", nl_num(hrs[i] / 24)), csv = round(hrs, 1)),
       nl_col("Month by month", mon[, 12L] + mon[, 11L] / 1000, function(i) tags$span(class = "nl-mon", role = "img", `aria-label` = paste(mn, mon[i, ], collapse = ", "), title = paste(mn, mon[i, ], collapse = ", "), lapply(1:12, function(k) tags$i(style = sprintf("height:%.0f%%", 100 * mon[i, k] / top[i])))), FALSE, as.data.frame(mon), tags$span(class = "nl-ends3", tags$span(mn[1L]), tags$span(mn[12L]))),
       nl_col("Last issued", as.numeric(h$last), function(i) if (is.na(h$last[i])) "-" else nl_day(h$last[i], "%d %b %Y"), csv = format(h$last)))
}

# Which rows to show and in what order: `rows` has id, name, sub, forum and level; `sort` is a column number, or 0 for the name.
nl_x_pick <- function(rows, cols, find = "", forum = "", kind = "", force = "", sort = 1L, down = TRUE, tie = NULL) {
  k <- rep(TRUE, nrow(rows)); f <- tolower(trimws(find)); if (nzchar(f)) k <- k & grepl(f, tolower(paste(rows$name, rows$sub, rows$id)), fixed = TRUE)
  if (nzchar(forum)) k <- k & rows$forum %in% forum; if (nzchar(kind) && "kind" %in% names(rows)) k <- k & rows$kind %in% kind
  if (nzchar(force)) k <- k & !is.na(rows$level) & (if (force == "yes") rows$level < 4L else rows$level == 4L)
  i <- which(k); v <- if (sort == 0L) rank(tolower(rows$name), ties.method = "min") else { s <- cols[[sort]]$sort; if (is.character(s)) rank(tolower(s), ties.method = "min", na.last = "keep") else as.numeric(s) }
  t <- if (is.null(tie)) rep(0, nrow(rows)) else ifelse(is.na(tie), 0, tie); i[order(is.na(v[i]), if (down) -v[i] else v[i], -t[i], tolower(rows$name[i]))]
}

# ---- The page ----------------------------------------------------------------------------------------------------------------------------

nl_explore_tab <- function() shiny::tabPanel(NL_EXPLORE, tags$div(class = "nl nl-x", uiOutput("nl_x_top"), uiOutput("nl_x_tools"), uiOutput("nl_x_above"), uiOutput("nl_x_table"), uiOutput("nl_x_compare", class = "nl-x-strip")))

nl_explore_css <- function() paste0(r"---(
body.nl-explore-on .nl-find { display: none; } .nl.nl-x .nl-tools input::placeholder { color: var(--nl-soft); opacity: 1; }
.nl-x-top { background: var(--nl-deep); color: #FFFFFF; padding: 44px var(--nl-side) 0; } .nl .nl-x-top h1 { font-size: clamp(36px, 3.7vw, 52px); } .nl .nl-x-top p { font-size: 21px; line-height: 1.4; margin: 10px 0 28px; max-width: 40em; }
.nl-subj { display: flex; flex-wrap: wrap; gap: 4px; } .nl-subj button { font: inherit; border: 0; border-radius: 0; background: transparent; color: #FFFFFF; padding: 13px 16px; min-height: 48px; cursor: pointer; } .nl-subj button:hover { background: var(--nl-deep2); } .nl-subj button[aria-pressed="true"] { background: var(--nl-bg); color: var(--nl-ink); font-weight: 700; } .nl-subjsel { display: none; }
.nl-tools { display: flex; flex-wrap: wrap; align-items: end; gap: 14px 22px; padding: 26px var(--nl-side) 14px; } .nl-tools .form-group { margin: 0; width: auto; } .nl-tools .control-label, .nl-x-sort { font-size: 15px; font-weight: 400; color: var(--nl-soft); margin: 0; }
.nl.nl-x :is(.nl-tools input[type="text"], .nl-tools select, .nl-x-sort select) { font-family: inherit; font-size: 16px; width: 200px; height: 44px; min-height: 0; border: 0; border-bottom: 2px solid var(--nl-ink); border-radius: 0; background: var(--nl-bg) !important; color: var(--nl-ink) !important; box-shadow: none; padding: 0 4px; margin: 0; } .nl.nl-x .nl-tools select, .nl-x-sort select { appearance: auto; -webkit-appearance: auto; } .nl.nl-x .nl-tools input[type="text"] { width: 260px; }
.nl.nl-x .nl-csv { margin-left: auto; background: var(--nl-deep); color: #FFFFFF; border: 0; border-radius: 0; font: inherit; font-weight: 600; padding: 11px 18px; min-height: 44px; text-decoration: none; } .nl.nl-x .nl-csv:hover { background: var(--nl-deep2); color: #FFFFFF; } .nl-csv .fa, .nl-csv svg, .nl-csv i { display: none; }
.nl-x-bar { display: flex; flex-wrap: wrap; justify-content: space-between; align-items: center; gap: 12px 20px; padding: 0 var(--nl-side) 8px; } .nl-sets { display: flex; border: 2px solid var(--nl-ink); } .nl-sets button { font: inherit; border: 0; border-radius: 0; background: var(--nl-bg); color: var(--nl-ink); padding: 8px 18px; min-height: 44px; cursor: pointer; } .nl-sets button:hover { background: var(--nl-tint); } .nl-sets button[aria-pressed="true"] { background: var(--nl-deep); color: #FFFFFF; font-weight: 600; } .nl-x-sort { display: none; }
.nl-x-wrap { padding: 0 var(--nl-side) 12px; overflow-x: auto; } .nl-x-main { min-width: 940px; } .nl .nl-x-main :is(th, td) { padding: 10px 14px 10px 0; } .nl .nl-x-main td.n, .nl .nl-x-main th.n { text-align: right; font-variant-numeric: tabular-nums; } .nl .nl-x-main .n + :not(.n) { padding-left: 28px; }
.nl .nl-x-main thead th { vertical-align: top; line-height: 1.3; padding-top: 14px; } .nl-x-main thead button { font: inherit; font-weight: 600; border: 0; background: transparent; color: inherit; padding: 0; min-height: 24px; text-align: inherit; cursor: pointer; } .nl-x-main thead button:hover { text-decoration: underline; } .nl .nl-x-main tbody th { font-weight: 400; min-width: 230px; } .nl-x-main tbody th > :is(a, b) { font-weight: 600; } .nl-x-main small { display: block; font-size: 15px; color: var(--nl-soft); } .nl-x-main tbody tr:hover > * { background: color-mix(in srgb, var(--nl-tint) 55%, transparent); }
.nl-x-main .tk { width: 46px; } .nl-x-main .tk input { width: 22px; height: 22px; margin: 4px; accent-color: #0563C1; cursor: pointer; } .nl-x-main .nl-tag { background: var(--nl-tint); color: var(--nl-ink); white-space: nowrap; } .nl-x-main .nl-tag.v1 { background: #C2202A; color: #FFFFFF; } .nl-x-main .nl-tag.v2 { background: #E8604A; color: #0B2545; } .nl-x-main .nl-tag.v3 { background: #F0902B; color: #0B2545; }
.nl-tag.g0 { background: var(--nl-deep) !important; color: #FFFFFF !important; } [data-theme="dark"] .nl-tag.g0 { background: #2C5C93 !important; } .nl-tag.g1 { background: transparent !important; box-shadow: inset 0 0 0 2px var(--nl-ink); }
.nl-five { display: grid; grid-template-columns: repeat(5, 50px); gap: 2px; } .nl-five i { font-style: normal; font-size: 13px; font-weight: 600; line-height: 32px; text-align: center; color: #0B2545; background: #DCEBDD; } .nl-five i.low { background: #F5D33B; } .nl-five i.med { background: #F0902B; } .nl-five i.high { background: #C2202A; color: #FFFFFF; } .nl-five i.na { background: var(--nl-track); color: var(--nl-soft); } .nl-five.head { margin-top: 6px; text-align: center; font-size: 14px; }
.nl-bands { display: flex; height: 18px; width: 190px; background: #C9D1D9; } .nl-mon { display: flex; align-items: flex-end; gap: 3px; height: 32px; width: 170px; } .nl-mon i { flex: 1; min-height: 2px; background: var(--nl-ink); } .nl-ends3 { display: flex; justify-content: space-between; width: 170px; font-size: 14px; font-weight: 400; }
.nl-hb { display: flex; justify-content: flex-end; align-items: center; gap: 10px; } .nl-hb i { height: 13px; background: #0563C1; flex: none; } .nl-x-main .nl-spark { width: 130px; margin: 0; }
.nl.nl-x .nl-more { font: inherit; font-weight: 600; margin: 8px var(--nl-side) 24px; background: transparent; color: inherit; border: 2px solid var(--nl-ink); border-radius: 0; padding: 10px 20px; min-height: 46px; cursor: pointer; } .nl .nl-x-note { padding: 8px var(--nl-side) 44px; font-size: 15px; color: var(--nl-soft); max-width: 72em; }
.nl-x .nl-x-strip.shiny-html-output { display: block; position: sticky; bottom: 0; z-index: 5; } .nl-x-cmp { background: var(--nl-deep); color: #FFFFFF; padding: 16px var(--nl-side); max-height: 62vh; overflow: auto; } .nl-x-cmp > div { display: flex; justify-content: space-between; align-items: center; gap: 20px; } .nl .nl-x-cmp h2 { font-size: 22px; margin: 0; } .nl-x-cmp button { font: inherit; background: transparent; color: #FFFFFF; border: 2px solid #FFFFFF; border-radius: 0; padding: 8px 16px; min-height: 44px; cursor: pointer; }
.nl .nl-x-cmp :is(th, td) { padding: 8px 14px 8px 0; border-color: #5D7391; font-size: 16px; } .nl .nl-x-cmp tbody th { font-weight: 400; color: #C5D0DE; width: 18%; } .nl-x-cmp .nl-hb { justify-content: flex-start; } .nl-x-cmp .nl-hb i { background: #8DB9E6; } .nl-x-cmp .nl-mon i { background: #FFFFFF; } .nl-x-cmp .nl-spark { display: none; } .nl-x-cmp .nl-tag { padding: 3px 9px; }
.nl-x-cmp .nl-tag.g1 { box-shadow: inset 0 0 0 2px #FFFFFF; color: #FFFFFF; } .nl-x-cmp .nl-tag.g0 { background: #FFFFFF !important; color: #0B2545 !important; }
@media (max-width: 760px) {
  .nl-x-top { padding: 28px 20px 20px; } .nl .nl-x-top p { font-size: 18px; margin-bottom: 16px; } .nl-subj { display: none; } .nl-subjsel { display: block; font-size: 15px; font-weight: 400; color: #D5DEE8; margin: 0; } .nl-subjsel select { display: block; width: 100%; height: 48px; margin-top: 4px; font: inherit; font-size: 17px; font-weight: 600; background: #FFFFFF; color: #0B2545; border: 0; border-radius: 0; padding: 0 10px; }
  .nl-tools { padding: 18px 20px 12px; gap: 12px; } .nl-tools > .form-group { flex: 1 1 140px; } .nl-tools > .form-group:first-child { flex-basis: 100%; } .nl.nl-x :is(.nl-tools input[type="text"], .nl-tools select, .nl-x-sort select) { width: 100% !important; } .nl.nl-x .nl-csv { margin: 0; }
  .nl-x-bar { padding: 0 20px 8px; } .nl-sets { width: 100%; } .nl-sets button { flex: 1; padding: 8px 4px; } .nl-x-sort { display: block; width: 100%; }
  .nl-x-wrap { padding: 0 20px 12px; overflow: visible; } .nl-x-main { min-width: 0; } .nl-x-main, .nl-x-main tbody { display: block; } .nl-x-main thead { display: none; } .nl-x-main tr { display: block; position: relative; border-bottom: 1px solid var(--nl-rule); padding: 12px 0; }
  .nl .nl-x-main :is(td, tbody th) { border: 0; padding: 4px 0 !important; min-width: 0; } .nl .nl-x-main tbody th { display: block; padding-right: 48px !important; } .nl .nl-x-main td:not(.tk) { display: flex; justify-content: space-between; align-items: center; gap: 14px; text-align: right; } .nl-x-main td:not(.tk)::before { content: attr(data-l); color: var(--nl-soft); font-size: 15px; text-align: left; } .nl-x-main td.tk { position: absolute; right: 0; top: 10px; width: auto; }
  .nl-five { grid-template-columns: repeat(5, 40px); } .nl-five i { font-size: 12px; } .nl.nl-x .nl-more { margin-left: 20px; } .nl .nl-x-note { padding: 8px 20px 32px; } .nl-x-cmp { padding: 14px 20px; } .nl .nl-x-cmp :is(th, td) { font-size: 14px; } .nl-x-cmp .nl-five { grid-template-columns: repeat(5, 14px); } .nl-x-cmp .nl-five i { font-size: 0; height: 22px; } .nl .nl-x-cmp :is(th, td) { padding-right: 8px; overflow-wrap: anywhere; } .nl-x-cmp .nl-hb i { display: none; } .nl-x-cmp :is(.nl-mon, .nl-bands) { width: 78px; }
}
)---", nl_messages_css(), nl_issued_css(), nl_sites_css())

# ---- The server --------------------------------------------------------------------------------------------------------------------------

# `nl` holds what new_look_server() already has, as for nl_rapid_server(), with inforce, day_areas, dates, places_of, forum_of, exposure, board, gauges and traces.
nl_explore_server <- function(input, output, session, nl) {
  quiet <- nl$quiet; tbl <- nl$tbl; strip <- nl$strip; app <- nl$app; links <- nl$links; min_pct <- get0("TARGET_AREA_MIN_PCT", ifnotfound = 0.01)
  subj <- reactiveVal("Target areas"); set <- reactiveVal("Now"); ord <- reactiveVal(NULL); shown <- reactiveVal(NL_X_PAGE); ticks <- reactiveVal(character())
  first_way <- function(v, j) j != 0L && j <= length(v$cols) && !is.character(v$cols[[j]]$sort)      # figures start with the largest, words with A
  sync <- function() session$sendCustomMessage("nl_ticks", as.list(ticks()))
  fresh <- function() { ord(NULL); shown(NL_X_PAGE); ticks(character()); sites$reset(); notes$reset(); issued$reset() }
  observeEvent(input$nl_x, { v <- as.character(input$nl_x); what <- sub("\\|.*$", "", v); id <- sub("^[^|]*\\|", "", v)
    if (what == "subj" && id %in% NL_SUBJECTS && id != subj()) { subj(id); set(NL_X_SETS[[id]][1L]); fresh() }
    else if (what == "set" && id %in% NL_X_SETS[[subj()]]) { set(id); fresh() }
    else if (what == "sort") { n <- suppressWarnings(as.integer(id)); if (!is.na(n)) { o <- now_sort(); ord(list(col = n, down = if (identical(o$col, n)) !o$down else first_way(view(), n))); shown(NL_X_PAGE) } }
    else if (what %in% c("cell", "open", "gap") && subj() == NL_SITES) sites$act(what, id)
    else if (what %in% c("day", "one") && subj() == NL_MESSAGES) notes$act(what, id)
    else if (startsWith(what, "f") && subj() == NL_MESSAGES && set() == NL_F_SET) issued$act(what, id)
    else if (what == "more") shown(shown() + NL_X_PAGE)
    else if (what == "clear") { ticks(character()); sync() }
    else if (what == "tick") { t <- ticks(); ticks(if (id %in% t) setdiff(t, id) else if (length(t) < NL_X_TICKS) c(t, id) else t); sync() } })
  shiny::onBookmark(function(state) state$values$nl_x_at <- isolate(c(subj(), set())))
  shiny::onRestored(function(state) { v <- as.character(state$values$nl_x_at); if (length(v) == 2L && v[1L] %in% NL_SUBJECTS && v[2L] %in% NL_X_SETS[[v[1L]]]) { subj(v[1L]); set(v[2L]) } })
  observeEvent(list(input$nl_x_find, input$nl_x_lrf, input$nl_x_kind, input$nl_x_force), shown(NL_X_PAGE), ignoreInit = TRUE)

  find <- debounce(reactive(input$nl_x_find %||% ""), 250)
  open <- reactive(req(identical(input$main_tabs, NL_EXPLORE)))
  past <- reactive(!is.null(nl$then_day()))
  history <- reactive({ app$data_version(); quiet(nl_x_history(tbl(fetch_area_history()), nl$today())) })
  area_ranks <- function(codes) { if (length(codes) == 0L) return(matrix(NA_integer_, 0L, 5L)); l <- data.frame(ea_area_code = codes, lrf_id = codes, intersection_pct = 1); m <- vapply(nl$day_areas(), function(a) nl_place_ranks(a, l, codes), integer(length(codes))); matrix(m, ncol = 5L) }
  members_of <- function(kind) { l <- as.data.frame(links[[kind]]()); l <- l[!is.na(l$lrf_id) & (is.na(l$intersection_pct) | l$intersection_pct >= min_pct), c("ea_area_code", "lrf_id"), drop = FALSE]; l$lrf_id <- as.character(l$lrf_id); l[!duplicated(l), , drop = FALSE] }

  own <- function(s) list(on = reactive({ open(); subj() == s }), set = set, shown = shown, find = find, page = function() shown(NL_X_PAGE), ranks = area_ranks, history = history)
  notes <- nl_messages_server(input, output, session, nl, own(NL_MESSAGES)); issued <- nl_issued_server(input, output, session, nl, own(NL_MESSAGES)); pane <- function() if (set() == NL_F_SET) issued else notes; sites <- nl_sites_server(input, output, session, nl, own(NL_SITES)); listing <- reactive(subj() == NL_MESSAGES)

  # Each builder gives the rows, their columns, a tie breaker, and the line under the table, or `why` when it cannot.
  build_areas <- function(s) {
    ex <- nl$exposure(); if (is.null(ex)) return(list(why = "The target areas could not be read.")); ex <- as.data.frame(ex); f <- nl$inforce(); lv <- nl_x_levels(f, ex$area_id); fo <- nl$forum_of(); fn <- if (is.null(fo)) rep(NA_character_, nrow(ex)) else unname(fo[ex$area_id]); hm <- as.numeric(ex$people_rs_high_medium)
    warn <- ex$kind == "flood_warning"; rows <- data.frame(id = ex$area_id, name = strip(as.character(ex$area_name)), sub = paste0(ifelse(warn, "Warning area", "Alert area"), ifelse(is.na(fn), "", paste(" in", fn))), forum = fn, kind = ex$kind, level = lv, go = paste0("area|", ex$area_id), stringsAsFactors = FALSE)
    rows$once <- ifelse(warn, hm * ifelse(is.na(ex$people_split) | ex$people <= 0, 1, ex$people_split / ex$people), 0)      # people in overlapping warning areas counted once, for the finding
    out <- list(rows = rows, tie = hm)
    out$cols <- switch(s, Now = { g <- as.data.frame(f); at <- if (is.null(f)) as.POSIXct(rep(NA, nrow(ex)), tz = "UTC") else { g <- g[g$severity_level %in% 1:3, , drop = FALSE]; g <- g[order(g$severity_level), , drop = FALSE]; as_utc(g$time_raised)[match(ex$area_id, g$flood_area_id)] }
        list(nl_col("In force", 4L - lv, function(i) nl_x_chip(lv[i]), FALSE, c("Severe", "Warning", "Alert", "Nothing in force")[lv]), nl_col("Since", as.numeric(at), function(i) if (is.na(at[i])) "" else sub(", 0", ", ", format(at[i], "%H:%M, %d %b", tz = "UTC")), csv = format(at, "%Y-%m-%d %H:%M")), nl_col_forecast(area_ranks(ex$area_id), nl$dates()), nl_col_n("At High or Medium risk", hm)) },
      People = list(nl_col_n("People", as.numeric(ex$people)), nl_col_n("At High or Medium risk", hm), nl_x_bands(ex), nl_x_share(as.numeric(ex$share_people_imd_1_2)), nl_col_count("Critical sites", as.numeric(ex$sites)), { v <- as.numeric(ex$risk_score); nl_col("Risk score", v, function(i) if (is.na(v[i])) "-" else tags$div(class = "nl-hb", tags$i(style = sprintf("width:%.0fpx", 0.9 * v[i])), sprintf("%.0f", v[i])), csv = round(v, 1)) }),
      History = nl_x_hist_cols(nl_x_history_for(history(), ex$area_id)),
      Damage = { p <- econ_with_provisional(econ_params(tbl(fetch_econ_assumptions()))); out$note <- econ_basis_text(p); e <- as.data.frame(econ_area(ex, p)); hh <- as.numeric(ex$households_rs_high_medium); if (nrow(e) == 0L || !isTRUE(p$has_prob)) NULL else list(nl_col_bar("Expected each year", e$ead_central, fmt_gbp, round(e$ead_central)), nl_col("Low to high", e$ead_high, function(i) if (is.na(e$ead_low[i])) "-" else paste(fmt_gbp(e$ead_low[i]), "to", fmt_gbp(e$ead_high[i])), csv = data.frame(`Low, pounds` = round(e$ead_low), `High, pounds` = round(e$ead_high), check.names = FALSE)), nl_col_n("Households at High or Medium risk", hh)) })
    if (s == "Now") out$note <- "The forecast is the highest risk over each target area on each day. High or Medium risk is the long-term band for rivers and the sea. Warning and alert areas overlap, so their people should not be added up."
    if (s == "People") out$note <- "From dark to pale the bands are High, Medium, Low and Very low, for rivers and the sea, with grey for no band. This is who lives there, not who will flood."
    out
  }
  build_group <- function(s, subject) {
    kind <- NL_X_KIND[[subject]]; p <- nl$places_of(kind); if (is.null(p)) return(list(why = sprintf("The %s could not be read.", if (subject %in% c("LRFs", "EA areas")) subject else tolower(subject)))); ids <- p$lrf_id; m <- members_of(kind); f <- nl$inforce(); n <- nl_x_counts(f, m, ids); main <- if (kind %in% c("lrf", "ea")) p$name else nl_x_main(m, nl$forum_of(), ids)
    const <- kind == "const"; whole <- if (const) { cx <- tbl(fetch_constituency_exposure()); if (is.null(cx)) NULL else as.data.frame(cx)[match(ids, cx$constituency_code), , drop = FALSE] } else quiet(nl_x_people(nl$exposure(), as.data.frame(links[[kind]]()), ids)); num <- function(k) if (is.null(whole) || !(k %in% names(whole))) rep(NA_real_, length(ids)) else as.numeric(whole[[k]])
    nin <- n$severe + n$warnings + n$alerts; hm <- num("people_rs_high_medium"); where <- if (const) "" else " in its warning areas"
    rows <- data.frame(id = ids, name = p$name, sub = if (kind %in% c("lrf", "ea")) paste(nl_num(n$areas), ifelse(n$areas == 1L, "target area", "target areas")) else ifelse(is.na(main), "", main), forum = if (kind == "ea") NA_character_ else main, level = ifelse(is.na(nin), NA_integer_, ifelse(n$severe > 0L, 1L, ifelse(n$warnings > 0L, 2L, ifelse(n$alerts > 0L, 3L, 4L)))), n = nin, go = paste0(kind, "|", ids), stringsAsFactors = FALSE)
    fc <- function() nl_col_forecast(matrix(vapply(nl$day_areas(), function(a) nl_place_ranks(a, links[[kind]](), ids), integer(length(ids))), ncol = 5L), nl$dates()); risk <- function() nl_col_n(paste0("At High or Medium risk", where), hm); count <- function(l, v, s = v) { o <- nl_col_count(l, v); o$sort <- s; o$csv <- v; o }
    out <- list(rows = rows, tie = hm, sort = if (s == "Now") 3L)      # the most serious first, though Severe is the third column
    out$cols <- switch(s, Now = list(count("Alerts", n$alerts), count("Warnings", n$warnings), count("Severe", n$severe, n$severe * 1e6 + n$warnings * 1e3 + n$alerts), fc(), risk()),
      People = if (is.null(whole)) NULL else Filter(Negate(is.null), list(nl_col_n(paste0("People", where), num("people")), risk(), nl_x_bands(whole), if (const) nl_col_n("Of them, in no warning area", num("people_high_medium_not_in_warning_area")), if (!const) nl_x_share(ifelse(num("people") > 0, num("people_imd_1_2") / num("people"), NA)), nl_col_count("Critical sites at High or Medium risk", round(num("sites_rs_high_medium"))))),
      History = nl_x_hist_cols(nl_x_history_for(history(), ids, m)),
      MP = { l <- tbl(fetch_area_constituency_links()); if (is.null(l)) NULL else { l <- as.data.frame(l); k <- match(ids, l$constituency_id); mp <- as.character(l$mp_name[k]); pa <- as.character(l$mp_party[k]); b <- tbl(fetch_briefing_drafts()); has <- if (is.null(b)) rep(NA, length(ids)) else ids %in% as.character(b$constituency_id)
        text <- function(label, v) nl_col(label, v, function(i) if (is.na(v[i])) "-" else v[i], FALSE); o <- text("MP", mp)
        list(o, text("Party", pa), count("In force", nin), fc(), nl_col("Briefing", as.numeric(has), function(i) if (is.na(has[i])) "Not read" else if (has[i]) tags$a(href = "#", `data-view` = "Constituency situation", "Draft held") else "None held", FALSE, ifelse(is.na(has), "Not read", ifelse(has, "Draft held", "None held")))) } })
    out$note <- switch(s, Now = paste("Counts are target areas that lie in it. One on a border counts in each. The forecast is the highest risk over its target areas on each day.", if (const) "High or Medium risk is the long-term band for rivers and the sea." else "People are those in its flood warning areas, at High or Medium long-term risk from rivers and the sea."),
      People = paste(if (const) "Everyone in the constituency." else "People in its flood warning areas only. A warning area on a border gives each side its share.", "From dark to pale the bands are High, Medium, Low and Very low, for rivers and the sea, with grey for no band. This is who lives there, not who will flood."),
      MP = "Briefings are drafts for the latest statement, and none is sent from here. They open in the record, on Constituency situation.")
    out
  }
  rain_forum <- reactive({ r <- rain(); f <- quiet(fetch_lrf_shapes()); if (is.null(r) || is.null(f)) return(NULL); r <- as.data.frame(r); k <- which(r$placed); out <- rep(NA_character_, nrow(r))
    quiet({ g <- sf::st_transform(sf::st_as_sf(r[k, c("long", "lat")], coords = c("long", "lat"), crs = 4326), 27700); h <- sf::st_intersects(g, sf::st_make_valid(nl_metric(f, 50))); j <- vapply(h, function(v) if (length(v) == 0L) NA_integer_ else v[1L], integer(1)); out[k] <- nl_short_name(f$name)[j] }); out })
  rain <- reactive({ app$data_version(); invalidateLater(300000, session); d <- quiet(rain_prepare(as.data.table(fetch_rain_gauges(RAIN_MAX_READING)))); if (is.null(d) || nrow(d) == 0L) NULL else d })
  build_gauges <- function(s) {
    fo <- nl$forum_of(); ex <- nl$exposure(); area_name <- function(id) { v <- if (is.null(ex)) NA else strip(as.character(ex$area_name[match(id, ex$area_id)])); ifelse(is.na(v), id, v) }; forum <- function(id) if (is.null(fo)) rep(NA_character_, length(id)) else unname(fo[id])
    under <- function(river, f) { v <- paste0(ifelse(is.na(river) | !nzchar(river), "", river), ifelse(is.na(river) | !nzchar(river) | is.na(f), "", ", "), ifelse(is.na(f), "", f)); v }
    label <- function(g, river) { v <- ifelse(is.na(g) | !nzchar(g), ifelse(is.na(river) | !nzchar(river), "Unnamed gauge", river), g); strip(v) }
    if (s == "Rain") {
      r <- rain(); if (is.null(r)) return(list(why = "The rain gauges could not be read.")); r <- as.data.frame(r); f <- rain_forum(); if (is.null(f)) f <- rep(NA_character_, nrow(r)); ok <- !(r$stale %in% TRUE); mm <- function(k) { v <- r[[k]]; v[!ok | rain_suspect(r, k)] <- NA; v }
      lab <- function(v, k) function(i) if (!is.na(v[i])) sprintf("%.1f mm", v[i]) else if (!ok[i]) "Silent" else if (rain_suspect(r[i, ], k)) "Not believable" else "-"; one <- function(l, k) { v <- mm(k); nl_col(l, v, lab(v, k)) }; h24 <- mm("mm_24h"); b <- nl_col_bar("24 hours", h24, function(v) sprintf("%.1f mm", v)); bar <- b$cell; b$cell <- function(i) if (is.na(h24[i])) lab(h24, "mm_24h")(i) else bar(i)
      return(list(rows = data.frame(id = r$measure_uri, name = nl_cap(strip(as.character(r$station))), sub = ifelse(is.na(f), "", f), forum = f, level = 4L, go = NA_character_, h24 = h24, stringsAsFactors = FALSE), sort = 3L, cols = list(one("Last hour", "mm_1h"), one("12 hours", "mm_12h"), b,
        nl_col("Latest reading", as.numeric(r$last_time), function(i) if (is.na(r$last_time[i])) "None" else sub(", 0", ", ", format(r$last_time[i], if (as.Date(r$last_time[i]) == nl$today()) "%H:%M" else "%H:%M, %d %b", tz = "UTC")), csv = format(r$last_time, "%Y-%m-%d %H:%M"))),
        note = "Each total is what the gauge reported. Gauges can report late, so the last hour may be short of its full total. A gauge silent for some hours, or with a reading that cannot be rain, shows no total.")) }
    if (s == "Value") {
      l <- tbl(fetch_gauge_area_links()); p <- econ_with_provisional(econ_params(tbl(fetch_econ_assumptions()))); g <- quiet(nl_x_value(l, ex, p)); if (is.null(g)) return(list(why = "The links from gauges to target areas could not be read.")); if (!isTRUE(p$has_prob)) return(list(why = econ_basis_text(p)))
      first <- as.data.frame(l); first <- first$area_id[match(g$measure_uri, first$measure_uri)]
      return(list(rows = data.frame(id = g$measure_uri, name = label(g$gauge, g$river), sub = under(g$river, forum(first)), forum = forum(first), level = 4L, go = paste0("gauge|", g$measure_uri), stringsAsFactors = FALSE), cols = list(nl_col_bar("Damage behind it, a year", g$split_central, fmt_gbp, round(g$split_central)), nl_col("Where it is the only gauge", g$alone, function(i) if (g$alone[i] == 0) "-" else fmt_gbp(g$alone[i]), csv = round(g$alone)), nl_col("Low to high", g$split_high, function(i) paste(fmt_gbp(g$split_low[i]), "to", fmt_gbp(g$split_high[i])), csv = data.frame(`Low, pounds` = round(g$split_low), `High, pounds` = round(g$split_high), check.names = FALSE)), nl_col_count("Target areas it warns", g$areas), nl_col_n("People in them", g$people)),
        note = paste("Damage in a target area with several gauges is shared between them.", econ_basis_text(p)))) }
    g <- nl$gauges(); raw <- nl$board(); if (is.null(g) || is.null(raw)) return(list(why = "The river levels could not be read, so their state is unknown.")); if (nrow(g) == 0L) return(list(why = "No gauge with a threshold has a recent reading."))
    raw <- unique(as.data.frame(raw)[c("measure_uri", "target_area")]); at <- split(raw$target_area, raw$measure_uri)[g$measure_uri]; f <- app$inforce(); lv <- vapply(at, function(a) if (is.null(f)) NA_integer_ else min(nl_x_levels(f, a)), integer(1)); st <- ifelse(g$headroom <= 0, 0L, ifelse(g$headroom < 0.25 & !is.na(g$rate) & g$rate > 0.01, 1L, 2L)); fn <- forum(g$area_id); lost <- nl_silent_gauges(nl$board())
    list(rows = data.frame(id = g$measure_uri, name = label(g$gauge, g$river), sub = under(g$river, fn), forum = fn, level = lv, state = st, go = paste0("gauge|", g$measure_uri), stringsAsFactors = FALSE), cols = list(
      nl_col("Against its threshold", -g$headroom, function(i) { t <- paste0(nl_headroom_text(g$headroom[i]), if (st[i] == 1L) ", rising"); if (st[i] < 2L) tags$span(class = paste0("nl-tag g", st[i]), t) else t }, FALSE, csv = round(-g$headroom, 2)), nl_col("Level", g$last_value, function(i) sprintf("%.2f m", g$last_value[i]), csv = round(g$last_value, 2)),
      nl_col("Change an hour", g$rate, function(i) if (is.na(g$rate[i])) "Not known" else sprintf("%s%.2f m", if (round(g$rate[i], 2) > 0) "+" else if (round(g$rate[i], 2) < 0) "\u2212" else "", abs(g$rate[i])), csv = round(g$rate, 3)), nl_col("Last 24 hours", NULL, function(i) { t <- nl$traces()[[g$measure_uri[i]]]; if (is.null(t)) "-" else nl_spark(t, g$threshold[i], g$name[i]) }, FALSE, csv = NULL),
      nl_col("Warns", area_name(g$area_id), function(i) tagList(tags$a(href = "#", `data-nl-go` = paste0("area|", g$area_id[i]), area_name(g$area_id[i])), if (length(at[[i]]) > 1L) sprintf(" and %d more", length(at[[i]]) - 1L)), FALSE), nl_col("In force", 4L - lv, function(i) nl_x_chip(lv[i]), FALSE, c("Severe", "Warning", "Alert", "Nothing in force")[lv])),
      note = paste("Gauges with a warning threshold. Above the threshold does not mean that a warning is in force.", if (length(lost) > 0L) sprintf("%s last reported more than three hours ago, so %s not here. The level there is unknown, not safe.", nl_cap(paste(nl_word(length(lost)), nl_plural(length(lost), "gauge"))), if (length(lost) == 1L) "it is" else "they are")))
  }
  view <- reactive({ open(); s <- subj(); k <- set(); if (!(k %in% NL_X_SETS[[s]])) k <- NL_X_SETS[[s]][1L]
    v <- if (s == "Target areas") build_areas(k) else if (s == "Gauges") build_gauges(k) else if (s == NL_SITES) sites$build(k) else build_group(k, s); v$subj <- s; v$set <- k
    if (is.null(v$why) && is.null(v$cols)) v$why <- switch(k, History = "The history of alerts and warnings could not be read.", Damage = "The damage figures could not be worked out.", MP = "The MPs could not be read.", "These figures could not be read.")
    if (k == "History" && is.null(v$why)) v$note <- "Alerts and warnings issued in the last twelve months, this one included. Time in force leaves out any with no end recorded. Where one counts in several places, each shows it."
    v })
  now_sort <- reactive({ o <- ord(); v <- view(); if (is.null(o) || o$col > length(v$cols) || (o$col > 0L && is.null(v$cols[[o$col]]$sort))) { j <- v$sort %||% 1L; o <- list(col = j, down = first_way(v, j)) }; o })
  picked <- reactive({ v <- view(); if (!is.null(v$why)) return(integer()); o <- now_sort(); f <- function(k) input[[k]] %||% ""; if (v$subj == NL_SITES) { i <- nl_x_pick(v$rows, v$cols, sort = o$col, down = o$down, tie = v$tie); return(i[i %in% sites$chosen()]) }
    nl_x_pick(v$rows, v$cols, find(), if (v$subj %in% c("LRFs", "EA areas")) "" else f("nl_x_lrf"), if (v$subj == "Target areas") f("nl_x_kind") else "", if (v$subj == "Gauges") "" else f("nl_x_force"), o$col, o$down, v$tie) })

  # One sentence on what the rows in view say, which follows the filters.
  finding <- reactive({
    if (listing()) return(pane()$finding()); v <- view(); if (!is.null(v$why)) return(v$why); if (v$subj == NL_SITES) return(sites$finding()); r <- v$rows[picked(), , drop = FALSE]; if (nrow(r) == 0L) return("Nothing matches these filters."); had <- if (past()) "had" else "have"
    if (v$subj == "Gauges") { if (v$set == "Rain") { if (all(is.na(r$h24))) return("No gauge here has a total to show."); i <- which.max(r$h24); return(sprintf("%s caught the most in 24 hours: %.0f mm.", r$name[i], r$h24[i])) }
      if (v$set == "Value") return(sprintf("%s has the most expected damage behind it, of %s gauges with a link to a target area.", r$name[which.max(v$cols[[1L]]$sort[picked()])], nl_num(nrow(r))))
      a <- sum(r$state == 0L); b <- sum(r$state == 1L); return(sprintf("%s above %s warning threshold%s.", nl_cap(paste(if (a == 0L) "no" else nl_word(a), nl_plural(max(a, 1L), "gauge is", "gauges are"))), if (a > 1L) "their" else "its", if (b == 0L) "" else sprintf(", and %s %s close and rising", nl_word(b), if (b == 1L) "is" else "are"))) }
    if (anyNA(r$level)) return(if (past()) "The warnings in force that day could not be read. Something may have been in force." else "The warnings in force could not be read. Something may be in force.")
    k <- sum(r$level < 4L); one <- c(`Target areas` = "target areas", Constituencies = "constituencies", LRFs = "LRFs", `Local authorities` = "local authorities", `EA areas` = "EA areas")[[v$subj]]
    head <- if (k == 0L) sprintf("None of %s %s %s anything in force.", nl_num(nrow(r)), one, if (past()) "had" else "has") else sprintf("%s of %s %s %s something in force%s.", nl_num(k), nl_num(nrow(r)), one, if (k == 1L) (if (past()) "had" else "has") else had, if (v$subj == "Target areas" && any(r$level == 1L)) { s <- sum(r$level == 1L); if (k == 1L) ", and it is severe" else sprintf(", %s of them severe", nl_word(s)) } else "")
    more <- if (v$subj == "Target areas") { w <- r$kind == "flood_warning"; if (!any(w)) "" else sprintf(" %s people in the flood warning areas live at High or Medium risk from rivers and the sea.", nl_people(sum(r$once[w], na.rm = TRUE))) } else if (k == 0L) "" else { t <- which(r$n == max(r$n)); if (length(t) > 3L) "" else if (length(t) > 1L) sprintf(" The most is %s each, in %s.", nl_word(max(r$n)), nl_list(r$name[t])) else sprintf(" %s has the most, with %s.", r$name[t], nl_word(max(r$n))) }
    paste0(head, more)
  })

  output$nl_x_top <- renderUI({ s <- subj(); tags$section(class = "nl-x-top", tags$h1(s), tags$p(`aria-live` = "polite", textOutput("nl_x_find_say", inline = TRUE)),
    tags$div(class = "nl-subj", role = "group", `aria-label` = "Explore", lapply(NL_SUBJECTS, function(k) tags$button(type = "button", `data-nl-x` = paste0("subj|", k), `aria-pressed` = if (k == s) "true" else "false", k))),
    tags$label(class = "nl-subjsel", "Explore", tags$select(`data-nl-xs` = "subj", lapply(NL_SUBJECTS, function(k) tags$option(value = k, selected = if (k == s) NA, k))))) })
  output$nl_x_find_say <- renderText(finding())
  output$nl_x_above <- renderUI(if (subj() == NL_SITES) nl_sites_above())
  output$nl_x_tools <- renderUI({
    s <- subj(); if (s == NL_MESSAGES && set() == NL_F_SET) { open(); return(issued$tools()) }; fo <- nl$forum_of(); names <- if (is.null(fo)) character() else sort(unique(unname(fo))); pick <- function(id, label, choices) selectInput(id, label, choices, selectize = FALSE, width = "auto")
    tags$div(class = "nl-tools", textInput("nl_x_find", "Find", "", width = "auto", placeholder = if (s == "Gauges") "Gauge or river" else if (s == "Target areas") "Name or code" else if (s == NL_MESSAGES) "Target area or wording" else if (s == NL_SITES) "Site" else "Name"), if (!(s %in% c("LRFs", "EA areas"))) pick("nl_x_lrf", "LRF", c(`All of England` = "", stats::setNames(nm = names))),
      if (s == "Target areas") pick("nl_x_kind", "Kind", c(`Warning and alert` = "", `Warning areas` = "flood_warning", `Alert areas` = "flood_alert")), if (!(s %in% c("Gauges", NL_MESSAGES, NL_SITES))) pick("nl_x_force", "In force", c(Any = "", `In force` = "yes", `Nothing in force` = "no")),
      if (s == NL_SITES) list(pick("nl_x_show", "Show", NL_S_SHOW), pick("nl_x_type", "Type", c(`Any type` = ""))),
      if (s == NL_MESSAGES) list(pick("nl_x_level", "Level", c(`Any level` = "", Alert = 3, Warning = 2, Severe = 1, `No longer in force` = 4)), pick("nl_x_change", "Change", c(`Any change` = "", `Level changed` = "level", `Wording only` = "wording")), pick("nl_x_period", "Period", c(`Last 14 days` = 14, `Last 30 days` = 30, `Last 12 months` = 365))), downloadLink("nl_x_csv", "Download CSV", class = "nl-csv"))
  })
  cell <- function(co, i) tags$td(class = if (co$num) "n", `data-l` = co$label, co$cell(i))
  output$nl_x_table <- renderUI({
    if (listing()) { open(); return(tags$div(class = "nl-m", pane()$ui())) }
    v <- view(); s <- v$subj; o <- now_sort(); arrow <- if (o$down) " \u2193" else " \u2191"; now_word <- function(k) if (k == "Now" && past()) "That day" else k
    sets <- tags$div(class = "nl-sets", role = "group", `aria-label` = "Columns", lapply(NL_X_SETS[[s]], function(k) tags$button(type = "button", `data-nl-x` = paste0("set|", k), `aria-pressed` = if (k == v$set) "true" else "false", now_word(k))))
    if (!is.null(v$why)) return(tagList(tags$div(class = "nl-x-bar", sets), tags$p(class = "nl-x-note", v$why)))
    i <- picked(); n <- length(i); k <- utils::head(i, shown()); if (!is.null(v$open)) { q <- match(v$open, v$rows$id); if (q %in% i && !(q %in% k)) k <- c(q, k) }; on <- isolate(ticks()); r <- v$rows
    th <- function(label, j, co = NULL) tags$th(scope = "col", class = if (isTRUE(co$num)) "n", `aria-sort` = if (o$col == j) (if (o$down) "descending" else "ascending"), if (j > 0L && is.null(co$sort)) label else tags$button(type = "button", `data-nl-x` = paste0("sort|", j), label, if (o$col == j) arrow), co$head)
    tagList(tags$div(class = "nl-x-bar", sets, tags$span(class = "nl-soft", sprintf("%s shown%s. Tick two or three to compare.", nl_num(length(k)), if (n > length(k)) paste(" of", nl_num(n)) else ""), if (s == NL_SITES && !is.null(sites$cell())) tagList(" ", tags$button(type = "button", class = "nl-link", `data-nl-x` = "cell|", "Show every kind"))),
        tags$label(class = "nl-x-sort", "Sort by", tags$select(`data-nl-xs` = "sort", lapply(c(0L, which(vapply(v$cols, function(co) !is.null(co$sort), logical(1)))), function(j) tags$option(value = j, selected = if (o$col == j) NA, if (j == 0L) "Name" else v$cols[[j]]$label))))),
      if (n == 0L) tags$p(class = "nl-x-note", "Nothing matches these filters.") else tags$div(class = "nl-x-wrap", tags$table(class = "nl-x-main", tags$thead(tags$tr(tags$th(class = "tk", tags$span(class = "nl-sr", "Compare")), th("Name", 0L), lapply(seq_along(v$cols), function(j) th(v$cols[[j]]$label, j, v$cols[[j]])))),
        tags$tbody(lapply(k, function(q) tagList(tags$tr(tags$td(class = "tk", tags$input(type = "checkbox", `data-nl-x` = paste0("tick|", r$id[q]), checked = if (r$id[q] %in% on) NA, `aria-label` = paste("Compare", r$name[q]))), tags$th(scope = "row", if (s == NL_SITES) tags$button(type = "button", class = "nl-link", `data-nl-x` = paste0("open|", r$id[q]), `aria-expanded` = if (identical(v$open, r$id[q])) "true" else "false", r$name[q]) else if (is.na(r$go[q])) tags$b(r$name[q]) else tags$a(href = "#", `data-nl-go` = r$go[q], r$name[q]), tags$small(r$sub[q])), lapply(v$cols, cell, i = q)), if (s == NL_SITES && identical(v$open, r$id[q])) tags$tr(class = "site", tags$td(colspan = length(v$cols) + 2L, sites$panel(q)))))))),
      if (n > length(k)) tags$button(type = "button", class = "nl-more", `data-nl-x` = "more|", sprintf("Show %d more of %s", min(NL_X_PAGE, n - length(k)), nl_num(n))), tags$p(class = "nl-x-note", v$note))
  })
  output$nl_x_compare <- renderUI({
    t <- ticks(); if (length(t) == 0L || listing()) return(NULL); v <- view(); if (!is.null(v$why)) return(NULL); q <- match(t, v$rows$id); q <- q[!is.na(q)]; if (length(q) == 0L) return(NULL)
    tags$section(class = "nl-x-cmp", `aria-label` = "Compare", tags$div(tags$h2(if (length(q) == 1L) sprintf("%s. Tick another to compare.", v$rows$name[q]) else "Compare"), tags$button(type = "button", `data-nl-x` = "clear|", "Clear")),
      if (length(q) > 1L) tags$table(tags$thead(tags$tr(tags$th(tags$span(class = "nl-sr", "Figure")), lapply(q, function(i) tags$th(scope = "col", v$rows$name[i])))), tags$tbody(lapply(Filter(function(co) !is.null(co$sort), v$cols), function(co) tags$tr(tags$th(scope = "row", co$label), lapply(q, function(i) tags$td(co$cell(i))))))))
  })
  table_csv <- function() { if (listing()) { d <- pane()$csv(); return(as.data.frame(lapply(d, nl_x_plain), check.names = FALSE, stringsAsFactors = FALSE)) }; v <- view(); i <- picked(); if (!is.null(v$why)) return(data.frame(Note = v$why)); r <- v$rows; out <- list(Name = r$name[i], Code = r$id[i], Detail = r$sub[i])
    for (co in v$cols) if (is.data.frame(co$csv)) for (n in names(co$csv)) out[[n]] <- co$csv[[n]][i] else if (!is.null(co$csv)) out[[co$label]] <- unname(co$csv)[i]
    as.data.frame(lapply(out, nl_x_plain), check.names = FALSE, stringsAsFactors = FALSE) }
  output$nl_x_csv <- downloadHandler(filename = function() sprintf("%s_%s_%s.csv", gsub(" ", "_", tolower(subj())), gsub(" ", "_", tolower(set())), format(nl_utc(), "%Y%m%d_%H%M", tz = "UTC")), content = function(file) data.table::fwrite(table_csv(), file, bom = TRUE))
  list(csv = table_csv, picked = picked, view = view)
}
