# The draft of the new look (newlook.R): the wording, the figures, the drawings, and the three pages on the demo data.

source(file.path(app_root, "theme.R"), local = FALSE)
consts_nl <- load_app_constants()
for (n in setdiff(ls(consts_nl, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, consts_nl), envir = globalenv())
source(file.path(app_root, "newlook.R"), local = FALSE)

nl_now <- as.POSIXct("2026-10-15 12:00:00", tz = "UTC")
nl_d <- as.Date("2026-10-15") + 0:4

test_that("the headline states the highest risk, where and when, and never calls an unread forecast low", {
  expect_equal(nl_headline(c(2L, 4L, 4L, 1L, 1L), nl_d, "Cumbria", 40, nl_d[1]), "High flood risk in Cumbria from tomorrow")
  expect_equal(nl_headline(c(3L, 1L, 1L, 1L, 1L), nl_d, letters[1:3], 40, nl_d[1]), "Medium flood risk in 3 of 40 forums today")
  expect_equal(nl_headline(c(1L, 1L, 2L, 1L, 1L), nl_d, NULL, NA, nl_d[1]), "Low flood risk on Saturday 17 October")
  expect_equal(nl_headline(rep(1L, 5), nl_d, NULL, 40, nl_d[1]), "Flood risk is Very low for the next five days")
  expect_match(nl_headline(rep(NA_integer_, 5), nl_d), "could not be read")
  expect_match(nl_headline(c(1L, NA, 1L, 1L, 1L), nl_d), "days that could be read")
})

test_that("a place's risk is the highest over its target areas, and is not known when either table was not read", {
  links <- data.frame(ea_area_code = c("a", "b", "c", "c"), lrf_id = c("1", "1", "2", "1"), intersection_pct = c(1, 1, 1, 0.001))
  areas <- data.frame(ea_area_code = c("a", "b", "c"), risk_level = c("Low", "Medium", "High"))
  expect_equal(nl_place_ranks(areas, links, c("1", "2", "3")), c(3L, 4L, 0L))        # the sliver of c in forum 1 does not count
  expect_true(all(is.na(nl_place_ranks(NULL, links, c("1", "2")))))
  expect_true(all(is.na(nl_place_ranks(areas, NULL, c("1", "2")))))
  expect_identical(nl_poly_rank(NULL), NA_integer_)
})

test_that("what is in force reads as a sentence, and an unread feed is not nothing", {
  expect_equal(nl_inforce_sentence(c(1L, 0L, 2L)), "One severe flood warning and two flood alerts are in force.")
  expect_equal(nl_inforce_sentence(c(0L, 1L, 0L)), "One flood warning is in force.")
  expect_equal(nl_inforce_sentence(c(0L, 0L, 0L)), "Nothing is in force.")
  expect_match(nl_inforce_sentence(rep(NA_integer_, 3)), "could not be read")
})

test_that("what changed is newest first, counts warnings by forum, and names what was not read", {
  f <- data.frame(flood_area_id = c("x", "y", "z"), severity_level = c(3L, 3L, 2L), time_severity_changed = nl_now - c(3600, 7200, 400000))
  r <- nl_changes(list(statement_id = 7L, issued_at = "2026-10-15T09:30:00"), "Friday rose.", data.frame(), f, nl_now, forum_of = c(x = "Cumbria", y = "Cumbria"))
  expect_equal(r$rows$text, c("Two flood alerts issued in Cumbria.", "Friday rose.")); expect_length(r$unread, 0L)
  f$severity_level[2] <- 1L; one <- nl_changes(NULL, NULL, data.frame(), f, nl_now, max_rows = 1L)
  expect_equal(one$rows$text, "One severe flood warning issued."); expect_equal(one$more, 1L)                # older than the alert, and still the one shown
  expect_setequal(nl_changes(NULL, NULL, NULL, NULL, nl_now)$unread, c("the statement", "how the forecast moved", "rapid flood guidance", "the warnings in force"))
})

test_that("a statement's moves compare the same date, not the same day number", {
  was <- rbind(c(1L, 3L, 3L, 1L, 1L), c(1L, 1L, 1L, 1L, 1L)); now <- rbind(c(3L, 4L, 1L, 1L, 1L), c(1L, 1L, 1L, 1L, 4L))      # the older one began a day earlier
  expect_equal(nl_moves(now, was, nl_d, nl_d - 1, c("A", "B")), "Friday rose from Medium to High in A.")
  expect_equal(nl_moves(was, was, nl_d, nl_d, c("A", "B")), "No forum's forecast changed."); expect_null(nl_moves(now, NULL, nl_d, nl_d, c("A", "B"))); expect_null(nl_moves(now, was, nl_d, nl_d + 30, c("A", "B")))
})

test_that("the crossing is when the level last rose through the threshold and stayed there", {
  tr <- data.frame(hour = nl_now + 3600 * 0:4, value = c(1.2, 0.8, 1.0, 1.4, 1.6))
  expect_equal(as.numeric(nl_crossed(tr, 1.2)), as.numeric(nl_now + 3600 * 2.5 + 1800))
  expect_true(is.na(nl_crossed(tr, 0.5))); expect_true(is.na(nl_crossed(tr, 2))); expect_true(is.na(nl_crossed(NULL, 1)))
})

test_that("the nearest rain gauge is near, recent and believable, or there is none", {
  r <- data.table(station = c("far", "near", "stale"), lat = c(54, 53.05, 53), long = c(-2, -2, -2), stale = c(FALSE, FALSE, TRUE), mm_24h = c(5, 6, 7), mm_1h = 0, mm_12h = 1, n_bad = 0L, last_bad = FALSE)
  expect_equal(nl_near_rain(r, 53, -2)$station, "near"); expect_null(nl_near_rain(r, 50, -2)); expect_null(nl_near_rain(r, NA, -2)); expect_null(nl_near_rain(NULL, 53, -2))
})

test_that("the timeline shows a warning in force that the history has not caught up with, once", {
  ep <- data.frame(ea_area_code = "a", ea_area_type = "flood_alert", start_time = nl_now - 7200, end_time = as.POSIXct(NA, tz = "UTC"), had_severe = FALSE, stale_open = FALSE)
  f <- data.frame(flood_area_id = c("a", "b"), severity_level = c(3L, 1L), time_raised = nl_now - 3600, time_severity_changed = nl_now - 3600)
  both <- nl_add_live(ep, f)
  expect_equal(sort(both$ea_area_code), c("a", "b"))
  tl <- nl_timeline(both, c(b = "River B"), nl_now - 2 * 86400, nl_now + 5 * 86400, nl_now)
  split <- nl_timeline(both, NULL, nl_now - 2 * 86400, nl_now + 5 * 86400, nl_now, severe_at = c(b = "2026-10-15T11:30:00"))$rows
  expect_equal(split$level[split$code == "b"], c(2L, 1L)); expect_equal(split$x1[1], split$x0[2])
  expect_equal(tl$rows$name, c("River B", "a")); expect_equal(tl$rows$level, c(1L, 3L))
  expect_equal(tl$rows$x1, rep(2 / 7, 2), tolerance = 1e-6)
  expect_equal(nrow(nl_add_live(ep[0, ], f)), 2L)
  expect_null(nl_add_live(NULL, f))
})

test_that("a late gauge's rate uses the time between its readings, and a very late one has none", {
  raw <- function(age) data.frame(target_area = "a", type = "RES", label_prefix = "x", value_in_measure_unit = 2, measure_uri = "m", gauge_station = "G", gauge_river = "River G", gauge_qualifier = "Stage",
                                  last_value = 1.9, last_time = nl_now - age * 3600, value_3h_ago = 1.6)
  expect_equal(nl_gauges(raw(0), nl_now)$rate, 0.1, tolerance = 1e-6)
  expect_equal(nl_gauges(raw(1.5), nl_now)$rate, 0.2, tolerance = 1e-6)
  expect_true(is.na(nl_gauges(raw(2.5), nl_now)$rate))
  expect_equal(nl_silent_gauges(raw(4), nl_now), "G"); expect_length(nl_silent_gauges(raw(1), nl_now), 0L)
  expect_null(nl_gauges(NULL))
})

test_that("the months count what was issued, and an unread history is not twelve noughts", {
  m <- nl_months(data.frame(start_time = c("2026-10-01T00:00:00", "2026-10-02T00:00:00", "2025-11-30T00:00:00", "2025-10-30T00:00:00")), as.Date("2026-10-15"))
  expect_equal(m$n, c(1L, rep(0L, 10), 2L)); expect_null(nl_months(NULL))
})

test_that("the map has one layer for each day and only the chosen one is shown", {
  sq <- function(x) sf::st_polygon(list(cbind(x + c(0, .5, .5, 0, 0), 52 + c(0, 0, .5, .5, 0)))); out <- nl_outline(file.path(app_root, "outline.tsv")); expect_setequal(names(out), c("England", "Scotland", "Wales"))
  p <- sf::st_sf(risk_level = c("High", "Very low"), geometry = sf::st_sfc(sq(-2), sq(-1), crs = 4326)); h <- as.character(nl_map(list(p, NULL, p[0, ], p, p), 4L, outline = out))
  expect_equal(lengths(regmatches(h, gregexpr("class=\"nl-day\"", h))), 5L); expect_equal(lengths(regmatches(h, gregexpr(" hidden>", h))), 4L)
  expect_match(h, "data-day=\"4\">", fixed = TRUE); expect_match(h, "class=\"r-high\"", fixed = TRUE); expect_no_match(h, "r-vlow")       # Very low stays white
  z <- as.character(nl_map(list(p, p, p, p, p), 1L, p[1, ], outline = out)); expect_match(z, "slice"); expect_no_match(z, 'class="nl-map" viewBox="75.0')
  expect_equal(nl_round_demo(p)$risk_level, c("Low", "Medium", "High"))
})

nl_env <- local({
  env <- new.env(parent = globalenv())
  for (n in ls(consts_nl, all.names = TRUE)) assign(n, get(n, consts_nl), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0
  old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", "newlook.R", "app_server.R")) source(f, local = env)
  env$db_query <- function(sql) stop("blocked")
  env
})
nl_txt <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))
nl_start <- function(session, tab) { session$setInputs(refresh_data = 0, main_tabs = tab, statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf"); session$flushReact() }

test_that("the three pages draw on the demo data and agree with each other on what is in force", {
  shiny::testServer(nl_env$server, {
    nl_start(session, "Now")
    now <- nl_txt(output$nl_now_top); expect_match(now, "flood risk"); expect_match(now, "In force at"); if (as_utc(current_statement()$issued_at) <= nl_utc()) expect_match(now, "rose from|fell from|No forum")      # the demo statement is stamped 09:30 today, so before then it has not been issued
    expect_match(nl_txt(output$nl_now_table), "North West"); expect_match(nl_txt(output$nl_now_rivers), "Rivers closest to a warning threshold")
    f <- as.data.table(inforce_rv())[severity_level %in% 1:3]; expect_gt(nrow(f), 0L)
    session$setInputs(main_tabs = "Local", nl_go = "ctyua|nowhere"); expect_match(nl_txt(output$nl_place_top), "Local authority")
    for (k in c("lrf", "ctyua", "const", "ea")) { session$setInputs(nl_go = paste0(k, "|none")); expect_match(nl_txt(output$nl_place_top), "The forecast"); expect_match(output$nl_place_top$html, "nl-map"); expect_match(nl_txt(output$nl_place_who), "Who is exposed"); expect_match(nl_txt(output$nl_place_months), "twelve months") }
    session$setInputs(nl_go = "lrf|none"); expect_no_match(nl_txt(output$nl_place_time), "No alert or warning has been in force")
    session$setInputs(main_tabs = "Rivers and rain"); expect_match(nl_txt(output$nl_gauge), "its threshold"); expect_match(nl_txt(output$nl_gauge_list), "Closest to a threshold"); expect_match(nl_txt(output$nl_gauge), "mm at"); expect_match(output$nl_gauge$html, "nl-rain")
  })
})

test_that("with the feeds down no page says that nothing is in force or that risk is low", {
  e <- nl_env; down <- c("fetch_warnings_in_force", "fetch_threshold_board", "fetch_risk_polygons", "fetch_ea_areas_for_statement", "fetch_episodes_for_areas", "fetch_area_exposure", "fetch_rain_gauges", "fetch_rfg_updates")
  keep <- mget(down, envir = e); on.exit(for (n in down) assign(n, keep[[n]], envir = e))
  for (n in down) assign(n, function(...) stop("down"), envir = e)
  shiny::testServer(e$server, {
    nl_start(session, "Now"); session$flushReact()
    all <- paste(nl_txt(output$nl_now_top), nl_txt(output$nl_now_table), nl_txt(output$nl_now_rivers), nl_txt(output$nl_place_top), nl_txt(output$nl_place_time), nl_txt(output$nl_place_who), nl_txt(output$nl_place_months), nl_txt(output$nl_gauge))
    expect_no_match(all, "Nothing (is )?in force|Very low"); expect_match(all, "Something may be in force"); expect_match(all, "Not available"); expect_match(all, "their state is unknown")
  })
})

test_that("the pages people have today are untouched unless the draft is switched on", {
  expect_false(load_app_constants(list(FGS_NEW_LOOK = ""))$NEW_LOOK); expect_true(load_app_constants(list(FGS_NEW_LOOK = "1"))$NEW_LOOK)
  ui <- paste(readLines(file.path(app_root, "app_ui.R"), warn = FALSE), collapse = "\n")
  for (n in c("new_look_css", "new_look_js", "new_look_header", "new_look_footer", "new_look_tabs")) expect_match(ui, sprintf("if \\(NEW_LOOK\\)[^\n]*%s\\(", n))
})

test_that("the day picker lists earlier statements by month, with their risk, and marks a day that had two", {
  d <- data.frame(statement_id = 1:5, issued_at = c("2026-11-30T10:30:00", "2026-12-01T10:30:00", "2026-12-01T15:00:00", "2026-12-02T10:30:00", "2026-12-03T10:30:00"), worst = c(4L, NA, 2L, 1L, 3L))
  x <- nl_day_choices(d, 5L); expect_named(x, c("Latest", "December 2026", "November 2026")); expect_equal(unname(x$Latest), "now")
  expect_equal(names(x[[2]]), c("Wed 2 Dec, Very low", "Tue 1 Dec at 15:00, Low", "Tue 1 Dec at 10:30, no risk areas")); expect_equal(unlist(x[[3]]), c(`Mon 30 Nov, High` = "1"))
  expect_named(nl_day_choices(NULL), "Latest"); d$areas <- c(3L, 2L, 1L, 1L, 1L); expect_equal(names(nl_day_choices(d, 5L)[[2]])[3], "Tue 1 Dec at 10:30"); d$areas <- NULL; expect_equal(names(nl_day_choices(d[1:2, 1:2])[[2]]), "Tue 1 Dec")
})

test_that("a day gone by is worded in the past, with dates and never today or tomorrow", {
  d <- as.Date("2026-12-04") + 0:4
  expect_equal(nl_headline(c(1L, 3L, 3L, 1L, 1L), d, "North West", 6L, NULL), "Medium flood risk in North West from Saturday 5 December")
  expect_equal(nl_headline(rep(0L, 5), d, today = NULL), "Flood risk was Very low for the five days from Friday 4 December")
  expect_equal(nl_forecast_sentence(c(1L, 3L, 3L, 3L, 1L), d, NULL), "The forecast rose to Medium on Saturday 5 December and stayed there until Monday.")
  expect_equal(nl_forecast_sentence(c(3L, 3L, 1L, 1L, 1L), d, NULL), "The forecast was Medium on Friday 4 December and stayed there on Saturday.")
  expect_equal(nl_inforce_sentence(c(0L, 1L, 0L), TRUE), "One flood warning was in force that day."); expect_equal(nl_inforce_sentence(c(0L, 0L, 0L), TRUE), "Nothing was in force that day.")
  expect_null(nl_inforce_past(NULL))
  p <- nl_inforce_past(data.frame(ea_area_code = c("a", "b", "c"), ea_area_name = "x", ea_area_type = c("flood_warning", "flood_alert", "flood_alert"), start_time = "2026-12-04 08:00:00", had_severe = c(TRUE, FALSE, FALSE), stale_open = c(FALSE, FALSE, TRUE)))
  expect_equal(p$severity_level, c(1L, 3L)); expect_equal(p$issued_level, c(2L, 3L))
})

test_that("a chosen day shows its own statement and warnings, says it is not today, and goes back", {
  shiny::testServer(nl_env$server, {
    nl_start(session, "Now"); expect_no_match(nl_txt(output$nl_then), "looking back"); live <- nl_txt(output$nl_now_top)
    session$setInputs(nl_when = "4809"); now <- nl_txt(output$nl_now_top); day <- Sys.Date() - 3L
    expect_match(now, "Statement 4809"); expect_match(now, "In force at some time on"); expect_match(now, "What changed that day"); expect_no_match(now, "tomorrow|since yesterday")
    expect_match(nl_txt(output$nl_then), "You are looking back at .* not at today\\. .* in force now\\."); expect_match(nl_txt(output$nl_now_table), "In force that day"); expect_no_match(paste(nl_txt(output$nl_now_rivers), collapse = ""), "Rivers")
    f <- nl_inforce_past(nl_env$fetch_in_force_on(day)); n <- length(unique(f$flood_area_id[f$severity_level == 3L])); expect_match(now, sprintf("\\b%d flood alert", n))
    session$setInputs(main_tabs = "Local"); expect_match(nl_txt(output$nl_place_top), "in force that day.*From statement 4809"); expect_match(nl_txt(output$nl_place_time), "What was forecast, and what happened.*Issued, 09:30")
    session$setInputs(main_tabs = "Rivers and rain"); expect_match(nl_txt(output$nl_then), "as they are now")
    session$setInputs(main_tabs = "Now", nl_when = "now"); expect_no_match(nl_txt(output$nl_then), "looking back"); expect_match(nl_txt(output$nl_now_top), "What changed since yesterday")
  })
})

test_that("when a past day's warnings cannot be read the page says so", {
  e <- nl_env; keep <- e$fetch_in_force_on; on.exit(assign("fetch_in_force_on", keep, envir = e)); assign("fetch_in_force_on", function(...) stop("down"), envir = e)
  shiny::testServer(e$server, { nl_start(session, "Now"); session$setInputs(nl_when = "4809"); now <- nl_txt(output$nl_now_top); expect_match(now, "Something may have been in force"); expect_no_match(now, "Nothing (was )?in force") })
})

test_that("a recent day adds the warnings still in force that the history has not caught up with", {
  to <- as.POSIXct("2026-12-23", tz = "UTC"); live <- data.frame(flood_area_id = c("a", "b", "c", "d"), description = "x", severity_level = c(1L, 3L, 3L, 1L), time_raised = c("2026-12-21 10:00:00", "2026-12-22 12:00:00", "2026-12-23 01:00:00", "2026-12-22 09:00:00"),
                                                                 time_severity_changed = c("2026-12-22 08:00:00", "2026-12-22 12:00:00", "2026-12-23 01:00:00", "2026-12-23 02:00:00"))
  h <- nl_inforce_past(data.frame(ea_area_code = "a", ea_area_name = "x", ea_area_type = "flood_warning", start_time = "2026-12-21 10:00:00", had_severe = FALSE, stale_open = FALSE)); x <- nl_past_with_live(h, live, to)
  expect_equal(x$flood_area_id, c("a", "b", "d")); expect_equal(x$severity_level, c(1L, 3L, 2L))      # c came later; d was not yet severe
  expect_null(nl_past_with_live(NULL, live, to)); expect_equal(nl_past_with_live(h, NULL, to), h)
})

test_that("yesterday's counts and its timeline agree on whether anything was in force", {
  shiny::testServer(nl_env$server, {
    nl_start(session, "Local"); session$setInputs(nl_when = "4811")
    for (id in unique(as.character(nl_env$fetch_lrf_links()$lrf_id))) {
      session$setInputs(nl_go = paste0("lrf|", id)); none <- grepl("Nothing was in force that day", nl_txt(output$nl_place_top)); codes <- { l <- as.data.frame(nl_env$fetch_lrf_links()); l$ea_area_code[l$lrf_id == id & l$intersection_pct >= 0.01] }
      f <- as.data.frame(inforce_rv()); expect_equal(none, !any(f$flood_area_id %in% codes & as_utc(f$time_raised) < as.POSIXct(format(Sys.Date()), tz = "UTC")) && NROW({ e <- as.data.frame(nl_env$fetch_in_force_on(Sys.Date() - 1L)); e[e$ea_area_code %in% codes, ] }) == 0L)
    }
  })
})

test_that("times are shown in UTC all year, not moved to the summer clock", {
  s <- as.POSIXct("2026-07-01 12:00:00", tz = "UTC"); expect_equal(format(nl_utc(s), "%H:%M"), "12:00"); expect_equal(format(nl_utc(as.POSIXct("2026-07-01 13:00:00", tz = "Europe/London")), "%H:%M"), "12:00")
  live <- data.frame(flood_area_id = "a", severity_level = 3L, time_severity_changed = "2026-07-01 11:00:00"); x <- nl_changes(NULL, "Same.", FALSE, live, now = nl_utc(s), hours = 1.5)
  expect_equal(format(x$rows$at, "%H:%M"), "11:00")
  shiny::testServer(nl_env$server, { nl_start(session, "Now"); expect_match(nl_txt(output$nl_read_at), "All times UTC") })
})

test_that("only risk in England is drawn, counted and put in the headline", {
  b <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0)))); at <- function(level, ...) sf::st_transform(sf::st_sf(risk_level = level, geometry = sf::st_sfc(..., crs = 27700)), 4326)
  out <- nl_outline(file.path(app_root, "outline.tsv")); land <- nl_land(out); wales <- b(260000, 180000, 310000, 220000); devon <- b(230000, 60000, 290000, 110000); p <- at(c("Medium", "Low"), wales, devon)
  expect_equal(as.numeric(sum(sf::st_area(land))) / 1e6, 130300, tolerance = 0.05); expect_equal(nl_england(p, land)$risk_level, "Low"); expect_null(nl_england(NULL, land)); expect_equal(nrow(nl_england(p, NULL)), 2L)
  expect_equal(nrow(nl_england(at("Medium", b(330000, 200000, 346000, 215000)), land)), 0L)      # Wales, close to the border
  h <- as.character(nl_map(rep(list(p), 5L), 1L, outline = out)); cut <- function(id) sub(sprintf(".*<clipPath id=\"%s-m\">(.*?)</clipPath>.*", id), "\\1", h, perl = TRUE)
  expect_no_match(cut("clip"), substr(out[["Wales"]], 1L, 60L), fixed = TRUE); expect_match(cut("out"), substr(out[["Wales"]], 1L, 60L), fixed = TRUE)      # full colour in England only; the rest of an area is faded
  expect_match(h, "class=\"beyond\" clip-path=\"url(#out-m)", fixed = TRUE); expect_match(h, "class=\"border\"", fixed = TRUE)
  expect_match(sub(".*class=\"near\" d=\"([^\"]*)\".*", "\\1", h), substr(out[["Wales"]], 1L, 60L), fixed = TRUE)
  l <- at("Medium", sf::st_linestring(rbind(c(150000, 20000), c(230000, 40000)))); x <- as.character(nl_map(rep(list(l), 5L), 1L, outline = out)); expect_match(x, "</g><path class=\"l-med\"", fixed = TRUE)      # outside the clip
  e <- nl_env; keep <- e$fetch_risk_polygons; round <- e$nl_round_demo; on.exit({ assign("fetch_risk_polygons", keep, envir = e); assign("nl_round_demo", round, envir = e) }); assign("nl_round_demo", function(g) g, envir = e)
  page <- function(q) { assign("fetch_risk_polygons", function(statement_id, day_index) q, envir = e); shiny::testServer(e$server, { nl_start(session, "Now"); got <<- nl_txt(output$nl_now_top) }); got }; got <- NULL
  e2 <- e$fetch_ea_areas_for_statement; assign("fetch_ea_areas_for_statement", function(statement_id, day_index) { a <- e2(4812, 3); a[, risk_level := "Low"][] }, envir = e); on.exit(assign("fetch_ea_areas_for_statement", e2, envir = e), add = TRUE)
  x <- page(p); expect_match(x, "Low flood risk"); expect_no_match(x, "[a-z] [0-9]+ Medium"); expect_match(x, "also covers Wales, where its risk is higher"); x <- page(at("Medium", devon)); expect_match(x, "[a-z] [0-9]+ Medium"); expect_no_match(x, "Wales")
})

test_that("a place is outlined on its map, close enough to see, with its bearings and a map of where it is", {
  b <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0)))); at <- function(...) sf::st_sf(geometry = sf::st_sfc(..., crs = 27700)); out <- nl_outline(file.path(app_root, "outline.tsv"))
  derby <- sf::st_transform(at(b(432000, 330000, 442000, 338000)), 4326); h <- as.character(nl_map(vector("list", 5L), 1L, derby, outline = out, borders = at(b(420000, 320000, 440000, 340000), b(100000, 20000, 120000, 30000))))
  v <- as.numeric(strsplit(sub(".*?viewBox=\"([^\"]*)\".*", "\\1", h, perl = TRUE), " ")[[1L]]); expect_lt(v[3L], 25); expect_gt(v[3L], 10)
  expect_match(h, "class=\"focus\" d=\"M", fixed = TRUE); expect_match(h, "nl-where", fixed = TRUE); line <- sub(".*class=\"lines\" d=\"([^\"]*)\".*", "\\1", h); expect_match(line, "420.00 -320.00", fixed = TRUE); expect_no_match(line, "100.00 -20.00", fixed = TRUE)
  p <- sf::st_transform(sf::st_sf(risk_level = "High", geometry = sf::st_geometry(at(b(425000, 325000, 450000, 345000)))), 4326); x <- as.character(nl_map(rep(list(p), 5L), 1L, derby, outline = out))
  expect_match(x, "url(#in-m)\"><path class=\"r-high", fixed = TRUE); for (d in regmatches(x, gregexpr("<clipPath.*?</clipPath>", x, perl = TRUE))[[1L]]) expect_length(gregexpr("<path", d)[[1L]], 1L)      # two shapes in one clip cancel out where they overlap
  expect_no_match(as.character(nl_map(vector("list", 5L), 1L, outline = out)), "nl-where|class=\"focus")
  shiny::testServer(nl_env$server, { nl_start(session, "Local")
    for (k in c("lrf", "ctyua", "const", "ea")) { session$setInputs(nl_go = paste0(k, "|none")); expect_match(output$nl_place_top$html, if (k == "ea") "class=\"focus many\" d=\"M" else "class=\"focus\" d=\"M", fixed = TRUE); expect_match(nl_txt(output$nl_place_top), if (k == "ea") "Outlined: its target areas" else "Outlined: ") } })
})

test_that("the finding on deprivation compares those at risk with everyone, and says nothing on small numbers", {
  n <- function(p, h, d) data.table(people = p, people_rs_high_medium = h, imd_decile = d)
  expect_match(nl_imd_finding(n(c(880, 2220), c(600, 640), c(2, 6))), "carry more of the risk: 48% .* against 28% of everyone here")
  expect_match(nl_imd_finding(n(c(500, 500), c(50, 450), c(1, 9))), "carry less"); expect_match(nl_imd_finding(n(c(500, 500), c(210, 200), c(1, 9))), "about evenly")
  expect_match(nl_imd_finding(n(c(500, 500), c(210, 200), c(3, 9))), "^None"); expect_null(nl_imd_finding(n(c(500, 500), c(20, 20), c(1, 9)))); expect_null(nl_imd_finding(NULL))
  expect_equal(nl_score_bins(c(0, 9.99, 10, 89.9, 90, 100, NA)), c(2, 1, 0, 0, 0, 0, 0, 0, 1, 2)); expect_equal(nl_deciles(c(5, 7, 1), c(1, 1, NA)), c(12, rep(0, 9)))
})

test_that("target areas that only touch are not taken as lying over one another", {
  b <- function(x0, x1) sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 1000), c(x0, 1000), c(x0, 0)))); sh <- function(id, ...) sf::st_transform(sf::st_sf(ea_area_code = id, geometry = sf::st_sfc(..., crs = 27700)), 4326)
  s <- sh("A", b(400000, 402000)); expect_equal(nl_overlapping(s, sh(c("touch", "over", "sliver", "inside"), b(402000, 403000), b(390000, 410000), b(401950, 405000), b(400500, 400600))), c("over", "inside")); expect_equal(nl_overlapping(s, NULL), character())
})

test_that("the most serious day is told in the statement's words", {
  d <- data.frame(day = 1:5, rank = c(1, 4, 3, 0, 0), impact = c(NA, "Significant", "Minor", NA, NA), likelihood = c(NA, "High", "Low", NA, NA), sources = c(NA, "River / Surface", "River", NA, NA)); t <- as.Date("2026-12-23") + 0:4
  expect_equal(nl_worst_day(d, t), "The most serious day is Thursday 24 December: high likelihood of significant impacts, from rivers and surface water."); d$rank <- 1; expect_null(nl_worst_day(d, t)); expect_null(nl_worst_day(NULL, t))
})

test_that("the target area page agrees with the feeds, and says what it could not read", {
  shiny::testServer(nl_env$server, {
    nl_start(session, "Target area"); expect_match(nl_txt(output$nl_ta_say), "Search for a flood warning area")
    f <- as.data.frame(inforce_rv()); f <- f[order(f$severity_level), ]; id <- f$flood_area_id[1L]; a <- as.data.frame(nl_env$fetch_area_exposure()); a <- a[a$area_id == id, ]
    session$setInputs(nl_go = paste0("area|", id)); say <- nl_txt(output$nl_ta_say); expect_match(say, id, fixed = TRUE); expect_match(say, "in force"); expect_match(say, "The forecast")
    expect_match(nl_txt(output$nl_ta_message), "Who it concerns.*Local Resilience Forum.*EA area"); expect_match(nl_txt(output$nl_ta_time), "This target area.*Forecast risk"); expect_match(nl_txt(output$nl_ta_gauges), "Its river gauges")
    expect_match(nl_txt(output$nl_ta_who), nl_people(a$people_rs_high_medium), fixed = TRUE); expect_match(nl_txt(output$nl_ta_months), "last twelve months")
    sp <- nl_txt(output$nl_ta_spread); n <- nl_env$fetch_area_neighbourhoods(id); expect_match(sp, sprintf("%.1f", max(n$imd_score)), fixed = TRUE); expect_equal(lengths(regmatches(output$nl_ta_spread$html, gregexpr("nl-hist\"", output$nl_ta_spread$html))), 2L)
    none <- setdiff(nl_env$fetch_area_exposure()$area_id, f$flood_area_id)[1L]; session$setInputs(nl_go = paste0("area|", none)); expect_match(nl_txt(output$nl_ta_say), "Nothing in force"); expect_match(nl_txt(output$nl_ta_message), "there is no message")
    session$setInputs(nl_go = "area|NOSUCH"); expect_match(nl_txt(output$nl_ta_say), "No target area has this code")
  })
})

test_that("the target area page stands without the neighbourhood table, the squares or the boundary", {
  old <- mget(c("fetch_area_neighbourhoods", "fetch_box_squares", "fetch_area_shape", "fetch_area_nafra"), envir = nl_env, inherits = TRUE); on.exit(for (k in names(old)) assign(k, old[[k]], envir = nl_env))
  assign("fetch_area_neighbourhoods", function(area_id) stop("[TABLE_OR_VIEW_NOT_FOUND] The table or view `c`.`s`.`ea_area_neighbourhoods` cannot be found"), envir = nl_env); assign("fetch_box_squares", function(...) NULL, envir = nl_env)
  shiny::testServer(nl_env$server, { nl_start(session, "Target area"); id <- nl_env$fetch_area_exposure()$area_id[1L]; session$setInputs(nl_go = paste0("area|", id)); s <- nl_txt(output$nl_ta_spread); expect_match(s, "once job 35 has been run again"); expect_match(s, "too large to count square by square") })
  assign("fetch_area_shape", function(...) stop("no"), envir = nl_env)
  shiny::testServer(nl_env$server, { nl_start(session, "Target area"); id <- nl_env$fetch_area_exposure()$area_id[1L]; session$setInputs(nl_go = paste0("area|", id)); expect_match(nl_txt(output$nl_ta_key), "boundary could not be read"); expect_match(nl_txt(output$nl_ta_spread), "squares cannot be counted"); expect_match(nl_txt(output$nl_ta_time), "This target area") })
})
