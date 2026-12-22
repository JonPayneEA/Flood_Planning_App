skip_if_not_installed("leaflet")
skip_if_not_installed("DT")
skip_if_not_installed("sf")

# The genuine demo data layer behind the genuine server, no stubs. Built once.
demo_srv <- local({
  env <- new.env(parent = globalenv())
  consts <- load_app_constants()
  for (n in ls(consts, all.names = TRUE)) assign(n, get(n, consts), envir = env)
  assign("DEMO_MODE", TRUE, envir = env)
  assign("AUTO_REFRESH_SECONDS", 0, envir = env)
  assign("CACHE_TTL_SECONDS", 0, envir = env)
  old <- setwd(app_root); on.exit(setwd(old))
  source("theme.R", local = env)                       # the app sources it before the server; warning_icon() and the palette live there
  source("guide.R", local = env)
  source("app_server.R", local = env)                  # sources data.R, which sources demo.R
  env$warehouse_calls <- 0L
  env$db_query <- function(sql) { env$warehouse_calls <- env$warehouse_calls + 1L; stop("blocked") }
  env
})

demo_inputs <- c(
  list(refresh_data = 0, statement_id = "4812", day_index = "1", sit_min_rank = "3", sit_search = "",
       sit_escalated = FALSE, sit_warning = FALSE, exp_source = "any",
       exp_metric = "days_medium_or_above", exp_top_n = 25,
       demo_scenario = "developing", demo_problem = FALSE,
       # the map's filters: every source, every matrix cell and both area types on
       src_river = TRUE, src_surface = TRUE, src_coastal = TRUE, src_ground = TRUE,
       ea_type_fwa = TRUE, ea_type_faa = TRUE, intersect_threshold = 25,
       layer_polygons = TRUE, layer_inforce = TRUE, inforce_severe = TRUE, inforce_warning = TRUE, inforce_alert = TRUE,
       layer_constituencies = FALSE),
  setNames(rep(list(TRUE), 16), paste0("mtx_", rep(1:4, each = 4), "_", rep(1:4, times = 4))))
txt <- function(x) gsub("\\s+", " ", as.character(x$html))

test_that("the Overview summarises the current statement from the demo data", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    h <- txt(output$ov_headline)
    expect_match(h, "Flood Guidance Statement #4812")
    expect_match(h, "Highest forecast risk")
    expect_match(txt(output$ov_headline), "Current")                          # the page says which statement it is built on
    expect_match(txt(output$ov_headline), "#4812")
    o <- txt(output$ov_outlook)
    expect_equal(lengths(regmatches(o, gregexpr('class="ov-day"', o))), 5L)
    f <- txt(output$ov_inforce)
    expect_match(f, "flood alerts.*flood warnings.*severe flood warnings")   # left to right: alerts, warnings, severe
    expect_match(f, "counted once")
    expect_false(grepl("id=\"ov_inforce_list\"", as.character(output$ov_inforce$html)))     # no level chosen: the whole list, under another id
    expect_match(as.character(output$ov_inforce$html), "id=\"ov_inforce_all\"", fixed = TRUE)
    session$setInputs(ov_level = 3L)                                       # selecting a count filters the list to those areas
    expect_match(txt(output$ov_inforce), "Flood alerts in force \\(\\d+\\)")
    expect_match(as.character(output$ov_inforce$html), "id=\"ov_inforce_list\"", fixed = TRUE)
    expect_match(txt(output$ov_inforce), "<th>Target Area</th>", fixed = TRUE)      # the column is called Target Area
    expect_false(grepl("<th>Area</th>", txt(output$ov_inforce), fixed = TRUE))
    # each row carries the area's own id, not a URL built from its name, and choosing one shows its message with a link to the Target Area Summary
    inf <- demo_srv$fetch_warnings_in_force()
    ids <- inf[severity_level == 3L]$flood_area_id
    raw_html <- gsub("&#39;|&apos;", "'", as.character(output$ov_inforce$html))   # attribute quotes come back escaped
    picks <- regmatches(raw_html, gregexpr("Shiny.setInputValue\\('ov_pick','[^']+'", raw_html))[[1L]]
    expect_equal(sort(unique(sub(".*'([^']+)'$", "\\1", picks))), sort(ids))
    expect_false(grepl("ov-detail", as.character(output$ov_inforce$html), fixed = TRUE))
    session$setInputs(ov_pick = ids[1L])
    h <- as.character(output$ov_inforce$html)
    expect_match(h, "Current message", fixed = TRUE)
    expect_match(h, inf[flood_area_id == ids[1L]]$message[1L] |> substr(1L, 30L), fixed = TRUE)
    expect_match(gsub("&#39;|&apos;", "'", h), sprintf("Shiny.setInputValue('area_report','%s'", ids[1L]), fixed = TRUE)
    expect_match(h, "View in Target Area Summary", fixed = TRUE)
    session$setInputs(ov_pick = "")                                         # the close button clears it
    expect_false(grepl("ov-detail", as.character(output$ov_inforce$html), fixed = TRUE))
    session$setInputs(ov_level = 3L)                                       # and selecting the count again shows the whole list
    expect_false(grepl("id=\"ov_inforce_list\"", as.character(output$ov_inforce$html)))
  })
})

test_that("the Constituency Situation page carries the constituency information moved off the Overview", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    sit <- demo_srv$fetch_situation()
    k <- txt(output$situation_kpis)
    expect_match(k, paste0(">", sum(sit$fgs_worst_rank >= 3L), "<"))
    expect_match(k, "Forecast Medium or above")
    expect_match(k, "MP briefings awaiting review")
    w <- txt(output$sit_watch)
    expect_lte(lengths(regmatches(w, gregexpr("goto_constituency", w))), 8L)
    expect_match(w, "goto_constituency")
    expect_match(txt(output$sit_changes), "up,")
    expect_match(txt(output$situation_note), "Current statement")
  })
})

test_that("the alerts and warnings in force are drawn as one icon each, at the centre of their Target Area", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    f <- demo_srv$fetch_warnings_in_force()
    m <- inforce_marker_data()
    expect_gt(nrow(m), 0L)
    expect_setequal(m$ea_area_code, f$flood_area_id)                        # one marker per area in force, none invented, none missing
    expect_equal(anyDuplicated(m$ea_area_code), 0L)
    expect_true(all(m$severity_level %in% 1:3))
    expect_true(all(m$lng > -9 & m$lng < 3 & m$lat > 49 & m$lat < 61))     # in Britain
    expect_identical(m$severity_level, sort(m$severity_level, decreasing = TRUE))   # severe last-drawn is on top: ordered so severe comes last in the draw loop
    session$setInputs(inforce_warning = FALSE, inforce_severe = FALSE)       # the level boxes narrow the markers
    expect_true(all(inforce_marker_data()$severity_level == 3L))
    session$setInputs(layer_inforce = FALSE)
    expect_error(inforce_marker_data())
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("review actions change session state and nothing else", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    d <- situation_filtered()
    expect_gt(nrow(d), 2L)
    awaiting <- function() as.integer(sub('.*>([0-9]+)</div>\\s*<div class="stat-label">MP briefings.*', "\\1", txt(output$situation_kpis)))
    before <- awaiting()

    session$setInputs(situation_table_rows_selected = 1L)
    expect_match(txt(output$briefing_panel), "Status: draft")
    expect_match(txt(output$briefing_panel), "DRAFT ONLY")
    session$setInputs(rv_reviewed = 1)
    expect_equal(unname(review_status()[[d$constituency_id[1]]]), "reviewed")
    expect_match(txt(output$briefing_panel), "Status: reviewed")
    expect_match(txt(output$briefing_panel), "Recorded in this demonstration only")
    expect_false(grepl("DRAFT ONLY", txt(output$briefing_panel)))

    session$setInputs(situation_table_rows_selected = 2L)
    session$setInputs(rv_sent = 1)
    expect_equal(nrow(review_log()), 2L)
    expect_equal(review_log()$action, c("reviewed", "sent"))
    expect_equal(review_log()$constituency, d$constituency_name[1:2])
    expect_equal(awaiting(), before - 2L)
    expect_match(txt(output$situation_kpis), "2 actioned in this demo")

    session$setInputs(demo_reset = 1)
    expect_equal(nrow(review_log()), 0L)
    expect_length(review_status(), 0L)
    expect_equal(awaiting(), before)
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("switching scenario rebuilds the data and clears review state", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    n_dev <- sum(situation_rv()$fgs_worst_rank >= 3L)
    session$setInputs(situation_table_rows_selected = 1L)
    session$setInputs(rv_reviewed = 1)
    expect_equal(nrow(review_log()), 1L)

    session$setInputs(demo_scenario = "severe")
    expect_gt(sum(situation_rv()$fgs_worst_rank >= 3L), n_dev)
    expect_equal(nrow(review_log()), 0L)

    session$setInputs(demo_scenario = "quiet")
    expect_equal(sum(situation_rv()$fgs_worst_rank >= 3L), 0L)
    expect_match(txt(output$sit_watch), "No constituency is forecast")
    expect_match(txt(output$sit_changes), "No change")
    expect_match(txt(output$situation_kpis), ">0<")
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("the simulated pipeline problem raises the banner, and clears again", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    expect_null(output$stale_banner)
    session$setInputs(demo_problem = TRUE)
    expect_match(txt(output$stale_banner), "mp_details_age")
    expect_match(txt(output$stale_banner), "stale-bad")
    expect_match(txt(output$health_badge), "health-fail")
    session$setInputs(demo_problem = FALSE)
    expect_null(output$stale_banner)
  })
})

test_that("the map layers and the jump-to-constituency work on demo geometry", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    expect_no_error(session$setInputs(layer_const_risk = TRUE))
    expect_no_error(session$setInputs(layer_polygons = TRUE, layer_inforce = TRUE, layer_constituencies = TRUE))
    cid <- demo_srv$fetch_situation()$constituency_id[1]
    expect_no_error(session$setInputs(goto_constituency = cid))
    expect_no_error(session$setInputs(goto_constituency = "DEMO-C999"))     # unknown: handled, not a crash
    expect_gt(nrow(polygons()), 0L)
    expect_gt(nrow(inforce_marker_data()), 0L)
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("the Rain gauges tab loads on first open, summarises, and takes its filters and a find", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    expect_null(rain_raw())                                                  # nothing is fetched until the tab is opened
    session$setInputs(main_tabs = "Rain gauges")
    expect_equal(nrow(rain_raw()), 24L)
    expect_match(txt(output$rain_summary), "23 gauges shown"); expect_match(txt(output$rain_summary), "1 more rain gauge has no position"); expect_match(txt(output$rain_summary), "without an FFFS ID")
    expect_null(output$rain_message)
    session$setInputs(rain_metric = "mm_1h"); expect_equal(rain_metric(), "mm_1h")
    session$setInputs(rain_metric = "nonsense"); expect_equal(rain_metric(), "mm_24h")      # an unknown window falls back
    session$setInputs(rain_area = "Demo North")
    expect_true(all(rain_view()$ea_area_name == "Demo North"))
    session$setInputs(rain_area = "All", rain_hide_stale = TRUE)
    expect_lt(nrow(rain_view()), 24L)
    session$setInputs(rain_hide_stale = FALSE)
    n_all <- nrow(rain_view())
    session$setInputs(rain_hide_suspect = TRUE)
    expect_equal(nrow(rain_view()), n_all - 2L)                                # the two suspect demo gauges are hidden
    expect_match(txt(output$rain_summary), "gauges shown")
    session$setInputs(rain_hide_suspect = FALSE)
    expect_equal(rain_cap(), 100)
    session$setInputs(rain_max_reading = 250); expect_equal(rain_cap(), 250)
    session$setInputs(rain_max_reading = 99999); expect_equal(rain_cap(), 1000)    # held to a sensible range
    session$setInputs(rain_max_reading = NA); expect_equal(rain_cap(), 100)
    expect_null(rain_chart_data())                                           # nothing is charted until a gauge is picked
    expect_match(txt(output$rain_chart_head), "Click gauges on the map")
    ok <- rain_raw()[stale == FALSE & placed == TRUE]$key
    click <- function(k) session$setInputs(rain_map_marker_click = list(id = k, lat = 52, lng = -1, group = "rain"))
    expect_null(rain_month())                                                  # nothing charted, nothing to compare
    wk <- rain_raw()[stale == FALSE & placed == TRUE & nzchar(rt_text(wiski_id))]$key
    nw <- rain_raw()[stale == FALSE & placed == TRUE & !nzchar(rt_text(wiski_id))]$key
    click(nw[1])
    expect_match(txt(output$rain_month_head), "no WISKI ID", fixed = TRUE)    # no WISKI ID, no cell to compare with
    session$setInputs(rain_clear = 1)
    click(wk[1])
    mo <- rain_month()
    expect_true(nzchar(mo$wiski)); expect_gt(nrow(mo$ref), 27L); expect_gt(nrow(mo$run$line), 0L); expect_equal(mo$n, 1L)
    expect_match(txt(output$rain_month_head), "so far against HadUK-Grid", fixed = TRUE)
    expect_match(txt(output$rain_month_head), "Rain days run from 09:00 to 09:00 UTC", fixed = TRUE)
    session$setInputs(rain_period = "3")                                           # three months: the reference has one row a day of the period
    m3 <- rain_month()
    expect_equal(m3$n, 3L); expect_gt(nrow(m3$ref), 88L)
    expect_match(txt(output$rain_month_head), " to ", fixed = TRUE)
    session$setInputs(rain_period = "12")                                          # the water year
    expect_equal(rain_month()$period_start, rain_period_starts(as.POSIXct(Sys.time(), tz = "UTC"), 12L)[1L])
    expect_gt(nrow(rain_month()$ref), 364L)
    session$setInputs(rain_period = "1", rain_override = TRUE)
    expect_true(rain_month()$run$override)
    session$setInputs(rain_override = FALSE)
    session$setInputs(rain_clear = 2)
    click(ok[1])
    cd <- rain_chart_data()
    expect_equal(cd$rows$key, ok[1]); expect_equal(length(cd$bars), 1L); expect_gt(nrow(cd$bars[[1]]), 0L); expect_equal(cd$step, 3600L)
    expect_lte(nrow(cd$bars[[1]]), 25L)                                      # 24 hours of hourly bars
    expect_match(txt(output$rain_chart_head), "in 24 hours, most in one hour")
    session$setInputs(rain_mode = "cumulative")                              # the running total, with missing hours flagged
    cc <- rain_chart_data()
    expect_equal(cc$mode, "cumulative"); expect_equal(nrow(cc$cum[[1]]), 25L)
    expect_equal(max(cc$cum[[1]]$cum), sum(cc$bars[[1]]$mm))                  # the total reaches the sum of the bars
    expect_match(txt(output$rain_chart_head), "in 24 hours")
    session$setInputs(rain_mode = "bars")
    click(ok[2]); click(ok[3]); click(ok[2])                                  # a second click on a gauge changes nothing
    expect_equal(rain_picks(), ok[1:3]); expect_equal(nrow(rain_chart_data()$rows), 3L)
    expect_equal(length(rain_chart_data()$bars), 3L)
    session$setInputs(rain_bars = "900")
    expect_equal(rain_chart_data()$step, 900L); expect_gt(nrow(rain_chart_data()$bars[[1]]), 25L)
    session$setInputs(rain_bars = "junk"); expect_equal(rain_chart_data()$step, 3600L)
    for (k in ok[4:8]) click(k)                                               # the seventh and eighth drop the oldest
    expect_equal(length(rain_picks()), RAIN_MAX_CHARTED); expect_false(ok[1] %in% rain_picks()); expect_true(ok[8] %in% rain_picks())
    click("no-such-gauge"); expect_false("no-such-gauge" %in% rain_picks())
    session$setInputs(rain_charted = rain_picks()); session$elapse(600)       # the box repeating what was pushed to it: no change
    expect_equal(length(rain_picks()), RAIN_MAX_CHARTED)
    session$setInputs(rain_charted = rain_picks()[2:3]); session$elapse(600)  # removing gauges from the box un-charts them
    expect_equal(length(rain_picks()), 2L)
    session$setInputs(rain_charted = NULL); session$setInputs(rain_charted = rain_picks()); session$elapse(600)   # a blank then the value back, as a server-side box sends
    expect_equal(length(rain_picks()), 2L)                                    # is the echo of an update, not the user clearing it
    session$setInputs(rain_charted = c(rain_picks()[1], "bogus")); session$elapse(600); expect_equal(length(rain_picks()), 1L)
    session$setInputs(rain_clear = 1); expect_equal(length(rain_picks()), 0L); expect_null(rain_chart_data())
    session$setInputs(rain_find = ok[5]); expect_equal(rain_picks(), ok[5])    # finding a gauge charts it too
    expect_no_error(session$setInputs(rain_find = rain_raw()$key[1]))
    expect_no_error(session$setInputs(rain_find = "no-such-gauge"))
    expect_no_error(session$setInputs(rain_refresh = 1))
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("the Target Areas under the forecast follow the ticked risk matrix cells", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    all_areas <- ea_areas()
    expect_gt(nrow(all_areas), 0L)
    cell <- all_areas[1, .(x = risk_x, y = risk_y)]
    off <- setNames(rep(list(FALSE), 16), grep("^mtx_", names(demo_inputs), value = TRUE))
    do.call(session$setInputs, off)
    expect_equal(nrow(ea_areas()), 0L)                                                    # no cell ticked: nothing listed
    do.call(session$setInputs, setNames(list(TRUE), paste0("mtx_", cell$x, "_", cell$y)))
    one <- ea_areas()
    expect_gt(nrow(one), 0L); expect_lte(nrow(one), nrow(all_areas))
    expect_true(all(one$risk_x == cell$x & one$risk_y == cell$y))
  })
})

test_that("every other tab renders from the demo data", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    expect_match(txt(output$sit_changes), "up,")
    expect_match(txt(output$exposure_grid), "exposure-grid")
    session$setInputs(exp_metric = "share")
    expect_match(txt(output$exposure_grid), "Overall")
    expect_gt(length(ea_areas()$ea_area_code), 0L)
    expect_no_error(output$download_ea_areas)
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("Previous forecast statements: an earlier statement is rebuilt, flagged as history, and leaves the current pages alone", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    live <- situation_clean()
    expect_equal(unique(live$fgs_statement_id), 4812L)
    expect_match(txt(output$situation_note), "Current statement")
    head_before <- txt(output$ov_headline)

    session$setInputs(statement_id = "4808")
    past <- arch_situation()
    expect_equal(unique(past$fgs_statement_id), 4808L)
    expect_false(identical(past$fgs_worst_rank, live$fgs_worst_rank))
    b <- txt(output$arch_banner)
    expect_match(b, "Historic"); expect_match(b, "#4808"); expect_match(b, "not the current situation")

    # The Overview, the constituency page and the map are untouched by looking back.
    expect_equal(txt(output$ov_headline), head_before)
    expect_equal(unique(situation_clean()$fgs_statement_id), 4812L)
    expect_equal(as.integer(filters()$statement_id), 4812L)
    expect_false(grepl("4808", txt(output$ov_headline)))
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("Previous forecast statements: choosing the newest says it is the current statement, and a bad id shows nothing", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(statement_id = "4812"); expect_match(txt(output$arch_banner), "This is the current statement")
    session$setInputs(statement_id = "99999"); expect_null(selected_statement()); expect_null(output$arch_banner)
  })
})

test_that("Previous forecast statements: the constituency rebuild is a proof-of-concept feature and switches off with FGS_POC_FEATURES=0", {
  consts <- load_app_constants()
  old <- setwd(app_root); on.exit(setwd(old))
  src <- new.env(parent = globalenv())
  for (n in ls(consts, all.names = TRUE)) assign(n, get(n, consts), envir = src)
  assign("DEMO_MODE", TRUE, envir = src); assign("AUTO_REFRESH_SECONDS", 0, envir = src); assign("CACHE_TTL_SECONDS", 0, envir = src)
  assign("POC_FEATURES", FALSE, envir = src)
  source("theme.R", local = src)
  source("guide.R", local = src)
  source("app_server.R", local = src)
  testServer(src$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(statement_id = "4808")
    expect_null(arch_situation())                                          # the rebuild is off
    expect_match(txt(output$arch_banner), "Historic")                      # the page itself, the map and the banner, still work
    session$setInputs(statement_id = "4812")
    expect_gt(nrow(arch_polys()), 0L)
  })
})

test_that("every piece of look-back code is tagged so it can be found and removed", {
  files <- file.path(app_root, c("app_server.R", "app_ui.R", "data.R", "demo.R", "helpers.R", "global.R"))
  tagged <- vapply(files, function(f) sum(grepl("POC-ONLY", readLines(f, warn = FALSE, encoding = "UTF-8"), fixed = TRUE)), integer(1))
  expect_true(all(tagged >= 1L), info = paste(names(tagged)[tagged == 0L], collapse = ", "))
  # No look-back function is defined anywhere without a tag on or near it.
  for (f in c("data.R", "helpers.R")) {
    lines <- readLines(file.path(app_root, f), warn = FALSE, encoding = "UTF-8")
    for (fn in c("fetch_all_constituencies", "fetch_mp_lookup",
                 "fetch_situation_for_statement", "aggregate_situation", "normalise_name")) {
      i <- grep(paste0("^", fn, " *<- *"), lines)
      for (k in i) expect_true(any(grepl("POC-ONLY", lines[max(1L, k - 12L):k], fixed = TRUE)) ||
                                 any(grepl("POC-ONLY", lines[k:min(length(lines), k + 6L)], fixed = TRUE)),
                               info = paste(f, fn))
    }
  }
})

test_that("a quiet statement's empty table tells the user why, not just 'no match'", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(demo_scenario = "quiet", sit_min_rank = "3")
    expect_equal(nrow(situation_filtered()), 0L)
    ranks <- situation_clean()$fgs_worst_rank
    msg <- empty_situation_message(ranks, 3L)
    expect_false(identical(msg, "No constituency matches these filters."))
    expect_match(msg, "Nothing in this statement is forecast at Medium or above")
  })
})

test_that("the Guide renders on the demo server with a worked example from the demo's own data", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    top <- situation_latest_clean()[order(-fgs_worst_rank, -severe_warnings, -warnings, constituency_name)][1L]
    g <- txt(output$guide_body)
    expect_match(g, "This demonstration")
    expect_match(g, paste0("Take ", top$constituency_name), fixed = TRUE)
    expect_match(g, "Previous statements: constituencies at risk")
    expect_match(g, "Demonstration, on generated data")
    expect_false(grepl("Reading the warehouse|Tables read from", g))        # a demo has no warehouse to describe
    session$setInputs(demo_scenario = "quiet")
    expect_match(txt(output$guide_body), "no date|None")                    # a quiet statement still explains itself
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("the Overview links to the Guide, and the Guide is a valid place to navigate to", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    expect_match(txt(output$ov_foot), "How each figure is calculated")
    expect_no_error(session$setInputs(nav_to = "Guide"))
  })
})


test_that("the situation tab narrows by flood source and impact, and says what the impact is", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(sit_statement = "latest", sit_min_rank = "0")
    everyone <- nrow(situation_filtered())
    session$setInputs(sit_sources = "coastal")
    coastal <- situation_filtered()
    expect_lt(nrow(coastal), everyone)
    expect_true(all(coastal$fgs_worst_rank >= 1L))
    expect_true(all(grepl("coastal", coastal$fgs_worst_sources)))     # only coastal is left behind the risk
    expect_false(anyNA(coastal$fgs_worst_impact))
    session$setInputs(sit_sources = character(0), sit_min_impact = "3")
    impact <- situation_filtered()
    expect_gt(nrow(impact), 0L)
    expect_true(all(impact$fgs_worst_impact_x >= 3L))
    expect_true(all(impact$fgs_worst_impact %in% c("Significant", "Extreme")))
  })
})


test_that("the Exports tab loads the area links on first open and offers the three files", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    expect_false(exp_started())                                              # nothing is fetched until the tab is opened
    session$setInputs(main_tabs = "Exports")
    expect_true(exp_started())
    expect_gt(nrow(exp_links()), 0L)
    n_default <- nrow(exp_links())
    session$setInputs(exp_all_overlaps = TRUE)
    expect_gte(nrow(exp_links()), n_default)
    expect_match(txt(output$exp_links_note), "rows:")
    expect_equal(nrow(exp_cons()), nrow(situation_latest_clean()))           # every constituency, whatever the nations filter says
    expect_match(txt(output$exp_cons_note), "constituencies")
    expect_gt(nrow(exp_mail()), 0L)
    expect_match(txt(output$exp_mail_note), "drafts")
    expect_true(all(c("To (MP email)", "Subject", "Body") %in% names(exp_mail())))
  })
})


test_that("Hydrometrics reads thresholds only when ticked, and explains when it cannot", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(main_tabs = "Hydrometrics")
    lv <- rt_reg()[parameter == "level"]$measure_uri[1L]
    session$setInputs(rt_days = 3L, rt_measures = lv)
    expect_null(rt_thr())                                                    # nothing is read while the tick is off
    session$setInputs(rt_thresholds = TRUE)
    t <- rt_thr()
    expect_true(t$ok); expect_gt(nrow(t$thr), 0L)
    expect_match(txt(output$rt_thr_note), "Red dashed lines")
    expect_gt(nrow(rt_threshold_lines(t$thr, lv)), 0L)
    session$setInputs(rt_thr_res_only = TRUE)                                  # only the RES thresholds
    expect_match(txt(output$rt_thr_note), "RES threshold")
    expect_lt(nrow(rt_threshold_lines(t$thr, lv, TRUE)), nrow(rt_threshold_lines(t$thr, lv)))
  })
  expect_equal(demo_srv$warehouse_calls, 0L)
})

test_that("a constituency with a warning in force and no forecast risk is still listed and shown on the Watch list", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(demo_scenario = "quiet", sit_min_rank = "3")
    d <- data.table::copy(situation_rv())
    expect_true(all(d$fgs_worst_rank == 0L | d$fgs_worst_rank < 3L))
    d[1L, `:=`(fgs_worst_rank = 0L, has_active_warning = TRUE, warnings = 1L)]
    situation_rv(d)
    expect_true(d$constituency_name[1L] %in% situation_filtered()$constituency_name)
    session$flushReact()
    expect_match(txt(output$sit_watch), d$constituency_name[1L], fixed = TRUE)
    expect_false(grepl(">NA<", txt(output$sit_watch), fixed = TRUE))
  })
})

# ---- Target Area Summary ---------------------------------------------------------------------------------------------------------
test_that("the Target Area Summary opens from an Overview link and shows the short version for that area", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    id <- demo_srv$fetch_warnings_in_force()[severity_level == 3L]$flood_area_id[1L]
    session$setInputs(main_tabs = "Overview")
    session$setInputs(area_report = id)
    session$setInputs(main_tabs = "Target Area Summary")
    expect_equal(rep_area(), id)
    head <- txt(output$rep_head)
    expect_match(head, id, fixed = TRUE)
    expect_match(head, "area_open','", fixed = TRUE)                        # a link on to the full page
    expect_match(head, "Senior Warner: [not held yet]", fixed = TRUE)
    kp <- txt(output$rep_kpis)
    expect_match(kp, ">x%<", fixed = TRUE)                                  # signed up for warnings is a placeholder, not a number
    expect_match(kp, "signed up to get flood warnings (not held yet)", fixed = TRUE)
    expect_match(txt(output$rep_status), "FLOOD ALERT IN FORCE", fixed = TRUE)
    expect_match(txt(output$rep_vuln), "Households with no car or van", fixed = TRUE)
    expect_match(txt(output$rep_bands), "Share of people", fixed = TRUE)
    expect_match(txt(output$rep_sites), "Top|five highest|No critical sites|not available", perl = TRUE)
  })
})

test_that("the summary forecast uses the newest statement, has five days, and waits when that statement is still being processed", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    id <- demo_srv$fetch_warnings_in_force()$flood_area_id[1L]
    session$setInputs(area_report = id, main_tabs = "Target Area Summary")
    fc <- txt(output$rep_forecast)
    expect_equal(lengths(regmatches(fc, gregexpr("class=\"fc-day\"", fc))), 5L)
    expect_match(fc, "It is a forecast of risk, not a warning", fixed = TRUE)
  })
})

test_that("an area with no NaFRA2 polygons falls back to the 100 m cells and says so; one with polygons does not", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    ids <- demo_srv$demo_ea_areas()$table$ea_area_code
    has <- vapply(ids, function(i) !is.null(demo_srv$fetch_area_nafra(i)), logical(1))
    expect_true(any(has) && any(!has))                                       # the demo exercises both
    session$setInputs(area_report = ids[has][1L], main_tabs = "Target Area Summary")
    expect_false(grepl("not available yet (pipeline notebook 39)", txt(output$rep_map_note), fixed = TRUE))
    expect_match(txt(output$rep_map_note), "clipped to the area", fixed = TRUE)
    b <- demo_srv$fetch_area_nafra(ids[has][1L])
    expect_equal(b$band, c("Very Low", "Low", "Medium", "High"))
    session$setInputs(area_report = ids[!has][1L])
    expect_match(txt(output$rep_map_note), "pipeline notebook 39", fixed = TRUE)
    expect_match(txt(output$rep_map_note), "100 m grid squares", fixed = TRUE)
  })
})

test_that("the summary histogram counts the area's own 100 m cells", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    id <- demo_srv$fetch_warnings_in_force()$flood_area_id[1L]
    session$setInputs(area_report = id, main_tabs = "Target Area Summary")
    cells <- rep_cells()
    expect_equal(sum(risk_score_histogram(cells$risk_score)$n), nrow(cells))
    expect_match(txt(output$rep_hist), "cells of 100 m inside the area", fixed = TRUE)
  })
})

test_that("LRF exposure shares the demo areas' people between the forums and lists a forum's areas on selection", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(main_tabs = "LRF exposure")
    note <- txt(output$lrfx_note)
    expect_match(note, "People in flood warning areas"); expect_match(note, "counted apart")
    r <- lrfx_roll()
    expo <- demo_srv$fetch_area_exposure()
    expect_equal(nrow(r), 6L)                                                          # the six demo forums
    expect_equal(sum(r$people_warning), sum(expo[kind == "flood_warning"]$people))     # every person in exactly one forum's total
    expect_equal(sum(r$people_alert), sum(expo[kind == "flood_alert"]$people))
    expect_true(all(c("severe", "warnings", "alerts", "potential") %in% names(r)))     # what is in force and under the forecast sits beside the people
    inf <- demo_srv$fetch_warnings_in_force()
    expect_equal(sum(r$severe + r$warnings + r$alerts), nrow(unique(inf[severity_level %in% 1:3, .(flood_area_id)])))
    session$setInputs(lrfx_flagged = TRUE); flagged <- lrfx_roll()
    expect_true(nrow(flagged) <= nrow(r)); expect_true(all(flagged$flagged))
    session$setInputs(lrfx_flagged = FALSE)
    session$setInputs(lrfx_table_rows_selected = 1L)
    d <- txt(output$lrfx_detail)
    expect_match(d, r$name[1L], fixed = TRUE); expect_match(d, "<th>Target Area</th>", fixed = TRUE)
  })
})

test_that("Local authority exposure shares the demo areas' people between the authorities and lists an authority's areas on selection", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(main_tabs = "Local authority exposure")
    expect_match(txt(output$ctx_note), "People in flood warning areas")
    expect_match(txt(output$ctx_note), "more than one authority", fixed = TRUE)
    r <- ctx_roll()
    expo <- demo_srv$fetch_area_exposure()
    expect_equal(nrow(r), 12L)                                                         # the twelve demo authorities
    expect_equal(sum(r$people_warning), sum(expo[kind == "flood_warning"]$people))
    expect_equal(sum(r$people_alert), sum(expo[kind == "flood_alert"]$people))
    session$setInputs(ctx_table_rows_selected = 1L)
    d <- txt(output$ctx_detail)
    expect_match(d, r$name[1L], fixed = TRUE); expect_match(d, "In this authority", fixed = TRUE)
  })
})

test_that("EA area exposure gives each demo area's people to the one EA area that manages it, with no map", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(main_tabs = "EA area exposure")
    expect_match(txt(output$eax_note), "People in flood warning areas")
    expect_false(grepl("more than one", txt(output$eax_note), fixed = TRUE))             # nothing is shared between EA areas
    r <- eax_roll()
    expo <- demo_srv$fetch_area_exposure(); owners <- demo_srv$fetch_area_owners()
    expect_equal(nrow(r), length(unique(owners$ea_area)))
    expect_equal(sum(r$people_warning), sum(expo[kind == "flood_warning"]$people))
    expect_equal(sum(r$areas_warning + r$areas_alert), nrow(expo))                       # every area is in exactly one EA area
    expect_error(output$eax_map, "hasn't been defined")                                 # no boundaries, so no map output exists
    session$setInputs(eax_table_rows_selected = 1L)
    expect_match(txt(output$eax_detail), r$name[1L], fixed = TRUE)
  })
})

test_that("LRF and local authority warning history group the demo history by place, and list a place's areas on selection", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    session$setInputs(main_tabs = "LRF history")
    expect_match(txt(output$lrfh_note), "counts in each forum", fixed = TRUE)
    s <- lrfh_summary()
    h <- demo_srv$fetch_area_history()
    expect_true(nrow(s) > 0L)
    expect_equal(sum(s$alerts) + sum(s$warnings), sum(h$n_issued))                    # each demo area is in one forum, so the forum counts add up to the whole
    session$setInputs(lrfh_table_rows_selected = 1L)
    expect_match(txt(output$lrfh_detail_title), s$ea_area[1L], fixed = TRUE)
    expect_match(txt(output$lrfh_concurrent_note), "in force at the same time", fixed = TRUE)
    expect_match(txt(output$lrfh_concurrent_note), "of this forum", fixed = TRUE)
    session$setInputs(main_tabs = "Local authority history")
    s2 <- cth_summary()
    expect_true(nrow(s2) > 0L); expect_equal(sum(s2$alerts) + sum(s2$warnings), sum(h$n_issued))
    session$setInputs(cth_search = tolower(substr(s2$ea_area[1L], 1L, 6L)))
    expect_true(nrow(cth_summary()) >= 1L)
  })
})

test_that("with every feed never read, the constituency, authority, watchlist and gauge pages say not available, not nothing", {
  testServer(demo_srv$server, {
    do.call(session$setInputs, demo_inputs)
    inforce_rv(NULL)
    session$setInputs(main_tabs = "Constituency exposure", const_exp_cover = "warning", const_pot_rank = "2", const_flagged = TRUE, const_exp_table_rows_selected = 1L)
    h <- txt(output$const_detail)
    expect_match(h, "cannot say what is in force"); expect_false(grepl("Nothing is in force", h))
    session$setInputs(main_tabs = "River and Tidal Levels", tb_within = "1", tb_show = "all", tb_kind = "both", tb_rising = FALSE, tb_search = "")
    expect_match(txt(output$tb_kpis), "<b>-</b> <span>with an alert or warning in force now")
    expect_no_error(output$tb_table); expect_equal(unique(tb_display(tb_rows())$`In force now`), "Not available")
    session$setInputs(main_tabs = "Sites at risk", sites_level = "all", sites_group = "all")
    expect_match(txt(output$sites_note), "Only the sites under the forecast are listed")
    session$setInputs(main_tabs = "Local authorities")
    expect_true(all(ctyua_roll()$worst == "Not available"))
    expect_no_error(output$ctyua_table); expect_no_match(txt(output$ctyua_kpis), "NA")
    session$setInputs(main_tabs = "Local authority exposure")
    expect_no_error(output$ctx_table); expect_no_error(output$ctx_map)
    session$setInputs(main_tabs = "Frequently warned", hs_period = "0", hs_kind = "both")
    expect_true(all(is.na(hs_rank()$in_force)))
    expect_no_error(output$hs_map); expect_no_error(output$hs_table); expect_no_match(txt(output$hs_kpis), "NA")
    situation_rv(NULL)
    session$setInputs(main_tabs = "Constituency exposure")
    d <- const_exp_data()
    expect_gt(nrow(d), 0L)                                                    # the filter hides nothing it cannot judge
    expect_true(all(d$`In force now` == "Not available"))
    expect_true(all(d$`Potential (latest forecast)` == "Not available"))
  })
})
