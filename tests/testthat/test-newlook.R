# The draft of the new look (newlook.R): the wording, the figures, the drawings, and the three pages on the demo data.

source(file.path(app_root, "theme.R"), local = FALSE)
consts_nl <- load_app_constants()
for (n in setdiff(ls(consts_nl, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, consts_nl), envir = globalenv())
source(file.path(app_root, "newlook.R"), local = FALSE)

nl_now <- as.POSIXct("2026-10-15 12:00:00", tz = "UTC")
nl_d <- as.Date("2026-10-15") + 0:4

test_that("the headline states the highest risk, where and when, and never calls an unread forecast low", {
  expect_equal(nl_headline(c(2L, 4L, 4L, 1L, 1L), nl_d, "Cumbria", 40, nl_d[1]), "High flood risk in Cumbria tomorrow")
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

test_that("what changed lists the last 24 hours newest first and names what was not read", {
  f <- data.frame(flood_area_id = c("x", "y"), description = c("River X", "River Y"), severity_level = c(2L, 3L), time_severity_changed = nl_now - c(3600, 200000))
  ch <- data.frame(constituency_id = c("a", "b", "a"), rank_change = c(1L, -1L, 2L))
  r <- nl_changes(list(statement_id = 7L, issued_at = "2026-10-15T09:30:00"), ch, data.frame(), f, nl_now)
  expect_equal(r$rows$text, c("Flood warning in force: River X.", "Statement 7 issued. The forecast rose in 1 constituency and fell in 1."))
  expect_length(r$unread, 0L)
  expect_setequal(nl_changes(NULL, NULL, NULL, NULL, nl_now)$unread, c("the statement", "how the forecast moved", "rapid flood guidance", "the warnings in force"))
})

test_that("the timeline shows a warning in force that the history has not caught up with, once", {
  ep <- data.frame(ea_area_code = "a", ea_area_type = "flood_alert", start_time = nl_now - 7200, end_time = as.POSIXct(NA, tz = "UTC"), had_severe = FALSE, stale_open = FALSE)
  f <- data.frame(flood_area_id = c("a", "b"), severity_level = c(3L, 1L), time_raised = nl_now - 3600, time_severity_changed = nl_now - 3600)
  both <- nl_add_live(ep, f)
  expect_equal(sort(both$ea_area_code), c("a", "b"))
  tl <- nl_timeline(both, c(b = "River B"), nl_now - 2 * 86400, nl_now + 5 * 86400, nl_now)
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
  sq <- function(x) sf::st_polygon(list(cbind(x + c(0, .5, .5, 0, 0), 52 + c(0, 0, .5, .5, 0))))
  lrf <- sf::st_sf(lrf_id = c("1", "2"), geometry = sf::st_sfc(sq(-2), sq(-1), crs = 4326)); p <- sf::st_sf(risk_level = "High", geometry = sf::st_sfc(sq(-2), crs = 4326))
  h <- as.character(nl_map(nl_base(lrf), list(p, NULL, p[0, ], p, p), 4L, lrf[1, ]))
  expect_equal(lengths(regmatches(h, gregexpr("class=\"nl-day\"", h))), 5L); expect_equal(lengths(regmatches(h, gregexpr(" hidden>", h))), 4L)
  expect_match(h, "data-day=\"4\">", fixed = TRUE); expect_match(h, "class=\"r-high\"", fixed = TRUE); expect_match(h, "class=\"focus\"", fixed = TRUE)
  expect_null(nl_map(NULL, list(p), 1L))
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
  shiny::testServer(nl_env$app_server, {
    nl_start(session, "Now")
    now <- nl_txt(output$nl_now_top); expect_match(now, "flood risk"); expect_match(now, "In force when read at")
    expect_match(nl_txt(output$nl_now_table), "Demo North West"); expect_match(nl_txt(output$nl_now_rivers), "Rivers closest to a threshold")
    f <- as.data.table(inforce_rv())[severity_level %in% 1:3]; expect_gt(nrow(f), 0L)
    session$setInputs(main_tabs = "Places", nl_go = "ctyua|nowhere"); expect_match(nl_txt(output$nl_place_top), "Local authority")
    for (k in c("lrf", "ctyua", "const", "ea")) { session$setInputs(nl_go = paste0(k, "|none")); expect_match(nl_txt(output$nl_place_top), "target area"); expect_match(nl_txt(output$nl_place_who), "Who is exposed"); expect_match(nl_txt(output$nl_place_months), "twelve months") }
    session$setInputs(nl_go = "lrf|none"); expect_no_match(nl_txt(output$nl_place_time), "No alert or warning has been in force")
    session$setInputs(main_tabs = "Rivers and rain"); expect_match(nl_txt(output$nl_gauge), "its threshold"); expect_match(nl_txt(output$nl_gauge_list), "Closest to a threshold"); expect_match(nl_txt(output$nl_rain), "mm in 24 hours")
  })
})

test_that("with the feeds down no page says that nothing is in force or that risk is low", {
  e <- nl_env; down <- c("fetch_warnings_in_force", "fetch_threshold_board", "fetch_risk_polygons", "fetch_ea_areas_for_statement", "fetch_episodes_for_areas", "fetch_area_exposure", "fetch_rain_gauges", "fetch_rfg_updates")
  keep <- mget(down, envir = e); on.exit(for (n in down) assign(n, keep[[n]], envir = e))
  for (n in down) assign(n, function(...) stop("down"), envir = e)
  shiny::testServer(e$app_server, {
    nl_start(session, "Now"); session$flushReact()
    all <- paste(nl_txt(output$nl_now_top), nl_txt(output$nl_now_table), nl_txt(output$nl_now_rivers), nl_txt(output$nl_place_top), nl_txt(output$nl_place_time), nl_txt(output$nl_place_who), nl_txt(output$nl_place_months), nl_txt(output$nl_gauge), nl_txt(output$nl_rain))
    expect_no_match(all, "Nothing (is )?in force|Very low"); expect_match(all, "Something may be in force"); expect_match(all, "Not available"); expect_match(all, "their state is unknown")
  })
})

test_that("the pages people have today are untouched unless the draft is switched on", {
  expect_false(load_app_constants(list(FGS_NEW_LOOK = ""))$NEW_LOOK); expect_true(load_app_constants(list(FGS_NEW_LOOK = "1"))$NEW_LOOK)
  ui <- paste(readLines(file.path(app_root, "app_ui.R"), warn = FALSE), collapse = "\n")
  for (n in c("new_look_css", "new_look_js", "new_look_header", "new_look_footer", "new_look_tabs")) expect_match(ui, sprintf("if \\(NEW_LOOK\\)[^\n]*%s\\(", n))
})
