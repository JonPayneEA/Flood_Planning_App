# Rivers and rain in the new look (newlook_rain.R): the figures, the charts, the feeds for the map and the finders, and the pages on the demo data.
# Shares the set-up of test-newlook.R, which is run on its own, so the demo server is built here again.

source(file.path(app_root, "theme.R"), local = FALSE)
nr_consts <- load_app_constants()
for (n in setdiff(ls(nr_consts, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, nr_consts), envir = globalenv())
NR_FILES <- c("newlook.R", "newlook_rapid.R", "newlook_messages.R", "newlook_issued.R", "newlook_sites.R", "newlook_explore.R", "newlook_report.R", "newlook_rain.R", "newlook_radar.R", "newlook_catch.R", "newlook_net.R")
for (f in NR_FILES) source(file.path(app_root, f), local = FALSE)
RAIN_STEPS_BACK <- 110L; assign("RAIN_STEPS_BACK", 110L, envir = globalenv())

nr_env <- local({
  env <- new.env(parent = globalenv()); for (n in ls(nr_consts, all.names = TRUE)) assign(n, get(n, nr_consts), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0; old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", NR_FILES, "app_server.R")) source(f, local = env); env$db_query <- function(sql) stop("blocked"); env
})
nr_txt <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))
nr_start <- function(session, view = "now") { session$setInputs(refresh_data = 0, main_tabs = "Rivers and rain", statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf", nl_rr_view = view); session$flushReact() }
nr_with <- function(swap, code) { keep <- mget(names(swap), envir = nr_env); on.exit(for (n in names(keep)) assign(n, keep[[n]], envir = nr_env)); for (n in names(swap)) assign(n, swap[[n]], envir = nr_env); force(code) }
nr_down <- function(...) stop("down")
nr_now <- as.POSIXct("2026-12-23 15:20:00", tz = "UTC")

test_that("a quarter of an hour with no reading stays unknown, from the query to the browser", {
  m <- nl_rain_matrix(data.frame(measure_uri = c("b", "zz"), steps = c("0:0.0,2:1.4", "1:9")), c("a", "b"), n = 3L)
  expect_equal(m[2L, ], c(0, NA, 1.4)); expect_true(all(is.na(m[1L, ]))); expect_equal(nl_rain_text(m[2L, ]), ",-,14")
  expect_true(all(is.na(nl_rain_matrix(NULL, "a", 3L)))); expect_true(all(is.na(nl_rain_matrix(data.frame(measure_uri = character(), steps = character()), "a", 3L))))
})

test_that("now is the newest quarter that half the gauges have sent, within three hours", {
  m <- matrix(0, 10L, 111L); m[1:9, 111L] <- NA; m[1:4, 110L] <- NA; expect_equal(nl_rain_latest(m), 110L)
  m[1:8, 100:111] <- NA; m[9L, 105:111] <- NA; m[10L, 105:111] <- NA; expect_equal(nl_rain_latest(m), 104L)       # never half: the best there is
  m[, 100:111] <- NA; expect_true(is.na(nl_rain_latest(m))); expect_true(is.na(nl_rain_latest(m * NA)))
})

test_that("the feed gives a day and three quarters, the time of the last, and marks a gauge that cannot be believed", {
  g <- function(u, h) data.table(measure_uri = u, station_uri = u, station_label = u, parameter = "rainfall", value_type = "total", period = "900", lat = 53, long = -2, mm_1h = h, mm_12h = h, mm_24h = h, n_24h = 96L, n_bad = 0L, last_time = nr_now, last_value = 0)
  r <- rain_prepare(rbind(g("a", 2), g("b", 500)), now = nr_now); last <- floor(as.numeric(nr_now) / 900)
  d <- data.frame(measure_uri = c("a", "b"), steps = c(paste(0:109, "0.2", sep = ":", collapse = ","), "0:1")); f <- nl_rain_feed(r, d, last, c("Cumbria", NA), nr_now)
  expect_equal(f$end, (last - 1) * 900); expect_length(strsplit(f$gauges$mm[1L], ",")[[1L]], 99L); expect_equal(f$gauges$s, c(0L, 1L)); expect_equal(f$gauges$f, c("Cumbria", "")); expect_equal(f$gauges$x[1L], 400, tolerance = 0.01)
  x <- nl_rain_feed(r, NULL, last, c(NA, NA), nr_now); expect_false(x$read); expect_true(is.na(x$end))
})

test_that("a river gauge that has gone quiet is listed as not known, and a title does not name the river twice", {
  raw <- data.frame(measure_uri = c("a", "b", "b"), gauge_river = c("River A", "River B", "River B"), gauge_station = c("Mill", "Lock", "Lock"), target_area = c("t1", "t2", "t2")); g <- data.frame(measure_uri = "a", river = "River A", gauge = "Mill", area_id = "t1", headroom = 0.5, rate = NA, last_value = 1)
  o <- nl_river_rows(raw, g, NULL, c(t1 = "Kent", t2 = "Essex")); expect_equal(o$u, c("a", "b")); expect_true(is.na(o$head[2L])); expect_equal(o$f, c("Kent", "Essex")); expect_null(nl_river_rows(NULL, g, NULL)); expect_null(nl_river_rows(raw, NULL, NULL))
  expect_equal(nl_gauge_title("River A", "Mill"), "River A at Mill"); expect_equal(nl_gauge_title("River A", "River A Lock"), "River A Lock"); expect_equal(nl_gauge_title(NA, "Mill"), "Mill"); expect_equal(nl_gauge_title("River A", NA), "River A"); expect_equal(nl_gauge_title(NA, NULL), "Unnamed gauge")
})

test_that("a gauge with days missing is not called dry", {
  r <- data.table(measure_uri = c("a", "b", "c", "d"), wiski_id = c("1-1", "22", "33", NA)); t <- data.frame(measure_uri = c("a", "b", "d"), mm = c(30, 5, 9), days = c(22, 20, 22)); m <- data.frame(id = c("11", "22", "33"), mean = c(20, 40, 50))
  x <- nl_month_share(r, t, m, 22L); expect_equal(x$pc, c(150, NA, NA, NA)); expect_equal(x$mm, c(30, NA, NA, 9)); expect_null(nl_month_share(r, NULL, m, 22L)); expect_null(nl_month_share(r, t, m, 0L))
})

test_that("the long-term chart keeps the colours chosen, and does not shade a line that is only a minimum", {
  ref <- nr_env$fetch_rain_reference("1", 12L, 1L); start <- as.Date("2026-12-01"); day <- start + 0:22; d <- data.table(day = day, mm = 3, n = c(rep(96L, 22L), 30L)); run <- rain_period_running(d, nr_now, start)
  s <- as.character(nl_period_chart(ref, run, start, 1L, "A <b> gauge")); for (k in names(RAIN_PERIOD_COLOURS)) if (k != "drier") expect_true(grepl(RAIN_PERIOD_COLOURS[[k]], s, fixed = TRUE), info = k); expect_match(s, "1 Dec"); expect_no_match(s, "<b>", fixed = TRUE); expect_no_match(s, "NaN|NA |Inf")
  d$n[5L] <- 10L; run <- rain_period_running(d, nr_now, start, TRUE); s <- as.character(nl_period_chart(ref, run, start, 1L, "A")); expect_match(s, "stroke-dasharray"); expect_false(grepl(RAIN_PERIOD_COLOURS$wetter, s, fixed = TRUE))
  for (n in c(3L, 6L, 12L)) { st <- rain_default_start(rain_period_starts(nr_now, n), n); d <- data.table(day = seq(st, as.Date("2026-12-23"), by = "day"), mm = 1, n = 96L); expect_no_match(as.character(nl_period_chart(nr_env$fetch_rain_reference("1", as.integer(format(st, "%m")), n), rain_period_running(d, nr_now, st), st, n, "A")), "NaN|NA |Inf") }
})

test_that("the day's chart marks an hour with no reading and passes over it", {
  h <- data.table(hour = as.POSIXct("2026-12-23 10:00:00", tz = "UTC") + 3600 * c(0, 2), mm = c(1, 2)); s <- as.character(nl_day_chart(h, nr_now, "A")); expect_match(s, "No reading in the hour from 11:00"); expect_match(s, "3.0 mm"); expect_match(s, "2.0 mm in the hour from 12:00")
})

test_that("the pages draw on the demo data, and each finder lists every gauge", {
  shiny::testServer(nr_env$server, {
    nr_start(session); f <- jsonlite::fromJSON(output$nl_rr_rain); expect_true(f$read); expect_equal(nrow(f$gauges), 24L); expect_gt(sum(nzchar(f$gauges$f)), 10L); expect_true(f$end <= as.numeric(Sys.time())); expect_no_match(paste(f$gauges$name, collapse = " "), "Demo")
    session$setInputs(nl_rr_view = "river"); r <- jsonlite::fromJSON(output$nl_rr_river); expect_equal(nrow(r$rows), length(unique(nr_env$fetch_threshold_board()$measure_uri))); expect_match(nr_txt(output$nl_gauge), "its threshold"); expect_match(nr_txt(output$nl_river_long), "HadUK-Grid|WISKI")
    session$setInputs(nl_rr = "river|demo:measure:9"); expect_match(nr_txt(output$nl_gauge), strip_demo <- sub("^Demo ", "", nr_env$fetch_threshold_board()$gauge_station[9L]), fixed = TRUE)
    u <- nr_env$fetch_rain_gauges()$measure_uri; session$setInputs(nl_rr = paste0("rain|", u[14L])); expect_match(nr_txt(output$nl_rain_gauge), "Rain gauge 14"); expect_match(nr_txt(output$nl_rain_gauge), "mm in 24 hours"); expect_match(output$nl_rain_long$html, "nl-period"); expect_match(output$nl_rain_day$html, "nl-day24")
    session$setInputs(nl_rr = "per|12"); expect_match(nr_txt(output$nl_rain_long), "since 1 October"); session$setInputs(nl_rr = "per|7"); expect_match(nr_txt(output$nl_rain_long), "since 1 October")
    session$setInputs(nl_rr = paste0("rain|", u[13L])); expect_match(nr_txt(output$nl_rain_long), "no WISKI ID"); session$setInputs(nl_rr = paste0("rain|", u[23L])); expect_match(nr_txt(output$nl_rain_gauge), "not known"); expect_match(nr_txt(output$nl_rain_day), "not known")
    session$setInputs(nl_rr = paste0("rain|", u[7L])); expect_match(nr_txt(output$nl_rain_gauge), "suspect")
    session$setInputs(nl_rr = "month|1"); m <- jsonlite::fromJSON(output$nl_rr_month); if (as.integer(format(rain_day_of(nl_utc()), "%d")) > 1L) expect_gt(sum(!is.na(m$rows$pc)), 5L) else expect_match(m$why, "no whole day")
  })
})

test_that("a feed that is down is not known, never dry and never nothing", {
  nr_with(list(fetch_rain_steps = nr_down), shiny::testServer(nr_env$server, { nr_start(session); f <- jsonlite::fromJSON(output$nl_rr_rain); expect_false(f$read); expect_null(f$end); expect_equal(nrow(f$gauges), 24L) }))
  nr_with(list(fetch_rain_gauges = nr_down, fetch_threshold_board = nr_down), shiny::testServer(nr_env$server, {
    nr_start(session, "river"); expect_false(jsonlite::fromJSON(output$nl_rr_rain)$read); expect_false(jsonlite::fromJSON(output$nl_rr_river)$read); expect_match(nr_txt(output$nl_gauge), "their state is unknown"); expect_match(nr_txt(output$nl_rain_gauge), "not known") }))
  nr_with(list(fetch_rain_reference = nr_down, fetch_rain_month_means = nr_down, fetch_lrf_shapes = nr_down, fetch_rt_register = nr_down), shiny::testServer(nr_env$server, {
    nr_start(session, "river"); session$setInputs(nl_rr = "month|1"); u <- nr_env$fetch_rain_gauges()$measure_uri; session$setInputs(nl_rr = paste0("rain|", u[14L])); expect_match(nr_txt(output$nl_rain_long), "job 44"); expect_match(jsonlite::fromJSON(output$nl_rr_month)$why, "not in the warehouse|no whole day")
    expect_true(jsonlite::fromJSON(output$nl_rr_rain)$read); expect_true(jsonlite::fromJSON(output$nl_rr_river)$read) }))
})

test_that("a gauge that has stopped sending keeps its own page, and says its level is unknown", {
  b <- nr_env$fetch_threshold_board(); b$last_time[3L] <- Sys.time() - 86400
  nr_with(list(fetch_threshold_board = function() b), shiny::testServer(nr_env$server, { nr_start(session, "river"); session$setInputs(nl_rr = "river|demo:measure:3"); expect_match(nr_txt(output$nl_gauge), "unknown, not safe"); r <- jsonlite::fromJSON(output$nl_rr_river)$rows; expect_true(is.na(r$head[r$u == "demo:measure:3"])) }))
})

test_that("the script escapes the names it draws and holds the outline once", {
  j <- nl_rain_js(); expect_no_match(j, "__OUTLINE__", fixed = TRUE); expect_no_match(j, "${g.name}", fixed = TRUE); expect_no_match(j, "${v.name}", fixed = TRUE); expect_no_match(j, "${sel.name}", fixed = TRUE); expect_no_match(nl_rain_js(NULL), "England\":", fixed = TRUE)
})
