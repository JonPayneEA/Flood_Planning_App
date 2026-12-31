# Forecast and observed (newlook_catch.R): which run counts as "a day ahead", what is not known, gauges that share a catchment, and what the page says when a table is missing.

source(file.path(app_root, "theme.R"), local = FALSE)
nf_consts <- load_app_constants()
for (n in setdiff(ls(nf_consts, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, nf_consts), envir = globalenv())
NF_FILES <- c("newlook.R", "newlook_rapid.R", "newlook_messages.R", "newlook_issued.R", "newlook_sites.R", "newlook_explore.R", "newlook_report.R", "newlook_rain.R", "newlook_radar.R", "newlook_catch.R", "newlook_net.R")
for (f in NF_FILES) source(file.path(app_root, f), local = FALSE)
nf_env <- local({
  env <- new.env(parent = globalenv()); for (n in ls(nf_consts, all.names = TRUE)) assign(n, get(n, nf_consts), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0; old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", NF_FILES, "app_server.R")) source(f, local = env); env$db_query <- function(sql) stop("blocked"); env
})
nf_with <- function(swap, code) { keep <- mget(names(swap), envir = nf_env, inherits = TRUE); own <- vapply(names(swap), exists, logical(1), envir = nf_env, inherits = FALSE); on.exit(for (n in names(keep)) if (own[[n]]) assign(n, keep[[n]], envir = nf_env) else rm(list = n, envir = nf_env)); for (n in names(swap)) assign(n, swap[[n]], envir = nf_env); force(code) }
nf_start <- function(session, view = "fc") { session$setInputs(refresh_data = 0, main_tabs = "Rivers and rain", statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf", nl_rr_view = view); session$flushReact() }
H <- 3600; nf_box <- function(x0, y0, w, h) { p <- sf::st_transform(sf::st_sfc(sf::st_polygon(list(1000 * cbind(x0 + c(0, w, w, 0, 0), y0 + c(0, 0, h, h, 0)))), crs = 27700), 4326); sprintf('{"type":"Polygon","coordinates":[[%s]]}', paste(sprintf("[%.6f,%.6f]", sf::st_coordinates(p)[, 1L], sf::st_coordinates(p)[, 2L]), collapse = ",")) }
nf_places <- data.frame(code = c("A", "B", "C"), name = c("Aby", "Bow (Spillway level = 1m)", "Cor"), river = c("River A", NA, "River C"), km2 = c(100, 98, 400), published_km2 = NA, quality = c("checked", "unchecked", "doubtful"), reason = "x", downstream = NA, geometry = c(nf_box(340, 500, 10, 10), nf_box(340, 500, 10, 9.8), nf_box(340, 500, 20, 20)), stringsAsFactors = FALSE)

test_that("a run counts only once it has arrived, and not when it is short, incomplete or old", {
  r <- data.frame(r = c(0, 3, 4, 6) * H, a = c(4, 7, 7.5, 9.5) * H, reach = c(54, 120, 12, 54), missing = c(0, 0, 0, 2))
  expect_equal(nl_catch_pick(r, c(3.9, 4, 7, 12, 15.5) * H), c(NA, 0, 3, 3, NA) * H); expect_true(all(is.na(nl_catch_pick(NULL, 1:2)))); expect_true(is.na(nl_catch_pick(r[0L, ], 1)))
  expect_equal(nl_catch_arrival(c(0, 0, 0), c(NA, 3.5 * H, 90 * H)), c(4, 3.5, 4) * H)      # a file put back days later did not arrive days later
})

test_that("a day's forecast adds up the right 24 hours, and is not known when one is missing", {
  s <- paste(sprintf("%d:%d", 1:40, 1:40), collapse = ","); h <- data.frame(r = 0, code = c("A", "B"), steps = c(s, sub(",20:20", "", s, fixed = TRUE)))
  o <- nl_catch_said(c("A", "B", "Z"), c(0, 0, NA), c(6, 20, 6) * H, h); expect_equal(o[1L, 1L], sum(7:30)); expect_true(all(is.na(o[2L, 1L]), is.na(o[3L, ]), is.na(o[, 2L]), is.na(o[, 3L]))); expect_true(all(is.na(nl_catch_said("A", 0, 0, NULL))))
  expect_equal(nl_catch_steps("0:1.5,3:2,9:9", 4L, 0L), c(1.5, NA, NA, 2)); expect_true(all(is.na(nl_catch_steps(NA, 3L))))
})

test_that("gauges with nearly the same land count once, a catchment inside a larger one does not", {
  s <- nl_catch_shapes(nf_places); expect_equal(s$same[1L], s$same[2L]); expect_false(s$same[3L] == s$same[1L]); expect_match(s$text[1L], "^M[0-9. L]+$"); expect_equal(s$frame[3L], 20 * 1.08, tolerance = 0.01); expect_lt(s$ll[1L], s$ll[3L])
})

test_that("an hour with no rain stored is sent as not known, never as dry", {
  e <- 1792929600; rain <- data.table(t = e - c(0, 2) * H, code = "A", mm = c(1.234, 0), radar = c(NA, 1), by_radar = c(1, 0), km = c(2, 4)); s <- nl_catch_shapes(nf_places)
  g <- nl_catch_gauges(data.frame(lat = c(54.4, NA), long = c(-2.85, NA), easting = c(NA, 700000), northing = c(NA, 505000), steps = c(paste(sprintf("%d:1", 0:74), collapse = ","), "0:1"))); expect_equal(g$tot[1L, ], rep(24, 49)); expect_true(all(is.na(g$tot[2L, ]))); expect_equal(g$x[2L], 700, tolerance = 1e-3)      # placed from its easting
  f <- nl_catch_feed(nf_places, s, e, rain, NULL, NULL, g, now = e + 5 * H); expect_equal(f$old, 1L); expect_true(f$rain); expect_false(f$runs); a <- f$c[[1L]]; expect_equal(tail(a$ob, 3L), c(0, NA, 1.23)); expect_true(is.na(tail(a$ra, 1L))); expect_true(endsWith(a$by, "001")); expect_equal(a$nk, 3); expect_equal(f$c[[2L]]$n, "Bow"); expect_equal(f$c[[1L]]$ng, 1L)
  expect_true(all(is.na(f$c[[2L]]$ob))); expect_equal(nl_catch_feed(nf_places, s, e, rain, NULL, NULL, NULL, now = e + H)$old, 0L); expect_match(as.character(jsonlite::toJSON(f, auto_unbox = TRUE, na = "null")), "null", fixed = TRUE)
  expect_false(nl_catch_feed(NULL, NULL, e, rain, NULL, NULL, NULL)$read); expect_length(nl_catch_feed(nf_places[0L, ], NULL, e, rain, NULL, NULL, NULL)$c, 0L)
})

test_that("the maps add up 24 hours, keep what is not known, and drop maps on another grid", {
  e <- 1792929600; pk <- function(v) jsonlite::base64_enc(memCompress(writeBin(as.integer(ifelse(is.na(v), 65535, v * 100)), raw(), size = 2L, endian = "little"), "gzip")); un <- function(s) { b <- as.integer(jsonlite::base64_dec(s)); ifelse(b == 255L, NA, b^2 / 256) }
  expect_equal(nl_map_open(pk(c(0, 12.34, NA, 400)), 4L), c(0, 12.34, NA, 400)); expect_true(all(is.na(nl_map_open("bad", 4L)))); expect_true(all(is.na(nl_map_open(pk(c(1, 2)), 4L))))
  g <- function(d, m) cbind(d, data.frame(west = 300, south = 480, cell = 2, across = 2, up = 2, mm = m)); fell <- g(data.frame(t = e - (74:0) * H), pk(c(1, 0.5, 0, NA))); said <- g(data.frame(r = e - 6 * H, l = 3:40), vapply(3:40, function(l) pk(c(l, 1, 0, 0)), "")); b <- rep(NA_real_, 49); a <- replace(b, 49, e - 6 * H)
  m <- nl_catch_maps(e, fell, said, b, a); expect_equal(un(m$f[[49L]]), c(24, 12, 0, NA), tolerance = 0.03); expect_equal(un(m$a[[49L]])[1:2], c(252, 24), tolerance = 0.03); expect_true(all(is.na(unlist(m$p)))); expect_equal(c(m$x, m$n, m$w), c(300, 484, 2))
  fell$west[74L] <- 298; expect_true(is.na(nl_catch_maps(e, fell, said, b, a)$f[[49L]])); expect_false(is.na(nl_catch_maps(e, fell, said, b, a)$f[[1L]])); expect_false(nl_catch_maps(e, NULL, NULL, b, a)$read); expect_true(is.na(nl_catch_maps(e, NULL, said, b, a)$f[[49L]])); expect_true(nl_catch_maps(e, fell[0L, ], NULL, b, a)$read)
})

test_that("one catchment's runs come oldest first, without the incomplete ones", {
  r <- data.frame(r = c(6, 0, 3) * H, a = c(10, 4, 7) * H, reach = 54L, missing = c(0, 0, 1)); d <- nl_catch_detail("A", r, data.frame(r = c(0, 3, 6) * H, steps = c("1:1:0", "1:1:1", "1:1:2"))); expect_equal(d$r$r, c(0, 6 * H)); expect_equal(d$r$s, c("1:1:0", "1:1:2")); expect_false(nl_catch_detail("A", NULL, NULL)$read)
})

test_that("nothing is read until the page is open, and only a known catchment can be chosen", {
  n <- 0L; nf_with(list(fetch_catchments = local({ f <- nf_env$fetch_catchments; function() { n <<- n + 1L; f() } })), shiny::testServer(nf_env$server, {
    nf_start(session, "now"); expect_error(output$nl_fc_over); expect_equal(n, 0L); session$setInputs(nl_rr_view = "fc"); f <- jsonlite::fromJSON(output$nl_fc_over, simplifyVector = FALSE); expect_true(f$read); expect_gt(length(f$c), 20L); expect_length(f$c[[1L]]$ob, 75L); expect_length(f$c[[1L]]$sd, 49L); expect_false(is.null(f$c[[1L]]$sd[[49L]]))
    expect_error(output$nl_fc_det); session$setInputs(nl_fc = "sel|nobody"); expect_error(output$nl_fc_det); session$setInputs(nl_fc = "sel|DC01"); d <- jsonlite::fromJSON(output$nl_fc_det, simplifyVector = FALSE); expect_equal(d$k, "DC01"); expect_true(all(f$pr[[49L]] %in% vapply(d$r, `[[`, 0, "r"), f$nr[[1L]] %in% vapply(d$r, `[[`, 0, "r"))); expect_gt(length(jsonlite::fromJSON(output$nl_fc_rec)$d), 100L); expect_true(jsonlite::fromJSON(output$nl_fc_cnt)$read); m <- jsonlite::fromJSON(output$nl_fc_map, simplifyVector = FALSE); expect_equal(m$e, f$e); expect_equal(nchar(m$f[[49L]]), 4 * ceiling(m$w * m$h / 3)); expect_type(m$p[[1L]], "character"); expect_type(m$a[[49L]], "character"); expect_lte(m$x, f$frame[[1L]]); expect_gte(m$x + m$w * m$s, f$frame[[1L]] + f$frame[[3L]]); expect_gte(m$n, f$frame[[2L]] + f$frame[[3L]])
  }))
})

test_that("each missing table is said to be missing, and the rest still shows", {
  down <- function(...) stop("TABLE_OR_VIEW_NOT_FOUND"); go <- function(swap, out) { r <- NULL; nf_with(swap, shiny::testServer(nf_env$server, { nf_start(session); session$setInputs(nl_fc = "sel|DC01"); r <<- jsonlite::fromJSON(output[[out]], simplifyVector = FALSE) })); r }
  expect_false(go(list(fetch_catchments = down), "nl_fc_over")$read); expect_false(go(list(fetch_rain_maps = down, fetch_forecast_maps = down), "nl_fc_map")$read); expect_null(go(list(fetch_rain_maps = down), "nl_fc_map")$f[[49L]]); expect_true(go(list(fetch_rain_maps = down), "nl_fc_over")$rain); a <- go(list(fetch_catchment_rain = down), "nl_fc_over"); expect_true(a$read); expect_false(a$rain); expect_true(a$runs); expect_null(a$c[[1L]]$ob[[75L]]); expect_false(is.null(a$c[[1L]]$nx[[49L]]))
  b <- go(list(fetch_forecast_runs = down), "nl_fc_over"); expect_false(b$runs); expect_true(b$rain); expect_null(b$c[[1L]]$nx[[49L]]); expect_false(go(list(fetch_catchment_runs = down), "nl_fc_det")$read); expect_false(go(list(fetch_catchment_record = down), "nl_fc_rec")$read); expect_length(go(list(fetch_catchment_gauge_rain = down), "nl_fc_over")$g, 0L)
})

test_that("the page keeps the house words and has a guide entry for every table", {
  h <- as.character(nl_catch_section()); expect_match(h, "Forecast and observed|Forecast a day ahead"); expect_false(grepl("\u2014|!<|geograph|\\bplaces?\\b", gsub("placeholder", "", h))); expect_match(as.character(nl_rain_tab()), 'data-nl-view="fc"', fixed = TRUE); expect_match(h, "CC BY-SA 4.0", fixed = TRUE)
  js <- nl_catch_js(NULL); expect_match(js, "', less in ' + less.length", fixed = TRUE); expect_match(js, "There is no record for", fixed = TRUE); expect_match(js, "OUT = null", fixed = TRUE); expect_false(grepl("__OUTLINE__", js, fixed = TRUE)); ids <- unique(regmatches(js, gregexpr("(?<=[^\\w.]\\$\\(')[a-z0-9]+(?='\\))", js, perl = TRUE))[[1L]]); have <- regmatches(h, gregexpr('(?<=id="nl_fc_)[a-z0-9]+', h, perl = TRUE))[[1L]]; expect_equal(setdiff(ids, have), character())
})
