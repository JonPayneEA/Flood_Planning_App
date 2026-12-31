# The radar on Raining now (newlook_radar.R): the feeds, the invented storms, and what the page says when the radar is late, missing or down.

source(file.path(app_root, "theme.R"), local = FALSE)
nq_consts <- load_app_constants()
for (n in setdiff(ls(nq_consts, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, nq_consts), envir = globalenv())
NQ_FILES <- c("newlook.R", "newlook_rapid.R", "newlook_messages.R", "newlook_issued.R", "newlook_sites.R", "newlook_explore.R", "newlook_report.R", "newlook_rain.R", "newlook_radar.R", "newlook_catch.R", "newlook_net.R")
for (f in NQ_FILES) source(file.path(app_root, f), local = FALSE)
nq_env <- local({
  env <- new.env(parent = globalenv()); for (n in ls(nq_consts, all.names = TRUE)) assign(n, get(n, nq_consts), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0; old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", NQ_FILES, "app_server.R")) source(f, local = env); env$db_query <- function(sql) stop("blocked"); env
})
nq_with <- function(swap, code) { keep <- mget(names(swap), envir = nq_env); on.exit(for (n in names(keep)) assign(n, keep[[n]], envir = nq_env)); for (n in names(swap)) assign(n, swap[[n]], envir = nq_env); force(code) }
nq_start <- function(session, scenario = "developing") { session$setInputs(refresh_data = 0, main_tabs = "Rivers and rain", statement_id = "4812", day_index = "1", demo_scenario = scenario, demo_problem = FALSE, nl_kind = "lrf", nl_rr_view = "now"); session$flushReact() }
nq_ix <- function(t, n = 0L) data.frame(t = t, n_cells = rep(n, length(t)), n_clusters = rep(n, length(t)), wet_share = rep(.2, length(t)), no_data_share = rep(0, length(t)))

test_that("a feed not read, an empty table and an old picture are three different things", {
  expect_false(nl_radar_feed(NULL)$read); e <- nl_radar_feed(nq_ix(numeric())); expect_true(e$read); expect_true(is.na(e$end))
  f <- nl_radar_feed(nq_ix(c(1800, 900, 900)), 1800 + 59 * 60); expect_equal(f$end, 1800); expect_equal(f$old, 0L); expect_equal(f$times$t, c(900, 1800)); expect_equal(nl_radar_feed(nq_ix(1800), 1800 + 61 * 60)$old, 1L)
})

test_that("only the newest picture is sent until somebody asks, then the rest a few at a time and once each", {
  t <- 900 * (1:20); expect_equal(nl_radar_next(t, numeric()), 18000); expect_length(nl_radar_next(t, 18000), 0L); expect_equal(nl_radar_next(t, 18000, TRUE), 900 * (19:12)); expect_length(nl_radar_next(t, t, TRUE), 0L)
})

test_that("a message holds each picture with its own clusters, wettest spot first", {
  k <- data.frame(t = c(900, 900, 1800), cluster_id = c("a", "b", "c"), pattern = "moving", cells = "[]", outline = "[]", track = "[]", first_seen = 900, speed_kmh = NA, heading = NA, intense_km2 = 9, area_ratio_30min = NA, peak_mm_h = 20, spot_x = 1, spot_y = 1, spot_mm_3h = c(5, 30, 7), spot_hits_3h = 1, spot_spells_3h = 1, pictures_3h = 12, near_town = NA, near_town_km = NA)
  m <- nl_radar_message(c(1800, 900, 2700), data.frame(t = c(900, 1800), picture = c("P1", "P2")), k); expect_equal(vapply(m, `[[`, 0, "t"), c(1800, 900)); expect_equal(m[[2L]]$p, "P1"); expect_equal(m[[2L]]$o$i, c("b", "a")); expect_equal(m[[1L]]$o$near, "")
  expect_length(nl_radar_message(900, data.frame(t = 900, picture = "P"), k[0L, ])[[1L]]$o, 0L)
})

test_that("what is in force is only said of a picture from now, and is not guessed at when it was not read", {
  a <- data.frame(cluster_id = "a", kind = c("flood_warning", "flood_alert"), code = c("W1", "A1"), name = c("Demo One", "Two"), max_mm_3h = c(4, 2)); f <- data.frame(flood_area_id = c("W1", "W1"), severity_level = c(2L, 1L))
  d <- nl_radar_detail(900, NULL, a, f, TRUE, function(x) sub("^Demo ", "", x)); expect_equal(d$areas$lev, c(1L, 0L)); expect_equal(d$areas$name, c("One", "Two")); expect_equal(d$areas$alert, 0:1); expect_true(d$known)
  expect_equal(nl_radar_detail(900, NULL, a, f, FALSE)$areas$lev, c(0L, 0L)); expect_false(nl_radar_detail(900, NULL, a, NULL, TRUE)$known); expect_false(nl_radar_detail(900, NULL, NULL, f, TRUE)$read)
})

test_that("the invented storms cover the three patterns, and their pictures are real PNGs of codes", {
  e <- nq_env$demo_radar_end(); k <- nq_env$fetch_radar_clusters(e, e); expect_setequal(k$pattern, c("staying", "repeating", "moving")); expect_true(all(grepl("^Demo ", vapply(nq_env$DEMO_STORMS, `[[`, "", "at")))); expect_lt(max(k$spot_mm_3h), 100)
  expect_setequal(nq_env$fetch_radar_spots(e)$cluster_id, k$cluster_id); expect_equal(anyDuplicated(nq_env$fetch_radar_spots(e)$cluster_id), 0L); ar <- nq_env$fetch_radar_areas(e); expect_equal(anyDuplicated(ar[, .(cluster_id, code)]), 0L); expect_true(all(ar$cluster_id %in% k$cluster_id))
  skip_if_not_installed("png"); p <- png::readPNG(jsonlite::base64_dec(nq_env$fetch_radar_pictures(e, e)$picture)); expect_equal(dim(p), c(820L, 980L)); code <- round(p * 255); expect_true(max(code) <= 60 && max(code) > 30); expect_equal(code[1L, 1L], 0)
  r <- round(760 - k$spot_y[1L] + .5); c <- round(k$spot_x[1L] + 150 + .5); expect_gt(code[r, c], 20)          # the storm is drawn where the table says it is
})

test_that("the page sends the radar feed, and the detail of the picture asked for and no other", {
  shiny::testServer(nq_env$server, {
    nq_start(session); f <- jsonlite::fromJSON(output$nl_rr_radar); expect_true(f$read); expect_equal(f$old, 0L); expect_equal(nrow(f$times), 36L)
    session$setInputs(nl_rr = paste0("det|", f$end)); d <- jsonlite::fromJSON(output$nl_rr_det); expect_equal(d$t, f$end); expect_true(d$read && d$known); expect_gt(nrow(d$spots), 2L); expect_gt(nrow(d$areas), 0L); expect_no_match(paste(d$areas$name, collapse = " "), "Demo")
    session$setInputs(nl_rr = "det|1; DROP TABLE x"); expect_equal(jsonlite::fromJSON(output$nl_rr_det)$t, f$end); expect_true(jsonlite::fromJSON(output$nl_rr_rain)$read)
  })
})

test_that("a quiet day has no clusters, and a radar that is down leaves the gauges as they were", {
  shiny::testServer(nq_env$server, { nq_start(session); session$setInputs(demo_scenario = "quiet"); session$flushReact(); expect_equal(sum(jsonlite::fromJSON(output$nl_rr_radar)$times$n), 0L) })
  down <- function(...) stop("down")
  nq_with(list(fetch_radar_index = down, fetch_radar_pictures = down, fetch_radar_clusters = down), shiny::testServer(nq_env$server, { nq_start(session); expect_false(jsonlite::fromJSON(output$nl_rr_radar)$read); expect_true(jsonlite::fromJSON(output$nl_rr_rain)$read) }))
  nq_with(list(fetch_radar_spots = down, fetch_radar_areas = down), shiny::testServer(nq_env$server, { nq_start(session); session$setInputs(nl_rr = "det|1782900000"); d <- jsonlite::fromJSON(output$nl_rr_det); expect_false(d$read); expect_length(d$spots, 0L) }))
})

test_that("the script escapes every name it draws, and the page credits the Met Office", {
  j <- nl_rain_js(); expect_no_match(j, "__RADAR__", fixed = TRUE); for (v in c("${a.name}", "${a.code}", "${town(", "${o.near}", "${o.i}", "${q.i}", "${q.dr}")) expect_no_match(j, v, fixed = TRUE); expect_match(as.character(nl_radar_note()), "contains Met Office data.*creativecommons.org/licenses/by-sa/4.0")
})
