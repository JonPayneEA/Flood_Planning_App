make_counter <- function() {
  n <- 0L
  list(fn = function(x) { n <<- n + 1L; data.table(x = x, n = n) }, calls = function() n)
}

test_that("a repeated call is served from the cache", {
  d <- load_data_layer()
  ctr <- make_counter()
  f <- d$with_cache(ctr$fn, "t", ttl = 60)
  d$cache_clear()
  a <- f(1); b <- f(1)
  expect_equal(ctr$calls(), 1L)
  expect_equal(a, b)
  f(2)
  expect_equal(ctr$calls(), 2L)          # different argument, different entry
})

test_that("cached data.tables cannot be corrupted by the caller", {
  d <- load_data_layer(); d$cache_clear()
  f <- d$with_cache(function(x) data.table(v = 1:3), "t", ttl = 60)
  first <- f(1)
  first[, v := v * 100L]                  # by-reference edit
  expect_equal(f(1)$v, 1:3)
})

test_that("entries expire after the ttl", {
  d <- load_data_layer(); d$cache_clear()
  ctr <- make_counter()
  f <- d$with_cache(ctr$fn, "t", ttl = 0.2)
  f(1); Sys.sleep(0.35); f(1)
  expect_equal(ctr$calls(), 2L)
})

test_that("ttl of zero disables caching", {
  d <- load_data_layer(); d$cache_clear()
  ctr <- make_counter()
  f <- d$with_cache(ctr$fn, "t", ttl = 0)
  f(1); f(1)
  expect_equal(ctr$calls(), 2L)
})

test_that("errors are not cached", {
  d <- load_data_layer(); d$cache_clear()
  n <- 0L
  f <- d$with_cache(function(x) { n <<- n + 1L; if (n == 1L) stop("boom"); "ok" }, "t", ttl = 60)
  expect_error(f(1), "boom")
  expect_equal(f(1), "ok")
})

test_that("cache_clear empties it, and the cache stays within its size cap", {
  d <- load_data_layer(); d$cache_clear()
  f <- d$with_cache(function(x) x, "t", ttl = 60)
  for (i in seq_len(d$CACHE_MAX_ENTRIES + 25L)) f(i)
  expect_lte(length(ls(d$.fgs_cache, all.names = TRUE)), d$CACHE_MAX_ENTRIES)
  d$cache_clear()
  expect_length(ls(d$.fgs_cache, all.names = TRUE), 0L)
})


missing_msg <- "[TABLE_OR_VIEW_NOT_FOUND] The table or view `c`.`s`.`fgs_constituency_changes` cannot be found. SQLSTATE: 42P01; line 12 pos 9"

test_that("a missing table is remembered, so switching statements does not re-run a failing query", {
  d <- load_data_layer(); d$cache_clear()
  n <- 0L
  f <- d$with_cache(function(x) { n <<- n + 1L; stop(missing_msg) }, "changes", ttl = 60)
  expect_error(f(1), "TABLE_OR_VIEW_NOT_FOUND"); expect_error(f(1), "TABLE_OR_VIEW_NOT_FOUND"); expect_error(f(1), "TABLE_OR_VIEW_NOT_FOUND")
  expect_equal(n, 1L)                                          # asked once, remembered twice
  expect_error(f(2), "TABLE_OR_VIEW_NOT_FOUND"); expect_equal(n, 2L)   # a different statement is a different question
})

test_that("a missing table is remembered even where results are not cached", {
  d <- load_data_layer(); d$cache_clear()
  n <- 0L
  f <- d$with_cache(function() { n <<- n + 1L; stop(missing_msg) }, "briefings", ttl = 0)
  expect_error(f()); expect_error(f())
  expect_equal(n, 1L)
})

test_that("Refresh (cache_clear) forgets a missing table, so a newly built one is found", {
  d <- load_data_layer(); d$cache_clear()
  built <- FALSE
  f <- d$with_cache(function() if (!built) stop(missing_msg) else "now here", "changes", ttl = 0)
  expect_error(f())
  built <- TRUE
  expect_error(f())                                            # still remembered as missing
  d$cache_clear()
  expect_equal(f(), "now here")
})

test_that("a network error is never remembered: the next attempt tries again", {
  d <- load_data_layer(); d$cache_clear()
  n <- 0L
  f <- d$with_cache(function() { n <<- n + 1L; if (n < 3L) stop("Failed to connect to warehouse abc: Failed to perform HTTP request.") else "ok" }, "x", ttl = 60)
  expect_error(f(), "Failed to connect"); expect_error(f(), "Failed to connect")
  expect_equal(f(), "ok"); expect_equal(n, 3L)
})

test_that("the remembered error keeps its message, so the app can still name the table", {
  d <- load_data_layer(); d$cache_clear()
  f <- d$with_cache(function() stop(missing_msg), "changes", ttl = 60)
  try(f(), silent = TRUE)
  msg <- tryCatch(f(), error = function(e) conditionMessage(e))
  expect_equal(missing_table_info(msg)$table, "fgs_constituency_changes")
})

test_that("geometry entries roll at their own cap, oldest first, and leave other entries alone", {
  d <- load_data_layer(); d$cache_clear()
  d$GEOMETRY_CACHE_ENTRIES <- 3L
  ctr <- make_counter()
  geo   <- d$with_cache(ctr$fn, "geo",   ttl = 60, group = "geometry")
  light <- d$with_cache(ctr$fn, "light", ttl = 60)
  light(1)
  for (i in 1:5) { geo(i); Sys.sleep(0.01) }
  keys <- ls(d$.fgs_cache)
  expect_equal(sum(grepl("^geo\\|", keys)), 3L)               # only the newest three geometry entries remain
  expect_false("geo|1" %in% keys); expect_false("geo|2" %in% keys)
  expect_true(all(c("geo|3", "geo|4", "geo|5") %in% keys))
  expect_true("light|1" %in% keys)                            # the light entry was not evicted by geometry
  before <- ctr$calls(); geo(5); expect_equal(ctr$calls(), before)   # the newest is still a hit
})

test_that("the geometry fetchers are all in the capped group", {
  src <- readLines(file.path(app_root, "data.R"), warn = FALSE)
  for (nm in c("fetch_risk_polygons", "fetch_ea_geometry", "fetch_constituency_geometry", "fetch_constituency_shape", "fetch_constituency_risk_geometry")) {
    line <- grep(paste0("^", nm, "\\s*<- with_cache"), src, value = TRUE)
    expect_length(line, 1L)
    expect_match(line, 'group = "geometry"', info = nm)
  }
})

test_that("the live reads are shared for LIVE_CACHE_SECONDS and not beyond", {
  d <- load_data_layer(ttl = 60); d$cache_clear()
  d$db_query <- function(sql) { d$captured <- c(d$captured, sql); data.table::data.table(flood_area_id = "a", severity_level = 3L) }
  d$fetch_warnings_in_force(); d$fetch_warnings_in_force()
  expect_equal(length(d$captured), 1L)
  d$cache_clear(); d$fetch_warnings_in_force()
  expect_equal(length(d$captured), 2L)
})

test_that("the live cache is off when the cache is off", {
  d <- load_data_layer(ttl = 0); d$cache_clear()
  d$db_query <- function(sql) { d$captured <- c(d$captured, sql); data.table::data.table(flood_area_id = "a", severity_level = 3L) }
  d$fetch_warnings_in_force(); d$fetch_warnings_in_force()
  expect_equal(length(d$captured), 2L)
})

test_that("a session start clears the cache when the data signature has moved on, and not otherwise", {
  d <- load_data_layer(); d$cache_clear()
  ctr <- make_counter()
  f <- d$with_cache(ctr$fn, "t", ttl = 60)
  sig <- "a"; d$fetch_data_signature <- function() sig
  expect_false(d$cache_validate())          # first sight of a signature: nothing to compare
  f(1); f(1); expect_equal(ctr$calls(), 1L)
  expect_false(d$cache_validate())          # unchanged: the cache stays
  f(1); expect_equal(ctr$calls(), 1L)
  sig <- "b"
  expect_true(d$cache_validate())           # the data moved on: cleared
  f(1); expect_equal(ctr$calls(), 2L)
})

test_that("a missing signature leaves the cache alone", {
  d <- load_data_layer(); d$cache_clear()
  ctr <- make_counter()
  f <- d$with_cache(ctr$fn, "t", ttl = 60)
  d$fetch_data_signature <- function() "a"; d$cache_validate(); f(1)
  d$fetch_data_signature <- function() stop("warehouse down")
  expect_false(d$cache_validate())
  d$fetch_data_signature <- function() NA_character_
  expect_false(d$cache_validate())
  f(1); expect_equal(ctr$calls(), 1L)
})

test_that("warm_cache survives failing queries and counts the ones that worked", {
  d <- load_data_layer(); d$cache_clear()
  d$fetch_data_signature <- function() "a"
  d$fetch_recent_statements <- function(n) data.table(statement_id = 7L)
  d$fetch_situation <- function() data.table(x = 1)
  d$fetch_warnings_in_force <- function() stop("table missing")
  seen <- character()
  for (nm in c("fetch_risk_polygons", "fetch_ea_areas_for_statement", "fetch_constituencies_for_statement", "fetch_summary_counts", "fetch_constituency_geometry"))
    local({ n <- nm; d[[n]] <- function(id, day) { seen <<- c(seen, sprintf("%s:%d:%d", n, id, day)); data.table(x = 1) } })
  expect_equal(d$warm_cache(), 6L)          # situation plus the five statement queries; the in-force read failed
  expect_length(seen, 5L)
  expect_true(all(grepl(":7:1$", seen)))
})

test_that("a very long list of areas is cached like any other, and one code's difference is a different entry", {
  d <- load_data_layer(); d$cache_clear()
  ctr <- make_counter()
  f <- d$with_cache(ctr$fn, "t", ttl = 60)
  ids <- sprintf("%03dFWF%05d", seq_len(4000L) %% 1000L, seq_len(4000L))
  a <- f(ids); b <- f(ids)
  expect_equal(ctr$calls(), 1L); expect_equal(a, b); expect_equal(nrow(a), 4000L)
  other <- ids; other[4000L] <- "999FWF99999"                       # same length, last code changed
  expect_equal(f(other)$x[4000L], "999FWF99999"); expect_equal(ctr$calls(), 2L)
  expect_true(all(nchar(ls(d$.fgs_cache, all.names = TRUE), type = "bytes") <= d$CACHE_KEY_MAX_BYTES))
  expect_equal(d$cache_key("t", c("1", "2")), "t|1|2")               # a short key stays readable
  expect_false(d$cache_key("t", paste(ids, collapse = ",")) == d$cache_key("u", paste(ids, collapse = ",")))
})

test_that("a missing table is remembered for a long list too", {
  d <- load_data_layer(); d$cache_clear()
  n <- 0L
  f <- d$with_cache(function(x) { n <<- n + 1L; stop(missing_msg) }, "t", ttl = 60)
  ids <- sprintf("%03dFWF%05d", seq_len(3000L) %% 1000L, seq_len(3000L))
  expect_error(f(ids), "TABLE_OR_VIEW_NOT_FOUND"); expect_error(f(ids), "TABLE_OR_VIEW_NOT_FOUND")
  expect_equal(n, 1L)
})

test_that("the queries that take a list of areas work for a very large event", {
  d <- load_data_layer(ttl = 900); d$cache_clear()
  ids <- sprintf("%03dFWF%05d", seq_len(2500L) %% 1000L, seq_len(2500L))
  for (fn in c("fetch_sites_in_areas", "fetch_episodes_for_areas", "fetch_area_shapes")) expect_no_error(d[[fn]](ids))
  asked <- paste(d$captured, collapse = " ")
  expect_true(all(vapply(ids[c(1L, 1000L, 2500L)], grepl, logical(1), x = asked, fixed = TRUE)))
})

test_that("the level traces can be read for as many gauges as the pages ask for", {
  d <- load_data_layer(ttl = 900); d$cache_clear()
  uris <- sprintf("http://environment.data.gov.uk/flood-monitoring/id/measures/E%05d-level-stage-i-15_min-mASD", seq_len(300L))
  expect_no_error(d$fetch_level_traces(uris)); asked <- paste(d$captured, collapse = " ")
  expect_true(all(vapply(uris[c(1L, 150L, 300L)], grepl, logical(1), x = asked, fixed = TRUE)))
})
