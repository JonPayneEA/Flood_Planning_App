# The timing log (timing.R) and the summary of it (tools/timing_summary.R).
summary_env <- new.env(parent = globalenv())
source(file.path(app_root, "tools", "timing_summary.R"), local = summary_env)
parse_log <- summary_env$timing_parse

timed_layer <- function(ttl = 60, query = function(sql) data.table(x = 1:3)) {
  k <- load_app_constants(list(FGS_TIMING_LOG = "1"))
  d <- load_data_layer(ttl = ttl, constants = k, stub_query = FALSE)
  d$db_connection <- function() "con"; d$db_run <- function(con, sql) query(sql)
  d
}
raw_log <- function(expr) {
  out <- character()
  withCallingHandlers(expr, message = function(m) { out <<- c(out, conditionMessage(m)); invokeRestart("muffleMessage") })
  unlist(strsplit(out, "\n"))
}
log_of <- function(expr) parse_log(raw_log(expr))

test_that("the log is off by default and then changes nothing", {
  d <- load_data_layer(ttl = 60)
  expect_false(d$TIMING_LOG)
  expect_equal(nrow(log_of({ d$cache_clear(); d$fetch_situation() })), 0L)
})

test_that("a fetch is logged with its query, its rows and whether the cache answered", {
  d <- timed_layer(query = function(sql) { Sys.sleep(0.05); data.table(x = 1:3) })
  l <- log_of({ d$cache_clear(); a <- d$fetch_situation(); b <- d$fetch_situation() })
  expect_equal(a, b)
  expect_equal(l$kind, c("cache_clear", "fetch", "fetch"))
  expect_equal(l$name[2:3], rep("fetch_situation", 2))
  expect_equal(l$cache[2:3], c("miss", "hit"))
  expect_equal(l$queries[2:3], c(1, 0))
  expect_gte(l$query_ms[2], 45); expect_equal(l$rows[2:3], c(3, 3))
})

test_that("an error is logged and still reaches the caller, and the next call is unaffected", {
  bad <- TRUE
  d <- timed_layer(query = function(sql) if (bad) stop("syntax error") else data.table(x = 1L))
  l <- log_of({ d$cache_clear(); expect_error(d$fetch_situation(), "syntax error"); bad <- FALSE; d$fetch_situation() })
  expect_equal(l$ok[l$kind == "fetch"], c(0, 1))
  expect_length(d$.fgs_timing$stack, 0L)
})

test_that("a query belongs to the fetch that made it, not to the one around it", {
  d <- timed_layer()
  inner <- d$timing_wrap(function() d$db_query("select 1"), "inner")
  outer <- d$timing_wrap(function() { inner(); 1 }, "outer")
  l <- log_of({ outer(); d$db_query("select 2") })
  expect_equal(l$name, c("inner", "outer", "outside a fetch"))
  expect_equal(l$queries, c(1, 0, 1))
})

test_that("a line cannot be forged and holds no arguments", {
  d <- timed_layer()
  s <- d$timing_line("page", "a\nFGSTIMING,x", view = "b,c", ms = 1)
  expect_false(grepl("\n", s)); expect_equal(nrow(parse_log(s)), 1L)
  out <- raw_log(try(d$fetch_area_shapes("SECRET123"), silent = TRUE))
  expect_true(any(grepl("fetch_area_shapes", out))); expect_false(any(grepl("SECRET123|SELECT", out)))
})

test_that("sessions are numbered and counted, and the browser's page times are checked", {
  d <- timed_layer()
  srv <- function(input, output, session) d$timing_session(session, input)
  l <- log_of(testServer(srv, {
    session$setInputs(main_tabs = "LRF Situation", timing_page = list(ms = 1234, first = FALSE))
    session$setInputs(timing_page = list(ms = "x", first = FALSE)); session$setInputs(timing_page = list(ms = -5))
    expect_equal(d$.fgs_timing$open, 1L)
  }))
  expect_equal(nrow(l), 1L)
  expect_equal(l$view, "LRF Situation"); expect_equal(l$ms, 1234); expect_equal(l$session, 1)
  expect_equal(d$.fgs_timing$open, 0L)
})

test_that("the summary separates a person's own queries from other people's and ignores other log lines", {
  d <- timed_layer()
  t <- as.POSIXct("2026-12-01 10:00:10", tz = "UTC")
  ln <- function(...) d$timing_line(...)
  lines <- c("2026/12/01 10:00 other noise", 
    paste("2026/12/01 10:00:05 PM:", ln("fetch", "fetch_a", session = 1L, ms = 2000, cache = "miss", queries = 1L, query_ms = 2000, at = t - 2)),
    ln("fetch", "fetch_b", session = 2L, ms = 1000, cache = "miss", queries = 1L, query_ms = 1000, at = t - 3),
    ln("fetch", "fetch_a", session = 1L, ms = 0, cache = "hit", at = t - 1),
    ln("fetch", "fetch_b", session = 1L, ms = 9000, cache = "miss", queries = 1L, query_ms = 9000, at = t - 60),
    ln("page", "change", view = "Overview", session = 1L, ms = 4000, at = t), "FGSTIMING,cut,short")
  l <- parse_log(lines)
  expect_equal(nrow(l), 5L)
  p <- summary_env$timing_pages(l)
  expect_equal(p$median_s, 4); expect_equal(p$own_queries_s, 2); expect_equal(p$others_queries_s, 1)
  q <- summary_env$timing_queries(l)
  expect_equal(q$query, c("fetch_b", "fetch_a")); expect_equal(q$from_cache_pct[2], 50); expect_equal(q$total_s, c(10, 2))
  expect_output(summary_env$timing_report(l), "PAGES")
  expect_output(summary_env$timing_report(l[0, ]), "No timing lines")
})
