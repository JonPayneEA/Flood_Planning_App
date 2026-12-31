# The season report (newlook_report.R): where a season starts and stops, what is usual, what is not known, and the page on the demo data.

source(file.path(app_root, "theme.R"), local = FALSE)
nq_c <- load_app_constants()
for (n in setdiff(ls(nq_c, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, nq_c), envir = globalenv())
NQ_ALL <- c("newlook.R", "newlook_rapid.R", "newlook_messages.R", "newlook_issued.R", "newlook_sites.R", "newlook_explore.R", "newlook_report.R", "newlook_rain.R", "newlook_radar.R", "newlook_catch.R", "newlook_net.R")
for (f in NQ_ALL) source(file.path(app_root, f), local = FALSE); if (!exists("NOT_RECORDED_EA_AREA")) NOT_RECORDED_EA_AREA <- "Not recorded"
nqr <- local({
  env <- new.env(parent = globalenv()); for (n in ls(nq_c, all.names = TRUE)) assign(n, get(n, nq_c), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0; old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", NQ_ALL, "app_server.R")) source(f, local = env); env$db_query <- function(sql) stop("blocked"); env
})
nqr_with <- function(swap, code) { keep <- mget(names(swap), envir = nqr); on.exit(for (n in names(keep)) assign(n, keep[[n]], envir = nqr)); for (n in names(swap)) assign(n, swap[[n]], envir = nqr); force(code) }
nqr_start <- function(session, season = "", area = "") { session$setInputs(refresh_data = 0, main_tabs = NL_REPORTS, statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf", nl_q_season = season, nl_q_area = area); session$flushReact() }
nqr_txt <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html))); D <- function(x) as.Date(x)

test_that("a season runs from 1 September to 31 August, and only full ones are held", {
  expect_equal(nl_q_year(D(c("2026-08-31", "2026-09-01", "2027-01-01"))), c(2025L, 2026L, 2026L)); expect_equal(nl_q_name(c(2026L, 1999L)), c("2026-27", "1999-00"))
  expect_equal(nl_q_seasons(D("2013-03-10"), D("2015-12-31")), 2015:2013); expect_equal(nl_q_seasons(D("2013-09-01"), D("2013-10-01")), 2013L); expect_equal(nl_q_seasons(D("2013-09-02"), D("2015-01-01")), 2014L); expect_length(nl_q_seasons(D("2026-10-01"), D("2026-12-01")), 0L)
})

test_that("a season so far meets the others to the same day and month", {
  expect_equal(nl_q_cut(2019L, D("2026-12-30"), TRUE), D("2019-12-30")); expect_equal(nl_q_cut(2019L, D("2027-03-05"), TRUE), D("2020-03-05")); expect_equal(nl_q_cut(2022L, D("2028-02-29"), TRUE), D("2023-02-28")); expect_equal(nl_q_cut(2019L, D("2026-12-30"), FALSE), D("2020-08-31")); expect_equal(nl_q_cut(2026L, D("2026-09-01"), TRUE), D("2026-09-01"))
})

test_that("notice that is not known is not counted as none", {
  d <- D("2026-11-10"); expect_equal(nl_q_notice(rep(d, 6), D(c("2026-11-08", "2026-11-10", NA, NA, NA, NA)), c(1, 1, 1, 0, 1, 1), c(1, 1, 1, 1, 0, 1), d), c(2L, 1L, 0L, NA, NA, 0L)); expect_true(is.na(nl_q_notice(d, NA, 1, 1, NULL)))
})

test_that("small usual numbers get no percentage, and people are not read as nought", {
  expect_equal(nl_q_vs(118, 100), "18% more than usual (100)"); expect_equal(nl_q_vs(82, 100), "18% fewer than usual (100)"); expect_equal(nl_q_vs(103, 100), "About usual (100)"); expect_equal(nl_q_vs(4, 2.2), "Usually 2"); expect_equal(nl_q_vs(4, NA), "")
  expect_equal(c(nl_q_diff(5, 2), nl_q_diff(5, NA), nl_q_diff(120, 100), nl_q_diff(80, 100), nl_q_diff(100, 100)), c("Too few", "-", "+20%", "\u221220%", "0%"))
  ex <- data.frame(area_id = c("a", "b"), people = c(100, 50), people_split = c(80, NA)); expect_equal(nl_q_people(c("a", "b", "gone"), ex), 130); expect_true(is.na(nl_q_people("a", NULL))); expect_true(is.na(nl_q_people("gone", ex))); expect_equal(nl_q_round(NA), "Not read"); expect_equal(nl_q_round(346200), "346k"); expect_equal(nl_q_round(1234000), "1.2m")
})

test_that("a gap in the record is named only when there is one", {
  s <- function(a, b) data.frame(file_end = as.POSIXct(a, tz = "UTC"), log_start = as.POSIXct(b, tz = "UTC")); expect_equal(nl_q_gap(s("2026-06-08 10:00", "2026-06-17 09:00")), D(c("2026-06-09", "2026-06-16"))); expect_null(nl_q_gap(s("2026-06-08", "2026-06-09"))); expect_null(nl_q_gap(s("2026-07-01", "2026-06-09"))); expect_null(nl_q_gap(NULL)); expect_null(nl_q_gap(s(NA, "2026-06-09")))
})

test_that("the page's figures are those of a plain count, for a season so far, a past one and one area", {
  raw <- as.data.frame(nqr$fetch_season_counts()); own <- as.data.frame(nqr$fetch_area_owners()); raw$owner <- own$ea_area[match(raw$code, own$area_id)]; today <- as.Date(format(Sys.time(), tz = "UTC")); y <- nl_q_year(today)
  count <- function(y0, area = NULL, md = NULL) { a <- D(paste0(y0, "-09-01")); b <- D(paste0(y0 + 1, "-08-31")); k <- raw$day >= a & raw$day <= b; if (!is.null(md)) k <- k & raw$day <= nl_q_cut(y0, today, TRUE); if (!is.null(area)) k <- k & raw$owner == area; sum(raw$n[k]) }
  shiny::testServer(nqr$server, {
    nqr_start(session); h <- nqr_txt(output$nl_q_head); n <- count(y, md = TRUE); expect_match(h, sprintf("So far this season, %s alert", nl_num(n)), fixed = TRUE); u <- mean(vapply(2013:(y - 1L), count, 0, md = TRUE)); if (abs(n / u - 1) >= 0.05) expect_match(h, sprintf("%.0f%% %s than usual", 100 * abs(n / u - 1), if (n > u) "more" else "fewer"), fixed = TRUE)
    b <- nqr_txt(output$nl_q_body); expect_match(b, "How the season has built up"); expect_match(b, "2013-14"); expect_match(b, "Demo"); expect_match(as.character(output$nl_q_body$html), "<path class=\"m\"", fixed = TRUE); expect_no_match(b, "Part of the record is missing"); d <- fread(output$nl_q_csv); expect_equal(sum(d$Issued), n); expect_equal(sum(d$Usual), u, tolerance = 0.01)
    session$setInputs(nl_q_season = "2019"); expect_match(nqr_txt(output$nl_q_head), sprintf("In 2019-20, %s alerts and warnings", nl_num(count(2019))), fixed = TRUE); expect_match(nqr_txt(output$nl_q_head), "Season report, 2019-20. All of England.", fixed = TRUE); expect_match(nqr_txt(output$nl_q_body), "How the season built up"); a <- own$ea_area[1L]; session$setInputs(nl_q_area = a); expect_match(nqr_txt(output$nl_q_head), sprintf("%s alerts and warnings in %s", nl_num(count(2019, a)), a), fixed = TRUE)
    session$setInputs(nl_q_area = "", nl_q_season = "2013"); expect_match(nqr_txt(output$nl_q_head), "first full season held"); expect_no_match(nqr_txt(output$nl_q_head), "NaN|NA "); session$setInputs(nl_q_season = "1900", nl_q_area = "nowhere"); expect_match(nqr_txt(output$nl_q_head), "So far this season")
  })
})

test_that("nothing is read until the page is open, and what cannot be read is said to be so", {
  n <- 0L; f <- nqr$fetch_season_counts; nqr_with(list(fetch_season_counts = function() { n <<- n + 1L; f() }), shiny::testServer(nqr$server, { session$setInputs(refresh_data = 0, main_tabs = "Now", statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf"); session$flushReact(); expect_equal(n, 0L); expect_error(output$nl_q_head) }))
  down <- function(...) stop("no such table"); go <- function(swap, code) nqr_with(swap, shiny::testServer(nqr$server, { nqr_start(session); code(output) }))
  go(list(fetch_season_counts = down), function(o) { expect_match(nqr_txt(o$nl_q_head), "could not be read"); expect_match(names(fread(o$nl_q_csv, sep = "\n")), "Note") })
  go(list(fetch_area_exposure = down), function(o) expect_match(nqr_txt(o$nl_q_head), "Not read People living in them")); go(list(fetch_named_events = down), function(o) expect_match(nqr_txt(o$nl_q_body), "named storms could not be read")); go(list(fetch_area_owners = down), function(o) expect_match(nqr_txt(o$nl_q_body), "Not recorded"))
  go(list(fetch_message_span = function() data.table(file_end = as.POSIXct(Sys.time() - 86400 * 60), log_start = as.POSIXct(Sys.time() - 86400 * 40))), function(o) expect_match(nqr_txt(o$nl_q_body), "Part of the record is missing"))
  go(list(fetch_season_counts = function() f()[0]), function(o) expect_match(nqr_txt(o$nl_q_head), "No full season is held yet"))
})
