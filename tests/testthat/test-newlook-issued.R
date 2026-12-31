# Issued and forecast (newlook_issued.R): what counts as not known, the periods, the counts, and the view on the demo data.

source(file.path(app_root, "theme.R"), local = FALSE)
ni_consts <- load_app_constants()
for (n in setdiff(ls(ni_consts, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, ni_consts), envir = globalenv())
NI_FILES <- c("newlook.R", "newlook_rapid.R", "newlook_messages.R", "newlook_issued.R", "newlook_sites.R", "newlook_explore.R", "newlook_report.R", "newlook_rain.R", "newlook_radar.R", "newlook_catch.R", "newlook_net.R")
for (f in NI_FILES) source(file.path(app_root, f), local = FALSE)
ni_env <- local({
  env <- new.env(parent = globalenv()); for (n in ls(ni_consts, all.names = TRUE)) assign(n, get(n, ni_consts), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0; old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", NI_FILES, "app_server.R")) source(f, local = env); env$db_query <- function(sql) stop("blocked"); env
})
ni_with <- function(swap, code) { keep <- mget(names(swap), envir = ni_env); on.exit(for (n in names(keep)) assign(n, keep[[n]], envir = ni_env)); for (n in names(swap)) assign(n, swap[[n]], envir = ni_env); force(code) }
ni_start <- function(session) { session$setInputs(refresh_data = 0, main_tabs = NL_REPORTS, statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf", nl_rep = "issued"); session$flushReact() }
ni_html <- function(output) as.character(output$nl_i_body$html); ni_head <- function(output) sub("^.*?<h2[^>]*>([^<]*)</h2>.*$", "\\1", gsub("\n", " ", ni_html(output)), perl = TRUE); ni_n <- function(output) as.integer(gsub(",", "", sub(" .*$", "", ni_head(output)))); ni_csv <- function(output) fread(output$nl_i_csv)
D <- function(x) as.Date(x)

test_that("the source comes from the sixth character of the area code", {
  expect_equal(nl_f_source(substr(c("061FWF23Goring", "061FAG22LamVal", "111WACWHI", "053WAT1", "054FWB2", "XX", NA), 6L, 6L)), c(1L, 4L, 2L, 2L, 3L, 5L, 5L))
})

test_that("no forecast held is not known, a forecast that drew no polygon is Very Low", {
  expect_equal(nl_f_risk(c(3L, 0L, 0L, 0L, 0L, NA), c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE), c(FALSE, TRUE, FALSE, TRUE, TRUE, TRUE), c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE)), c(3L, 0L, -1L, -1L, -1L, -1L))
  d <- D("2026-11-10"); expect_equal(nl_f_held(d + -1:5, d), c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)); expect_equal(nl_f_held(d + 0:1, d, before = TRUE), c(FALSE, TRUE)); expect_false(any(nl_f_held(d, NULL)))
  x <- data.frame(day = d + c(0, 9), level = 3L, src = "F", rank_any = 0L, rank_before = 0L, worked = 1L, current = 1L, n = 1L); v <- nl_f_counts(x, d); expect_equal(v$any, c(0L, -1L)); expect_equal(v$before, c(-1L, -1L)); expect_true(all(nl_f_counts(x, NULL)$any == -1L)); expect_null(nl_f_counts(NULL, d))
})

test_that("periods are days, weeks or months that join up and cover every day once", {
  a <- D("2026-01-15"); for (n in c(0L, 44L, 45L, 299L, 300L, 800L)) { b <- nl_f_bins(a, a + n); expect_equal(b$from[1L], a); expect_equal(b$to[nrow(b)], a + n); if (nrow(b) > 1L) expect_true(all(b$from[-1L] == b$to[-nrow(b)] + 1)); expect_true(all(b$to >= b$from)) }
  expect_equal(nrow(nl_f_bins(a, a + 44L)), 45L); expect_equal(nl_f_bins(a, a + 800L)$from[2L], D("2026-02-01"))
  expect_equal(c(nl_f_span(a, a), nl_f_span(a, a + 2), nl_f_span(a, a + 20), nl_f_span(a - 30, a)), c("15 January 2026", "15 to 17 January 2026", "15 January to 4 February 2026", "16 December 2025 to 15 January 2026"))
})

test_that("storms come newest first, without those to come, and the comparison adds up", {
  ev <- data.frame(season = "S", name = c("A", "B", "C"), impact_start = D(c("2026-01-10", "2026-02-10", "2027-01-01")), impact_end = c(D("2026-01-11"), NA, D("2027-01-02"))); s <- nl_f_storms(ev, D("2026-12-01")); expect_equal(s$name, c("B", "A")); expect_equal(s$to[1L], D("2026-02-10")); expect_null(nl_f_storms(NULL, D("2026-12-01")))
  d <- data.frame(day = D(c("2026-01-09", "2026-01-10", "2026-01-12", "2026-02-10")), level = c(3L, 2L, 1L, 3L), src = c(1L, 2L, 1L, 4L), any = c(2L, 0L, -1L, 4L), before = 0L, n = c(5L, 3L, 2L, 7L))
  f <- nl_f_compare(d, s, 1L, "all", "any")[[2L]]; expect_equal(c(f$n, f$low, f$known), c(10, 5, 8)); expect_equal(unname(f$src), c(7, 3, 0, 0, 0)); expect_equal(nl_f_compare(d, s, 0L, "all", "any")[[2L]]$n, 3L); expect_equal(nl_f_compare(d, s, 1L, "w", "any")[[2L]]$n, 5L); expect_equal(nl_f_compare(d, s, 1L, "s", "any")[[2L]]$n, 2L); expect_equal(nl_f_compare(d, s, 1L, "a", "before")[[2L]]$risk[["0"]], 5L)
})

test_that("no polygon is named as Very Low, never as no risk", {
  expect_equal(NL_F_RISK[["0"]], "Very Low, no polygon"); expect_false(any(grepl("no risk", tolower(c(readLines(file.path(app_root, "newlook_issued.R")), NL_F_RISK)))))
})

test_that("the headline, the grid, the list and the download agree, whatever is chosen", {
  shiny::testServer(ni_env$server, {
    ni_start(session); n <- ni_n(output); expect_gt(n, 50L); expect_equal(nrow(ni_csv(output)), n); expect_match(ni_head(output), "around Storm Demo"); expect_match(ni_html(output), "Every storm, side by side"); expect_match(as.character(output$nl_i_tools$html), "One day more either side")
    session$setInputs(nl_x = "fbuf|more"); expect_gte(ni_n(output), n); session$setInputs(nl_x = "fbuf|less"); expect_equal(ni_n(output), n); for (i in 1:20) session$setInputs(nl_x = paste0("fbuf|", c("less", "less"))[1L + i %% 2L]); expect_match(as.character(output$nl_i_tools$html), "disabled"); session$setInputs(nl_x = "fbuf|more"); expect_equal(ni_n(output), n)
    d <- ni_csv(output); k <- sum(d$Source == "River" & d$`Forecast risk that day` == "Medium"); session$setInputs(nl_x = "fcell|1,3"); expect_equal(nrow(ni_csv(output)), k); expect_match(ni_html(output), sprintf("The %d you chose", k)); expect_equal(ni_n(output), n); session$setInputs(nl_x = "fcell|1,3"); expect_equal(nrow(ni_csv(output)), n)
    session$setInputs(nl_x = "fbasis|before"); expect_match(ni_head(output), "an earlier forecast"); session$setInputs(nl_x = "fcell|0,2"); expect_true(all(ni_csv(output)$`From forecasts before the day` == "Low")); session$setInputs(nl_x = "fbasis|any")
    day <- substr(d$`Issued, UTC`[nrow(d)], 1L, 10L); session$setInputs(nl_x = paste0("fbin|", day)); expect_equal(nrow(ni_csv(output)), sum(substr(d$`Issued, UTC`, 1L, 10L) == day)); expect_equal(ni_n(output), nrow(ni_csv(output))); session$setInputs(nl_x = "fclear|"); expect_equal(ni_n(output), n)
    a <- 0L; for (v in c("w", "a")) { session$setInputs(nl_x = paste0("fkind|", v)); a <- a + ni_n(output) }; expect_equal(a, n); session$setInputs(nl_x = "fkind|s"); expect_true(all(ni_csv(output)$Level == "Severe flood warning")); session$setInputs(nl_x = "fkind|all")
    session$setInputs(nl_x = "fstorm|2025-26|Third demo"); expect_match(ni_head(output), "around Storm Third demo"); expect_match(ni_html(output), "in Storm Second demo, so some of these belong to both"); session$setInputs(nl_x = "fstorm|2025-26|Old demo"); expect_match(ni_html(output), "The forecast is not known for")
    session$setInputs(nl_x = "fmode|dates"); expect_match(as.character(output$nl_i_tools$html), 'type="date"', fixed = TRUE); session$setInputs(nl_x = paste0("ffrom|", Sys.Date() - 200)); w <- ni_n(output); expect_equal(nrow(ni_csv(output)), w); session$setInputs(nl_x = "ffrom|0002-01-01"); expect_equal(ni_n(output), w); session$setInputs(nl_x = "ffrom|x' OR 1=1"); expect_equal(ni_n(output), w)
    session$setInputs(nl_x = paste0("fto|", Sys.Date() - 260)); expect_equal(nrow(ni_csv(output)), ni_n(output)); session$setInputs(nl_x = "more|"); expect_equal(lengths(regmatches(ni_html(output), gregexpr("data-nl-go", ni_html(output)))), 2L * NL_X_PAGE)
  })
})

test_that("what cannot be read is said to be so, never shown as none", {
  down <- function(...) stop("no such table"); go <- function(swap, code) ni_with(swap, shiny::testServer(ni_env$server, { ni_start(session); code(session, output) }))
  go(list(fetch_issued_counts = down, fetch_issued_rows = down), function(session, output) { expect_match(ni_html(output), "could not be read. Some may have been"); expect_match(names(fread(output$nl_i_csv, sep = "\n")), "Note"); expect_no_match(ni_html(output), "No alerts") })
  none <- function(k) { f <- ni_env[[k]]; function(...) f(...)[0] }; e <- c("fetch_issued_counts", "fetch_issued_rows", "fetch_forecast_days", "fetch_named_events"); go(stats::setNames(lapply(e, none), e), function(session, output) { expect_match(ni_head(output), "^No alerts and warnings issued"); expect_match(as.character(output$nl_i_tools$html), "No named storm is stored yet") })
  go(list(fetch_issued_rows = down), function(session, output) { expect_match(ni_html(output), "The list could not be read"); expect_gt(ni_n(output), 50L) })
  go(list(fetch_forecast_days = down), function(session, output) { expect_match(ni_html(output), "nothing is shown as Very Low without a polygon"); expect_false(any(ni_csv(output)$`Forecast risk that day` == "Very Low, no polygon")) })
  go(list(fetch_named_events = down), function(session, output) { expect_match(as.character(output$nl_i_tools$html), "The named storms could not be read"); expect_match(as.character(output$nl_i_tools$html), 'type="date"', fixed = TRUE); expect_no_match(ni_html(output), "side by side"); expect_gt(ni_n(output), 0L) })
})

test_that("it is on Reports, and Explore has the way in", {
  t <- as.character(nl_reports_tab()); expect_match(t, 'data-nl-rep="issued"', fixed = TRUE); expect_match(t, 'id="nl_rep_season"', fixed = TRUE); expect_match(as.character(nl_m_sets("Every message")), 'data-nl-rep="issued"', fixed = TRUE); expect_false(NL_F_SET %in% unlist(NL_X_SETS))
  shiny::testServer(ni_env$server, { ni_start(session); n <- ni_n(output); session$setInputs(nl_rep = "season"); session$setInputs(nl_x = "fkind|s"); session$setInputs(nl_rep = "issued"); expect_equal(ni_n(output), n) })      # its events are heard only while it is open
})
