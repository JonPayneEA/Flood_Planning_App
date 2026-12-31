# River network (newlook_net.R): the layout, the check against the stored links, what counts as not known, the threshold rule, and what the page says when a table is missing.

source(file.path(app_root, "theme.R"), local = FALSE)
nn_consts <- load_app_constants()
for (n in setdiff(ls(nn_consts, all.names = TRUE), ls(globalenv(), all.names = TRUE))) assign(n, get(n, nn_consts), envir = globalenv())
NN_FILES <- c("newlook.R", "newlook_rapid.R", "newlook_messages.R", "newlook_issued.R", "newlook_sites.R", "newlook_explore.R", "newlook_report.R", "newlook_rain.R", "newlook_radar.R", "newlook_catch.R", "newlook_net.R")
for (f in NN_FILES) source(file.path(app_root, f), local = FALSE)
nn_env <- local({
  env <- new.env(parent = globalenv()); for (n in ls(nn_consts, all.names = TRUE)) assign(n, get(n, nn_consts), envir = env)
  env$DEMO_MODE <- TRUE; env$NEW_LOOK <- TRUE; env$AUTO_REFRESH_SECONDS <- 0; env$CACHE_TTL_SECONDS <- 0; old <- setwd(app_root); on.exit(setwd(old))
  for (f in c("theme.R", "guide.R", NN_FILES, "app_server.R")) source(f, local = env); env$db_query <- function(sql) stop("blocked"); env
})
nn_with <- function(swap, code) { keep <- mget(names(swap), envir = nn_env, inherits = TRUE); own <- vapply(names(swap), exists, logical(1), envir = nn_env, inherits = FALSE); on.exit(for (n in names(keep)) if (own[[n]]) assign(n, keep[[n]], envir = nn_env) else rm(list = n, envir = nn_env)); for (n in names(swap)) assign(n, swap[[n]], envir = nn_env); force(code) }
nn_start <- function(session, view = "net") { session$setInputs(refresh_data = 0, main_tabs = "Rivers and rain", statement_id = "4812", day_index = "1", demo_scenario = "developing", demo_problem = FALSE, nl_kind = "lrf", nl_rr_view = view); session$flushReact() }
nn_net <- NL_NETS$eden
# What job 46 traced from the live Environment Agency service on 24 December 2026, with the gauges between two stops.
nn_links <- c("760101" = "760112", "760112" = "760115", "760115" = "760502", "760502" = "762505", "762505" = "762540", "762540" = "765512", "765512" = NA, "761605" = "761659", "761659" = "762007", "762007" = "762505", "761706" = "761659", "761260" = "761104", "761104" = "762007",
  "765005" = "765052", "765052" = "765013", "765013" = "765045", "765045" = "765090", "765090" = "765100", "765100" = "765512", "765850" = "765013", "764050" = "764010", "764010" = "764020", "764020" = "764070", "764070" = "765512", "762510" = "762540", "763308" = "762540")
nn_gauges <- data.frame(code = names(nn_links), name = paste("Gauge", names(nn_links)), river = "River A", km2 = 100, quality = "checked", reason = "", downstream = unname(nn_links), stringsAsFactors = FALSE)
nn_steps <- function(s, v) paste(sprintf("%d:%.3f", s, v), collapse = ","); nn_lev <- function(steps, codes = nl_net_codes(nn_net)) data.frame(measure_uri = paste0("m:", codes), code = codes, steps = steps, stringsAsFactors = FALSE)
nn_feed <- function(d = nn_gauges, lev = nn_lev(nn_steps(0:228, 1)), thr = NULL, rain = NULL, ...) nl_net_feed(nn_net, d, lev, 1000, thr, rain, ...)
nn_of <- function(f, k) Filter(function(s) s$k == k, f$stops)[[1L]]

test_that("the diagram holds 23 gauges once, inside its frame, with stops in order and labels apart", {
  k <- nl_net_codes(nn_net); expect_length(k, 23L); expect_false(anyDuplicated(k) > 0L); id <- vapply(nn_net$branches, `[[`, "", "id")
  for (b in nn_net$branches) { expect_true(all(diff(c(b$x0, b$stops, b$at)) > 0)); expect_true(all(diff(b$stops) >= 120)); expect_true(b$y > 40 && b$y < nn_net$h - 30); if (!is.null(b$to)) { p <- nn_net$branches[[match(b$to, id)]]; expect_true(b$at > p$x0 && b$at < max(p$stops)); expect_false(b$at %in% p$stops) } }
})

test_that("the diagram agrees with the links job 46 traced, also through gauges it leaves out", {
  expect_equal(sum(is.na(nl_net_next(nn_net))), 1L); expect_length(nl_net_check(nn_net, nn_gauges), 0L)
  d <- nn_gauges; d$downstream[d$code == "765090"] <- "760502"; expect_match(nl_net_check(nn_net, d), "Gauge 765045 leads to Gauge 760502, not Gauge 765512", fixed = TRUE)
  d <- nn_gauges; d$downstream[d$code == "765090"] <- "765045"; expect_length(nl_net_check(nn_net, d), 0L + (1L))      # a loop does not hang, and is reported
  expect_match(nl_net_check(nn_net, nn_gauges[nn_gauges$code != "763308", ]), "Gauge 763308 is not in the stored network", fixed = TRUE)
  d <- nn_gauges; d$downstream[d$code == "765512"] <- "760101"; expect_match(nl_net_check(nn_net, d), "not the end of the river"); f <- nn_feed(d); expect_length(f$bad, 1L); expect_null(f$stops)
})

test_that("a reading that is missing is sent as not known, and the page ends where half of the gauges have reported", {
  k <- nl_net_codes(nn_net); s <- rep(nn_steps(0:220, 1), 23L); s[1:3] <- nn_steps(0:228, 2); s[4L] <- ""; s[5L] <- nn_steps(c(0:100, 105:220), 1); f <- nn_feed(lev = nn_lev(s)); expect_equal(f$end, (1000 + 220) * 900)
  v <- nn_of(f, k[5L])$v; expect_length(v, 217L); expect_equal(which(is.na(v)), 98:101); expect_true(all(is.na(nn_of(f, k[4L])$v))); expect_equal(tail(nn_of(f, k[1L])$v, 1L), 2)
  f <- nn_feed(lev = nn_lev(nn_steps(0:3, 1))); expect_equal(f$end, 1003 * 900); expect_equal(sum(!is.na(f$stops[[1L]]$v)), 4L); expect_true(is.na(nn_feed(lev = nn_lev(""))$end)); expect_true(nn_feed(lev = nn_lev(""))$levels); expect_false(nn_feed(lev = NULL)$levels); expect_true(is.na(nn_feed(lev = NULL)$end))
  expect_match(as.character(jsonlite::toJSON(nn_feed(lev = nn_lev(s)), auto_unbox = TRUE, na = "null")), "null", fixed = TRUE); expect_false(nn_feed(d = NULL)$read); expect_length(nn_feed(d = nn_gauges[0L, ])$stops, 0L)
})

test_that("rain hours are lined up with the newest stored, and absent hours stay absent", {
  e <- 1792929600; r <- data.table(t = e - c(0, 2) * 3600, code = "765512", mm = c(1.234, 0)); m <- nn_of(nn_feed(rain = r), "765512")$mm; expect_length(m, 75L); expect_equal(tail(m, 3L), c(0, NA, 1.23)); expect_true(all(is.na(nn_of(nn_feed(rain = r), "760101")$mm))); expect_true(is.na(nn_feed()$rain))
})

test_that("of two measures at a gauge the fuller one is read, and long names are shortened only when they match", {
  l <- rbind(data.frame(measure_uri = "m:old", code = "765512", steps = "1:9"), nn_lev(nn_steps(0:228, 1))); s <- nn_of(nn_feed(lev = l, board = "m:765512"), "765512"); expect_equal(s$u, "m:765512"); expect_true(s$page); expect_false(nn_of(nn_feed(lev = l), "765512")$page)
  d <- nn_gauges; d$name[d$code == "764010"] <- "Harraby Green Business Park"; d$name[d$code == "764070"] <- "Somewhere else"; expect_equal(nn_of(nn_feed(d), "764010")$n, "Harraby Green"); expect_equal(nn_of(nn_feed(d), "764070")$n, "Somewhere else")
})

test_that("the threshold is the one River gauges uses", {
  now <- Sys.time(); raw <- data.frame(measure_uri = c("a", "a", "a", "a", "b", "c", "c"), target_area = c("X", "X", "Y", "Y", "X", "Z", NA), type = c("RES", "ACTCON", "ACTCON", "RES", "ACTCON", "ACTCON", "RES"), value_in_measure_unit = c(3, 1, 2, 2.5, 1.4, 2.2, 0.1), last_value = 1, last_time = now, value_3h_ago = 1, stringsAsFactors = FALSE)
  g <- nl_gauges(raw, now); mine <- nl_net_thresholds(transform(raw, value = value_in_measure_unit), g$measure_uri); expect_equal(mine, g$threshold); expect_equal(nl_net_thresholds(transform(raw, value = value_in_measure_unit), c("a", "zz", NA)), c(2.5, NA, NA)); expect_true(is.na(nl_net_thresholds(NULL, "a")))
})

test_that("nothing is read until the page is open, and only a gauge on the board can be opened", {
  n <- 0L; nn_with(list(fetch_network_gauges = local({ f <- nn_env$fetch_network_gauges; function() { n <<- n + 1L; f() } }), fetch_threshold_board = local({ f <- nn_env$fetch_threshold_board; function() { b <- f(); b$measure_uri[1L] <- "demo:net:765512"; b } })), shiny::testServer(nn_env$server, {
    nn_start(session, "fc"); expect_error(output$nl_nn_feed); expect_equal(n, 0L); session$setInputs(nl_rr_view = "net"); f <- jsonlite::fromJSON(output$nl_nn_feed, simplifyVector = FALSE); expect_length(f$stops, 23L); expect_equal(f$river, "River Garrow"); expect_length(f$stops[[1L]]$v, 217L); expect_false(is.null(f$stops[[1L]]$lim)); expect_true(f$limits)
    p <- vapply(f$stops, function(s) isTRUE(s$page), TRUE); expect_equal(sum(p), 1L); shown <- function() as.character(output$nl_gauge$html); b <- nn_env$fetch_threshold_board(); at <- b$gauge_station[1L]; other <- b$gauge_station[6L]; session$setInputs(nl_rr = paste0("river|", b$measure_uri[6L])); first <- shown()
    session$setInputs(nl_nn = "open|demo:net:760101"); expect_equal(shown(), first); session$setInputs(nl_nn = "bad|demo:net:765512"); expect_equal(shown(), first); session$setInputs(nl_nn = "open|demo:net:765512"); expect_false(identical(shown(), first)); expect_match(shown(), sub("^Demo ", "", at), fixed = TRUE)
  }))
})

test_that("each missing table is told apart", {
  down <- function(...) stop("no such table"); go <- function(swap) nn_with(swap, { out <- NULL; shiny::testServer(nn_env$server, { nn_start(session); out <<- jsonlite::fromJSON(output$nl_nn_feed, simplifyVector = FALSE) }); out })
  expect_false(go(list(fetch_network_gauges = down))$read); expect_false(go(list(fetch_network_levels = down))$levels); f <- go(list(fetch_fw_thresholds = down)); expect_false(f$limits); expect_length(f$stops, 23L); f <- go(list(fetch_catchment_rain = down)); expect_null(f$rain); expect_false(is.null(f$end))
  f <- go(list(fetch_network_gauges = function() transform(nn_env$fetch_network_gauges_real(), downstream = NA)) |> (\(x) { nn_env$fetch_network_gauges_real <- nn_env$fetch_network_gauges; x })()); expect_gt(length(f$bad), 10L)
})

test_that("a threshold that was not read is not called unlinked, and a past time is named in the headline", {
  j <- nl_net_js(); expect_match(j, "D.limits ? 'No threshold linked' : 'Threshold not read'", fixed = TRUE); expect_match(j, "head ? head + s[0].toLowerCase()", fixed = TRUE)
})

test_that("the script escapes what it is given and the page names its parts", {
  h <- as.character(nl_net_section()); for (i in c("nl_nn_map", "nl_nn_t", "nl_nn_play", "nl_nn_tb", "nl_nn_wt", "nl_nn_ch")) expect_match(h, sprintf('id="%s"', i), fixed = TRUE); expect_match(h, "not for use in an incident", fixed = TRUE)
  expect_false(grepl("\\$\\{s\\.(n|r|k)\\}(<|\")", gsub("textContent = `[^`]*`|aria-label', `[^`]*`", "", nl_net_js())))
})

nn_stored <- function() nl_net_stored(nn_env$fetch_river_diagrams())
test_that("the layouts job 46 stored come out in the same shape as the one placed by hand, and agree with the links", {
  all <- nn_stored(); expect_equal(names(all)[1L], "eden"); expect_equal(unname(vapply(all, `[[`, "", "name")), c("River Eden", "River Elder", "River Garrow (automatic layout)")); g <- as.data.frame(nn_env$fetch_network_gauges())
  for (n in all[-1L]) { expect_length(nl_net_check(n, g), 0L); id <- vapply(n$branches, `[[`, "", "id"); for (b in n$branches) { expect_true(all(diff(c(b$x0, b$stops, b$at)) > 0)); expect_true(all(diff(b$stops) >= 119)); if (!is.null(b$to)) expect_true(b$at < max(n$branches[[match(b$to, id)]]$stops)) } }
  f <- nl_net_feed(all[["762007"]], g, nn_lev(nn_steps(0:228, 1), nl_net_codes(all[["762007"]])), 1000, NULL, NULL); expect_equal(f$flows, "River Garrow"); expect_equal(f$river, "River Elder"); expect_equal(f$branches[[1L]]$labels[[1L]]$t, "River Elder"); expect_gt(f$traced, 0)
  expect_equal(names(nl_net_stored(NULL)), "eden"); expect_equal(names(nl_net_stored(nn_env$fetch_river_diagrams()[0L, ])), "eden")
})

test_that("a stored diagram with a missing or doubled figure is left out, and the others stay", {
  d <- as.data.frame(nn_env$fetch_river_diagrams()); foot <- unique(d$diagram_id); x <- d; x$stop_x[x$diagram_id == foot[1L]][1L] <- NA; expect_equal(names(nl_net_stored(x)), c("eden", foot[2L]))
  x <- rbind(d, d[1L, ]); expect_equal(names(nl_net_stored(x)), c("eden", foot[2L])); x <- d; x$joins_branch[which(!is.na(x$joins_branch))[1L]] <- 99; expect_equal(names(nl_net_stored(x)), c("eden", foot[2L]))
})

test_that("a link to a gauge on the same stretch counts as a link to the one that is drawn", {
  net <- list(branches = list(list(id = "b0", y = 72, x0 = 10, stops = c(A = 60, B = 200)))); d <- data.frame(code = c("A", "B", "B2"), name = c("A", "B", "B2"), downstream = c("B2", NA, NA))
  expect_length(nl_net_check(net, d), 1L); net$same <- c(B2 = "B"); expect_length(nl_net_check(net, d), 0L)
})

test_that("names are shortened as the notebook does", {
  expect_equal(nl_net_short(c("Seaton Mill, Barepot, Workington", "Ox Mill (level)", "Leeds Knostrop Weir Flood Alleviation Scheme", "", NA)), c("Seaton Mill", "Ox Mill", "Leeds Knostrop Weir", "", ""))
})

test_that("the page offers the rivers, draws the one chosen, and falls back to the Eden", {
  shiny::testServer(nn_env$server, { nn_start(session); go <- function() jsonlite::fromJSON(output$nl_nn_feed, simplifyVector = FALSE); f <- go(); expect_equal(f$net, "eden"); expect_length(f$nets, 3L); expect_length(f$stops, 23L); expect_equal(f$flows, "The sea"); expect_null(f$branches[[1L]]$labels)      # not an empty object: the script would try to read labels from it
    k <- f$nets[[2L]]$id; session$setInputs(nl_nn_pick = k); f <- go(); expect_equal(f$net, k); expect_lt(length(f$stops), 10L); expect_null(f$bad); expect_equal(f$flows, "River Garrow"); session$setInputs(nl_nn_pick = "x' OR 1=1"); expect_equal(go()$net, "eden") })
  nn_with(list(fetch_river_diagrams = function() stop("no such table")), shiny::testServer(nn_env$server, { nn_start(session); f <- jsonlite::fromJSON(output$nl_nn_feed, simplifyVector = FALSE); expect_length(f$nets, 1L); expect_length(f$stops, 23L); expect_null(f$bad) }))
})
