source(file.path(app_root, "theme.R"), local = FALSE)
source(file.path(app_root, "design.R"), local = FALSE)

lum <- function(hex) {
  v <- c(strtoi(substr(hex, 2, 3), 16L), strtoi(substr(hex, 4, 5), 16L), strtoi(substr(hex, 6, 7), 16L)) / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  0.2126 * v[1] + 0.7152 * v[2] + 0.0722 * v[3]
}
ratio <- function(a, b) { x <- sort(c(lum(a), lum(b)), decreasing = TRUE); (x[1] + 0.05) / (x[2] + 0.05) }

test_that("every design colour pair meets its contrast minimum", {
  for (p in DESIGN_CONTRAST_PAIRS)
    expect_gte(ratio(GOV_COLOURS[[p[[1]]]], GOV_COLOURS[[p[[2]]]]), p[[3]], label = paste(p[[1]], "on", p[[2]]))
  expect_gte(ratio("#FFFFFF", APP_PALETTE$navy), 7)
})

test_that("the design stylesheet has every token filled and balanced braces", {
  css <- design_css()
  expect_false(grepl("{{", css, fixed = TRUE))
  expect_equal(lengths(regmatches(css, gregexpr("{", css, fixed = TRUE))),
               lengths(regmatches(css, gregexpr("}", css, fixed = TRUE))))
  expect_match(css, APP_PALETTE$navy, fixed = TRUE)
})

test_that("the navigation lists each view once, and demo views only in demo mode", {
  v <- app_view_values(FALSE)
  expect_false(anyDuplicated(v) > 0)
  expect_false(any(c("MP audit log", "Style guide") %in% v))
  expect_true(all(c("MP audit log", "Style guide") %in% app_view_values(TRUE)))
  html <- as.character(app_navigation(FALSE))
  for (x in v) expect_match(html, paste0('data-view="', x, '"'), fixed = TRUE)
})

test_that("navigation views match the tabs the page builds", {
  txt <- paste(readLines(file.path(app_root, "app_ui.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tabs <- regmatches(txt, gregexpr('tabPanel\\("[^"]+"', txt))[[1]]
  tabs <- sub('tabPanel\\("', "", sub('"$', "", tabs))
  expect_setequal(tabs, app_view_values(TRUE))
  expect_match(txt, 'id = "main_tabs"', fixed = TRUE)
})

test_that("the shell has a skip link target and a footer with the licence", {
  expect_match(as.character(app_footer()), "Open Government Licence", fixed = TRUE)
  expect_match(as.character(app_footer()), "real-time data API", fixed = TRUE)
  expect_match(app_nav_js(), "main_tabs", fixed = TRUE)
})


test_that("Copy link saves the view on the server and copies a short link, and nothing writes the whole state into the address", {
  app_r <- paste(readLines(file.path(app_root, "app.R"), warn = FALSE), collapse = "\n")
  expect_true(grepl('enableBookmarking = "server"', app_r, fixed = TRUE)); expect_false(grepl('enableBookmarking = "url"', app_r, fixed = TRUE))
  srv <- paste(readLines(file.path(app_root, "app_server.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("updateQueryString", srv, fixed = TRUE))                                  # the address bar is left alone
  expect_true(grepl("input$copy_link_click", srv, fixed = TRUE) && grepl('sendCustomMessage("copy_link"', srv, fixed = TRUE))
  js <- app_nav_js()
  expect_true(grepl("addCustomMessageHandler('copy_link'", js, fixed = TRUE) && grepl("window.fgsCopy = function", js, fixed = TRUE))
  des <- paste(readLines(file.path(app_root, "design.R"), warn = FALSE), collapse = "\n")
  expect_true(grepl("copy_link_click", des, fixed = TRUE)); expect_false(grepl("writeText(window.location.href)", des, fixed = TRUE))   # no longer copies the address bar
})


test_that("the footer carries a build stamp and the app says what link it made, so a wrong shared link can be traced", {
  des <- paste(readLines(file.path(app_root, "design.R"), warn = FALSE), collapse = "\n")
  srv <- paste(readLines(file.path(app_root, "app_server.R"), warn = FALSE), collapse = "\n")
  glob <- paste(readLines(file.path(app_root, "global.R"), warn = FALSE), collapse = "\n")
  expect_true(grepl('uiOutput("build_stamp"', des, fixed = TRUE) && grepl("output$build_stamp", srv, fixed = TRUE) && grepl("APP_BUILD <-", glob, fixed = TRUE))
  expect_true(grepl('showModal(modalDialog(title = "The link the app made"', srv, fixed = TRUE))
})


test_that("the Economics research view is a proof-of-concept view", {
  expect_true("Economics research" %in% app_view_values(FALSE, poc = TRUE))
  expect_false("Economics research" %in% app_view_values(FALSE, poc = FALSE))
})


test_that("the plain tables on the Target Area page are styled where they sit, not only on the Rapid Flood Guidance page", {
  css <- paste(readLines(file.path(app_root, "design.R"), warn = FALSE), collapse = "\n")
  expect_match(css, ".area-grid table:not(.dataTable)", fixed = TRUE)
  expect_match(css, ".area-wide table:not(.dataTable)", fixed = TRUE)
  expect_match(css, ".area-grid td.n", fixed = TRUE)                       # numbers right-aligned there too
})


test_that("the navigation puts the current situation first, in the agreed order, and history apart", {
  secs <- app_sections(FALSE, TRUE)
  expect_equal(secs[[1L]]$label, "Current Situation")
  expect_equal(vapply(secs[[1L]]$views, function(v) v$label, ""),
               c("Overview", "My watchlist", "Rapid Flood Guidance", "Constituency Situation", "Compare constituencies", "LRF Situation", "Local authorities", "Critical sites at risk", "River and Tidal Levels", "Target Area Summary"))
  expect_false(any(vapply(secs, function(s) identical(s$label, "Constituencies and briefings"), logical(1))))   # no longer a main item
  expect_false("Now" %in% vapply(secs, function(s) s$label, ""))
  hist <- secs[[which(vapply(secs, function(s) s$id, "") == "record")]]
  expect_true("Previous forecasts" %in% vapply(hist$views, function(v) v$value, ""))
  expect_false("Previous forecasts" %in% vapply(secs[[1L]]$views, function(v) v$value, ""))   # earlier statements are not in the current section
  expect_false("FGS Interrogator" %in% app_view_values(TRUE)); expect_false("Gauges near thresholds" %in% app_view_values(TRUE))
})

test_that("the masthead carries the NFWS logo with a text alternative", {
  expect_true(file.exists(file.path(app_root, "www", "nfws-logo.png")))
  w <- getwd(); on.exit(setwd(w)); setwd(app_root)
  html <- as.character(app_logo())
  expect_match(html, "nfws-logo.png", fixed = TRUE)
  expect_match(html, "alt=\"NFWS", fixed = FALSE)
  css <- paste(readLines(file.path(app_root, "design.R"), warn = FALSE), collapse = "\n")
  expect_match(css, ".masthead-brand .nfws-logo", fixed = TRUE)
  expect_match(css, "max-width: 40.0525em) { .masthead-brand .nfws-logo", fixed = TRUE)   # smaller on a narrow screen
})

test_that("Local exposure groups the target-area views by geography, and the forecast views sit in Forecast record", {
  secs <- app_sections(FALSE, TRUE)
  expect_equal(vapply(secs, function(s) s$label, ""), c("Current Situation", "Local exposure", "Observed", "Forecast record", "Exports", "About the data"))
  loc <- secs[[2L]]
  groups <- unique(vapply(loc$views, function(v) v$group, ""))
  expect_equal(groups, c("Target Areas", "LRFs", "Local authorities", "Constituencies", "EA areas"))
  expect_equal(vapply(loc$views[vapply(loc$views, function(v) identical(v$group, "Constituencies"), NA)], function(v) v$value, ""),
               c("Constituency exposure", "Constituency history"))
  rec <- vapply(secs[[4L]]$views, function(v) v$label, "")
  expect_true("Days at risk" %in% rec)                                   # the forecast view no longer shares a name with the exposure pages
  expect_false(any(vapply(secs, function(s) any(vapply(s$views, function(v) identical(v$label, "Exposure history"), NA)), NA)))
  about <- vapply(secs[[6L]]$views, function(v) v$value, "")
  expect_true("Coverage gaps" %in% about)                                # a data-quality view, not an exposure one
  expect_false("Coverage gaps" %in% vapply(loc$views, function(v) v$value, ""))
})

test_that("see_also links name the tab to open", {
  h <- as.character(see_also(c(`Warning history` = "Constituency history", `Days at risk` = "Exposure history")))
  expect_match(h, "data-view=\"Constituency history\"", fixed = TRUE)
  expect_match(h, "Days at risk", fixed = TRUE)
})

test_that("LRF exposure sits under Local exposure in its own LRFs group, with a page behind it", {
  loc <- app_sections(FALSE, TRUE)[[2L]]
  v <- loc$views[vapply(loc$views, function(x) identical(x$group, "LRFs"), NA)]
  expect_equal(vapply(v, function(x) x$value, ""), c("LRF exposure", "LRF history"))
  expect_true("LRF exposure" %in% app_view_values(FALSE))
})

test_that("EA areas has an Exposure page beside its Warning history, and nothing more is listed as planned for it", {
  loc <- app_sections(FALSE, TRUE)[[2L]]
  v <- loc$views[vapply(loc$views, function(x) identical(x$group, "EA areas"), NA)]
  expect_equal(vapply(v, function(x) x$value, ""), c("EA area exposure", "EA Area history"))
  planned <- paste(as.character(make_planned_tab(FALSE)), collapse = " ")
  expect_false(grepl("Exposure for EA areas", planned, fixed = TRUE))
})

test_that("LRFs and Local authorities each have Exposure and Warning history under Local exposure, and nothing is left planned for them", {
  loc <- app_sections(FALSE, TRUE)[[2L]]
  for (g in c("LRFs", "Local authorities")) {
    v <- loc$views[vapply(loc$views, function(x) identical(x$group, g), NA)]
    expect_equal(vapply(v, function(x) x$label, ""), c("Exposure", "Warning history"))
  }
  planned <- paste(as.character(make_planned_tab(FALSE)), collapse = " ")
  expect_false(grepl("Warning history for LRFs", planned, fixed = TRUE))
})
