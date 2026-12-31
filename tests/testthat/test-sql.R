test_that("global.R rejects an unknown geometry source", {
  expect_error(load_app_constants(list(FGS_GEOMETRY_SOURCE = "banana")), "risk_areas")
  expect_equal(get("GEOMETRY_SOURCE", load_app_constants(list(FGS_GEOMETRY_SOURCE = "aoc"))), "aoc")
  expect_equal(get("GEOMETRY_SOURCE", load_app_constants()), "risk_areas")
})

test_that("auto-refresh interval is validated", {
  expect_error(load_app_constants(list(FGS_AUTO_REFRESH_SECONDS = "10")), "at least 30")
  expect_error(load_app_constants(list(FGS_AUTO_REFRESH_SECONDS = "abc")), "number")
  expect_equal(get("AUTO_REFRESH_SECONDS", load_app_constants(list(FGS_AUTO_REFRESH_SECONDS = "0"))), 0)
})

for (src in c("risk_areas", "aoc")) {
  test_that(paste("every query on a geometry_source-tagged table filters on", src), {
    d <- load_data_layer(src)
    suppressWarnings({
      d$fetch_ea_areas_for_statement(1, 1)
      d$fetch_summary_counts(1, 1)
      d$fetch_ea_geometry(1, 1)
      d$fetch_constituency_geometry(1, 1)
      d$fetch_constituencies_for_statement(1, 1)
      d$fetch_changes(1)
      d$fetch_briefing_drafts()
      d$fetch_potential_areas(1)
    })
    expect_length(d$captured, 8L)
    for (q in d$captured) {
      expect_match(q, sprintf("geometry_source\\s*=\\s*'%s'", src), info = substr(q, 1, 120))
    }
    # The summary query touches two tagged tables and must filter both.
    counts <- d$captured[grepl("polygon_count", d$captured)]
    expect_equal(lengths(regmatches(counts, gregexpr("geometry_source", counts))), 2L)
  })
}

test_that("a constituency id from the browser cannot inject SQL", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_constituency_shape("E1'; DROP TABLE x; --"))
  q <- d$captured[1L]
  expect_false(grepl(";", q, fixed = TRUE))
  expect_false(grepl("--", q, fixed = TRUE))
  # The id reaches the query only as plain letters and digits between its own quotes.
  expect_match(q, "constituency_id = 'E1DROPTABLEx'")
  # Quotes in the whole statement: the id's pair only.
  expect_equal(lengths(regmatches(q, gregexpr("'", q))), 2L)
})

test_that("queries read the configured catalog and schema, and no table by bare name", {
  d <- load_data_layer()
  suppressWarnings({ d$fetch_changes(1); d$fetch_situation(); d$fetch_pipeline_health(); d$fetch_exposure(12) })
  for (q in d$captured) expect_match(q, "cat\\.sch\\.")
})

test_that("the warning history query links areas by the overlap floor and counts by day of issue", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_warning_history())
  q <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q, "cat\\.sch\\.ea_warning_episodes")
  expect_match(q, "l.intersection_pct >= ")
  expect_match(q, "CAST\\(e.start_time AS DATE\\)")
  expect_match(q, "SUM\\(CASE WHEN e.had_severe")
})

test_that("the potential-areas query counts distinct areas, with the share floor and the lookup join", {
  d <- load_data_layer("risk_areas")
  suppressWarnings(d$fetch_potential_areas(7, 3L))
  q <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q, "COUNT\\(DISTINCT CASE WHEN LOWER\\(e.ea_area_type\\) = 'flood_warning'")
  expect_match(q, "COUNT\\(DISTINCT CASE WHEN LOWER\\(e.ea_area_type\\) = 'flood_alert'")
  expect_match(q, "statement_id = 7")
  expect_match(q, "JOIN cat.sch.ea_area_constituency_lookup l ON l.ea_area_code = e.ea_area_code", fixed = FALSE)
  expect_match(q, "WHEN 'Medium' THEN 3 WHEN 'High' THEN 4 ELSE 0 END >= 3")      # min_rank reaches the SQL
  expect_match(q, "l.intersection_pct >= 0.01")
  expect_match(q, "GROUP BY l.constituency_id")
})


test_that("the nations are known and England is the default", {
  consts <- load_app_constants()
  expect_equal(unname(consts$NATIONS), c("E14", "W07", "S14", "N06"))
  expect_equal(names(consts$NATIONS), c("England", "Wales", "Scotland", "Northern Ireland"))
  expect_equal(consts$DEFAULT_NATIONS, "E14")
  expect_equal(get("DEFAULT_NATIONS", load_app_constants(list(FGS_DEFAULT_NATIONS = "E14, W07"))), c("E14", "W07"))
  expect_error(load_app_constants(list(FGS_DEFAULT_NATIONS = "X99")), "FGS_DEFAULT_NATIONS")
})

test_that("the EA area lookup carries the constituency id, so it can follow the Nations filter", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_ea_constituency_mp())
  expect_match(d$captured[1L], "l\\.constituency_id")
})


test_that("the readings query takes only URL characters from a measure id, and bounds the window", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_rt_readings(c("http://x/id/measures/1-level-i-15_min-mASD", "a'); DROP TABLE t; --"), 3))
  q <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q, "cat\\.sch\\.ea_rt_readings_all")
  expect_match(q, "INTERVAL 3 DAYS")
  expect_false(grepl(";", q, fixed = TRUE)); expect_false(grepl("'a'", q, fixed = TRUE))
  expect_equal(lengths(regmatches(q, gregexpr("'", q))), 4L)                           # two ids, each in its own pair of quotes
})


test_that("the episodes query is for one constituency, takes letters and digits only, and uses the overlap floor", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_warning_episodes("E14000001'; DROP TABLE x; --"))
  q <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q, "l.constituency_id = 'E14000001DROPTABLEx'")
  expect_match(q, "l.intersection_pct >= ")
  expect_false(grepl(";", q, fixed = TRUE))
})


test_that("a long readings window is summarised in the warehouse, rainfall totalled and the rest averaged", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_rt_readings(c("http://x/m/1", "http://x/m/2"), 365, sum_uris = "http://x/m/2"))
  q <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q, "GROUP BY measure_uri")
  expect_match(q, "CASE WHEN measure_uri IN \\('http://x/m/2'\\) THEN SUM\\(value\\) ELSE AVG\\(value\\) END")
  expect_match(q, "INTERVAL 365 DAYS")
  suppressWarnings(d$fetch_rt_readings("http://x/m/1", 3))
  q2 <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_false(grepl("GROUP BY", q2, fixed = TRUE))                              # a short window is every reading
  suppressWarnings(d$fetch_rt_span(c("http://x/m/1", "a'); DROP TABLE t; --")))
  q3 <- d$captured[length(d$captured)]
  expect_match(q3, "MIN\\(date_time\\)"); expect_false(grepl(";", q3, fixed = TRUE))
})



test_that("the coverage queries take the period and kind, name the threshold column, and nothing else", {
  d <- load_data_layer()
  suppressWarnings(d$fetch_coverage_summary(as.Date("2025-01-01"), as.Date("2025-12-31"), "severe"))
  q <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q, "cat\\.sch\\.ea_warning_fgs_coverage")
  expect_equal(lengths(regmatches(q, gregexpr("UNION ALL", q))), 3L)             # one block per risk threshold
  expect_match(q, "first_cover_ge4 < issue_date"); expect_match(q, "later_rank >= 4"); expect_match(q, "had_severe = TRUE")
  expect_match(q, "issue_date BETWEEN '2025-01-01' AND '2025-12-31'")
  expect_error(d$fetch_coverage_summary(as.Date("2025-01-01"), as.Date("2025-12-31"), "all'; DROP TABLE x; --"))
  suppressWarnings(d$fetch_coverage_warnings(as.Date("2025-01-01"), as.Date("2025-12-31"), "alerts", 3L, 500L))
  q2 <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q2, "first_cover_ge3 AS first_cover"); expect_match(q2, "area_type = 'flood_alert'"); expect_match(q2, "LIMIT 500")
  suppressWarnings(d$fetch_coverage_warnings(as.Date("2025-01-01"), as.Date("2025-12-31"), "any", 99L))
  expect_match(d$captured[length(d$captured)], "first_cover_ge4 AS first_cover")   # a threshold outside 1 to 4 is held to it
  suppressWarnings(d$fetch_coverage_detail("011FWF'; DROP TABLE x; --", as.Date("2025-03-10"), as.Date("2025-03-12")))
  q3 <- gsub("\\s+", " ", d$captured[length(d$captured)])
  expect_match(q3, "i.ea_area_code = '011FWFDROPTABLEx--'")
  expect_false(grepl(";", q3, fixed = TRUE))
  expect_match(q3, "i.geometry_source = 'risk_areas'"); expect_match(q3, "BETWEEN '2025-03-10' AND '2025-03-12'")
})


test_that("the register is read from the mapped view, and from the plain register if that view is not built", {
  d <- load_data_layer(stub_query = FALSE)
  seen <- character()
  d$db_query <- function(sql) {
    seen <<- c(seen, gsub("\\s+", " ", sql))
    if (grepl("ea_rt_measures_mapped", sql, fixed = TRUE)) stop("[TABLE_OR_VIEW_NOT_FOUND] table or view `cat`.`sch`.`ea_rt_measures_mapped` cannot be found")
    data.table(measure_uri = "m/1")
  }
  r <- d$fetch_rt_register()
  expect_equal(r$measure_uri, "m/1")
  expect_match(seen[1], "FROM cat\\.sch\\.ea_rt_measures_mapped"); expect_match(seen[2], "FROM cat\\.sch\\.ea_rt_measure_register")
  d$db_query <- function(sql) stop("Failed to connect to warehouse")         # any other failure is still a failure
  expect_error(d$fetch_rt_register(), "Failed to connect")
})


test_that("the rain gauge query reads the mapped view, falls back to the register, and sums three windows", {
  d <- load_data_layer(stub_query = FALSE)
  seen <- character()
  d$db_query <- function(sql) {
    seen <<- c(seen, gsub("\\s+", " ", sql))
    if (grepl("ea_rt_measures_mapped", sql, fixed = TRUE)) stop("[TABLE_OR_VIEW_NOT_FOUND] table or view `cat`.`sch`.`ea_rt_measures_mapped` cannot be found")
    data.table(measure_uri = "m/1")
  }
  r <- d$fetch_rain_gauges()
  expect_equal(r$measure_uri, "m/1")
  expect_match(seen[1], "gauge_name, fffs_id, wiski_id FROM cat\\.sch\\.ea_rt_measures_mapped")
  expect_match(seen[2], "CAST\\(NULL AS STRING\\) AS wiski_id FROM cat\\.sch\\.ea_rt_measure_register")
  q <- seen[2]
  expect_match(q, "parameter = 'rainfall'"); expect_false(grepl("lat IS NOT NULL", q, fixed = TRUE)); expect_match(q, "easting, northing, grid_reference")   # every gauge is returned, with or without lat and long
  ; expect_match(q, "INTERVAL 1 HOURS"); expect_match(q, "INTERVAL 12 HOURS"); expect_match(q, "INTERVAL 24 HOURS")
  expect_match(q, "FROM cat\\.sch\\.ea_rt_readings_all"); expect_match(q, "LEFT JOIN cat\\.sch\\.ea_rt_latest")
  expect_match(q, "reading_date >= date_sub\\(current_date\\(\\), 1\\)")             # prunes the partitions
  expect_equal(lengths(regmatches(q, gregexpr("BETWEEN 0 AND 100", q))), 4L)                   # every total leaves out an impossible reading
  expect_match(q, "COUNT\\(CASE WHEN r.value < 0 OR r.value > 100 THEN 1 END\\) AS n_bad")
  seen <- character()                                                         # the limit comes from the browser: a number, held to 1..1000
  d$db_query <- function(sql) { seen <<- c(seen, gsub("\\s+", " ", sql)); data.table() }
  d$fetch_rain_gauges(250); d$fetch_rain_gauges("5000"); d$fetch_rain_gauges("1; DROP TABLE x"); d$fetch_rain_gauges(0)
  expect_match(seen[1], "BETWEEN 0 AND 250"); expect_match(seen[2], "BETWEEN 0 AND 1000")
  expect_match(seen[3], "BETWEEN 0 AND 100"); expect_match(seen[4], "BETWEEN 0 AND 1 ")
  expect_false(any(grepl(";", seen, fixed = TRUE)))
  d$db_query <- function(sql) stop("[TABLE_OR_VIEW_NOT_FOUND] table or view `cat`.`sch`.`ea_rt_latest` cannot be found")
  expect_error(d$fetch_rain_gauges(), "ea_rt_latest")                         # a missing latest table is a gap, not a fallback
})

test_that("the data health queries read the right tables, and the gaps query is an anti join on the bands table", {
  d <- load_data_layer()
  d$fetch_data_sources(); d$fetch_nafra_gaps()
  expect_match(d$captured[1L], "data_sources", fixed = TRUE)
  expect_match(d$captured[2L], "LEFT ANTI JOIN", fixed = TRUE)
  expect_match(d$captured[2L], "ea_area_nafra_bands", fixed = TRUE)
  expect_match(d$captured[2L], "ea_flood_warning_areas", fixed = TRUE)
  expect_match(d$captured[2L], "ea_flood_alert_areas", fixed = TRUE)
})

test_that("the table counts read each table once and a table that fails is NA, not an error", {
  d <- load_data_layer()
  n <- 0L
  d$db_query <- function(sql) { n <<- n + 1L; if (n == 3L) stop("TABLE_OR_VIEW_NOT_FOUND") else data.table::data.table(n = 7) }
  r <- d$fetch_table_counts()
  expect_equal(nrow(r), length(d$HEALTH_COUNT_TABLES()))
  expect_true(is.na(r$rows[3L])); expect_equal(r$rows[1L], 7)
})

test_that("the watchlist queries quote and cap the ids that come from the browser", {
  d <- load_data_layer()
  d$fetch_site_areas(c("S1", "x'; DROP TABLE t; --"))
  d$fetch_recent_withdrawals(c("A1", "A2"))
  expect_match(d$captured[1L], "ea_area_sites", fixed = TRUE)
  expect_false(grepl("DROP TABLE t; --", d$captured[1L], fixed = TRUE) && grepl("'x'; DROP", d$captured[1L], fixed = TRUE))
  expect_match(d$captured[1L], "'S1'", fixed = TRUE)
  expect_false(grepl(";", d$captured[1L], fixed = TRUE))                          # the semicolon is stripped, so nothing can end the statement
  expect_match(d$captured[2L], "ea_warning_episodes", fixed = TRUE)
  expect_match(d$captured[2L], "INTERVAL 24 HOURS", fixed = TRUE)
  expect_match(d$captured[2L], "IN ('A1', 'A2')", fixed = TRUE)
  expect_match(d$watch_sql_ids(character()), "''", fixed = TRUE)
  expect_equal(length(strsplit(d$watch_sql_ids(paste0("A", 1:500)), ",")[[1L]]), 200L)
})

test_that("hourly rain and a gauge's position strip the measure id and hold the cap to a number", {
  d <- load_data_layer()
  d$fetch_rain_hours("m/1'; DROP TABLE t; --", "1) OR (1=1"); d$fetch_gauge_position("m/1' OR '1'='1")
  expect_match(d$captured[1L], "BETWEEN 0 AND 100", fixed = TRUE); expect_match(d$captured[1L], "SUM(value) AS mm", fixed = TRUE); expect_match(d$captured[1L], "INTERVAL 24 HOURS", fixed = TRUE)
  expect_false(grepl(";", d$captured[1L], fixed = TRUE)); expect_match(d$captured[2L], "ea_rt_measure_register", fixed = TRUE); expect_false(grepl("' OR '", d$captured[2L], fixed = TRUE))
})

test_that("the day picker reads every statement with its highest risk, and a day's warnings by overlap", {
  d <- load_data_layer(); d$fetch_statement_days("5; DROP"); d$fetch_in_force_on("2026-12-04")
  expect_match(d$captured[1L], "LEFT JOIN", fixed = TRUE); expect_match(d$captured[1L], "GROUP BY statement_id", fixed = TRUE); expect_no_match(d$captured[1L], "DROP"); expect_match(d$captured[1L], "geometry_source = 'risk_areas'", fixed = TRUE)
  expect_match(d$captured[2L], "e.start_time < TIMESTAMP '2026-12-05 00:00:00'", fixed = TRUE); expect_match(d$captured[2L], "e.end_time >= TIMESTAMP '2026-12-04 00:00:00'", fixed = TRUE)
})

test_that("the squares of a target area are read whole or not at all", {
  d <- load_data_layer("risk_areas"); seen <- character(); n <- 200000
  assign("db_query", function(sql) { seen <<- c(seen, sql); if (grepl("COUNT", sql)) data.frame(n = n) else data.frame(easting = 1) }, envir = d)
  expect_null(d$fetch_box_squares(1000, 2000, 3000, 4000)); expect_length(seen, 1L)
  n <- 10; expect_equal(nrow(d$fetch_box_squares(1000, 2000, 3000, 4001)), 1L); expect_match(seen[length(seen)], "easting BETWEEN 900 AND 3000 AND northing BETWEEN 1900 AND 4001"); expect_no_match(seen[length(seen)], "LIMIT")
  d$fetch_area_neighbourhoods("A1'; DROP TABLE x"); expect_match(seen[length(seen)], "area_id = 'A1DROPTABLEx'", fixed = TRUE)
})

test_that("the message and critical site queries clean what the browser sends", {
  d <- load_data_layer()
  d$fetch_message_text(c("a1-b2", "x'); DROP TABLE t; --")); q <- d$captured[length(d$captured)]; expect_match(q, "'a1-b2'", fixed = TRUE); expect_false(grepl(";|DROP TABLE", q))
  d$fetch_message_search("o'neill%_; DROP", as.Date("2026-12-01")); q <- d$captured[length(d$captured)]; expect_match(q, "LIKE '%o''neill drop%'", fixed = TRUE); expect_false(grepl(";", q, fixed = TRUE)); expect_equal(nrow(d$fetch_message_search("a%", Sys.Date())), 0L)
  d$fetch_message_log("2026-12-01", "2026-12-14"); q <- d$captured[length(d$captured)]; expect_match(q, "cat.sch.flood_warnings_log", fixed = TRUE); expect_match(q, "TIMESTAMP '2026-12-14 00:00:00' + INTERVAL 1 DAY", fixed = TRUE); expect_error(d$fetch_message_log("x' OR 1=1", "2026-12-14"))
  d$fetch_message_file("2026-12-01", "2026-12-14"); expect_match(d$captured[length(d$captured)], "ea_warning_messages_history", fixed = TRUE)
  n <- length(d$captured); expect_equal(nrow(d$fetch_critical_sites(character())), 0L); expect_length(d$captured, n)
  d$fetch_critical_sites(paste0("A", 1:1500)); expect_length(d$captured, n + 2L); expect_match(d$captured[n + 1L], "a.site_id IN (SELECT site_id FROM", fixed = TRUE)
  d$fetch_sites_no_warning(); expect_match(d$captured[length(d$captured)], "COALESCE(a.warned, 0) = 0", fixed = TRUE)
})

test_that("the rain map's readings are one compact row a gauge, and take only numbers and dates", {
  d <- load_data_layer(); d$fetch_rain_steps(1981000, "1) OR (1=1"); q <- d$captured[1L]
  expect_match(q, "array_join(collect_list(", fixed = TRUE); expect_match(q, "- 1980890 AS step", fixed = TRUE); expect_match(q, "timestamp_seconds(1782801000)", fixed = TRUE); expect_match(q, "timestamp_seconds(1782900000)", fixed = TRUE)
  expect_match(q, "g.parameter = 'rainfall'", fixed = TRUE); expect_match(q, "BETWEEN 0 AND 100", fixed = TRUE); expect_match(q, "date_sub(current_date(), 2)", fixed = TRUE); expect_no_match(q, "OR (1=1", fixed = TRUE)
  expect_error(d$fetch_rain_steps("x; DROP TABLE t"), "must be a number")
  d$fetch_rain_month_totals(as.Date("2026-12-01"), as.Date("2026-12-23")); q <- d$captured[2L]
  expect_match(q, "TIMESTAMP '2026-12-01 09:00:00'", fixed = TRUE); expect_match(q, "< TIMESTAMP '2026-12-23 09:00:00'", fixed = TRUE); expect_match(q, "n >= 92", fixed = TRUE); expect_error(d$fetch_rain_month_totals("'; DROP", "x"))
  d$fetch_rain_month_means(12L, 22L); expect_match(d$captured[3L], "start_month = 12 AND n_months = 1 AND day = 22", fixed = TRUE); expect_error(d$fetch_rain_month_means(13L, 1L), "no such day"); expect_error(d$fetch_rain_month_means("1 OR 1=1", 1L))
})

test_that("the radar reads take only times, never read the large column, and look back from the newest picture", {
  d <- load_data_layer(); d$fetch_radar_index(); d$fetch_radar_pictures(1780414200, "1780415100"); d$fetch_radar_clusters(1780414200, 1780415100); d$fetch_radar_spots(1780414200); d$fetch_radar_areas(1780414200); q <- d$captured
  expect_length(q, 5L); expect_false(any(grepl("\\brates\\b|SELECT \\*", q))); expect_match(q[1L], "SELECT MAX(picture_time)", fixed = TRUE); expect_match(q[2L], "BETWEEN timestamp_seconds(1780414200) AND timestamp_seconds(1780415100)", fixed = TRUE); expect_match(q[5L], "radar_cluster_areas", fixed = TRUE)
  expect_error(d$fetch_radar_pictures("1) OR (1=1", 2), "must be a number"); expect_error(d$fetch_radar_areas(NA), "must be a number")
})

test_that("the catchment reads take only times, numbers and gauge references", {
  d <- load_data_layer(); d$fetch_catchments(); d$fetch_catchment_rain(); d$fetch_catchment_gauge_rain(c(-3.7, 54.2, -2, 55.2), c(290, 479, 106), 1792929600); d$fetch_forecast_runs(1792000000, 1792929600); d$fetch_run_hours(c(1792821600, 1792908000)); d$fetch_catchment_runs("762007", 1792000000, 1792929600); d$fetch_catchment_record("762007"); d$fetch_catchment_record_counts(); d$fetch_rain_maps(1792929600); d$fetch_forecast_maps(c(1792821600, 1792908000)); q <- d$captured
  expect_length(q, 10L); expect_match(q[9L], "hour_end <= timestamp_seconds(1792929600)", fixed = TRUE); expect_match(q[10L], "IN (timestamp_seconds(1792821600), timestamp_seconds(1792908000))", fixed = TRUE); expect_error(d$fetch_rain_maps("1; DROP"), "must be a number"); expect_error(d$fetch_forecast_maps("1) OR (1=1"), "must be a number"); expect_match(q[2L], "WHERE rain_mm IS NOT NULL) - INTERVAL 75 HOURS", fixed = TRUE); expect_match(q[3L], "BETWEEN 290000 AND 396000", fixed = TRUE); expect_match(q[3L], "HAVING COUNT(*) >= 4", fixed = TRUE); expect_match(q[5L], "IN (timestamp_seconds(1792821600), timestamp_seconds(1792908000))", fixed = TRUE)
  expect_equal(lengths(regmatches(q[7L], gregexpr("station_reference = '762007'", q[7L], fixed = TRUE))), 2L); expect_false(grepl("station_reference = ", q[8L], fixed = TRUE)); expect_match(q[8L], "hour(run_time) = 3", fixed = TRUE)
  for (bad in list("1' OR '1'='1", NA, "", "a b")) { expect_error(d$fetch_catchment_runs(bad, 1, 2), "not a gauge reference"); expect_error(d$fetch_catchment_record(bad), "not a gauge reference") }
  expect_error(d$fetch_run_hours("1) OR (1=1"), "must be a number"); expect_error(d$fetch_catchment_gauge_rain(c("x", 1, 2, 3), 1:3, 1), "four numbers"); expect_error(d$fetch_catchment_gauge_rain(1:4, c(1, NA, 3), 1), "three numbers")
})

test_that("issued and forecast reads whole days, counts in the warehouse and takes only dates", {
  d <- load_data_layer(); d$fetch_issued_counts(); d$fetch_issued_rows("2026-11-01", as.Date("2026-11-05")); d$fetch_forecast_days(); q <- d$captured; expect_length(q, 3L)
  expect_match(q[1L], "SUBSTR(e.ea_area_code, 6, 1) AS src", fixed = TRUE); expect_match(q[1L], "GROUP BY day, level, src", fixed = TRUE); expect_match(q[2L], "BETWEEN DATE '2026-11-01' AND DATE '2026-11-05'", fixed = TRUE); expect_match(q[2L], "LIMIT 5000", fixed = TRUE); expect_match(q[3L], "fgs_intersections_log", fixed = TRUE); expect_match(q[3L], "'risk_areas') = 'risk_areas'", fixed = TRUE)
  expect_error(d$fetch_issued_rows("x' OR 1=1", "2026-11-05"))
})

test_that("the catchments read are the ones with rain grid cells: the table holds all of England", {
  d <- load_data_layer(); d$fetch_catchments(); expect_match(d$captured, "station_reference IN (SELECT station_reference FROM", fixed = TRUE); expect_match(d$captured, "gauge_catchment_cells)", fixed = TRUE)
})

test_that("the river network reads take only gauge references and a number", {
  d <- load_data_layer(); d$fetch_river_diagrams(); expect_length(d$captured, 1L); expect_match(d$captured, "river_diagrams ORDER BY diagram_id, branch, stop_x", fixed = TRUE)
  d <- load_data_layer(); d$fetch_network_gauges(); d$fetch_network_levels(c("765512", "760101"), 1992000); q <- d$captured; expect_length(q, 2L); expect_false(grepl("geometry", q[1L])); expect_match(q[1L], "downstream_reference AS downstream", fixed = TRUE)
  expect_match(q[2L], "IN ('765512', '760101')", fixed = TRUE); expect_match(q[2L], sprintf("timestamp_seconds(%.0f) AND r.date_time <= timestamp_seconds(1792800000)", (1992000 - 228) * 900), fixed = TRUE); expect_match(q[2L], "LEFT JOIN q", fixed = TRUE)
  for (bad in list("1' OR '1'='1", NA, "")) expect_error(d$fetch_network_levels(c("765512", bad), 1), "not a gauge reference"); expect_error(d$fetch_network_levels("765512", "1; DROP"), "must be a number"); expect_error(d$fetch_network_levels(character(), 1), "no gauges")
})

test_that("the season report reads the whole record once, counted in the warehouse", {
  d <- load_data_layer(); d$fetch_season_counts(); q <- d$captured; expect_length(q, 1L); expect_match(q, "ea_area_code AS code, level, src", fixed = TRUE); expect_match(q, "GROUP BY day, ea_area_code, level", fixed = TRUE); expect_no_match(q, "geometry")
})
