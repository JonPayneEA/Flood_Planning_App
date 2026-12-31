# =============================================================================
# data.R
# All data access for the dashboard, via brickster's DBI backend.
#
# brickster wraps the Databricks SQL Statement Execution API. From R's
# perspective it's a standard DBI driver: dbConnect, dbGetQuery, dbDisconnect.
# Authentication uses DATABRICKS_HOST and DATABRICKS_TOKEN from the environment.
#
# One function per query. Each runs one SQL statement through db_query().
#
# The connection is built once and reused. brickster opens every connection by
# sending a "SELECT 1 as test_connection" first, so a connection per query
# doubled the requests (the warehouse's query history shows the pair for every
# call), added about 300 ms to each, and doubled the chance of a network drop.
# The Statement Execution API is stateless, so one connection is safe to share.
# It is rebuilt after a network error and after DB_CONN_MAX_AGE seconds, and a
# network error is retried (see with_retries in helpers.R). The app only reads.
#
# All returned tables are data.tables. Geometry is parsed into sf before
# returning so leaflet can plot it directly.
# =============================================================================


# -----------------------------------------------------------------------------
# The connection and the query function
#
# db_connector, db_run, db_close and db_sleep are separate, tiny functions so a
# test can replace them. In normal use they are the obvious one-liners.
# -----------------------------------------------------------------------------

DB_CONN_MAX_AGE <- 1800        # seconds before the shared connection is rebuilt

.fgs_db <- new.env(parent = emptyenv())
.fgs_db$con    <- NULL
.fgs_db$made   <- NULL
.fgs_db$outage <- outage_new()
.fgs_db$asked   <- NULL; .fgs_db$refused <- FALSE      # see db_refused()

# The warehouse_id tells brickster which warehouse runs the statement. Host and
# token come from DATABRICKS_HOST and DATABRICKS_TOKEN, which keeps credentials
# out of any error trace.
db_connector <- function() {
  DBI::dbConnect(brickster::DatabricksSQL(), warehouse_id = Sys.getenv("DATABRICKS_WAREHOUSE_ID"))
}
db_run   <- function(con, sql) DBI::dbGetQuery(con, sql)
db_close <- function(con) tryCatch(DBI::dbDisconnect(con), error = function(e) NULL)
db_sleep <- function(seconds) Sys.sleep(seconds)

db_drop_connection <- function() {
  if (!is.null(.fgs_db$con)) db_close(.fgs_db$con)
  .fgs_db$con  <- NULL
  .fgs_db$made <- NULL
  invisible(NULL)
}

# The shared connection, built on first use and after DB_CONN_MAX_AGE.
db_connection <- function() {
  if (DEMO_MODE) stop("Demo mode: no warehouse connection is available, by design.")
  age <- if (is.null(.fgs_db$made)) Inf else as.numeric(difftime(Sys.time(), .fgs_db$made, units = "secs"))
  if (is.null(.fgs_db$con) || age > DB_CONN_MAX_AGE) {
    db_drop_connection()
    .fgs_db$con  <- db_connector()
    .fgs_db$made <- Sys.time()
  }
  .fgs_db$con
}

# Did Databricks answer, but turn the token down? brickster reports that in the same words as a network failure, so a failed connection asks once more, plainly. TRUE only for a
# clear refusal; anything else, a time-out included, is FALSE. The answer is kept for a minute, so that many failing reads ask once.
DB_REFUSED <- "Databricks refused the app's access token. It has probably expired or been deleted. Whoever runs the app needs to set a new DATABRICKS_TOKEN and start it again."
db_ask <- function() {
  r <- httr2::request(paste0("https://", sub("^https?://", "", sub("/+$", "", brickster::db_host())), "/api/2.0/sql/warehouses/", Sys.getenv("DATABRICKS_WAREHOUSE_ID")))
  r <- httr2::req_perform(httr2::req_error(httr2::req_timeout(httr2::req_auth_bearer_token(r, brickster::db_token()), 5), is_error = function(resp) FALSE))
  list(status = httr2::resp_status(r), body = tryCatch(httr2::resp_body_string(r), error = function(e) ""))
}
db_refused <- function(now = Sys.time()) {
  if (!is.null(.fgs_db$asked) && as.numeric(difftime(now, .fgs_db$asked, units = "secs")) < 60) return(.fgs_db$refused)
  a <- tryCatch(db_ask(), error = function(e) NULL); .fgs_db$asked <- now
  .fgs_db$refused <- !is.null(a) && (a$status == 401L || (a$status == 403L && grepl("token|credential", a$body, ignore.case = TRUE)))
  if (.fgs_db$refused) db_log(DB_REFUSED)
  .fgs_db$refused
}

# One line to the console, stamped.
db_log <- function(text) message("[", format(Sys.time(), "%H:%M:%S"), "] ", text)

# -----------------------------------------------------------------------------
# db_query()
#
# Runs one read query and returns a data.table. A network error drops the shared
# connection and is retried up to DB_RETRIES times; any other error (a missing
# table, a SQL mistake) is raised at once. The console records an outage once
# when it starts, at most once a minute while it lasts, and once when it ends.
#
# Note on parameterisation:
#   brickster's DBI implementation does not support the params = argument to
#   dbGetQuery() that standard DBI drivers expose. Values are interpolated
#   into the SQL string via sprintf() in each fetch_* function below. Every
#   interpolated value is an integer we control, a value from a fixed set, or an
#   identifier reduced to letters, digits and underscores, never raw user input.
# -----------------------------------------------------------------------------

# The warehouse labels its times "Etc/UTC" where the app says "UTC". They are the same clock, but R warns each time it compares the two, so the label is made the
# same as each result arrives. The times do not change, and any other zone is left alone.
one_utc <- function(d) {
  for (n in names(d)) if (inherits(d[[n]], "POSIXct") && isTRUE(attr(d[[n]], "tzone")[1L] %in% c("Etc/UTC", "Etc/UCT", "UCT", "Etc/GMT", "GMT"))) setattr(d[[n]], "tzone", "UTC")
  invisible(d)
}

db_query <- function(sql) {
  if (DEMO_MODE) stop("Demo mode: no warehouse query can run, by design.")

  note <- function(r) { .fgs_db$outage <- r$state; if (!is.null(r$log)) db_log(r$log) }

  started <- timing_seconds(); answered <- FALSE
  on.exit(timing_query(started, answered))

  result <- with_retries(
    function() {
      con <- db_connection()
      tryCatch(db_run(con, sql), error = function(e) {
        if (is_connection_error(conditionMessage(e))) db_drop_connection()
        stop(e)
      })
    },
    retries = DB_RETRIES,
    retry_if = function(msg) is_connection_error(msg) && !db_refused(),      # a refused token is refused again
    sleep = function(s) db_sleep(s),
    on_failure = function(attempt, total, msg, will_retry, pause) {
      if (is_connection_error(msg)) db_refused()
      if (is_connection_error(msg)) note(outage_failure(.fgs_db$outage, Sys.time(), msg))
      else                          note(outage_success(.fgs_db$outage, Sys.time()))   # the warehouse answered: it is reachable
    }
  )
  note(outage_success(.fgs_db$outage, Sys.time())); .fgs_db$refused <- FALSE; .fgs_db$asked <- NULL
  setDT(result); one_utc(result)
  answered <- TRUE
  result[]
}


# =============================================================================
# QUERIES
#
# Each function corresponds to one block of data the UI needs. SQL is kept
# verbose so it lifts straight into Databricks SQL for debugging.
# =============================================================================


# -----------------------------------------------------------------------------
# fetch_recent_statements()
#
# Returns the most recent N statements as a data.table for use in the
# statement picker dropdown. Caller composes display labels from issued_at
# and statement_id.
#
# Fetched once at session start (to populate the dropdown choices); also
# doubles as the lookup table selected_statement() reads from on every
# statement-picker change, so the per-source forecast text, the England-wide
# forecast narrative, and the PDF link are all available with no extra
# round trip.
# -----------------------------------------------------------------------------

fetch_recent_statements <- function(n = 20L) {
  db_query(sprintf("
    SELECT
      statement_id,
      issued_at,
      headline,
      source_coastal,
      source_surface,
      source_ground,
      source_river,
      england_forecast,
      pdf_url
    FROM %s
    ORDER BY issued_at DESC
    LIMIT %d
  ", TBL_STATEMENTS, as.integer(n)))
}


# -----------------------------------------------------------------------------
# fetch_latest_statement()
#
# Returns metadata for the most recently issued FGS statement, as a named
# list. The title banner uses this; every other query depends on the
# statement_id it provides.
#
# Returns NULL when the table is empty -- caller checks with is.null().
# -----------------------------------------------------------------------------

fetch_latest_statement <- function() {
  dt <- db_query(sprintf("
    SELECT
      statement_id,
      issued_at,
      headline,
      flood_risk_trend_day1,
      flood_risk_trend_day2,
      flood_risk_trend_day3,
      flood_risk_trend_day4,
      flood_risk_trend_day5
    FROM %s
    ORDER BY issued_at DESC
    LIMIT 1
  ", TBL_STATEMENTS))
  
  if (nrow(dt) == 0L) return(NULL)
  as.list(dt[1L])
}


# -----------------------------------------------------------------------------
# fetch_risk_polygons()
#
# Returns FGS risk polygons for a given statement-day as an sf object.
#
# Geometry is stored as GeoJSON strings in the Delta table, per the
# pipeline-wide choice (GeoJSON from Delta through to Leaflet, no
# conversion step). The string column is selected as-is and parsed in
# R by geojsonsf::geojson_sfc.
#
# The six risk matrix columns (risk_x, risk_y, impact_label, likelihood_label,
# risk_level, risk_colour) are pulled through directly so downstream filtering
# in app_server.R can work on the data.table representation before plotting.
# -----------------------------------------------------------------------------

fetch_risk_polygons <- function(statement_id, day_index) {
  dt <- db_query(sprintf("
    SELECT
      poly_id,
      source,
      day_index,
      forecast_date,
      risk_x,
      risk_y,
      impact_label,
      likelihood_label,
      risk_level,
      risk_colour,
      geometry
    FROM %s
    WHERE statement_id = %d
      AND day_index    = %d
  ", TBL_RISK_POLYGONS, as.integer(statement_id), as.integer(day_index)))
  
  # Empty result: return an empty sf carrying the full attribute schema, so
  # downstream code can read shape$risk_colour etc. without NULL errors.
  # Quiet FGSs (no polygons today) are normal -- this is an expected state,
  # not an error.
  if (nrow(dt) == 0L) {
    return(sf::st_sf(
      poly_id          = integer(),
      source           = character(),
      day_index        = integer(),
      forecast_date    = as.Date(character()),
      risk_x           = integer(),
      risk_y           = integer(),
      impact_label     = character(),
      likelihood_label = character(),
      risk_level       = character(),
      risk_colour      = character(),
      geometry         = sf::st_sfc(),
      crs              = 4326
    ))
  }
  
  # Geometry is stored as GeoJSON strings in the Delta table -- this is the
  # pipeline-wide format choice, GeoJSON from Delta through to Leaflet.
  # geojsonsf::geojson_sfc parses a character vector of GeoJSON strings into
  # an sfc geometry column in one vectorised call. CRS 4326 (WGS84 lat/lon)
  # is the GeoJSON default and what leaflet expects.
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}


# -----------------------------------------------------------------------------
# fetch_ea_areas_for_statement()
#
# Returns EA flood areas (FWA/FAA) intersecting any risk polygon in the
# statement-day, ordered by risk band descending then intersection size.
#
# The CASE expression on risk_colour gives a stable Red > Amber > Yellow >
# Green sort that doesn't depend on the textual risk_level field. Better
# done in SQL than in R because the database is already touching the rows.
# -----------------------------------------------------------------------------

fetch_ea_areas_for_statement <- function(statement_id, day_index) {
  db_query(sprintf("
    SELECT
      ea_area_code,
      ea_area_name,
      ea_area_type,
      source,
      risk_level,
      risk_colour,
      risk_x,
      risk_y,
      intersection_pct
    FROM %s
    WHERE statement_id    = %d
      AND day_index       = %d
      AND geometry_source = '%s'
    ORDER BY
      CASE risk_colour
        WHEN 'Red'    THEN 1
        WHEN 'Amber'  THEN 2
        WHEN 'Yellow' THEN 3
        WHEN 'Green'  THEN 4
        ELSE 5
      END,
      intersection_pct DESC
  ", TBL_EA_INTERSECT, as.integer(statement_id), as.integer(day_index),
     GEOMETRY_SOURCE))
}


# -----------------------------------------------------------------------------
# fetch_summary_counts()
#
# Three headline counts for the count cards: polygons, distinct EA areas,
# distinct constituencies. One round trip rather than three; the REST API
# overhead is modest but visible at startup if we make multiple calls.
# -----------------------------------------------------------------------------

fetch_summary_counts <- function(statement_id, day_index) {
  
  sid <- as.integer(statement_id)
  did <- as.integer(day_index)
  
  dt <- db_query(sprintf("
    SELECT
      (SELECT COUNT(*)
         FROM %s WHERE statement_id = %d AND day_index = %d) AS polygon_count,
      (SELECT COUNT(DISTINCT ea_area_code)
         FROM %s WHERE statement_id = %d AND day_index = %d
          AND geometry_source = '%s') AS ea_area_count,
      (SELECT COUNT(DISTINCT constituency_id)
         FROM %s WHERE statement_id = %d AND day_index = %d
          AND geometry_source = '%s') AS constituency_count
  ",
                         TBL_RISK_POLYGONS,   sid, did,
                         TBL_EA_INTERSECT,    sid, did, GEOMETRY_SOURCE,
                         TBL_CONST_INTERSECT, sid, did, GEOMETRY_SOURCE))
  
  if (nrow(dt) == 0L) {
    return(list(polygon_count = 0L, ea_area_count = 0L, constituency_count = 0L))
  }
  as.list(dt[1L])
}


# -----------------------------------------------------------------------------
# fetch_ea_geometry()
#
# Returns affected EA flood areas with their polygon geometry, ready to draw
# on the map. Unions the FWA and FAA geometry tables so the layer shows both
# types. The intersection table is the inner driver -- only areas affected
# by the current statement-day appear.
#
# Sort and risk-colour come from the intersection table (the polygon's risk
# colour, not the area's). One row per area per statement-day; if an area
# overlaps multiple polygons, the join surfaces all rows but the map will
# overdraw them so the strongest colour wins -- which is fine, the area
# count panel already deduplicates by code for the headline number.
#
# ea_area_code doubles as the Target Area ID forecasters refer to, so the
# map popup can show it directly with no extra join.
# -----------------------------------------------------------------------------

fetch_ea_geometry <- function(statement_id, day_index) {

  sid <- as.integer(statement_id)
  did <- as.integer(day_index)

  dt <- db_query(sprintf("
    WITH affected AS (
      SELECT
        i.ea_area_code,
        i.ea_area_name,
        i.ea_area_type,
        i.risk_x,
        i.risk_y,
        i.risk_colour,
        i.risk_level,
        i.intersection_pct,
        i.source
      FROM %s i
      WHERE i.statement_id    = %d
        AND i.day_index       = %d
        AND i.geometry_source = '%s'
    )
    SELECT
      a.ea_area_code,
      a.ea_area_name,
      a.ea_area_type,
      a.risk_x,
      a.risk_y,
      a.risk_colour,
      a.risk_level,
      a.intersection_pct,
      a.source,
      g.geometry
    FROM affected a
    LEFT JOIN (
      SELECT ea_area_code, geometry FROM %s
      UNION ALL
      SELECT ea_area_code, geometry FROM %s
    ) g
      ON g.ea_area_code = a.ea_area_code
    WHERE g.geometry IS NOT NULL
  ",
                         TBL_EA_INTERSECT, sid, did, GEOMETRY_SOURCE,
                         TBL_EA_FWA,
                         TBL_EA_FAA))

  if (nrow(dt) == 0L) {
    # Return an empty sf with the full attribute schema, not just a geometry
    # column. Downstream code reads shape$risk_colour etc.; an sf with only
    # geometry causes those lookups to return NULL and the observer to error.
    return(sf::st_sf(
      ea_area_code     = character(),
      ea_area_name     = character(),
      ea_area_type     = character(),
      risk_x           = integer(),
      risk_y           = integer(),
      risk_colour      = character(),
      risk_level       = character(),
      intersection_pct = numeric(),
      source           = character(),
      geometry         = sf::st_sfc(),
      crs              = 4326
    ))
  }

  # Geometry comes back as GeoJSON strings, same as the risk polygons. A collection
  # (a polygon with a stray line beside it) is reduced to its polygon parts.
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  polygons_only(sf::st_sf(dt, geometry = geom, crs = 4326))
}


# -----------------------------------------------------------------------------
# fetch_constituency_geometry()
#
# Returns affected parliamentary constituencies with their polygon geometry.
# Same join pattern as fetch_ea_geometry -- intersection table for the
# affected set, constituency table for the shapes.
#
# source, risk_x, risk_y and intersection_pct are pulled through (not just
# risk_colour/risk_level) so app_server.R can apply the same source, matrix-cell,
# and threshold filters used for polygons and EA areas, rather than showing
# every constituency touched by any polygon in the statement-day.
# -----------------------------------------------------------------------------

fetch_constituency_geometry <- function(statement_id, day_index) {

  sid <- as.integer(statement_id)
  did <- as.integer(day_index)

  dt <- db_query(sprintf("
    WITH affected AS (
      SELECT DISTINCT
        i.constituency_id,
        i.constituency_name,
        i.source,
        i.risk_x,
        i.risk_y,
        i.risk_colour,
        i.risk_level,
        i.intersection_pct
      FROM %s i
      WHERE i.statement_id    = %d
        AND i.day_index       = %d
        AND i.geometry_source = '%s'
    )
    SELECT
      a.constituency_id,
      a.constituency_name,
      a.source,
      a.risk_x,
      a.risk_y,
      a.risk_colour,
      a.risk_level,
      a.intersection_pct,
      c.geometry
    FROM affected a
    LEFT JOIN %s c
      ON c.constituency_id = a.constituency_id
    WHERE c.geometry IS NOT NULL
  ",
                         TBL_CONST_INTERSECT, sid, did, GEOMETRY_SOURCE,
                         TBL_CONSTITUENCIES))

  if (nrow(dt) == 0L) {
    return(sf::st_sf(
      constituency_id   = character(),
      constituency_name = character(),
      source            = character(),
      risk_x            = integer(),
      risk_y            = integer(),
      risk_colour       = character(),
      risk_level        = character(),
      intersection_pct  = numeric(),
      geometry          = sf::st_sfc(),
      crs               = 4326
    ))
  }

  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  polygons_only(sf::st_sf(dt, geometry = geom, crs = 4326))
}


# -----------------------------------------------------------------------------
# fetch_constituencies_for_statement()
#
# Metadata-only counterpart to fetch_constituency_geometry() -- no geometry
# join, so it's cheap enough to run on every filter change rather than only
# when the constituency map layer is switched on. Backs the constituency
# stat card, mirroring how fetch_ea_areas_for_statement() backs the EA area
# count independently of the EA map layer toggle.
# -----------------------------------------------------------------------------

fetch_constituencies_for_statement <- function(statement_id, day_index) {
  db_query(sprintf("
    SELECT
      constituency_id,
      constituency_name,
      source,
      risk_x,
      risk_y,
      risk_colour,
      risk_level,
      intersection_pct
    FROM %s
    WHERE statement_id    = %d
      AND day_index       = %d
      AND geometry_source = '%s'
  ", TBL_CONST_INTERSECT, as.integer(statement_id), as.integer(day_index),
     GEOMETRY_SOURCE))
}


# -----------------------------------------------------------------------------
# fetch_ea_constituency_mp()
#
# Returns, for every EA flood area, the constituency(ies) it overlaps and
# that constituency's MP contact details. Backs the "Export CSV" button on
# the Affected Target Areas panel.
#
# The two source tables share no ID column -- ea_area_constituency_lookup
# and mp_contact_details are joined on constituency_name.
# -----------------------------------------------------------------------------

fetch_ea_constituency_mp <- function() {
  db_query(sprintf("
    SELECT
      l.ea_area_code,
      l.constituency_id,
      l.constituency_name,
      l.intersection_pct AS constituency_overlap_pct,
      m.name              AS mp_name,
      m.party             AS mp_party,
      m.email             AS mp_email,
      m.phone             AS mp_phone
    FROM %s l
    LEFT JOIN %s m
      ON m.constituency_name = l.constituency_name
  ", TBL_EA_CONSTITUENCY_LOOKUP, TBL_MP_CONTACTS))
}



# =============================================================================
# PIPELINE PRODUCTS (FGS_Notebooks jobs 18 to 22)
#
# Plain tables built by the pipeline, so these queries do no spatial work and
# no geometry parsing. Ranks: 1 Very Low, 2 Low, 3 Medium, 4 High, 0 nothing.
# =============================================================================


# -----------------------------------------------------------------------------
# fetch_area_constituency_links()
#
# Every flood warning area and flood alert area with each constituency it overlaps and the MP, for the Exports tab. The share is
# intersection area over area (0 to 1). One row per area and constituency, slivers included; the tab filters.
# -----------------------------------------------------------------------------

fetch_area_constituency_links <- function() {
  db_query(sprintf("
    SELECT
      l.ea_area_code,
      a.ea_area_name,
      a.area_kind,
      a.type_text,
      a.county,
      a.river_or_sea,
      l.constituency_id,
      l.constituency_name,
      l.intersection_pct AS share_of_area_in_constituency,
      m.name             AS mp_name,
      m.party            AS mp_party,
      m.email            AS mp_email
    FROM %s l
    JOIN (
      SELECT ea_area_code, ea_area_name, type_text, county, river_or_sea, 'Flood warning' AS area_kind FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area_name, type_text, county, river_or_sea, 'Flood alert'   AS area_kind FROM %s
    ) a ON a.ea_area_code = l.ea_area_code
    LEFT JOIN %s m ON m.constituency_name = l.constituency_name
  ", TBL_EA_CONSTITUENCY_LOOKUP, TBL_EA_FWA, TBL_EA_FAA, TBL_MP_CONTACTS))
}


# -----------------------------------------------------------------------------
# fetch_pipeline_health()
#
# One row per health check plus an `overall` row (job 22). Backs the status
# badge in the header. The table is rebuilt on every poll, so it is tiny.
# -----------------------------------------------------------------------------

# fetch_fw_thresholds(): the Observed flood warning thresholds linked to these measures (job 28, restricted schema), in each measure's own
# unit: value_in_measure_unit, which job 28 has moved to the gauge's datum where the file's unit differed. Only links the job made
# (linked or linked_chosen). Read only when the Hydrometrics tick is on; an error (no access, job 28 not run) is for the caller to explain.
fetch_fw_thresholds <- function(measure_uris) {
  uris <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uris)); uris <- uris[nzchar(uris)]
  empty <- data.table(measure_uri = character(), type = character(), purpose = character(), season = character(), label_prefix = character(),
                      target_area = character(), value = numeric(), unit_name = character(), unit_match = character())
  if (length(uris) == 0L) return(empty)
  # SELECT * so a links table built before the label prefix was carried (job 28) still reads; the missing columns are filled in below.
  d <- as.data.table(db_query(sprintf("
    SELECT *
    FROM %s
    WHERE link_status IN ('linked', 'linked_chosen')
      AND measure_uri IN (%s)
      AND value_in_measure_unit IS NOT NULL
  ", TBL_FW_THRESHOLDS, paste0("'", uris, "'", collapse = ", "))))
  for (cn in c("type", "purpose", "season", "label_prefix", "target_area", "unit_name", "unit_match")) if (!(cn %in% names(d))) d[, (cn) := NA_character_]
  if (nrow(d) == 0L) return(empty)
  d <- d[, .(measure_uri, type, purpose, season, label_prefix, target_area, value = as.numeric(value_in_measure_unit), unit_name, unit_match)]
  unique(d)[order(measure_uri, value)]
}

# fetch_threshold_board(): every Observed flood warning threshold linked to a gauge measure (job 28), with the measure's newest level, its average
#   two to four hours ago (for the trend), and its gauge and river names. SELECT * on the links so a table built before a column was added still
#   reads. Levels only come from measures the real-time import holds; a threshold with no reading comes back with NULL level.
fetch_threshold_board <- function() {
  db_query(sprintf("
    SELECT t.*, l.value AS last_value, l.date_time AS last_time, p.value_3h_ago, w.max_24h, r.station_label AS gauge_station, r.river_name AS gauge_river,
           r.qualifier AS gauge_qualifier
    FROM (SELECT * FROM %s WHERE link_status IN ('linked', 'linked_chosen') AND value_in_measure_unit IS NOT NULL) t
    LEFT JOIN %s l ON l.measure_uri = t.measure_uri
    LEFT JOIN (
      SELECT measure_uri, AVG(value) AS value_3h_ago
      FROM %s
      WHERE reading_date >= date_sub(current_date(), 1)
        AND date_time BETWEEN current_timestamp() - INTERVAL 4 HOURS AND current_timestamp() - INTERVAL 2 HOURS
      GROUP BY measure_uri
    ) p ON p.measure_uri = t.measure_uri
    LEFT JOIN (
      SELECT measure_uri, MAX(value) AS max_24h
      FROM %s
      WHERE reading_date >= date_sub(current_date(), 1)
        AND date_time >= current_timestamp() - INTERVAL 24 HOURS
      GROUP BY measure_uri
    ) w ON w.measure_uri = t.measure_uri
    LEFT JOIN %s r ON r.measure_uri = t.measure_uri
  ", TBL_FW_THRESHOLDS, TBL_RT_LATEST, TBL_RT_ALL, TBL_RT_ALL, TBL_RT_REGISTER))
}

# fetch_level_traces(): the hourly mean level over the last 24 hours for these measures (at most 300, so the SQL stays short), for the small trace beside each
#   gauge on River and Tidal Levels. One row per measure and hour that holds readings; an hour with none is simply absent, never filled in.
fetch_level_traces <- function(measure_uris) {
  uris <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uris)); uris <- unique(uris[nzchar(uris)])
  empty <- data.table(measure_uri = character(), hour = as.POSIXct(character(), tz = "UTC"), value = numeric())
  if (length(uris) == 0L) return(empty)
  uris <- head(uris, 300L)
  d <- as.data.table(db_query(sprintf("
    SELECT measure_uri,
           timestamp_seconds(CAST(FLOOR(unix_timestamp(date_time) / 3600) * 3600 AS BIGINT)) AS hour,
           AVG(value) AS value
    FROM %s
    WHERE measure_uri IN (%s)
      AND reading_date >= date_sub(current_date(), 1)
      AND date_time >= current_timestamp() - INTERVAL 24 HOURS
    GROUP BY measure_uri, CAST(FLOOR(unix_timestamp(date_time) / 3600) * 3600 AS BIGINT)
    ORDER BY measure_uri, hour
  ", TBL_RT_ALL, paste0("'", uris, "'", collapse = ", "))))
  if (nrow(d) == 0L) return(empty)
  d[, `:=`(hour = as.POSIXct(hour, tz = "UTC"), value = as.numeric(value))]
  d[]
}

# fetch_gauge_position() and fetch_rain_hours(): for the river page of the new look (newlook.R). Where one measure's station is, and the rain at one gauge in each of
#   the last 24 hours, in mm. Readings outside 0 to `cap` are left out, as in the gauge totals. An hour with no reading is absent, never nought.
fetch_gauge_position <- function(measure_uri) {
  u <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uri)[1L])
  db_query(sprintf("SELECT lat, long FROM %s WHERE measure_uri = '%s' LIMIT 1", TBL_RT_REGISTER, u))
}
fetch_rain_hours <- function(measure_uri, cap = 100) {
  u <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uri)[1L])
  cap <- suppressWarnings(as.numeric(cap)[1L]); cap <- if (is.na(cap) || !is.finite(cap)) 100 else min(max(cap, 1), 1000)
  d <- as.data.table(db_query(sprintf("
    SELECT timestamp_seconds(CAST(FLOOR(unix_timestamp(date_time) / 3600) * 3600 AS BIGINT)) AS hour,
           SUM(value) AS mm
    FROM %s
    WHERE measure_uri = '%s'
      AND reading_date >= date_sub(current_date(), 1)
      AND date_time >= current_timestamp() - INTERVAL 24 HOURS
      AND value BETWEEN 0 AND %s
    GROUP BY CAST(FLOOR(unix_timestamp(date_time) / 3600) * 3600 AS BIGINT)
    ORDER BY hour
  ", TBL_RT_ALL, u, cap)))
  if (nrow(d) == 0L) return(data.table(hour = as.POSIXct(character(), tz = "UTC"), mm = numeric()))
  d[, `:=`(hour = as.POSIXct(hour, tz = "UTC"), mm = as.numeric(mm))]
  d[]
}

# fetch_rain_steps(), fetch_rain_month_totals() and fetch_rain_month_means(): for the Rivers and rain page of the new look (newlook_rain.R).
# fetch_rain_steps(): what every rain gauge recorded in each quarter of an hour, for the map of where it is raining. `last_step` is the newest quarter wanted, counted
#   in quarters of an hour since 1970; it is part of the cache key, so a new quarter is read when it comes. One row per measure, with its readings joined as "step:mm" and the
#   steps numbered from 0 (RAIN_STEPS_BACK quarters before the last). One row in place of a hundred keeps the read quick. A quarter with no reading is absent, never nought,
#   and a reading outside 0 to `cap` mm is left out, as in the gauge totals.
RAIN_STEPS_BACK <- 110L
fetch_rain_steps <- function(last_step, cap = 100) {
  last <- suppressWarnings(as.numeric(last_step)[1L]); if (is.na(last) || !is.finite(last)) stop("last_step must be a number")
  cap <- suppressWarnings(as.numeric(cap)[1L]); cap <- if (is.na(cap) || !is.finite(cap)) 100 else min(max(cap, 1), 1000)
  first <- floor(last) - RAIN_STEPS_BACK
  db_query(sprintf("
    WITH q AS (
      SELECT r.measure_uri, CAST(unix_timestamp(r.date_time) / 900 AS BIGINT) - %.0f AS step, ROUND(MAX(r.value), 2) AS mm
      FROM %s r JOIN %s g ON g.measure_uri = r.measure_uri
      WHERE g.parameter = 'rainfall'
        AND r.reading_date >= date_sub(current_date(), 2)
        AND r.date_time >= timestamp_seconds(%.0f) AND r.date_time <= timestamp_seconds(%.0f)
        AND unix_timestamp(r.date_time) %% 900 = 0
        AND r.value BETWEEN 0 AND %s
      GROUP BY r.measure_uri, CAST(unix_timestamp(r.date_time) / 900 AS BIGINT)
    )
    SELECT measure_uri, array_join(collect_list(concat(CAST(step AS STRING), ':', CAST(mm AS STRING))), ',') AS steps
    FROM q GROUP BY measure_uri
  ", first, TBL_RT_ALL, TBL_RT_REGISTER, first * 900, floor(last) * 900, cap))
}
# fetch_rain_month_totals(): the rain at every gauge over the complete rain days from `from` up to, not including, `to` (dates made in R), and how many of those days hold
#   at least 95% of their 96 readings. fetch_rain_month_means(): the HadUK-Grid mean at every gauge's cell to the end of one day of a month (job 44).
fetch_rain_month_totals <- function(from, to, cap = 100) {
  cap <- suppressWarnings(as.numeric(cap)[1L]); cap <- if (is.na(cap) || !is.finite(cap)) 100 else min(max(cap, 1), 1000)
  from <- format(as.Date(from), "%Y-%m-%d"); to <- format(as.Date(to), "%Y-%m-%d")
  db_query(sprintf("
    WITH d AS (
      SELECT r.measure_uri, CAST(r.date_time - INTERVAL 9 HOURS AS DATE) AS day, SUM(r.value) AS mm, COUNT(*) AS n
      FROM %s r JOIN %s g ON g.measure_uri = r.measure_uri
      WHERE g.parameter = 'rainfall'
        AND r.reading_date >= DATE '%s'
        AND r.date_time >= TIMESTAMP '%s 09:00:00' AND r.date_time < TIMESTAMP '%s 09:00:00'
        AND minute(r.date_time) %% 15 = 0 AND second(r.date_time) = 0
        AND r.value BETWEEN 0 AND %s
      GROUP BY r.measure_uri, CAST(r.date_time - INTERVAL 9 HOURS AS DATE)
    )
    SELECT measure_uri, SUM(mm) AS mm, SUM(CASE WHEN n >= 92 THEN 1 ELSE 0 END) AS days
    FROM d GROUP BY measure_uri
  ", TBL_RT_ALL, TBL_RT_REGISTER, from, from, to, cap))
}
fetch_rain_month_means <- function(start_month, day) {
  m <- as.integer(start_month)[1L]; d <- as.integer(day)[1L]
  if (is.na(m) || m < 1L || m > 12L || is.na(d) || d < 1L || d > 31L) stop("no such day")
  db_query(sprintf("SELECT id, mean FROM %s WHERE start_month = %d AND n_months = 1 AND day = %d", TBL_RAIN_REFERENCE, m, d))
}

# The radar on Raining now (notebook job 45, newlook_radar.R). Times are whole seconds since 1970, UTC.
# fetch_radar_index(): the pictures of the last hours up to the newest stored, without the pictures themselves. 9 hours: the 6 the page plays, and 3 before them for the totals.
# fetch_radar_pictures(), fetch_radar_clusters(): from one picture to another. The `rates` column is several times the size and is never read here.
# fetch_radar_spots(), fetch_radar_areas(): the rain on each cluster's wettest spot, and the target areas under each, for one picture.
radar_time <- function(t) { t <- suppressWarnings(as.numeric(t)[1L]); if (is.na(t) || !is.finite(t)) stop("a radar time must be a number"); sprintf("timestamp_seconds(%.0f)", floor(t)) }
fetch_radar_index <- function() db_query(sprintf("
    SELECT unix_timestamp(picture_time) AS t, n_cells, n_clusters, wet_share, no_data_share
    FROM %s WHERE picture_time > (SELECT MAX(picture_time) FROM %s) - INTERVAL 9 HOURS ORDER BY t
  ", TBL_RADAR_PICTURES, TBL_RADAR_PICTURES))
fetch_radar_pictures <- function(from, to) db_query(sprintf("SELECT unix_timestamp(picture_time) AS t, picture FROM %s WHERE picture_time BETWEEN %s AND %s", TBL_RADAR_PICTURES, radar_time(from), radar_time(to)))
fetch_radar_clusters <- function(from, to) db_query(sprintf("
    SELECT unix_timestamp(picture_time) AS t, cluster_id, pattern, cells, outline, track, unix_timestamp(first_seen) AS first_seen, speed_kmh, heading, intense_km2, area_ratio_30min, peak_mm_h,
           spot_x, spot_y, spot_mm_3h, spot_hits_3h, spot_spells_3h, pictures_3h, near_town, near_town_km
    FROM %s WHERE picture_time BETWEEN %s AND %s
  ", TBL_RADAR_CLUSTERS, radar_time(from), radar_time(to)))
fetch_radar_spots <- function(t) db_query(sprintf("SELECT cluster_id, spot_rates FROM %s WHERE picture_time = %s", TBL_RADAR_CLUSTERS, radar_time(t)))
fetch_radar_areas <- function(t) db_query(sprintf("SELECT cluster_id, kind, code, name, max_mm_3h FROM %s WHERE picture_time = %s", TBL_RADAR_AREAS, radar_time(t)))

# Forecast and observed (notebook jobs 46, 47 and 48, newlook_catch.R). Times are whole seconds since 1970, UTC, and an hour is named by its end. Catchments go by the
# reference of the gauge they drain to.
# fetch_catchments(): the outlines of the catchments that jobs 47 and 48 work out rain for: those with rain grid cells. The table itself holds all of England. fetch_catchment_rain(): what fell on each in every hour of the 75 up to the newest stored: the 48 the page looks back, and the 24 before
#   them for the totals. fetch_catchment_gauge_rain(): the rain gauges in a box, given in longitude and latitude and in kilometres of National Grid because some gauges have only one of the two, over the same 75 hours, as "hours before the end:mm". An hour counts only with its four readings.
# fetch_forecast_runs(): the forecast runs of a period. fetch_run_hours(): the first 40 hours of the runs given, "hours ahead:mm" in one string for each run and catchment.
# fetch_catchment_runs(): everything the runs said about one catchment in a period, as "hours ahead:length of the step:mm".
# fetch_catchment_record(), fetch_catchment_record_counts(): the days (09:00 to 09:00) of the last year with 24 hours of rain and a forecast, for one catchment, and counted for all.
#   A day ahead is the 03:00 run of that day, which has arrived by 09:00; two days ahead is the one before.
# fetch_rain_maps(): the hourly maps of what fell over the 75 hours to `end`. fetch_forecast_maps(): the maps of the runs given, for the hours ahead that the page adds up.
#   `mm` is a whole grid packed as text; nl_map_open() in newlook_catch.R reads it.
catch_code <- function(k) { k <- as.character(k)[1L]; if (is.na(k) || !grepl("^[A-Za-z0-9_.-]{1,30}$", k)) stop("not a gauge reference"); k }
fetch_catchments <- function() db_query(sprintf("
    SELECT station_reference AS code, station_name AS name, river_name AS river, km2, published_km2, quality, reason, downstream_reference AS downstream, geometry
    FROM %s WHERE geometry IS NOT NULL AND station_reference IN (SELECT station_reference FROM %s)
  ", TBL_CATCHMENTS, TBL_CATCHMENT_CELLS))
# River network (newlook_net.R). fetch_network_gauges(): every gauge job 46 stored, with the next one downstream, also those with no outline: the links run through them.
# fetch_network_levels(): the level at each of these gauges in every quarter of an hour, joined as "step:level" with step 0 NET_STEPS_BACK quarters before `last_step`. One row for each
#   level measure, also with no reading. A quarter with no reading is absent. 48 hours, 6 before them for the trend, and 3 for gauges that report late.
NET_STEPS_BACK <- 228L
fetch_network_gauges <- function() db_query(sprintf("
    SELECT station_reference AS code, station_name AS name, river_name AS river, km2, quality, reason, downstream_reference AS downstream FROM %s
  ", TBL_CATCHMENTS))
# fetch_river_diagrams(): one row for each gauge on each diagram that job 46 laid out. nl_net_stored() in newlook_net.R turns them into layouts.
fetch_river_diagrams <- function() db_query(sprintf("
    SELECT diagram_id, diagram_name, flows_to, gauges_traced, width, height, branch, branch_y, branch_x0, joins_branch, join_x, station_reference, stop_x, river_label, stands_for
    FROM %s ORDER BY diagram_id, branch, stop_x
  ", TBL_RIVER_DIAGRAMS))
fetch_network_levels <- function(codes, last_step) {
  codes <- vapply(codes, catch_code, "", USE.NAMES = FALSE); if (length(codes) == 0L) stop("no gauges asked for"); last <- suppressWarnings(as.numeric(last_step)[1L]); if (is.na(last) || !is.finite(last)) stop("last_step must be a number"); first <- floor(last) - NET_STEPS_BACK
  db_query(sprintf("
    WITH g AS (
      SELECT measure_uri, station_reference AS code FROM %s
      WHERE station_reference IN (%s) AND parameter = 'level' AND lower(qualifier) = 'stage'
    ), q AS (
      SELECT r.measure_uri, CAST(unix_timestamp(r.date_time) / 900 AS BIGINT) - %.0f AS step, ROUND(AVG(r.value), 3) AS level
      FROM %s r JOIN g ON g.measure_uri = r.measure_uri
      WHERE r.reading_date >= CAST(timestamp_seconds(%.0f) AS DATE)
        AND r.date_time >= timestamp_seconds(%.0f) AND r.date_time <= timestamp_seconds(%.0f)
        AND unix_timestamp(r.date_time) %% 900 = 0
        AND r.value IS NOT NULL
      GROUP BY r.measure_uri, CAST(unix_timestamp(r.date_time) / 900 AS BIGINT)
    )
    SELECT g.measure_uri, g.code, array_join(collect_list(concat(CAST(q.step AS STRING), ':', CAST(q.level AS STRING))), ',') AS steps
    FROM g LEFT JOIN q ON q.measure_uri = g.measure_uri GROUP BY g.measure_uri, g.code
  ", TBL_RT_REGISTER, paste0("'", codes, "'", collapse = ", "), first, TBL_RT_ALL, first * 900, first * 900, floor(last) * 900))
}
fetch_catchment_rain <- function() db_query(sprintf("
    SELECT unix_timestamp(hour_end) AS t, station_reference AS code, rain_mm AS mm, radar_mm AS radar, CASE WHEN method = 'gauges' THEN 0 ELSE 1 END AS by_radar, nearest_gauge_km AS km
    FROM %s WHERE hour_end > (SELECT MAX(hour_end) FROM %s WHERE rain_mm IS NOT NULL) - INTERVAL 75 HOURS
  ", TBL_CATCHMENT_RAIN, TBL_CATCHMENT_RAIN))
fetch_catchment_gauge_rain <- function(box, frame, end, cap = 100) {
  km <- 1000 * suppressWarnings(as.numeric(frame)); if (length(km) != 3L || any(!is.finite(km))) stop("a frame is three numbers"); box <- suppressWarnings(as.numeric(box)); cap <- suppressWarnings(as.numeric(cap)[1L]); if (length(box) != 4L || any(!is.finite(box))) stop("a box is four numbers"); cap <- if (is.na(cap)) 100 else min(max(cap, 1), 1000)
  end <- floor(as.numeric(end)[1L]); at <- radar_time(end)
  db_query(sprintf("
    WITH h AS (
      SELECT g.measure_uri, MAX(try_cast(g.lat AS DOUBLE)) AS lat, MAX(try_cast(g.long AS DOUBLE)) AS long, MAX(try_cast(g.easting AS DOUBLE)) AS easting, MAX(try_cast(g.northing AS DOUBLE)) AS northing, CAST(floor((%.0f - unix_timestamp(r.date_time)) / 3600) AS INT) AS back, SUM(try_cast(r.value AS DOUBLE)) AS mm
      FROM %s r JOIN %s g ON g.measure_uri = r.measure_uri
      WHERE g.parameter = 'rainfall' AND ((try_cast(g.long AS DOUBLE) BETWEEN %.4f AND %.4f AND try_cast(g.lat AS DOUBLE) BETWEEN %.4f AND %.4f) OR (try_cast(g.easting AS DOUBLE) BETWEEN %.0f AND %.0f AND try_cast(g.northing AS DOUBLE) BETWEEN %.0f AND %.0f))
        AND r.reading_date BETWEEN CAST(%s AS DATE) - INTERVAL 4 DAYS AND CAST(%s AS DATE) + INTERVAL 1 DAY
        AND r.date_time > %s - INTERVAL 75 HOURS AND r.date_time <= %s AND minute(r.date_time) %% 15 = 0 AND second(r.date_time) = 0 AND try_cast(r.value AS DOUBLE) BETWEEN 0 AND %s
      GROUP BY g.measure_uri, CAST(floor((%.0f - unix_timestamp(r.date_time)) / 3600) AS INT) HAVING COUNT(*) >= 4
    )
    SELECT measure_uri, MAX(lat) AS lat, MAX(long) AS long, MAX(easting) AS easting, MAX(northing) AS northing, array_join(collect_list(concat(CAST(back AS STRING), ':', CAST(ROUND(mm, 1) AS STRING))), ',') AS steps FROM h GROUP BY measure_uri
  ", end, TBL_RT_ALL, TBL_RT_REGISTER, box[1L], box[3L], box[2L], box[4L], km[1L], km[1L] + km[3L], km[2L], km[2L] + km[3L], at, at, at, at, cap, end))
}
fetch_forecast_runs <- function(from, to) db_query(sprintf("
    SELECT unix_timestamp(run_time) AS r, unix_timestamp(arrived_at) AS a, reach_hours AS reach, missing_steps AS missing
    FROM %s WHERE model = 'ukv' AND run_time BETWEEN %s AND %s ORDER BY r
  ", TBL_FORECAST_RUNS, radar_time(from), radar_time(to)))
fetch_run_hours <- function(runs) db_query(sprintf("
    SELECT unix_timestamp(run_time) AS r, station_reference AS code, array_join(collect_list(concat(CAST(CAST((unix_timestamp(period_end) - unix_timestamp(run_time)) / 3600 AS INT) AS STRING), ':', CAST(ROUND(rain_mm, 2) AS STRING))), ',') AS steps
    FROM %s WHERE model = 'ukv' AND step_hours = 1 AND run_time IN (%s) AND period_end <= run_time + INTERVAL 40 HOURS GROUP BY run_time, station_reference
  ", TBL_CATCHMENT_FORECAST, paste(vapply(runs, radar_time, ""), collapse = ", ")))
fetch_catchment_runs <- function(code, from, to) db_query(sprintf("
    SELECT unix_timestamp(f.run_time) AS r, array_join(collect_list(concat(CAST(CAST((unix_timestamp(f.period_end) - unix_timestamp(f.run_time)) / 3600 AS INT) AS STRING), ':', CAST(f.step_hours AS STRING), ':', CAST(ROUND(f.rain_mm, 2) AS STRING))), ',') AS steps
    FROM %s f WHERE f.model = 'ukv' AND f.station_reference = '%s' AND f.run_time >= %s - INTERVAL 120 HOURS AND f.period_end > %s AND f.period_start < %s GROUP BY f.run_time
  ", TBL_CATCHMENT_FORECAST, catch_code(code), radar_time(from), radar_time(from), radar_time(to)))
fetch_rain_maps <- function(end) db_query(sprintf("
    SELECT unix_timestamp(hour_end) AS t, west_km AS west, south_km AS south, cell_km AS cell, across, up, mm
    FROM %s WHERE hour_end > %s - INTERVAL 75 HOURS AND hour_end <= %s
  ", TBL_RAIN_MAP_OBSERVED, radar_time(end), radar_time(end)))
fetch_forecast_maps <- function(runs) db_query(sprintf("
    SELECT unix_timestamp(run_time) AS r, CAST((unix_timestamp(period_end) - unix_timestamp(run_time)) / 3600 AS INT) AS l, west_km AS west, south_km AS south, cell_km AS cell, across, up, mm
    FROM %s WHERE model = 'ukv' AND step_hours = 1 AND run_time IN (%s) AND period_end > run_time + INTERVAL 2 HOURS AND period_end <= run_time + INTERVAL 40 HOURS
  ", TBL_RAIN_MAP_FORECAST, paste(vapply(runs, radar_time, ""), collapse = ", ")))
catchment_days_sql <- function(code = NULL) {
  one <- if (is.null(code)) "" else sprintf(" AND station_reference = '%s'", catch_code(code))
  sprintf("
    WITH f AS (
      SELECT station_reference AS code, CAST(run_time AS DATE) AS day,
             SUM(CASE WHEN period_start >= run_time + INTERVAL 6 HOURS AND period_end <= run_time + INTERVAL 30 HOURS THEN rain_mm END) AS a, SUM(CASE WHEN period_start >= run_time + INTERVAL 6 HOURS AND period_end <= run_time + INTERVAL 30 HOURS THEN step_hours END) AS na,
             SUM(CASE WHEN period_start >= run_time + INTERVAL 30 HOURS THEN rain_mm END) AS b, SUM(CASE WHEN period_start >= run_time + INTERVAL 30 HOURS THEN step_hours END) AS nb
      FROM %s WHERE model = 'ukv' AND hour(run_time) = 3 AND run_time >= current_timestamp() - INTERVAL 368 DAYS AND period_end <= run_time + INTERVAL 54 HOURS%s GROUP BY station_reference, CAST(run_time AS DATE)
    ), o AS (
      SELECT station_reference AS code, CAST(hour_end - INTERVAL 9 HOURS - INTERVAL 1 SECOND AS DATE) AS day, SUM(rain_mm) AS mm
      FROM %s WHERE hour_end >= current_timestamp() - INTERVAL 367 DAYS%s GROUP BY station_reference, CAST(hour_end - INTERVAL 9 HOURS - INTERVAL 1 SECOND AS DATE) HAVING COUNT(rain_mm) = 24
    ), d AS (
      SELECT o.code, o.day, o.mm, x.a, y.b FROM o JOIN f x ON x.code = o.code AND x.day = o.day AND x.na = 24 LEFT JOIN f y ON y.code = o.code AND y.day = date_sub(o.day, 1) AND y.nb = 24
    )", TBL_CATCHMENT_FORECAST, one, TBL_CATCHMENT_RAIN, one)
}
fetch_catchment_record <- function(code) db_query(paste(catchment_days_sql(catch_code(code)), "SELECT date_format(day, 'yyyy-MM-dd') AS day, ROUND(mm, 1) AS mm, ROUND(a, 1) AS a, ROUND(b, 1) AS b FROM d ORDER BY day"))
fetch_catchment_record_counts <- function() db_query(paste(catchment_days_sql(), "SELECT code, COUNT(*) AS days, SUM(CASE WHEN mm >= 20 THEN 1 ELSE 0 END) AS wet, SUM(CASE WHEN mm >= 20 AND a >= 20 THEN 1 ELSE 0 END) AS hit FROM d GROUP BY code"))

# fetch_area_gauges(): every Observed flood warning threshold linked to a gauge for ONE warning area (job 28's target_area), with each gauge's newest level
#   and its level two to four hours ago, as fetch_threshold_board() but for the area detail page. All of the area's thresholds come back, not only the lowest.
fetch_area_gauges <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  db_query(sprintf("
    SELECT t.*, l.value AS last_value, l.date_time AS last_time, p.value_3h_ago, r.station_label AS gauge_station, r.river_name AS gauge_river
    FROM (SELECT * FROM %s WHERE link_status IN ('linked', 'linked_chosen') AND value_in_measure_unit IS NOT NULL AND target_area = '%s') t
    LEFT JOIN %s l ON l.measure_uri = t.measure_uri
    LEFT JOIN (
      SELECT measure_uri, AVG(value) AS value_3h_ago
      FROM %s
      WHERE reading_date >= date_sub(current_date(), 1)
        AND date_time BETWEEN current_timestamp() - INTERVAL 4 HOURS AND current_timestamp() - INTERVAL 2 HOURS
      GROUP BY measure_uri
    ) p ON p.measure_uri = t.measure_uri
    LEFT JOIN %s r ON r.measure_uri = t.measure_uri
  ", TBL_FW_THRESHOLDS, id, TBL_RT_LATEST, TBL_RT_ALL, TBL_RT_REGISTER))
}

fetch_pipeline_health <- function() {
  db_query(sprintf("
    SELECT check_name, status, value, detail, checked_at
    FROM %s
  ", TBL_HEALTH))
}


# -----------------------------------------------------------------------------
# fetch_changes()
#
# What changed in a statement against the one before it (job 18), per
# constituency, forecast day and flood source. Unchanged cells are not
# stored. History is kept, so the statement_id picks the right batch. Rows
# are limited to the active geometry source.
# -----------------------------------------------------------------------------

fetch_changes <- function(statement_id) {
  db_query(sprintf("
    SELECT
      constituency_id,
      constituency_name,
      forecast_date,
      day_index,
      source,
      previous_rank,
      new_rank,
      rank_change,
      change_type
    FROM %s
    WHERE statement_id    = %d
      AND geometry_source = '%s'
    ORDER BY new_rank DESC, rank_change DESC, constituency_name
  ", TBL_CHANGES, as.integer(statement_id), GEOMETRY_SOURCE))
}


# -----------------------------------------------------------------------------
# fetch_changes_log()
#
# One row if job 18 compared this statement with the one before it, none if it
# has not. n_changes = 0 is a real "nothing moved". flagged_* and medium_plus_*
# count the constituencies each statement flags over all five of its own days. The table is newer than the
# rest, so a caller treats an error (table missing) as "unknown", not a gap.
# -----------------------------------------------------------------------------

fetch_changes_log <- function(statement_id) {
  # SELECT * on purpose: the headline counts (flagged_*, medium_plus_*) arrive with a
  # later version of job 18. Until it has run, the log table has no such columns, and
  # naming them would fail the whole query and lose the rest of the row.
  db_query(sprintf("
    SELECT *
    FROM %s
    WHERE statement_id    = %d
      AND geometry_source = '%s'
  ", TBL_CHANGES_LOG, as.integer(statement_id), GEOMETRY_SOURCE))
}


# -----------------------------------------------------------------------------
# fetch_potential_areas()
#
# The flood warning and flood alert areas that sit under the statement's risk
# polygons, counted per constituency. These are POTENTIAL warnings and alerts:
# places where one could be issued, not ones in force. Works for any statement,
# because fgs_ea_area_intersections keeps every statement's rows (EA areas with
# less than 25% covered are already dropped there). An area is linked to a
# constituency when at least TARGET_AREA_MIN_PCT of the area lies inside it, the
# same rule the pipeline uses for warning contacts. An area spanning several
# constituencies counts once in each; an area under several days or polygons
# counts once. min_rank keeps only areas under polygons at that risk rank or
# above (0 keeps all; 1 Very Low, 2 Low, 3 Medium, 4 High). sources keeps only
# areas under polygons of those flood sources (NULL keeps all).
# -----------------------------------------------------------------------------

fetch_potential_areas <- function(statement_id, min_rank = 0L, sources = NULL) {
  source_sql <- if (length(sources) > 0L) {
    sprintf("AND LOWER(source) IN (%s)", paste0("'", gsub("[^a-z]", "", tolower(sources)), "'", collapse = ", "))
  } else ""
  db_query(sprintf("
    SELECT
      l.constituency_id,
      COUNT(DISTINCT CASE WHEN LOWER(e.ea_area_type) = 'flood_warning' THEN e.ea_area_code END) AS warning_areas,
      COUNT(DISTINCT CASE WHEN LOWER(e.ea_area_type) = 'flood_alert'   THEN e.ea_area_code END) AS alert_areas
    FROM (
      SELECT DISTINCT ea_area_code, ea_area_type
      FROM %s
      WHERE statement_id    = %d
        AND geometry_source = '%s'
        AND CASE risk_level WHEN 'Very Low' THEN 1 WHEN 'Low' THEN 2 WHEN 'Medium' THEN 3 WHEN 'High' THEN 4 ELSE 0 END >= %d
        %s
    ) e
    JOIN %s l ON l.ea_area_code = e.ea_area_code
    WHERE l.intersection_pct >= %s
    GROUP BY l.constituency_id
  ", TBL_EA_INTERSECT, as.integer(statement_id), GEOMETRY_SOURCE, as.integer(min_rank), source_sql,
     TBL_EA_CONSTITUENCY_LOOKUP, format(TARGET_AREA_MIN_PCT, scientific = FALSE)))
}


# -----------------------------------------------------------------------------
# fetch_warning_history()
#
# Every alert and warning the pipeline has recorded (job 25, one episode per run
# in force) linked to constituencies by the same rule as the contacts: an area
# belongs to a constituency when at least TARGET_AREA_MIN_PCT of it lies inside.
# Counted by day of issue so the app can narrow the period without another
# query. n_severe counts the warnings that reached severe at any point.
# -----------------------------------------------------------------------------

fetch_warning_history <- function() {
  db_query(sprintf("
    SELECT
      l.constituency_id,
      e.ea_area_code,
      MAX(n.ea_area_name)                                  AS ea_area_name,
      LOWER(e.area_type)                                   AS ea_area_type,
      CAST(e.start_time AS DATE)                           AS issued_date,
      COUNT(*)                                             AS n_issued,
      SUM(CASE WHEN e.had_severe THEN 1 ELSE 0 END)        AS n_severe
    FROM %s e
    JOIN %s l ON l.ea_area_code = e.ea_area_code
    LEFT JOIN (
      SELECT ea_area_code, ea_area_name FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area_name FROM %s
    ) n ON n.ea_area_code = e.ea_area_code
    WHERE l.intersection_pct >= %s
      AND LOWER(e.area_type) IN ('flood_alert', 'flood_warning')
    GROUP BY l.constituency_id, e.ea_area_code, LOWER(e.area_type), CAST(e.start_time AS DATE)
  ", TBL_WARNING_EPISODES, TBL_EA_CONSTITUENCY_LOOKUP, TBL_EA_FWA, TBL_EA_FAA,
     format(TARGET_AREA_MIN_PCT, scientific = FALSE)))
}


# fetch_area_history(): every alert and warning episode counted by area and day of issue, with the time each was in force, so the app can narrow the
#   period in R. minutes_timed adds the durations of episodes that have ended; n_timed counts them; an episode with no end message (open, or open for
#   over 30 days and treated as having lost it) has no duration and is counted in n_open. longest_minutes is the longest one that ended.
fetch_area_history <- function() {
  db_query(sprintf("
    SELECT
      e.ea_area_code,
      MAX(n.ea_area_name)                                              AS ea_area_name,
      MAX(n.ea_area)                                                   AS ea_area,
      LOWER(e.area_type)                                               AS ea_area_type,
      CAST(e.start_time AS DATE)                                       AS issued_date,
      COUNT(*)                                                         AS n_issued,
      SUM(CASE WHEN e.had_severe THEN 1 ELSE 0 END)                    AS n_severe,
      SUM(CASE WHEN e.end_time IS NOT NULL THEN e.duration_minutes ELSE 0 END) AS minutes_timed,
      SUM(CASE WHEN e.end_time IS NOT NULL THEN 1 ELSE 0 END)          AS n_timed,
      MAX(CASE WHEN e.end_time IS NOT NULL THEN e.duration_minutes END) AS longest_minutes,
      SUM(CASE WHEN e.end_time IS NULL THEN 1 ELSE 0 END)              AS n_open
    FROM %s e
    LEFT JOIN (
      SELECT ea_area_code, ea_area_name, ea_area FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area_name, ea_area FROM %s
    ) n ON n.ea_area_code = e.ea_area_code
    WHERE LOWER(e.area_type) IN ('flood_alert', 'flood_warning')
    GROUP BY e.ea_area_code, LOWER(e.area_type), CAST(e.start_time AS DATE)
  ", TBL_WARNING_EPISODES, TBL_EA_FWA, TBL_EA_FAA))
}


# -----------------------------------------------------------------------------
# Warnings against the FGS (ea_warning_fgs_coverage, job 26)
#
# fetch_coverage_summary(): counts of warnings by risk threshold, category (before, same day,
#   later days only, none) and lead, made in the warehouse so little crosses the wire.
# fetch_coverage_warnings(): the warnings themselves for a period, newest first, with how the
#   chosen risk threshold covered each. Capped at `limit` rows.
# fetch_coverage_detail(): every FGS statement that put a polygon over one warning's area for a
#   date it was in force (the issue day and any later day). The area code reaches the SQL as letters, digits, dashes and
#   underscores only.
# fetch_coverage_span(): the first and last issue dates held.
# -----------------------------------------------------------------------------

coverage_where <- function(from, to, type) {
  sprintf("issue_date BETWEEN '%s' AND '%s' AND %s", format(as.Date(from), "%Y-%m-%d"), format(as.Date(to), "%Y-%m-%d"),
          coverage_type_sql(type))
}

fetch_coverage_summary <- function(from, to, type = "any") {
  one <- function(r) {
    sql <- sprintf("
      SELECT %d AS threshold, category, lead_days, COUNT(*) AS n FROM (
        SELECT CASE WHEN first_cover_ge{R} < issue_date THEN 'before'
                    WHEN first_cover_ge{R} IS NOT NULL THEN 'same_day'
                    WHEN later_rank >= {R} THEN 'later'
                    ELSE 'none' END AS category,
               CASE WHEN first_cover_ge{R} < issue_date THEN datediff(issue_date, first_cover_ge{R}) END AS lead_days
        FROM %s WHERE %s
      ) GROUP BY category, lead_days", r, TBL_WARNING_FGS, coverage_where(from, to, type))
    gsub("{R}", as.character(r), sql, fixed = TRUE)
  }
  d <- as.data.table(db_query(paste(vapply(1:4, one, character(1)), collapse = " UNION ALL ")))
  if (nrow(d)) d[, `:=`(threshold = as.integer(threshold), lead_days = as.integer(lead_days), n = as.integer(n))]
  d
}

fetch_coverage_warnings <- function(from, to, type = "any", min_rank = 1L, limit = 20000L) {
  r <- max(1L, min(4L, as.integer(min_rank)))
  db_query(sprintf("
    SELECT episode_id, ea_area_code, ea_area_name, area_type, start_time, end_time, peak_level, had_severe, stale_open,
           issue_date, max_rank, issue_day_rank, later_rank, first_cover_ge%d AS first_cover, sources
    FROM %s
    WHERE %s
    ORDER BY start_time DESC
    LIMIT %d
  ", r, TBL_WARNING_FGS, coverage_where(from, to, type), as.integer(limit)))
}

fetch_coverage_detail <- function(ea_area_code, from, to) {
  code <- gsub("[^A-Za-z0-9_-]", "", as.character(ea_area_code))
  db_query(sprintf("
    SELECT s.statement_id, s.issued_at, i.forecast_date, i.day_index, i.source, i.risk_level,
           i.impact_label, i.likelihood_label, i.intersection_pct, i.link_type
    FROM %s i
    JOIN %s s ON s.statement_id = i.statement_id
    WHERE i.ea_area_code = '%s'
      AND i.geometry_source = '%s'
      AND to_date(i.forecast_date) BETWEEN '%s' AND '%s'
      AND %s >= 1
    ORDER BY s.issued_at, i.forecast_date, i.source
  ", TBL_EA_INTERSECT, TBL_STATEMENTS, code, GEOMETRY_SOURCE,
     format(as.Date(from), "%Y-%m-%d"), format(as.Date(to), "%Y-%m-%d"),
     "CASE i.risk_level WHEN 'Very Low' THEN 1 WHEN 'Low' THEN 2 WHEN 'Medium' THEN 3 WHEN 'High' THEN 4 ELSE 0 END"))
}

fetch_coverage_span <- function() {
  d <- db_query(sprintf("SELECT MIN(issue_date) AS first_date, MAX(issue_date) AS last_date FROM %s", TBL_WARNING_FGS))
  if (nrow(d) == 0L || is.na(d$first_date[1L])) NULL else list(first = as.Date(d$first_date[1L]), last = as.Date(d$last_date[1L]))
}


# -----------------------------------------------------------------------------
# fetch_warning_episodes()
#
# Every alert and warning (one row per run in force) for the areas linked to ONE
# constituency, by the same overlap rule as fetch_warning_history(). The id reaches
# the SQL as letters and digits only. end_time is NULL while an episode is open.
# -----------------------------------------------------------------------------

# fetch_area_episodes(): every alert or warning issued for one area (the same episodes as above, by area instead of by constituency), for the
#   area detail page's warning issue history. end_time is NULL while an episode is open. The id reaches the SQL as safe characters only.
# ---- Economics (FGS_Notebooks job 38) ---------------------------------------------------------------------------------------------
fetch_econ_assumptions <- function() {
  db_query(sprintf("SELECT item, scenario, value, unit, source, price_year, note FROM %s", TBL_ECON_ASSUMPTIONS))
}

# fetch_gauge_area_links(): which warning areas each gauge's thresholds belong to (job 28), one row per area and gauge measure.
fetch_gauge_area_links <- function() {
  db_query(sprintf("
    SELECT DISTINCT t.target_area AS area_id, t.measure_uri, r.station_label AS gauge, r.river_name AS river
    FROM (SELECT * FROM %s WHERE link_status IN ('linked', 'linked_chosen') AND target_area IS NOT NULL) t
    LEFT JOIN %s r ON r.measure_uri = t.measure_uri
  ", TBL_FW_THRESHOLDS, TBL_RT_REGISTER))
}

# ---- Rapid Flood Guidance (FGS_Notebooks jobs 36 and 37) ---------------------------------------------------------------------
# The update id reaches the SQL as safe characters only (ids are numbers, or none_<time> for a "no guidance" state).
rfg_key_safe <- function(update_key) gsub("[^A-Za-z0-9_.:-]", "", as.character(update_key))

# fetch_rfg_updates(): the newest updates (and "no guidance" states), newest first.
fetch_rfg_updates <- function(limit = 50L) {
  db_query(sprintf("
    SELECT update_key, rfg_id, status, is_present, issued_at, last_updated, pdf_url, national_summary, n_polygons, n_valid
    FROM %s
    ORDER BY last_updated DESC
    LIMIT %d
  ", TBL_RFG_UPDATES, as.integer(limit)))
}

# fetch_rfg_totals(): per update, what job 37 counted under its polygons (restricted): the sum of the polygons, which seldom overlap, and the same for the
#   polygons still in force. SELECT * so a table built before the is_valid flag was added still reads.
# fetch_rfg_check(): the one-row heartbeat job 36 writes every run (when it checked, how it ended, the latest update). Quiet feeds change rarely, so this is the
#   evidence that the poll is alive.
fetch_rfg_check <- function() db_query(sprintf("SELECT checked_at, result, latest_update_key, latest_last_updated, latest_status FROM %s LIMIT 1", TBL_RFG_CHECKS))

fetch_rfg_totals <- function() {
  rfg_totals(db_query(sprintf("SELECT * FROM %s", TBL_RFG_EXPOSURE)))
}

# fetch_rfg_polygons(): the polygons of one update as sf (longitude and latitude), with their text, counties and whether each is still valid. NULL when none.
fetch_rfg_polygons <- function(update_key) {
  dt <- db_query(sprintf("
    SELECT update_key, polygon_number, geometry, updated_at, latest_update, counties, is_valid
    FROM %s
    WHERE update_key = '%s' AND geometry IS NOT NULL
    ORDER BY polygon_number
  ", TBL_RFG_POLYGONS, rfg_key_safe(update_key)))
  if (nrow(dt) == 0L) return(NULL)
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}

fetch_rfg_exposure <- function(update_key) {
  db_query(sprintf("SELECT * FROM %s WHERE update_key = '%s' ORDER BY polygon_number", TBL_RFG_EXPOSURE, rfg_key_safe(update_key)))
}

fetch_rfg_constituencies <- function(update_key) {
  db_query(sprintf("SELECT * FROM %s WHERE update_key = '%s' ORDER BY people DESC", TBL_RFG_CONSTITUENCIES, rfg_key_safe(update_key)))
}

fetch_rfg_areas <- function(update_key) {
  db_query(sprintf("SELECT * FROM %s WHERE update_key = '%s' ORDER BY people DESC", TBL_RFG_AREAS, rfg_key_safe(update_key)))
}

fetch_rfg_sites <- function(update_key) {
  db_query(sprintf("SELECT * FROM %s WHERE update_key = '%s' ORDER BY rofrs_rank DESC, name", TBL_RFG_SITES, rfg_key_safe(update_key)))
}

# fetch_area_issue_counts(): for every area, how many alerts or warnings were issued in the last `days` days, and how many of them reached severe.
fetch_area_issue_counts <- function(days = 365L) {
  db_query(sprintf("
    SELECT ea_area_code AS area_id, COUNT(*) AS issued_12m, SUM(CASE WHEN had_severe THEN 1 ELSE 0 END) AS severe_12m
    FROM %s
    WHERE start_time >= date_sub(current_date(), %d) AND LOWER(area_type) IN ('flood_alert', 'flood_warning')
    GROUP BY ea_area_code
  ", TBL_WARNING_EPISODES, as.integer(days)))
}

fetch_area_episodes <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  db_query(sprintf("
    SELECT episode_id, ea_area_code, LOWER(area_type) AS ea_area_type, start_time, end_time, duration_minutes, peak_level, had_severe, stale_open
    FROM %s
    WHERE ea_area_code = '%s' AND LOWER(area_type) IN ('flood_alert', 'flood_warning')
    ORDER BY start_time DESC
  ", TBL_WARNING_EPISODES, id))
}

# fetch_episodes_for_areas(): every alert or warning issued for any of a list of area codes, for the place history charts. The codes reach the SQL as
#   letters, digits and a few marks only. No cap on the list: a Local Resilience Forum can hold several hundred Target Areas.
fetch_episodes_for_areas <- function(codes) {
  ids <- unique(substr(gsub("[^A-Za-z0-9_.-]", "", as.character(codes)), 1L, 40L))
  ids <- ids[nzchar(ids)]
  if (length(ids) == 0L) return(NULL)
  db_query(sprintf("
    SELECT episode_id, ea_area_code, LOWER(area_type) AS ea_area_type, start_time, end_time, duration_minutes, peak_level, had_severe, stale_open
    FROM %s
    WHERE ea_area_code IN (%s) AND LOWER(area_type) IN ('flood_alert', 'flood_warning')
    ORDER BY start_time DESC
  ", TBL_WARNING_EPISODES, paste0("'", ids, "'", collapse = ", ")))
}

# fetch_area_owners(): the Environment Agency area that manages each warning and alert area, as the feed gives it (Wessex, Thames and so on),
#   one row per area code. ea_area is NA where the feed gave none.
fetch_area_owners <- function() {
  db_query(sprintf("
    SELECT ea_area_code AS area_id, MAX(ea_area) AS ea_area FROM (
      SELECT ea_area_code, ea_area FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area FROM %s
    ) GROUP BY ea_area_code
  ", TBL_EA_FWA, TBL_EA_FAA))
}

# fetch_ea_area_episodes(): every alert or warning issued for any area managed by one EA area, for the EA Area history chart. `ea_area` is the name as
#   the feed gives it; NOT_RECORDED_EA_AREA stands for the areas with none. The name reaches the SQL as letters, digits, spaces and a few marks only,
#   with a quote doubled.
NOT_RECORDED_EA_AREA <- "Not recorded"
fetch_ea_area_episodes <- function(ea_area) {
  nm <- gsub("[^A-Za-z0-9 &,.()'/-]", "", as.character(ea_area))
  cond <- if (identical(nm, NOT_RECORDED_EA_AREA)) "(n.ea_area IS NULL OR n.ea_area = '')" else sprintf("n.ea_area = '%s'", gsub("'", "''", nm, fixed = TRUE))
  db_query(sprintf("
    SELECT e.episode_id, e.ea_area_code, LOWER(e.area_type) AS ea_area_type, e.start_time, e.end_time, e.duration_minutes, e.peak_level, e.had_severe, e.stale_open
    FROM %s e
    JOIN (
      SELECT ea_area_code, ea_area FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area FROM %s
    ) n ON n.ea_area_code = e.ea_area_code
    WHERE %s AND LOWER(e.area_type) IN ('flood_alert', 'flood_warning')
    ORDER BY e.start_time DESC
  ", TBL_WARNING_EPISODES, TBL_EA_FWA, TBL_EA_FAA, cond))
}

fetch_warning_episodes <- function(constituency_id) {
  cid <- gsub("[^A-Za-z0-9]", "", as.character(constituency_id))
  db_query(sprintf("
    SELECT
      e.episode_id,
      e.ea_area_code,
      MAX(n.ea_area_name)  AS ea_area_name,
      LOWER(e.area_type)   AS ea_area_type,
      e.start_time,
      e.end_time,
      e.duration_minutes,
      e.peak_level,
      e.had_severe,
      e.stale_open
    FROM %s e
    JOIN %s l ON l.ea_area_code = e.ea_area_code
    LEFT JOIN (
      SELECT ea_area_code, ea_area_name FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area_name FROM %s
    ) n ON n.ea_area_code = e.ea_area_code
    WHERE l.constituency_id = '%s'
      AND l.intersection_pct >= %s
      AND LOWER(e.area_type) IN ('flood_alert', 'flood_warning')
    GROUP BY e.episode_id, e.ea_area_code, LOWER(e.area_type), e.start_time, e.end_time,
             e.duration_minutes, e.peak_level, e.had_severe, e.stale_open
    ORDER BY e.start_time DESC
  ", TBL_WARNING_EPISODES, TBL_EA_CONSTITUENCY_LOOKUP, TBL_EA_FWA, TBL_EA_FAA, cid,
     format(TARGET_AREA_MIN_PCT, scientific = FALSE)))
}


# -----------------------------------------------------------------------------
# fetch_warnings_in_force()
#
# Every area with an alert, warning or severe warning in force now, nationally: one row per
# EA area (flood_warnings_current, job 11; severity 1 severe flood warning, 2 flood warning,
# 3 flood alert; 4 is "no longer in force"). The Overview counts the rows by level and lists
# them when a count is clicked.
# -----------------------------------------------------------------------------

fetch_warnings_in_force <- function() {
  db_query(sprintf("
    SELECT
      flood_area_id,
      severity_level,
      description,
      river_or_sea,
      county,
      time_raised,
      time_severity_changed,
      message,
      time_message_changed
    FROM %s
    WHERE severity_level BETWEEN 1 AND 3
    ORDER BY severity_level, county, description
  ", TBL_FLOOD_WARN_CURRENT))
}


# -----------------------------------------------------------------------------
# Warning area exposure (ea_area_exposure and ea_area_overlaps, FGS_Notebooks job 35; restricted schema)
#
# fetch_area_exposure(): one row per flood warning area and flood alert area: people, households,
#   the rivers and sea bands, Flood Zones, the unique and split counts that cope with overlap, and the
#   sites inside. Rivers and sea only.
# fetch_area_overlaps(): the areas of the same kind that share people with one area.
#   The id comes from a browser input, so it is reduced to safe characters before the SQL.
# -----------------------------------------------------------------------------

fetch_area_exposure <- function() {
  # SELECT * so a table built before a column was added (the area risk score, added later) still reads; ensure_area_columns() fills the gaps.
  ensure_area_columns(db_query(sprintf("SELECT * FROM %s", TBL_AREA_EXPOSURE)))
}

# fetch_area_shape(): one warning or alert area's boundary (sf, longitude and latitude), for the area detail map. NULL when not found.
fetch_area_shape <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  dt <- db_query(sprintf("
    SELECT ea_area_code, geometry FROM %s WHERE ea_area_code = '%s' AND geometry IS NOT NULL
    UNION ALL
    SELECT ea_area_code, geometry FROM %s WHERE ea_area_code = '%s' AND geometry IS NOT NULL
  ", TBL_EA_FWA, id, TBL_EA_FAA, id))
  if (nrow(dt) == 0L) return(NULL)
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}

# fetch_area_nafra(): the NaFRA2 rivers and sea band polygons clipped to one area (FGS_Notebooks job 39), as sf in longitude and latitude with band and band_rank.
#   NULL when the table is missing or holds nothing for the area; the Target Area Summary then falls back to the 100 m cells. The id is reduced to safe characters.
fetch_area_nafra <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  dt <- db_query(sprintf("SELECT band, band_rank, geojson FROM %s WHERE area_id = '%s' AND geojson IS NOT NULL ORDER BY band_rank", TBL_AREA_NAFRA, id))
  if (is.null(dt) || nrow(dt) == 0L) return(NULL)
  geom <- geojsonsf::geojson_sfc(dt$geojson)
  sf::st_sf(data.frame(band = dt$band, band_rank = as.integer(dt$band_rank), stringsAsFactors = FALSE), geometry = geom, crs = 4326)
}

# fetch_area_forecast(): one area's rows in the FGS intersections for ONE statement, every day: day_index, source, risk_level, impact_label, likelihood_label,
#   intersection_pct. Rows only where a polygon covers the area, so a day with none is absent (area_forecast_days() turns that into "No risk flagged").
fetch_area_forecast <- function(statement_id, area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  db_query(sprintf("
    SELECT day_index, forecast_date, source, risk_level, impact_label, likelihood_label, intersection_pct
    FROM %s
    WHERE statement_id = %d AND geometry_source = '%s' AND ea_area_code = '%s'
    ORDER BY day_index
  ", TBL_EA_INTERSECT, as.integer(statement_id), GEOMETRY_SOURCE, id))
}

# fetch_area_shapes(): the boundaries (sf, longitude and latitude) of these warning and alert areas, for the icons on the Overview map. At most 2000 ids, reduced to
#   safe characters. An id with no boundary is simply absent. NULL when none is found.
fetch_area_shapes <- function(area_ids) {
  ids <- unique(gsub("[^A-Za-z0-9_.-]", "", as.character(area_ids))); ids <- head(ids[nzchar(ids)], 2000L)
  if (length(ids) == 0L) return(NULL)
  quoted <- paste0("'", ids, "'", collapse = ", ")
  dt <- db_query(sprintf("
    SELECT ea_area_code, geometry FROM %s WHERE ea_area_code IN (%s) AND geometry IS NOT NULL
    UNION ALL
    SELECT ea_area_code, geometry FROM %s WHERE ea_area_code IN (%s) AND geometry IS NOT NULL
  ", TBL_EA_FWA, quoted, TBL_EA_FAA, quoted))
  if (nrow(dt) == 0L) return(NULL)
  dt <- unique(dt, by = "ea_area_code")
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}

# fetch_area_sites(): the critical sites inside one area, worst rivers and sea band first (job 35's ea_area_sites).
fetch_area_sites <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  db_query(sprintf("
    SELECT site_id, name, site_group, site_type, band, rofrs_rank
    FROM %s
    WHERE area_id = '%s'
    ORDER BY rofrs_rank DESC, name
  ", TBL_AREA_SITES, id))
}

# fetch_area_neighbourhoods(): one area split by neighbourhood (LSOA), with each one's deprivation score, rank and decile (job 35).
fetch_area_neighbourhoods <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  db_query(sprintf("
    SELECT lsoa, lsoa_name, people, people_rs_high_medium, imd_score, imd_rank, imd_decile
    FROM %s
    WHERE area_id = '%s'
    ORDER BY imd_rank, lsoa
  ", TBL_AREA_NEIGHBOURHOODS, id))
}

# fetch_box_squares(): every 100 m square in a British National Grid box, for counting. Unlike fetch_risk_grid() it never merges or leaves out squares: with more
# than `limit` in the box it reads none and returns NULL, because a histogram of part of an area would mislead.
fetch_box_squares <- function(xmin, ymin, xmax, ymax, limit = 150000L) {
  where <- sprintf("WHERE easting BETWEEN %.0f AND %.0f AND northing BETWEEN %.0f AND %.0f", xmin - 100, xmax, ymin - 100, ymax)
  n <- as.numeric(db_query(sprintf("SELECT COUNT(*) AS n FROM %s %s", TBL_EXPOSURE_GRID, where))$n[1L])
  if (is.na(n) || n > limit) return(NULL)
  db_query(sprintf("SELECT easting, northing, people, imd_decile, haz_rs, risk_score FROM %s %s", TBL_EXPOSURE_GRID, where))
}

# fetch_area_geographies(): who responds to an area: the districts, counties, police forces, constituencies and regions it lies in
#   (and wards), with the people in each. One area for the detail page, or every area (area_id NULL) for the export.
fetch_area_geographies <- function(area_id = NULL) {
  where <- if (is.null(area_id)) "" else sprintf("WHERE area_id = '%s'", gsub("[^A-Za-z0-9_.-]", "", as.character(area_id)))
  db_query(sprintf("
    SELECT kind, area_id, geography, code, name, addresses, people, households, over65, people_rs_high_medium, share_of_area_people
    FROM %s
    %s
    ORDER BY kind, area_id, geography, people DESC
  ", TBL_AREA_GEOGRAPHIES, where))
}

# fetch_area_overlap_pairs(): every pair of areas of one kind that share people (a few thousand rows), for working out the people in a set of
#   areas without counting a shared person twice.
fetch_area_overlap_pairs <- function() {
  db_query(sprintf("SELECT kind, area_a AS area_id_a, area_b AS area_id_b, addresses, people FROM %s", TBL_AREA_OVERLAPS))
}

fetch_area_overlaps <- function(area_id) {
  id <- gsub("[^A-Za-z0-9_.-]", "", as.character(area_id))
  db_query(sprintf("
    SELECT o.kind, o.area_a AS area_id_a, o.area_b AS area_id_b, o.addresses, o.people,
           a.area_name AS name_a, b.area_name AS name_b
    FROM %s o
    LEFT JOIN %s a ON a.kind = o.kind AND a.area_id = o.area_a
    LEFT JOIN %s b ON b.kind = o.kind AND b.area_id = o.area_b
    WHERE o.area_a = '%s' OR o.area_b = '%s'
    ORDER BY o.people DESC
  ", TBL_AREA_OVERLAPS, TBL_AREA_EXPOSURE, TBL_AREA_EXPOSURE, id, id))
}


# fetch_area_coverage(): three rows (all, flood_warning, flood_alert): distinct people covered, and the
#   People in a High or Medium band that no area of the kind covers.
# fetch_constituency_exposure(): per constituency, people, people at risk, and how many a warning area and
#   an alert area cover. The code is the NSUL parliamentary constituency code; names come from the constituencies table.

fetch_area_coverage <- function() {
  db_query(sprintf("
    SELECT kind, addresses, people, households, people_rs_high_medium,
           people_not_in_area, people_high_medium_not_in_area
    FROM %s
  ", TBL_AREA_COVERAGE))
}

fetch_constituency_exposure <- function() {
  # SELECT e.* so a table built before the critical site columns were added still reads; ensure_const_columns() fills the gaps.
  ensure_const_columns(db_query(sprintf("
    SELECT e.*, c.name AS constituency_name
    FROM %s e
    LEFT JOIN %s c ON c.constituency_id = e.constituency_code
  ", TBL_CONST_EXPOSURE, TBL_CONSTITUENCIES)))
}

# fetch_constituency_sites(): the critical sites inside one England constituency, worst rivers and sea band first (job 35's constituency_sites).
fetch_constituency_sites <- function(constituency_code) {
  id <- gsub("[^A-Za-z0-9]", "", as.character(constituency_code))
  db_query(sprintf("
    SELECT site_id, name, site_group, site_type, band, rofrs_rank
    FROM %s
    WHERE constituency_code = '%s'
    ORDER BY rofrs_rank DESC, name
  ", TBL_CONST_SITES, id))
}

# fetch_potential_area_list(): the flood warning and flood alert areas under a statement's risk polygons at or above min_rank, one row each, with the
#   highest risk rank any polygon puts over them and the first forecast day that happens. These are POTENTIAL warnings and alerts, not ones in
#   force. The per-constituency counts of the same areas are fetch_potential_areas() above.
fetch_potential_area_list <- function(statement_id, min_rank = 2L) {
  db_query(sprintf("
    SELECT ea_area_code, MAX(ea_area_name) AS ea_area_name, LOWER(MAX(ea_area_type)) AS ea_area_type,
           MAX(CASE risk_level WHEN 'Very Low' THEN 1 WHEN 'Low' THEN 2 WHEN 'Medium' THEN 3 WHEN 'High' THEN 4 ELSE 0 END) AS worst_rank,
           MIN(day_index) AS first_day
    FROM %s
    WHERE statement_id = %d
      AND geometry_source = '%s'
      AND CASE risk_level WHEN 'Very Low' THEN 1 WHEN 'Low' THEN 2 WHEN 'Medium' THEN 3 WHEN 'High' THEN 4 ELSE 0 END >= %d
    GROUP BY ea_area_code
  ", TBL_EA_INTERSECT, as.integer(statement_id), GEOMETRY_SOURCE, as.integer(min_rank)))
}

# fetch_risk_grid(): the 100 m cells inside a longitude and latitude box with a score at or above min_score, highest first, at most
#   `limit` of them. Read from exposure_grid_100m by easting and northing. Only for a map in view: the table holds all of England.

# step is the cell size to read at, in metres. At more than 100 the cells are grouped into larger squares: people and critical sites add up,
# the worst band and the highest score win, and the most deprived decile is kept. fetch_risk_grid_count() says how many 100 m cells a box holds,
# so the caller can choose a step that keeps the map light.
fetch_risk_grid <- function(west, south, east, north, min_score = 10, limit = GRID_CELL_LIMIT, step = 100) {
  b <- bbox_to_bng(west, south, east, north)
  step <- as.integer(step)
  if (step <= 100L) {
    return(db_query(sprintf("
      SELECT easting, northing, people, imd_decile, haz_rs, critical_sites, pop_pct, risk_score
      FROM %s
      WHERE easting BETWEEN %.0f AND %.0f
        AND northing BETWEEN %.0f AND %.0f
        AND risk_score >= %.2f
      ORDER BY risk_score DESC
      LIMIT %d
    ", TBL_EXPOSURE_GRID, b$xmin, b$xmax, b$ymin, b$ymax, as.numeric(min_score), as.integer(limit))))
  }
  db_query(sprintf("
    SELECT CAST(FLOOR(easting / %d) * %d AS BIGINT) AS easting, CAST(FLOOR(northing / %d) * %d AS BIGINT) AS northing,
           SUM(people) AS people, MIN(NULLIF(imd_decile, 0)) AS imd_decile, MAX(haz_rs) AS haz_rs,
           SUM(critical_sites) AS critical_sites, MAX(pop_pct) AS pop_pct, MAX(risk_score) AS risk_score
    FROM %s
    WHERE easting BETWEEN %.0f AND %.0f
      AND northing BETWEEN %.0f AND %.0f
    GROUP BY 1, 2
    HAVING MAX(risk_score) >= %.2f
    ORDER BY risk_score DESC
    LIMIT %d
  ", step, step, step, step, TBL_EXPOSURE_GRID, b$xmin, b$xmax, b$ymin, b$ymax, as.numeric(min_score), as.integer(limit)))
}

fetch_risk_grid_count <- function(west, south, east, north) {
  b <- bbox_to_bng(west, south, east, north)
  as.numeric(db_query(sprintf("
    SELECT COUNT(*) AS n FROM %s
    WHERE easting BETWEEN %.0f AND %.0f AND northing BETWEEN %.0f AND %.0f
  ", TBL_EXPOSURE_GRID, b$xmin, b$xmax, b$ymin, b$ymax))$n[1L])
}


# -----------------------------------------------------------------------------
# Hydrometrics (Environment Agency real-time data)
#
# fetch_rt_register(): one row per measure (what is measured, where, on which river), with the real
#   gauge name, FFFS id and WISKI id from ea_rt_measures_mapped where job 16 has built it.
# fetch_rt_readings(): readings for chosen measures, the archive and the live tail as
#   one series (job 23's ea_rt_readings_all), for the last `days` days. Measure URIs are
#   reduced to URL characters before they reach the SQL.
# fetch_rt_boundary(): midnight UTC at the end of the last archived day; readings after
#   it are live and not yet archived (job 10).
# -----------------------------------------------------------------------------

fetch_rt_register <- function() {
  # The register with each measure's real gauge name, FFFS id and WISKI id (job 16) where that has been built.
  # A missing view is not an error: the plain register is used and the generic names stay.
  tryCatch(db_query(sprintf("SELECT * FROM %s", TBL_RT_MAPPED)), error = function(e) {
    if (is.null(missing_table_info(conditionMessage(e)))) stop(e)
    db_query(sprintf("SELECT * FROM %s", TBL_RT_REGISTER))
  })
}

# fetch_rain_gauges(): every rainfall measure (a gauge with only an easting and northing is kept, and one with no position
# is returned so it can be counted), the newest reading it has, and its rainfall over the
# past 1, 12 and 24 hours, in one query. Names, FFFS and WISKI ids come from ea_rt_measures_mapped where job 16 has
# built it, else the plain register is used. A gauge can have two measures (an instantaneous reading and a 15-minute
# total); the app chooses one per gauge, so both are returned here. A sum over no readings is NULL, so "no readings
# in the window" stays different from "0 mm".
# max_mm: a single reading above this (or below zero) is an error, not rain, and is left out of the totals and counted in
# n_bad. 100 mm in one 15-minute reading is beyond any UK record. Keep in step with RAIN_MAX_READING in helpers.R.
rain_gauges_sql <- function(src, mapped, max_mm = 100) sprintf("
  WITH g AS (
    SELECT measure_uri, station_uri, station_reference, station_label, river_name, town, ea_area_name,
           lat, long, easting, northing, grid_reference, unit_name, value_type, period, parameter, %s
    FROM %s
    WHERE parameter = 'rainfall'
  ),
  w AS (
    SELECT r.measure_uri,
           SUM(CASE WHEN r.value BETWEEN 0 AND %s AND r.date_time >= current_timestamp() - INTERVAL 1 HOURS  THEN r.value END) AS mm_1h,
           SUM(CASE WHEN r.value BETWEEN 0 AND %s AND r.date_time >= current_timestamp() - INTERVAL 12 HOURS THEN r.value END) AS mm_12h,
           SUM(CASE WHEN r.value BETWEEN 0 AND %s THEN r.value END) AS mm_24h,
           COUNT(CASE WHEN r.value BETWEEN 0 AND %s THEN 1 END) AS n_24h,
           COUNT(CASE WHEN r.value < 0 OR r.value > %s THEN 1 END) AS n_bad
    FROM %s r JOIN g ON g.measure_uri = r.measure_uri
    WHERE r.reading_date >= date_sub(current_date(), 1)
      AND r.date_time >= current_timestamp() - INTERVAL 24 HOURS
    GROUP BY r.measure_uri
  )
  SELECT g.*, w.mm_1h, w.mm_12h, w.mm_24h, w.n_24h, w.n_bad, l.date_time AS last_time, l.value AS last_value
  FROM g
  LEFT JOIN w ON w.measure_uri = g.measure_uri
  LEFT JOIN %s l ON l.measure_uri = g.measure_uri",
  if (mapped) "gauge_name, fffs_id, wiski_id" else "CAST(NULL AS STRING) AS gauge_name, CAST(NULL AS STRING) AS fffs_id, CAST(NULL AS STRING) AS wiski_id",
  src, max_mm, max_mm, max_mm, max_mm, max_mm, TBL_RT_ALL, TBL_RT_LATEST)

# max_mm comes from the browser, so it is held to a number between 1 and 1000 before it reaches the SQL.
fetch_rain_gauges <- function(max_mm = 100) {
  max_mm <- suppressWarnings(as.numeric(max_mm)[1L])
  if (is.na(max_mm) || !is.finite(max_mm)) max_mm <- 100
  max_mm <- min(max(max_mm, 1), 1000)
  tryCatch(db_query(rain_gauges_sql(TBL_RT_MAPPED, TRUE, max_mm)), error = function(e) {
    info <- missing_table_info(conditionMessage(e))
    if (is.null(info) || !grepl("ea_rt_measures_mapped", info$table, fixed = TRUE)) stop(e)
    db_query(rain_gauges_sql(TBL_RT_REGISTER, FALSE, max_mm))
  })
}

# fetch_rain_period(): one gauge's rain by rain day (09:00 to 09:00 UTC, named by the day it starts) from the start of a period to now.
#   Only readings on the 15-minute grid count and readings outside 0 to `cap` mm are left out, as in the gauge totals. n is how many of the day's 96 readings
#   counted. `period_start` is a date made in R, never typed in the browser.
fetch_rain_period <- function(measure_uri, period_start, cap = 100) {
  u <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uri)[1L])
  cap <- suppressWarnings(as.numeric(cap)[1L])
  cap <- if (is.na(cap) || !is.finite(cap)) 100 else min(max(cap, 1), 1000)
  db_query(sprintf("
    SELECT CAST(date_time - INTERVAL 9 HOURS AS DATE) AS day,
           SUM(CASE WHEN value BETWEEN 0 AND %s THEN value END) AS mm,
           COUNT(CASE WHEN value BETWEEN 0 AND %s THEN 1 END)   AS n
    FROM %s
    WHERE measure_uri = '%s'
      AND date_time >= TIMESTAMP '%s 09:00:00'
      AND minute(date_time) %% 15 = 0 AND second(date_time) = 0
    GROUP BY CAST(date_time - INTERVAL 9 HOURS AS DATE)
    ORDER BY day
  ", cap, cap, TBL_RT_ALL, u, format(as.Date(period_start), "%Y-%m-%d")))
}

# fetch_rain_reference(): the HadUK-Grid reference lines for one gauge and period (job 44), one row per day of the period. wiski_id, start_month and n_months are
#   made safe before they reach the SQL; n_months is one of the lengths the job builds.
fetch_rain_reference <- function(wiski_id, start_month, n_months = 1L) {
  id <- gsub("[^A-Za-z0-9]", "", as.character(wiski_id)[1L])
  m <- as.integer(start_month)[1L]; n <- as.integer(n_months)[1L]
  if (!nzchar(id) || is.na(m) || m < 1L || m > 12L || is.na(n) || !(n %in% c(1L, 3L, 6L, 12L))) return(NULL)
  db_query(sprintf("
    SELECT start_month, n_months, day, mean, p5, p10, p90, p95, lowest, highest, years, normal_years, first_year, last_year
    FROM %s WHERE id = '%s' AND start_month = %d AND n_months = %d ORDER BY day
  ", TBL_RAIN_REFERENCE, id, m, n))
}

fetch_rt_readings <- function(measure_uris, days, sum_uris = character()) {
  clean <- function(x) { x <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(x)); x[nzchar(x)] }
  uris <- clean(measure_uris)
  if (length(uris) == 0L) return(data.table(measure_uri = character(), date_time = as.POSIXct(character(), tz = "UTC"), value = numeric()))
  quoted <- function(x) paste0("'", x, "'", collapse = ", ")
  bucket <- rt_bucket_seconds(days)
  if (bucket <= 900L) {
    # A short window: every reading as it is.
    d <- db_query(sprintf("
      SELECT measure_uri, date_time, value
      FROM %s
      WHERE measure_uri IN (%s)
        AND date_time >= current_timestamp() - INTERVAL %d DAYS
      ORDER BY measure_uri, date_time
    ", TBL_RT_ALL, quoted(uris), as.integer(days)))
  } else {
    # A long window: one point per bucket, so the chart stays quick. Level and flow are averaged;
    # rainfall (depth per reading) is summed so a bucket holds the rain that fell in it.
    sums <- clean(sum_uris)
    value_sql <- if (length(sums)) sprintf("CASE WHEN measure_uri IN (%s) THEN SUM(value) ELSE AVG(value) END", quoted(sums)) else "AVG(value)"
    d <- db_query(sprintf("
      SELECT measure_uri,
             timestamp_seconds(CAST(FLOOR(unix_timestamp(date_time) / %d) * %d AS BIGINT)) AS date_time,
             %s AS value
      FROM %s
      WHERE measure_uri IN (%s)
        AND date_time >= current_timestamp() - INTERVAL %d DAYS
      GROUP BY measure_uri, CAST(FLOOR(unix_timestamp(date_time) / %d) * %d AS BIGINT)
      ORDER BY measure_uri, date_time
    ", bucket, bucket, value_sql, TBL_RT_ALL, quoted(uris), as.integer(days), bucket, bucket))
  }
  d <- as.data.table(d)
  if (nrow(d)) d[, `:=`(date_time = as.POSIXct(date_time, tz = "UTC"), value = as.numeric(value))]
  attr(d, "bucket_seconds") <- bucket
  d
}

# The earliest reading held for these measures, so "All available" can size its window.
fetch_rt_span <- function(measure_uris) {
  uris <- gsub("[^A-Za-z0-9:/._#-]", "", as.character(measure_uris))
  uris <- uris[nzchar(uris)]
  if (length(uris) == 0L) return(NULL)
  d <- db_query(sprintf("SELECT MIN(date_time) AS t FROM %s WHERE measure_uri IN (%s)", TBL_RT_ALL,
                        paste0("'", uris, "'", collapse = ", ")))
  if (nrow(d) == 0L || is.na(d$t[1L])) NULL else as.POSIXct(d$t[1L], tz = "UTC")
}

fetch_rt_boundary <- function() {
  d <- db_query(sprintf("SELECT MAX(reading_date) AS d FROM %s", TBL_RT_BRONZE))
  rt_boundary(if (nrow(d)) d$d[1L] else NULL)
}


# -----------------------------------------------------------------------------
# fetch_situation()
#
# One row per constituency (job 19): worst forecast risk over five days, risk
# by day, escalation flag, warnings and alerts in force, and the MP. The
# table holds the pipeline's latest complete statement only, whichever
# statement the picker shows, so the caller should say so on screen.
# Forecast and warnings stay in separate columns by design; no combined score.
# -----------------------------------------------------------------------------

fetch_situation <- function() {
  db_query(sprintf("
    SELECT
      constituency_id,
      constituency_name,
      mp_matched,
      mp_name,
      mp_party,
      mp_email,
      mp_phone,
      fgs_statement_id,
      fgs_issued_at,
      fgs_worst_rank,
      fgs_worst_level,
      fgs_worst_date,
      fgs_worst_sources,
      fgs_rank_day1, fgs_rank_day2, fgs_rank_day3, fgs_rank_day4, fgs_rank_day5,
      fgs_changed,
      fgs_escalated,
      severe_warnings,
      warnings,
      alerts,
      has_active_warning
    FROM %s
  ", TBL_SITUATION))
}


# -----------------------------------------------------------------------------
# fetch_briefing_drafts()
#
# DRAFT briefings for MPs whose constituency reaches the pipeline's minimum
# risk (job 20). Nothing is sent from here or from the pipeline: the app only
# displays the text so a person can review and send it by their own route.
# Returns the newest batch (highest statement_id) for the active geometry
# source.
# -----------------------------------------------------------------------------

fetch_briefing_drafts <- function(statement_id = NULL) {
  # NULL means the newest batch. A statement id (POC-ONLY look-back) reads that
  # statement's batch: the pipeline keeps older statements' drafts as history.
  sid_sql <- if (is.null(statement_id)) {
    sprintf("(SELECT MAX(statement_id) FROM %s WHERE geometry_source = '%s')", TBL_BRIEFINGS, GEOMETRY_SOURCE)
  } else as.character(as.integer(statement_id))
  db_query(sprintf("
    SELECT
      statement_id,
      constituency_id,
      constituency_name,
      mp_name,
      mp_email,
      worst_rank,
      worst_level,
      worst_date,
      is_escalation,
      has_active_warning,
      subject,
      body,
      status,
      reviewed_by
    FROM %s
    WHERE geometry_source = '%s'
      AND statement_id = %s
    ORDER BY worst_rank DESC, constituency_name
  ", TBL_BRIEFINGS, GEOMETRY_SOURCE, sid_sql))
}


# -----------------------------------------------------------------------------
# fetch_exposure()
#
# Days each constituency sat at each risk rank, by calendar month and flood
# source (job 21; source = 'any' is the worst across sources). Sparse: a
# month with no flagged day has no row, and days_covered is the denominator.
# Counts day 1 of the last statement issued on each date, so each date is
# counted once. Limited to the last n_months calendar months.
# -----------------------------------------------------------------------------

fetch_exposure <- function(n_months = 12L) {
  db_query(sprintf("
    SELECT
      constituency_id,
      constituency_name,
      month,
      source,
      days_medium_or_above,
      days_flagged,
      worst_rank,
      days_covered
    FROM %s
    WHERE month >= date_format(add_months(current_date(), -%d), 'yyyy-MM')
  ", TBL_EXPOSURE, as.integer(n_months) - 1L))
}


# -----------------------------------------------------------------------------
# fetch_constituency_shape()
#
# One constituency's boundary, for the "show on map" jump from the pipeline
# views. The id comes from a browser input, so it is reduced to safe
# characters before it goes into the SQL.
# -----------------------------------------------------------------------------

fetch_constituency_shape <- function(constituency_id) {
  cid <- gsub("[^A-Za-z0-9_]", "", as.character(constituency_id))
  dt <- db_query(sprintf("
    SELECT constituency_id, name AS constituency_name, geometry
    FROM %s
    WHERE constituency_id = '%s'
      AND geometry IS NOT NULL
  ", TBL_CONSTITUENCIES, cid))
  if (nrow(dt) == 0L) return(NULL)
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}


# -----------------------------------------------------------------------------
# fetch_constituency_risk_geometry()
#
# Boundaries of every constituency with a forecast risk in the pipeline's
# latest complete statement (worst of the five days), joined to the situation
# table for the colour and the popup. Only flagged constituencies are
# returned, so the geometry stays small. This follows the situation table,
# not the statement or day pickers.
# -----------------------------------------------------------------------------

fetch_constituency_risk_geometry <- function() {
  dt <- db_query(sprintf("
    SELECT
      s.constituency_id,
      s.constituency_name,
      s.fgs_worst_rank,
      s.fgs_worst_level,
      s.fgs_worst_date,
      s.fgs_worst_sources,
      s.fgs_escalated,
      s.severe_warnings,
      s.warnings,
      s.alerts,
      s.mp_name,
      c.geometry
    FROM %s s
    JOIN %s c
      ON c.constituency_id = s.constituency_id
    WHERE s.fgs_worst_rank >= 1
      AND c.geometry IS NOT NULL
  ", TBL_SITUATION, TBL_CONSTITUENCIES))

  if (nrow(dt) == 0L) {
    return(sf::st_sf(
      constituency_id = character(), constituency_name = character(),
      fgs_worst_rank = integer(), fgs_worst_level = character(),
      fgs_worst_date = character(), fgs_worst_sources = character(),
      fgs_escalated = logical(), severe_warnings = integer(),
      warnings = integer(), alerts = integer(), mp_name = character(),
      geometry = sf::st_sfc(), crs = 4326))
  }
  geom <- geojsonsf::geojson_sfc(dt$geometry)
  dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}


# -----------------------------------------------------------------------------
# fetch_data_signature()
#
# One cheap query that changes whenever the pipeline publishes something new:
# a new or amended statement, or a fresh health check (rebuilt every poll, so
# it also moves when the situation tables are rebuilt). The auto-refresh
# observer compares this string between ticks and reloads only on a change.
# -----------------------------------------------------------------------------

fetch_data_signature <- function() {
  dt <- db_query(sprintf("
    SELECT
      (SELECT COALESCE(CAST(MAX(issued_at)        AS STRING), '') FROM %s) AS newest_statement,
      (SELECT COUNT(*)                                            FROM %s) AS n_statements,
      (SELECT COALESCE(CAST(MAX(last_modified_at) AS STRING), '') FROM %s) AS last_modified,
      (SELECT COALESCE(CAST(MAX(checked_at)       AS STRING), '') FROM %s) AS health_checked
  ", TBL_STATEMENTS, TBL_STATEMENTS, TBL_STATEMENTS, TBL_HEALTH))
  if (nrow(dt) == 0L) return(NA_character_)
  paste(unlist(dt[1L]), collapse = "|")
}


# -----------------------------------------------------------------------------
# fetch_constituency_intersections()
#
# One statement's constituency intersection rows, all five days. They give the
# Constituency situation tab its flood source filter and its impact and likelihood
# columns (see situation_detail() in helpers.R), for the latest statement and for
# past ones. The look-back below also rebuilds past statements from them. This is a
# live feature, not POC-only.
# -----------------------------------------------------------------------------

fetch_constituency_intersections <- function(statement_id) {
  db_query(sprintf("
    SELECT constituency_id, constituency_name, forecast_date, day_index, source, risk_level,
           risk_x, risk_y, impact_label, likelihood_label, intersection_pct
    FROM %s
    WHERE statement_id    = %d
      AND geometry_source = '%s'
  ", TBL_CONST_INTERSECT, as.integer(statement_id), GEOMETRY_SOURCE))
}


# -----------------------------------------------------------------------------
# POC-ONLY: statement look-back (remove when the app goes live)
#
# The live constituency_flood_situation table holds only the latest statement.
# To look back at an earlier one, the situation is rebuilt here from the
# intersection rows the pipeline keeps for every statement
# (fgs_constituency_intersections), using aggregate_situation() in helpers.R.
# Warnings and alerts in force are not kept historically, so they come back NA.
# MP details are today's. Switched off by FGS_POC_FEATURES=0.
# -----------------------------------------------------------------------------

fetch_all_constituencies <- function() {  # POC-ONLY
  db_query(sprintf("SELECT constituency_id, name AS constituency_name FROM %s", TBL_CONSTITUENCIES))
}

fetch_mp_lookup <- function() {  # POC-ONLY
  db_query(sprintf("
    SELECT constituency_name, name AS mp_name, party AS mp_party, email AS mp_email, phone AS mp_phone
    FROM %s
  ", TBL_MP_CONTACTS))
}

fetch_situation_for_statement <- function(statement_id, issued_at = NA) {  # POC-ONLY
  # The changes table comes from pipeline notebook 18 and may not exist yet. The
  # look-back must degrade (escalation unknown), not fail with it.
  changes <- tryCatch(fetch_changes(statement_id), error = function(e) NULL)
  aggregate_situation(
    inter = fetch_constituency_intersections(statement_id),
    changes = changes, changes_available = !is.null(changes),
    mp = fetch_mp_lookup(),
    all_const = fetch_all_constituencies(),
    statement_id = statement_id, issued_at = issued_at, min_pct = CONTACT_MIN_PCT)
}


# -----------------------------------------------------------------------------
# fetch_data_sources(): one row per source the jobs have recorded (source_key, label, table_name, built_at, source_detail, refresh_days, row_count, job).
#   The "data as of" notes and the Data health page read it. NULL when the table does not exist yet (nothing has been recorded): the caller carries on.
# fetch_table_counts(): the rows in each table the Data health page reports on (table, rows), NA for one that is missing or unreadable.
# fetch_nafra_gaps(): the warning and alert areas with no NaFRA2 band polygons (area_id, name, kind), after job 39.
# -----------------------------------------------------------------------------

fetch_data_sources <- function() {
  db_query(sprintf("SELECT source_key, label, table_name, built_at, source_detail, refresh_days, row_count, job FROM %s", TBL_DATA_SOURCES))
}

# What each statement said about one constituency: one row per statement, forecast date and source, with the risk level, for statements issued from `from` less
# six days to `to`. issued_at stays text, as the other statement reads give it. Intersections under CONTACT_MIN_PCT of the constituency are ignored, as elsewhere.
fetch_constituency_forecast_history <- function(constituency_id, from, to) {
  cid <- gsub("[^A-Za-z0-9_]", "", as.character(constituency_id))
  f <- format(as.Date(from) - 6L); t <- format(as.Date(to) + 1L)
  db_query(sprintf("
    SELECT s.statement_id, s.issued_at, i.forecast_date, i.day_index, i.risk_level
    FROM %s s
    JOIN %s i ON i.statement_id = s.statement_id
    WHERE i.constituency_id = '%s' AND i.geometry_source = '%s'
      AND (i.intersection_pct IS NULL OR i.intersection_pct >= %s)
      AND s.issued_at >= '%s' AND s.issued_at < '%s'
    ORDER BY s.issued_at, i.forecast_date
  ", TBL_STATEMENTS, TBL_CONST_INTERSECT, cid, GEOMETRY_SOURCE, format(CONTACT_MIN_PCT), f, t))
}

# The Met Office named storms with an impact window (job 40). Storms named but with no impact dates, and rows that could not be read, are left out.
# Every statement held, newest first, for the day picker: the highest risk over any target area in England (4 High to 1 Very low, NA when it reached none), and how
# many risk areas it drew anywhere, Wales included.
fetch_statement_days <- function(n = 1000L) {
  db_query(sprintf("
    SELECT s.statement_id, s.issued_at, s.headline, e.worst, COALESCE(p.areas, 0) AS areas
    FROM %s s
    LEFT JOIN (SELECT statement_id, MAX(CASE LOWER(risk_level) WHEN 'high' THEN 4 WHEN 'medium' THEN 3 WHEN 'low' THEN 2 ELSE 1 END) AS worst FROM %s
               WHERE geometry_source = '%s' AND (intersection_pct IS NULL OR intersection_pct >= %s) GROUP BY statement_id) e
      ON e.statement_id = s.statement_id
    LEFT JOIN (SELECT statement_id, COUNT(*) AS areas FROM %s GROUP BY statement_id) p
      ON p.statement_id = s.statement_id
    ORDER BY s.issued_at DESC
    LIMIT %d
  ", TBL_STATEMENTS, TBL_EA_INTERSECT, GEOMETRY_SOURCE, format(TARGET_AREA_MIN_PCT), TBL_RISK_POLYGONS, as.integer(n)))
}
# The alerts and warnings in force at any time on one day.
fetch_in_force_on <- function(day) { t <- as.POSIXct(format(as.Date(day)), tz = "UTC"); fetch_issued_between(t, t + 86400) }

fetch_named_events <- function() {
  db_query(sprintf("SELECT season, name, named_date, impact_start, impact_end FROM %s WHERE status = 'impact' AND impact_start IS NOT NULL ORDER BY impact_start DESC", TBL_NAMED_EVENTS))
}

# Every alert or warning that was in force at any time between two instants: started before `to` and not ended before `from`. The area's name comes from the area tables.
fetch_issued_between <- function(from, to) {
  f <- format(as_utc(from), "%Y-%m-%d %H:%M:%S", tz = "UTC"); t <- format(as_utc(to), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  db_query(sprintf("
    SELECT e.episode_id, e.ea_area_code, n.ea_area_name, LOWER(e.area_type) AS ea_area_type, e.start_time, e.end_time, e.peak_level, e.had_severe, e.stale_open
    FROM %s e
    LEFT JOIN (SELECT ea_area_code, ea_area_name FROM %s UNION ALL SELECT ea_area_code, ea_area_name FROM %s) n ON n.ea_area_code = e.ea_area_code
    WHERE LOWER(e.area_type) IN ('flood_alert', 'flood_warning')
      AND e.start_time < TIMESTAMP '%s' AND (e.end_time IS NULL OR e.end_time >= TIMESTAMP '%s')
    ORDER BY e.start_time
  ", TBL_WARNING_EPISODES, TBL_EA_FWA, TBL_EA_FAA, t, f))
}

# The recent runs of the long jobs, newest first (run_id, job, label, started_at, finished_at, status, duration_seconds, row_count, note). NULL-safe: the caller handles an absent table.
fetch_job_runs <- function(n = 60L) {
  db_query(sprintf("SELECT run_id, job, label, started_at, finished_at, status, duration_seconds, row_count, note FROM %s ORDER BY started_at DESC LIMIT %d", TBL_JOB_RUNS, as.integer(n)))
}

# The Local Resilience Forums (job 41): each flood area with the forums it overlaps and the share of the area in each, and each forum's boundary as sf.
# fetch_sites_in_areas(): the critical sites inside the given target areas, with their position (job 35's ea_area_sites). A site in two areas has a row for each.
fetch_sites_in_areas <- function(area_codes) {
  ids <- unique(gsub("[^A-Za-z0-9_.-]", "", as.character(area_codes))); ids <- ids[nzchar(ids)]
  none <- data.table(area_id = character(), site_id = character(), name = character(), site_group = character(), site_type = character(), band = character(),
                     rofrs_rank = integer(), easting = numeric(), northing = numeric())
  if (length(ids) == 0L) return(none)
  rbindlist(lapply(split(ids, ceiling(seq_along(ids) / 500)), function(ch)
    db_query(sprintf("SELECT area_id, site_id, name, site_group, site_type, band, rofrs_rank, easting, northing FROM %s WHERE area_id IN (%s)",
                     TBL_AREA_SITES, paste0("'", ch, "'", collapse = ",")))), fill = TRUE)
}
fetch_ctyua_links <- function() db_query(sprintf("SELECT ea_area_code, ctyua_id, ctyua_name, intersection_pct FROM %s", TBL_EA_CTYUA_LOOKUP))
fetch_ctyua_shapes <- function() {
  dt <- db_query(sprintf("SELECT ctyua_id, name, geometry FROM %s WHERE geometry IS NOT NULL", TBL_CTYUA))
  if (nrow(dt) == 0L) return(NULL)
  geom <- geojsonsf::geojson_sfc(dt$geometry); dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}
# fetch_coverage_bands(): job 35's coverage rows with every column it holds (kinds all, flood_warning, flood_alert and any), so the people in each rivers and sea
# band that no area covers can be read. A table built before the band columns were added returns without them; coverage_band_table() says so.
fetch_coverage_bands <- function() db_query(sprintf("SELECT * FROM %s", TBL_AREA_COVERAGE))
fetch_lrf_links <- function() db_query(sprintf("SELECT ea_area_code, lrf_id, lrf_name, intersection_pct FROM %s", TBL_EA_LRF_LOOKUP))
fetch_lrf_shapes <- function() {
  dt <- db_query(sprintf("SELECT lrf_id, name, geometry FROM %s WHERE geometry IS NOT NULL", TBL_LRF))
  if (nrow(dt) == 0L) return(NULL)
  geom <- geojsonsf::geojson_sfc(dt$geometry); dt[, geometry := NULL]
  sf::st_sf(dt, geometry = geom, crs = 4326)
}

HEALTH_COUNT_TABLES <- function() c(
  `Flood warning areas` = TBL_EA_FWA, `Flood alert areas` = TBL_EA_FAA, `Warnings in force now` = TBL_FLOOD_WARN_CURRENT,
  `Constituencies` = TBL_CONSTITUENCIES, `MPs` = TBL_MP_CONTACTS, `NaFRA2 area and band rows` = TBL_AREA_NAFRA,
  `Area exposure rows` = TBL_AREA_EXPOSURE, `Critical sites in areas` = TBL_AREA_SITES)

fetch_table_counts <- function() {
  tb <- HEALTH_COUNT_TABLES()
  n <- vapply(tb, function(t) tryCatch(as.numeric(db_query(sprintf("SELECT COUNT(*) AS n FROM %s", t))$n[1L]), error = function(e) NA_real_), numeric(1))
  data.table(label = names(tb), table_name = unname(tb), rows = unname(n))
}

fetch_nafra_gaps <- function() {
  db_query(sprintf("
    SELECT a.ea_area_code AS area_id, a.ea_area_name AS name, a.kind
    FROM (
      SELECT ea_area_code, ea_area_name, 'Flood warning' AS kind FROM %s
      UNION ALL
      SELECT ea_area_code, ea_area_name, 'Flood alert' AS kind FROM %s
    ) a
    LEFT ANTI JOIN (SELECT DISTINCT area_id FROM %s) b ON b.area_id = a.ea_area_code
    ORDER BY a.kind, a.ea_area_name
  ", TBL_EA_FWA, TBL_EA_FAA, TBL_AREA_NAFRA))
}


# -----------------------------------------------------------------------------
# My watchlist
#
# fetch_site_areas(): the target areas each watched site lies in (site_id, area_id, name, site_type, band, rofrs_rank), from job 35's ea_area_sites. Restricted.
# fetch_recent_withdrawals(): the target areas among those given whose warning or alert ended in the last `hours` hours (ea_area_code, ended_at), from the
#   warning episodes (job 25). An area still in force has no ended episode, so the caller only reads this for areas not in force.
# The ids come from the browser. They are cut to a safe set of characters and quoted, and there are never more than 200.
# -----------------------------------------------------------------------------

watch_sql_ids <- function(ids) {
  ids <- unique(substr(gsub("[^A-Za-z0-9_.:|/#() -]", "", as.character(ids)), 1L, 100L))
  ids <- utils::head(ids[nzchar(ids)], 200L)
  if (length(ids) == 0L) "''" else paste0("'", ids, "'", collapse = ", ")
}

fetch_site_areas <- function(site_ids) {
  db_query(sprintf("SELECT site_id, area_id, name, site_type, band, rofrs_rank FROM %s WHERE site_id IN (%s)", TBL_AREA_SITES, watch_sql_ids(site_ids)))
}

fetch_recent_withdrawals <- function(area_ids, hours = 24L) {
  db_query(sprintf("
    SELECT ea_area_code, MAX(end_time) AS ended_at
    FROM %s
    WHERE end_time IS NOT NULL AND end_time >= current_timestamp() - INTERVAL %d HOURS AND ea_area_code IN (%s)
    GROUP BY ea_area_code
  ", TBL_WARNING_EPISODES, as.integer(hours), watch_sql_ids(area_ids)))
}


# -----------------------------------------------------------------------------
# Explore: warnings and messages
#
# fetch_message_log(): each change the live log (job 11) recorded between two days, without its wording, with the level and change before it for the same area.
# fetch_message_file(): the messages before the log began (job 25's history file): a time and a level only.
# fetch_message_span(): when the log starts and the file ends, so the page can say what is not held.
# fetch_message_text(): the wording of up to 500 messages, each with the wording before it. fetch_message_search(): the messages whose wording holds these words.
# fetch_forecast_notice(): when a statement first showed Low risk or higher over the area of each alert or warning (job 26).
# The ids and the words come from the browser. They are cut to a safe set of characters and quoted.
# -----------------------------------------------------------------------------
sql_day <- function(d) format(as.Date(d), "%Y-%m-%d")

fetch_message_log <- function(from, to) {
  db_query(sprintf("
    SELECT log_id, ea_area_code, description, change_type, severity_level, prev_level, prev_type, event_time FROM (
      SELECT log_id, flood_area_id AS ea_area_code, description, UPPER(change_type) AS change_type, severity_level,
             LAG(severity_level) OVER (PARTITION BY flood_area_id ORDER BY ingested_at) AS prev_level,
             UPPER(LAG(change_type) OVER (PARTITION BY flood_area_id ORDER BY ingested_at)) AS prev_type,
             CASE WHEN UPPER(change_type) = 'CLOSED' THEN TRY_CAST(ingested_at AS TIMESTAMP)
                  WHEN UPPER(change_type) = 'MESSAGE_CHANGE' THEN COALESCE(TRY_CAST(time_message_changed AS TIMESTAMP), TRY_CAST(ingested_at AS TIMESTAMP))
                  ELSE COALESCE(TRY_CAST(time_severity_changed AS TIMESTAMP), TRY_CAST(ingested_at AS TIMESTAMP)) END AS event_time
      FROM %s
    ) WHERE event_time >= TIMESTAMP '%s 00:00:00' AND event_time < TIMESTAMP '%s 00:00:00' + INTERVAL 1 DAY
    ORDER BY event_time DESC
  ", TBL_FLOOD_WARN_LOG, sql_day(from), sql_day(to)))
}

fetch_message_file <- function(from, to) {
  db_query(sprintf("
    SELECT ea_area_code, event_time, level, prev_level FROM (
      SELECT ea_area_code, `time` AS event_time, level, LAG(level) OVER (PARTITION BY ea_area_code ORDER BY `time`) AS prev_level FROM %s
    ) WHERE event_time >= TIMESTAMP '%s 00:00:00' AND event_time < TIMESTAMP '%s 00:00:00' + INTERVAL 1 DAY
  ", TBL_WARNING_MESSAGES, sql_day(from), sql_day(to)))
}

fetch_message_span <- function() {
  db_query(sprintf("SELECT (SELECT MIN(ingested_at) FROM %s) AS log_start, (SELECT MAX(`time`) FROM %s) AS file_end", TBL_FLOOD_WARN_LOG, TBL_WARNING_MESSAGES))
}

fetch_message_text <- function(ids) {
  ids <- unique(gsub("[^A-Za-z0-9-]", "", as.character(ids))); ids <- utils::head(ids[nzchar(ids)], 500L)
  if (length(ids) == 0L) return(data.table(log_id = character(), message = character(), prev_message = character()))
  q <- paste0("'", ids, "'", collapse = ", ")
  db_query(sprintf("
    SELECT log_id, message, prev_message FROM (
      SELECT log_id, message, LAG(message) OVER (PARTITION BY flood_area_id ORDER BY ingested_at) AS prev_message
      FROM %s WHERE flood_area_id IN (SELECT flood_area_id FROM %s WHERE log_id IN (%s))
    ) WHERE log_id IN (%s)
  ", TBL_FLOOD_WARN_LOG, TBL_FLOOD_WARN_LOG, q, q))
}

message_words <- function(x) substr(trimws(gsub("\\s+", " ", gsub("[^a-z0-9 ,.'-]", " ", tolower(as.character(x))))), 1L, 80L)
fetch_message_search <- function(words, from) {
  w <- message_words(words)
  if (nchar(w) < 3L) return(data.table(log_id = character()))
  db_query(sprintf("SELECT log_id FROM %s WHERE ingested_at >= TIMESTAMP '%s 00:00:00' AND LOWER(message) LIKE '%%%s%%'", TBL_FLOOD_WARN_LOG, sql_day(from), gsub("'", "''", w, fixed = TRUE)))
}

fetch_forecast_notice <- function(from, to) {
  db_query(sprintf("SELECT episode_id, issue_date, first_cover_ge2 AS first_cover FROM %s WHERE issue_date BETWEEN DATE '%s' AND DATE '%s'", TBL_WARNING_FGS, sql_day(from), sql_day(to)))
}

# -----------------------------------------------------------------------------
# Explore: issued and forecast (jobs 11, 25 and 26; newlook_issued.R)
#
# fetch_issued_counts(): how many alerts and warnings were issued on each day, by level (1 severe, 2 warning, 3 alert), source letter (the sixth character of the area code), the
#   highest risk a forecast showed over the area for that day (0 none), from any forecast and from those of earlier days, whether job 26 has worked it out and whether the
#   area still exists. Every day in one read: the storms are compared from it.
# fetch_issued_rows(): the same for each alert or warning between two days, newest first, at most NL_F_ROWS.
# fetch_forecast_days(): the days a statement was issued whose overlaps are complete. A day no statement covers has no forecast, which is not the same as no risk.
# -----------------------------------------------------------------------------
NL_F_ROWS <- 5000L
issued_from <- function() sprintf("
      SELECT e.episode_id, e.ea_area_code, e.start_time, COALESCE(c.issue_date, to_date(e.start_time)) AS day,
             CASE WHEN e.had_severe OR e.peak_level = 'severe_flood_warning' THEN 1 WHEN e.peak_level = 'flood_warning' OR (e.peak_level IS NULL AND LOWER(e.area_type) = 'flood_warning') THEN 2 ELSE 3 END AS level,
             SUBSTR(e.ea_area_code, 6, 1) AS src, COALESCE(c.issue_day_rank, 0) AS rank_any, COALESCE(c.rank_before, 0) AS rank_before,
             CASE WHEN c.episode_id IS NULL THEN 0 ELSE 1 END AS worked, CASE WHEN n.ea_area_code IS NULL THEN 0 ELSE 1 END AS current, n.ea_area_name, c.first_cover_ge2 AS first_cover
      FROM %s e
      LEFT JOIN %s c ON c.episode_id = e.episode_id
      LEFT JOIN (SELECT ea_area_code, MAX(ea_area_name) AS ea_area_name FROM (SELECT ea_area_code, ea_area_name FROM %s UNION ALL SELECT ea_area_code, ea_area_name FROM %s) GROUP BY ea_area_code) n ON n.ea_area_code = e.ea_area_code
      WHERE LOWER(e.area_type) IN ('flood_alert', 'flood_warning') AND e.start_time IS NOT NULL", TBL_WARNING_EPISODES, TBL_WARNING_FGS, TBL_EA_FWA, TBL_EA_FAA)
fetch_issued_counts <- function() db_query(sprintf("
    SELECT day, level, src, rank_any, rank_before, worked, current, COUNT(*) AS n FROM (%s) GROUP BY day, level, src, rank_any, rank_before, worked, current
  ", issued_from()))
fetch_issued_rows <- function(from, to) db_query(sprintf("
    SELECT * FROM (%s) WHERE day BETWEEN DATE '%s' AND DATE '%s' ORDER BY start_time DESC LIMIT %d
  ", issued_from(), sql_day(from), sql_day(to), NL_F_ROWS))
# fetch_season_counts(): for the season report (newlook_report.R). How many alerts and warnings each target area had on each day of the whole record, by level.
fetch_season_counts <- function() db_query(sprintf("
    SELECT day, ea_area_code AS code, level, src, worked, current, ea_area_name, first_cover, COUNT(*) AS n FROM (%s) GROUP BY day, ea_area_code, level, src, worked, current, ea_area_name, first_cover
  ", issued_from()))
fetch_forecast_days <- function() db_query(sprintf("
    SELECT DISTINCT to_date(s.issued_at) AS day
    FROM %s l JOIN %s s ON s.statement_id = l.statement_id AND COALESCE(s.last_modified_at, '') = COALESCE(l.last_modified_at, '')
    WHERE COALESCE(l.geometry_source, 'risk_areas') = '%s' AND s.issued_at IS NOT NULL
  ", TBL_INTERSECT_LOG, TBL_STATEMENTS, GEOMETRY_SOURCE))

# -----------------------------------------------------------------------------
# Explore: critical sites (job 35; restricted)
#
# fetch_critical_sites(): the sites inside these target areas, or inside any when `area_codes` is NULL: a row for each site and each target area it is in, these or not,
#   with its position and constituency.
# fetch_sites_no_warning(): the sites in the High or Medium rivers and sea band that lie in no flood warning area, once each, with the alert areas they are in.
# -----------------------------------------------------------------------------
fetch_critical_sites <- function(area_codes = NULL) {
  one <- function(where) db_query(sprintf("
    SELECT a.area_id, a.kind, a.site_id, a.name, a.site_group, a.site_type, a.band, a.rofrs_rank, a.easting, a.northing, c.constituency_code
    FROM %s a
    LEFT JOIN (SELECT site_id, MIN(constituency_code) AS constituency_code FROM %s GROUP BY site_id) c ON c.site_id = a.site_id
    %s", TBL_AREA_SITES, TBL_CONST_SITES, where))
  if (is.null(area_codes)) return(one(""))
  ids <- unique(gsub("[^A-Za-z0-9_.-]", "", as.character(area_codes))); ids <- ids[nzchar(ids)]
  if (length(ids) == 0L) return(data.table(area_id = character(), kind = character(), site_id = character(), name = character(), site_group = character(), site_type = character(), band = character(),
                                           rofrs_rank = integer(), easting = numeric(), northing = numeric(), constituency_code = character()))
  unique(rbindlist(lapply(split(ids, ceiling(seq_along(ids) / 1000)), function(ch) one(sprintf("WHERE a.site_id IN (SELECT site_id FROM %s WHERE area_id IN (%s))", TBL_AREA_SITES, paste0("'", ch, "'", collapse = ",")))), fill = TRUE))
}

fetch_sites_no_warning <- function() {
  db_query(sprintf("
    SELECT c.site_id, MIN(c.name) AS name, MIN(c.site_group) AS site_group, MIN(c.site_type) AS site_type, MIN(c.band) AS band, MAX(c.rofrs_rank) AS rofrs_rank,
           MIN(c.easting) AS easting, MIN(c.northing) AS northing, MIN(c.constituency_code) AS constituency_code, MIN(a.areas) AS areas
    FROM %s c
    LEFT JOIN (SELECT site_id, ARRAY_JOIN(COLLECT_SET(area_id), '|') AS areas, MAX(CASE WHEN kind = 'flood_warning' THEN 1 ELSE 0 END) AS warned FROM %s GROUP BY site_id) a ON a.site_id = c.site_id
    WHERE c.rofrs_rank >= 3 AND COALESCE(a.warned, 0) = 0
    GROUP BY c.site_id
  ", TBL_CONST_SITES, TBL_AREA_SITES))
}


# =============================================================================
# QUERY CACHE
#
# Results are shared by every session in the R process and reused for
# CACHE_TTL_SECONDS. The data changes at most every poll (30 to 60 minutes)
# and an issued statement is immutable until amended, so switching between
# statements, days and filters should not go back to the warehouse each time.
# The whole cache is cleared when the auto-refresh signature changes or
# someone presses Refresh, so an amended statement is picked up promptly.
#
# data.tables are copied on the way out, so a caller that modifies one by
# reference cannot corrupt the cached copy. Errors are never cached.
# =============================================================================

.fgs_cache     <- new.env(parent = emptyenv())
.fgs_neg_cache <- new.env(parent = emptyenv())
CACHE_MAX_ENTRIES <- 200L
NEG_CACHE_SECONDS <- 300     # how long a "table does not exist" answer is remembered

cache_clear <- function() {
  timing_write("cache_clear", "cache_clear")
  rm(list = ls(.fgs_cache,     all.names = TRUE), envir = .fgs_cache)
  rm(list = ls(.fgs_neg_cache, all.names = TRUE), envir = .fgs_neg_cache)
  invisible(NULL)
}

# The name an entry is stored under: the query and its arguments. R refuses a name over 10,000 bytes, which about 1,000 target area codes exceed, so a
# long one is replaced by the query's name, its length and a hash of the whole (rlang comes with shiny).
CACHE_KEY_MAX_BYTES <- 1000L
cache_key <- function(name, args) {
  key <- paste(c(name, args), collapse = "|")
  bytes <- nchar(key, type = "bytes")
  if (bytes <= CACHE_KEY_MAX_BYTES) key else sprintf("%s|long:%d:%s", name, bytes, rlang::hash(key))
}

# A missing table stays missing until someone runs a pipeline notebook, so asking
# again on every statement switch only costs a round trip and fills the console.
# That one kind of error is remembered for NEG_CACHE_SECONDS, and forgotten on
# Refresh or when the pipeline publishes. Network errors are never remembered:
# they are usually brief and the next attempt should try again.
with_cache <- function(fn, name, ttl = CACHE_TTL_SECONDS, group = NULL) {
  force(fn); force(name); force(ttl); force(group)
  function(...) {
    args <- vapply(list(...), function(a) paste(format(a), collapse = ","), character(1))
    key  <- cache_key(name, args)
    now  <- Sys.time()

    bad <- .fgs_neg_cache[[key]]
    if (!is.null(bad) && as.numeric(difftime(now, bad$at, units = "secs")) < NEG_CACHE_SECONDS) {
      timing_cache("missing_table")
      stop(bad$msg, call. = FALSE)
    }

    if (ttl > 0) {
      hit <- .fgs_cache[[key]]
      if (!is.null(hit) && as.numeric(difftime(now, hit$at, units = "secs")) < ttl) {
        timing_cache("hit")
        return(if (is.data.table(hit$value)) copy(hit$value) else hit$value)
      }
    }

    if (ttl > 0) timing_cache("miss")
    t0 <- Sys.time()
    value <- tryCatch(fn(...), error = function(e) {
      if (!is.null(missing_table_info(conditionMessage(e)))) {
        assign(key, list(at = Sys.time(), msg = conditionMessage(e)), envir = .fgs_neg_cache)
      }
      stop(e)
    })
    took <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    # A slow query otherwise looks like a hung map. Say so in the R console.
    if (took > 5) message(sprintf("[%s] %s took %.0f s", format(Sys.time(), "%H:%M:%S"), name, took))
    if (ttl <= 0) return(value)

    keys <- ls(.fgs_cache, all.names = TRUE)
    if (length(keys) >= CACHE_MAX_ENTRIES) {
      ages <- vapply(keys, function(k) as.numeric(.fgs_cache[[k]]$at), numeric(1))
      rm(list = keys[which.min(ages)], envir = .fgs_cache)
    }
    # A group (for example the map geometry) has its own, smaller rolling cap:
    # drop the oldest of that group until there is room for this entry.
    if (!is.null(group)) {
      repeat {
        gk <- Filter(function(k) identical(.fgs_cache[[k]]$group, group) && !identical(k, key),
                     ls(.fgs_cache, all.names = TRUE))
        if (length(gk) < GEOMETRY_CACHE_ENTRIES) break
        gages <- vapply(gk, function(k) as.numeric(.fgs_cache[[k]]$at), numeric(1))
        rm(list = gk[which.min(gages)], envir = .fgs_cache)
      }
    }
    assign(key, list(at = now, value = value, group = group), envir = .fgs_cache)
    if (is.data.table(value)) copy(value) else value
  }
}

# The data signature the cache was built on. A session that starts compares it with the warehouse's own, so a cached result is never older than the data,
# however long the lifetime. The auto-refresh check only runs while a session is open, so without this a quiet spell would leave stale results to be served.
.fgs_cache_sig <- new.env(parent = emptyenv())

cache_set_signature <- function(sig) { if (!is.null(sig) && !is.na(sig)) assign("sig", sig, envir = .fgs_cache_sig); invisible(sig) }

# TRUE when the cache was cleared because the data had moved on. A failed or missing signature leaves the cache as it is.
cache_validate <- function() {
  sig <- tryCatch(fetch_data_signature(), error = function(e) NA_character_)
  if (length(sig) != 1L || is.na(sig)) return(FALSE)
  old <- if (exists("sig", envir = .fgs_cache_sig, inherits = FALSE)) get("sig", envir = .fgs_cache_sig) else NULL
  cache_set_signature(sig)
  if (!is.null(old) && !identical(old, sig)) { cache_clear(); return(TRUE) }
  FALSE
}

# Read the Overview's queries for the newest statement, day 1, so the first visitor finds them cached. Every step is guarded: a table that is missing or a
# warehouse that is slow must not stop the app. Returns the number of queries that succeeded.
warm_cache <- function() {
  ok <- 0L
  step <- function(expr) { r <- tryCatch({ force(expr); TRUE }, error = function(e) FALSE); if (r) ok <<- ok + 1L; r }
  cache_set_signature(tryCatch(fetch_data_signature(), error = function(e) NA_character_))
  st <- tryCatch(as.data.table(fetch_recent_statements(1L)), error = function(e) NULL)
  step(fetch_situation())
  step(fetch_warnings_in_force())
  if (!is.null(st) && nrow(st) > 0L) {
    id <- as.integer(st$statement_id[1L])
    step(fetch_risk_polygons(id, 1L))
    step(fetch_ea_areas_for_statement(id, 1L))
    step(fetch_constituencies_for_statement(id, 1L))
    step(fetch_summary_counts(id, 1L))
    step(fetch_constituency_geometry(id, 1L))
  }
  ok
}

# Statement-scoped queries and reference lookups. Not cached: the statement
# list, the health table and the signature, which must always be fresh.
fetch_risk_polygons                <- with_cache(fetch_risk_polygons,                "risk_polygons", group = "geometry")
fetch_ea_areas_for_statement       <- with_cache(fetch_ea_areas_for_statement,       "ea_areas")
fetch_summary_counts               <- with_cache(fetch_summary_counts,               "summary_counts")
fetch_ea_geometry                  <- with_cache(fetch_ea_geometry,                  "ea_geometry", group = "geometry")
fetch_constituency_intersections   <- with_cache(fetch_constituency_intersections,   "const_intersections")
fetch_constituency_geometry        <- with_cache(fetch_constituency_geometry,        "const_geometry", group = "geometry")
fetch_constituencies_for_statement <- with_cache(fetch_constituencies_for_statement, "const_meta")
fetch_changes                      <- with_cache(fetch_changes,                      "changes")
fetch_rain_gauges                  <- with_cache(fetch_rain_gauges,                  "rain_gauges", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_potential_areas              <- with_cache(fetch_potential_areas,              "potential_areas")
fetch_changes_log                  <- with_cache(fetch_changes_log,                  "changes_log", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_constituency_shape           <- with_cache(fetch_constituency_shape,           "const_shape", group = "geometry")
fetch_all_constituencies           <- with_cache(fetch_all_constituencies,           "all_constituencies", ttl = max(CACHE_TTL_SECONDS, 0) * 6)  # POC-ONLY
fetch_mp_lookup                    <- with_cache(fetch_mp_lookup,                    "mp_lookup")                                                 # POC-ONLY
fetch_situation_for_statement      <- with_cache(fetch_situation_for_statement,      "situation_for_statement")                                   # POC-ONLY
fetch_constituency_risk_geometry   <- with_cache(fetch_constituency_risk_geometry,   "const_risk_geometry", ttl = min(CACHE_TTL_SECONDS, 120), group = "geometry")

# The live reads: shared for LIVE_CACHE_SECONDS (a minute) so that every open session does not repeat them on each auto-refresh.
# Refresh and a new data signature both clear the cache, so neither waits for the minute to pass.
fetch_pipeline_health              <- with_cache(fetch_pipeline_health,              "health",    ttl = LIVE_CACHE_SECONDS)
fetch_situation                    <- with_cache(fetch_situation,                    "situation", ttl = LIVE_CACHE_SECONDS)
fetch_warnings_in_force            <- with_cache(fetch_warnings_in_force,            "inforce",   ttl = LIVE_CACHE_SECONDS)
fetch_briefing_drafts              <- with_cache(fetch_briefing_drafts,              "briefings", ttl = 0)
fetch_exposure                     <- with_cache(fetch_exposure,                     "exposure",  ttl = 0)
fetch_warning_history              <- with_cache(fetch_warning_history,              "warning_history", ttl = 0)
fetch_area_history                 <- with_cache(fetch_area_history,                 "area_history", ttl = 0)
fetch_warning_episodes             <- with_cache(fetch_warning_episodes,             "warning_episodes", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_rain_reference              <- with_cache(fetch_rain_reference,              "rain_reference", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_episodes_for_areas           <- with_cache(fetch_episodes_for_areas,           "episodes_for_areas", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_coverage_summary             <- with_cache(fetch_coverage_summary,             "cov_summary", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_coverage_warnings            <- with_cache(fetch_coverage_warnings,            "cov_warnings", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_coverage_detail              <- with_cache(fetch_coverage_detail,              "cov_detail", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_coverage_span                <- with_cache(fetch_coverage_span,                "cov_span", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_constituency_forecast_history <- with_cache(fetch_constituency_forecast_history, "const_forecast_history", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_job_runs                     <- with_cache(fetch_job_runs,                     "job_runs", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_sites_in_areas                <- with_cache(fetch_sites_in_areas,                "sites_in_areas")
fetch_ctyua_links                  <- with_cache(fetch_ctyua_links,                  "ctyua_links", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_ctyua_shapes                 <- with_cache(fetch_ctyua_shapes,                 "ctyua_shapes", ttl = max(CACHE_TTL_SECONDS, 0) * 6, group = "geometry")
fetch_coverage_bands                <- with_cache(fetch_coverage_bands,                "coverage_bands", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_lrf_links                    <- with_cache(fetch_lrf_links,                    "lrf_links", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_lrf_shapes                   <- with_cache(fetch_lrf_shapes,                   "lrf_shapes", ttl = max(CACHE_TTL_SECONDS, 0) * 6, group = "geometry")
fetch_statement_days               <- with_cache(fetch_statement_days,               "statement_days", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_named_events                 <- with_cache(fetch_named_events,                 "named_events", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_issued_between               <- with_cache(fetch_issued_between,               "issued_between", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_data_sources                 <- with_cache(fetch_data_sources,                 "data_sources", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_table_counts                 <- with_cache(fetch_table_counts,                 "table_counts", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_nafra_gaps                   <- with_cache(fetch_nafra_gaps,                   "nafra_gaps", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_site_areas                   <- with_cache(fetch_site_areas,                   "site_areas", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_recent_withdrawals           <- with_cache(fetch_recent_withdrawals,           "recent_withdrawals", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_area_exposure                <- with_cache(fetch_area_exposure,                "area_exposure", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_area_shape                   <- with_cache(fetch_area_shape,                   "area_shape", group = "geometry")
fetch_area_constituency_links      <- with_cache(fetch_area_constituency_links,      "area_cons_links", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_area_sites                   <- with_cache(fetch_area_sites,                   "area_sites", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_area_neighbourhoods           <- with_cache(fetch_area_neighbourhoods,           "area_neighbourhoods", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_box_squares                   <- with_cache(fetch_box_squares,                   "box_squares", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_area_geographies              <- with_cache(fetch_area_geographies,              "area_geographies", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_area_overlap_pairs            <- with_cache(fetch_area_overlap_pairs,            "area_pairs", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_econ_assumptions               <- with_cache(fetch_econ_assumptions,               "econ_assumptions", ttl = min(CACHE_TTL_SECONDS, 120))
fetch_gauge_area_links              <- with_cache(fetch_gauge_area_links,              "gauge_area_links", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_rfg_updates                   <- with_cache(fetch_rfg_updates,                   "rfg_updates", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_rfg_check                     <- with_cache(fetch_rfg_check,                     "rfg_check", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_rfg_totals                    <- with_cache(fetch_rfg_totals,                    "rfg_totals", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_rfg_polygons                  <- with_cache(fetch_rfg_polygons,                  "rfg_polygons", ttl = min(CACHE_TTL_SECONDS, 300), group = "geometry")
fetch_rfg_exposure                  <- with_cache(fetch_rfg_exposure,                  "rfg_exposure", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_rfg_constituencies            <- with_cache(fetch_rfg_constituencies,            "rfg_constituencies", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_rfg_areas                     <- with_cache(fetch_rfg_areas,                     "rfg_areas", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_rfg_sites                     <- with_cache(fetch_rfg_sites,                     "rfg_sites", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_area_issue_counts             <- with_cache(fetch_area_issue_counts,             "area_issue_counts", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_area_episodes                <- with_cache(fetch_area_episodes,                "area_episodes", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_area_owners                  <- with_cache(fetch_area_owners,                  "area_owners", ttl = CACHE_TTL_SECONDS)
fetch_ea_area_episodes             <- with_cache(fetch_ea_area_episodes,             "ea_area_episodes", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_area_gauges                  <- with_cache(fetch_area_gauges,                  "area_gauges", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_message_log <- with_cache(fetch_message_log, "message_log", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_message_file <- with_cache(fetch_message_file, "message_file", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_message_span <- with_cache(fetch_message_span, "message_span", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_message_text <- with_cache(fetch_message_text, "message_text", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_message_search <- with_cache(fetch_message_search, "message_search", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_issued_counts <- with_cache(fetch_issued_counts, "issued_counts", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_issued_rows <- with_cache(fetch_issued_rows, "issued_rows", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_season_counts <- with_cache(fetch_season_counts, "season_counts", ttl = max(CACHE_TTL_SECONDS, 0) * 3)
fetch_forecast_days <- with_cache(fetch_forecast_days, "forecast_days", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_forecast_notice <- with_cache(fetch_forecast_notice, "forecast_notice", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_critical_sites <- with_cache(fetch_critical_sites, "critical_sites", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_sites_no_warning <- with_cache(fetch_sites_no_warning, "sites_no_warning", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_level_traces                 <- with_cache(fetch_level_traces,                 "level_traces", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_gauge_position               <- with_cache(fetch_gauge_position,               "gauge_position", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_rain_hours                   <- with_cache(fetch_rain_hours,                   "rain_hours", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_rain_steps                   <- with_cache(fetch_rain_steps,                   "rain_steps", ttl = min(CACHE_TTL_SECONDS, 120))
fetch_rain_month_totals            <- with_cache(fetch_rain_month_totals,            "rain_month_totals", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_rain_month_means             <- with_cache(fetch_rain_month_means,             "rain_month_means", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_radar_index                  <- with_cache(fetch_radar_index,                  "radar_index", ttl = LIVE_CACHE_SECONDS)
fetch_radar_pictures               <- with_cache(fetch_radar_pictures,               "radar_pictures", ttl = min(CACHE_TTL_SECONDS, 600), group = "radar")
fetch_radar_clusters               <- with_cache(fetch_radar_clusters,               "radar_clusters", ttl = min(CACHE_TTL_SECONDS, 600), group = "radar")
fetch_radar_spots                  <- with_cache(fetch_radar_spots,                  "radar_spots", ttl = min(CACHE_TTL_SECONDS, 600), group = "radar")
fetch_catchments                   <- with_cache(fetch_catchments,                   "catchments", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_network_gauges               <- with_cache(fetch_network_gauges,               "network_gauges", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_river_diagrams               <- with_cache(fetch_river_diagrams,               "river_diagrams", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_network_levels               <- with_cache(fetch_network_levels,               "network_levels", ttl = min(CACHE_TTL_SECONDS, 120))
fetch_catchment_rain               <- with_cache(fetch_catchment_rain,               "catchment_rain", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_catchment_gauge_rain         <- with_cache(fetch_catchment_gauge_rain,         "catchment_gauge_rain", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_forecast_runs                <- with_cache(fetch_forecast_runs,                "forecast_runs", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_run_hours                    <- with_cache(fetch_run_hours,                    "run_hours", ttl = min(CACHE_TTL_SECONDS, 3600))
fetch_rain_maps                    <- with_cache(fetch_rain_maps,                    "rain_maps", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_forecast_maps                <- with_cache(fetch_forecast_maps,                "forecast_maps", ttl = min(CACHE_TTL_SECONDS, 3600))
fetch_catchment_runs               <- with_cache(fetch_catchment_runs,               "catchment_runs", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_catchment_record             <- with_cache(fetch_catchment_record,             "catchment_record", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_catchment_record_counts      <- with_cache(fetch_catchment_record_counts,      "catchment_record_counts", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_radar_areas                  <- with_cache(fetch_radar_areas,                  "radar_areas", ttl = min(CACHE_TTL_SECONDS, 600), group = "radar")
fetch_area_shapes                  <- with_cache(fetch_area_shapes,                  "area_shapes", ttl = max(CACHE_TTL_SECONDS, 1800))
fetch_threshold_board              <- with_cache(fetch_threshold_board,              "threshold_board", ttl = min(CACHE_TTL_SECONDS, 60))
fetch_area_overlaps                <- with_cache(fetch_area_overlaps,                "area_overlaps", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_area_coverage                <- with_cache(fetch_area_coverage,                "area_coverage", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_constituency_sites           <- with_cache(fetch_constituency_sites,           "const_sites", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_potential_area_list          <- with_cache(fetch_potential_area_list,          "potential_list", ttl = min(CACHE_TTL_SECONDS, 120))
fetch_constituency_exposure        <- with_cache(fetch_constituency_exposure,        "const_exposure", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_rt_register                  <- with_cache(fetch_rt_register,                  "rt_register", ttl = max(CACHE_TTL_SECONDS, 0) * 6)
fetch_rt_boundary                  <- with_cache(fetch_rt_boundary,                  "rt_boundary", ttl = min(CACHE_TTL_SECONDS, 300))
fetch_data_signature               <- with_cache(fetch_data_signature,               "signature", ttl = 0)


# =============================================================================
# DEMO MODE
#
# Replaces every fetch_* function with a generator over synthetic data. Sourced
# last so it overrides the warehouse versions and bypasses their cache. db_query
# and db_connection already refuse to run in demo mode, so a fetcher that was
# missed would fail loudly instead of reaching for a warehouse.
# =============================================================================

if (DEMO_MODE) source("demo.R", local = TRUE)

# With FGS_TIMING_LOG=1, time every fetch_* function (timing.R). Last, so it wraps the cached versions, or the demo ones.
if (TIMING_LOG) timing_wrap_fetches(environment())
