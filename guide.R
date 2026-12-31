# =============================================================================
# guide.R
# The Guide tab: how each product in this app is calculated, in words.
#
# All of the wording lives here, in one place, so it can be reviewed as prose and
# tested as data. Nothing in this file queries anything. It takes the app's live
# settings and, for the worked example, the latest situation table, and returns
# HTML.
#
# KEEPING IT TRUE. Every figure in the text comes from GUIDE_PIPELINE (the
# pipeline's defaults, checked against FGS_Notebooks/config.py by a test when that
# repository is alongside this one) or from the live settings passed in. Every
# table the app reads must appear in GUIDE_TABLES, and a test fails if one does
# not. Add a product to the app and the Guide's tests say what is missing.
#
# VOICE. UK English. No em dashes. Short sentences assert; longer ones build.
# =============================================================================


# -----------------------------------------------------------------------------
# What the pipeline does by default. These are the pipeline's settings, not the
# app's: the app cannot see config.py. Change them here if config.py changes.
# -----------------------------------------------------------------------------

GUIDE_PIPELINE <- list(
  briefing_min_rank  = 1L,      # BRIEFING_MIN_RISK_RANK
  ea_min_pct         = 0.25,    # EA_INTERSECTION_MIN_PCT
  contact_min_pct    = 0.01,    # FGS_CONTACT_MIN_PCT
  coastal_buffer_m   = 1000,    # COASTAL_LINE_BUFFER_M
  warning_min_pct    = 0.01,    # WARNING_CONTACT_MIN_PCT
  health_fgs         = c(30, 54),   # HEALTH_FGS_WARN_HOURS, HEALTH_FGS_FAIL_HOURS
  health_chain       = c(3, 12),    # HEALTH_CONTACTS_*  (situation table age)
  health_warnings    = c(3, 12),    # HEALTH_WARNINGS_*  (warnings ingest age)
  health_mp          = c(10, 21),   # HEALTH_MP_WARN_DAYS, HEALTH_MP_FAIL_DAYS
  health_live        = 1,           # HEALTH_LIVE_WARN_HOURS (live EA readings: warns, never fails)
  min_constituencies = 600L,    # MIN_CONSTITUENCIES
  min_mps            = 600L     # MIN_MPS
)


# -----------------------------------------------------------------------------
# Every table the app reads: what it holds, which notebook builds it, how often.
# -----------------------------------------------------------------------------

GUIDE_TABLES <- data.frame(
  table = c("fgs_statements", "fgs_risk_polygons", "fgs_ea_area_intersections", "fgs_constituency_intersections", "fgs_intersections_log",
            "ea_flood_warning_areas", "ea_flood_alert_areas", "parliamentary_constituencies",
            "ea_area_constituency_lookup", "mp_contact_details",
            "fgs_constituency_changes", "fgs_changes_log", "constituency_flood_situation", "mp_briefing_drafts",
            "fgs_constituency_exposure", "pipeline_health", "ea_warning_episodes",
            "ea_rt_measure_register", "ea_rt_readings_all", "ea_rt_readings_bronze", "ea_warning_fgs_coverage", "ea_rt_measures_mapped", "ea_rt_latest", "flood_warnings_current", "ea_fw_threshold_gauge_links", "ea_area_exposure", "ea_area_overlaps", "ea_area_coverage", "constituency_flood_exposure", "exposure_grid_100m", "ea_area_sites", "ea_area_geographies", "constituency_sites", "rfg_updates", "rfg_polygons", "rfg_polygon_exposure", "rfg_polygon_constituencies", "rfg_polygon_areas", "rfg_polygon_sites", "economics_assumptions", "rfg_checks", "ea_area_nafra_bands", "data_sources", "ea_named_events", "job_runs", "lrf_boundaries", "ea_area_lrf_lookup", "ctyua_boundaries", "ea_area_ctyua_lookup", "ea_rain_reference", "ea_area_neighbourhoods", "flood_warnings_log", "ea_warning_messages_history", "radar_pictures", "radar_clusters", "radar_cluster_areas", "gauge_catchments", "catchment_rain_forecast", "catchment_rain_forecast_runs", "catchment_rain_observed", "rain_map_forecast", "rain_map_observed", "river_diagrams", "gauge_catchment_cells"),
  notebook = c("01", "01", "07", "07", "07", "03", "03", "05", "06", "04", "18", "18", "19", "20", "21", "22", "25", "09", "23", "10", "26", "16", "23", "11", "28", "35", "35", "35", "35", "34", "35", "35", "35", "36", "36", "37", "37", "37", "37", "38", "36", "39", "30, 39", "40", "30", "41", "41", "42", "42", "44", "35", "11", "25", "45", "45", "45", "46", "47", "47", "48", "47", "48", "46", "46"),
  refresh = c("Each FGS issue or amendment", "Each FGS issue or amendment", "Each FGS issue", "Each FGS issue", "Each FGS issue",
              "Weekly", "Weekly", "Quarterly, or after an election", "Weekly and quarterly", "Weekly",
              "Every poll", "Every poll", "Every poll", "Every poll", "Daily", "Every poll", "Every poll",
              "Weekly", "Every 15 minutes", "Daily", "Daily", "When the mapping file changes", "Every 15 minutes", "Every poll", "Manual, when the mapping or thresholds change", "Manual, when the hazard maps or address points change", "Manual, with the table above", "Manual, with the table above", "Manual, with the table above", "Manual, after notebooks 30 to 33", "Manual, with the table above", "Manual, with the table above", "Manual, with the table above", "Every poll, all day", "Every poll, all day", "When an update is stored", "When an update is stored", "When an update is stored", "When an update is stored", "By hand; job 38 only adds missing rows", "Every poll, all day", "Weekly, when the flood areas change", "When each job finishes", "Weekly", "Each run", "Yearly, and when the areas change", "When the areas or the forums change", "Yearly", "When the areas or the authorities change", "After each HadUK-Grid release", "Yearly, and when the areas change", "Every poll", "Once", "Every 15 minutes once scheduled, by hand until then", "Every 15 minutes once scheduled, by hand until then", "Every 15 minutes once scheduled, by hand until then", "By hand, when gauges are added", "Every hour once scheduled, by hand until then", "Every hour once scheduled, by hand until then", "Every hour once scheduled, by hand until then", "Every hour once scheduled, by hand until then", "Every hour once scheduled, by hand until then", "By hand, with the catchments", "By hand, with the catchments"),
  holds = c("One row per statement: the headline and the forecast text.",
            "One row per risk polygon, flood source and day, with impact, likelihood and risk level.",
            "Each FGS shape that overlaps an EA flood warning or alert area.",
            "Each FGS shape that overlaps a parliamentary constituency.", "One row per statement whose overlaps have all been worked out.",
            "EA Flood Warning Areas, with their boundaries.",
            "EA Flood Alert Areas, with their boundaries.",
            "ONS constituency boundaries.",
            "Which EA areas overlap which constituencies.",
            "Current MPs and their contact details.",
            "What changed in the forecast against the previous statement. History is kept.",
            "One row per statement that was compared, with the number of differences. Tells \"nothing moved\" from \"not compared yet\".",
            "One row per constituency: the forecast, the warnings in force and the MP. The latest statement only.",
            "Draft briefings for MPs. Nothing is sent. Older statements' drafts are kept.",
            "Days each constituency sat at each risk level, by month. Sparse.",
            "One row per health check of the pipeline's own outputs.",
            "Each alert and warning from the time it was switched on to the time it ended, with its duration.",
            "One row per measure at an Environment Agency gauge: what it measures, the station, river and area.",
            "Real-time readings, the daily archive and the live tail joined as one series.",
            "The daily archive of readings. Its last day marks where the live tail begins.",
            "Each alert and warning, and whether and when an FGS polygon covered it.",
            "The measure register with each measure's real gauge name, FFFS id and WISKI id, where the telemetry mapping matched it. Optional.",
            "The newest reading of each measure, from the live tail.",
            "One row per EA area with an alert, warning or severe warning in force now, from the live feed.",
            "Observed flood warning thresholds linked to gauge measures, in each measure's own unit. Held in the restricted schema; read only when the Hydrometrics tick is on.",
            "One row per flood warning area and flood alert area: the people, households and rivers and sea bands inside it, counted gross, unique and split across overlaps, and the critical sites. Restricted schema.",
            "Pairs of areas of one kind that share people, with how many. Restricted schema.",
            "People in England, and in a High or Medium band, covered by any warning area, by any alert area and by neither. Restricted schema.",
            "Per constituency: people, people at risk, and how many of each a warning or alert area covers. Restricted schema.",
            "One row per 100 m cell of England: people, deprivation, rivers and sea band shares, critical sites and a 0 to 100 risk score. Restricted schema; read only for the part of the map in view.",
            "Each critical site inside each warning or alert area, with its rivers and sea band. Restricted schema; read for the area being viewed.",
            "Each warning or alert area split by the police force, fire and rescue authority, combined authority, district, county, ward, constituency and region it lies in, with the people in each. Restricted schema; read for the area being viewed.",
            "Each critical site inside each England constituency, with its rivers and sea band. Restricted schema; read for the constituency being viewed.",
            "Rapid Flood Guidance updates from the Flood Forecasting Centre: status, summary, PDF link, and a row for each time no guidance was current. History is kept.",
            "The polygons of each update, with the latest update text, counties and whether the polygon is valid.",
            "Per valid polygon: addresses, people, households, over 65s, people by rivers and sea band, surface water band and Flood Zone 3, and the Census vulnerability counts. Restricted schema.",
            "Each polygon split by constituency, with the people in each. Restricted schema.",
            "The people of each polygon inside each warning or alert area. A person in two areas of one kind is in both. Restricted schema.",
            "The critical sites inside each polygon, with their rivers and sea band. Restricted schema.",
            "The probability of each flood band and the damage per household per flood event, each low, central and high, behind the indicative expected annual damage. The damage figures are set by hand.",
            "One row, overwritten every run: when the polling job last checked the rapid flood guidance feed and how the run ended. It shows a quiet feed from a stopped poll.",
            "The NaFRA2 rivers and sea band polygons clipped to each flood warning and alert area, one row per area and band, as GeoJSON. Rivers and sea only. An area with no row has no band inside it. Open data: no addresses.", "What each build of the data came from and when it finished: one row per source (the EA flood areas, MPs, constituency boundaries, the NaFRA2 grid and bands, the named storms), with the snapshot it was built from and how often it should refresh. It feeds the data as of line on each view and the Data health page. Open data.", "The Met Office named storms and their impact windows, one row per storm, read from the Met Office storm centre pages. It feeds the named storm picker on the Previous forecast statements page. Open data.", "One row per run of the long jobs (30, 33, 34, 35, 39): when it started, whether it finished and how it ended. A run that stops without ending stays running. It feeds the Job runs part of the Data health page. Open data.", "Local Resilience Forum boundaries for England (ONS, December 2024), one row per forum with its geometry. Open data.", "Each flood warning and flood alert area with the Local Resilience Forums it overlaps and the share of the area in each. Open data.", "County and unitary authority boundaries for England (ONS, December 2024), one row per authority with its geometry. Open data.", "Each flood warning and flood alert area with the county and unitary authorities it overlaps and the share of the area in each. Open data.", "For each rain gauge, period (a month, 3 months, 6 months or the water year) and day of the period: the HadUK-Grid running rainfall total at the gauge's 1 km cell, as the mean (1991 to 2020), the 5, 10, 90 and 95 percent lines, the lowest and highest, and how many complete years stand behind them. Open data.",
            "Each warning or alert area split by neighbourhood (LSOA), with the people in each and its 2025 deprivation score, rank and decile. Restricted schema; read for the area being viewed.",
            "One row each time an alert or warning was issued, changed level, changed its wording or left the live feed, with the wording.",
            "Every message before the live log began. The app reads the time and the level. A closed record, which does not change.",
            "One row per 15-minute radar picture of rain, kept for 48 hours, with the number of intense rain cells found in it.",
            "One row per picture and cluster of intense rain cells: where it is, how it has moved, and the rain on its wettest spot.",
            "The flood warning and alert areas under each cluster, with the most radar rain on any part of each.",
            "The land draining to each river gauge, traced from the EA flow lines, with its area and whether that agrees with the published area.",
            "The rain each Met Office UKV forecast run gives each catchment, one row per run and time step.",
            "One row per complete forecast run: when it arrived and how far ahead it reaches.",
            "The rain that fell on each catchment in each hour, from the rain gauges, with the radar's own figure beside it.",
            "The forecast rain on a 2 km grid over the catchments, one row per run and time step, for the maps.",
            "The rain that fell on the same grid, one row per hour, for the maps.",
            "Each river system laid out as a line diagram: one row per gauge drawn, with its place and the line it is on.",
            "The share of each catchment in each cell of the rain grids. Only the catchments with rain figures: Cumbria for now."),
  stringsAsFactors = FALSE
)


# -----------------------------------------------------------------------------
# Small formatting helpers
# -----------------------------------------------------------------------------

guide_pct   <- function(x) sprintf("%s per cent", format(round(x * 100, 1), trim = TRUE))
guide_hours <- function(x) sprintf("%s and %s hours", x[1], x[2])


# =============================================================================
# THE CONTENT
# =============================================================================

# Foundations: ideas every product depends on.
guide_foundations <- function(s) {
  list(
    list(
      id = "matrix", title = "Risk levels and the matrix",
      answers = "How does the forecast turn an impact and a likelihood into a colour?",
      paragraphs = c(
        "The Flood Guidance Statement (FGS) is issued once a day and looks five days ahead. For each flood source (river, surface water, coastal and groundwater) it draws areas of risk, and gives each area an impact and a likelihood.",
        "Impact runs from Minor to Extreme. Likelihood runs from Low (10 to 25 per cent) to Very High (over 75 per cent). The position in the matrix below gives the risk level and its colour.",
        "Throughout the app, risk is also held as a rank: 1 Very Low, 2 Low, 3 Medium and 4 High, with 0 meaning nothing is flagged. \"Medium or above\" means rank 3 or 4."
      ),
      show = "matrix",
      limits = c(
        "The pipeline takes matrix positions from the FGS Public API documentation. The documentation gives positions only, so the risk level and colour for each cell come from the FGS User Guide. They should be checked against the published guide.",
        "The risk colours are fixed by the User Guide and always carry their name as text. The blue frame of this app (header, tabs, buttons) is branding, not a risk colour."
      )
    ),
    list(
      id = "forecast-warnings", title = "Forecast and warnings are different things",
      answers = "Why is there no single risk score for a constituency?",
      paragraphs = c(
        "A forecast says what may happen over the next five days. A warning says what the Environment Agency expects, and has issued. They measure different things, so this app keeps them apart and never combines them into one score.",
        "Warnings come in three levels in force: Severe Flood Warning, Flood Warning and Flood Alert. A fourth state, a warning that has ended, is kept in the data so that a closing warning stays visible. It is not counted as in force.",
        "The map's list titled \"Affected Target Areas\" is not a list of warnings in force. It lists the flood warning areas and flood alert areas that the forecast overlaps or is linked to: places where a warning or alert could be issued. The warnings actually in force are counted on the Overview and on Constituency situation."
      ),
      limits = c(
        "Observed river and sea levels from the gauges are not part of any figure yet. The pipeline has not turned the readings and thresholds tables into events."
      )
    ),
    list(
      id = "linking", title = "How shapes are linked to places",
      answers = "What does it mean for a forecast to \"touch\" a flood area or a constituency?",
      paragraphs = c(
        "The pipeline overlays each FGS shape on two sets of boundaries: the EA's flood areas and the parliamentary constituencies. The overlaps are stored, and every view in this app reads them.",
        sprintf("A risk polygon counts against an EA flood area when it covers at least %s of that area.",
                guide_pct(GUIDE_PIPELINE$ea_min_pct)),
        sprintf("A risk polygon counts against a constituency on any real overlap, but links covering less than %s of the constituency are dropped, so a sliver at an edge does not flag a seat.",
                guide_pct(GUIDE_PIPELINE$contact_min_pct)),
        sprintf("Coastal risk is drawn as a line along the coast, which has no area, and a constituency stops at the coast. A line on or just off that edge often crosses neither a constituency nor a coastal flood area it should reach. So each coastal line is widened by %s metres on each side before it is matched, for both flood areas and constituencies. A line has no area, so the coverage rules above do not apply to it and no share is stored. Polygons are never widened.",
                format(GUIDE_PIPELINE$coastal_buffer_m, scientific = FALSE)),
        "Each flood warning area also names its parent flood alert area. For coastal risk, when an alert area is linked to a risk shape, the coastal warning areas inside it are linked too, even where the widened line does not reach them. The pipeline marks those links as raised through the parent alert, and they have no share either.",
        "The data holds constituencies in every nation, because a flood area can run up to a border. The Nations filter under the header chooses which are shown, on every tab: the counts, lists, map layers, changes, MP briefing drafts, exposure history and the CSV exports all follow it. England is the starting choice, because the Environment Agency works in England. Add Wales, Scotland or Northern Ireland to see the constituencies a forecast reaches there. Clearing the box shows all four. A constituency's nation comes from the first three characters of its ONS code: E14 England, W07 Wales, S14 Scotland, N06 Northern Ireland.",
        "The intersection threshold slider on the map filters further, using the overlaps already stored. It changes what the map shows. It does not change the pipeline's data."
      ),
      limits = c(
        sprintf("This deployment reads the \"%s\" shapes. The pipeline can build its overlaps from the risk area polygons or from the Area of Concern map polygons, and the app must be set to match. A mismatch shows an empty or wrong map.", s$geometry_source),
        "The polygons drawn on the map are always the risk area polygons. When the geometry source is the Area of Concern, the flood-area and constituency figures come from those shapes instead."
      )
    ),
    list(
      id = "freshness", title = "Which statement, and how fresh",
      answers = "How do I know the figures are current?",
      paragraphs = c(
        "\"Latest complete statement\" means the newest statement whose overlaps are finished. If a newer statement has arrived but is not finished, the app shows the previous complete one until it is.",
        "The line in the header gives two times. The first is when the pipeline last checked itself, in UTC. The second is the time of the latest statement, also in UTC. In summer, UTC is an hour behind the clock in the UK.",
        if (s$auto_refresh > 0) sprintf("An open page checks for new data every %s seconds and reloads only if something has changed. Check for a new statement forces the check at once.", s$auto_refresh)
        else "Automatic refresh is switched off in this deployment. Check for a new statement checks for new data.",
        if (s$cache > 0) sprintf("Query results are shared between users for %s seconds. Check for a new statement, and any new pipeline data, clear them.", s$cache)
        else "Query results are not cached in this deployment."
      )
    )
  )
}


# Products: one entry for each thing the app shows.
guide_products <- function(s) {
  th <- GUIDE_PIPELINE
  products <- list(

    list(
      id = "overview", title = "Overview", where = "Overview",
      answers = "What is the current flood situation?",
      tables = c("fgs_statements", "fgs_risk_polygons", "constituency_flood_situation", "pipeline_health", "flood_warnings_current", "ea_flood_warning_areas", "ea_flood_alert_areas", "ea_area_exposure", "ea_area_overlaps"),
      steps = c(
        "The page is built on the newest Flood Guidance Statement the pipeline has imported, and no other. The line at the top says which statement that is and when it was issued. Earlier statements are under History and never appear here.",
        "The headline is the text of that statement, as issued. Highest forecast risk is the highest worst risk of any constituency.",
        "The five-day outlook gives, for each day, the highest risk in any constituency and how many constituencies are at Medium or above on that day.",
        "Warnings and alerts in force counts EA areas, once each however many constituencies they cover: flood alerts, flood warnings and severe flood warnings. Select a count to list the areas. Each Target Area name links to its Target Area page by the area's own id.",
        "Who is in these areas (under the counts) adds up the people and households inside the warning areas and alert areas in force, from the address points, and how many of those people are in a High or Medium band for rivers and the sea. Warnings are counted against warnings and alerts against alerts.",
        "The forecast map shows the current statement's risk polygons for the forecast day you pick. Alerts and warnings in force are drawn as their own icon (alert, warning or severe flood warning) at the centre of each Target Area, not as polygons, so the map stays quick. Select an icon for the area, its level, when it was raised and a link to its page.",
        "Target Areas under the forecast, beside the map, lists the warning and alert areas the forecast polygons reach. It is not the list of warnings in force. Select a row to see the area on the map."
      ),
      read = c(
        "The counts in the cards are of areas. The people and households under the areas in force are in the paragraph beneath the cards.",
        "Constituency information (Constituencies to watch, what changed since the previous statement, and the MP briefings) is on the Constituency Situation page."
      ),
      limits = c(
        "If a newer statement has been imported but the pipeline has not finished its constituency figures, the headline, the map and the Target Area list follow the new statement, and the outlook and the highest forecast risk say they are still being prepared. Figures from the previous statement are not shown beside it.",
        "An icon sits at the centre of its Target Area. For a multipart or curved area the centre can fall outside the boundary, and the map key says how many.",
        "An area in force with no boundary in the data cannot be drawn. The map key counts them."
      )
    ),
    list(
      id = "interrogator", title = "Forecast map", where = "Overview",
      answers = "Where is the risk for the current statement and one day, and which flood areas and constituencies does it touch?",
      tables = c("fgs_statements", "fgs_risk_polygons", "fgs_ea_area_intersections", "fgs_constituency_intersections",
                 "ea_flood_warning_areas", "ea_flood_alert_areas", "parliamentary_constituencies",
                 "ea_area_constituency_lookup", "mp_contact_details"),
      steps = c(
        "The map shows the current statement. Pick a forecast day, 1 to 5. The map draws that day's risk polygons, one for each flood source and risk, coloured by risk level.",
        "The source ticks and the risk matrix decide which polygons are shown. The matrix starts with the Minor impact column unticked.",
        sprintf("The Target Areas under the forecast are the stored overlaps for that day. An area is listed if its flood source is ticked, its type (Flood Warning Area or Flood Alert Area) is ticked, the risk it overlaps sits in a ticked cell of the matrix, and at least %s of it lies under the polygons.",
                guide_pct(th$ea_min_pct)),
        "The list is ordered from Red to Green, then by overlap.",
        "The constituencies are those touched on that day, after the same source, matrix and threshold filters.",
        "The three counts are the polygons drawn, the distinct flood areas and the distinct constituencies, all after the filters.",
        "Export CSV joins each affected flood area to the constituencies it overlaps and their sitting MPs. An area that spans several constituencies gets one row for each."
      ),
      read = c(
        "The list titled \"Target Areas under the forecast\" is flood areas the forecast overlaps. It is not a list of warnings in force.",
        "Click a row in that list to fly to the area on the map."
      ),
      limits = c(
        "Counts move with the filters. Compare like with like.",
        "The polygons drawn are always the risk area polygons, whichever geometry source the overlaps were built from.",
        "For coastal risk a flood area can be listed without the drawn line touching it. It is within the widened line, or it is a warning area whose parent alert area is linked."
      )
    ),
    list(
      id = "changes", title = "Changed since the previous statement", where = "Constituency situation",
      answers = "What is different from the last statement?",
      tables = c("fgs_constituency_changes", "fgs_changes_log"),
      steps = c(
        "The pipeline takes the two newest complete statements.",
        "It compares only the dates both cover. Day 1 of the newer statement is day 2 of the older one, so a day that rolls off the end, or is newly added, is never reported as a change.",
        sprintf("For each constituency, date and flood source it takes the worst risk in each statement. Polygons covering less than %s of a constituency are ignored.", guide_pct(th$contact_min_pct)),
        "It stores every difference and nothing else. A change is new (nothing before, a risk now), escalated (the rank rose), de-escalated (the rank fell but a risk remains) or cleared (a risk before, none now).",
        "It also writes one row to a log for each comparison, including when nothing changed, so an empty result can be told from a comparison that has not run yet.",
        "The same log row counts the constituencies each statement flags over all five of its own days, at any risk and at Medium or above. That is how a forecast that has gone from 30 constituencies at Very Low to none still shows, even when the days it sat on have rolled off the newer statement.",
        "This app reduces the rows to one per constituency: its highest new risk, with a count of other cells that changed. Rises come first. Up means new or escalated; down means de-escalated or cleared."
      ),
      read = c(
        "The list sits on the Constituency Situation page, beside Constituencies to watch. It is for the statement the constituency figures are built on.",
        "Click a row to see the constituency on the Overview map."
      ),
      limits = c(
        "Only one statement back is compared. The first complete statement has nothing to compare with.",
        "The day-by-day changes leave out days the newer statement no longer covers, on purpose. A risk on a day that has rolled off is not a change in the forecast, so it is not listed there. The headline counts line above them is where it shows.",
        "The history is kept, so any statement's changes can be read. The look-back does not need this table to work, but escalation then shows as not available."
      )
    ),

    list(
      id = "situation", title = "Constituency situation", where = "Constituency situation",
      answers = "For every constituency: what is the forecast, what could be issued, what is in force, and who is the MP?",
      tables = c("constituency_flood_situation", "fgs_constituency_changes", "mp_contact_details", "parliamentary_constituencies",
                 "fgs_ea_area_intersections", "ea_area_constituency_lookup"),
      steps = c(
        "The page is for the current statement. Above the table, Constituencies to watch lists up to eight constituencies at Low risk or above, ordered by worst risk, then severe warnings, then warnings, then escalation, then name, and Changed since the previous statement lists what moved.",
        "Every constituency has a row in the table, so a constituency with nothing flagged is shown as None.",
        sprintf("For each constituency the pipeline takes the worst risk on each day, across all flood sources. Polygons covering less than %s of the constituency are ignored. A coastal line has no area, so it is matched through the line widened by %s metres and is never dropped by that floor.", guide_pct(th$contact_min_pct), format(GUIDE_PIPELINE$coastal_buffer_m, scientific = FALSE)),
        "Worst is the highest of those five. On is the first date it occurs. Sources are the flood sources at that worst risk, taken across all days.",
        "The five day columns show the worst risk on each day. Escalated is yes if the forecast rose against the previous statement on any day or source.",
        "Impact and Likelihood are those of the forecast polygon behind the worst risk, on the first day it occurs. Where several polygons share that risk on that day, the one with the highest impact is shown, then the highest likelihood. They are read from the stored intersections, so they are available for any statement.",
        "The in force columns count the Severe Flood Warnings, Flood Warnings and Flood Alerts in force that overlap the constituency. An area that spans several constituencies is counted once in each.",
        sprintf("Warning areas and alert areas under the forecast are the potential ones: flood warning areas and flood alert areas that sit under a risk polygon of the statement, on any of the five days. An area counts when at least %s of it lies inside the constituency, and counts once however many days or polygons cover it. The minimum forecast risk filter also sets which polygons count: at Medium, only areas under Medium or High polygons are counted. These are places where a warning or alert could be issued. None of them need be in force.", guide_pct(th$warning_min_pct)),
        "The MP is matched to the constituency on a normalised name (lower case, accents folded, \"&\" as \"and\"). A seat with no match is shown as vacant or unmatched."
      ),
      read = c(
        "The filters narrow the table. Setting the minimum risk to Any includes constituencies with only a warning or alert in force.",
        "Flood source keeps only constituencies with risk from the sources you pick, and recalculates the risk, the five days, Sources, Impact, Likelihood and the areas under the forecast for those sources alone. Escalated and the in force columns stay across all sources. Minimum impact keeps constituencies whose worst-day impact is at least the level chosen.",
        "Select a row to see its MP and briefing draft. Show on map jumps to the constituency."
      ),
      limits = c(
        "The table holds the latest complete statement. If a newer one has been imported and is still being processed, the page says so and keeps to the complete one until it finishes.",
        "Forecast and warnings are separate columns on purpose. There is no combined score.",
        "With the minimum risk on Any, an area under a Very Low polygon counts the same as one under a High polygon, so broad low-risk polygons raise the counts. Raise the minimum risk to count only areas under higher-risk polygons. Severe does not apply to a potential warning.",
        "A vacancy and a name that fails to match look the same. The pipeline's health check watches for a jump in unmatched seats."
      )
    ),

    list(
      id = "briefings", title = "MP briefing drafts", where = "Constituency situation",
      answers = "What would we tell an MP whose constituency is at risk?",
      tables = c("mp_briefing_drafts", "constituency_flood_situation"),
      steps = c(
        sprintf("A draft is written for an MP when the forecast for their constituency reaches rank %s (%s) or above on any of the five days. Vacant seats get no draft.", th$briefing_min_rank, RANK_LABELS[th$briefing_min_rank + 1L]),
        "The wording is factual: what the statement says, which days, which flood sources, and whether the risk has risen. It gives no advice and makes no promise. The sender and sign-off are left as placeholders.",
        "Each draft starts with the status draft. A person reviews it and sends it by their own route.",
        "A re-run replaces drafts still marked draft. It leaves any draft a person has moved on exactly as it is. Older statements' drafts are kept.",
        "Download this draft as PDF writes the selected draft as a clean page of its own: the constituency, the MP, the subject and the message in paragraphs. It is not a picture of the screen.",
        "Download all drafts as CSV writes every draft for the latest statement, one row per email, for a mail merge. The first columns are constituency, MP, recipient email, subject and body; the identifiers, nation, statement and status follow as columns of their own. Line breaks in the body are kept inside quotes."
      ),
      read = c(
        "Nothing is sent from this app or from the pipeline.",
        if (s$demo) "In this demonstration, Mark reviewed, Mark sent and Reject record the action for this session only, and the MP audit log tab lists them. Nothing is saved."
        else "Briefings are read only in the live app. Recording who reviewed or sent one needs a decision on who may write that record."
      ),
      limits = c(
        "A message to an MP is a policy decision and cannot be recalled. The drafts exist to be edited."
      )
    ),

    list(
      id = "risk-layer", title = "Constituency forecast risk (map layer)", where = "Overview",
      answers = "Which constituencies carry the highest forecast risk over the whole five days?",
      tables = c("constituency_flood_situation", "parliamentary_constituencies"),
      steps = c(
        "Each constituency with a forecast risk is filled with the colour of its worst risk over the five days, taken from the situation table.",
        "Only constituencies flagged at Very Low or above are drawn, which keeps the layer small."
      ),
      read = c(
        "Click a constituency for its worst risk, the date and sources, escalation, warnings in force and MP."
      ),
      limits = c(
        "The layer is built from the constituency products. It is drawn only when they are for the current statement, so an older statement's risk never sits under the current polygons. It does not follow the day picker.",
        "It is separate from the Constituencies outline layer, which does follow the day picker and the matrix filter."
      )
    ),

    list(
      id = "risk-grid", title = "Risk grid (map layer)", where = "Overview",
      answers = "Where, street by street, are people, deprived communities and critical sites exposed to flooding from rivers and the sea?",
      tables = c("exposure_grid_100m"),
      steps = c(
        "Why there is a grid. The counts for each warning area come from address points, which is the accurate route: each point is placed inside a boundary and carries its own flood band. The grid is there for what the points cannot do.",
        "It shows where risk concentrates inside an area. A warning area is one row in a table; the grid shows which streets carry the risk, which is what someone prioritising a response needs.",
        "It gives one score. Hazard, population, deprivation and critical sites sit in different tables. In each 100 m cell they combine into a single 0 to 100 score, so cells can be ranked and mapped without reading four tables.",
        "It is a safer thing to show. Address-level data stays in the restricted schema. A 100 m cell is an aggregate, so the app can map it without displaying any individual address.",
        "It is a common base for other geographies. Warning areas, constituencies and fire authorities have awkward, overlapping boundaries. A fixed fine grid is a neutral layer each can be rolled up from, so a new geography, such as local resilience forums later, is a lookup and not a rebuild.",
        "100 m is a compromise: fine enough to see street-scale patterns, coarse enough to cover England in a table the app can query by easting and northing. Large areas are read in coarser squares (200 m to 2 km) so the page stays quick.",
        "Tick Risk grid and zoom to street level. Each 100 m cell in view is filled by its risk score, from 0 to 100.",
        "The score runs from 0 to 100: the cell's rivers and sea band (0 for none to 4 for High) as a share of the top band, multiplied by a weighted mix of three things. No hazard, no score.",
        "The mix is 40% population, 30% vulnerability and 30% critical sites. Population is the cell's people as a national percentile among every cell in England, so a cell near 1 is among the most populous. Vulnerability turns the deprivation decile round: decile 1, the most deprived tenth, scores 1 and decile 10 scores 0.1. Critical sites are the sites in the cell, capped at 3, as a share of 3.",
        "In short: score = 100 x (band / 4) x (0.4 x population percentile + 0.3 x vulnerability + 0.3 x critical sites share). The weights are set in the pipeline's configuration (notebook 34) and can be changed there; the score is never the only output, because the layers behind it are stored too.",
        "The cell's band is an area-weighted average: each NaFRA2 band's rank (Very Low 1 to High 4) times the share of the cell in it, added up, so a cell half High and half no band scores 2. Where bands overlap at a point on the 10 m map the worst band wins. Rivers and the sea only.",
        "Only the cells in view with a score at or above the slider are read, the highest first, up to a cap. The sidebar says when the cap is reached."
      ),
      read = c(
        "Click a cell for its score, people, band, deprivation decile and critical sites.",
        "A pale cell is exposed but has few people or low deprivation. A dark cell has all three."
      ),
      limits = c(
        "Rivers and the sea only. Surface water is not in the score.",
        "People are the Census 2021 output area total shared among the addresses, so a single cell's count is an estimate. Read the pattern, not the digit.",
        "Until AddressBase Premium is available the addresses come from the National Statistics UPRN Lookup, which limits how good any cell-level figure can be, whatever the grid resolution.",
        "Not tied to the forecast: the statement and day pickers do not apply. The figures are restricted."
      )
    ),

    list(
      id = "exposure", title = "Days at risk", where = "Exposure history",
      answers = "Which constituencies are repeatedly forecast at risk, and is this winter unusual?",
      tables = c("fgs_constituency_exposure"),
      steps = c(
        "Statements overlap: each looks five days ahead, so one date is forecast up to five times. To count each date once, the pipeline uses day 1 of the last statement issued on that date. An amended statement replaces the morning issue. Days 2 to 5 are not counted.",
        "For each constituency, calendar month and flood source it counts the days at each risk rank. The source called any is the worst across all sources.",
        "The table is sparse. A month with no flagged day has no row. The number of days in that month with a statement is stored as the denominator.",
        "The grid shows the constituencies with the most days at the chosen measure over the last 12 months, month by month. The share measure divides days at Medium or above by the days covered.",
        "The current month includes today's day 1 forecast, which a later amendment can still change."
      ),
      read = c(
        "A blank cell means no flagged day that month. It does not mean missing data.",
        "Days with no statement are not counted as quiet. The tooltip on each month gives the days covered.",
        "Click a row for that constituency's month-by-month history."
      ),
      limits = c(
        "This measures what was forecast, not what happened. It is a history of forecasts, and it is not a record of observed flooding.",
        "A gap in the statement history shortens a month's denominator. Compare shares, not raw days, across months with gaps."
      )
    ),

    list(
      id = "warning_history_areas", title = "Warning history", where = "Warning history",
      answers = "How many times has each flood warning area and flood alert area been issued, and for how long was it in force?",
      tables = c("ea_warning_episodes", "ea_flood_warning_areas", "ea_flood_alert_areas"),
      steps = c(
        "Notebook 25 turns the Environment Agency's message history, and then the live warnings log, into episodes. An episode runs from the message that switched an area on to the message that ended it, at any level.",
        "An issue is one episode. Alerts and warnings are counted separately. Reached severe counts the warning episodes that went to severe at any point, so it is part of the issues and not added to them.",
        "Each issue is dated by the day it was switched on. The slider keeps the issues dated inside the chosen period, and the kind and search narrow the areas.",
        "Time in force adds up how long each issue that has ended was in force. The average and the longest are of those that ended. Select a row to list each time the area was issued, with when it started, when it ended and how long it lasted."
      ),
      read = c(
        "Time in force is time with an alert or warning on, not time with water on the ground, and not people affected.",
        "An issue still in force, or open for over 30 days with no end message, is counted as issued but not timed. The Still open column says how many.",
        "Areas with no issue in the period are left out of the table."
      ),
      limits = c(
        "The history only goes back as far as the pipeline holds it.",
        "An alert or warning that is withdrawn and reissued within hours is two issues."
      )
    ),

    list(
      id = "lrf-history", title = "LRF warning history", where = "LRF warning history",
      answers = "How many flood alerts and flood warnings have been issued in each forum, and which Target Areas were behind them?",
      tables = c("ea_warning_episodes", "lrf_boundaries", "ea_area_lrf_lookup"),
      steps = c(
        "The counts are the ones on the Warning history tab, grouped by the forum each Target Area lies in. An issue is one alert or warning from the time it was switched on to the time it ended. Alerts and warnings are counted separately, and Reached severe is part of the warnings.",
        "Target Areas issued counts the areas in the forum that had at least one issue in the period. The slider, the kind and the search work as they do on Warning history.",
        "Select a row to list its Target Areas with their own counts."
      ),
      read = c(
        "A busy forum is not necessarily a high-risk one. It may have more Target Areas, so compare it with the number of areas it holds.",
        "The People figures for the same places are on the exposure page beside this one."
      ),
      limits = c(
        "A target area is counted in a forum when at least 1% of it lies inside. An area on a border counts in each forum, so the counts can add to more than the national total.",
        "The forum boundaries are loaded by job 41. Until it has run the page says they are not available.",
        "The history only goes back as far as the pipeline holds it."
      )
    ),

    list(
      id = "ctyua-history", title = "Local authority warning history", where = "Local authority warning history",
      answers = "How many flood alerts and flood warnings have been issued in each authority, and which Target Areas were behind them?",
      tables = c("ea_warning_episodes", "ctyua_boundaries", "ea_area_ctyua_lookup"),
      steps = c(
        "The counts are the ones on the Warning history tab, grouped by the authority each Target Area lies in. An issue is one alert or warning from the time it was switched on to the time it ended. Alerts and warnings are counted separately, and Reached severe is part of the warnings.",
        "Target Areas issued counts the areas in the authority that had at least one issue in the period. The slider, the kind and the search work as they do on Warning history.",
        "Select a row to list its Target Areas with their own counts."
      ),
      read = c(
        "A busy authority is not necessarily a high-risk one. It may have more Target Areas, so compare it with the number of areas it holds.",
        "The People figures for the same places are on the exposure page beside this one."
      ),
      limits = c(
        "A target area is counted in a authority when at least 1% of it lies inside. An area on a border counts in each authority, so the counts can add to more than the national total.",
        "The authority boundaries are loaded by job 42. Until it has run the page says they are not available.",
        "The history only goes back as far as the pipeline holds it."
      )
    ),

    list(
      id = "ea_area_history", title = "EA Area history", where = "EA Area history",
      answers = "How many flood alerts and flood warnings have been issued in each Environment Agency area, and which Target Areas were behind them?",
      tables = c("ea_warning_episodes", "ea_flood_warning_areas", "ea_flood_alert_areas"),
      steps = c(
        "The Environment Agency's feed gives each warning and alert area the EA area that manages it, such as Wessex or Thames. Notebook 3 stores it beside the area code.",
        "The counts are the ones on the Warning history tab, grouped by that EA area. An issue is one alert or warning from the time it was switched on to the time it ended. Alerts and warnings are counted separately, and Reached severe is part of the warnings.",
        "Target Areas issued counts the areas in the EA area that had at least one issue in the period. The slider, the kind and the search work as they do on Warning history.",
        "Select a row to list its Target Areas with their own counts, and to draw the alerts and warnings in force at the same time across the EA area. The graph counts areas, not people."
      ),
      read = c(
        "A busy EA area is not necessarily a high-risk one. It may have more Target Areas, so compare it with the number of areas it manages.",
        "Areas for which the feed gives no EA area are grouped as Not recorded.",
        "The Target Area page and the Target Areas table name the EA area that manages each area. The Target Areas table can be filtered by it, and the area downloads under Exports carry it as a column."
      ),
      limits = c(
        "The EA area is taken from the feed as it stands. It is not the Appendix 2 area number, and some of the feed's names cover more than one of those numbers.",
        "The history only goes back as far as the pipeline holds it."
      )
    ),

    list(
      id = "warning_history", title = "Constituency history", where = "Constituency history",
      answers = "How many flood alerts and flood warnings have been issued for each constituency, and for which areas?",
      tables = c("ea_warning_episodes", "ea_area_constituency_lookup", "ea_flood_warning_areas", "ea_flood_alert_areas"),
      steps = c(
        "Notebook 25 turns the Environment Agency's message history, and then the live warnings log, into episodes. An episode runs from the message that switched an area on to the message that ended it, at any level. A warning that rises to severe and falls back is one episode.",
        "An issue is one episode. Alerts and warnings are counted separately. Severe is the number of warning episodes that reached severe at any point, so it is part of Warnings and not added to the total. The total is alerts plus warnings.",
        "An area belongs to a constituency when at least the same share of it lies inside as is used for the warning contacts. An area that spans several constituencies counts once in each.",
        "Each issue is dated by the day it was switched on. The slider keeps the issues dated inside the chosen period. Select a row to see each area, how often it was issued and when last.",
        "Tick Detailed to list every alert and warning for the selected constituency instead: the area, when it was issued, when it ended (or In force), how long it lasted, the highest level it reached and whether it went severe. The same period applies.",
        "The graph under the table counts the alerts and warnings in force at the same time. Each issue steps the line up when it starts and down when it ends. It counts areas, not people or properties."
      ),
      read = c(
        "The total counts issues, not days in force and not people affected. The Warning history tab gives the time in force for each area.",
        "Constituencies with no issue in the period are left out of the table.",
        "In the graph and the Detailed table, an alert or warning with no end message for over 30 days is treated as one that never received it. The table marks it as still open; the graph leaves it out.",
        "The Nations filter at the top applies."
      ),
      limits = c(
        "History before the live log began comes from the message file, which can be incomplete. Notebook 25 reports where the two sources meet.",
        "A coastal warning area is a line, linked to constituencies on a 1000 m buffer, so a coastal area can count towards a constituency it only touches."
      )
    ),

    list(
      id = "coverage", title = "Warnings vs FGS", where = "Warnings vs FGS",
      answers = "Was this warning under an FGS polygon on the day it was issued, and was the forecast made before the day or on it? Across a period, how often did the polygons cover the warnings?",
      tables = c("ea_warning_fgs_coverage", "fgs_ea_area_intersections", "fgs_statements"),
      steps = c(
        "Each alert and warning is an episode from the warning history: one area, from the day it was issued to the day it ended.",
        "The pipeline finds every complete FGS statement whose polygon was linked to that area for a date the warning was in force. A link is an overlap, or, for a coastal warning area, the alert area above it being under the polygon.",
        "The reference is the day the warning was issued. Where there is an impact the FGS keeps a coloured polygon over the area for the whole warning, so polygons on later days say nothing about timing. The day each statement covering the issue day was issued is compared with the issue day, and the earliest decides: an earlier day is Before (the FGS gave notice, and the table says how many days) and the same day is Same day.",
        "If no polygon covered the issue day but one covered a later day the warning was in force, it is Later days only: the FGS caught up, or the impact came after the warning. If none covered any day it is Not covered.",
        "A Very Low polygon covers a great deal of England, so you choose how serious a polygon must be to count. The table and chart show all four levels side by side for the period and kind of warning you chose.",
        "Select a warning to list the statements behind it: when each was issued compared with the warning, whether it covers the issue day or a later one, the source, the risk, and whether it overlaps the area or reaches it through the parent alert."
      ),
      read = c(
        "Covered on the issue day is Before plus Same day. The share covered Before is the closest to saying the polygons gave notice.",
        "Expect the share covered Before to fall as the polygon must be more serious: High polygons are rare.",
        "Days are compared, not hours, because statement and message times are not held in one zone. The Timing column in the statement list gives the hours between them."
      ),
      limits = c(
        "Not covered is a disagreement between two forecasts of a different kind, not a missed forecast: the FGS forecasts risk across regions and the Environment Agency warns for particular rivers and coasts.",
        "Polygons that had no warning under them are not counted. This shows how often warnings were covered, not how often polygons were followed by warnings.",
        "A warning open for over 30 days is treated as having lost its end message and counts only for its first day. A span is capped at 60 days."
      )
    ),

    list(
      id = "warning-areas", title = "Warning areas: how people are counted", where = "Warning areas",
      answers = "How many people and households live inside each flood warning area and flood alert area, and how many of them are in a High or Medium band for flooding from rivers and the sea?",
      tables = c("ea_area_exposure", "ea_area_overlaps", "ea_area_coverage", "constituency_flood_exposure", "ea_area_sites", "ea_area_geographies"),
      steps = c(
        "Notebook 33 places every address in England as a point and gives it its share of the Census 2021 output area's people and households. Notebook 35 then finds which warning and alert area boundaries contain each point.",
        "Each point carries the rivers and sea band (NaFRA2) and Flood Zone at its position, so an area's people can be split by band. At risk means High or Medium.",
        "Areas of one kind overlap. Gross counts everyone inside the area. Unique counts only people in no other area of that kind. Split shares each person equally between the areas they are in, so split figures add up to the true total.",
        "The risk score in the table is the people-weighted average of the 100 m cell scores inside the area, so an area where many people live in flooded, deprived or critical cells scores high and an area of mostly dry land scores low. The detail page also gives the highest single cell. It is blank until job 35 has been run with the grid built.",
        "The coverage panel counts every person once and shows how many of those in a High or Medium band sit in no warning area, and in no alert area. The constituency view gives the same split for each constituency."
      ),
      read = c(
        "Warning areas and alert areas are counted against their own kind. Do not add a warning area figure to an alert area figure.",
        "Share at risk is the share of the area's people in a High or Medium band, not the chance of flooding."
      ),
      limits = c(
        "Rivers and the sea only. Surface water is not counted in the bands: the Environment Agency does not warn for it. The Target Area page shows it apart, as context.",
        "Until AddressBase Premium is available the points come from the National Statistics UPRN Lookup, so counts are of addresses, not of buildings or businesses, and England only.",
        "The figures are restricted. Small counts are shown as they are held; treat them with care before sharing."
      )
    ),

    list(
      id = "target-area-panels", title = "Target Area page: what each panel shows", where = "Target Area",
      answers = "What does each panel on the Target Area page and the Target Areas table show, and where does its figure come from?",
      tables = c("ea_area_exposure", "ea_area_sites", "ea_area_geographies", "ea_area_nafra_bands", "ea_area_neighbourhoods"),
      steps = c(
        "Target Area Summary, under Current Situation, is the short version: people, vulnerability, the five highest critical sites, what is in force now, the five-day forecast over the area, the NaFRA2 bands on a map and the spread of 100 m risk scores. The warning and alert links on the Overview open it, and it links on to this page. The signed up for flood warnings figure is a placeholder until that data is held.",
        "On the summary map the bands are the NaFRA2 polygons clipped to the area (notebook 39, run weekly when the areas change). Until notebook 39 has been run for an area the map shows 100 m squares coloured by band instead, and says so.",
        "Download a one-page brief on the Target Area page for a printable page of the figures, the band split, the critical sites in a High or Medium band, who responds and the constituencies. It is a PDF, ready to print or send, and is marked restricted.",
        "Select an area for its figures, the 100 m grid inside it, its people by band, the named critical sites in a High or Medium band, and the areas that share people with it.",
        "Linked gauges on the Target Area page lists every Observed flood warning threshold that notebook 28 linked to a gauge for the area, with the gauge's newest level, how far below or above each threshold it is, the trend and a status. Select a gauge name to open River levels and flows at that gauge's station with the thresholds drawn. A reading older than three hours is shown as no recent reading.",
        "Warning issue history on the Target Area page lists every alert or warning issued for the area, from the warning episodes table (notebook 25): how many in the last 12 months and in all, how many reached a severe warning, the median time in force, a month by month chart and each episode with when it was issued, when it ended and its highest level. An episode open for over 30 days is marked, because it most likely never received its end message.",
        "On the Overview map, tick Risk grid and zoom in to street level: each 100 m cell is coloured by its risk score, the rivers and sea band weighted by people, deprivation and critical sites. Only the cells in view with a score at or above the slider are read, the highest first, up to a cap.",
        "Who responds lists the police forces, fire and rescue authorities, combined authorities, districts, counties, constituencies and regions the area lies in. Every address point carries each of these codes from the National Statistics UPRN Lookup, so the area's people are split among them. Each table adds up to the area's people. Fire and rescue authorities and combined authorities are not in that lookup, so they are reached another way: the fire authority from the boundary file, through the output area each address is in, and the combined authority from the district it is in. Combined authorities cover only part of England, so that table can add up to less than the area's people. Wards are in the export only.",
        "This section and its table are called Target Areas. The Issued, last 12 months column counts the alerts and warnings issued for each area in the last year, from the warning episodes (notebook 25). The Under the current forecast panel adds up the people in the areas that sit under a risk polygon: one range for warning areas and one for alert areas. It counts everyone in each whole area, so the real number reached is lower, and it is a floor and a ceiling because areas of one kind overlap.",
        "Who is vulnerable on the Target Area page counts three things from Census 2021 (tables 45, 37 and 38): households with no car or van, people in bad or very bad health, and people whose day-to-day activities are limited a lot. They are shared out to the addresses of each output area, then added up for the area, in total and inside a High or Medium band. They are estimates for an area, not counts of named people.",
        "Surface water (context) on the Target Area page counts people by the Environment Agency's surface water band, from notebook 30 and the same address points. It is a different hazard from the rivers and sea bands, from a different dataset, and warning areas are not issued for it, so it is shown apart and is never added to the rivers and sea figures. The surface water map has no Very Low band, so that row is zero."
      ),
      read = c(
        "Each panel says what it counts. A figure from one panel is not added to a figure from another, and surface water is never added to the rivers and sea bands.",
        "The panels that count people use the same four views as the card on how people are counted: gross, unique, split and shared."
      ),
      limits = c(
        "The table under the current forecast is approximate. It counts everyone inside each whole area that sits under a risk polygon, so the true number of people reached is lower.",
        "Vulnerability counts (no car or van, bad health, activities limited a lot) come from Census 2021 and are shared out to addresses, so they are estimates for an area."
      )
    ),
    list(
      id = "rapid-flood-guidance", title = "Rapid Flood Guidance", where = "Rapid Flood Guidance",
      answers = "Is rapid flooding guidance in force, where are its polygons, and how many people, households and critical sites lie under them?",
      tables = c("rfg_updates", "rfg_polygons", "rfg_checks", "rfg_polygon_exposure", "rfg_polygon_constituencies", "rfg_polygon_areas", "rfg_polygon_sites"),
      steps = c(
        "Notebook 36 asks the Flood Forecasting Centre for the latest rapid flood guidance on every poll, all day, and stores each new or modified update. When no guidance is current it stores that too, so the history shows when guidance started and stopped.",
        "Notebook 37 then counts the address points inside each valid polygon: people, households, over 65s, the rivers and sea band, and the Census vulnerability counts. It also finds the constituencies, warning areas, alert areas and critical sites each polygon reaches.",
        "The Overview shows a banner while guidance is in force, the forecast map can show its polygons, and an area or constituency under it carries a note."
      ),
      read = c(
        "A guidance polygon is a broad area where heavy showers may cause rapid flooding somewhere inside it. The people and households counted are everyone who lives in the area, not those expected to be flooded, and a single polygon can hold millions of people. The High or Medium band figure is the better guide to where flooding is most likely.",
        "The updates table grows only when guidance changes, so on a quiet feed its newest row can be weeks old. The page also says when the polling job last checked the feed, from a one-row record the job overwrites every run (about every 15 minutes). If that time is over an hour and a half old, the polling job may not be running.",
        "A polygon is valid while it is still in force. The polygons of past updates have expired or been withdrawn, so they are marked no longer valid. They are counted and shown for the record, in grey on the map, so the history has people under it. The Overview banner, the forecast map layer and the notes on Target Area and constituency pages use only polygons that are still valid, and guidance whose polygons have all expired is not treated as in force.",
        "A person inside two areas of one kind is in both area rows, so the area rows should not be added together. The polygon rows are the distinct counts."
      ),
      limits = c(
        "Counted from address points, shared out from Census output areas, so a polygon of a few streets is an estimate.",
        "Rapid flood guidance is short lived. An update is superseded when a newer one, or a no-guidance state, is stored.",
        "The figures are restricted. Small counts are shown as they are held; treat them with care before sharing."
      )
    ),

    list(
      id = "gauge-value", title = "Gauge value: what each gauge stands behind", where = "Gauge value",
      answers = "Which gauges stand behind the most expected flood damage, and how much of that would be lost if the gauge were not there to drive its warnings?",
      tables = c("economics_assumptions", "ea_area_exposure", "ea_fw_threshold_gauge_links"),
      steps = c(
        "Every Observed flood warning threshold that notebook 28 linked to a gauge belongs to a flood warning area. The areas a gauge's thresholds drive are the areas it stands behind, and each area has an indicative expected annual damage (see the economics card).",
        "Gross is the full value of every area the gauge drives. Split shares each area's value equally between the gauges that drive it, so split figures add up to the total. The view ranks gauges by split, largest first. Select a gauge to see its areas."
      ),
      read = c(
        "Rank by split. Gross counts an area once for each gauge that drives it, so gross figures should not be added across gauges.",
        "A gauge with a large gross and a small split shares most of its areas with other gauges. A large only gauge for figure marks a single point of failure for those areas.",
        "The EA area filter keeps the gauges with at least one linked area in that EA area. Each gauge keeps its whole value, so it shows the same value on every filter and can include areas in other EA areas."
      ),
      limits = c(
        "Value behind a gauge says what depends on it. It does not show that the gauge prevents that damage, and it does not value the quality of its data.",
        "Only areas with thresholds that notebook 28 linked to a gauge are attributed, so the total across gauges is less than the national total. The worked example and the other cautions are on the Economics research page under Help."
      )
    ),
    list(
      id = "economics-assumptions", title = "Economics: assumptions and how to change them", where = "Gauge value",
      answers = "Which numbers sit behind the expected annual damage, which of them are documented and which are judgements, and how does someone change them?",
      tables = c("economics_assumptions"),
      paragraphs = c(
        "The expected annual damage is indicative. It is households in each rivers and sea band, times the band's annual probability, times the damage to one household in one flood event, times a price uplift, added up over the four bands. Low, central and high versions are worked out together, so the range is wide on purpose. The full working, with sources, is on the Economics research page under Help."
      ),
      steps = c(
        "Every number in that sum is in one small table, economics_assumptions (notebook 38): the probability of each band, the damage per household, and the price uplift. The basis line under each figure shows the central values in use.",
        "To change a value, update its row in the table in Databricks and set the source and price year beside it. The app picks the change up within a couple of minutes, with no deployment.",
        "To try figures without changing anything, use Try your own damage figures on the Target Area page, the Target Areas table or the Gauge value view. They apply to your session only, and every figure and download says they are your own."
      ),
      read = c(
        "The band edges are the Environment Agency's definition and are documented. The probabilities inside the bands, the damage figures and the uplift are judgements, with their sources stated on the Economics research page.",
        "Until all three damage rows are set, the app uses provisional planning values and says so beside every figure."
      ),
      limits = c(
        "No flood depth, property type or property value is used, only the band a household sits in. Only residential households are counted.",
        "The price uplift does not apply to the provisional figures or to figures typed into the app, which are taken as they stand."
      )
    ),
    list(
      id = "hydrometrics", title = "Hydrometrics", where = "Hydrometrics",
      answers = "What have river levels, flows and rainfall been doing at the Environment Agency's gauges?",
      tables = c("ea_rt_measure_register", "ea_rt_readings_all", "ea_rt_readings_bronze", "ea_rt_measures_mapped", "ea_fw_threshold_gauge_links"),
      steps = c(
        "The measure register lists every measure: a level, flow or rainfall series at a station. Where the telemetry mapping has matched a measure, a rain gauge the API calls only \"Rainfall station\" takes its real name, and the label carries its WISKI and FFFS ids, so you can search by either. The five drop-downs (EA area, river, parameter, station and FFFS ID) narrow each other, so a choice never leads to an empty list. Pick an FFFS ID, the key the thresholds use, to go straight to that gauge's measures; a gauge with two measures of one kind (a rain gauge's instantaneous and total readings, or a tide gauge in two datums) shows both.",
        "Choose up to eight measures and how far back to look, from 1 day to everything held. Readings are fetched only for those measures and that window, from one series that joins the daily archive to the live tail.",
        "Up to about 15 days every reading is drawn. Beyond that the warehouse summarises each measure to about 1,500 points, so a long window stays quick: level and flow are the mean of the readings in each point, and rainfall is the total. A short window shows the detail.",
        "Each unit gets its own panel, because metres and cubic metres a second do not share an axis.",
        "The dashed line is midnight at the end of the last archived day. The shaded band to its right is the live tail, which the daily archive has not yet picked up.",
        "Tick \"Show flood warning thresholds\" to draw a red dashed line across the panel for each Observed flood warning threshold linked to a chosen measure (notebook 28). A line is in the measure's own unit: where the thresholds file gave it on another datum, notebook 28 has moved it to the gauge's datum, and the label says so. The label is the file's label description prefix and the target area id, for example RES FW 065FWF3007. Tick \"Only the RES thresholds\" to hide the others (the RES level is where impacts are expected). Thresholds are restricted, so the app needs access to that schema; without it, or before notebook 28 has run, the tick says they are not available."
      ),
      read = c(
        "Times are UTC. Hover for the value of every line at that time.",
        "The text under the chart gives the number of readings, how many are archived and live, and how old the newest is.",
        "Not tied to the forecast: nothing here depends on the statement or day pickers. The Nations filter does not apply."
      ),
      limits = c(
        "These are readings as the real-time API supplies them, unchecked. They are not quality-controlled and are not a record of flooding.",
        "Only the first 500 measures matching the filters are offered. Narrow by river or station to find the rest.",
        "Uses Environment Agency flood and river level data from the real-time data API (Beta), under the Open Government Licence."
      )
    ),
    list(
      id = "threshold-board", title = "River and Tidal Levels", where = "River and Tidal Levels",
      answers = "What are the gauges linked to flood warning thresholds reading now, which way are they moving, and how close are they to a threshold?",
      tables = c("ea_fw_threshold_gauge_links", "ea_rt_latest", "ea_rt_readings_all", "ea_rt_measure_register", "ea_area_exposure"),
      steps = c(
        "Notebook 28 links each Observed flood warning threshold to the gauge measure that records it. The page reads those links with the newest level of each linked gauge, from the live feed. Everything on it is observed: there are no forecast levels.",
        "Each gauge is one row. Its threshold is the nearest to the level: for each warning area the lowest Response threshold is used, because that is the level at which impacts are expected, or the lowest of any kind where there is no Response threshold.",
        "Headroom is the threshold minus the newest level, in metres. Because it is a difference on one gauge, it needs no datum. Close means within the distance you choose.",
        "Trend compares the newest level with the average two to four hours earlier. A level rising by more than 0.01 metres an hour is rising.",
        "The last 24 hours is the hourly level as a small line, with the threshold dotted when it falls inside the range, and the highest level in that time beside it.",
        "A gauge is tidal when the register gives its measure a tidal qualifier. Choose River, Tidal or both. Select a gauge name for its readings and thresholds in full.",
        "The Target Area is the flood warning area the nearest threshold belongs to, linked by its id, with a count of any others. In force now is the severest alert or warning the Environment Agency feed has in force for any of the gauge's areas."
      ),
      read = c(
        "At or above means the newest level is at or over the threshold used. It does not mean a warning has been issued.",
        "Observed at is the time of the newest reading, in UTC. The file you export carries the measure's own id and the area's id."
      ),
      limits = c(
        "Only gauges whose thresholds notebook 28 could link appear. A threshold whose unit disagrees with the gauge's is never linked, so some gauges are missing.",
        "A reading older than three hours is left out, because a stale level would give false comfort. The number of gauges shown is given above the table.",
        "The tidal and river split depends on the qualifier in the register. A gauge with no qualifier is treated as a river gauge.",
        "The thresholds are in the restricted schema, so the app needs access to it."
      )
    ),
    list(
      id = "constituency-exposure", title = "Constituency exposure", where = "Constituency exposure",
      answers = "Which constituencies have the most people at risk from rivers and the sea that no warning area covers, and what is in force or possible there now?",
      tables = c("constituency_flood_exposure", "constituency_sites", "constituency_flood_situation", "flood_warnings_current", "fgs_ea_area_intersections", "ea_area_constituency_lookup", "ea_warning_episodes"),
      steps = c(
        "Each address point carries its parliamentary constituency, so the people in a High or Medium rivers and sea band are counted per constituency, and so are those who are in a flood warning area or a flood alert area. The gap is the people at risk who are in none.",
        "In force now counts the severe flood warnings, flood warnings and flood alerts the Environment Agency feed has in force in areas linked to the constituency.",
        "Potential counts the flood warning and flood alert areas that lie under a risk polygon in the latest Flood Guidance Statement, at or above the risk you choose. It means a warning could be issued there. It is not a prediction that one will be. An area already in force is listed as in force and not again as potential.",
        "An area is linked to a constituency when at least the app's minimum share of it lies inside (the same rule as the MP warning contacts), so an area that spans two constituencies counts in both.",
        "Select a constituency for its detail, and for a one-page PDF brief: the MP, the figures, what is in force, the potential areas, the five day forecast, the critical sites in a High or Medium band and the warning history."
      ),
      read = c(
        "Tick the filter to show only constituencies with something in force or potential.",
        "The gap is measured against flood warning areas or flood alert areas, as you choose. Warnings are not added to alerts."
      ),
      limits = c(
        "Rivers and the sea only: surface water is not counted.",
        "The critical sites come from the interim sources until AddressBase Premium is available, so the counts are of the sites those sources hold.",
        "England only. The figures are restricted."
      )
    ),

    list(
      id = "rain-gauges", title = "Rain gauges", where = "Rain gauges",
      answers = "How much rain has each gauge caught in the last hour, 12 hours and 24 hours, and where is it falling?",
      tables = c("ea_rt_measure_register", "ea_rt_readings_all", "ea_rt_latest", "ea_rt_measures_mapped", "ea_rain_reference"),
      steps = c(
        "One query returns every rainfall measure that has a position, its newest reading, and its rainfall over the past 1, 12 and 24 hours. The totals add up the readings in each window.",
        "A gauge can report both 15-minute totals and instantaneous readings. It is drawn once, on its totals.",
        "Each gauge is a circle coloured by its total for the window you choose, in six bands from the palest (almost nothing) to the darkest (the heaviest). The legend gives the bands in millimetres, which differ by window because an hour's rain is smaller than a day's.",
        "Click a gauge for its name, its station reference and FFFS and WISKI ids where the telemetry mapping holds them, its latest reading and when it was taken, the three totals, and how many of the expected readings it reported in 24 hours. Use Find a gauge to fly to one by name, station or FFFS ID.",
        "Clicking a gauge adds it to a bar chart of its past 24 hours beside the map: the rain in each hour, or in each 15 minutes if you switch the bars. You can chart up to six gauges, one panel each on the same scale so they compare; click more to add, remove one in the Charted gauges box, or press Clear. Adding a seventh drops the oldest. Finding a gauge charts it too. One query fetches the charted gauges' readings when the set changes, and switching the bar width does not fetch again.",
        "Under the 24-hour chart, the first gauge you chart is also drawn for a period so far: its running total against the HadUK-Grid reference lines for the same days. Choose a month, 3 months, 6 months or the water year (October to September), and the month it starts in. The period's rain comes from the gauge's own real-time readings, summed over rain days from 09:00 to 09:00 UTC; a day counts only with 95% of its 96 readings, and the line stops at the first day that falls short, so a gap is never read as a dry spell. The box above the chart overrides this: short days then count (a day with no readings as no rain), the line carries on dotted, the total is shown as a minimum and it is not compared with the lines. The grey bands are HadUK-Grid at the gauge's 1 km cell: the darkest holds the 10% to 90% range of every complete year, the middle the 5% to 95% range, the lightest the lowest to the highest year. The dashed line is the 1991 to 2020 mean. A gauge is matched to its cell by its WISKI ID, so a gauge without one has no comparison."
      ),
      read = c(
        "A grey gauge has had no reading for three hours. Its last reading is in the popup, but it is not counted as dry.",
        "\"No readings\" in a total means the gauge sent nothing in that window. It is not the same as 0.0 mm, which means it reported and caught nothing.",
        "A total over fewer readings than expected is probably low. The line at the foot of the popup says how many arrived.",
        "Times are UTC. Not tied to the forecast: the statement and day pickers and the Nations filter do not apply."
      ),
      limits = c(
        "These are readings as the real-time API supplies them, unchecked. They are not quality-controlled and are not a record of rainfall.",
        "Every rainfall gauge in the register is shown, whether or not the telemetry mapping gives it an FFFS ID; the summary line says how many have none. Some stations are given only as an Ordnance Survey easting and northing, and these are placed from it. A gauge with no position at all cannot be drawn, and the summary line says how many there are.",
        "A single reading below zero or over the limit cannot be rain. The limit starts at 100 mm and you can change it in the box above the map. Readings over it are left out of every total, and the popup says how many were ignored.",
        "A gauge is suspect when it sent such readings, or when its total is more than any UK gauge has recorded (over 80 mm in an hour, 200 mm in 12 hours or 300 mm in 24 hours). A suspect gauge has a dashed outline, its popup says why, it is not counted as the wettest or as having rain, and a tick box hides it. This is a guard against faulty data, not a quality control of the gauge.",
        "The comparison for a period sets a gauge against HadUK-Grid, not against its own record. HadUK-Grid is interpolated from rain gauges, many of them these, so a gap between the two can be the gauge or the grid. The reference lines are rebuilt by job 44 after each HadUK-Grid release, so they can lag the calendar by a month or more. The readings archive holds only some months, so a longer period can start before the archive does; the line then stops at its first day, and the override shows what the archive does hold.",
        "Uses Environment Agency flood and river level data from the real-time data API (Beta), under the Open Government Licence. HadUK-Grid is Met Office data under the Open Government Licence."
      )
    ),

    list(
      id = "radar-rain", title = "Intense rain on the radar", where = "Rivers and rain, Raining now (new look only)",
      answers = "Where is the radar showing intense rain, is it staying put or passing over again, and which target areas are under it?",
      tables = c("radar_pictures", "radar_clusters", "radar_cluster_areas"),
      steps = c(
        "Notebook 45 reads the Met Office radar picture for every 15 minutes, on a 1 km grid. A picture appears about 5 minutes after its time.",
        "An intense cell is at least 4 square km with 10 mm an hour or more, and three times heavier than the rain around it. Cells within 15 km of each other are joined into a cluster, and each cluster is matched to the picture before so that it can be followed.",
        "For each cluster it adds up the radar rain on the wettest spot over 3 hours, and lists the flood warning and alert areas beneath."
      ),
      read = c(
        "Staying put means the same spot has kept having intense rain. Passing over again means it has come back to a spot after a gap. Moving through is everything else.",
        "With the map on Both, the rain gauges use the same colours as the radar, so a dot that stands out is a gauge that disagrees.",
        "An arrow shows where the rain has been heading. It is not a forecast. Times are UTC."
      ),
      limits = c(
        "Radar is an estimate. It reads too high in hail and can read too low over hills, and nothing here corrects it. In totals, rates over 100 mm an hour count as 100.",
        "The limits that define a cell have not yet been tested against known floods, and radar shows intense rain, not its cause.",
        "Pictures are 15 minutes apart, so short bursts can be missed. The feed is open data, not an operational service, and it can be late or stop.",
        "Contains Met Office data, British Crown copyright, under the Creative Commons Attribution-ShareAlike 4.0 licence."
      )
    ),

    list(
      id = "catchment-rain", title = "Forecast and observed rain", where = "Rivers and rain, Forecast and observed (new look only)",
      answers = "Did the catchments of our river gauges get the rain that was forecast, how did the forecast change from run to run, and how good has it been over a year?",
      tables = c("gauge_catchments", "gauge_catchment_cells", "catchment_rain_observed", "catchment_rain_forecast", "catchment_rain_forecast_runs", "rain_map_observed", "rain_map_forecast", "ea_rt_readings_all", "ea_rt_measure_register"),
      steps = c(
        "Notebook 46 traces the land draining to each river gauge from the Environment Agency's flow lines. It covers England; the rain is worked out for Cumbria only for now.",
        "Notebook 47 reads every run of the Met Office's 2 km UKV forecast and averages its rain over each catchment.",
        "Notebook 48 works out the rain that fell on each catchment in each hour, from the rain gauges, with the nearest counting most. Where no gauge within about 12 km has reported, it uses the radar.",
        "\"A day ahead\" is the newest run that had arrived 24 hours before the time shown. In the year's record it is the 03:00 run of the same day, for the 24 hours from 09:00."
      ),
      read = c(
        "\"About as forecast\" means within 3 mm or 20 per cent, whichever is larger.",
        "The maps show rain in 2 km squares, smoothed between them, and paler outside the catchments. The dots are rain gauges in the same colours, and the figure in the corner is the average over the catchment outlined.",
        "In the chart of every run, a block is as wide as the forecast's own time step: an hour up to 54 hours ahead, 3 hours beyond that.",
        "Several gauges can share nearly the same catchment. The headline and the list count them once. The table shows them all.",
        "Times are UTC."
      ),
      limits = c(
        "A catchment with few gauges, or with high ground above them, can have more rain than the figures show. The page gives the number of gauges and what the radar made of it.",
        "No hydrologist has checked the outlines. \"Checked\" means the area is within 10 per cent of the published one. Doubtful outlines are left out of the headline and the list.",
        "Between the gauges, the map of what fell is an estimate. A burst that no gauge caught is not on it.",
        "An average hides a burst over one part of a catchment, and one forecast does not say how sure it is.",
        "The year's record needs notebooks 47 and 48 to have been run over the past year. The page says how many days it holds.",
        "Forecast and radar: Met Office, British Crown copyright, under the Creative Commons Attribution-ShareAlike 4.0 licence. Gauges and flow lines: Environment Agency, Open Government Licence."
      )
    ),

    list(
      id = "river-network", title = "River network", where = "Rivers and rain, River network (new look only)",
      answers = "Where along a river are the levels high, which gauges are at or above their threshold, and what feeds each one?",
      tables = c("gauge_catchments", "river_diagrams", "ea_rt_readings_all", "ea_rt_measure_register", "ea_fw_threshold_gauge_links", "catchment_rain_observed"),
      steps = c(
        "Notebook 46 traces which gauge each gauge leads to, and the land it drains, from the Environment Agency's flow lines.",
        "The Eden is placed by hand. Notebook 46 lays out the other rivers: the main river as one line, with each tributary above it when it joins from the left bank, looking downstream, and below it when it joins from the right.",
        "Before drawing, the app checks every stored link against the diagram. If one differs it says which, and draws nothing.",
        "Levels are read every 15 minutes from the real-time readings. The page ends at the newest quarter of an hour that half of the gauges have sent.",
        "The threshold is the lowest flood warning threshold linked to the gauge by notebook 28, chosen in the same way as on River gauges."
      ),
      read = c(
        "White is below the threshold, amber is within 0.3 m of it, red is at or above it. Grey has no threshold linked. A dashed ring has sent nothing in three hours, so its level is not known.",
        "Choose a gauge to light the rivers that feed it and see how much of its land has a gauge.",
        "The level charts have their own scales. Compare when each was highest, not how high the lines are.",
        "Times are UTC."
      ),
      limits = c(
        "It gives no travel time and no forecast. It does not say when high water will reach the next gauge.",
        "Streams with no gauge are not drawn. The land they drain is given as one figure for each gauge.",
        "It covers the rivers of England that have at least three gauges to draw. Rainfall is given only for the gauges of Cumbria.",
        "A diagram laid out by notebook 46 shows no more than 24 gauges. Of gauges close together it keeps one, and then those that drain the most land. It does not look at which have a threshold.",
        "A few thresholds may be measured from a different zero than the level, which would put them at the wrong height.",
        "No hydrologist has checked the links or the areas. Readings are not quality controlled. Experimental, not for use in an incident.",
        "Gauges and flow lines: Environment Agency, Open Government Licence. The rain may include Met Office radar data, British Crown copyright, under the Creative Commons Attribution-ShareAlike 4.0 licence."
      )
    ),

    list(
      id = "watchlist", title = "My watchlist", where = "My watchlist",
      answers = "What is happening to the target areas, constituencies and critical sites I follow?",
      tables = c("flood_warnings_current", "fgs_ea_area_intersections", "constituency_flood_situation", "ea_area_sites", "ea_warning_episodes"),
      steps = c(
        "Choose Watch on a Target Area page, on a constituency (the Constituency Situation briefing or the Constituency exposure detail) or on a critical site in the Target Area list. The item joins your list.",
        "A target area shows the level in force now (severe flood warning, flood warning, flood alert or nothing), the worst forecast risk over the five days of the latest statement with the day it starts, and what changed in the last 24 hours.",
        "The 24 hour change comes from the Environment Agency's own times. A warning or alert raised in the last 24 hours is New. One whose level changed in the last 24 hours says Level changed: the feed does not say whether it rose or fell. One that ended in the last 24 hours, from the warning episodes, says Withdrawn.",
        "A constituency shows its worst forecast risk and the day, the warnings and alerts in force inside it, and whether the forecast risk rose or changed against the previous statement. That is a comparison between two statements, with the issue time shown, and not a comparison with yesterday.",
        "A critical site has no warning of its own. It shows the status of the target area it lies in (the highest where it lies in more than one) and its own rivers and sea band."
      ),
      read = c(
        "Your list is kept in this browser, on this device. It is not saved in the warehouse and nobody else can see it, so it does not follow you to another browser, and clearing the browser's site data clears it.",
        "Items are listed in the order you added them. Choose Watching on any star, or the star in the table, to remove one."
      ),
      limits = c(
        "A site's rows read the restricted critical sites table, so the page is restricted in the same way as the Target Area page.",
        "A constituency that is not in the latest statement, or a site that is no longer in the sites table, says so in place of a status."
      )
    ),

    list(
      id = "compare", title = "Compare constituencies", where = "Compare constituencies",
      answers = "How do two constituencies differ, now and underneath?",
      tables = c("constituency_flood_situation", "constituency_flood_exposure", "flood_warnings_current", "fgs_ea_area_intersections", "ea_warning_episodes"),
      steps = c(
        "Choose two different constituencies. A forecast strip shows the risk for each of the five days of the latest statement, with the time the statement was issued.",
        "The first table is what moves with the forecast: the highest risk, whether it rose or changed against the previous statement, the severe flood warnings, flood warnings and flood alerts in force, and the target areas under a forecast risk polygon that could still become warnings.",
        "The second table is the baseline and does not change with the forecast: people in a High or Medium NaFRA2 band for rivers and the sea, the share they are of the population, those in no flood warning area, and the critical sites in a band.",
        "The third table is the history: warnings and alerts issued in the last 12 months, and how many were severe. The last column is the second constituency minus the first."
      ),
      read = c(
        "Read the first table for what to act on today. The baseline tells you how exposed each place is when nothing is forecast."
      ),
      limits = c(
        "The change is against the previous Flood Guidance Statement, not against yesterday.",
        "The baseline is built by hand from NaFRA2, so it holds until NaFRA2 is rebuilt. A figure the pipeline has not produced reads not available.",
        "The critical sites figures read the restricted sites table."
      )
    ),

    list(
      id = "replay", title = "Event replay", where = "Event replay",
      answers = "What was in force over a past event, and what had the forecast said by then?",
      tables = c("ea_warning_episodes", "fgs_statements", "fgs_constituency_intersections", "ea_named_events"),
      steps = c(
        "Choose a constituency, or the whole country, then a Met Office named storm or a custom window of up to 30 days. A storm's window runs from five days before its impact to five days after, because each statement looks five days ahead and responses can lag.",
        "Drag the time slider, or press play, to step through the window every six hours. The panel shows how many severe flood warnings, flood warnings and flood alerts were in force over the constituency, and which target areas they were for.",
        "The same panel gives the forecast then current: the newest statement issued at or before that time, its risk for that day and its worst risk over its five days.",
        "For the whole country the panel counts every alert and warning in force, and a map draws the target areas in force over the risk polygons of the newest statement for that day. The forecast risk figures are left blank in the table, because a risk for the country has no single value.",
        "The chart shows the three counts over the whole window with the chosen time marked. Every step is in the table, and Download as CSV takes it away."
      ),
      read = c(
        "Read the forecast against what followed: a statement that said Medium for a day, and the warnings that were in force on it."
      ),
      limits = c(
        "The alerts and warnings are the episodes the pipeline kept, by the times they were raised and withdrawn. An episode the feed never closed is left out.",
        "The forecast is the highest risk over the parts of the constituency the statement's polygons touch, as the pipeline stored it. A statement the pipeline did not keep is missing, and the panel says so.",
        "The national map draws a statement's polygons for the day the step falls on, so a step more than five days after the newest statement, or before any, shows no polygons.",
        "Times are UTC, and a statement's day is its calendar date in UTC."
      )
    ),

    list(
      id = "saved-views", title = "Saved views", where = "Overview",
      answers = "How do I get back to the page and filters I use most?",
      tables = character(),
      steps = c(
        "Choose Saved views in the header, type a name and choose Save. The page you are on and every filter on it are saved, in the same way Copy link saves them.",
        "To go back, open Saved views and choose the name. The page opens with the same tab and filters.",
        "Choose Delete beside a name to remove it."
      ),
      read = c(
        "Your list is kept in this browser, on this device. It is not saved in the warehouse and nobody else can see it, so it does not follow you to another browser, and clearing the browser's site data clears it. Up to 30 views are kept, newest first."
      ),
      limits = c(
        "A saved view stores the state on the server as a short link, like any Copy link. It restores filters, not the data: it shows the data as it is when you open it, not as it was when you saved.",
        "A link made on one copy of the app does not open on another."
      )
    ),

    list(
      id = "health", title = "Pipeline status and the banners", where = "Header",
      answers = "Can I trust what I am looking at?",
      tables = c("pipeline_health", "data_sources", "job_runs"),
      steps = c(
        "The pipeline writes one row per check of its own outputs, and an overall row. Each check reads ok, info, warn or fail. Info is worth knowing and is not a problem.",
        sprintf("The checks are: the age of the newest statement (warn after %s hours, fail after %s); the age of the situation table, which proves the polling chain ran (%s hours); the age of the warnings ingest (%s hours); MP details (warn after %s days, fail after %s); and whether the statements are all intersected, whether warnings match a constituency, and whether MPs match.",
                th$health_fgs[1], th$health_fgs[2], paste(th$health_chain, collapse = " and "),
                paste(th$health_warnings, collapse = " and "), th$health_mp[1], th$health_mp[2]),
        sprintf("A further check watches the live river and sea readings the pipeline keeps for every site. It warns when the newest reading is over %s hour old, and it never fails, because a stale feed is usually a bad spell at the Environment Agency and must not fail the run that carries the forecast and warnings alerts.", th$health_live),
        sprintf("Two completeness checks fail if there are fewer than %s constituencies or fewer than %s MPs.", th$min_constituencies, th$min_mps),
        "The badge in the header shows the overall result. Click it for every check.",
        "Under the tabs, a Data as of line says which data the open view is built from and when it was built, for example the NaFRA2 snapshot behind the flood risk bands. A source that should refresh on a schedule is marked late or overdue. The Data health page, under Help, lists every recorded source with its age, counts the rows in each table the views read, and names the areas with no NaFRA2 bands.",
        "The Data health page adds a Job runs table for the long jobs (30, 33, 34, 35 and 39): the latest run of each, how long it took, when it last succeeded and how it ended. A run still marked running after 12 hours is shown as Did not finish, because the job stopped without recording its end."
      ),
      read = c(
        sprintf("The red or amber banner appears when a check is failing or needs attention. It also appears when the health table has not updated for %s hours, which means the pipeline may have stopped: nothing ran, so nothing failed.", s$stale_hours),
        "A second banner names any pipeline table that does not exist yet, and the notebook that builds it. A view that depends on a missing table says so in words.",
        "A brief warning appears if the Databricks warehouse cannot be reached. The app retries a network failure twice before giving up.",
        "A third banner appears while a main table cannot be read. It names the data and says when what is on screen was read. The app keeps that data and tries again every minute. A view that has never had the warnings in force says Not available, not Nothing in force."
      ),
      limits = c(
        "The thresholds above are the pipeline's defaults. They are set in its config file, which this app cannot read."
      )
    )
  )

  products <- c(products, list(
    list(
      id = "previous-forecasts", title = "Previous forecast statements", where = "Previous forecasts",
      answers = "What did an earlier Flood Guidance Statement say, and where was its risk?",
      tables = c("fgs_statements", "fgs_risk_polygons", "ea_named_events", "ea_warning_episodes", "ea_flood_warning_areas", "ea_flood_alert_areas"),
      steps = c(
        "To look at a storm, choose a Met Office named storm. The statement list narrows to those issued from three days before its impact window to its last day, and each is marked with the storm.",
        "Pick a statement from the list, and a forecast day. The page shows that statement's headline, its map of risk polygons and its text for each flood source.",
        "A banner above the map says which statement it is and that it is history, with a link back to the current situation on the Overview. If the picked statement is the newest, the banner says that instead.",
        "Dashed outlines on the map, and a list below it, are the alerts and warnings that were actually in force on the chosen forecast day, at their highest level that day. Day 1 is the statement's own date in UTC. Untick the box above the map to hide them.",
        "Nothing on this page is mixed into the Overview. The two use different maps."
      ),
      read = c(
        "Use this page to look back at what was forecast. Use the Overview for what is happening now."
      ),
      limits = c(
        "The map shows every risk polygon of the statement and day. It has no source, matrix or threshold filters.",
        "The alerts and warnings come from the warning episodes table, by the times they were raised and withdrawn. They are not a copy of what the app showed at the time.",
        "Only storms with Met Office impact dates are listed."
      )
    ),
    list(
      id = "lrf-situation", title = "LRF Situation", where = "LRF Situation",
      answers = "What is the current flood situation for each Local Resilience Forum?",
      tables = c("lrf_boundaries", "ea_area_lrf_lookup", "flood_warnings_current", "fgs_ea_area_intersections"),
      steps = c(
        "The map shades each English Local Resilience Forum by the highest level in force inside it: severe flood warning, flood warning, flood alert, or nothing in force. Click a forum for its counts.",
        "The table lists every forum with its target areas, the severe flood warnings, flood warnings and flood alerts in force, and the potential count: target areas not yet in force that lie under a forecast risk polygon of Low or above in the latest statement.",
        "Select a forum in the table to list the target areas in force inside it, with the level and when each was raised."
      ),
      read = c(
        "Read the table from the top: it is ordered by severe flood warnings, then warnings, alerts and potential. Potential shows where the forecast is heading, not what is in force."
      ),
      limits = c(
        "A target area is counted in a forum when at least 1% of it lies inside. An area that straddles a border counts in each forum, so the forum counts can add to more than the national total.",
        "The boundaries are the ONS Local Resilience Forums for England, loaded by job 41. The release (December 2024, or the December 2017 file when the 2024 service cannot be read) is named in the Data as of line. Until that job has run the page says the boundaries are not available.",
        "Forum boundaries follow the ONS file, not the EA's own working areas, and they change when ONS publishes a new year."
      )
    )
    ,
    list(
      id = "lrf-exposure", title = "LRF exposure", where = "LRF exposure",
      answers = "How many people live inside the flood warning areas and flood alert areas of each Local Resilience Forum, and how many of them are at risk from rivers and the sea?",
      tables = c("ea_area_exposure", "lrf_boundaries", "ea_area_lrf_lookup"),
      steps = c(
        "The cards give the national totals: people inside flood warning areas, how many of them are in a High or Medium band for rivers and the sea, and the same for flood alert areas.",
        "The map shades each forum by the people in a High or Medium band inside its flood warning and flood alert areas. Click a forum for its figures.",
        "The table gives each forum's areas and people for flood warning areas and flood alert areas apart, ordered by the High or Medium people in flood warning areas. Select a forum to list its areas, how much of each lies in the forum, and the people that gives the forum."
      ),
      read = c(
        "Read a large High or Medium figure as a place with many people to reach if the area is warned, not as a count of people who will be flooded.",
        "Flood warning areas and flood alert areas overlap, so the two sets of figures are never added together."
      ),
      limits = c(
        "An area that lies in more than one forum gives each a share of its people, in proportion to the share of the area inside it. This assumes people are spread evenly over the area, which they are not, so a forum's figure on a border is an estimate.",
        "Rivers and the sea only. Surface water and groundwater are not in these counts.",
        "The people figures come from job 35 and the forum boundaries from job 41. Until both have run the page says what is missing."
      )
    )
    ,
    list(
      id = "ctyua-exposure", title = "Local authority exposure", where = "Local authority exposure",
      answers = "How many people live inside the flood warning areas and flood alert areas of each county and unitary authority, and how many of them are at risk from rivers and the sea?",
      tables = c("ea_area_exposure", "ctyua_boundaries", "ea_area_ctyua_lookup"),
      steps = c(
        "The cards give the national totals: people inside flood warning areas, how many of them are in a High or Medium band for rivers and the sea, and the same for flood alert areas.",
        "The map shades each authority by the people in a High or Medium band inside its flood warning and flood alert areas. Click an authority for its figures.",
        "The table gives each authority's areas and people for flood warning areas and flood alert areas apart, ordered by the High or Medium people in flood warning areas. Select an authority to list its areas, how much of each lies in the authority, and the people that gives the authority."
      ),
      read = c(
        "Read a large High or Medium figure as a place with many people to reach if the area is warned, not as a count of people who will be flooded.",
        "Flood warning areas and flood alert areas overlap, so the two sets of figures are never added together."
      ),
      limits = c(
        "An area that lies in more than one authority gives each a share of its people, in proportion to the share of the area inside it. This assumes people are spread evenly over the area, which they are not, so an authority's figure on a border is an estimate.",
        "Rivers and the sea only. Surface water and groundwater are not in these counts.",
        "The people figures come from job 35 and the authority boundaries from job 42. Until both have run the page says what is missing."
      )
    )
    ,
    list(
      id = "ea-area-exposure", title = "EA area exposure", where = "EA area exposure",
      answers = "How many people live inside the flood warning areas and flood alert areas of each Environment Agency area, and how many of them are at risk from rivers and the sea?",
      tables = c("ea_area_exposure", "ea_flood_warning_areas", "ea_flood_alert_areas"),
      steps = c(
        "The cards give the national totals: people inside flood warning areas, how many of them are in a High or Medium band for rivers and the sea, and the same for flood alert areas.",
        "Environment Agency areas have no map here: each target area belongs to exactly one, so the table is the whole page. Places with something in force now come first.",
        "The table gives each EA area's areas and people for flood warning areas and flood alert areas apart, with what is in force now and the potential count beside them. Select an EA area to list its areas, how much of each lies in the EA area, and the people that gives the EA area."
      ),
      read = c(
        "Read a large High or Medium figure as a place with many people to reach if the area is warned, not as a count of people who will be flooded.",
        "Flood warning areas and flood alert areas overlap, so the two sets of figures are never added together."
      ),
      limits = c(
        "Each target area is counted in the one EA area that manages it, so nothing is shared and the EA area totals add up to the national figure.",
        "Rivers and the sea only. Surface water and groundwater are not in these counts.",
        "The people figures come from job 35, and the EA area each target area belongs to from the flood area tables. If either is missing the page says so."
      )
    )
    ,
    list(
      id = "frequently-warned", title = "Frequently warned areas", where = "Frequently warned",
      answers = "Where do flood warnings and alerts keep being issued?",
      tables = c("ea_warning_episodes", "ea_flood_warning_areas", "ea_flood_alert_areas", "flood_warnings_current"),
      steps = c(
        "Choose a period (the last 12 months by default) and a kind. Flood warning areas are the default because alerts are far more common and would swamp the list.",
        "The map shades the 150 target areas issued most often, darker for more issues. An area with a thick outline is in force now.",
        "The table ranks the top 20 by issues, then by how many reached severe, and marks those in force now. Select an area name to open its Target Area page."
      ),
      read = c(
        "An issue is one episode from the message that switched an area on to the one that ended it, the same count as Warning history. A frequently warned area is not necessarily a high-risk one: it can be one that sits close to a quick-responding river or a lower threshold.",
        "Tied areas share a rank number."
      ),
      limits = c(
        "Counts are of issues, not days in force and not people affected.",
        "The history starts when the pipeline began recording episodes, so All time is not the same as every warning ever issued.",
        "Areas with no issue in the period are not listed, and areas whose boundary the warehouse does not hold are in the table but not on the map."
      )
    )
    ,
    list(
      id = "local-authorities", title = "Local authorities", where = "Local authorities",
      answers = "What is the current flood situation in each county and unitary authority?",
      tables = c("ctyua_boundaries", "ea_area_ctyua_lookup", "flood_warnings_current", "fgs_ea_area_intersections"),
      steps = c(
        "The map shades each English county and unitary authority (upper-tier local authority) by the highest level in force inside it: severe flood warning, flood warning, flood alert, or nothing in force. Click an authority for its counts.",
        "The table lists every authority with its target areas, the severe flood warnings, flood warnings and flood alerts in force, and the potential count: target areas not yet in force that lie under a forecast risk polygon of Low or above in the latest statement.",
        "Select an authority in the table to list the target areas in force inside it, with the level and when each was raised."
      ),
      read = c(
        "Read the table from the top: it is ordered by severe flood warnings, then warnings, alerts and potential. Potential shows where the forecast is heading, not what is in force."
      ),
      limits = c(
        "A target area is counted in an authority when at least 1% of it lies inside. An area that straddles a border counts in each authority, so the counts can add to more than the national total.",
        "The boundaries are the ONS December 2024 counties and unitary authorities, loaded by job 42, not the lower-tier districts. Until that job has run the page says the boundaries are not available.",
        "Boundaries change when ONS publishes a new year, and a reorganisation of local government will change the list."
      )
    )
    ,
    list(
      id = "coverage-gaps", title = "Coverage gaps", where = "Coverage gaps",
      answers = "How many people at risk from rivers and the sea are covered by no flood warning area and no flood alert area?",
      tables = c("ea_area_coverage", "constituency_flood_exposure"),
      steps = c(
        "The cards give the people in the High and Medium bands, how many of them neither a flood warning area nor a flood alert area covers, and the share that is.",
        "The band table repeats the count for each band, High to Very Low: everyone in the band, those in a warning area, those in an alert area, those in either, and those in neither.",
        "The ranking lists constituencies by the people in the chosen band that no area covers. Choose the band above it; the default is High or Medium. Download the list as CSV."
      ),
      read = c(
        "Read In neither as the people nobody would warn. A large count in a High or Medium band is a case for a new target area; a large share in Very Low is expected and matters less."
      ),
      limits = c(
        "Rivers and sea only. Surface water and groundwater are not in these counts.",
        "People are modelled on a 100 m grid, so counts are estimates and a person is placed by the grid cell, not their address.",
        "The band columns are written by job 35. Until it has been rerun the page says they are not available."
      )
    )
    ,
    list(
      id = "sites-at-risk", title = "Critical sites at risk", where = "Sites at risk",
      answers = "Which critical sites are inside a target area in force now, and which are under the forecast?",
      tables = c("ea_area_sites", "flood_warnings_current", "fgs_ea_area_intersections"),
      steps = c(
        "The map plots each critical site, coloured by the highest level in force over the target areas it lies in: severe flood warning, flood warning or flood alert. Sites in a target area not yet in force, but under a forecast risk polygon of Low or above in the latest statement, are blue.",
        "The first table counts the sites by site group and level. The second lists each site with its target area, level, when the area was raised and its rivers and sea band.",
        "Choose In force now or Forecast only to separate the two, pick a site group to narrow the list, and download the list as a CSV."
      ),
      read = c(
        "In force means a warning or alert exists now. Forecast only means none does yet. Treat the two as different questions: act on the first, prepare for the second."
      ),
      limits = c(
        "A site is counted once, at its highest level, even when it lies in several target areas.",
        "A site inside a target area is not necessarily inside the flooded part of it. The rivers and sea band says how exposed the site itself is.",
        "The sites and their positions come from job 35 (ea_area_sites), which needs the critical sites table. Until it exists the page says so."
      )
    ),
    list(
      id = "season-report", title = "Season report", where = "Reports (new look only)",
      answers = "Was this a busy season for alerts and warnings, against earlier ones, and where?",
      tables = c("ea_warning_episodes", "ea_warning_fgs_coverage", "ea_flood_warning_areas", "ea_flood_alert_areas", "ea_area_exposure", "ea_named_events", "fgs_statements", "fgs_intersections_log", "flood_warnings_log", "ea_warning_messages_history"),
      steps = c(
        "A season runs from September to August, as the named storms do. The first is the first held in full.",
        "Each alert or warning counts once, on the day it was issued, at the highest level it reached.",
        "\"Usual\" is the average of the earlier seasons held. A season still running is set against them to the same day and month."
      ),
      read = c(
        "Below a usual number of 10, no percentage is given.",
        "Print or save as PDF leaves out the menus and the buttons."
      ),
      limits = c(
        "Where the older file of messages stops before the live record begins, the page names the days with none held. Those seasons are undercounted, and so is the usual number.",
        "People are those living in the warned areas now, not then, and being in a warned area is not the same as being flooded.",
        "Target areas are redrawn and added over the years, so more warnings can mean more areas as well as more flooding."
      )
    ),
    list(
      id = "issued-forecast", title = "Issued and forecast", where = "Reports (new look only)",
      answers = "What was issued in a named storm or between two dates, where did the water come from, and what did the forecast show there that day?",
      tables = c("ea_warning_episodes", "ea_warning_fgs_coverage", "ea_flood_warning_areas", "ea_flood_alert_areas", "ea_named_events", "fgs_statements", "fgs_intersections_log"),
      steps = c(
        "It takes a named storm, with up to 14 days either side, or any two dates. It counts what was issued by day, by flood source, and by the highest risk the statement showed over each target area on the day of issue. The source is read from the target area's code. The risk is worked out by job 26, which compares each area with forecasts for its own source."
      ),
      read = c("\"Very Low, no polygon\" means a forecast was held for the day and drew nothing over the area. In the Flood Guidance Statement that is Very Low risk, the same as under a Very Low polygon. \"Not known\" means none is held, it is not worked out yet, or the target area has been withdrawn."),
      limits = c(
        "The storms and their days of impact are read from the Met Office's list. A storm with no days of impact yet is not offered. Two storms close together can share some alerts and warnings.",
        "The statement forecasts risk across regions and warnings are for particular rivers and coasts, so a warning where the risk was Very Low is a disagreement, not always a miss."
      )
    ),
    list(
      id = "messages", title = "Warnings and messages", where = "Explore",
      answers = "Which alerts and warnings were issued, when did each change, and what did each message say?",
      tables = c("flood_warnings_log", "ea_warning_messages_history", "ea_warning_episodes", "ea_warning_fgs_coverage"),
      steps = c(
        "This page is in the draft of the new look only. Every message lists each time an alert or warning was issued, changed level, changed its wording or ended, by day. Open one to read it.",
        "Search by target area or by wording, and select a column of the chart to see only that day or month. All its messages follows one target area through the period.",
        "Each time issued has a row for each alert or warning from start to end, with how long before it the flood guidance statement first showed Low risk or higher there."
      ),
      read = c("Words marked in a message are new since the message before it for the same target area."),
      limits = c(
        "The wording is held only from when the live record began. Before that there is a time and a level.",
        "A change between two polls of the live feed is not seen, so two quick changes can appear as one."
      )
    )
  ))

  if (s$poc) {   # POC-ONLY: remove with the look-back
    products <- c(products, list(list(
      id = "lookback", title = "Previous statements: constituencies at risk", where = "Previous forecasts",
      answers = "What did an earlier statement say, constituency by constituency?",
      poc = TRUE,
      tables = c("fgs_constituency_intersections", "mp_contact_details", "parliamentary_constituencies"),
      steps = c(
        "The situation table holds the latest statement only. For an earlier statement the app rebuilds it from the overlaps the pipeline keeps for every statement.",
        sprintf("It applies the same rules as the pipeline: polygons covering less than %s of a constituency are ignored, then the worst risk per day, then the worst of the five, with its first date.", guide_pct(s$contact_min_pct)),
        "The table lists the constituencies at Low risk or above, with the worst risk, the day it first occurs and the risk on each of the five days."
      ),
      read = c(
        "The banner at the top of the page says which statement is shown and that it is history."
      ),
      limits = c(
        "Warnings and alerts in force are not kept for past statements, so they are not shown.",
        "MP names are today's, matched on a normalised name.",
        "This is a proof-of-concept feature. It is marked in the code and switched off by one setting before go-live."
      )
    )))
  }

  if (s$demo) {
    products <- c(products, list(list(
      id = "demo", title = "This demonstration", where = "Header",
      answers = "What is real here, and what is not?",
      demo = TRUE,
      tables = character(),
      steps = c(
        "Every figure, name and shape is generated. Nothing is read from a warehouse, and nothing is written to one.",
        "The map is a hexagon layout of a rough outline of England. It is not constituency boundaries. Constituency names, MPs, rivers and flood areas are invented. Email addresses end in example.invalid and cannot be delivered.",
        "One model feeds every table. A storm moves north-east across the country over five days. For each statement, day and flood source it gives every hexagon a likelihood and an impact. Those map to a risk level through the same matrix as the live app, and everything else is derived from that one field, so the figures agree with each other.",
        "The three scenarios change how strong the storm is. The pipeline problem switch makes one health check fail so that the banners can be seen."
      ),
      read = c(
        "The calculations described elsewhere in this guide are the live app's. The demonstration runs the same code on generated data."
      ),
      limits = c(
        "Reviews and the audit log live in this browser session and are lost when the page closes."
      )
    )))
  }
  products
}


guide_glossary <- function() {
  list(
    c("AOC", "Area of Concern. The detailed map section of a Flood Guidance Statement."),
    c("EA", "Environment Agency."),
    c("FFC", "Flood Forecasting Centre, which issues the Flood Guidance Statement."),
    c("FGS", "Flood Guidance Statement: the daily five-day forecast of flood risk for England and Wales."),
    c("Flood Alert Area", "An area in which the EA may issue a Flood Alert, the lowest of its three warning levels."),
    c("Flood Warning Area", "An area in which the EA may issue a Flood Warning or a Severe Flood Warning."),
    c("Flood source", "River, surface water, coastal or groundwater. Each has its own risk areas."),
    c("Impact", "How serious the consequences would be: Minor, Moderate, Significant or Extreme."),
    c("Likelihood", "How likely the impact is: Low (10 to 25 per cent), Medium (25 to 50), High (50 to 75) or Very High (over 75)."),
    c("Rank", "The risk level as a number: 1 Very Low, 2 Low, 3 Medium, 4 High. Zero means nothing is flagged."),
    c("Poll", "One run of the pipeline's polling job, every 30 or 60 minutes."),
    c("Annual probability", "The chance of a flood of a given kind in any one year. 1 per cent a year is a 1 in 100 chance."),
    c("EA area", "The Environment Agency area that manages a Target Area, such as Wessex or Thames, as the warnings feed gives it."),
    c("Band (NaFRA2)", "The Environment Agency's four chance-of-flooding classes for rivers and sea: High, Medium, Low and Very Low."),
    c("Expected annual damage", "The damage a flood hazard is expected to cause in an average year: households in each band, times the band's annual probability, times the damage per household per flood event. Indicative, with a low, central and high range."),
    c("Provisional", "Planning values used until agreed figures are set. Every figure that uses them says so."),
    c("Price uplift", "A multiplier that brings damage figures quoted in one year's prices up to another year's."),
    c("RFG", "Rapid Flood Guidance: the Flood Forecasting Centre's guidance on rapid flooding, usually from heavy showers, issued as polygons that are valid for a short time."),
    c("Intersection", "The link between an FGS shape and a flood area or a constituency, and its size. It is usually an overlap. Coastal lines are widened first, and coastal warning areas can be linked through their parent alert area, so a link is not always a plain overlap, and then it has no size.")
  )
}


# =============================================================================
# THE WORKED EXAMPLE
# =============================================================================

# guide_example_text(): the explanation for one real row of the situation table.
# Pure, so a test can check it. `row` is one row of the situation table, `n_medium`
# the number of constituencies at Medium or above, `base` the first forecast date.
guide_example_text <- function(row, n_medium, base = NA) {
  plural <- function(n, noun) sprintf("%s %s%s", n, noun, if (isTRUE(as.integer(n) == 1L)) "" else "s")
  lvl <- function(r) RANK_LABELS[pmax(0L, pmin(4L, as.integer(r))) + 1L]
  days <- vapply(1:5, function(d) {
    when <- if (is.na(base)) paste0("Day ", d) else format(base + d - 1L, "%a %d %b")
    sprintf("%s %s", when, lvl(row[[paste0("fgs_rank_day", d)]]))
  }, character(1))
  worst <- as.integer(row$fgs_worst_rank)
  c(
    sprintf("Take %s. The worst risk on each of the five days is: %s.", row$constituency_name, paste(days, collapse = "; ")),
    sprintf("The highest of those is %s. It is first reached on %s, from %s. That is the Worst column%s.",
            lvl(worst), if (is.na(row$fgs_worst_date)) "no date" else format(as.Date(row$fgs_worst_date), "%A %d %B"),
            if (is.na(row$fgs_worst_sources)) "no source" else row$fgs_worst_sources,
            if (worst >= 3L) sprintf(", and because it is rank 3 or 4 this constituency is one of the %s counted as Medium or above", n_medium) else ""),
    if (isTRUE(row$fgs_escalated)) "It is marked escalated: the forecast rose against the previous statement on at least one day or for at least one flood source."
    else if (isFALSE(row$fgs_escalated)) "It is not marked escalated: no day or flood source rose against the previous statement."
    else "Escalation is not available for this statement.",
    if (isTRUE(row$has_active_warning)) sprintf("It has %s, %s and %s in force. These are counted separately from the forecast, and are not part of the risk above.",
                                                  plural(row$severe_warnings, "severe flood warning"), plural(row$warnings, "flood warning"),
                                                  plural(row$alerts, "flood alert"))
    else if (isFALSE(row$has_active_warning)) "It has no warning or alert in force. The forecast and the warnings are separate measures, so a constituency can sit at High risk with none issued."
    else "Warnings in force are not available for this statement.",
    if (isTRUE(row$mp_matched)) sprintf("Its MP is %s, matched on the constituency name.", row$mp_name)
    else "No MP is matched to this constituency: a vacancy, or a name that does not match."
  )
}


# =============================================================================
# RENDERING
# =============================================================================

# guide_matrix_ui(): the 4 x 4 matrix, drawn from the same RISK_MATRIX the map uses.
guide_matrix_ui <- function() {
  head <- tags$tr(tags$th(""), lapply(seq_along(IMPACT_LABELS), function(x) tags$th(scope = "col", IMPACT_LABELS[x])))
  rows <- lapply(4:1, function(lik) {
    tags$tr(
      tags$th(scope = "row", tags$div(LIKELIHOOD_LABELS[lik]), tags$small(class = "text-muted", LIKELIHOOD_BANDS[lik])),
      lapply(1:4, function(imp) {
        # (named lik and imp, not x and y: inside a data.table call those are the columns)
        colour <- RISK_MATRIX$colour[RISK_MATRIX$x == imp & RISK_MATRIX$y == lik]
        level  <- RISK_LEVEL_BY_COLOUR[[colour]]
        tags$td(class = paste("guide-cell", tolower(colour)), `data-level` = level, level)
      })
    )
  })
  tags$div(class = "guide-matrix-wrap",
    tags$table(class = "guide-matrix",
      tags$caption("Risk level by likelihood (rows) and impact (columns)"),
      tags$thead(head), tags$tbody(rows)))
}

guide_list <- function(x, ordered = FALSE) {
  x <- x[!vapply(x, is.null, logical(1))]
  if (length(x) == 0L) return(NULL)
  (if (ordered) tags$ol else tags$ul)(lapply(x, tags$li))
}

guide_card <- function(p, gaps = list()) {
  missing <- intersect(p$tables, names(gaps))
  tags$section(
    id = paste0("guide-", p$id), class = paste("guide-card", if (isTRUE(p$poc)) "guide-poc"),
    tags$div(class = "guide-head",
      tags$h3(p$title),
      if (isTRUE(p$poc)) tags$span(class = "poc-tag", "POC only"),
      if (length(missing) > 0L) tags$span(class = "guide-gap", "Not built yet in this warehouse")),
    if (!is.null(p$answers)) tags$p(class = "guide-q", tags$strong("Answers: "), p$answers),
    if (!is.null(p$where)) tags$p(class = "guide-where", tags$span("Where: "), p$where),
    if (length(p$paragraphs)) lapply(p$paragraphs, tags$p),
    if (identical(p$show, "matrix")) guide_matrix_ui(),
    if (length(p$steps)) tagList(tags$h4("How it is calculated"), guide_list(as.list(p$steps), ordered = TRUE)),
    if (length(p$read)) tagList(tags$h4("How to read it"), guide_list(as.list(p$read))),
    if (length(p$limits)) tagList(tags$h4("What to keep in mind"), guide_list(as.list(p$limits))),
    if (length(p$tables)) tags$p(class = "guide-tables", tags$span("Built from: "),
      paste(vapply(p$tables, function(t) {
        j <- GUIDE_TABLES$notebook[GUIDE_TABLES$table == t]
        if (length(j) == 1L) sprintf("%s (notebook %s)", t, j) else t
      }, character(1)), collapse = "; "))
  )
}

guide_settings_ui <- function(s) {
  rows <- list(
    c("Mode", if (s$demo) "Demonstration, on generated data" else "Live, reading the warehouse"),
    if (!s$demo) c("Tables read from", paste0(s$catalog, ".", s$schema)),
    c("Geometry source", s$geometry_source),
    c("Nations shown at the start", paste(names(s$nations)[match(s$default_nations, s$nations)], collapse = ", ")),
    c("Constituency overlap floor (this app, look-back only)", guide_pct(s$contact_min_pct)),
    c("Automatic refresh", if (s$auto_refresh > 0) sprintf("Every %s seconds", s$auto_refresh) else "Off"),
    c("Stale-data banner after", sprintf("%s hours without a health update", s$stale_hours)),
    c("Query cache", if (s$cache > 0) sprintf("%s seconds", s$cache) else "Off"),
    c("Proof-of-concept features", if (s$poc) "On" else "Off")
  )
  rows <- rows[!vapply(rows, is.null, logical(1))]
  tags$table(class = "guide-table",
    tags$tbody(lapply(rows, function(r) tags$tr(tags$th(scope = "row", r[1]), tags$td(r[2])))))
}

guide_lineage_ui <- function(products, gaps = list()) {
  used <- unique(unlist(lapply(products, function(p) p$tables)))
  t <- GUIDE_TABLES[GUIDE_TABLES$table %in% used, ]
  tags$table(class = "guide-table guide-lineage",
    tags$thead(tags$tr(tags$th("Table"), tags$th("Notebook"), tags$th("Refreshed"), tags$th("What it holds"), tags$th("Used by"))),
    tags$tbody(lapply(seq_len(nrow(t)), function(i) {
      users <- vapply(Filter(function(p) t$table[i] %in% p$tables, products), function(p) p$title, character(1))
      tags$tr(
        tags$td(tags$code(t$table[i]), if (t$table[i] %in% names(gaps)) tags$span(class = "guide-gap", "not found")),
        tags$td(t$notebook[i]), tags$td(t$refresh[i]), tags$td(t$holds[i]), tags$td(paste(users, collapse = "; ")))
    })))
}

guide_toc_items <- function(s) {
  c(lapply(guide_foundations(s), function(p) c(p$id, p$title)),
    list(c("example", "A worked example")),
    lapply(guide_products(s), function(p) c(p$id, p$title)),
    list(c("lineage", "Where each table comes from"), c("settings", "How this deployment is set up"), c("glossary", "Glossary")))
}

guide_toc_ui <- function(s) {
  tags$nav(class = "guide-nav", `aria-label` = "On this page",
    tags$div(class = "guide-nav-h", "On this page"),
    tags$ul(lapply(guide_toc_items(s), function(it) {
      tags$li(tags$a(href = paste0("#guide-", it[1]),
                     onclick = sprintf("var e=document.getElementById('guide-%s');if(e){e.scrollIntoView({behavior:'smooth',block:'start'});}return false;", it[1]),
                     it[2]))
    })))
}

# guide_body_ui(): the whole body. `gaps` is the named list of missing tables,
# `sit` the latest situation table (or NULL), used for the worked example.
guide_body_ui <- function(s, gaps = list(), sit = NULL) {
  foundations <- guide_foundations(s)
  products <- guide_products(s)

  example <- NULL
  if (!is.null(sit) && nrow(sit) > 0L) {
    top <- sit[order(-fgs_worst_rank, -severe_warnings, -warnings, constituency_name)][1L]
    base <- tryCatch(as.Date(substr(top$fgs_issued_at, 1L, 10L)), error = function(e) NA)
    example <- tags$section(id = "guide-example", class = "guide-card",
      tags$div(class = "guide-head", tags$h3("A worked example")),
      tags$p(class = "guide-q", tags$strong("Answers: "), "How does one constituency's row on the Overview and Constituency situation come about?"),
      tags$p(class = "text-muted", "This uses the constituency at the top of the latest statement, so it changes with the data."),
      lapply(guide_example_text(top, sum(sit$fgs_worst_rank >= 3L, na.rm = TRUE), base), tags$p))
  }

  tags$div(class = "guide-content",
    tags$div(class = "guide-intro",
      tags$h2("Guide"),
      tags$p("Each figure in this app comes from a table the pipeline builds. This guide says how every one is calculated, how to read it, and where it stops being reliable. It describes the live calculations; the settings of this deployment are at the foot."),
      tags$input(type = "search", class = "form-control guide-search", placeholder = "Search the guide", `aria-label` = "Search the guide",
                 oninput = "var q=this.value.toLowerCase();document.querySelectorAll('.guide-card').forEach(function(c){c.style.display=(q===''||c.innerText.toLowerCase().indexOf(q)>-1)?'':'none';});")),
    tags$h3(class = "guide-part", "The ideas behind the figures"),
    lapply(foundations, guide_card, gaps = gaps),
    example,
    tags$h3(class = "guide-part", "Each product"),
    lapply(products, guide_card, gaps = gaps),
    tags$section(id = "guide-lineage", class = "guide-card",
      tags$div(class = "guide-head", tags$h3("Where each table comes from")),
      guide_lineage_ui(products, gaps)),
    tags$section(id = "guide-settings", class = "guide-card",
      tags$div(class = "guide-head", tags$h3("How this deployment is set up")),
      guide_settings_ui(s)),
    tags$section(id = "guide-glossary", class = "guide-card",
      tags$div(class = "guide-head", tags$h3("Glossary")),
      tags$dl(class = "guide-glossary", lapply(guide_glossary(), function(g) tagList(tags$dt(g[1]), tags$dd(g[2])))))
  )
}

make_guide_tab <- function() {
  s <- guide_settings()
  tags$div(class = "guide p-3", guide_toc_ui(s), uiOutput("guide_body"))
}

# ---- Economics research ---------------------------------------------------------------------------------------------------------
# A working page, kept apart from the Guide: where the damage figures and the price uplift come from, what is assumed, and the prompts used to
# find them. The text is economics_notes.md, rendered once; the table above it is the assumptions table as the app reads it.

economics_notes_path <- function() {
  for (p in c("economics_notes.md", file.path("..", "..", "economics_notes.md"))) if (file.exists(p)) return(p)
  NA_character_
}

economics_notes_html <- function() {
  p <- economics_notes_path()
  if (is.na(p)) return(tags$p(class = "text-muted", "The notes file economics_notes.md was not found."))
  md <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  HTML(commonmark::markdown_html(md, extensions = TRUE))
}

# economics_live_ui(): the assumptions table as the app reads it. `d` is the table (item, scenario, value, unit, source, price_year) or NULL.
economics_live_ui <- function(d) {
  if (is.null(d) || !nrow(d)) return(tags$p(class = "text-muted", "The assumptions table could not be read, so the app is using its provisional figures."))
  d <- as.data.frame(d)
  d <- d[d$item %in% c("damage_per_household", "price_uplift"), , drop = FALSE]
  if (!nrow(d)) return(tags$p(class = "text-muted", "The table holds no damage or uplift rows yet."))
  d <- d[order(d$item, match(d$scenario, c("low", "central", "high"))), , drop = FALSE]
  show <- function(x) if (is.na(x) || !nzchar(as.character(x))) "not set" else as.character(x)
  tags$table(class = "econ-notes-table",
    tags$thead(tags$tr(lapply(c("Item", "Scenario", "Value", "Price year", "Source"), tags$th))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(
      tags$td(if (d$item[i] == "price_uplift") "Price uplift" else "Damage per household"), tags$td(d$scenario[i]),
      tags$td(show(d$value[i])), tags$td(show(d$price_year[i])), tags$td(show(d$source[i]))))))
}

make_economics_tab <- function() tags$div(class = "econ-notes",
  tags$h1(class = "app-title", "Economics research"),
  tags$p(class = "app-lead", "Where the damage figures and the price uplift come from, what is assumed, and what would settle it. Working notes, not agreed figures."),
  tags$h2("Values in use"),
  tags$p(class = "app-caption", "Read from the assumptions table now. A row marked not set is using the app's provisional planning value."),
  uiOutput("econ_notes_live"),
  tags$div(class = "econ-notes-body", economics_notes_html()))

# guide_settings(): the live settings the text depends on, from the globals.
guide_settings <- function() {
  list(
    geometry_source = GEOMETRY_SOURCE, contact_min_pct = CONTACT_MIN_PCT,
    default_nations = DEFAULT_NATIONS, nations = NATIONS,
    auto_refresh = AUTO_REFRESH_SECONDS, stale_hours = STALE_HOURS, cache = CACHE_TTL_SECONDS,
    poc = POC_FEATURES, demo = DEMO_MODE, catalog = CAT, schema = SCH)
}
