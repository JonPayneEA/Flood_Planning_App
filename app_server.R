# =============================================================================
# app_server.R
# Reactive server logic for the FGS Flood Guidance dashboard.
#
# Structure:
#   1. Source data.R so the fetch_* functions are available.
#   2. Define one reactive() per logical chunk of derived data.
#   3. Wire those reactives to output slots declared in app_ui.R.
#
# Two design choices worth knowing about:
#
#   FILTERING IS DONE IN R, NOT SQL.
#   We fetch all polygons / EA areas for the chosen statement and day in one
#   query, then filter in R against the source, matrix, and threshold inputs.
#   The volumes are small (tens of polygons, hundreds of areas per day) so
#   the round trips would dominate; doing filter logic in data.table is also
#   easier to debug than building dynamic IN clauses for the SQL.
#
#   THE MAP USES leafletProxy(), NOT renderLeaflet().
#   The map skeleton (basemap, initial view) is created once via renderLeaflet
#   on session start. Polygons are added and removed via leafletProxy in an
#   observe() block. This preserves the user's pan and zoom state across
#   reactive updates -- a forecaster zoomed into Cumbria stays zoomed in when
#   they tick a matrix cell. The Python ipyleaflet version had to rebuild from
#   scratch; this is leaflet's big advantage.
# =============================================================================


# data.R holds the fetch_* functions. local = TRUE keeps the source isolated
# from the global namespace where possible.
source("timing.R", local = TRUE)   # before data.R, which calls it
source("data.R", local = TRUE)


server <- function(input, output, session) {
  shiny::shinyOptions(bookmarkStore = "server")
  timing_session(session, input)     # does nothing unless FGS_TIMING_LOG=1

  # ---------------------------------------------------------------------------
  # Statement list: fetched on session start and on each Refresh click.
  #
  # recent_rv is a reactiveVal so selected_statement() invalidates whenever
  # the list is refreshed, picking up any new statements Databricks has
  # ingested since the session opened.
  # ---------------------------------------------------------------------------

  # Bumped whenever the underlying data may have changed under the same inputs
  # (a refresh, new data, a demo scenario switch), so the map layers re-read.
  data_version <- reactiveVal(0L)

  # Demo mode keeps its scenario and "pipeline problem" switch in the session,
  # so two people using one deployed demo never affect each other. A restored
  # bookmark supplies the starting scenario.
  if (DEMO_MODE) {
    start <- isolate(input$demo_scenario)
    session$userData$demo_scenario <- if (!is.null(start) && start %in% DEMO_SCENARIOS) start else "developing"
    session$userData$demo_problem  <- isTRUE(isolate(input$demo_problem))
  }

  # Results cached by an earlier session are only as fresh as the data they were built on. Check the signature before this session reads any of them.
  # Off with auto-refresh: FGS_AUTO_REFRESH_SECONDS=0 means no signature queries at all, and the cache lifetime alone bounds its age.
  if (!DEMO_MODE && AUTO_REFRESH_SECONDS > 0) cache_validate()

  # Tables the pipeline has not built yet (name -> notebook number). Filled by
  # safe_fetch() when the warehouse says a table does not exist, cleared on
  # Refresh, and shown on screen so a missing table is never a silent gap.
  # One reactiveVal holding a named list, not reactiveValues: a reactiveValues
  # entry cannot be deleted (assigning NULL leaves the key listed), so a cleared
  # gap would still show.
  data_gaps <- reactiveVal(list())
  reset_gaps <- function() data_gaps(list())
  has_gap <- function(table) table %in% names(isolate(data_gaps()))

  logged_failures <- new.env()    # one console line per distinct failure, not one per click

  # Runs one fetch. Never throws: returns NULL on failure, after saying why in
  # the console (naming the fetch) and, for the two failures we can explain, on
  # screen: a table that does not exist yet, and a warehouse that cannot be reached.
  # `.on_error` is told of every failure, with the condition, before the NULL comes back.
  safe_fetch <- function(fn, ..., .label = NULL, .on_error = NULL) {
    label <- .label %||% deparse(substitute(fn))
    tryCatch(fn(...), error = function(e) {
      msg <- conditionMessage(e)
      key <- paste(label, substr(msg, 1L, 80L))
      # A dropped connection is logged by the database layer (db_query), which knows how
      # long it has lasted. Logging it here too would repeat it.
      if (!is_connection_error(msg) && is.null(logged_failures[[key]])) {
        assign(key, TRUE, envir = logged_failures)
        message("[", format(Sys.time(), "%H:%M:%S"), "] ", label, " failed: ", msg)
      }
      gap <- missing_table_info(msg)
      if (!is.null(gap)) {
        g <- isolate(data_gaps())
        if (!(gap$table %in% names(g))) { g[[gap$table]] <- gap$job; data_gaps(g) }
      } else if (is_connection_error(msg)) {
        refused <- isTRUE(.fgs_db$refused)
        showNotification(if (refused) DB_REFUSED else "Could not reach the Databricks warehouse. Anything already on screen may be out of date.",
                         type = if (refused) "error" else "warning", id = "warehouse_unreachable", duration = if (refused) NULL else 12)
      }
      if (!is.null(.on_error)) .on_error(e)
      NULL
    })
  }

  # ---------------------------------------------------------------------------
  # Feeds: the tables every page reads, loaded at session start, on Refresh and when the pipeline publishes.
  #
  # A feed that fails keeps the last data it had, and is listed in feeds_failed() with the time that data was read. A feed that has never loaded stays
  # NULL, and every page must read NULL as "not known", never as "nothing". While any feed is failing, a banner names it above every tab and the
  # session tries it again every FEED_RETRY_SECONDS. A table that does not exist yet is not a failure: data_gaps() covers it.
  # ---------------------------------------------------------------------------
  FEED_RETRY_SECONDS <- 60
  feeds_failed  <- reactiveVal(list())       # feed name -> list(name, read_at); read_at is NA when the feed has never loaded
  feeds_failing <- reactiveVal(FALSE)        # changes only when the first feed fails or the last one recovers
  feeds_read_at <- new.env()

  set_feed_failed <- function(name, failed) {
    x <- isolate(feeds_failed())
    if (failed && is.null(x[[name]])) x[[name]] <- list(name = name, read_at = feeds_read_at[[name]] %||% as.POSIXct(NA)) else if (!failed) x[[name]] <- NULL
    feeds_failed(x); feeds_failing(length(x) > 0L)
  }

  # Reads one feed into its reactive value. TRUE when it was read. On a failure the value is left as it was. `quiet` is for a table that need not
  # exist: its absence is neither a gap nor a failure.
  load_feed <- function(name, rv, fn, ..., .label = name, quiet = FALSE) {
    err <- NULL
    x <- if (quiet) tryCatch(fn(...), error = function(e) { err <<- e; NULL })
         else safe_fetch(fn, ..., .label = .label, .on_error = function(e) err <<- e)
    if (is.null(err)) { rv(x); assign(name, Sys.time(), envir = feeds_read_at) }
    absent <- !is.null(err) && !is.null(missing_table_info(conditionMessage(err))) && is.null(feeds_read_at[[name]])
    set_feed_failed(name, !is.null(err) && !absent)
    is.null(err)
  }

  # Empty but with its columns: the pages look a statement up in it by id, even before a list has loaded.
  recent_rv <- reactiveVal(data.table(statement_id = integer(), issued_at = character()))

  # The Met Office named storms, read once per session. A failure leaves the page working without the picker.
  storm_events <- local({ ev <- NULL; got <- FALSE; function() { if (!got) { ev <<- tryCatch(as.data.table(fetch_named_events()), error = function(e) NULL); got <<- TRUE }; ev } })

  load_statements <- function(keep_selected = FALSE) {
    if (!load_feed("statements", recent_rv, fetch_recent_statements, 100L, .label = "fetch_recent_statements")) return()
    dt <- isolate(recent_rv())
    if (nrow(dt) == 0L) return()
    ev <- storm_events()
    updateSelectInput(session, "arch_storm", choices = storm_choices(ev), selected = isolate(input$arch_storm) %||% "")
    dt <- storm_filter_statements(dt, storm_window(ev, isolate(input$arch_storm)))
    storm <- storm_of_statement(dt$issued_at, ev)
    labels  <- sprintf("%s  (#%d)%s",
                       fmt_statement_time(dt$issued_at),
                       dt$statement_id, ifelse(is.na(storm), "", paste0(", storm ", storm)))
    choices <- setNames(as.character(dt$statement_id), labels)
    # Keep the current selection if it still exists, with one exception: a
    # user who was looking at the newest statement follows to the new newest
    # when one arrives. A user who picked an older statement stays on it. A
    # restored bookmark (no previous newest known yet) is also left alone.
    current     <- isolate(input$statement_id)
    prev_newest <- isolate(newest_seen())
    newest_seen(choices[1])
    sel <- choose_selected_statement(choices, current, prev_newest, keep_selected)
    updateSelectInput(session, "statement_id", choices = choices, selected = sel)
  }

  newest_seen <- reactiveVal(NULL)
  observeEvent(input$arch_storm, load_statements(keep_selected = TRUE), ignoreInit = TRUE)

  # keep_selected = TRUE also on first load: a fresh session has no selection
  # (so it takes the newest) and a restored bookmark has one (so it is kept).
  load_statements(keep_selected = TRUE)

  # Refresh also drops the shared query cache, so an amended statement is
  # re-read rather than served from memory.
  # ignoreInit: an actionButton starts at 0, so without this the handler also ran
  # once at session start, wiping the cache and the missing-table gaps that the
  # first loads had only just found.
  observeEvent(input$refresh_data, {
    cache_clear()
    reset_gaps()
    load_statements(keep_selected = TRUE)
    data_version(isolate(data_version()) + 1L)
  }, ignoreInit = TRUE)


  # ---------------------------------------------------------------------------
  # Constituency/MP reference data.
  #
  # ea_area_constituency_lookup and mp_contact_details are static reference
  # tables, not statement-specific, so they're fetched once per session here
  # (again only while a read has failed)
  # rather than re-queried on every filter change. Used by the CSV export and
  # by the area-list search box (constituency name as a search key).
  # ---------------------------------------------------------------------------

  lookup_rv <- reactiveVal(data.table(ea_area_code = character(), constituency_id = character(), constituency_name = character(), constituency_overlap_pct = numeric(),
                                      mp_name = character(), mp_party = character(), mp_email = character(), mp_phone = character()))
  load_lookup <- function() load_feed("lookup", lookup_rv, fetch_ea_constituency_mp, .label = "fetch_ea_constituency_mp")
  load_lookup()

  # The nations chosen at the top of the page (see the Nations filter). NULL means all four.
  nation_codes <- reactive(input$nations)

  # The lookup limited to the chosen nations. An older lookup with no constituency_id is used as it is.
  scoped_lookup <- reactive({
    lk <- lookup_rv()
    if (!("constituency_id" %in% names(lk))) return(lk)
    lk[in_nations(constituency_id, nation_codes())]
  })
  area_constituency_map <- reactive({
    scoped_lookup()[
      , .(constituency_names = paste(unique(constituency_name), collapse = ", ")),
      by = ea_area_code
    ]
  })
  
  
  # ===========================================================================
  # REACTIVE DATA LAYER
  # ===========================================================================
  
  # ---------------------------------------------------------------------------
  # selected_statement()
  #
  # Returns metadata for the FGS statement currently picked in the sidebar
  # dropdown. Title banner reads this for issued_at; filters() reads it for
  # statement_id.
  #
  # Rather than refetching from Databricks each time the user changes the
  # picker, we look the chosen statement up in the `recent` data.table we
  # already pulled at session start. That's free; the network round trip
  # would not be.
  # ---------------------------------------------------------------------------
  
  selected_statement <- reactive({
    sid <- as.integer(input$statement_id)
    req(sid)
    row <- recent_rv()[statement_id == sid]
    if (nrow(row) == 0L) return(NULL)
    as.list(row[1L])
  })
  
  
  # ---------------------------------------------------------------------------
  # current_statement()
  #
  # The newest Flood Guidance Statement the pipeline has imported. Every Current Situation page is built on this one and no other: the map, the headline,
  # the outlook and the constituency figures. Earlier statements are available only under History (Previous forecast statements), so they never appear
  # beside the current one. selected_statement() above is the History picker and is used only there.
  # ---------------------------------------------------------------------------

  current_statement <- reactive(newest_statement(recent_rv()))

  # ---------------------------------------------------------------------------
  # filters()
  #
  # Collects every user input into a single named list. Downstream reactives
  # depend on this object, so they only invalidate when something that
  # actually matters changes. Without this layer, every reactive would
  # individually depend on input$src_river, input$src_surface, etc., and
  # changing one source checkbox would invalidate everything multiple times.
  #
  # The matrix_cells field is a data.table of the (x, y) pairs the user has
  # ticked. A data.table rather than a list-of-vectors because:
  #   - downstream we'll join it against fetch_risk_polygons() output to
  #     filter, and data.table joins are the fastest path
  #   - explicit columns are clearer than indexing into c("x" = ...) pairs
  # ---------------------------------------------------------------------------
  
  filters <- reactive({
    stmt <- current_statement()
    req(stmt)                                   # bail if statement isn't yet loaded
    data_version()                              # re-read when the data under the same inputs changes
    
    # Map UI checkboxes to the source codes the database uses. isTRUE() guards
    # against the brief NULL state Shiny inputs can have on first render.
    source_codes <- c(
      if (isTRUE(input$src_river))   "river",
      if (isTRUE(input$src_surface)) "surface",
      if (isTRUE(input$src_coastal)) "coastal",
      if (isTRUE(input$src_ground))  "ground"
    )
    
    # Read every matrix checkbox. Each input id is mtx_{x}_{y}. We iterate
    # RISK_MATRIX (defined in global.R) so the source of truth for which
    # cells exist is in one place.
    ticked <- vapply(seq_len(nrow(RISK_MATRIX)), function(i) {
      id <- paste0("mtx_", RISK_MATRIX$x[i], "_", RISK_MATRIX$y[i])
      isTRUE(input[[id]])
    }, logical(1))
    
    selected_cells <- RISK_MATRIX[ticked, .(x, y)]   # data.table sub-selection
    
    # EA area types -- which of FWA / FAA the user wants on the map and
    # in the right-hand list. Stored as the codes the intersection table
    # uses, so the downstream filter is a direct %in% match.
    ea_types <- c(
      if (isTRUE(input$ea_type_fwa)) "flood_warning",
      if (isTRUE(input$ea_type_faa)) "flood_alert"
    )
    
    list(
      statement_id     = as.integer(stmt$statement_id),
      day_index        = as.integer(input$day_index),
      source_codes     = source_codes,
      selected_cells   = selected_cells,
      ea_types         = ea_types,
      min_intersection = input$intersect_threshold / 100   # convert % to 0-1
    )
  })


  # ---------------------------------------------------------------------------
  # Map busy flags.
  #
  # Drive the spinner overlay shown above the map while the three layer
  # observers are re-fetching from Databricks. Set TRUE whenever filters()
  # changes (the trigger behind nearly every map redraw), then cleared
  # individually by each layer observer once its own draw finishes -- so the
  # spinner clears only when the slowest of the visible layers is done.
  # ---------------------------------------------------------------------------

  # Every map layer runs inside with_layer_guard() (helpers.R), so its flag is
  # cleared however it ends and a real error is shown, not just logged.
  # One box per distinct failure: a repeat replaces the earlier box instead of stacking.
  layer_notify <- function(msg) showNotification(msg, type = "error", duration = 15, id = notification_id(msg, "layer_"))

  busy_polygons <- reactiveVal(FALSE)
  busy_const    <- reactiveVal(FALSE)

  observeEvent(filters(), {
    busy_polygons(TRUE)
    busy_const(isTRUE(input$layer_constituencies))
  })

  output$map_loading_overlay <- renderUI({
    if (isTRUE(busy_polygons()) || isTRUE(busy_const())) {
      tags$div(class = "map-spinner-overlay", tags$div(class = "map-spinner"))
    }
  })


  # ---------------------------------------------------------------------------
  # polygons()
  #
  # Risk polygons for the current statement + day, after applying source and
  # matrix filters. Returns an sf object for direct use by leaflet.
  #
  # Steps:
  #   1. Fetch all polygons for the statement-day.
  #   2. Filter by source (data.table %in%).
  #   3. Filter by selected matrix cells via a non-equi join on (risk_x, risk_y).
  #
  # The matrix filter uses an inner join rather than a row-by-row apply() --
  # data.table's [i, on = ...] joining syntax is both faster and clearer for
  # this kind of "keep rows whose key is in this other set" operation.
  # ---------------------------------------------------------------------------
  
  polygons <- reactive({
    f <- filters()
    req(f)
    
    shape <- fetch_risk_polygons(f$statement_id, f$day_index)
    if (nrow(shape) == 0L) return(shape)
    
    # Subset rows whose source is in the selected set. sf's [ ] subsetting
    # preserves the geometry column, so the result is still an sf object.
    shape <- shape[tolower(shape$source) %in% f$source_codes, ]
    if (nrow(shape) == 0L) return(shape)
    
    # If the user has unticked every cell, return zero rows (an empty filter
    # means "show nothing").
    if (nrow(f$selected_cells) == 0L) return(shape[0, ])
    
    # data.table inner join on (risk_x, risk_y) -- this is the fast path for
    # "keep rows whose key is in this other table". We pull the join keys out
    # of the sf object, do the join, and use the resulting row indices to
    # subset the sf object so we don't lose the geometry column.
    keys <- as.data.table(sf::st_drop_geometry(shape)[, c("risk_x", "risk_y")])
    keys[, row_idx := .I]                       # remember original row positions
    kept <- keys[f$selected_cells,              # right table: ticked cells
                 on = c("risk_x" = "x", "risk_y" = "y"),
                 nomatch = NULL]                # inner join: drop unmatched rows
    
    shape[kept$row_idx, ]
  })
  
  
  # ---------------------------------------------------------------------------
  # ea_areas()
  #
  # EA flood areas affected by the current statement + day, after the source
  # filter and intersection threshold are applied.
  #
  # Returns a data.table. The risk-coloured swatches in the right panel are
  # driven by the risk_colour column.
  # ---------------------------------------------------------------------------
  
  ea_areas <- reactive({
    f <- filters()
    req(f)
    
    areas <- fetch_ea_areas_for_statement(f$statement_id, f$day_index)
    # Four filters: source must be selected, area type must be ticked, the risk must sit in a ticked
    # cell of the matrix (as for the FGS polygons and the constituencies), and the
    # intersection must clear the threshold.
    areas[tolower(source) %in% f$source_codes
          & ea_area_type  %in% f$ea_types
          & in_selected_cells(risk_x, risk_y, f$selected_cells)
          & clears_threshold(intersection_pct, f$min_intersection)]
  })
  
  
  # ---------------------------------------------------------------------------
  # constituencies()
  #
  # Affected parliamentary constituencies after the source, matrix-cell, and
  # threshold filters -- metadata only, no geometry, so it's cheap enough to
  # back the stat card regardless of whether the constituency map layer is
  # switched on. Mirrors ea_areas().
  # ---------------------------------------------------------------------------

  constituencies <- reactive({
    f <- filters()
    req(f)

    areas <- fetch_constituencies_for_statement(f$statement_id, f$day_index)
    areas <- areas[tolower(source) %in% f$source_codes & clears_threshold(intersection_pct, f$min_intersection)
                   & in_nations(constituency_id, nation_codes())]

    if (nrow(f$selected_cells) == 0L) return(areas[0])
    areas[f$selected_cells, on = c("risk_x" = "x", "risk_y" = "y"), nomatch = NULL]
  })


  # ---------------------------------------------------------------------------
  # constituency_geometry()
  #
  # Affected parliamentary constituencies with polygon geometry, after the
  # same source, matrix-cell, and threshold filters as constituencies().
  # Kept separate because the geometry query is more expensive and should
  # only fire when the constituency layer is toggled on.
  # ---------------------------------------------------------------------------

  constituency_geometry <- reactive({
    f <- filters()
    req(f)
    req(isTRUE(input$layer_constituencies))

    shape <- fetch_constituency_geometry(f$statement_id, f$day_index)
    if (nrow(shape) == 0L) return(shape)

    shape <- shape[tolower(shape$source) %in% f$source_codes
                   & clears_threshold(shape$intersection_pct, f$min_intersection)
                   & in_nations(shape$constituency_id, nation_codes()), ]
    if (nrow(shape) == 0L) return(shape)

    if (nrow(f$selected_cells) == 0L) return(shape[0, ])

    # Same sf row_idx workaround as polygons() -- sf's [ ] subsetting can't
    # be driven directly by a data.table i-join, so the join runs on a plain
    # data.table of the keys and the resulting row positions are used to
    # subset the sf object, keeping the geometry column intact.
    keys <- as.data.table(sf::st_drop_geometry(shape)[, c("risk_x", "risk_y")])
    keys[, row_idx := .I]
    kept <- keys[f$selected_cells, on = c("risk_x" = "x", "risk_y" = "y"), nomatch = NULL]

    shape[kept$row_idx, ]
  })
  
  
  # ---------------------------------------------------------------------------
  # counts()
  #
  # Headline counts for the three stat cards. Single query, three integers.
  # Re-runs only when statement_id or day_index changes.
  # ---------------------------------------------------------------------------
  
  counts <- reactive({
    f <- filters()
    req(f)
    fetch_summary_counts(f$statement_id, f$day_index)
  })
  
  
  # ===========================================================================
  # OUTPUT BINDINGS
  # ===========================================================================
  
  # ---------------------------------------------------------------------------
  # Title and subtitle for the map header.
  # ---------------------------------------------------------------------------
  
  output$map_title <- renderText({
    stmt <- current_statement()
    if (is.null(stmt)) return("No statement loaded")
    
    sprintf("Forecast Day %d - issued %s",
            as.integer(input$day_index),
            fmt_statement_time(stmt$issued_at, "%d %b %Y %H:%M"))
  })
  
  output$map_subtitle <- renderText({
    stmt <- current_statement()
    sprintf("Statement %s - %d polygons - %d Target Areas under the forecast",
            if (is.null(stmt)) "-" else stmt$statement_id,
            nrow(polygons()), uniqueN(ea_areas()$ea_area_code))
  })


  # ---------------------------------------------------------------------------
  # field_or_dash()
  #
  # Small helper shared by the headline notice and the source info boxes:
  # statement text fields can be NA or empty depending on what the FGS
  # pipeline filled in, and we want a calm "-" rather than blank space or an
  # NA-coercion error in either case.
  # ---------------------------------------------------------------------------

  field_or_dash <- function(value) {
    if (is.null(value) || isTRUE(is.na(value)) || !nzchar(value)) "-" else value
  }

  risk_border_colour <- function(value) {
    if (grepl("HIGH",   value, fixed = TRUE)) return(unname(RISK_COLOUR_HEX["red"]))
    if (grepl("MEDIUM", value, fixed = TRUE)) return(unname(RISK_COLOUR_HEX["amber"]))
    if (grepl("(?<!VERY )LOW", value, perl = TRUE)) return(unname(RISK_COLOUR_HEX["yellow"]))
    if (grepl("VERY LOW",      value, fixed = TRUE)) return(unname(RISK_COLOUR_HEX["green"]))
    "#dee2e6"
  }


  # ---------------------------------------------------------------------------
  # Statement info boxes (per-source forecast text, England-wide forecast,
  # PDF link).
  #
  # All sourced from the statement row, not the filtered polygon data --
  # these are the FGS pipeline's own narrative fields for the statement as a
  # whole, not derived from what's currently ticked in the sidebar.
  # ---------------------------------------------------------------------------

  statement_info_ui <- function(stmt) {
    if (is.null(stmt)) return(NULL)

    source_box <- function(label, value, colour = NULL) {
      display <- field_or_dash(value)
      border  <- if (!is.null(colour)) colour else risk_border_colour(display)
      tags$div(
        class = "source-info-card",
        style = paste0("border-left-color: ", border, ";"),
        tags$div(label, class = "source-info-label"),
        tags$div(display, class = "source-info-value")
      )
    }

    pdf_url <- field_or_dash(stmt$pdf_url)

    tagList(
      tags$div(
        class = "source-info-stack mt-2",
        source_box("England forecast", stmt$england_forecast, colour = "#1f6aa5"),
        source_box("River",   stmt$source_river),
        source_box("Coastal", stmt$source_coastal),
        source_box("Surface", stmt$source_surface),
        source_box("Ground",  stmt$source_ground)
      ),
      if (pdf_url != "-") {
        tags$a(href = pdf_url, target = "_blank", rel = "noopener noreferrer",
               class = "btn btn-sm btn-outline-secondary mt-2",
               "View FGS PDF")
      }
    )
  }
  output$statement_info <- renderUI(statement_info_ui(current_statement()))
  output$arch_info <- renderUI(statement_info_ui(selected_statement()))

  # ---------------------------------------------------------------------------
  # Stat cards.
  #
  # All three counts come from the filtered reactives so the headline number
  # matches what's actually on the map -- not the raw statement-day total.
  #
  # format() with big.mark = "," puts a comma thousand separator on the
  # counts once they get big enough to need one. Cheap, and avoids the
  # dashboard looking amateur with "1247" instead of "1,247".
  # ---------------------------------------------------------------------------

  output$count_polygons       <- renderText(format(nrow(polygons()), big.mark = ","))
  output$count_ea_areas       <- renderText(format(uniqueN(ea_areas()$ea_area_code), big.mark = ","))
  output$count_constituencies <- renderText(format(uniqueN(constituencies()$constituency_id), big.mark = ","))
  
  
  # ---------------------------------------------------------------------------
  # Quiet-state notice.
  #
  # Surfaced above the map when there are no polygons for the current
  # statement-day. We deliberately distinguish two cases:
  #   - polygon_count == 0: FGS is quiet, no risk reported at all
  #   - polygon_count > 0 but filters hide all: user's controls excluding
  #     them
  # The first is an operational fact about the statement, worth flagging.
  # The second is the user's own doing, no need to flag.
  # ---------------------------------------------------------------------------
  
  output$quiet_notice <- renderUI({
    c <- counts()
    if (c$polygon_count == 0L) {
      tags$div(
        class = "quiet-notice",
        tags$strong("Quiet FGS."),
        " No risk polygons issued for the current statement and this day. ",
        "Try another forecast day."
      )
    }
    # otherwise return nothing (no notice rendered)
  })
  
  
  # ---------------------------------------------------------------------------
  # Affected-areas list.
  #
  # Built as raw HTML via htmltools, not a DataTable -- the row layout (4px
  # coloured bar + two lines of text) isn't a natural fit for a tabular
  # widget. We cap visible rows at 20 and show a "+ N more" footer so the
  # panel doesn't run the page to the floor in a major event.
  #
  # Each row carries an onclick that sets input$area_row_click to the area's
  # code, picked up by the observeEvent() near the map code to fly there and
  # open a popup. constituency_names is joined in purely for this output --
  # the search box matches against it, but it's not part of ea_areas() since
  # the count/subtitle outputs don't need it.
  # ---------------------------------------------------------------------------

  output$ea_area_list <- renderUI({
    areas <- ea_areas()

    if (is.null(areas) || nrow(areas) == 0L) {
      return(tags$p("No EA Warnings above threshold.", class = "text-muted small"))
    }

    areas <- area_constituency_map()[areas, on = "ea_area_code",
                                    .(ea_area_code     = i.ea_area_code,
                                      ea_area_name     = i.ea_area_name,
                                      ea_area_type     = i.ea_area_type,
                                      source           = i.source,
                                      risk_level       = i.risk_level,
                                      risk_colour      = i.risk_colour,
                                      intersection_pct = i.intersection_pct,
                                      constituency_names)]
    areas[is.na(constituency_names), constituency_names := ""]

    search <- trimws(if (is.null(input$area_search)) "" else input$area_search)
    if (nzchar(search)) {
      # fixed = TRUE ignores ignore.case, so compare lower-cased text instead.
      search_lc <- tolower(search)
      areas <- areas[grepl(search_lc, tolower(ea_area_name), fixed = TRUE) |
                       grepl(search_lc, tolower(constituency_names), fixed = TRUE)]
    }

    if (nrow(areas) == 0L) {
      return(tags$p(sprintf("No EA Warnings match \"%s\".", search),
                     class = "text-muted small"))
    }

    n_visible <- min(nrow(areas), 20L)

    rows <- lapply(seq_len(n_visible), function(i) {
      r <- areas[i]                             # one-row data.table
      tags$div(
        class   = "area-row",
        onclick = sprintf("Shiny.setInputValue('area_row_click', '%s', {priority: 'event'})",
                           r$ea_area_code),
        tags$div(class = paste("risk-bar", tolower(r$risk_colour))),
        tags$div(
          tags$strong(r$ea_area_name),
          tags$br(),
          tags$small(
            sprintf("%s - %s - %s",
                    r$ea_area_type, r$source,
                    intersection_label(r$intersection_pct)),
            class = "text-muted"
          )
        )
      )
    })

    # Footer when there are more rows than we're showing.
    if (nrow(areas) > n_visible) {
      rows[[length(rows) + 1L]] <- tags$small(
        sprintf("+ %d more", nrow(areas) - n_visible),
        class = "text-muted d-block text-center mt-2"
      )
    }

    do.call(tagList, rows)
  })


  # ---------------------------------------------------------------------------
  # Affected-areas CSV export.
  #
  # Joins the currently filtered ea_areas() against the constituency/MP
  # lookup (fetched once per session, see lookup_rv above) so
  # forecasters can hand the affected-area list to colleagues with MP
  # contact details attached.
  #
  # allow.cartesian = TRUE because an EA area can overlap more than one
  # constituency -- the export should show one row per area/constituency
  # pair, not silently drop the extra overlaps.
  # ---------------------------------------------------------------------------

  output$download_ea_areas <- downloadHandler(
    filename = function() {
      f <- filters()
      sprintf("ea_warnings_statement_%d_day_%d.csv", f$statement_id, f$day_index)
    },
    content = function(file) {
      areas  <- ea_areas()
      lookup <- scoped_lookup()

      # lookup[areas, on=...] looks up each area's matching lookup rows
      # (expanded per match when an area spans more than one constituency).
      # The j expression pulls area columns via the i. prefix and lookup
      # columns directly, so both sides survive the join.
      export <- lookup[areas, on = "ea_area_code", allow.cartesian = TRUE,
                        .(ea_area_code     = i.ea_area_code,
                          ea_area_name     = i.ea_area_name,
                          ea_area_type     = i.ea_area_type,
                          source           = i.source,
                          risk_level       = i.risk_level,
                          risk_colour      = i.risk_colour,
                          intersection_pct = i.intersection_pct,
                          constituency_name,
                          constituency_overlap_pct,
                          mp_name, mp_party, mp_email, mp_phone)]

      fwrite(export, file)
    }
  )


  # ---------------------------------------------------------------------------
  # Map.
  #
  # Two-stage rendering:
  #   1. renderLeaflet runs once per session and creates the skeleton: basemap,
  #      initial view centred on the UK midlands at zoom 6.
  #   2. observe() watches the polygons() reactive and the layer toggle. When
  #      either changes, it clears the "polygons" group on the existing map
  #      and adds the current set. The user's pan/zoom is preserved because
  #      the map widget itself is not torn down.
  #
  # Group naming matters: clearGroup("polygons") only removes layers added
  # with the same group name. If we later add EA area markers as a separate
  # layer, they'd go in a different group and be managed independently.
  # ---------------------------------------------------------------------------
  
  output$live_map <- leaflet::renderLeaflet({
    m <- leaflet::leaflet()

    # Four base layers as named groups, switched via the layer control --
    # only one base group is shown at a time, leaflet handles that natively.
    # Street map default; satellite and terrain give forecasters context
    # (river courses, contours) the street map doesn't show.
    m <- leaflet::addProviderTiles(m, leaflet::providers$OpenStreetMap,    group = "Street")
    m <- leaflet::addProviderTiles(m, leaflet::providers$Esri.WorldGrayCanvas, group = "Light")
    m <- leaflet::addProviderTiles(m, leaflet::providers$Esri.WorldImagery, group = "Satellite")
    m <- leaflet::addProviderTiles(m, leaflet::providers$OpenTopoMap,      group = "Terrain")

    m <- leaflet::addLayersControl(
      m,
      baseGroups    = c("Street", "Light", "Satellite", "Terrain"),
      options       = leaflet::layersControlOptions(collapsed = TRUE),
      position      = "topright"
    )

    m <- leaflet::setView(m, lng = -2.0, lat = 53.2, zoom = 6)
    m
  })
  
  observe(with_layer_guard("FGS risk polygons", busy_polygons, notify = layer_notify, expr = {
    shape <- polygons()

    # Get a handle to the existing map and clear last render's polygons.
    proxy <- leaflet::leafletProxy("live_map")
    proxy <- leaflet::clearGroup(proxy, "polygons")

    # If polygons should be hidden or there's nothing to draw, we're done.
    if (!isTRUE(input$layer_polygons))       { busy_polygons(FALSE); return() }
    if (is.null(shape) || nrow(shape) == 0L) { busy_polygons(FALSE); return() }

    add_fgs_shapes(proxy, shape, "polygons", RISK_COLOUR_HEX)

    busy_polygons(FALSE)
  }))
  
  
  # ---------------------------------------------------------------------------
  # Alerts and warnings in force, as icons.
  #
  # The full alert and warning polygons are heavy to draw, so each area in force is shown as its own icon (alert, warning or severe warning) at the
  # centre of its boundary. The marker keeps the area's id as its layer id, and its popup links to the Target Area page by that id. Boundaries are
  # fetched only for the areas in force, and the centres are worked out once per set of areas. Areas with no boundary are counted and reported.
  # ---------------------------------------------------------------------------

  inforce_points <- reactive({
    f <- inforce_rv()
    req(f, nrow(f) > 0L)
    shape <- safe_fetch(fetch_area_shapes, unique(f$flood_area_id))
    if (is.null(shape)) return(area_marker_points(NULL))
    area_marker_points(shape)
  })

  inforce_marker_data <- reactive({
    f <- inforce_rv()
    req(isTRUE(input$layer_inforce), !is.null(f))
    levels <- c(if (isTRUE(input$inforce_severe)) 1L, if (isTRUE(input$inforce_warning)) 2L, if (isTRUE(input$inforce_alert)) 3L)
    inforce_markers(f, inforce_points(), levels)
  })

  observe({
    proxy <- leaflet::leafletProxy("live_map")
    proxy <- leaflet::clearGroup(proxy, "inforce")
    if (!isTRUE(input$layer_inforce)) return()
    m <- tryCatch(inforce_marker_data(), error = function(e) NULL)
    if (is.null(m) || nrow(m) == 0L) return()
    popups <- inforce_marker_popup(m)
    size <- c(`3` = 26, `2` = 30, `1` = 34)
    # One call per level, alerts first, so a severe warning is drawn over a warning over an alert.
    for (lv in c(3L, 2L, 1L)) {
      k <- m$severity_level == lv
      if (!any(k)) next
      ic <- leaflet::icons(iconUrl = paste0("icons/", c(`3` = "flood-alert", `2` = "flood-warning", `1` = "severe-flood-warning")[[as.character(lv)]], ".png"),
                           iconWidth = size[[as.character(lv)]], iconHeight = round(size[[as.character(lv)]] * 144 / 152),
                           iconAnchorX = size[[as.character(lv)]] / 2, iconAnchorY = round(size[[as.character(lv)]] * 144 / 152) / 2)
      leaflet::addMarkers(proxy, lng = m$lng[k], lat = m$lat[k], icon = ic, group = "inforce", layerId = paste0("inforce_", m$ea_area_code[k]),
                          label = m$description[k], popup = popups[k], options = leaflet::markerOptions(zIndexOffset = (4L - lv) * 1000L))
    }
  })

  output$map_key <- renderUI({
    f <- inforce_rv()
    if (!isTRUE(input$layer_inforce)) return(NULL)
    if (is.null(f)) return(tags$div(class = "map-key text-muted small mt-1", "The warnings in force could not be read, so none are drawn. Some may be in force."))
    m <- tryCatch(inforce_marker_data(), error = function(e) NULL)
    unplaced <- if (is.null(m)) 0L else as.integer(attr(m, "unplaced") %||% 0L)
    outside <- if (is.null(m) || nrow(m) == 0L) 0L else sum(!m$centroid_inside, na.rm = TRUE)
    tags$div(class = "map-key text-muted small mt-1",
             warning_icon("severe"), " Severe flood warning ", warning_icon("warning"), " Flood warning ", warning_icon("alert"), " Flood alert. ",
             "Each icon is at the centre of its Target Area. Select one to see it.",
             if (unplaced > 0L) sprintf(" %d area%s in force could not be placed: no boundary is held.", unplaced, if (unplaced == 1L) "" else "s"),
             if (outside > 0L) sprintf(" For %d area%s the centre falls outside its boundary (a multipart or curved area).", outside, if (outside == 1L) "" else "s"))
  })


  # ---------------------------------------------------------------------------
  # Constituency layer.
  #
  # Outline only, no fill -- the FGS and EA layers carry the colour load and
  # adding a third coloured layer is too noisy. The outlines give enough
  # constituency context for an MP-notification eyeball check.
  # ---------------------------------------------------------------------------
  
  observe(with_layer_guard("constituency outlines", busy_const, notify = layer_notify, expr = {
    proxy <- leaflet::leafletProxy("live_map")
    proxy <- leaflet::clearGroup(proxy, "constituencies")

    if (!isTRUE(input$layer_constituencies)) { busy_const(FALSE); return() }

    shape <- constituency_geometry()
    if (is.null(shape) || nrow(shape) == 0L) { busy_const(FALSE); return() }

    popup_html <- paste0(
      "<strong>", shape$constituency_name, "</strong><br>",
      "Risk: ", shape$risk_level
    )

    leaflet::addPolygons(
      proxy,
      data        = shape,
      group       = "constituencies",
      color       = "#2c3e50",      # dark grey outline
      weight      = 1,
      # fill        = FALSE,
      fillColor   = "#2c3e50",
      fillOpacity = 0.40,           # still below the FGS layer's 0.60
      popup       = popup_html,
      highlightOptions = leaflet::highlightOptions(
        weight       = 2.5,
        fillOpacity  = 0.30,
        fillColor    = "#2c3e50",
        bringToFront = FALSE
      )
    )

    busy_const(FALSE)
  }))


  # ---------------------------------------------------------------------------
  # Area-list row click -> map.
  #
  # Clicking a row in the Affected Target Areas panel flies the map to that
  # area's geometry and opens a popup at its centroid, turning on the EA
  # layer first if it's currently off so the polygon is visible to fly to.
  # Re-fetches geometry directly (rather than reusing ea_geometry(), which
  # is gated on the layer toggle) since the clicked row may arrive before
  # the layer is switched on.
  # ---------------------------------------------------------------------------

  # Exposure figures for the popups. A missing or unreadable table leaves the popup as it was, with no banner.
  area_exposure_for_popup <- function() tryCatch(fetch_area_exposure(), error = function(e) NULL)
  area_cons_for_popup <- function() tryCatch(area_constituency_names(fetch_area_constituency_links()), error = function(e) NULL)

  observeEvent(input$area_row_click, {
    f <- filters()
    req(f)

    id <- gsub("[^A-Za-z0-9_.-]", "", input$area_row_click)
    shape <- safe_fetch(fetch_area_shape, id)
    if (is.null(shape) || nrow(shape) == 0L) return()
    a <- ea_areas()[ea_area_code == id]

    bbox <- sf::st_bbox(shape)
    pt   <- area_marker_points(shape)
    ctr  <- if (nrow(pt) == 1L) c(pt$lng, pt$lat) else c((bbox[["xmin"]] + bbox[["xmax"]]) / 2, (bbox[["ymin"]] + bbox[["ymax"]]) / 2)

    popup_html <- paste0(
      "<strong>", htmltools::htmlEscape(if (nrow(a)) a$ea_area_name[1] else id), "</strong><br>",
      if (nrow(a)) paste0("<small>", a$ea_area_type[1], " &middot; ", a$source[1], "</small><br>"),
      "Target Area ID: ", htmltools::htmlEscape(id), "<br>",
      if (nrow(a)) paste0("Risk: ", a$risk_level[1], "<br>Intersection: ", intersection_label(a$intersection_pct[1])),
      area_exposure_popup(id, area_exposure_for_popup(), area_cons_for_popup()),
      "<br>", area_report_link(id, "Open the Target Area summary")
    )

    proxy <- leaflet::leafletProxy("live_map")
    proxy <- leaflet::clearGroup(proxy, "area_outline")
    proxy <- leaflet::addPolygons(proxy, data = shape, group = "area_outline", color = APP_PALETTE$blue, weight = 3, fill = FALSE)
    proxy <- leaflet::flyToBounds(proxy,
                                   lng1 = bbox[["xmin"]], lat1 = bbox[["ymin"]],
                                   lng2 = bbox[["xmax"]], lat2 = bbox[["ymax"]])
    leaflet::addPopups(proxy,
                        lng     = ctr[1],
                        lat     = ctr[2],
                        popup   = popup_html,
                        layerId = "area_click_popup")
  })


  # ===========================================================================
  # PIPELINE PRODUCTS (FGS_Notebooks jobs 18 to 22)
  #
  # Every fetch below is wrapped so a missing or stale table degrades to an
  # empty view with a message, never a crashed session. The Interrogator map
  # does not depend on any of these.
  # ===========================================================================

  # Shown above every tab when a pipeline table is missing.
  output$data_gaps_banner <- renderUI({
    g <- data_gaps()
    if (length(g) == 0L) return(NULL)
    tags$div(class = "gaps-banner", role = "status", gaps_message(g, location = paste0(CAT, ".", SCH)))
  })

  # Shown above every tab while a feed is failing: which, and how old the data on screen is.
  output$feeds_banner <- renderUI({
    x <- feeds_failed()
    if (length(x) == 0L) return(NULL)
    tags$div(class = paste("stale-banner", if ("inforce" %in% names(x)) "stale-bad" else "stale-warn"), role = "alert", tags$span(feeds_message(x)))
  })

  gap_text <- function(table, what) {
    j <- PIPELINE_TABLE_JOBS[table]
    sprintf("%s unavailable: the table %s was not found%s.", what, table,
            if (is.na(j)) "" else sprintf(" (built by pipeline notebook %d)", j))
  }

  # Rank number -> label, for display. Out-of-range or NA becomes "None".
  rank_label <- function(r) {
    r <- suppressWarnings(as.integer(r))
    r[is.na(r) | r < 0L | r > 4L] <- 0L
    RANK_LABELS[r + 1L]
  }

  # ISO timestamp string -> "YYYY-MM-DD HH:MM" without timezone arithmetic.
  short_ts <- function(x) sub("T", " ", substr(as.character(x), 1L, 16L), fixed = TRUE)

  # Loaded at session start and again on each Refresh click, alongside the
  # statement list. NULL means "never loaded": see Feeds, above.
  health_rv    <- reactiveVal(NULL)
  situation_rv <- reactiveVal(NULL)
  inforce_rv   <- reactiveVal(NULL)
  briefing_rv  <- reactiveVal(NULL)
  exposure_rv  <- reactiveVal(NULL)
  history_rv   <- reactiveVal(NULL)
  sources_rv   <- reactiveVal(NULL)     # data_sources: what each build came from and when; NULL until a job has recorded one (read quietly, so an absent table raises no gap banner)
  exposure_scoped <- reactive({
    e <- exposure_rv()
    if (is.null(e)) NULL else e[in_nations(constituency_id, nation_codes())]
  })

  # How to load each feed, by name, so that one that failed can be tried again on its own.
  feed_loaders <- list(
    inforce    = function() load_feed("inforce",   inforce_rv,   fetch_warnings_in_force, .label = "fetch_warnings_in_force"),
    situation  = function() load_feed("situation", situation_rv, fetch_situation,         .label = "fetch_situation"),
    health     = function() load_feed("health",    health_rv,    fetch_pipeline_health,   .label = "fetch_pipeline_health"),
    briefing   = function() load_feed("briefing",  briefing_rv,  fetch_briefing_drafts,   .label = "fetch_briefing_drafts"),
    exposure   = function() load_feed("exposure",  exposure_rv,  fetch_exposure, 12L,     .label = "fetch_exposure"),
    history    = function() load_feed("history",   history_rv,   fetch_warning_history,   .label = "fetch_warning_history"),
    sources    = function() load_feed("sources",   sources_rv,   fetch_data_sources,      quiet = TRUE))
  load_products <- function() for (f in feed_loaders) f()

  load_products()
  observeEvent(input$refresh_data, { load_products(); if ("lookup" %in% names(feeds_failed())) load_lookup() }, ignoreInit = TRUE)

  # Try the failed feeds again until they load. The signature query goes first, so that while the warehouse is down each try costs one failed query and not
  # one for every feed. This runs with auto-refresh off too: it does nothing unless a feed has failed.
  retry_feeds <- function() {
    down <- tryCatch({ fetch_data_signature(); FALSE }, error = function(e) is_connection_error(conditionMessage(e)))
    if (down) return(invisible())
    before <- names(feeds_failed())
    for (n in before) switch(n, statements = load_statements(keep_selected = TRUE), lookup = load_lookup(), feed_loaders[[n]]())
    after <- names(feeds_failed())
    if (length(setdiff(before, after)) == 0L) return(invisible())
    data_version(data_version() + 1L)
    if (length(after) == 0L) showNotification("The data that could not be read has now loaded.", type = "message", duration = 6, id = "feeds_recovered")
  }
  feed_retry <- new.env(); feed_retry$waiting <- FALSE
  observe({
    if (!feeds_failing()) { feed_retry$waiting <- FALSE; return() }
    invalidateLater(FEED_RETRY_SECONDS * 1000, session)
    if (feed_retry$waiting) isolate(retry_feeds()) else feed_retry$waiting <- TRUE     # the first run follows the failure at once: wait, then try
  })


  # ---------------------------------------------------------------------------
  # Briefing review state.
  #
  # Empty in the live app: briefings are read-only there until someone decides
  # who may record a review. In demo mode the buttons below change this state,
  # which lives in the session only. There is no code path from here to any
  # warehouse: the only writers are these two reactive values.
  # ---------------------------------------------------------------------------

  review_status <- reactiveVal(character())            # constituency_id -> status
  review_log    <- reactiveVal(data.table(
    at = character(), statement = integer(), constituency = character(), mp = character(),
    action = character(), by = character()))

  briefing_effective <- reactive({
    b  <- briefing_rv()
    if (!is.null(b)) b <- b[in_nations(constituency_id, nation_codes())]
    st <- review_status()
    if (is.null(b) || length(st) == 0L) return(b)
    b <- copy(b)
    idx <- match(b$constituency_id, names(st))
    hit <- !is.na(idx)
    b[hit, `:=`(status = unname(st[idx[hit]]), reviewed_by = "Demo forecaster")]
    b[]
  })

  reset_review <- function() {
    review_status(character())
    review_log(review_log()[0L])
  }

  record_review <- function(action) {
    row <- input$situation_table_rows_selected
    req(row)
    d <- situation_filtered()
    cid <- d$constituency_id[row]
    b <- briefing_rv()
    req(!is.null(b), cid %in% b$constituency_id)
    st <- review_status(); st[[cid]] <- action; review_status(st)
    review_log(rbind(review_log(), data.table(
      at = format(Sys.time(), "%H:%M:%S"), statement = b$statement_id[b$constituency_id == cid][1L],
      constituency = d$constituency_name[row], mp = d$mp_name[row], action = action, by = "Demo forecaster")))
    showNotification(sprintf("%s: marked %s (demonstration only, not saved).", d$constituency_name[row], action),
                     type = "message", duration = 4)
  }

  if (DEMO_MODE) {
    observeEvent(input$rv_reviewed, record_review("reviewed"))
    observeEvent(input$rv_sent,     record_review("sent"))
    observeEvent(input$rv_rejected, record_review("rejected"))
    observeEvent(input$demo_reset,  { reset_review(); showNotification("Demo actions cleared.", duration = 3) })

    observeEvent(input$demo_scenario, {
      req(input$demo_scenario %in% DEMO_SCENARIOS)
      if (identical(session$userData$demo_scenario, input$demo_scenario)) return()
      session$userData$demo_scenario <- input$demo_scenario
      withProgress(message = "Building the scenario", value = 0.3, {
        reset_review()
        load_statements(keep_selected = TRUE)
        load_products()
        data_version(isolate(data_version()) + 1L)
      })
    }, ignoreInit = TRUE)

    observeEvent(input$demo_problem, {
      session$userData$demo_problem <- isTRUE(input$demo_problem)
      feed_loaders$health()
    }, ignoreInit = TRUE)

    output$audit_table <- DT::renderDataTable({
      lg <- review_log()
      DT::datatable(
        setnames(copy(lg), c("Time", "Statement", "Constituency", "MP", "Action", "By")),
        rownames = FALSE, selection = "none",
        options = list(dom = "tip", pageLength = 15, ordering = TRUE,
                       language = list(emptyTable = "No actions yet. Select a constituency on Constituency situation and mark its briefing.")))
    })
  }


  # ---------------------------------------------------------------------------
  # Overview (senior forecasters and managers).
  #
  # One screen from tables the app already holds: nothing here runs a query of
  # its own beyond what the other tabs use.
  # ---------------------------------------------------------------------------

  observeEvent(input$nav_to, {
    req(input$nav_to %in% c("Overview", "Previous forecasts", "Rapid Flood Guidance", "Constituency situation", "River and Tidal Levels", "Target Area Summary", "Exposure history", "Guide"))
    updateTabsetPanel(session, "main_tabs", selected = input$nav_to)
  })

  nav_link <- function(label, to) {
    tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('nav_to','%s',{priority:'event'});return false;", to), label)
  }

  # The constituency products (job 19) belong to one statement, the newest the pipeline has finished. situation_alignment() says whether that is the
  # current statement. When it is not, the Current Situation pages say so and leave those figures out of the current view: an older statement's numbers
  # never sit beside the current map.
  sit_statement_id <- reactive({
    s <- situation_rv()
    if (is.null(s) || nrow(s) == 0L) NA_integer_ else suppressWarnings(as.integer(s$fgs_statement_id[1L]))
  })
  situation_alignment <- reactive({
    cur <- current_statement()
    statement_alignment(if (is.null(cur)) NA else cur$statement_id, sit_statement_id())
  })

  ov_data <- reactive({
    sit <- if (identical(situation_alignment(), "same")) tryCatch(situation_latest_clean(), error = function(e) NULL) else NULL
    list(sit = sit, stmt = current_statement())
  })

  # Which statement the page is built on, and a notice when a newer one is still being processed.
  # Only speaks when the constituency figures lag the newest statement. Which statement the page is built on is named in the headline block.
  output$ov_currency <- renderUI({
    cur <- current_statement()
    if (is.null(cur) || !identical(situation_alignment(), "behind")) return(tags$span())
    tags$div(class = "currency-bar", role = "status",
      tags$span(class = "text-warning",
                sprintf("The constituency figures are still being prepared for statement #%s; they appear here when they are ready (the last prepared is #%s).", cur$statement_id, sit_statement_id())))
  })

  output$current_statement_label <- renderUI({
    cur <- current_statement()
    if (is.null(cur)) return(tags$p(class = "text-muted small", "No statement loaded."))
    tags$p(class = "small mb-2", tags$strong(sprintf("#%s", cur$statement_id)), tags$br(), fmt_statement_time(cur$issued_at, "%a %d %b %Y %H:%M"))
  })

  output$ov_headline <- renderUI({
    d <- ov_data()
    if (is.null(d$stmt)) {
      return(tags$div(class = "alert alert-warning", "The latest statement could not be read. Check the pipeline status above."))
    }
    worst <- if (is.null(d$sit)) NA_integer_ else max(d$sit$fgs_worst_rank, 0L, na.rm = TRUE)
    n_active <- if (is.null(d$sit)) 0L else sum(isTRUE_vec(d$sit$has_active_warning))
    colour <- if (is.na(worst)) "#dee2e6" else if (worst == 0L) APP_PALETTE$bright else RANK_HEX[worst + 1L]
    tags$div(
      class = "ov-headline", style = paste0("border-left-color:", colour, ";"),
      # One compact block: the statement and its highest risk on a single line, then the headline.
      tags$div(class = "ov-head-meta",
        tags$span(class = "currency-chip", "Current"),
        tags$span(class = "ov-kicker", sprintf("Flood Guidance Statement #%s, issued %s", d$stmt$statement_id, fmt_statement_time(d$stmt$issued_at, "%Y-%m-%d %H:%M"))),
        tags$span(class = "ov-risk", "Highest forecast risk: ", if (is.na(worst)) tags$span(class = "text-muted", "not yet available") else rank_chip(worst))),
      tags$p(class = "ov-text", field_or_dash(d$stmt$headline)),
      if (!is.na(worst) && worst == 0L && n_active > 0L)
        tags$div(class = "ov-risk", sprintf("No forecast risk in this statement, but %d constituenc%s warning or alert in force.", n_active, if (n_active == 1L) "y has a" else "ies have a"))
    )
  })

  # Which level's list is open on the Overview (3 alerts, 2 warnings, 1 severe), or NULL.
  # The area chosen in the in-force list, for the message panel. Choosing it again, or the close button (an empty id), clears it.
  ov_picked <- reactiveVal(NULL)
  observeEvent(input$ov_pick, {
    id <- gsub("[^A-Za-z0-9_.-]", "", input$ov_pick %||% "")
    ov_picked(if (!nzchar(id) || identical(ov_picked(), id)) NULL else id)
  }, ignoreInit = TRUE)
  ov_level <- reactiveVal(NULL)
  observeEvent(input$ov_level, {
    l <- as.integer(input$ov_level)
    ov_level(if (identical(ov_level(), l)) NULL else l)
  })

  output$ov_inforce <- renderUI({
    f <- inforce_rv()
    if (is.null(f)) {
      return(tags$p(class = "text-muted",
        if (has_gap("flood_warnings_current")) gap_text("flood_warnings_current", "Warnings in force")
        else "Warnings in force could not be loaded."))
    }
    n <- function(level) length(unique(f$flood_area_id[f$severity_level == level]))
    open <- ov_level()
    icon_for <- c(`3` = "alert", `2` = "warning", `1` = "severe")
    card <- function(level, label) {
      tags$button(type = "button", class = paste("stat-card stat-btn", paste0("lvl-", level), if (n(level) == 0L) "zero", if (identical(open, level)) "open"),
                  `aria-pressed` = tolower(as.character(identical(open, level))), `aria-controls` = "ov_inforce_list",
                  onclick = sprintf("Shiny.setInputValue('ov_level', %d, {priority: 'event'});", level),
                  tags$span(class = "stat-top", warning_icon(icon_for[[as.character(level)]]), tags$span(class = "stat-num", n(level))),
                  tags$span(class = "stat-label", label),
                  tags$span(class = "stat-hint", if (n(level) == 0L) "None in force" else if (identical(open, level)) "Show all" else "Show only these"))
    }
    fmt <- function(x) ifelse(is.na(x), "-", format(as.POSIXct(x, tz = "UTC"), "%a %d %b %H:%M"))
    lvl_word <- c(`1` = "Severe", `2` = "Warning", `3` = "Alert")
    pick_js <- function(id) sprintf("Shiny.setInputValue('ov_pick','%s',{priority:'event'});", gsub("[^A-Za-z0-9_.-]", "", id))
    picked <- ov_picked()
    rows <- if (is.null(open)) f[order(f$severity_level)] else f[severity_level == open]
    heading <- if (is.null(open)) sprintf("In force now (%d)", nrow(rows))
               else sprintf("%s in force (%d)", c("1" = "Severe flood warnings", "2" = "Flood warnings", "3" = "Flood alerts")[[as.character(open)]], nrow(rows))
    list_ui <- tags$div(id = if (is.null(open)) "ov_inforce_all" else "ov_inforce_list", class = "ov-inforce-list",
      tags$h3(class = "ov-list-h", heading),
      if (nrow(rows) == 0L) tags$p(class = "text-muted", "None in force.") else
        tags$div(class = "ov-pick-wrap",
          tags$table(class = "ov-table ov-pick",
            tags$thead(tags$tr(tags$th("Level"), tags$th("Target Area"), tags$th("County"), tags$th("Since"))),
            tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
              r <- rows[i]
              nm <- if (is.na(r$description) || !nzchar(r$description)) r$flood_area_id else r$description
              tags$tr(class = paste("clickable", if (identical(picked, r$flood_area_id)) "selected"), tabindex = "0", role = "button",
                      `aria-pressed` = tolower(as.character(identical(picked, r$flood_area_id))), onclick = pick_js(r$flood_area_id),
                      onkeydown = sprintf("if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); %s }", pick_js(r$flood_area_id)),
                      tags$td(tags$span(class = paste("lvl-chip", paste0("lvl-", r$severity_level)), lvl_word[[as.character(r$severity_level)]])),
                      tags$td(tags$strong(nm)), tags$td(field_or_dash(r$county)), tags$td(class = "since", fmt(r$time_severity_changed)))
            })))))
    row <- inforce_pick(f, picked)
    detail_ui <- if (!is.null(row)) {
      nm <- if (is.na(row$description) || !nzchar(row$description)) row$flood_area_id else row$description
      tags$div(class = "ov-detail", role = "region", `aria-label` = "Current message for the selected area",
        tags$div(class = "ov-detail-head",
          tags$span(class = paste("lvl-chip", paste0("lvl-", row$severity_level)), lvl_word[[as.character(row$severity_level)]]),
          tags$strong(nm),
          tags$button(type = "button", class = "ov-detail-close", `aria-label` = "Close the message", onclick = pick_js(""), HTML("&times;"))),
        tags$div(class = "ov-detail-meta",
          paste(c(if (!is.na(row$county) && nzchar(row$county)) row$county, if (!is.na(row$river_or_sea) && nzchar(row$river_or_sea)) row$river_or_sea), collapse = " - ")),
        tags$div(class = "ov-detail-meta", sprintf("Raised %s, at this level since %s%s", fmt(row$time_raised), fmt(row$time_severity_changed),
                                                   if (!is.null(row$time_message_changed) && !is.na(row$time_message_changed)) sprintf(", message updated %s", fmt(row$time_message_changed)) else "")),
        tags$h3(class = "ov-detail-h", "Current message"),
        tags$p(class = "ov-msg", inforce_message_text(row$message)),
        tags$div(class = "ov-detail-actions", HTML(area_report_link(row$flood_area_id, "View in Target Area Summary", class = "btn btn-primary btn-sm"))))
    }
    if (inforce_is_quiet(f) && is.null(open)) {
      return(tagList(
        tags$p(class = "app-caption", "Areas with each in force now, counted once however many constituencies they cover."),
        tags$div(class = "ov-quiet-inforce",
          tags$span(class = "icons", warning_icon("alert"), warning_icon("warning"), warning_icon("severe")),
          tags$span(class = "txt", tags$strong("Nothing in force."), " No flood alerts, flood warnings or severe flood warnings.")),
        uiOutput("ov_exposure")))
    }
    tagList(
      tags$p(class = "app-caption", "Areas counted once, however many constituencies they cover. Select a count to filter, or an area to read its message."),
      tags$div(class = "ov-grid ov-inforce", card(3L, "flood alerts"), card(2L, "flood warnings"), card(1L, "severe flood warnings")),
      detail_ui,
      list_ui,
      uiOutput("ov_exposure")
    )
  })

  # Who is under the areas in force now, from the exposure tables. Quiet when they are not built or cannot be read: no banner, no message.
  ov_exposure_data <- reactive({
    f <- inforce_rv(); req(f, nrow(f) > 0L)
    ex <- tryCatch(fetch_area_exposure(), error = function(e) NULL)
    pairs <- tryCatch(fetch_area_overlap_pairs(), error = function(e) NULL)
    inforce_exposure_summary(f, ex, pairs)
  })

  output$ov_exposure <- renderUI({
    s <- tryCatch(ov_exposure_data(), error = function(e) NULL)
    if (is.null(s) || nrow(s) == 0L) return(NULL)
    # Rounded to the nearest 10 above 100. At 100 or less the figure is shown as it is: rounding 2 people to "about 0" contradicts the Target Area page.
    n <- function(v) { v <- as.numeric(v); formatC(ifelse(v <= 100, round(v), round(v, -1L)), format = "d", big.mark = ",") }
    line <- function(r) {
      what <- if (r$kind == "flood_warning") "flood warning" else "flood alert"
      tags$li(sprintf("In the %d %s area%s in force: about %s people in about %s households, of whom about %s are in a High or Medium band for rivers and the sea.%s",
                      r$areas, what, if (r$areas == 1L) "" else "s", n(r$people), n(r$households), n(r$people_at_risk),
                      if (r$matched < r$areas) sprintf(" Figures for %d of the %d areas are not held.", r$areas - r$matched, r$areas) else ""))
    }
    tags$div(class = "ov-exposure",
      tags$h3("Who is in these areas"),
      tags$ul(lapply(seq_len(nrow(s)), function(i) line(s[i, ]))),
      tags$p(class = "app-caption", "Counted from the address points inside each area. Warnings are counted against warnings and alerts against alerts. People in more than one area are counted once, and figures above 100 are rounded to the nearest 10. Rivers and the sea only."))
  })

  output$ov_outlook <- renderUI({
    d <- ov_data()
    if (is.null(d$sit)) return(tags$p(class = "text-muted", "The five-day outlook for the current statement is still being prepared. It appears here when the pipeline has finished it."))
    base <- tryCatch(as.Date(substr(d$sit$fgs_issued_at[1L], 1L, 10L)), error = function(e) NA)
    cells <- lapply(1:5, function(k) {
      r <- d$sit[[paste0("fgs_rank_day", k)]]
      worst <- max(r, 0L, na.rm = TRUE)
      day_label <- paste0("Day ", k, if (!is.na(base)) paste0(": ", format(base + k - 1L, "%a %d %b")) else "")
      n_med <- sum(r >= 3L, na.rm = TRUE)
      tags$div(class = "ov-day",
        tags$div(class = "d", day_label),
        tags$div(class = "heat", style = paste0("background:", RANK_HEX[worst + 1L], ";"), title = paste("Highest risk:", RANK_LABELS[worst + 1L])),
        tags$div(rank_chip(worst)),
        tags$div(class = "n", tags$span(class = "n-big", n_med), " at Medium or above"))
    })
    if (outlook_is_quiet(d$sit)) {
      worst_all <- max(vapply(1:5, function(k) max(d$sit[[paste0("fgs_rank_day", k)]], 0L, na.rm = TRUE), numeric(1)))
      return(tags$div(class = "ov-quiet-outlook",
        tags$p(class = "ov-quiet-line", tags$strong("No constituency at Medium risk or above"), " on any of the next five days.",
               if (worst_all >= 1L) paste0(" The highest forecast risk is ", RANK_LABELS[worst_all + 1L], ".")),
        tags$div(class = "ov-quiet-strip", lapply(1:5, function(k) {
          w <- max(d$sit[[paste0("fgs_rank_day", k)]], 0L, na.rm = TRUE)
          tags$div(class = "seg", title = paste0(if (!is.na(base)) format(base + k - 1L, "%a %d %b") else paste("Day", k), ": highest risk ", RANK_LABELS[w + 1L]),
                   tags$div(class = "bar", style = paste0("background:", RANK_HEX[w + 1L], ";")),
                   tags$div(class = "lab", if (!is.na(base)) format(base + k - 1L, "%a") else paste("Day", k)))
        }))))
    }
    tags$div(class = "ov-outlook", cells)
  })

  output$sit_watch <- renderUI({
    d <- tryCatch(situation_latest_clean(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    # Forecast risk at Low or above, or any warning or alert in force: a constituency with warnings out and no forecast polygon is still active.
    top <- d[fgs_worst_rank >= 2L | isTRUE_vec(has_active_warning)][order(-fgs_worst_rank, -severe_warnings, -warnings, -alerts, -fgs_escalated, constituency_name)]
    n_all <- nrow(top); top <- head(top, 8L)
    if (nrow(top) == 0L) return(tags$p(class = "text-muted", "No constituency is forecast at Low risk or above, and none has a warning or alert in force."))
    rows <- lapply(seq_len(nrow(top)), function(i) {
      r <- top[i]
      flags <- c(if (isTRUE(r$fgs_escalated)) "Escalated",
                 if (r$severe_warnings > 0L) sprintf("%d severe warning%s", r$severe_warnings, if (r$severe_warnings > 1L) "s" else ""),
                 if (r$warnings > 0L) sprintf("%d warning%s", r$warnings, if (r$warnings > 1L) "s" else ""),
                 if (r$alerts > 0L) sprintf("%d alert%s", r$alerts, if (r$alerts > 1L) "s" else ""))
      tags$tr(class = "clickable", onclick = goto_js(r$constituency_id),
        tags$td(tags$a(href = "#", onclick = "return false;", tags$strong(r$constituency_name)), tags$br(),
                tags$span(class = "demo-note", if (is.na(r$mp_name)) "Seat vacant" else r$mp_name)),
        tags$td(rank_chip(r$fgs_worst_rank), tags$br(),
                tags$span(class = "demo-note", if (is.na(r$fgs_worst_date)) "No forecast risk" else format(as.Date(r$fgs_worst_date), "%a %d %b"))),
        tags$td(if (length(flags)) paste(flags, collapse = "; ") else tags$span(class = "demo-note", "None")))
    })
    tagList(
      tags$table(class = "ov-table",
                 tags$thead(tags$tr(tags$th("Constituency"), tags$th("Worst risk"), tags$th("In force or changed"))),
                 tags$tbody(rows)),
      tags$div(class = "ov-foot", sprintf("Showing %d of %d at Low or above or with a warning or alert in force. Click a row to see it on the map. ", nrow(top), n_all),
               tags$span("The full table is below."))
    )
  })

  output$sit_changes <- renderUI({
    ch <- changes()
    if (is.null(ch)) {
      return(tags$p(class = "text-muted",
        if (has_gap("fgs_constituency_changes")) gap_text("fgs_constituency_changes", "Change tracking")
        else "Changes against the previous statement could not be loaded."))
    }
    per <- summarise_changes(ch)
    headline <- headline_counts_message(changes_log(), nrow(per))
    if (nrow(per) == 0L) {
      return(tagList(
        tags$p(class = "text-muted", no_change_message(recent_rv(), sit_statement_id(), changes_log())),
        if (!is.null(headline)) tags$p(class = "text-muted", headline)))
    }
    n_up <- sum(per$up); n_down <- sum(!per$up)
    show <- rbind(head(per[up == TRUE], 5L), head(per[up == FALSE], 3L))
    rows <- lapply(seq_len(nrow(show)), function(i) {
      r <- show[i]
      tags$tr(class = "clickable", onclick = goto_js(r$constituency_id),
        tags$td(tags$a(href = "#", onclick = "return false;", r$constituency_name)),
        tags$td(rank_chip(r$previous_rank), HTML(" &rarr; "), rank_chip(r$new_rank)),
        tags$td(class = "demo-note", format(as.Date(r$forecast_date), "%a %d")))
    })
    tagList(
      tags$p(tags$strong(n_up), " up, ", tags$strong(n_down), " down (constituencies)."),
      tags$table(class = "ov-table", tags$tbody(rows)),
      if (!is.null(headline)) tags$p(class = "text-muted mt-2 mb-0", headline),
      tags$div(class = "ov-foot", "Rises first. ", nav_link("Open the map", "Overview"))
    )
  })

  output$ov_foot <- renderUI({
    tags$div(class = "ov-foot mt-3",
             "Forecast and warnings are separate measures and are not combined. ",
             "The map, the headline and the outlook are for the newest statement; earlier ones are under History. ",
             nav_link("How each figure is calculated", "Guide"), ".")
  })

  # ---------------------------------------------------------------------------
  # Exports tab. The area links are fetched when the tab is first opened (they are the largest table); the constituency list and the
  # drafts are already loaded. The builders are pure (helpers.R). The files hold everything, whatever the nations filter says.
  # ---------------------------------------------------------------------------
  exp_started  <- reactiveVal(FALSE)
  exp_links_rv <- reactiveVal(NULL)
  observeEvent(input$main_tabs, {
    if (!identical(input$main_tabs, "Exports") || exp_started()) return()
    exp_started(TRUE)
    exp_links_rv(safe_fetch(fetch_area_constituency_links))
  })

  exp_links <- reactive(add_ea_area(exp_links_table(exp_links_rv(), isTRUE(input$exp_all_overlaps)), "Area code", tryCatch(area_owners_d(), error = function(e) NULL)))
  exp_cons  <- reactive(exp_constituency_table(tryCatch(situation_latest_clean(), error = function(e) NULL)))
  exp_mail  <- reactive({
    b <- briefing_rv()
    st <- review_status()
    if (!is.null(b) && length(st) > 0L) {                       # a review recorded in this demonstration session
      b <- copy(b); idx <- match(b$constituency_id, names(st)); hit <- !is.na(idx)
      b[hit, `:=`(status = unname(st[idx[hit]]))]
    }
    exp_email_table(b)
  })

  exp_stamp <- function() format(Sys.time(), "%Y%m%d_%H%M")

  output$exp_links_note <- renderUI({
    if (!exp_started()) return(tags$p(class = "app-caption", "Open this tab to load the areas."))
    l <- exp_links_rv()
    if (is.null(l)) return(tags$p(class = "text-muted",
      if (has_gap("ea_area_constituency_lookup")) gap_text("ea_area_constituency_lookup", "The area links") else "The area links could not be loaded."))
    x <- exp_links()
    tags$p(class = "app-caption", sprintf("%s rows: %s areas and %s constituencies.", format(nrow(x), big.mark = ","),
                                          format(length(unique(x[["Area code"]])), big.mark = ","), format(length(unique(x[["Constituency ID"]])), big.mark = ",")))
  })
  output$exp_cons_note <- renderUI({
    x <- exp_cons()
    if (nrow(x) == 0L) return(tags$p(class = "text-muted", "The constituency list could not be loaded."))
    tags$p(class = "app-caption", sprintf("%s constituencies, %s without a matched MP.", format(nrow(x), big.mark = ","), format(sum(x$MP == "(vacant or unmatched)"), big.mark = ",")))
  })
  output$exp_mail_note <- renderUI({
    x <- exp_mail()
    if (nrow(x) == 0L) return(tags$p(class = "text-muted", "No briefing drafts are held for the latest statement."))
    n_none <- sum(is.na(x[["To (MP email)"]]) | !nzchar(trimws(x[["To (MP email)"]])))
    tags$p(class = "app-caption", sprintf("Statement %s: %s drafts%s.", x$Statement[1L], format(nrow(x), big.mark = ","),
                                          if (n_none > 0L) sprintf(", %d without an email address", n_none) else ""))
  })

  output$download_exp_links <- downloadHandler(
    filename = function() sprintf("flood_areas_by_constituency_%s.csv", exp_stamp()),
    content  = function(file) data.table::fwrite(exp_links(), file, bom = TRUE))
  output$download_exp_cons <- downloadHandler(
    filename = function() sprintf("constituencies_and_mps_%s.csv", exp_stamp()),
    content  = function(file) data.table::fwrite(exp_cons(), file, bom = TRUE))
  output$download_exp_mail <- downloadHandler(
    filename = function() { x <- exp_mail(); sprintf("briefing_emails_statement_%s_%s.csv", if (nrow(x)) x$Statement[1L] else "none", exp_stamp()) },
    content  = function(file) data.table::fwrite(exp_mail(), file, bom = TRUE, quote = TRUE))

  # The Guide (guide.R): how each product is calculated. The text is static; the
  # worked example uses the latest situation table, and a card notes any table
  # the pipeline has not built yet.
  output$guide_body <- renderUI({
    sit <- tryCatch(situation_latest_clean(), error = function(e) NULL)
    guide_body_ui(guide_settings(), gaps = data_gaps(), sit = sit)
  })


  # ---------------------------------------------------------------------------
  # Auto-refresh.
  #
  # The pipeline publishes every 30 to 60 minutes. Every
  # FGS_AUTO_REFRESH_SECONDS this runs one cheap query (a signature of the
  # newest statement and the latest health check) and reloads only when it
  # has changed, so an idle tab costs almost nothing and a long-open tab
  # does not go stale. Set the variable to 0 to turn it off.
  # ---------------------------------------------------------------------------

  last_signature <- reactiveVal(NULL)

  if (AUTO_REFRESH_SECONDS > 0) {
    observe({
      invalidateLater(AUTO_REFRESH_SECONDS * 1000, session)
      sig <- safe_fetch(fetch_data_signature)
      if (is.null(sig) || is.na(sig)) return()
      old <- isolate(last_signature())
      last_signature(sig)
      cache_set_signature(sig)
      if (!is.null(old) && !identical(old, sig)) {
        cache_clear()
        reset_gaps()
        load_statements(keep_selected = TRUE)
        load_products()
        data_version(isolate(data_version()) + 1L)
        # A feed that failed is tried again on its own (see retry_feeds), since this signature will not look new a second time.
        if (length(isolate(feeds_failed())) == 0L) showNotification("New pipeline data loaded.", type = "message", duration = 6, id = "new_data")
        else showNotification("The pipeline has published new data, but some of it could not be read. The app will keep trying.", type = "warning", duration = 12, id = "new_data")
      }
    })
  }


  # ---------------------------------------------------------------------------
  # Shareable views.
  #
  # The URL follows the current tab, statement, day and filters, so "copy the
  # address bar" (or the header button) shares exactly this view. Inputs that
  # are actions or selections, not view state, are excluded.
  # ---------------------------------------------------------------------------

  bookmark_static <- c(
    "timing_page", "nl_go", "nl_find", "nl_place",
    "refresh_data", "show_health", "goto_constituency", "exp_pick", "nav_to",
    "rv_reviewed", "rv_sent", "rv_rejected", "demo_reset",
    "area_row_click", "download_ea_areas", "download_situation",
    "copy_link_click", "save_view", "goto_gauge", "area_open", "area_report", "ov_pick", "rep_pick", "areas_open_selected", "download_exp_links", "download_exp_cons", "download_exp_mail", "download_exp_areas",
    "download_areas", "download_const_exp", "download_const_brief", "download_exp_bands", "download_exp_responders", "download_area_cells", "download_area_issues",
    "download_area_brief", "download_area_sites", "download_brief_pdf", "download_briefs_csv", "download_tb", "download_ah", "download_ah_detail", "download_eh", "download_eh_areas", "download_gv",
    "econ_try_open_a", "econ_try_open_t", "econ_try_open_g", "econ_try_open_a_clear", "econ_try_open_t_clear", "econ_try_open_g_clear", "econ_try_apply",
    "econ_try_low", "econ_try_central", "econ_try_high",
    "situation_table_rows_selected", "situation_table_row_last_clicked",
    "situation_table_cell_clicked", "situation_table_rows_current",
    "situation_table_rows_all", "situation_table_state", "situation_table_search",
    "live_map_bounds", "live_map_center", "live_map_zoom", "live_map_click",
    "live_map_shape_click", "live_map_shape_mouseover", "live_map_shape_mouseout",
    "live_map_groups", "live_map_marker_click", "live_map_marker_mouseover", "live_map_marker_mouseout")
  # Table and map mechanics are dropped whatever tab they sit on, including ones that appear later (see bookmark_noise in helpers.R).
  observe(setBookmarkExclude(union(bookmark_static, bookmark_noise(names(input)))))

  # The chosen area travels in the link as saved state, because its picker is filled after the page loads and cannot restore itself.
  restored_area <- reactiveVal(NULL)
  onBookmark(function(state) state$values$area_pick <- isolate(input$area_pick))
  onRestored(function(state) restored_area(state$values$area_pick))

  # Copy link saves the view on the server and sends the short link back for the browser to copy (see the copy_link handler in design.R). The address
  # bar is left alone: a long address in it is what the gateway refused.
  observeEvent(input$copy_link_click, session$doBookmark(), ignoreInit = TRUE)

  # Saved views use the same saved state. The browser asks for one with a name; the link goes back to be kept there, and no box opens.
  save_view_pending <- reactiveVal(NULL)
  observeEvent(input$save_view, {
    save_view_pending(list(name = clean_view_name(input$save_view$name, view_title(input$main_tabs)), view = view_title(input$main_tabs)))
    session$doBookmark()
  }, ignoreInit = TRUE)
  onBookmarked(function(url) {
    p <- isolate(save_view_pending())
    if (!is.null(p)) { save_view_pending(NULL); session$sendCustomMessage("view_saved", list(name = p$name, url = url, view = p$view)); return(invisible()) }
    session$sendCustomMessage("copy_link", list(url = url))
    # What the app produced, in a box that wraps, so a wrong link can be read and traced (a notification truncates a long address).
    showModal(modalDialog(title = "The link the app made", easyClose = TRUE, footer = modalButton("Close"),
      tags$p("This is the link the app made, and it has been copied."),
      tags$textarea(readonly = NA, rows = 5, style = "width:100%;font-family:monospace;font-size:13px;", onclick = "this.select();", url),
      tags$p(class = "small text-muted", sprintf("%d characters. Saved on the %s. Short links contain _state_id_ and nothing after it but a code.", nchar(url), getShinyOption("bookmarkStore", default = "disable")))))
  })
  output$build_stamp <- renderUI(sprintf("Build %s. Shared links are saved on the %s.", APP_BUILD, getShinyOption("bookmarkStore", default = "disable")))


  # ---------------------------------------------------------------------------
  # Stale-data banner.
  #
  # Shown above every tab when the pipeline is failing, needs attention, has
  # stopped updating its own health table, or cannot be read. The decision
  # lives in stale_status() (helpers.R). Re-evaluated every minute so the
  # "stopped updating" case appears without anyone clicking anything.
  # ---------------------------------------------------------------------------

  output$stale_banner <- renderUI({
    invalidateLater(60000, session)
    st <- stale_status(health_rv(), stale_hours = STALE_HOURS)
    if (st$level == "ok") return(NULL)
    tags$div(
      class = paste("stale-banner", if (st$level == "warn") "stale-warn" else "stale-bad"),
      role  = "alert",
      tags$span(st$message),
      tags$button(type = "button", class = "btn btn-link",
                  onclick = "Shiny.setInputValue('show_health', Math.random());", "Details")
    )
  })


  # ---------------------------------------------------------------------------
  # "Data as of": which data the open view is built from, and how old it is (from data_sources), and the Data health page.
  # ---------------------------------------------------------------------------

  output$data_as_of <- renderUI({
    invalidateLater(300000, session)
    data_as_of_ui(sources_rv(), if (is.null(input$main_tabs)) "Overview" else input$main_tabs)
  })

  dh_started <- reactiveVal(FALSE)
  observeEvent(input$main_tabs, if (identical(input$main_tabs, "Data health")) dh_started(TRUE), ignoreNULL = TRUE)
  dh_counts_data <- reactive({
    req(dh_started()); data_version()
    tryCatch(fetch_table_counts(), error = function(e) NULL)
  })
  output$dh_freshness <- renderUI(freshness_table_ui(sources_rv()))
  output$dh_counts    <- renderUI(completeness_table_ui(dh_counts_data()))
  output$dh_runs <- renderUI({
    req(dh_started()); data_version()
    job_runs_ui(tryCatch(as.data.table(fetch_job_runs()), error = function(e) NULL))
  })
  output$dh_gaps <- renderUI({
    req(dh_started()); data_version()
    g <- tryCatch(fetch_nafra_gaps(), error = function(e) NULL)
    cn <- dh_counts_data()
    total <- if (is.null(cn)) NA_real_ else sum(cn$rows[cn$label %in% c("Flood warning areas", "Flood alert areas")], na.rm = TRUE)
    nafra_gaps_ui(g, if (is.na(total) || total == 0) NA_real_ else total)
  })

  # ---------------------------------------------------------------------------
  # My watchlist. The list lives in the browser; the page script sends it as input$watchlist. Each item shows what is in force now, the forecast and what changed.
  # Nothing is written anywhere. A site shows the status of the target area it lies in.
  # ---------------------------------------------------------------------------

  output$sit_star <- renderUI({
    row <- input$situation_table_rows_selected; req(row)
    d <- situation_filtered(); req(row <= nrow(d))
    tags$p(watch_star("constituency", d$constituency_id[row], d$constituency_name[row]))
  })

  watch <- reactive(parse_watchlist(input$watchlist))
  wl_open <- reactive(identical(input$main_tabs, "My watchlist"))

  wl_site_info <- reactive({
    req(wl_open()); w <- watch(); ids <- w$id[w$kind == "site"]
    if (length(ids) == 0L) return(NULL)
    tryCatch(fetch_site_areas(ids), error = function(e) NULL)
  })

  # The target areas to describe: the ones watched, and the ones the watched sites lie in.
  wl_area_rows_all <- reactive({
    req(wl_open()); w <- watch(); data_version()
    sa <- wl_site_info()
    ids <- unique(c(w$id[w$kind == "area"], if (!is.null(sa)) as.character(sa$area_id)))
    if (length(ids) == 0L) return(NULL)
    known <- tryCatch(as.data.table(areas_all()), error = function(e) NULL)
    nm <- w$name[match(ids, ifelse(w$kind == "area", w$id, NA))]
    if (!is.null(known)) { k <- match(ids, known$area_id); nm <- ifelse(is.na(k), nm, known$area_name[k]) }
    nm[is.na(nm)] <- ids[is.na(nm)]
    cur <- current_statement()
    fc_known <- !is.null(cur)
    fc <- if (is.null(cur)) NULL else data.table::rbindlist(lapply(1:5, function(dd) {
      x <- tryCatch(as.data.table(fetch_ea_areas_for_statement(cur$statement_id, dd)), error = function(e) { fc_known <<- FALSE; NULL })
      if (is.null(x) || nrow(x) == 0L) return(NULL)
      x <- x[ea_area_code %in% ids, .(ea_area_code, risk_colour, risk_level)]; x[, day_index := dd]; x
    }), use.names = TRUE, fill = TRUE)
    wd <- tryCatch(fetch_recent_withdrawals(ids), error = function(e) NULL)
    watch_area_rows(data.frame(kind = "area", id = ids, name = nm, stringsAsFactors = FALSE), inforce_rv(), if (fc_known) watch_forecast_worst(fc), wd)
  })

  output$wl_empty <- renderUI({
    if (nrow(watch()) > 0L) return(NULL)
    tags$div(class = "alert alert-secondary", role = "status", tags$strong("Nothing is on your watchlist yet. "),
             "Open a Target Area, a constituency or a critical site and choose Watch.")
  })

  output$wl_areas <- renderUI({
    req(wl_open()); w <- watch(); wa <- w[w$kind == "area", , drop = FALSE]
    if (nrow(wa) == 0L) return(NULL)
    r <- wl_area_rows_all(); r <- r[match(wa$id, r$id), , drop = FALSE]
    tagList(tags$h2("Target areas"), watch_table_ui(r, first = "Target area"))
  })

  output$wl_cons <- renderUI({
    req(wl_open()); w <- watch(); wc <- w[w$kind == "constituency", , drop = FALSE]
    if (nrow(wc) == 0L) return(NULL)
    r <- watch_constituency_rows(wc, tryCatch(situation_latest_clean(), error = function(e) NULL))
    tagList(tags$h2("Constituencies"), watch_table_ui(r, first = "Constituency"),
            tags$p(class = "app-caption watch-note", "The forecast change is against the previous Flood Guidance Statement, not against yesterday."))
  })

  output$wl_sites <- renderUI({
    req(wl_open()); w <- watch(); ws <- w[w$kind == "site", , drop = FALSE]
    if (nrow(ws) == 0L) return(NULL)
    sa <- wl_site_info()
    r <- watch_site_rows(ws, sa, wl_area_rows_all())
    tagList(tags$h2("Critical sites"), watch_table_ui(r, with_band = TRUE, first = "Site"),
            tags$p(class = "app-caption watch-note", "A site has no warning of its own. The warning shown is the target area's, and the band is the site's own rivers and sea band. Restricted: handle as the data is classified."))
  })

  # ---------------------------------------------------------------------------
  # Compare constituencies. Two pickers; the figures that move come from the situation table, the baseline from the exposure table and the history from
  # the warning episodes. Each side is described by compare_profile(), so a missing source leaves "not available" rather than an error.
  # ---------------------------------------------------------------------------
  cmp_open <- reactive(identical(input$main_tabs, "Compare constituencies"))
  cmp_sit <- reactive({ req(cmp_open()); data_version(); tryCatch(as.data.table(situation_latest_clean()), error = function(e) NULL) })

  observeEvent(cmp_sit(), {
    s <- cmp_sit(); req(!is.null(s), nrow(s) > 0L)
    ch <- stats::setNames(s$constituency_id, ifelse(is.na(s$constituency_name), s$constituency_id, s$constituency_name))
    ch <- ch[order(names(ch))]
    updateSelectizeInput(session, "cmp_a", choices = c(Choose = "", ch), selected = isolate(input$cmp_a) %||% "", server = FALSE)
    updateSelectizeInput(session, "cmp_b", choices = c(Choose = "", ch), selected = isolate(input$cmp_b) %||% "", server = FALSE)
  }, ignoreNULL = TRUE)

  cmp_exposure <- reactive({ req(cmp_open()); data_version(); tryCatch(as.data.table(fetch_constituency_exposure()), error = function(e) NULL) })

  cmp_profile <- function(id) {
    s <- cmp_sit(); sit <- if (is.null(s)) NULL else as.data.frame(s[constituency_id == id])
    e <- cmp_exposure(); ex <- if (is.null(e)) NULL else as.data.frame(e[constituency_code == id])
    nm <- if (!is.null(sit) && nrow(sit) == 1L && !is.na(sit$constituency_name)) sit$constituency_name else if (!is.null(ex) && nrow(ex) == 1L) ex$constituency_name else id
    sid <- if (is.null(s) || nrow(s) == 0L) NA else suppressWarnings(as.integer(s$fgs_statement_id[1L]))
    pot <- if (is.na(sid)) NULL else tryCatch(fetch_potential_area_list(sid, 2L), error = function(e) NULL)
    links <- tryCatch(fetch_area_constituency_links(), error = function(e) NULL)
    flags <- constituency_flags(inforce_rv(), pot, links, id)
    ep <- tryCatch(fetch_warning_episodes(id), error = function(e) NULL)
    compare_profile(id, nm, sit, ex, flags, if (is.null(ep)) NULL else area_issue_summary(ep))
  }

  output$cmp_out <- renderUI({
    req(cmp_open()); a <- input$cmp_a; b <- input$cmp_b
    if (is.null(a) || is.null(b) || !nzchar(a) || !nzchar(b))
      return(tags$div(class = "alert alert-secondary", role = "status", "Choose two constituencies to compare."))
    if (identical(a, b)) return(tags$div(class = "alert alert-secondary", role = "status", "Choose two different constituencies."))
    compare_ui(cmp_profile(a), cmp_profile(b))
  })

  # ---------------------------------------------------------------------------
  # LRF Situation. Each Local Resilience Forum with what is in force inside it now and how many more target areas lie under a forecast risk polygon. The forums
  # and their link to the target areas come from job 41; until it has run the page says so.
  # ---------------------------------------------------------------------------
  lrf_open <- reactive(input$main_tabs %in% c("LRF Situation", "LRF exposure", "LRF history"))
  lrf_shapes <- reactive({ req(lrf_open()); tryCatch(fetch_lrf_shapes(), error = function(e) NULL) })
  lrf_links  <- reactive({ req(lrf_open()); tryCatch(as.data.table(fetch_lrf_links()), error = function(e) NULL) })
  lrf_roll <- reactive({
    req(lrf_open()); data_version()
    sh <- lrf_shapes(); lk <- lrf_links(); req(!is.null(sh), !is.null(lk))
    cur <- current_statement()
    pot <- if (is.null(cur)) NULL else tryCatch(fetch_potential_area_list(as.integer(cur$statement_id), 2L), error = function(e) NULL)
    lrf_rollup(inforce_rv(), pot, lk, sf::st_drop_geometry(sh))
  })

  output$lrf_note <- renderUI({
    req(lrf_open())
    if (is.null(lrf_shapes()) || is.null(lrf_links()))
      return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "),
                      "The Local Resilience Forum boundaries are not in the warehouse. Run job 41 (load LRF boundaries); this page fills in when it has."))
    tagList(
      tags$p(class = "app-caption", "A target area is counted in a forum when at least 1% of it lies inside, so an area on a border counts in both forums. Potential means a target area not yet in force that lies under a forecast risk polygon of Low or above in the latest statement."),
      uiOutput("lrf_kpis"))
  })
  output$lrf_kpis <- renderUI({
    r <- lrf_roll(); n <- kpi_total
    kpi_cards(list(list(label = "Forums affected", value = places_affected(r$worst), of = nrow(r)),
                   list(label = "Severe flood warnings", value = n(r$severe), tone = "sev"), list(label = "Flood warnings", value = n(r$warnings), tone = "warn"),
                   list(label = "Flood alerts", value = n(r$alerts), tone = "alert"), list(label = "Potential (forecast)", value = n(r$potential), tone = "fc")))
  })

  output$lrf_map <- leaflet::renderLeaflet({
    m <- leaflet::setView(leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap), lng = -1.5, lat = 52.8, zoom = 6)
    sh <- lrf_shapes(); req(!is.null(sh)); r <- lrf_roll(); req(nrow(r) > 0L)
    k <- match(sh$lrf_id, r$lrf_id)
    pop <- rollup_popup(r[k, , drop = FALSE])
    leaflet::addPolygons(m, data = sh, group = "lrf", layerId = ~lrf_id, color = "#0B0C0C", weight = 1.5, fillColor = level_colour(r$worst[k]), fillOpacity = 0.55, popup = pop,
                         highlightOptions = leaflet::highlightOptions(weight = 3, bringToFront = TRUE))
  })

  output$lrf_table <- DT::renderDataTable({
    r <- lrf_roll()
    tbl <- data.table(Forum = htmltools::htmlEscape(sub(" Forum$", "", r$name)), Areas = r$areas, Severe = r$severe, Warnings = r$warnings, Alerts = r$alerts,
                      Potential = r$potential, Level = level_cell(r$worst))
    DT::datatable(tbl, rownames = FALSE, selection = "single", escape = FALSE, class = "compact quiet-rows",
                  options = list(pageLength = 40, dom = "t", scrollX = TRUE, ordering = FALSE, rowCallback = DT::JS("function(row, d) { if (String(d[6]).indexOf('>None<') > -1) { $(row).addClass('quiet'); } }")))
  })
  output$lrf_detail <- renderUI({
    row <- input$lrf_table_rows_selected; req(row); r <- lrf_roll(); req(row <= nrow(r))
    x <- lrf_in_force_areas(inforce_rv(), lrf_links(), r$lrf_id[row])
    tagList(tags$h2(r$name[row]),
      if (is.null(inforce_rv())) tags$p(INFORCE_UNKNOWN)
      else if (nrow(x) == 0L) tags$p("Nothing is in force in this forum.")
      else tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Level"), tags$th("Target area"), tags$th("In force since (UTC)"))),
        tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(tags$td(x$level[i]), tags$td(x$area[i]), tags$td(if (is.na(x$since[i])) "" else format(x$since[i], "%d %b %H:%M")))))))
  })


  # ---------------------------------------------------------------------------
  # Exposure by Local Resilience Forum and by county or unitary authority. The people in the warning and alert areas of each, from the area exposure table and the
  # same area-to-place link the situation pages use. An area that lies in more than one place is shared between them by the share of it in each (lrf_exposure), so the
  # totals add up. One builder serves both pages: the authority boundaries are renamed to the forum columns, as for the situation pages.
  # ---------------------------------------------------------------------------
  expo_area_table <- reactive({ req(input$main_tabs %in% c("LRF exposure", "Local authority exposure", "EA area exposure")); tryCatch(as.data.table(fetch_area_exposure()), error = function(e) NULL) })
  build_exposure_page <- function(id, tab, shapes, links, place, missing_job, missing_what, map = TRUE, shared = TRUE) {
    out <- function(name) paste0(id, "_", name)
    open <- reactive(identical(input$main_tabs, tab))
    expo_roll <- reactive({
      sh <- shapes(); lk <- links(); ex <- expo_area_table(); req(!is.null(sh), !is.null(lk), !is.null(ex))
      lrf_exposure(ex, lk, sf::st_drop_geometry(sh))
    })
    # The exposure with what is in force now and what lies under the forecast, so the people figures sit beside the situation. In force first, then the people at risk.
    roll <- reactive({
      r <- expo_roll(); sh <- shapes(); lk <- links(); cur <- current_statement()
      pot <- if (is.null(cur)) NULL else tryCatch(fetch_potential_area_list(as.integer(cur$statement_id), 2L), error = function(e) NULL)
      sit <- lrf_rollup(inforce_rv(), pot, lk, sf::st_drop_geometry(sh))
      k <- match(r$lrf_id, sit$lrf_id)
      r$severe <- sit$severe[k]; r$warnings <- sit$warnings[k]; r$alerts <- sit$alerts[k]; r$potential <- sit$potential[k]
      for (cn in c("severe", "warnings", "alerts", "potential")) r[[cn]][is.na(k)] <- 0L
      # A place whose warnings could not be read is kept by the filter: it may have something in force.
      r$flagged <- is.na(r$severe) | (r$severe + r$warnings + r$alerts) > 0L | (!is.na(r$potential) & r$potential > 0L)
      if (isTRUE(input[[out("flagged")]])) r <- r[r$flagged, , drop = FALSE]
      r[order(-(r$severe + r$warnings + r$alerts > 0L), -r$severe, -r$warnings, -r$alerts, -r$hm_warning, r$name), , drop = FALSE]
    })
    output[[out("note")]] <- renderUI({
      req(open())
      if (is.null(shapes()) || is.null(links()))
        return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "),
                        sprintf("The %s are not in the warehouse. Run job %s; this page fills in when it has.", missing_what, missing_job)))
      if (is.null(expo_area_table()))
        return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "), "The area exposure table could not be read. Run job 35; this page fills in when it has."))
      r <- roll(); n <- function(v) formatC(round(sum(v)), format = "d", big.mark = ",")
      tagList(
        kpi_cards(list(list(label = "People in flood warning areas", value = n(r$people_warning)), list(label = "of them in a High or Medium band", value = n(r$hm_warning), tone = "warn"),
                       list(label = "People in flood alert areas", value = n(r$people_alert)), list(label = "of them in a High or Medium band", value = n(r$hm_alert), tone = "alert"))),
        tags$p(class = "app-caption", sprintf("These are the people who live inside each whole area, not a forecast of who will be flooded. %sFlood warning areas and flood alert areas overlap, so their people are counted apart and should not be added together. At risk means in a High or Medium band for rivers and the sea. In force now counts the target areas in force in the %s, and Potential the target areas not yet in force that lie under a forecast risk polygon of Low or above in the latest Flood Guidance Statement.",
                                                 if (shared) sprintf("An area that lies in more than one %s is shared between them by the share of it in each, so no person is counted twice in the totals. ", place) else "", place)))
    })
    if (map) {
      output[[out("map")]] <- leaflet::renderLeaflet({
        m <- leaflet::setView(leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap), lng = -1.5, lat = 52.8, zoom = 6)
        sh <- shapes(); req(!is.null(sh)); r <- roll(); req(nrow(r) > 0L)
        k <- match(sh$lrf_id, r$lrf_id); v <- r$people_hm[k]; keep <- !is.na(k); sh <- sh[keep, ]; k <- k[keep]; v <- v[keep]
        pal <- leaflet::colorNumeric(c("#F3F2F1", "#1D70B8", "#003078"), domain = c(0, max(v, 1, na.rm = TRUE)))
        n <- function(x) formatC(round(x), format = "d", big.mark = ",")
        nowtxt <- inforce_words(r$severe[k], r$warnings[k], r$alerts[k]); nowtxt[!nzchar(nowtxt)] <- "nothing"
        pop <- sprintf("<strong>%s</strong><br>In force now: %s<br>Flood warning areas: %s people, %s in a High or Medium band<br>Flood alert areas: %s people, %s in a High or Medium band",
                       htmltools::htmlEscape(r$name[k]), nowtxt, n(r$people_warning[k]), n(r$hm_warning[k]), n(r$people_alert[k]), n(r$hm_alert[k]))
        leaflet::addPolygons(m, data = sh, group = id, layerId = ~lrf_id, color = "#0B0C0C", weight = 1.5, fillColor = pal(v), fillOpacity = 0.6, popup = pop,
                             highlightOptions = leaflet::highlightOptions(weight = 3, bringToFront = TRUE))
      })
    }
    output[[out("table")]] <- DT::renderDataTable({
      r <- roll()
      tbl <- data.table(Place = htmltools::htmlEscape(sub(" Forum$", "", r$name)),
                        now = inforce_words(r$severe, r$warnings, r$alerts), pot = potential_words(r$potential),
                        a1 = as.integer(r$areas_warning), p1 = round(r$people_warning), h1 = round(r$hm_warning),
                        a2 = as.integer(r$areas_alert), p2 = round(r$people_alert), h2 = round(r$hm_alert))
      head <- htmltools::tags$table(class = "display", htmltools::tags$thead(
        htmltools::tags$tr(htmltools::tags$th(rowspan = 2, tools::toTitleCase(place)), htmltools::tags$th(rowspan = 2, "In force now"), htmltools::tags$th(rowspan = 2, "Potential"),
                           htmltools::tags$th(colspan = 3, class = "dt-center", "Flood warning areas"), htmltools::tags$th(colspan = 3, class = "dt-center", "Flood alert areas")),
        htmltools::tags$tr(lapply(c("Areas", "People", "At risk", "Areas", "People", "At risk"), htmltools::tags$th))))
      DT::datatable(tbl, container = head, rownames = FALSE, selection = "single", escape = FALSE, class = "compact quiet-rows",
                    options = list(pageLength = 40, dom = "t", scrollX = TRUE, order = list())) |>
        DT::formatRound(c("p1", "h1", "p2", "h2"), digits = 0, mark = ",") |>
        DT::formatStyle("now", fontWeight = "600", color = DT::styleEqual("Not available", "#505A5F", default = APP_SEVERE_HEX)) |> DT::formatStyle("pot", color = APP_WARNING_HEX)
    })
    output[[out("detail")]] <- renderUI({
      row <- input[[out("table_rows_selected")]]; req(row); r <- roll(); req(row <= nrow(r))
      # The selected row is an index into the table's own data, whatever order the reader has sorted it into.
      pid <- r$lrf_id[row]; ttl <- r$name[row]
      x <- lrf_exposure_areas(expo_area_table(), links(), pid, f = inforce_rv()); n <- function(v) formatC(round(v), format = "d", big.mark = ",")
      tagList(tags$h2(ttl),
        if (nrow(x) == 0L) tags$p(sprintf("No flood warning or flood alert area lies in this %s.", place))
        else tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Target Area"), tags$th("Kind"), tags$th("In force now"), if (shared) tags$th(sprintf("In this %s", place)), tags$th("People"), tags$th("High or Medium"))),
          tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(tags$td(x$area[i]), tags$td(x$kind[i]), tags$td(if (is.null(inforce_rv())) "Not available" else x$level[i]), if (shared) tags$td(sprintf("%d%%", round(100 * x$share[i]))), tags$td(n(x$people[i])), tags$td(n(x$hm[i])))))))
    })
    roll
  }
  lrfx_roll <- build_exposure_page("lrfx", "LRF exposure", lrf_shapes, lrf_links, "forum", "41 (load LRF boundaries)", "Local Resilience Forum boundaries")
  ctx_open <- reactive(input$main_tabs %in% c("Local authority exposure", "Local authority history"))
  ctx_shapes <- reactive({ req(ctx_open()); sh <- tryCatch(fetch_ctyua_shapes(), error = function(e) NULL); if (!is.null(sh)) names(sh)[names(sh) == "ctyua_id"] <- "lrf_id"; sh })
  ctx_links  <- reactive({
    req(ctx_open()); lk <- tryCatch(as.data.table(fetch_ctyua_links()), error = function(e) NULL)
    if (!is.null(lk)) setnames(lk, c("ctyua_id", "ctyua_name"), c("lrf_id", "lrf_name"))
    lk
  })
  ctx_roll <- build_exposure_page("ctx", "Local authority exposure", ctx_shapes, ctx_links, "authority", "42 (load county and unitary authority boundaries)", "county and unitary authority boundaries")
  # Environment Agency areas have no boundary file here: each target area belongs to exactly one, named in the area owner table, so the "places" are those names and
  # every area gives all of its people to its own. The page is the same without the map.
  eax_open <- reactive(identical(input$main_tabs, "EA area exposure"))
  eax_owners <- reactive({ req(eax_open()); o <- tryCatch(as.data.table(fetch_area_owners()), error = function(e) NULL); if (is.null(o)) NULL else o[!is.na(ea_area) & nzchar(ea_area)] })
  eax_shapes <- reactive({ o <- eax_owners(); if (is.null(o)) NULL else data.frame(lrf_id = sort(unique(o$ea_area)), name = sort(unique(o$ea_area)), stringsAsFactors = FALSE) })
  eax_links <- reactive({ o <- eax_owners(); if (is.null(o)) NULL else data.table(ea_area_code = o$area_id, lrf_id = o$ea_area, lrf_name = o$ea_area, intersection_pct = 1) })
  eax_roll <- build_exposure_page("eax", "EA area exposure", eax_shapes, eax_links, "EA area", "35 (area exposure)", "Environment Agency area names", map = FALSE, shared = FALSE)

  # ---------------------------------------------------------------------------
  # Local authorities. The same roll-up as LRF Situation, by county and unitary authority (upper tier). The boundaries and their link to the target areas come from
  # job 42; the link's authority column is renamed to the forum column the roll-up expects, so one set of helpers serves both pages.
  # ---------------------------------------------------------------------------
  ctyua_open <- reactive(identical(input$main_tabs, "Local authorities"))
  ctyua_shapes <- reactive({ req(ctyua_open()); sh <- tryCatch(fetch_ctyua_shapes(), error = function(e) NULL); if (!is.null(sh)) names(sh)[names(sh) == "ctyua_id"] <- "lrf_id"; sh })
  ctyua_links  <- reactive({
    req(ctyua_open()); lk <- tryCatch(as.data.table(fetch_ctyua_links()), error = function(e) NULL)
    if (!is.null(lk)) setnames(lk, c("ctyua_id", "ctyua_name"), c("lrf_id", "lrf_name"))
    lk
  })
  ctyua_roll <- reactive({
    req(ctyua_open()); data_version()
    sh <- ctyua_shapes(); lk <- ctyua_links(); req(!is.null(sh), !is.null(lk))
    cur <- current_statement()
    pot <- if (is.null(cur)) NULL else tryCatch(fetch_potential_area_list(as.integer(cur$statement_id), 2L), error = function(e) NULL)
    lrf_rollup(inforce_rv(), pot, lk, sf::st_drop_geometry(sh))
  })
  output$ctyua_note <- renderUI({
    req(ctyua_open())
    if (is.null(ctyua_shapes()) || is.null(ctyua_links()))
      return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "),
                      "The county and unitary authority boundaries are not in the warehouse. Run job 42 (load county and unitary authority boundaries); this page fills in when it has."))
    tagList(
      tags$p(class = "app-caption", "A target area is counted in an authority when at least 1% of it lies inside, so an area on a border counts in both. Potential means a target area not yet in force that lies under a forecast risk polygon of Low or above in the latest statement."),
      uiOutput("ctyua_kpis"))
  })
  output$ctyua_kpis <- renderUI({
    r <- ctyua_roll(); n <- kpi_total
    kpi_cards(list(list(label = "Authorities affected", value = places_affected(r$worst), of = nrow(r)),
                   list(label = "Severe flood warnings", value = n(r$severe), tone = "sev"), list(label = "Flood warnings", value = n(r$warnings), tone = "warn"),
                   list(label = "Flood alerts", value = n(r$alerts), tone = "alert"), list(label = "Potential (forecast)", value = n(r$potential), tone = "fc")))
  })
  output$ctyua_map <- leaflet::renderLeaflet({
    m <- leaflet::setView(leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap), lng = -1.5, lat = 52.8, zoom = 6)
    sh <- ctyua_shapes(); req(!is.null(sh)); r <- ctyua_roll(); req(nrow(r) > 0L)
    k <- match(sh$lrf_id, r$lrf_id)
    pop <- rollup_popup(r[k, , drop = FALSE])
    leaflet::addPolygons(m, data = sh, group = "ctyua", layerId = ~lrf_id, color = "#0B0C0C", weight = 1, fillColor = level_colour(r$worst[k]), fillOpacity = 0.55, popup = pop,
                         highlightOptions = leaflet::highlightOptions(weight = 3, bringToFront = TRUE))
  })
  output$ctyua_table <- DT::renderDataTable({
    r <- ctyua_roll()
    tbl <- data.table(Authority = htmltools::htmlEscape(r$name), Areas = r$areas, Severe = r$severe, Warnings = r$warnings, Alerts = r$alerts,
                      Potential = r$potential, Level = level_cell(r$worst))
    DT::datatable(tbl, rownames = FALSE, selection = "single", escape = FALSE, class = "compact quiet-rows",
                  options = list(pageLength = 15, dom = "ftip", scrollX = TRUE, order = list(), rowCallback = DT::JS("function(row, d) { if (String(d[6]).indexOf('>None<') > -1) { $(row).addClass('quiet'); } }")))
  })
  output$ctyua_detail <- renderUI({
    row <- input$ctyua_table_rows_selected; req(row); r <- ctyua_roll(); req(row <= nrow(r))
    x <- lrf_in_force_areas(inforce_rv(), ctyua_links(), r$lrf_id[row])
    tagList(tags$h2(r$name[row]),
      if (is.null(inforce_rv())) tags$p(INFORCE_UNKNOWN)
      else if (nrow(x) == 0L) tags$p("Nothing is in force in this authority.")
      else tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Level"), tags$th("Target area"), tags$th("In force since (UTC)"))),
        tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(tags$td(x$level[i]), tags$td(x$area[i]), tags$td(if (is.na(x$since[i])) "" else format(x$since[i], "%d %b %H:%M")))))))
  })

  # ---------------------------------------------------------------------------
  # Coverage gaps: people in each rivers and sea band that no warning or alert area covers (job 35)
  gaps_open <- reactive(identical(input$main_tabs, "Coverage gaps"))
  gaps_cov  <- reactive({ req(gaps_open()); data_version(); tryCatch(as.data.table(fetch_coverage_bands()), error = function(e) NULL) })
  gaps_tbl  <- reactive(coverage_band_table(gaps_cov()))
  gaps_rank_all <- reactive({
    req(gaps_open(), input$gaps_band); data_version()
    ex <- tryCatch(as.data.table(fetch_constituency_exposure()), error = function(e) NULL)
    constituency_gap_rank(ex, input$gaps_band, n = 1000L)
  })
  output$gaps_note <- renderUI({
    req(gaps_open())
    if (is.null(gaps_tbl()))
      return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "),
                      "The coverage table does not yet hold the people in each band. Rerun job 35 (build warning area exposure); this page fills in when it has."))
    tags$p(class = "app-caption", "People are counted from the 100 m exposure grid. A person is covered when a flood warning area, or a flood alert area, includes the place they live. Neither means no area of either kind covers them. Rivers and sea only; surface water is not included.")
  })
  output$gaps_kpis <- renderUI({
    t <- gaps_tbl(); req(!is.null(t)); n <- function(v) formatC(round(v), format = "d", big.mark = ",")
    hm <- t[t$band %in% c("High", "Medium"), ]
    tot <- sum(hm$total); un <- sum(hm$neither)
    kpi_cards(list(list(label = "People in High or Medium", value = n(tot)),
                   list(label = "Covered by neither", value = n(un), tone = "sev"),
                   list(label = "Share uncovered", value = if (tot > 0) sprintf("%.0f%%", 100 * un / tot) else "n/a", tone = "warn"),
                   list(label = "Covered by a warning area", value = n(sum(hm$in_warning)), tone = "fc")))
  })
  output$gaps_bands <- renderUI({
    t <- gaps_tbl(); req(!is.null(t)); n <- function(v) formatC(round(v), format = "d", big.mark = ",")
    mx <- max(t$neither, 1)
    tags$table(class = "table table-sm gaps-table",
      tags$thead(tags$tr(tags$th("Band"), tags$th("People"), tags$th("In a warning area"), tags$th("In an alert area"), tags$th("In either"), tags$th("In neither"), tags$th("Share in neither"), tags$th(""))),
      tags$tbody(lapply(seq_len(nrow(t)), function(i) tags$tr(
        tags$td(t$band[i]), tags$td(n(t$total[i])), tags$td(n(t$in_warning[i])), tags$td(n(t$in_alert[i])), tags$td(n(t$in_any[i])), tags$td(tags$strong(n(t$neither[i]))),
        tags$td(if (is.na(t$share_neither[i])) "n/a" else sprintf("%.0f%%", 100 * t$share_neither[i])),
        tags$td(class = "gaps-bar", tags$span(style = sprintf("width:%d%%", round(100 * t$neither[i] / mx))))))))
  })
  gaps_rank_tbl <- reactive({
    r <- gaps_rank_all()
    if (is.null(r)) return(NULL)
    data.table(Constituency = r$name, `People in band` = r$in_band, `In neither` = r$neither, `Share in neither` = r$share)
  })
  output$gaps_table <- DT::renderDataTable({
    r <- gaps_rank_tbl(); validate(need(!is.null(r), "Not available yet. Rerun job 35 to fill the constituency columns."))
    DT::formatPercentage(DT::formatRound(DT::datatable(r, rownames = FALSE, class = "compact", options = list(pageLength = 15, dom = "ftip", order = list(list(2, "desc")))),
                                         c("People in band", "In neither"), digits = 0, mark = ","), "Share in neither", digits = 0)
  })
  output$gaps_dl <- downloadHandler(
    filename = function() sprintf("coverage_gaps_%s.csv", input$gaps_band),
    content = function(file) { r <- gaps_rank_tbl(); data.table::fwrite(if (is.null(r)) data.table() else r, file) })

  # ---------------------------------------------------------------------------
  # Critical sites at risk. The sites inside a target area with something in force now, and, separately, those inside a target area not yet in force that lies under
  # a forecast risk polygon of Low or above in the latest statement. Positions come from ea_area_sites (job 35); no new job is needed.
  # ---------------------------------------------------------------------------
  sites_open <- reactive(identical(input$main_tabs, "Sites at risk"))
  sites_read <- reactive({
    req(sites_open()); data_version()
    f <- inforce_rv(); cur <- current_statement()
    pot <- if (is.null(cur)) NULL else tryCatch(fetch_potential_area_list(as.integer(cur$statement_id), 2L), error = function(e) NULL)
    codes <- unique(c(if (!is.null(f) && nrow(f) > 0L) as.character(f$flood_area_id[f$severity_level %in% 1:3]), if (!is.null(pot)) as.character(pot$ea_area_code)))
    sites <- tryCatch(as.data.table(fetch_sites_in_areas(codes)), error = function(e) e)
    if (inherits(sites, "error")) return(list(sites = NULL, absent = !is.null(missing_table_info(conditionMessage(sites)))))
    x <- sites_at_risk(f, pot, sites)
    if (nrow(x) > 0L) {
      ll <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(x, coords = c("easting", "northing"), crs = 27700, remove = FALSE), 4326))
      x$lon <- ll[, 1]; x$lat <- ll[, 2]
    } else { x$lon <- numeric(); x$lat <- numeric() }
    list(sites = x, potential_known = !is.null(pot))
  })
  sites_all <- reactive(sites_read()$sites)
  sites_shown <- reactive({
    x <- sites_all(); req(!is.null(x))
    lv <- input$sites_level %||% "all"
    if (lv == "now") x <- x[x$severity <= 3L, , drop = FALSE] else if (lv == "forecast") x <- x[x$severity == 4L, , drop = FALSE]
    g <- input$sites_group %||% "all"
    if (g != "all") x <- x[x$site_group == g, , drop = FALSE]
    x
  })
  observeEvent(sites_all(), {
    x <- sites_all(); g <- if (is.null(x)) character() else sort(unique(as.character(x$site_group)))
    updateSelectInput(session, "sites_group", choices = c("All groups" = "all", stats::setNames(g, tools::toTitleCase(g))), selected = isolate(input$sites_group) %||% "all")
  })

  output$sites_note <- renderUI({
    req(sites_open())
    x <- sites_all()
    if (is.null(x) && !sites_read()$absent)
      return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Could not be read. "), "The critical sites inside each target area could not be read just now, so this page cannot say which are at risk. Press Check for a new statement to try again."))
    if (is.null(x)) return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "), "The critical sites inside each target area are not in the warehouse. Run job 35 with the critical sites table built; this page fills in when it has."))
    known <- !is.null(inforce_rv())
    n <- function(k) if (if (k == 4L) sites_read()$potential_known else known) sum(x$severity == k) else "-"
    tagList(if (!known) tags$div(class = "alert alert-secondary", role = "status", INFORCE_UNKNOWN, " Only the sites under the forecast are listed, and some of them may have a warning in force."),
            kpi_cards(list(list(label = "Sites in severe flood warnings", value = n(1L), tone = "sev"), list(label = "Sites in flood warnings", value = n(2L), tone = "warn"),
                           list(label = "Sites in flood alerts", value = n(3L), tone = "alert"), list(label = "Sites under the forecast", value = n(4L), tone = "fc"))),
            tags$p(class = "app-caption", "A site in several target areas counts once, at its highest level. Forecast means its target area is not in force but lies under a forecast risk polygon of Low or above."))
  })

  output$sites_map <- leaflet::renderLeaflet({
    m <- leaflet::setView(leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap), lng = -1.5, lat = 52.8, zoom = 6)
    x <- sites_shown(); req(nrow(x) > 0L)
    col <- unname(c(ISSUED_COLOURS, Forecast = "#5694CA")[x$level])
    pop <- sprintf("<strong>%s</strong><br>%s, %s<br>%s: %s<br>Rivers and sea band: %s", htmltools::htmlEscape(x$name), htmltools::htmlEscape(x$site_type), htmltools::htmlEscape(x$site_group),
                   x$level, htmltools::htmlEscape(x$area), htmltools::htmlEscape(x$band))
    leaflet::addLegend(leaflet::addCircleMarkers(m, lng = x$lon, lat = x$lat, radius = 6, stroke = TRUE, color = "#0B0C0C", weight = 1, fillColor = col, fillOpacity = 0.85, popup = pop),
                       position = "bottomright", colors = unname(c(ISSUED_COLOURS, Forecast = "#5694CA")), labels = SITE_LEVELS, opacity = 0.9)
  })

  output$sites_counts <- DT::renderDataTable({
    x <- sites_all(); req(!is.null(x)); r <- sites_risk_counts(x)
    if (is.null(inforce_rv())) r[c("severe", "warnings", "alerts")] <- NA_integer_
    tbl <- data.table(`Site group` = tools::toTitleCase(r$group), `Severe flood warning` = r$severe, `Flood warning` = r$warnings, `Flood alert` = r$alerts, `Forecast only` = r$forecast, Total = r$total)
    DT::datatable(tbl, rownames = FALSE, selection = "none", options = list(pageLength = 20, dom = "t", scrollX = TRUE, order = list()))
  })
  output$sites_table <- DT::renderDataTable({
    x <- sites_shown()
    tbl <- data.table(Site = x$name, Group = tools::toTitleCase(x$site_group), Type = x$site_type, `Target area` = x$area, Level = x$level,
                      `In force since (UTC)` = ifelse(is.na(x$since), "", format(x$since, "%d %b %H:%M")), `Rivers and sea band` = x$band)
    DT::datatable(tbl, rownames = FALSE, selection = "none", options = list(pageLength = 25, dom = "ftip", scrollX = TRUE, order = list()))
  })
  output$sites_dl <- downloadHandler(
    filename = function() sprintf("critical_sites_at_risk_%s.csv", format(Sys.time(), "%Y%m%d_%H%M", tz = "UTC")),
    content = function(file) {
      x <- sites_shown()
      data.table::fwrite(data.table(site_id = x$site_id, site = x$name, site_group = x$site_group, site_type = x$site_type, target_area_code = x$area_code, target_area = x$area,
                                    level = if (is.null(inforce_rv())) rep("Forecast (warnings in force not available)", nrow(x)) else x$level, in_force_since_utc = ifelse(is.na(x$since), "", format(x$since, "%Y-%m-%d %H:%M")), rivers_and_sea_band = x$band, easting = x$easting, northing = x$northing), file)
    })

  # ---------------------------------------------------------------------------
  # Frequently warned areas. The target areas issued most often in a period, from the same episodes as Warning history, on a map and in a top-20 ranking.
  # ---------------------------------------------------------------------------
  hs_open <- reactive(identical(input$main_tabs, "Frequently warned"))
  hs_from <- reactive({ d <- as.integer(input$hs_period %||% "365"); if (is.na(d) || d == 0L) NULL else Sys.Date() - d })
  hs_in_force <- reactive({ f <- inforce_rv(); if (is.null(f)) NULL else if (nrow(f) == 0L) character() else unique(as.character(f$flood_area_id[f$severity_level %in% 1:3])) })
  hs_rank <- reactive({
    req(hs_open()); h <- ah_rv(); req(!is.null(h))
    hotspot_rank(h, hs_from(), NULL, input$hs_kind %||% "flood_warning", hs_in_force(), n = 20L)
  })
  hs_all <- reactive({
    req(hs_open()); h <- ah_rv(); req(!is.null(h))
    hotspot_rank(h, hs_from(), NULL, input$hs_kind %||% "flood_warning", hs_in_force(), n = 150L)
  })
  output$hs_note <- renderUI({
    req(hs_open())
    if (has_gap("ea_warning_episodes")) return(tags$p(class = "text-muted", gap_text("ea_warning_episodes", "Frequently warned areas")))
    if (is.null(ah_rv())) return(tags$p(class = "text-muted", "The warning history could not be loaded."))
    tags$p(class = "app-caption", "An issue is one alert or warning from the time it was switched on to the time it ended, counted as on Warning history. The map shades the 150 target areas issued most often; an outlined area is in force now. Alerts are far more common than warnings, so flood warning areas are shown by default.")
  })
  output$hs_kpis <- renderUI({
    req(hs_open()); h <- ah_rv(); req(!is.null(h))
    x <- area_history_summary(h, hs_from(), NULL); k <- input$hs_kind %||% "flood_warning"
    if (!identical(k, "both")) x <- x[x$kind == k]
    top <- hs_rank(); n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    kpi_cards(list(list(label = "Areas issued at least once", value = n(nrow(x))),
                   list(label = "Issues in the period", value = n(sum(x$issued)), tone = "warn"),
                   list(label = "Most issued", value = if (nrow(top) == 0L) "-" else n(top$issued[1L]), tone = "sev"),
                   list(label = "Top 20 in force now", value = if (anyNA(top$in_force)) "-" else sum(top$in_force), tone = "alert", of = nrow(top))))
  })
  output$hs_map <- leaflet::renderLeaflet({
    m <- leaflet::setView(leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap), lng = -1.5, lat = 52.8, zoom = 6)
    x <- hs_all(); req(nrow(x) > 0L)
    sh <- tryCatch(fetch_area_shapes(x$ea_area_code), error = function(e) NULL); req(!is.null(sh))
    k <- match(sh$ea_area_code, x$ea_area_code); iss <- x$issued[k]
    pal <- leaflet::colorBin("YlOrRd", domain = range(x$issued), bins = min(5L, max(2L, length(unique(x$issued)))), pretty = TRUE)
    now <- x$in_force[k] %in% TRUE
    pop <- sprintf("<strong>%s</strong><br>%d issued; %d reached severe<br>Last issued %s%s", htmltools::htmlEscape(x$ea_area_name[k]), iss, x$severe[k], format(x$last_issued[k], "%d %b %Y"),
                   ifelse(now, "<br><strong>In force now</strong>", ""))
    leaflet::addLegend(leaflet::addPolygons(m, data = sh, layerId = ~ea_area_code, color = ifelse(now, "#0B0C0C", "#505A5F"), weight = ifelse(now, 3, 1), fillColor = pal(iss), fillOpacity = 0.7, popup = pop),
                       position = "bottomright", pal = pal, values = x$issued, title = "Issues", opacity = 0.9)
  })
  output$hs_table <- DT::renderDataTable({
    x <- hs_rank()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "No area was issued in this period."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(`#` = x$rank, `Target area` = vapply(seq_len(nrow(x)), function(i) area_open_link(x$ea_area_code[i], x$ea_area_name[i]), character(1)),
                    Issued = x$issued, Severe = x$severe, Last = format(x$last_issued, "%d %b %Y"),
                    Now = ifelse(is.na(x$in_force), "Not available", ifelse(x$in_force, "<span class=\"lv\"><i style=\"background:#B00020\"></i>In force</span>", "")))
    DT::datatable(d, rownames = FALSE, selection = "none", escape = FALSE, class = "compact quiet-rows",
                  options = list(pageLength = 20, dom = "t", scrollX = TRUE, ordering = FALSE))
  })
  output$hs_dl <- downloadHandler(
    filename = function() sprintf("frequently_warned_areas_%s.csv", format(Sys.time(), "%Y%m%d_%H%M", tz = "UTC")),
    content = function(file) {
      h <- ah_rv(); x <- if (is.null(h)) data.table() else hotspot_rank(h, hs_from(), NULL, input$hs_kind %||% "flood_warning", hs_in_force(), n = 1e6)
      data.table::fwrite(if (nrow(x) == 0L) data.table() else x[, list(rank, area_code = ea_area_code, target_area = ea_area_name, kind, issued, reached_severe = severe, last_issued, in_force_now = in_force)], file)
    })

  # ---------------------------------------------------------------------------
  # Event replay. One constituency, a named storm or a custom window, stepped every six hours. The warnings are the episodes the pipeline kept; the forecast is
  # the newest statement issued at or before each step, read from the intersections the pipeline keeps for every statement.
  # ---------------------------------------------------------------------------
  rp_open <- reactive(identical(input$main_tabs, "Event replay"))
  RP_STEP_SECONDS <- 6 * 3600

  observeEvent(rp_open(), {
    req(rp_open())
    s <- tryCatch(as.data.table(situation_latest_clean()), error = function(e) NULL)
    ch <- if (!is.null(s) && nrow(s) > 0L) { x <- stats::setNames(s$constituency_id, ifelse(is.na(s$constituency_name), s$constituency_id, s$constituency_name)); x[order(names(x))] } else character()
    updateSelectizeInput(session, "rp_const", choices = c(Choose = "", `Whole country` = "ALL", ch), selected = isolate(input$rp_const) %||% "", server = FALSE)
    updateSelectInput(session, "rp_storm", choices = c(`Custom window` = "", storm_choices(storm_events())[-1L]), selected = isolate(input$rp_storm) %||% "")
  })

  rp_window <- reactive({ req(rp_open()); replay_window(storm_events(), input$rp_storm %||% "", input$rp_range) })
  rp_cid <- reactive({ x <- input$rp_const; if (is.null(x) || !nzchar(x)) NULL else x })

  rp_national <- reactive(identical(rp_cid(), "ALL"))

  rp_data <- reactive({
    w <- rp_window(); cid <- rp_cid(); req(w, cid); data_version()
    steps <- replay_steps(w$from, w$to, by_hours = RP_STEP_SECONDS / 3600)
    if (identical(cid, "ALL")) {
      # The whole country: every alert and warning in the window, and which statement was current. The risk is shown on the map, not as a figure.
      ep <- tryCatch(as.data.table(fetch_issued_between(as.POSIXct(format(w$from), tz = "UTC"), as.POSIXct(format(w$to), tz = "UTC") + 86400)), error = function(e) NULL)
      st <- tryCatch(as.data.table(fetch_recent_statements(100L)), error = function(e) NULL)
      fc <- replay_statements_frame(if (is.null(st)) NULL else st[as_utc(issued_at) < as.POSIXct(format(w$to), tz = "UTC") + 86400])
      return(list(ep = ep, fc = fc, steps = steps, table = replay_table(steps, ep, fc, forecast = FALSE), window = w, national = TRUE))
    }
    ep <- tryCatch(as.data.table(fetch_warning_episodes(cid)), error = function(e) NULL)
    fc <- tryCatch(as.data.table(fetch_constituency_forecast_history(cid, w$from, w$to)), error = function(e) NULL)
    list(ep = ep, fc = fc, steps = steps, table = replay_table(steps, ep, fc), window = w, national = FALSE)
  })

  output$rp_note <- renderUI({
    req(rp_open()); w <- rp_window(); cid <- rp_cid()
    if (is.null(cid)) return(tags$div(class = "alert alert-secondary", role = "status", "Choose a constituency, then an event or a custom window."))
    if (is.null(w)) return(tags$div(class = "alert alert-secondary", role = "status", "Choose an event, or a custom window with the start before the end."))
    d <- rp_data()
    tagList(
      tags$p(class = "app-caption", sprintf("%s%s to %s, every six hours, times in UTC.%s", if (identical(cid, "ALL")) "The whole country, " else "", format(w$from, "%d %b %Y"), format(w$to, "%d %b %Y"), if (isTRUE(w$capped)) " The window is capped at 30 days." else "")),
      if (is.null(d$ep)) tags$div(class = "alert alert-warning", role = "status", "The warning episodes could not be read, so no alerts or warnings are shown."),
      if (is.null(d$fc) || nrow(d$fc) == 0L) tags$div(class = "alert alert-secondary", role = "status",
        if (isTRUE(d$national)) "No statement is kept for this window, so no forecast is drawn. The alerts and warnings still are." else "No statement is kept for this constituency in this window, so no forecast risk is shown. The alerts and warnings still are."))
  })

  output$rp_slider <- renderUI({
    req(rp_open(), rp_cid()); w <- rp_window(); req(w)
    s <- replay_steps(w$from, w$to, by_hours = RP_STEP_SECONDS / 3600); req(length(s) > 1L)
    sliderInput("rp_t", "Time", min = s[1L], max = s[length(s)], value = s[1L], step = RP_STEP_SECONDS, timeFormat = "%a %d %b %H:%M", timezone = "+0000", width = "100%",
                animate = animationOptions(interval = 1200, loop = FALSE))
  })

  output$rp_card <- renderUI({
    req(rp_open(), rp_cid(), input$rp_t); d <- rp_data()
    s <- replay_state(as.POSIXct(input$rp_t, origin = "1970-01-01", tz = "UTC"), d$ep, d$fc)
    risk <- function(r) if (is.na(r)) "no statement yet" else if (r == 0L) "None" else RANK_LABELS[r + 1L]
    nat <- isTRUE(d$national)
    tags$div(class = "rp-card", role = "region", `aria-label` = "State at the chosen time",
      tags$h2(format(s$time, "%A %d %B %Y, %H:%M UTC")),
      tags$div(class = "rp-counts",
        tags$span(class = "rp-count", tags$strong(s$severe), "severe flood warnings"), tags$span(class = "rp-count", tags$strong(s$warnings), "flood warnings"), tags$span(class = "rp-count", tags$strong(s$alerts), "flood alerts")),
      if (nrow(s$areas) > 0L) tags$p(paste0(paste(sprintf("%s (%s)", head(s$areas$area, 12L), tolower(head(s$areas$level, 12L))), collapse = "; "), if (nrow(s$areas) > 12L) sprintf("; and %d more", nrow(s$areas) - 12L) else "", ".")) else tags$p("Nothing was in force."),
      tags$p(tags$strong("Forecast then: "), if (is.na(s$statement)) "no statement issued yet."
             else if (nat) sprintf("statement #%s, issued %s. Its risk polygons for this day are on the map.", s$statement, format(s$issued, "%d %b %H:%M"))
             else sprintf("statement #%s, issued %s. Risk for this day %s. Worst over its five days %s.", s$statement, format(s$issued, "%d %b %H:%M"), risk(s$risk_today), risk(s$risk_worst))))
  })

  output$rp_plot <- plotly::renderPlotly({
    req(rp_open(), rp_cid()); d <- rp_data(); req(nrow(d$table) > 0L)
    tb <- d$table; tb$t <- as.POSIXct(tb$time_utc, tz = "UTC")
    fig <- plotly::plot_ly(tb, x = ~t)
    fig <- plotly::add_lines(fig, y = ~flood_alerts, name = "Flood alerts", line = list(color = APP_ALERT_HEX, width = 1.5, shape = "hv"), hovertemplate = "%{y}<extra>Flood alerts</extra>")
    fig <- plotly::add_lines(fig, y = ~flood_warnings, name = "Flood warnings", line = list(color = APP_WARNING_HEX, width = 1.5, shape = "hv"), hovertemplate = "%{y}<extra>Flood warnings</extra>")
    fig <- plotly::add_lines(fig, y = ~severe_flood_warnings, name = "Severe flood warnings", line = list(color = "#B00020", width = 1.5, shape = "hv"), hovertemplate = "%{y}<extra>Severe</extra>")
    top <- max(tb$flood_alerts, tb$flood_warnings, tb$severe_flood_warnings, 1L)
    at <- if (is.null(input$rp_t)) NULL else format(as.POSIXct(input$rp_t, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d %H:%M:%S")
    shp <- if (is.null(at)) list() else list(list(type = "line", x0 = at, x1 = at, y0 = 0, y1 = 1, yref = "paper", line = list(color = APP_PALETTE$navy, width = 2, dash = "dot")))
    app_plot_style(fig, height = 320, hovermode = "x unified", shapes = shp,
                   xaxis = app_plot_axis(type = "date"),
                   yaxis = app_plot_axis("Areas in force", grid = TRUE, rangemode = "tozero", tickformat = "d", dtick = nice_dtick(top), range = c(0, top * 1.08)),
                   margin = list(t = 20, l = 60, r = 20))
  })

  # National map: the newest statement's risk polygons for the day the step falls on, with the target areas in force drawn over them.
  rp_step_state <- reactive({
    req(rp_open(), rp_national(), input$rp_t); d <- rp_data()
    replay_state(as.POSIXct(input$rp_t, origin = "1970-01-01", tz = "UTC"), d$ep, d$fc)
  })
  output$rp_map_note <- renderUI(tags$p(class = "app-caption", "Filled polygons are the forecast risk of the newest statement then current, for the day of the step. Dashed outlines are the target areas in force: red for severe flood warnings and flood warnings, orange for flood alerts."))
  output$rp_map <- leaflet::renderLeaflet(leaflet::setView(leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap), lng = -2.0, lat = 53.2, zoom = 6))
  observe({
    proxy <- leaflet::clearGroup(leaflet::clearGroup(leaflet::leafletProxy("rp_map"), "rp_fc"), "rp_areas")
    s <- rp_step_state()
    day <- replay_forecast_day(s$time, s$issued)
    if (!is.na(s$statement) && !is.na(day)) {
      poly <- tryCatch(fetch_risk_polygons(as.integer(s$statement), day), error = function(e) NULL)
      proxy <- add_fgs_shapes(proxy, poly, "rp_fc", RISK_COLOUR_HEX)
    }
    if (nrow(s$areas) > 0L) {
      shp <- tryCatch(fetch_area_shapes(s$areas$code), error = function(e) NULL)
      if (!is.null(shp) && nrow(shp) > 0L) {
        k <- match(shp$ea_area_code, s$areas$code); col <- unname(ISSUED_COLOURS[s$areas$level[k]])
        leaflet::addPolygons(proxy, data = shp, group = "rp_areas", color = col, weight = 3, fillColor = col, fillOpacity = 0.12, dashArray = "6 4",
                             popup = sprintf("<strong>%s</strong><br>%s", htmltools::htmlEscape(s$areas$area[k]), s$areas$level[k]))
      }
    }
  })

  output$rp_table <- DT::renderDataTable({
    req(rp_open(), rp_cid()); d <- rp_data()
    DT::datatable(d$table, rownames = FALSE, selection = "none", options = list(pageLength = 12, dom = "tip", scrollX = TRUE))
  })

  output$rp_download <- downloadHandler(
    filename = function() sprintf("event_replay_%s_%s.csv", if (identical(rp_cid(), "ALL")) "wholecountry" else gsub("[^A-Za-z0-9]", "", rp_cid() %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) data.table::fwrite(rp_data()$table, file, bom = TRUE))

  # ---------------------------------------------------------------------------
  # Pipeline health badge (job 22).
  #
  # Reads the `overall` row. Click opens the full list of checks. "fail" or
  # "warn" means the data behind every view may be stale, so the badge sits
  # in the header on every tab.
  # ---------------------------------------------------------------------------

  output$health_badge <- renderUI({
    h <- health_rv()
    status <- "unknown"
    text   <- "Pipeline status unavailable"
    if (!is.null(h) && nrow(h) > 0L) {
      overall <- h[check_name == "overall"]
      checks  <- h[check_name != "overall"]
      worst <- if (nrow(overall) > 0L) overall$status[1L] else
        c("fail", "warn", "info", "ok")[which(c("fail", "warn", "info", "ok") %in% checks$status)[1L]]
      if (!is.na(worst)) {
        status <- if (worst == "info") "ok" else worst
        n_bad  <- sum(checks$status %in% c("warn", "fail"))
        text <- switch(status,
          ok   = "Pipeline healthy",
          warn = sprintf("Pipeline: %d check%s attention", n_bad, if (n_bad == 1L) " needs" else "s need"),
          fail = sprintf("Pipeline: %d check%s failing", n_bad, if (n_bad == 1L) "" else "s"),
          "Pipeline status unavailable")
      }
    }
    tags$button(
      type = "button",
      class = paste("health-badge", paste0("health-", status)),
      onclick = "Shiny.setInputValue('show_health', Math.random());",
      tags$span(class = "dot"), text
    )
  })

  observeEvent(input$show_health, {
    h <- health_rv()
    body <- if (is.null(h) || nrow(h) == 0L) {
      tags$p("No health information could be read from ", tags$code("pipeline_health"), ".")
    } else {
      h <- h[check_name != "overall"]
      h <- h[order(match(status, c("fail", "warn", "info", "ok")), check_name)]
      tags$table(
        class = "table table-sm",
        tags$thead(tags$tr(tags$th("Check"), tags$th("Status"), tags$th("Value"), tags$th("Detail"))),
        tags$tbody(lapply(seq_len(nrow(h)), function(i) {
          tags$tr(tags$td(h$check_name[i]),
                  tags$td(tags$span(class = paste("health-badge", paste0("health-",
                          if (h$status[i] == "info") "ok" else h$status[i])),
                          tags$span(class = "dot"), h$status[i])),
                  tags$td(h$value[i]), tags$td(h$detail[i]))
        }))
      )
    }
    showModal(modalDialog(title = "Pipeline health", body, size = "l", easyClose = TRUE,
                          footer = modalButton("Close")))
  })


  # ---------------------------------------------------------------------------
  # Changes since the previous statement (job 18).
  #
  # Built on the statement the constituency figures are for (sit_statement_id()). The pipeline only compares days both
  # statements cover and stores differences only, so an absent row means
  # "no change", and a statement with no predecessor has no rows at all.
  # ---------------------------------------------------------------------------

  changes <- reactive({
    data_version()                                  # a refresh re-reads it, even when the statement is the same
    sid <- sit_statement_id()
    req(!is.na(sid))
    x <- safe_fetch(fetch_changes, sid)
    if (is.null(x) || !("constituency_id" %in% names(x))) return(x)
    x[in_nations(constituency_id, nation_codes())]
  })

  # Did job 18 really compare this statement? NULL when its log table is not
  # there (older pipeline), which falls back to trusting an empty result. Never
  # a data gap: the panel still works without it.
  changes_log <- reactive({
    data_version()
    sid <- sit_statement_id()
    req(!is.na(sid))
    tryCatch(fetch_changes_log(sid), error = function(e) NULL)
  })

  # Shared helpers for the views below.
  rank_chip <- function(r) {
    r <- suppressWarnings(as.integer(r)); r[is.na(r) | r < 0L | r > 4L] <- 0L
    tags$span(class = "rank-chip",
              style = sprintf("background:%s;color:%s;", RANK_HEX[r + 1L],
                              if (r %in% c(1L, 4L)) "#ffffff" else "#212529"),
              RANK_LABELS[r + 1L])
  }

  # Safe inline handler: jump to a constituency on the map. The id is reduced
  # to safe characters because it lands inside an HTML attribute.
  goto_js <- function(cid) {
    sprintf("Shiny.setInputValue('goto_constituency','%s',{priority:'event'});",
            gsub("[^A-Za-z0-9_]", "", as.character(cid)))
  }

  # ---------------------------------------------------------------------------
  # "Data as of" in the header: when the pipeline last checked itself and
  # which statement the constituency views are built on.
  # ---------------------------------------------------------------------------

  output$data_asof <- renderUI({
    h <- health_rv(); cur <- current_statement()
    bits <- character()
    if (!is.null(h) && nrow(h) > 0L && "overall" %in% h$check_name) {
      bits <- c(bits, paste0("Checked ", substr(short_ts(h[check_name == "overall"]$checked_at[1L]), 12L, 16L), " UTC"))
    }
    if (!is.null(cur)) {
      bits <- c(bits, paste0("Statement #", cur$statement_id))
    }
    if (length(bits) == 0L) return(NULL)
    tags$span(class = "asof", title = if (is.null(cur)) NULL else paste("Statement issued", fmt_statement_time(cur$issued_at, "%Y-%m-%d %H:%M")), paste(bits, collapse = " \u00B7 "))
  })


  # ---------------------------------------------------------------------------
  # Constituency forecast risk layer.
  #
  # Colours every constituency with a forecast risk by its worst rank over the
  # five days, from constituency_flood_situation. It follows the pipeline's
  # latest complete statement, not the statement or day pickers, and the
  # legend says so. Separate from the "Constituencies" outline layer above,
  # which follows the pickers and the matrix filter.
  # ---------------------------------------------------------------------------

  observe(with_layer_guard("constituency forecast risk", function(x) invisible(NULL), notify = layer_notify, expr = {
    proxy <- leaflet::leafletProxy("live_map")
    proxy <- leaflet::clearGroup(proxy, "const_risk")
    proxy <- leaflet::removeControl(proxy, "const_risk_legend")
    if (!isTRUE(input$layer_const_risk)) return()
    # This layer is built from the constituency products. It is drawn only when they are for the current statement, so an older statement's risk
    # never sits under the current polygons.
    if (!identical(situation_alignment(), "same")) {
      showNotification("The constituency forecast risk for the current statement is still being prepared, so it is not drawn yet.",
                       type = "warning", id = "const_risk_waiting", duration = 8)
      return()
    }

    shape <- safe_fetch(fetch_constituency_risk_geometry)
    if (is.null(shape)) {
      showNotification("Constituency risk could not be loaded.", type = "warning", id = "const_risk_failed")
      return()
    }
    shape <- shape[in_nations(shape$constituency_id, nation_codes()), ]
    if (nrow(shape) == 0L) {
      showNotification("No constituency has a forecast risk in the latest statement.", type = "message", id = "const_risk_none")
      return()
    }

    proxy <- leaflet::addPolygons(
      proxy,
      data        = shape,
      group       = "const_risk",
      color       = "#495057",
      weight      = 1,
      fillColor   = rank_fill(shape$fgs_worst_rank),
      fillOpacity = 0.55,
      label       = shape$constituency_name,
      popup       = risk_layer_popup(shape),
      highlightOptions = leaflet::highlightOptions(weight = 2, fillOpacity = 0.7, bringToFront = FALSE)
    )
    leaflet::addLegend(
      proxy, position = "bottomright",
      colors  = RANK_HEX[2:5], labels = RANK_LABELS[2:5],
      title   = "Forecast risk by constituency<br>(worst of 5 days, latest statement)",
      layerId = "const_risk_legend", opacity = 0.85
    )
  }))


  # ---------------------------------------------------------------------------
  # Risk grid layer (100 m cells, FGS_Notebooks job 34).
  #
  # Only the cells in view are read, from zoom GRID_MIN_ZOOM, with a score at or above the slider, highest first up to GRID_CELL_LIMIT.
  # The view is debounced so a pan reads once, when it settles. A missing table leaves the map as it was and says so in the sidebar.
  # ---------------------------------------------------------------------------

  grid_view <- debounce(reactive({
    req(isTRUE(input$layer_risk_grid), input$live_map_bounds, input$live_map_zoom)
    list(b = input$live_map_bounds, z = input$live_map_zoom, min = input$grid_min_score)
  }), 700)

  grid_cells <- reactive({
    v <- grid_view()
    if (v$z < GRID_MIN_ZOOM) return(list(status = "zoom"))
    d <- tryCatch(fetch_risk_grid(v$b$west, v$b$south, v$b$east, v$b$north, v$min), error = function(e) e)
    if (inherits(d, "error")) {
      mi <- missing_table_info(conditionMessage(d))
      return(list(status = if (is.null(mi)) "error" else "missing"))
    }
    list(status = if (nrow(d) >= GRID_CELL_LIMIT) "capped" else "ok", cells = as.data.table(d))
  })

  output$grid_note <- renderUI({
    g <- tryCatch(grid_cells(), error = function(e) NULL)
    msg <- if (is.null(g)) "Pan or zoom the map to load cells." else switch(g$status,
      zoom    = sprintf("Zoom in to street level (zoom %d or closer) to see cells.", GRID_MIN_ZOOM),
      missing = "The risk grid has not been built yet (pipeline notebook 34).",
      error   = "The risk grid could not be loaded.",
      capped  = sprintf("Showing the %s highest scoring cells in view. Zoom in or raise the score to see the rest.", format(GRID_CELL_LIMIT, big.mark = ",")),
      ok      = sprintf("%s cells in view.", format(nrow(g$cells), big.mark = ",")))
    tags$p(class = "text-muted small", msg)
  })

  observe({
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("live_map"), "risk_grid")
    proxy <- leaflet::removeControl(proxy, "risk_grid_legend")
    if (!isTRUE(input$layer_risk_grid)) return()
    g <- tryCatch(grid_cells(), error = function(e) NULL)
    if (is.null(g) || is.null(g$cells) || nrow(g$cells) == 0L) return()
    cells <- grid_cells_sf(g$cells)
    fill <- grid_colour(cells$risk_score)
    # a hairline in the cell's own colour closes the seams between neighbours
    leaflet::addPolygons(proxy, data = cells, group = "risk_grid", stroke = TRUE, weight = 0.6, color = fill, opacity = 0.7,
                         fillColor = fill, fillOpacity = 0.7, popup = grid_popup(cells))
    leaflet::addLegend(proxy, position = "bottomleft", colors = GRID_COLOURS, labels = GRID_LABELS, layerId = "risk_grid_legend",
                       title = "Risk score<br>(rivers and sea)", opacity = 0.85)
  })


  # ---------------------------------------------------------------------------
  # Jump to a constituency on the map (from the changes list, the situation
  # table or the exposure history). Switches to the Overview, draws the
  # boundary and flies to it. Messages reach the browser in order, so the tab
  # is showing before the map moves.
  # ---------------------------------------------------------------------------

  observeEvent(input$goto_constituency, {
    removeModal()
    shape <- safe_fetch(fetch_constituency_shape, input$goto_constituency)
    if (is.null(shape) || nrow(shape) == 0L) {
      showNotification("That constituency's boundary could not be loaded.", type = "warning", id = "goto_failed")
      return()
    }
    updateTabsetPanel(session, "main_tabs", selected = "Overview")
    bbox  <- sf::st_bbox(shape)
    proxy <- leaflet::leafletProxy("live_map")
    proxy <- leaflet::clearGroup(proxy, "goto")
    proxy <- leaflet::addPolygons(proxy, data = shape, group = "goto",
                                  color = APP_PALETTE$blue, weight = 3, fill = FALSE,
                                  label = shape$constituency_name[1L])
    leaflet::flyToBounds(proxy,
                         lng1 = bbox[["xmin"]], lat1 = bbox[["ymin"]],
                         lng2 = bbox[["xmax"]], lat2 = bbox[["ymax"]])
  })


  # ---------------------------------------------------------------------------
  # Constituency situation tab (jobs 19 and 20).
  # ---------------------------------------------------------------------------

  clean_situation <- function(d) {
    req(d)
    d <- copy(d)
    d[, `:=`(fgs_worst_rank     = as.integer(fgs_worst_rank),
             fgs_escalated      = as.logical(fgs_escalated),
             has_active_warning = as.logical(has_active_warning))]
    d[in_nations(constituency_id, nation_codes())]
  }

  # The Overview always shows the latest statement.
  situation_latest_clean <- reactive(clean_situation(situation_rv()))

  situation_view <- reactive(situation_rv())

  # The drafts for the statement the constituency figures are for. A draft built for any other statement is not shown beside them.
  briefing_all <- reactive(briefing_effective())
  briefing_view <- reactive({
    b <- briefing_all()
    sid <- sit_statement_id()
    if (is.null(b) || is.na(sid) || !("statement_id" %in% names(b))) return(b)
    b[as.integer(statement_id) == sid]
  })

  # Potential warnings and alerts: flood warning and alert areas under the
  # statement's risk polygons, per constituency (fetch_potential_areas). NULL
  # when they cannot be read, which shows as n/a and never blocks the table.
  potential_areas <- reactive({
    sid <- sit_statement_id()
    if (is.na(sid)) return(NULL)
    mr <- suppressWarnings(as.integer(input$sit_min_rank)); if (length(mr) != 1L || is.na(mr)) mr <- 0L
    srcs <- input$sit_sources
    safe_fetch(fetch_potential_areas, sid, mr, srcs)
  })

  # The statement's constituency intersections, which give the source filter and the
  # impact and likelihood columns. NULL when they cannot be read: the columns then show
  # n/a and the source filter is ignored (the table says so), and nothing else breaks.
  situation_inter <- reactive({
    sid <- sit_statement_id()
    if (is.na(sid)) return(NULL)
    safe_fetch(fetch_constituency_intersections, sid)
  })

  situation_clean <- reactive({
    d <- clean_situation(situation_view())
    p <- potential_areas()
    if (is.null(p)) {
      d[, `:=`(pot_warning_areas = NA_integer_, pot_alert_areas = NA_integer_)]
    } else if (nrow(p) == 0L) {                                # none under any polygon
      d[, `:=`(pot_warning_areas = 0L, pot_alert_areas = 0L)]
    } else {
      m <- match(d$constituency_id, p$constituency_id)
      d[, `:=`(pot_warning_areas = data.table::fcoalesce(as.integer(p$warning_areas[m]), 0L),
               pot_alert_areas   = data.table::fcoalesce(as.integer(p$alert_areas[m]), 0L))]
    }
    srcs  <- input$sit_sources
    inter <- situation_inter()
    detail <- if (is.null(inter)) NULL else situation_detail(inter, srcs, CONTACT_MIN_PCT)
    apply_situation_detail(d, detail, narrow = length(srcs) > 0L && !is.null(detail))
  })

  situation_filtered <- reactive({
    d <- situation_clean()
    # A warning or alert in force is operational activity whatever the forecast says, so it passes the minimum-risk filter on its own.
    # Choosing a flood source or an impact level asks about the forecast, so those filters still need forecast risk.
    keep <- d$fgs_worst_rank >= as.integer(input$sit_min_rank) | isTRUE_vec(d$has_active_warning)
    # With "Any" risk every constituency is listed, quiet ones too. Choosing a flood source means
    # "those with risk from it", so constituencies with nothing under those sources drop out.
    if (length(input$sit_sources) > 0L && !is.null(situation_inter())) keep <- keep & d$fgs_worst_rank >= 1L
    mi <- suppressWarnings(as.integer(input$sit_min_impact)); if (length(mi) != 1L || is.na(mi)) mi <- 0L
    if (mi > 0L) keep <- keep & !is.na(d$fgs_worst_impact_x) & d$fgs_worst_impact_x >= mi
    if (isTRUE(input$sit_escalated)) keep <- keep & d$fgs_escalated
    if (isTRUE(input$sit_warning))   keep <- keep & d$has_active_warning
    q <- trimws(if (is.null(input$sit_search)) "" else input$sit_search)
    if (nzchar(q)) {
      # fixed = TRUE ignores ignore.case, so compare lower-cased text instead.
      q <- tolower(q)
      keep <- keep & (grepl(q, tolower(d$constituency_name), fixed = TRUE) |
                      grepl(q, tolower(fifelse(is.na(d$mp_name), "", d$mp_name)), fixed = TRUE))
    }
    d[keep][order(-fgs_worst_rank, -fgs_worst_impact_x, -severe_warnings, -warnings, constituency_name)]
  })

  # One line saying what the source filter did, or that it could not be applied.
  source_note <- reactive({
    srcs <- input$sit_sources
    if (length(srcs) == 0L) return(NULL)
    names_ <- c(river = "River", coastal = "Coastal", surface = "Surface water", ground = "Groundwater")
    if (is.null(situation_inter())) {
      return(tags$div(class = "text-warning mb-2",
        "The source filter could not be applied: fgs_constituency_intersections could not be read."))
    }
    tags$div(class = "text-muted mb-2",
      sprintf("Showing %s only: the risks, days, impact and likelihood below, and the warning and alert areas under the forecast, are for those sources. ",
              paste(names_[srcs], collapse = ", ")),
      "Escalated, and warnings and alerts in force, are across all sources.")
  })

  output$situation_note <- renderUI({
    tagList(situation_note_main(), source_note())
  })

  situation_note_main <- reactive({
    d <- situation_rv()
    if (is.null(d) || nrow(d) == 0L) {
      return(tags$div(class = "alert alert-warning",
        "constituency_flood_situation could not be read. Check the pipeline health badge."))
    }
    cur <- current_statement()
    behind <- identical(situation_alignment(), "behind")
    tagList(
      if (behind) tags$div(class = "alert alert-warning mb-2", role = "status",
        sprintf("Statement #%s (issued %s) has been imported and is still being processed. The figures below are for the previous statement, #%s, until it finishes.",
                cur$statement_id, fmt_statement_time(cur$issued_at, "%Y-%m-%d %H:%M"), d$fgs_statement_id[1L])),
      tags$div(class = "text-muted mb-2",
        sprintf("%s statement: id %s, issued %s. ", if (behind) "Latest complete" else "Current",
                d$fgs_statement_id[1L], fmt_statement_time(d$fgs_issued_at[1L], "%Y-%m-%d %H:%M")),
        "Forecast and warnings are separate measures and are not combined. ",
        if (any(d$fgs_worst_rank > 0L, na.rm = TRUE)) NULL else "This statement has no forecast risk for any constituency. ",
        "A constituency with a warning or alert in force is always listed, whatever its forecast. ",
        "Warning and alert areas under the forecast are potential: places where one could be issued. ",
        if (isTRUE(suppressWarnings(as.integer(input$sit_min_rank)) > 0L))
          sprintf("They are counted under polygons at %s risk or above, following the minimum forecast risk filter.", RANK_LABELS[as.integer(input$sit_min_rank) + 1L]))
    )
  })

  output$situation_kpis <- renderUI({
    d <- tryCatch(situation_clean(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    b <- briefing_view()
    n_draft <- if (is.null(b) || !("status" %in% names(b))) 0L else sum(b$status == "draft")
    n_done  <- if (is.null(b) || !("status" %in% names(b))) 0L else sum(b$status != "draft")
    card <- function(n, label, accent = FALSE, sub = NULL) {
      tags$div(class = "stat-card",
               tags$div(class = paste("stat-num", if (accent) "accent"), n),
               tags$div(class = "stat-label", label), if (!is.null(sub)) tags$div(class = "demo-note", sub))
    }
    tags$div(class = "kpi-row",
      card(sum(d$fgs_worst_rank >= 3L, na.rm = TRUE), "Forecast Medium or above", TRUE),
      card(if (all(is.na(d$fgs_escalated))) "n/a" else sum(d$fgs_escalated, na.rm = TRUE), "Escalated since last statement"),
      card(sum(d$has_active_warning, na.rm = TRUE), "Warning or alert in force"),
      card(n_draft, "MP briefings awaiting review", sub = if (DEMO_MODE && n_done > 0L) sprintf("%d actioned in this demo", n_done)))
  })

  output$rank_legend <- renderUI({
    tags$div(class = "legend-row", tags$span("Forecast risk:"),
             lapply(0:4, rank_chip),
             tags$span("The five day columns are forecast days, counted from the statement date."))
  })

  output$situation_table <- DT::renderDataTable({
    d <- situation_filtered()
    base_date <- tryCatch(as.Date(substr(situation_clean()$fgs_issued_at[1L], 1L, 10L)), error = function(e) NA)
    day_names <- if (is.na(base_date)) paste0("D", 1:5) else format(base_date + 0:4, "%a %d")
    tbl <- d[, .(
      Constituency = constituency_name,
      MP           = fifelse(is.na(mp_name), "(vacant or unmatched)", mp_name),
      Party        = mp_party,
      Worst        = fgs_worst_rank,
      On           = format(as.Date(fgs_worst_date), "%a %d %b"),
      Sources      = fgs_worst_sources,
      Impact       = fifelse(is.na(fgs_worst_impact),     "n/a", fgs_worst_impact),
      Likelihood   = fifelse(is.na(fgs_worst_likelihood), "n/a", fgs_worst_likelihood),
      d1 = fgs_rank_day1, d2 = fgs_rank_day2, d3 = fgs_rank_day3,
      d4 = fgs_rank_day4, d5 = fgs_rank_day5,
      Escalated    = fifelse(is.na(fgs_escalated), "n/a", fifelse(as.logical(fgs_escalated), "Yes", "")),
      Severe       = severe_warnings,
      Warnings     = warnings,
      Alerts       = alerts,
      WarnAreas    = fifelse(is.na(pot_warning_areas), "n/a", as.character(pot_warning_areas)),
      AlertAreas   = fifelse(is.na(pot_alert_areas),   "n/a", as.character(pot_alert_areas))
    )]
    setnames(tbl, c("d1", "d2", "d3", "d4", "d5"), day_names)
    setnames(tbl, c("Impact", "Likelihood"), c("Impact (worst day)", "Likelihood (worst day)"))
    setnames(tbl, c("Severe", "Warnings", "Alerts", "WarnAreas", "AlertAreas"),
             c("Severe in force", "Warnings in force", "Alerts in force", "Warning areas under forecast", "Alert areas under forecast"))
    rank_cols <- c("Worst", day_names)
    labels_js <- jsonlite::toJSON(RANK_LABELS, auto_unbox = FALSE)
    render_js <- DT::JS(sprintf(
      "function(data, type) { var L = %s; return type === 'display' ? L[data] || L[0] : data; }",
      labels_js))
    targets <- match(rank_cols, names(tbl)) - 1L   # columnDefs targets are 0-based

    DT::datatable(
      tbl, rownames = FALSE, selection = "single",
      options = list(pageLength = 25, scrollX = TRUE, dom = "tip", ordering = TRUE,
                     language = list(info = "Showing _START_ to _END_ of _TOTAL_ constituencies",
                                     emptyTable = empty_situation_message(
                                       situation_clean()$fgs_worst_rank, as.integer(input$sit_min_rank),
                                       other_filters = isTRUE(input$sit_escalated) || isTRUE(input$sit_warning) ||
                                                       length(input$sit_sources) > 0L || !identical(input$sit_min_impact, "0") ||
                                                       nzchar(trimws(if (is.null(input$sit_search)) "" else input$sit_search)))),
                     columnDefs = list(list(targets = targets, render = render_js)))
    ) |>
      DT::formatStyle(rank_cols,
                      backgroundColor = DT::styleEqual(0:4, RANK_HEX),
                      color           = DT::styleEqual(0:4, c("#212529", "#ffffff", "#212529", "#212529", "#ffffff")))
  })

  # The export has the same columns, in the same order and with the same names, as the table,
  # with the risk as words instead of a coloured cell, and the MP's email and phone added.
  output$download_situation <- downloadHandler(
    filename = function() sprintf("constituency_situation_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      d <- situation_filtered()
      base_date <- tryCatch(as.Date(substr(situation_clean()$fgs_issued_at[1L], 1L, 10L)), error = function(e) NA)
      day_names <- if (is.na(base_date)) paste0("D", 1:5) else format(base_date + 0:4, "%a %d")
      level <- function(r) RANK_LABELS[pmin(pmax(as.integer(r), 0L, na.rm = TRUE), 4L) + 1L]
      out <- d[, .(
        Constituency = constituency_name,
        MP           = fifelse(is.na(mp_name), "(vacant or unmatched)", mp_name),
        Party        = mp_party,
        `MP email`   = mp_email,
        `MP phone`   = mp_phone,
        Worst        = level(fgs_worst_rank),
        On           = format(as.Date(fgs_worst_date), "%a %d %b"),
        Sources      = fgs_worst_sources,
        `Impact (worst day)`     = fifelse(is.na(fgs_worst_impact),     "n/a", fgs_worst_impact),
        `Likelihood (worst day)` = fifelse(is.na(fgs_worst_likelihood), "n/a", fgs_worst_likelihood),
        d1 = level(fgs_rank_day1), d2 = level(fgs_rank_day2), d3 = level(fgs_rank_day3),
        d4 = level(fgs_rank_day4), d5 = level(fgs_rank_day5),
        Escalated    = fifelse(is.na(fgs_escalated), "n/a", fifelse(as.logical(fgs_escalated), "Yes", "")),
        `Severe in force`   = severe_warnings,
        `Warnings in force` = warnings,
        `Alerts in force`   = alerts,
        `Warning areas under forecast` = fifelse(is.na(pot_warning_areas), "n/a", as.character(pot_warning_areas)),
        `Alert areas under forecast`   = fifelse(is.na(pot_alert_areas),   "n/a", as.character(pot_alert_areas))
      )]
      setnames(out, c("d1", "d2", "d3", "d4", "d5"), day_names)
      data.table::fwrite(out, file)
    }
  )

  # ---- Warning history by Target Area (job 25) ------------------------------------------------------------------------------------
  # Each warning or alert area: how many times it was issued, and for how long. Read when the tab is first opened; the period, kind and search are
  # applied in R, so they cost no further query.
  ah_open <- reactive(input$main_tabs %in% c("Warning history", "EA Area history", "Frequently warned", "LRF history", "Local authority history"))
  ah_rv <- reactiveVal(NULL)
  ah_loaded <- reactiveVal(FALSE)
  observe({
    req(ah_open())
    if (!isolate(ah_loaded())) { ah_loaded(TRUE); ah_rv(safe_fetch(fetch_area_history)) }
  })
  observeEvent(input$refresh_data, { if (ah_loaded()) ah_rv(safe_fetch(fetch_area_history)) }, ignoreInit = TRUE)
  observeEvent(ah_rv(), {
    h <- ah_rv(); if (is.null(h) || nrow(h) == 0L) return()
    days <- as.Date(h$issued_date)
    updateSliderInput(session, "ah_range", min = min(days), max = max(days), value = c(min(days), max(days)))
  }, ignoreNULL = TRUE)

  ah_summary <- reactive({
    h <- ah_rv(); req(h)
    r <- input$ah_range
    x <- if (is.null(r)) area_history_summary(h) else area_history_summary(h, r[1L], r[2L])
    if (!identical(input$ah_kind %||% "both", "both")) x <- x[kind == input$ah_kind]
    q <- tolower(trimws(input$ah_search %||% ""))
    if (nzchar(q)) x <- x[grepl(q, tolower(ea_area_name), fixed = TRUE) | grepl(q, tolower(ea_area_code), fixed = TRUE)]
    x
  })

  output$ah_note <- renderUI({
    if (!ah_open()) return(NULL)
    if (has_gap("ea_warning_episodes")) return(tags$p(class = "text-muted", gap_text("ea_warning_episodes", "Warning history")))
    if (is.null(ah_rv())) return(tags$p(class = "text-muted", "Warning history could not be loaded."))
    tags$small(class = "text-muted d-block mb-2",
      "An issue is one alert or warning, from the time it was switched on to the time it ended. A warning that rises to severe and falls back is one issue. ",
      "Time in force adds up the issues that have ended; an issue still in force, or open for over 30 days with no end message, is counted as issued but not timed. ",
      "Areas with no issue in the period are not listed.")
  })

  output$ah_kpis <- renderUI({
    x <- tryCatch(ah_summary(), error = function(e) NULL); req(!is.null(x))
    n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    timed_n <- sum(x$issued - x$open); mean_m <- if (timed_n > 0L) sum(x$total_minutes) / timed_n else NA_real_
    tags$div(class = "kpi-row",
             tile(n(nrow(x)), "areas issued in the period"),
             tile(n(sum(x$issued)), "issues in total"),
             tile(sprintf("%s h", n(sum(x$total_minutes) / 60)), "time in force, all areas added"),
             tile(if (is.na(mean_m)) "n/a" else fmt_span(mean_m), "average length of an issue"))
  })

  output$ah_table <- DT::renderDataTable({
    x <- ah_summary()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "No area was issued in this period."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(Area = vapply(seq_len(nrow(x)), function(i) area_open_link(x$ea_area_code[i], x$ea_area_name[i]), character(1)),
                    Kind = ifelse(x$kind == "flood_warning", "Warning", "Alert"), Issued = x$issued, `Reached severe` = x$severe,
                    `Time in force (hours)` = round(x$total_minutes / 60, 1), `Average (hours)` = round(x$mean_minutes / 60, 1),
                    `Longest (hours)` = round(x$longest_minutes / 60, 1), `Still open` = x$open, `Last issued` = format(x$last_issued, "%d %b %Y"))
    DT::datatable(d, rownames = FALSE, selection = "single", escape = FALSE,
                  options = list(pageLength = 15, scrollX = TRUE, dom = "tip", order = list(), columnDefs = list(list(orderable = FALSE, targets = 0L)),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ areas"))) |>
      DT::formatRound(c("Time in force (hours)", "Average (hours)", "Longest (hours)"), digits = 1, mark = ",")
  })

  ah_selected <- reactive({
    row <- input$ah_table_rows_selected
    if (is.null(row)) return(NULL)
    x <- ah_summary()
    if (row > nrow(x)) NULL else x[row]
  })

  ah_episodes <- reactive({
    a <- ah_selected(); req(a)
    ep <- tryCatch(as.data.table(fetch_area_episodes(a$ea_area_code)), error = function(e) NULL)
    if (is.null(ep) || nrow(ep) == 0L) return(data.table())
    ep[, ea_area_name := a$ea_area_name]
    r <- input$ah_range
    warning_episode_rows(ep, if (is.null(r)) as.Date("1900-01-01") else r[1L], if (is.null(r)) Sys.Date() + 1L else r[2L])
  })

  output$ah_detail_title <- renderUI({
    a <- ah_selected()
    if (is.null(a)) return(tags$p(class = "text-muted", "Select an area in the table to see each time it was issued."))
    tags$p(tags$strong(a$ea_area_name), sprintf(" (%s): issued %d time%s in the period.", a$ea_area_code, a$issued, if (a$issued == 1L) "" else "s"), " ",
           tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('area_open','%s',{priority:'event'});return false;", gsub("[^A-Za-z0-9_.-]", "", a$ea_area_code)), "Open its Target Area page"))
  })

  output$ah_detail <- DT::renderDataTable({
    req(ah_selected())
    x <- ah_episodes()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "Nothing to list."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(x[, !c("Area", "Code")], rownames = FALSE, selection = "none", options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE))
  })

  output$download_ah <- downloadHandler(
    filename = function() sprintf("warning_history_by_area_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- tryCatch(ah_summary(), error = function(e) data.table())
      data.table::fwrite(if (nrow(x) == 0L) data.table() else x[, .(Code = ea_area_code, Area = ea_area_name, Kind = kind, Issued = issued, `Reached severe` = severe,
                                                                 `Time in force (hours)` = round(total_minutes / 60, 2), `Average (hours)` = round(mean_minutes / 60, 2),
                                                                 `Longest (hours)` = round(longest_minutes / 60, 2), `Still open` = open, `Last issued` = last_issued)], file, bom = TRUE)
    })
  output$download_ah_detail <- downloadHandler(
    filename = function() sprintf("area_%s_issues_%s.csv", gsub("[^A-Za-z0-9_.-]", "", ah_selected()$ea_area_code %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) data.table::fwrite(tryCatch(ah_episodes(), error = function(e) data.table()), file, bom = TRUE))

  # ---------------------------------------------------------------------------
  # EA Area history tab. The same data as Warning history (ah_rv), grouped by the Environment Agency area that manages each Target Area.
  # ---------------------------------------------------------------------------

  eh_open <- reactive(identical(input$main_tabs, "EA Area history"))
  observeEvent(ah_rv(), {
    h <- ah_rv(); if (is.null(h) || nrow(h) == 0L) return()
    days <- as.Date(h$issued_date)
    updateSliderInput(session, "eh_range", min = min(days), max = max(days), value = c(min(days), max(days)))
  }, ignoreNULL = TRUE)

  eh_summary <- reactive({
    h <- ah_rv(); req(h)
    r <- input$eh_range
    x <- if (is.null(r)) ea_area_history_summary(h, kind = input$eh_kind %||% "both") else ea_area_history_summary(h, r[1L], r[2L], input$eh_kind %||% "both")
    q <- tolower(trimws(input$eh_search %||% ""))
    if (nzchar(q)) x <- x[grepl(q, tolower(ea_area), fixed = TRUE)]
    x
  })

  output$eh_note <- renderUI({
    if (!eh_open()) return(NULL)
    if (has_gap("ea_warning_episodes")) return(tags$p(class = "text-muted", gap_text("ea_warning_episodes", "EA Area history")))
    if (is.null(ah_rv())) return(tags$p(class = "text-muted", "The history could not be loaded."))
    tags$small(class = "text-muted d-block mb-2",
      "The EA area is the one the Environment Agency's feed gives for each Target Area. An issue is one alert or warning from the time it was switched on to the time it ended. ",
      "Areas the feed gives no EA area are grouped as Not recorded. Time in force adds up the issues that have ended. EA areas with no issue in the period are not listed.")
  })

  output$eh_kpis <- renderUI({
    x <- tryCatch(eh_summary(), error = function(e) NULL); req(!is.null(x))
    n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    tags$div(class = "kpi-row",
             tile(n(nrow(x)), "EA areas issued in the period"),
             tile(n(sum(x$alerts)), "flood alerts issued"),
             tile(n(sum(x$warnings)), "flood warnings issued"),
             tile(n(sum(x$severe)), "reached severe"))
  })

  output$eh_table <- DT::renderDataTable({
    x <- eh_summary()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "No EA area was issued in this period."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(`EA area` = x$ea_area, `Target Areas issued` = x$areas, Alerts = x$alerts, Warnings = x$warnings, `Reached severe` = x$severe,
                    `Time in force (hours)` = round(x$total_minutes / 60, 1), `Average (hours)` = round(x$mean_minutes / 60, 1),
                    `Longest (hours)` = round(x$longest_minutes / 60, 1), `Still open` = x$open, `Last issued` = format(x$last_issued, "%d %b %Y"))
    DT::datatable(d, rownames = FALSE, selection = "single",
                  options = list(pageLength = 15, scrollX = TRUE, dom = "tip", order = list(),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ EA areas"))) |>
      DT::formatRound(c("Time in force (hours)", "Average (hours)", "Longest (hours)"), digits = 1, mark = ",")
  })

  eh_selected <- reactive({
    row <- input$eh_table_rows_selected
    if (is.null(row)) return(NULL)
    x <- eh_summary()
    if (row > nrow(x)) NULL else x[row]
  })

  # The Target Areas of the selected EA area, with the counts Warning history gives them.
  eh_area_table <- reactive({
    sel <- eh_selected(); req(sel)
    h <- data.table::as.data.table(ah_rv()); req(h)
    if (!"ea_area" %in% names(h)) h[, ea_area := NA_character_]
    h[is.na(ea_area) | !nzchar(trimws(ea_area)), ea_area := EA_AREA_NOT_RECORDED]
    h <- h[ea_area == sel$ea_area]
    r <- input$eh_range
    x <- if (is.null(r)) area_history_summary(h) else area_history_summary(h, r[1L], r[2L])
    k <- input$eh_kind %||% "both"
    if (!identical(k, "both")) x <- x[kind == k]
    x
  })

  output$eh_detail_title <- renderUI({
    a <- eh_selected()
    if (is.null(a)) return(tags$p(class = "text-muted", "Select an EA area in the table to see its Target Areas."))
    tags$p(tags$strong(a$ea_area), sprintf(": %s alert%s and %s warning%s issued across %s Target Area%s in the period.",
           a$alerts, if (a$alerts == 1L) "" else "s", a$warnings, if (a$warnings == 1L) "" else "s", a$areas, if (a$areas == 1L) "" else "s"))
  })

  output$eh_areas <- DT::renderDataTable({
    req(eh_selected())
    x <- eh_area_table()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "Nothing to list."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(Area = vapply(seq_len(nrow(x)), function(i) area_open_link(x$ea_area_code[i], x$ea_area_name[i]), character(1)),
                    Kind = ifelse(x$kind == "flood_warning", "Warning", "Alert"), Issued = x$issued, `Reached severe` = x$severe,
                    `Time in force (hours)` = round(x$total_minutes / 60, 1), `Longest (hours)` = round(x$longest_minutes / 60, 1),
                    `Still open` = x$open, `Last issued` = format(x$last_issued, "%d %b %Y"))
    DT::datatable(d, rownames = FALSE, selection = "none", escape = FALSE,
                  options = list(pageLength = 15, scrollX = TRUE, dom = "tip", order = list(), columnDefs = list(list(orderable = FALSE, targets = 0L)),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ areas"))) |>
      DT::formatRound(c("Time in force (hours)", "Longest (hours)"), digits = 1, mark = ",")
  })

  output$eh_concurrent_note <- renderUI({
    if (is.null(eh_selected())) return(NULL)
    tags$div(
      tags$h6("Alerts and warnings in force at the same time"),
      tags$small(class = "text-muted d-block mb-2",
        "Each step up is an alert or warning switched on in a Target Area of this EA area; each step down is one ending. ",
        "The line counts areas, so two warnings on different rivers at once read as two. Episodes open for over 30 days are left out, ",
        "because they most likely never received an end message. The period slider sets the span shown."))
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$eh_concurrent <- plotly::renderPlotly({
      sel <- eh_selected(); req(sel)
      ep <- tryCatch(as.data.table(fetch_ea_area_episodes(sel$ea_area)), error = function(e) NULL)
      req(ep, nrow(ep) > 0L)
      k <- input$eh_kind %||% "both"
      if (!identical(k, "both")) ep <- ep[ea_area_type == k]
      req(nrow(ep) > 0L)
      now <- as.POSIXct(Sys.time(), tz = "UTC")
      cc <- concurrent_counts(ep, now)
      req(nrow(cc) > 0L)
      r <- input$eh_range
      from <- if (is.null(r)) min(cc$time) else as.POSIXct(paste(r[1L], "00:00:00"), tz = "UTC")
      to   <- if (is.null(r)) now else min(now, as.POSIXct(paste(r[2L], "23:59:59"), tz = "UTC"))
      before <- cc[time <= from]
      start_row <- if (nrow(before)) before[.N, .(time = from, alerts, warnings)] else data.table(time = from, alerts = 0L, warnings = 0L)
      inside <- cc[time > from & time <= to]
      last <- if (nrow(inside)) inside[.N] else start_row
      cc <- rbind(start_row, inside, data.table(time = to, alerts = last$alerts, warnings = last$warnings))
      fig <- plotly::plot_ly(cc, x = ~time)
      fig <- plotly::add_lines(fig, y = ~alerts, name = "Flood alerts", line = list(color = APP_ALERT_HEX, width = 1.5, shape = "hv"),
                               hovertemplate = "%{y} in force<extra>Flood alerts</extra>")
      fig <- plotly::add_lines(fig, y = ~warnings, name = "Flood warnings", line = list(color = APP_WARNING_HEX, width = 1.5, shape = "hv"),
                               hovertemplate = "%{y} in force<extra>Flood warnings</extra>")
      top <- max(cc$alerts, cc$warnings, 1L)
      app_plot_style(fig, height = 380, hovermode = "x unified",
                     xaxis = app_plot_axis(range = format(c(from, to), "%Y-%m-%d %H:%M:%S", tz = "UTC"), type = "date",
                                           rangeslider = list(visible = TRUE, thickness = 0.07, bgcolor = APP_PALETTE$tint,
                                                              bordercolor = APP_PALETTE$line, borderwidth = 1)),
                     yaxis = app_plot_axis("Areas in force", grid = TRUE, rangemode = "tozero", tickformat = "d",
                                           dtick = nice_dtick(top), range = c(0, top * 1.08)),
                     title = list(text = sel$ea_area, x = 0.01, xanchor = "left", font = list(size = 13, color = APP_PALETTE$navy)),
                     margin = list(t = 50, l = 60, r = 20))
    })
  }

  output$download_eh <- downloadHandler(
    filename = function() sprintf("warning_history_by_ea_area_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- tryCatch(eh_summary(), error = function(e) data.table())
      data.table::fwrite(if (nrow(x) == 0L) data.table() else x[, .(`EA area` = ea_area, `Target Areas issued` = areas, Alerts = alerts, Warnings = warnings,
                                                                 `Reached severe` = severe, `Time in force (hours)` = round(total_minutes / 60, 2),
                                                                 `Average (hours)` = round(mean_minutes / 60, 2), `Longest (hours)` = round(longest_minutes / 60, 2),
                                                                 `Still open` = open, `Last issued` = last_issued)], file, bom = TRUE)
    })
  output$download_eh_areas <- downloadHandler(
    filename = function() sprintf("ea_area_%s_target_areas_%s.csv", gsub("[^A-Za-z0-9_.-]", "_", eh_selected()$ea_area %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- tryCatch(eh_area_table(), error = function(e) data.table())
      data.table::fwrite(if (nrow(x) == 0L) data.table() else x[, .(Code = ea_area_code, Area = ea_area_name, Kind = kind, Issued = issued, `Reached severe` = severe,
                                                                 `Time in force (hours)` = round(total_minutes / 60, 2), `Longest (hours)` = round(longest_minutes / 60, 2),
                                                                 `Still open` = open, `Last issued` = last_issued)], file, bom = TRUE)
    })

  # ---------------------------------------------------------------------------
  # Warning history by Local Resilience Forum and by county or unitary authority. The same history as Warning history (ah_rv), summarised by the place each target area lies in
  # (place_history_summary). An area on a border counts in each place: these are counts of issues, not people.
  # ---------------------------------------------------------------------------
  build_history_page <- function(id, tab, links, noun, missing_job, missing_what) {
    out <- function(name) paste0(id, "_", name)
    open <- reactive(identical(input$main_tabs, tab))
    observeEvent(ah_rv(), {
      h <- ah_rv(); if (is.null(h) || nrow(h) == 0L) return()
      days <- as.Date(h$issued_date)
      updateSliderInput(session, out("range"), min = min(days), max = max(days), value = c(min(days), max(days)))
    }, ignoreNULL = TRUE)
    summ <- reactive({
      h <- ah_rv(); lk <- links(); req(h, lk)
      r <- input[[out("range")]]; k <- input[[out("kind")]] %||% "both"
      x <- if (is.null(r)) place_history_summary(h, lk, kind = k) else place_history_summary(h, lk, r[1L], r[2L], k)
      q <- tolower(trimws(input[[out("search")]] %||% ""))
      if (nzchar(q)) x <- x[grepl(q, tolower(ea_area), fixed = TRUE)]
      x
    })
    output[[out("note")]] <- renderUI({
      if (!open()) return(NULL)
      if (has_gap("ea_warning_episodes")) return(tags$p(class = "text-muted", gap_text("ea_warning_episodes", tab)))
      if (is.null(links())) return(tags$div(class = "alert alert-secondary", role = "status", tags$strong("Not available yet. "),
                                            sprintf("The %s are not in the warehouse. Run job %s; this page fills in when it has.", missing_what, missing_job)))
      if (is.null(ah_rv())) return(tags$p(class = "text-muted", "The history could not be loaded."))
      tags$small(class = "text-muted d-block mb-2",
        sprintf("A target area is counted in a %s when at least 1%% of it lies inside, so an area on a border counts in each %s and the counts can add to more than the national total. ", noun, noun),
        "An issue is one alert or warning from the time it was switched on to the time it ended. Time in force adds up the issues that have ended. ",
        sprintf("%ss with no issue in the period are not listed.", tools::toTitleCase(noun)))
    })
    output[[out("kpis")]] <- renderUI({
      x <- tryCatch(summ(), error = function(e) NULL); req(!is.null(x))
      n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
      tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
      tags$div(class = "kpi-row",
               tile(n(nrow(x)), sprintf("%ss issued in the period", noun)),
               tile(n(sum(x$alerts)), "flood alerts issued"), tile(n(sum(x$warnings)), "flood warnings issued"), tile(n(sum(x$severe)), "reached severe"))
    })
    output[[out("table")]] <- DT::renderDataTable({
      x <- summ()
      if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = sprintf("No %s was issued in this period.", noun)), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- data.table(Place = htmltools::htmlEscape(sub(" Forum$", "", x$ea_area)), `Target Areas issued` = x$areas, Alerts = x$alerts, Warnings = x$warnings, `Reached severe` = x$severe,
                      `Time in force (hours)` = round(x$total_minutes / 60, 1), `Average (hours)` = round(x$mean_minutes / 60, 1),
                      `Longest (hours)` = round(x$longest_minutes / 60, 1), `Still open` = x$open, `Last issued` = format(x$last_issued, "%d %b %Y"))
      setnames(d, "Place", tools::toTitleCase(noun))
      DT::datatable(d, rownames = FALSE, selection = "single", escape = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE, dom = "tip", order = list(),
                                   language = list(info = sprintf("Showing _START_ to _END_ of _TOTAL_ %ss", noun)))) |>
        DT::formatRound(c("Time in force (hours)", "Average (hours)", "Longest (hours)"), digits = 1, mark = ",")
    })
    selected <- reactive({
      row <- input[[out("table_rows_selected")]]; if (is.null(row)) return(NULL)
      x <- summ(); if (row > nrow(x)) NULL else x[row]
    })
    area_table <- reactive({
      sel <- selected(); req(sel); r <- input[[out("range")]]
      place_history_areas(ah_rv(), links(), sel$ea_area, if (is.null(r)) NULL else r[1L], if (is.null(r)) NULL else r[2L], input[[out("kind")]] %||% "both")
    })
    output[[out("detail_title")]] <- renderUI({
      a <- selected()
      if (is.null(a)) return(tags$p(class = "text-muted", sprintf("Select a %s in the table to see its Target Areas.", noun)))
      tags$p(tags$strong(a$ea_area), sprintf(": %s alert%s and %s warning%s issued across %s Target Area%s in the period.",
             a$alerts, if (a$alerts == 1L) "" else "s", a$warnings, if (a$warnings == 1L) "" else "s", a$areas, if (a$areas == 1L) "" else "s"))
    })
    output[[out("areas")]] <- DT::renderDataTable({
      req(selected()); x <- area_table()
      if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "Nothing to list."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- data.table(Area = vapply(seq_len(nrow(x)), function(i) area_open_link(x$ea_area_code[i], x$ea_area_name[i]), character(1)),
                      Kind = ifelse(x$kind == "flood_warning", "Warning", "Alert"), Issued = x$issued, `Reached severe` = x$severe,
                      `Time in force (hours)` = round(x$total_minutes / 60, 1), `Longest (hours)` = round(x$longest_minutes / 60, 1),
                      `Still open` = x$open, `Last issued` = format(x$last_issued, "%d %b %Y"))
      DT::datatable(d, rownames = FALSE, selection = "none", escape = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE, dom = "tip", order = list(), columnDefs = list(list(orderable = FALSE, targets = 0L)),
                                   language = list(info = "Showing _START_ to _END_ of _TOTAL_ areas"))) |>
        DT::formatRound(c("Time in force (hours)", "Longest (hours)"), digits = 1, mark = ",")
    })
    output[[out("concurrent_note")]] <- renderUI({
      if (is.null(selected())) return(NULL)
      tags$div(
        tags$h6("Alerts and warnings in force at the same time"),
        tags$small(class = "text-muted d-block mb-2",
          sprintf("Each step up is an alert or warning switched on in a Target Area of this %s; each step down is one ending. ", noun),
          "The line counts areas, so two warnings on different rivers at once read as two. Episodes open for over 30 days are left out, ",
          "because they most likely never received an end message. The period slider sets the span shown."))
    })
    if (requireNamespace("plotly", quietly = TRUE)) {
      output[[out("concurrent")]] <- plotly::renderPlotly({
        sel <- selected(); req(sel)
        ep <- tryCatch(as.data.table(fetch_episodes_for_areas(place_area_codes(links(), sel$ea_area))), error = function(e) NULL)
        req(ep, nrow(ep) > 0L)
        k <- input[[out("kind")]] %||% "both"
        if (!identical(k, "both")) ep <- ep[ea_area_type == k]
        req(nrow(ep) > 0L)
        now <- as.POSIXct(Sys.time(), tz = "UTC")
        r <- input[[out("range")]]
        from <- if (is.null(r)) as.POSIXct(min(ep$start_time), tz = "UTC") else as.POSIXct(paste(r[1L], "00:00:00"), tz = "UTC")
        to   <- if (is.null(r)) now else min(now, as.POSIXct(paste(r[2L], "23:59:59"), tz = "UTC"))
        cc <- concurrent_window(ep, from, to, now)
        req(nrow(cc) > 0L)
        fig <- plotly::plot_ly(cc, x = ~time)
        fig <- plotly::add_lines(fig, y = ~alerts, name = "Flood alerts", line = list(color = APP_ALERT_HEX, width = 1.5, shape = "hv"),
                                 hovertemplate = "%{y} in force<extra>Flood alerts</extra>")
        fig <- plotly::add_lines(fig, y = ~warnings, name = "Flood warnings", line = list(color = APP_WARNING_HEX, width = 1.5, shape = "hv"),
                                 hovertemplate = "%{y} in force<extra>Flood warnings</extra>")
        top <- max(cc$alerts, cc$warnings, 1L)
        app_plot_style(fig, height = 380, hovermode = "x unified",
                       xaxis = app_plot_axis(range = format(c(from, to), "%Y-%m-%d %H:%M:%S", tz = "UTC"), type = "date",
                                             rangeslider = list(visible = TRUE, thickness = 0.07, bgcolor = APP_PALETTE$tint,
                                                                bordercolor = APP_PALETTE$line, borderwidth = 1)),
                       yaxis = app_plot_axis("Areas in force", grid = TRUE, rangemode = "tozero", tickformat = "d",
                                             dtick = nice_dtick(top), range = c(0, top * 1.08)),
                       title = list(text = sub(" Forum$", "", sel$ea_area), x = 0.01, xanchor = "left", font = list(size = 13, color = APP_PALETTE$navy)),
                       margin = list(t = 50, l = 60, r = 20))
      })
    }
    output[[paste0("download_", id)]] <- downloadHandler(
      filename = function() sprintf("warning_history_by_%s_%s.csv", gsub(" ", "_", noun), format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        x <- tryCatch(summ(), error = function(e) data.table())
        data.table::fwrite(if (nrow(x) == 0L) data.table() else x[, .(Place = ea_area, `Target Areas issued` = areas, Alerts = alerts, Warnings = warnings, `Reached severe` = severe,
                                                                   `Time in force (hours)` = round(total_minutes / 60, 2), `Average (hours)` = round(mean_minutes / 60, 2),
                                                                   `Longest (hours)` = round(longest_minutes / 60, 2), `Still open` = open, `Last issued` = last_issued)], file, bom = TRUE)
      })
    output[[paste0("download_", id, "_areas")]] <- downloadHandler(
      filename = function() sprintf("%s_%s_target_areas_%s.csv", gsub(" ", "_", noun), gsub("[^A-Za-z0-9_.-]", "_", selected()$ea_area %||% "none"), format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        x <- tryCatch(area_table(), error = function(e) data.table())
        data.table::fwrite(if (nrow(x) == 0L) data.table() else x[, .(Code = ea_area_code, Area = ea_area_name, Kind = kind, Issued = issued, `Reached severe` = severe,
                                                                   `Time in force (hours)` = round(total_minutes / 60, 2), `Longest (hours)` = round(longest_minutes / 60, 2),
                                                                   `Still open` = open, `Last issued` = last_issued)], file, bom = TRUE)
      })
    summ
  }
  lrfh_summary <- build_history_page("lrfh", "LRF history", lrf_links, "forum", "41 (load LRF boundaries)", "Local Resilience Forum boundaries")
  cth_summary  <- build_history_page("cth", "Local authority history", ctx_links, "authority", "42 (load county and unitary authority boundaries)", "county and unitary authority boundaries")

  # ---------------------------------------------------------------------------
  # Constituency history tab (job 25).
  #
  # Filtering is in R: the history arrives once per load as counts by day of
  # issue, so the slider and the Nations filter cost no further queries.
  # ---------------------------------------------------------------------------

  history_scoped <- reactive({
    h <- history_rv()
    if (is.null(h)) NULL else h[in_nations(constituency_id, nation_codes())]
  })

  observeEvent(history_rv(), {
    h <- history_rv()
    if (is.null(h) || nrow(h) == 0L) return()
    days <- as.Date(h$issued_date)
    updateSliderInput(session, "wh_range", min = min(days), max = max(days), value = c(min(days), max(days)))
  }, ignoreNULL = TRUE)

  history_window <- reactive({
    h <- history_scoped()
    req(h)
    r <- input$wh_range
    if (is.null(r)) h else warning_history_window(h, r[1L], r[2L])
  })

  wh_names <- reactive({
    lk <- scoped_lookup()
    if (!("constituency_id" %in% names(lk))) return(data.table(constituency_id = character(), constituency_name = character(), mp_name = character()))
    unique(lk[, .(constituency_id, constituency_name, mp_name)], by = "constituency_id")
  })

  wh_summary <- reactive({
    counts <- warning_constituency_counts(history_window())
    nm <- wh_names()
    out <- merge(counts, nm, by = "constituency_id", all.x = TRUE, sort = FALSE)
    out[is.na(constituency_name), constituency_name := constituency_id]
    q <- trimws(if (is.null(input$wh_search)) "" else input$wh_search)
    if (nzchar(q)) {
      q <- tolower(q)
      out <- out[grepl(q, tolower(constituency_name), fixed = TRUE) |
                 grepl(q, tolower(fifelse(is.na(mp_name), "", mp_name)), fixed = TRUE)]
    }
    out[order(-total, constituency_name)]
  })

  output$wh_note <- renderUI({
    if (has_gap("ea_warning_episodes")) {
      return(tags$p(class = "text-muted", gap_text("ea_warning_episodes", "Constituency history")))
    }
    if (is.null(history_rv())) return(tags$p(class = "text-muted", "Constituency history could not be loaded."))
    tags$small(class = "text-muted d-block mb-2",
      "An issue is one alert or warning, from the time it was switched on to the time it ended. A warning that rises ",
      "to severe and falls back is one issue. Warnings includes severe ones, so the total is alerts plus warnings. ",
      "Areas are linked to a constituency when at least ", sprintf("%g%%", 100 * TARGET_AREA_MIN_PCT),
      " of the area lies inside it. Constituencies with no issue in the period are not listed. Select a row for its areas.")
  })

  output$wh_table <- DT::renderDataTable({
    req(history_scoped())
    s <- wh_summary()
    tbl <- s[, .(Constituency = constituency_name,
                 MP = fifelse(is.na(mp_name), "(vacant or unmatched)", mp_name),
                 Alerts = alerts, Warnings = warnings, `of which severe` = severe, `Total issues` = total)]
    DT::datatable(tbl, rownames = FALSE, selection = "single",
                  options = list(pageLength = 25, scrollX = TRUE, dom = "tip",
                                 order = list(list(5L, "desc")),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ constituencies",
                                                 emptyTable = "No alerts or warnings issued in this period.")))
  })

  wh_selected <- reactive({
    row <- input$wh_table_rows_selected
    if (is.null(row)) return(NULL)
    s <- wh_summary()
    if (row > nrow(s)) NULL else s[row]
  })

  wh_area_table <- reactive({
    sel <- wh_selected()
    req(sel)
    warning_area_counts(history_window(), sel$constituency_id)
  })

  output$wh_detail_title <- renderUI({
    sel <- wh_selected()
    if (is.null(sel)) return(tags$p(class = "text-muted", "Select a constituency to see its alert and warning areas."))
    tags$h6(sprintf("%s: %d issue%s (%d alert%s, %d warning%s)", sel$constituency_name,
                    sel$total, if (sel$total == 1L) "" else "s",
                    sel$alerts, if (sel$alerts == 1L) "" else "s",
                    sel$warnings, if (sel$warnings == 1L) "" else "s"))
  })

  wh_area_display <- function(a) {
    a[, .(Area = ea_area_name, Code = ea_area_code,
          Type = fifelse(ea_area_type == "flood_alert", "Flood alert", "Flood warning"),
          Issued = issued, `of which severe` = severe, `Last issued` = format(last_issued, "%d %b %Y"))]
  }

  # Every episode for the selected constituency (the Detailed table and the graph). Fetched on
  # selection, not for every constituency.
  wh_episodes <- reactive({
    sel <- wh_selected()
    req(sel)
    safe_fetch(fetch_warning_episodes, sel$constituency_id)
  })

  wh_episode_table <- reactive({
    r <- input$wh_range
    ep <- wh_episodes()
    if (is.null(r)) r <- c(as.Date("1900-01-01"), Sys.Date())
    warning_episode_rows(ep, r[1L], r[2L])
  })

  # What the second table shows: the areas with their counts, or, when Detailed is ticked, one row per episode.
  wh_second_table <- reactive({
    if (isTRUE(input$wh_detailed)) wh_episode_table() else wh_area_display(wh_area_table())
  })

  output$wh_areas <- DT::renderDataTable({
    req(wh_selected())
    detailed <- isTRUE(input$wh_detailed)
    tbl <- wh_second_table()
    if (detailed && nrow(tbl) == 0L) {
      return(DT::datatable(data.frame(Note = if (is.null(wh_episodes())) "The episodes could not be loaded." else "No alerts or warnings were issued in this period."),
                           rownames = FALSE, selection = "none", options = list(dom = "t")))
    }
    DT::datatable(tbl, rownames = FALSE, selection = "none",
                  options = list(pageLength = 15, scrollX = TRUE, dom = "tip",
                                 order = if (detailed) list() else list(list(3L, "desc"))))
  })

  output$wh_concurrent_note <- renderUI({
    if (is.null(wh_selected())) return(NULL)
    tags$div(
      tags$h6("Alerts and warnings in force at the same time"),
      tags$small(class = "text-muted d-block mb-2",
        "Each step up is an alert or warning switched on in an area linked to this constituency; each step down is one ending. ",
        "The line counts areas, so two warnings on different rivers at once read as two. Episodes open for over 30 days are left out, ",
        "because they most likely never received an end message. The period slider sets the span shown."))
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$wh_concurrent <- plotly::renderPlotly({
      sel <- wh_selected()
      req(sel)
      ep <- wh_episodes()
      req(ep, nrow(ep) > 0L)
      now <- as.POSIXct(Sys.time(), tz = "UTC")
      cc <- concurrent_counts(ep, now)
      req(nrow(cc) > 0L)
      r <- input$wh_range
      from <- if (is.null(r)) min(cc$time) else as.POSIXct(paste(r[1L], "00:00:00"), tz = "UTC")
      to   <- if (is.null(r)) now else min(now, as.POSIXct(paste(r[2L], "23:59:59"), tz = "UTC"))
      # Carry the count in force at the start of the span, and close the line at its end.
      before <- cc[time <= from]
      start_row <- if (nrow(before)) before[.N, .(time = from, alerts, warnings)] else data.table(time = from, alerts = 0L, warnings = 0L)
      inside <- cc[time > from & time <= to]
      last <- if (nrow(inside)) inside[.N] else start_row
      cc <- rbind(start_row, inside, data.table(time = to, alerts = last$alerts, warnings = last$warnings))
      fig <- plotly::plot_ly(cc, x = ~time)
      fig <- plotly::add_lines(fig, y = ~alerts, name = "Flood alerts", line = list(color = APP_ALERT_HEX, width = 1.5, shape = "hv"),
                               hovertemplate = "%{y} in force<extra>Flood alerts</extra>")
      fig <- plotly::add_lines(fig, y = ~warnings, name = "Flood warnings", line = list(color = APP_WARNING_HEX, width = 1.5, shape = "hv"),
                               hovertemplate = "%{y} in force<extra>Flood warnings</extra>")
      top <- max(cc$alerts, cc$warnings, 1L)
      app_plot_style(fig, height = 380, hovermode = "x unified",
                     xaxis = app_plot_axis(range = format(c(from, to), "%Y-%m-%d %H:%M:%S", tz = "UTC"), type = "date",
                                           rangeslider = list(visible = TRUE, thickness = 0.07, bgcolor = APP_PALETTE$tint,
                                                              bordercolor = APP_PALETTE$line, borderwidth = 1)),
                     yaxis = app_plot_axis("Areas in force", grid = TRUE, rangemode = "tozero", tickformat = "d",
                                           dtick = nice_dtick(top), range = c(0, top * 1.08)),
                     title = list(text = sel$constituency_name, x = 0.01, xanchor = "left",
                                  font = list(size = 13, color = APP_PALETTE$navy)),
                     margin = list(t = 50, l = 60, r = 20))
    })
  }

  output$download_warning_history <- downloadHandler(
    filename = function() sprintf("warning_history_by_constituency_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      s <- wh_summary()
      data.table::fwrite(s[, .(Constituency = constituency_name,
                               MP = fifelse(is.na(mp_name), "(vacant or unmatched)", mp_name),
                               Alerts = alerts, Warnings = warnings, `of which severe` = severe,
                               `Total issues` = total)], file)
    }
  )

  output$download_wh_areas <- downloadHandler(
    filename = function() sprintf("warning_history_areas_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      sel <- wh_selected()
      tbl <- if (is.null(sel)) data.table() else wh_second_table()
      out <- if (nrow(tbl) == 0L) data.table() else cbind(Constituency = sel$constituency_name, tbl)
      data.table::fwrite(out, file)
    }
  )

  # ---------------------------------------------------------------------------
  # Warnings vs FGS tab (job 26).
  #
  # The summary is counted in the warehouse for the chosen period and kind of warning; the
  # list holds the warnings themselves, newest first, for the chosen risk. The period slider
  # is sized from the dates held the first time the tab is opened.
  # ---------------------------------------------------------------------------

  cov_started <- reactiveVal(FALSE)
  COV_LIST_LIMIT <- 20000L

  observeEvent(input$main_tabs, {
    if (!identical(input$main_tabs, "Warnings vs FGS") || cov_started()) return()
    cov_started(TRUE)
    sp <- safe_fetch(fetch_coverage_span)
    if (is.null(sp)) return()
    from <- max(sp$first, sp$last - 365L)
    updateSliderInput(session, "cov_range", min = sp$first, max = sp$last, value = c(from, sp$last))
  })

  cov_summary <- reactive({
    req(cov_started(), input$cov_range, input$cov_type)
    r <- input$cov_range
    safe_fetch(fetch_coverage_summary, r[1L], r[2L], input$cov_type)
  })

  cov_shares_data <- reactive({
    s <- cov_summary()
    req(s)
    coverage_shares(s)
  })

  cov_list <- reactive({
    req(cov_started(), input$cov_range, input$cov_type, input$cov_rank)
    r <- input$cov_range
    safe_fetch(fetch_coverage_warnings, r[1L], r[2L], input$cov_type, as.integer(input$cov_rank), COV_LIST_LIMIT)
  })

  output$cov_note <- renderUI({
    loaded <- if (cov_started()) cov_summary() else NULL            # read first: a missing table is recorded once a fetch fails
    if ("ea_warning_fgs_coverage" %in% names(data_gaps())) {
      return(tags$p(class = "text-muted", gap_text("ea_warning_fgs_coverage", "Warnings vs FGS")))
    }
    if (cov_started() && is.null(loaded)) return(tags$p(class = "text-muted", "Warning coverage could not be loaded."))
    NULL
  })

  pct <- function(x) ifelse(is.na(x), "n/a", sprintf("%.0f%%", 100 * x))

  output$cov_kpis <- renderUI({
    s <- cov_shares_data()
    r <- s[threshold == as.integer(input$cov_rank)]
    req(nrow(r) == 1L)
    card <- function(n, label, accent = FALSE) {
      tags$div(class = "stat-card", tags$div(class = paste("stat-num", if (accent) "accent"), n), tags$div(class = "stat-label", label))
    }
    tags$div(class = "kpi-row",
      card(format(r$total, big.mark = ","), "Warnings in the period"),
      card(pct(r$before_pct), sprintf("Covered before (%s)", format(r$before, big.mark = ",")), TRUE),
      card(pct(r$same_day_pct), sprintf("Covered the same day (%s)", format(r$same_day, big.mark = ","))),
      card(pct(r$later_pct), sprintf("Later days only (%s)", format(r$later, big.mark = ","))),
      card(pct(r$none_pct), sprintf("Not covered (%s)", format(r$none, big.mark = ","))))
  })

  output$cov_shares <- DT::renderDataTable({
    s <- cov_shares_data()
    tbl <- s[, .(`Polygon at or above` = c("Very Low", "Low", "Medium", "High")[threshold], Warnings = total,
                 Before = before_pct, `Same day` = same_day_pct, `Later days only` = later_pct, `Not covered` = none_pct,
                 `Covered on the issue day` = covered_pct)]
    DT::datatable(tbl, rownames = FALSE, selection = "none", options = list(dom = "t", ordering = FALSE)) |>
      DT::formatPercentage(c("Before", "Same day", "Later days only", "Not covered", "Covered on the issue day"), digits = 0) |>
      DT::formatRound("Warnings", digits = 0)
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$cov_plot <- plotly::renderPlotly({
      s <- cov_shares_data()
      req(nrow(s) > 0L, any(s$total > 0L))
      lab <- c("Very Low", "Low", "Medium", "High")[s$threshold]
      cols <- c(before = APP_PALETTE$navy, same_day = APP_PALETTE$bright, later = APP_PALETTE$ice, none = APP_PALETTE$line_strong)
      fig <- plotly::plot_ly(y = factor(lab, levels = rev(lab)), orientation = "h")
      for (cat in COVERAGE_CATEGORIES) {
        fig <- plotly::add_bars(fig, x = s[[paste0(cat, "_pct")]], name = COVERAGE_NAMES[[cat]], marker = list(color = cols[[cat]]),
                                hovertemplate = paste0("%{x:.0%} of warnings<extra>", COVERAGE_NAMES[[cat]], "</extra>"))
      }
      app_plot_style(fig, height = 260, barmode = "stack", hovermode = "y unified",
                     xaxis = app_plot_axis(tickformat = ".0%", range = c(0, 1), dtick = 0.25, grid = TRUE),
                     yaxis = app_plot_axis("Polygon at or above"),
                     margin = list(t = 40, l = 110, r = 20))
    })
  }

  cov_table_data <- reactive({
    x <- cov_list()
    req(x)
    if (nrow(x) == 0L) return(data.table())
    x <- as.data.table(x)
    rank <- as.integer(input$cov_rank)
    x[, `:=`(cat = coverage_category(issue_date, first_cover, later_rank, rank), label = coverage_label(issue_date, first_cover, later_rank, rank))]
    x[, .(Area = ea_area_name, Code = ea_area_code,
          Type = fifelse(area_type == "flood_alert", "Flood alert", "Flood warning"),
          Issued = format(as.POSIXct(start_time, tz = "UTC", tryFormats = c("%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M:%S")), "%d %b %Y %H:%M"),
          `Highest level` = level_label(peak_level),
          `FGS coverage` = label,
          `Earliest statement` = fifelse(is.na(first_cover), "", format(as.Date(first_cover), "%d %b %Y")),
          `Highest FGS risk` = RANK_LABELS[pmin(pmax(as.integer(max_rank), 0L, na.rm = TRUE), 4L) + 1L],
          `Flood sources` = fifelse(is.na(sources) | !nzchar(sources), "", gsub(",", ", ", sources)),
          cat = cat, start_raw = start_time, end_raw = end_time, stale = as.logical(stale_open))]
  })

  # ---- Rapid Flood Guidance (FGS_Notebooks jobs 36 and 37) -----------------------------------------------------------------------
  # The updates are read for every session (the Overview banner needs them) every two minutes; the fetch is cached for a minute.
  # Held in a reactive value and replaced only when it changed, so the history table is not redrawn (and its selection lost) every two minutes.
  rfg_updates_rv <- reactiveVal(NULL)
  observe({
    invalidateLater(120000, session)
    new <- tryCatch(as.data.table(fetch_rfg_updates(50L)), error = function(e) NULL)
    if (!identical(new, isolate(rfg_updates_rv()))) rfg_updates_rv(new)
  })
  rfg_updates_all <- reactive(rfg_updates_rv())
  # The heartbeat: when job 36 last checked the feed, even if nothing changed. Read with the updates, every two minutes, and quietly absent if not built yet.
  rfg_check_rv <- reactiveVal(NULL)
  observe({
    invalidateLater(120000, session)
    new <- tryCatch(as.data.table(fetch_rfg_check()), error = function(e) NULL)
    if (!identical(new, isolate(rfg_check_rv()))) rfg_check_rv(new)
  })
  rfg_open <- reactive(identical(input$main_tabs, "Rapid Flood Guidance"))

  # The update the view shows: the one picked in the history table, else the one in force, else the newest that had guidance.
  rfg_view_key <- reactive({
    u <- rfg_updates_all()
    sel <- input$rfg_history_rows_selected
    if (!is.null(u) && length(sel) == 1L && sel <= nrow(u)) as.character(u$update_key[sel]) else rfg_default_key(u)
  })
  rfg_view_row <- reactive({
    u <- rfg_updates_all(); k <- rfg_view_key()
    if (is.null(u) || is.na(k)) NULL else u[update_key == k]
  })
  rfg_polys <- reactive({ req(rfg_open()); k <- rfg_view_key(); req(!is.na(k)); tryCatch(fetch_rfg_polygons(k), error = function(e) NULL) })
  rfg_expo <- reactive({ req(rfg_open()); k <- rfg_view_key(); req(!is.na(k)); tryCatch(as.data.table(fetch_rfg_exposure(k)), error = function(e) NULL) })
  rfg_areas_d <- reactive({ req(rfg_open()); k <- rfg_view_key(); req(!is.na(k)); tryCatch(as.data.table(fetch_rfg_areas(k)), error = function(e) NULL) })
  rfg_cons_d <- reactive({ req(rfg_open()); k <- rfg_view_key(); req(!is.na(k)); tryCatch(as.data.table(fetch_rfg_constituencies(k)), error = function(e) NULL) })
  rfg_sites_d <- reactive({ req(rfg_open()); k <- rfg_view_key(); req(!is.na(k)); tryCatch(as.data.table(fetch_rfg_sites(k)), error = function(e) NULL) })
  rfg_totals_d <- reactive({ req(rfg_open() || !is.null(rfg_current(rfg_updates_all()))); tryCatch(as.data.table(fetch_rfg_totals()), error = function(e) NULL) })

  output$rfg_note <- renderUI({
    if (rfg_open() && is.null(rfg_updates_all()))
      return(tags$p(class = "text-muted", "Rapid flood guidance could not be loaded yet. It needs the ingest job (pipeline notebook 36)."))
    if (rfg_open() && nrow(rfg_updates_all()) == 0L) return(tags$p(class = "text-muted", "No rapid flood guidance has been stored yet."))
    NULL
  })

  output$rfg_status <- renderUI({
    u <- rfg_updates_all(); req(!is.null(u), nrow(u) > 0L)
    cur <- rfg_current(u); v <- rfg_view_row()
    n <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
    head <- if (!is.null(cur)) tags$div(class = "alert alert-warning", tags$strong("Rapid flood guidance is in force."))
            else tags$div(class = "alert alert-secondary", tags$strong("No rapid flood guidance at this time."), " ", rfg_check_text(u, rfg_check_rv()))
    if (is.null(v) || nrow(v) == 0L) return(head)
    tot <- rfg_totals_d(); t <- if (is.null(tot)) NULL else tot[update_key == v$update_key]
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    shown <- if (!identical(as.character(v$update_key), as.character(cur$update_key %||% ""))) sprintf("Showing update %s (%s).", v$update_key, if (isTRUE(v$is_present)) "an earlier update" else "no guidance") else NULL
    tags$div(head,
             if (!isTRUE(v$is_present)) tags$p(class = "app-caption", "This update has no polygons.") else tags$div(
               tags$p(class = "app-lead", sprintf("Issued %s. Last updated %s.", fmt_statement_time(v$issued_at, "%d %b %Y %H:%M"), fmt_statement_time(v$last_updated, "%d %b %Y %H:%M"))),
               if (!is.na(v$national_summary) && nzchar(v$national_summary)) tags$p(v$national_summary),
               if (!is.na(v$pdf_url) && nzchar(v$pdf_url)) tags$p(tags$a(href = v$pdf_url, target = "_blank", rel = "noopener", "Open the PDF")),
               if (!isTRUE(v$n_valid > 0)) tags$p(class = "app-caption", "None of this update's polygons is still valid: they have expired or been withdrawn. They are shown for the record."),
               tags$div(class = "kpi-row",
                        tile(sprintf("%s of %s", n(v$n_valid), n(v$n_polygons)), "polygons still valid"),
                        tile(if (is.null(t) || nrow(t) == 0L) "n/a" else n(t$people), "people under its polygons"),
                        tile(if (is.null(t) || nrow(t) == 0L) "n/a" else n(t$households), "households"),
                        tile(if (is.null(t) || nrow(t) == 0L) "n/a" else n(t$people_rs_high_medium), "of them in a High or Medium rivers and sea band")),
               tags$p(class = "app-caption", "A guidance polygon is a broad area where heavy showers may cause rapid flooding somewhere inside it. The people and households are everyone who lives in the area, not those expected to be flooded. The High or Medium band figure is the better guide to where flooding is most likely.")),
             if (!is.null(shown)) tags$p(class = "app-caption", shown))
  })

  output$rfg_map <- leaflet::renderLeaflet({
    m <- leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$Esri.WorldGrayCanvas)
    p <- rfg_polys()
    if (is.null(p) || nrow(p) == 0L) return(leaflet::setView(m, lng = -2.0, lat = 53.2, zoom = 6))
    ok <- p$is_valid %in% TRUE
    m <- leaflet::addPolygons(m, data = p, color = ifelse(ok, "#B35900", "#6C757D"), weight = 2, dashArray = ifelse(ok, NA, "6 4"), fillColor = ifelse(ok, "#F0A64A", "#ADB5BD"), fillOpacity = 0.45,
                              label = sprintf("Polygon %d%s", p$polygon_number, ifelse(ok, "", " (no longer valid)")),
                              popup = sprintf("<b>Polygon %d</b>%s<br>%s<br><i>%s</i>", p$polygon_number, ifelse(ok, "", " (no longer valid)"),
                                              htmltools::htmlEscape(ifelse(is.na(p$latest_update), "", p$latest_update)), htmltools::htmlEscape(ifelse(is.na(p$counties), "", p$counties))))
    bb <- sf::st_bbox(p)
    leaflet::fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  })

  output$rfg_polygon_table <- DT::renderDataTable({
    e <- rfg_expo(); p <- rfg_polys()
    if (is.null(p) || nrow(p) == 0L) return(DT::datatable(data.frame(Note = "No valid polygons."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(Polygon = p$polygon_number, Status = ifelse(p$is_valid %in% TRUE, "Valid", "No longer valid"), Counties = p$counties, `Latest update` = p$latest_update)
    if (!is.null(e) && nrow(e) > 0L) {
      m <- match(p$polygon_number, e$polygon_number)
      d[, `:=`(People = round(e$people[m]), Households = round(e$households[m]), `High or Medium band` = round(e$people_rs_high_medium[m]))]
      setcolorder(d, c("Polygon", "Status", "Counties", "People", "Households", "High or Medium band", "Latest update"))
    }
    DT::datatable(d, rownames = FALSE, selection = "none", options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE))
  })

  output$rfg_areas_table <- DT::renderDataTable({
    a <- rfg_areas_d()
    if (is.null(a) || nrow(a) == 0L) return(DT::datatable(data.frame(Note = "No warning or alert area has people under the polygons, or the counts are not built yet (pipeline notebook 37)."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    g <- a[, .(people = sum(people), hm = sum(people_rs_high_medium), polygons = uniqueN(polygon_key), kind = kind[1L], area_name = area_name[1L]), by = area_id][order(-people)]
    DT::datatable(data.table(Area = vapply(seq_len(nrow(g)), function(i) area_open_link(g$area_id[i], g$area_name[i]), character(1)),
                             Kind = ifelse(g$kind == "flood_warning", "Warning", "Alert"), `People under the polygons` = round(g$people),
                             `High or Medium band` = round(g$hm), Polygons = g$polygons),
                  rownames = FALSE, selection = "none", escape = FALSE, options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE)) |>
      DT::formatRound(c("People under the polygons", "High or Medium band"), digits = 0, mark = ",")
  })

  output$rfg_cons_table <- DT::renderDataTable({
    cn <- rfg_cons_d()
    if (is.null(cn) || nrow(cn) == 0L) return(DT::datatable(data.frame(Note = "No constituency has people under the polygons, or the counts are not built yet (pipeline notebook 37)."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    nm <- tryCatch(as.data.table(fetch_constituency_exposure())[, .(pcon = constituency_code, name = constituency_name)], error = function(e) NULL)
    g <- cn[, .(people = sum(people), households = sum(households), hm = sum(people_rs_high_medium), polygons = uniqueN(polygon_key)), by = pcon][order(-people)]
    g[, Constituency := if (is.null(nm)) pcon else ifelse(is.na(nm$name[match(pcon, nm$pcon)]), pcon, nm$name[match(pcon, nm$pcon)])]
    DT::datatable(g[, .(Constituency, `People under the polygons` = round(people), Households = round(households), `High or Medium band` = round(hm), Polygons = polygons)],
                  rownames = FALSE, selection = "none", options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE)) |>
      DT::formatRound(c("People under the polygons", "Households", "High or Medium band"), digits = 0, mark = ",")
  })

  output$rfg_sites_table <- DT::renderDataTable({
    s <- rfg_sites_d()
    if (is.null(s) || nrow(s) == 0L) return(DT::datatable(data.frame(Note = "No critical site lies inside the polygons, or the counts are not built yet (pipeline notebook 37)."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    chip <- function(b) if (!is.na(b) && b %in% FLOOD_BANDS$band) band_chip(b) else "<span class=\"text-muted\">Outside the bands</span>"
    DT::datatable(data.table(Site = site_display_name(s$name, s$site_type), Type = s$site_type, Polygon = sub("^.*\\|", "", s$polygon_key), Band = vapply(s$band, chip, character(1))),
                  rownames = FALSE, selection = "none", escape = FALSE, options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE, columnDefs = list(list(orderable = FALSE, targets = 3L))))
  })

  output$rfg_history <- DT::renderDataTable({
    u <- rfg_updates_all(); req(!is.null(u), nrow(u) > 0L)
    tot <- rfg_totals_d()
    ppl <- if (is.null(tot)) rep(NA_real_, nrow(u)) else tot$people[match(u$update_key, tot$update_key)]
    DT::datatable(data.table(`Last updated` = fmt_statement_time(u$last_updated, "%d %b %Y %H:%M"), Status = u$status, Update = ifelse(is.na(u$rfg_id), "", as.character(u$rfg_id)),
                             Polygons = ifelse(u$is_present, u$n_polygons, NA_integer_), `Still valid` = ifelse(u$is_present, u$n_valid, NA_integer_), `People under them` = round(ppl)),
                  rownames = FALSE, selection = list(mode = "single", selected = match(rfg_default_key(u), u$update_key), target = "row"),
                  options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE)) |>
      DT::formatRound("People under them", digits = 0, mark = ",")
  })

  # The banner on the Overview, only while guidance is in force.
  output$ov_rfg <- renderUI({
    cur <- rfg_current(rfg_updates_all()); req(!is.null(cur))
    tot <- rfg_totals_d(); t <- if (is.null(tot)) NULL else tot[update_key == cur$update_key]
    n <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
    ppl <- if (is.null(t) || nrow(t) == 0L) NA_real_ else if (!is.na(t$people_valid)) t$people_valid else t$people
    tags$div(class = "alert alert-warning ov-rfg", tags$strong("Rapid flood guidance is in force. "),
             sprintf("%s valid polygon%s%s. ", n(cur$n_valid), if (cur$n_valid == 1L) "" else "s",
                     if (is.na(ppl)) "" else sprintf(", with about %s people under them", n(ppl))),
             nav_link("Open rapid flood guidance", "Rapid Flood Guidance"))
  })

  # The guidance polygons on the forecast map, while they are in force and the layer is ticked.
  observe(with_layer_guard("Rapid flood guidance", function(x) invisible(NULL), notify = layer_notify, expr = {
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("live_map"), "rfg")
    if (!isTRUE(input$layer_rfg)) return()
    cur <- rfg_current(rfg_updates_all())
    if (is.null(cur)) { showNotification("No rapid flood guidance is in force.", type = "message", id = "rfg_none"); return() }
    p <- tryCatch(fetch_rfg_polygons(cur$update_key), error = function(e) NULL)
    if (!is.null(p) && "is_valid" %in% names(p)) p <- p[p$is_valid %in% TRUE, ]            # only what is in force now goes on the forecast map
    if (is.null(p) || nrow(p) == 0L) return()
    leaflet::addPolygons(proxy, data = p, group = "rfg", color = "#B35900", weight = 2, dashArray = "6 4", fillColor = "#F0A64A", fillOpacity = 0.35,
                         label = sprintf("Rapid flood guidance, polygon %d", p$polygon_number),
                         popup = sprintf("<b>Rapid flood guidance, polygon %d</b><br>%s<br><i>%s</i>", p$polygon_number, htmltools::htmlEscape(ifelse(is.na(p$latest_update), "", p$latest_update)),
                                         htmltools::htmlEscape(ifelse(is.na(p$counties), "", p$counties))))
  }))

  # ---- Warning areas (FGS_Notebooks job 35) --------------------------------------------------------------
  areas_started <- reactive(input$main_tabs %in% c("Warning areas", "Target Area", "Target Area Summary"))


  areas_all <- reactive({
    req(areas_started())
    safe_fetch(fetch_area_exposure)
  })

  # The area picker's choices (name and kind, by name), and what to select once they are in.
  area_choices_of <- function(x) { ord <- as.data.table(x)[order(area_name)]; stats::setNames(ord$area_id, sprintf("%s (%s)", ord$area_name, ifelse(ord$kind == "flood_warning", "warning", "alert"))) }
  area_picker_ready <- reactiveVal(FALSE)
  area_goto <- reactiveVal(NULL)

  # The county list and the area picker are filled once the figures are in.
  observe({
    x <- areas_all(); req(x)
    x <- as.data.table(x)
    updateSelectInput(session, "areas_county", choices = c("All" = "", sort(unique(na.omit(x$county)))), selected = isolate(input$areas_county))
    # The area picker is filled once. This observer re-runs whenever the tab changes (areas_all() depends on it), and filling the picker again would
    # reset its selection to the old value, undoing the choice an area link has just made.
    if (!isolate(area_picker_ready())) {
      area_picker_ready(TRUE)
      updateSelectizeInput(session, "area_pick", selected = isolate(restored_area() %||% area_goto() %||% input$area_pick), server = TRUE, choices = area_choices_of(x))
    }
  })

  # ---- Economics: the indicative expected annual damage (assumptions from FGS_Notebooks job 38) ----------------------------------
  econ_assump_d <- reactive(tryCatch(as.data.table(fetch_econ_assumptions()), error = function(e) NULL))
  output$econ_notes_live <- renderUI(economics_live_ui(econ_assump_d()))
  # Damage figures typed in by the user for this session only (nothing is written anywhere). NULL means the saved assumptions are used.
  econ_override <- reactiveVal(NULL)
  econ_p <- reactive(econ_apply_override(econ_with_provisional(econ_params(econ_assump_d())), econ_override()))

  # The line above the figures: a link to try one's own figures, and, while they are in use, a plain statement of it and a way back.
  econ_try_bar <- function(id) renderUI({
    o <- econ_override()
    p <- econ_with_provisional(econ_params(econ_assump_d()))
    if (!isTRUE(p$has_prob)) return(NULL)
    tags$p(class = "app-caption",
           if (is.null(o)) tagList(if (isTRUE(p$provisional)) tags$strong(sprintf("Provisional damage figures (%s, %s and %s per household per flood event), not agreed or sourced. ", fmt_gbp(p$damage[["low"]]), fmt_gbp(p$damage[["central"]]), fmt_gbp(p$damage[["high"]]))) else NULL,
                                   actionLink(id, "Try your own damage figures"), " to see the pounds and the range for them. Nothing is saved.")
           else tagList(tags$strong("Showing your own damage figures, not saved or agreed. "), actionLink(id, "Change them"), " or ", actionLink(paste0(id, "_clear"), "go back to the saved assumptions"), "."))
  })
  output$area_econ_bar <- econ_try_bar("econ_try_open_a")
  output$areas_econ_bar <- econ_try_bar("econ_try_open_t")
  output$gv_econ_bar <- econ_try_bar("econ_try_open_g")

  econ_try_modal <- function() {
    o <- econ_override()
    showModal(modalDialog(
      title = "Try your own damage figures",
      tags$p("Enter the average damage to one household in one flood event, in pounds. The figures apply to what you see in this session only. Nothing is saved, and they are not agreed values, so screenshots and downloads say so."),
      numericInput("econ_try_low", "Low (\u00a3 per household per flood event)", value = if (is.null(o)) NA else o[["low"]], min = 0, step = 1000),
      numericInput("econ_try_central", "Central (\u00a3)", value = if (is.null(o)) NA else o[["central"]], min = 0, step = 1000),
      numericInput("econ_try_high", "High (\u00a3)", value = if (is.null(o)) NA else o[["high"]], min = 0, step = 1000),
      footer = tagList(modalButton("Cancel"), actionButton("econ_try_apply", "Use these figures", class = "btn-primary")),
      easyClose = TRUE))
  }
  observeEvent(input$econ_try_open_a, econ_try_modal(), ignoreInit = TRUE)
  observeEvent(input$econ_try_open_t, econ_try_modal(), ignoreInit = TRUE)
  observeEvent(input$econ_try_open_g, econ_try_modal(), ignoreInit = TRUE)
  observeEvent(input$econ_try_apply, {
    v <- econ_try_validate(input$econ_try_low, input$econ_try_central, input$econ_try_high)
    if (!v$ok) { showNotification(v$msg, type = "warning", id = "econ_try_bad"); return() }
    econ_override(v$damage)
    removeModal()
  })
  for (id in c("econ_try_open_a_clear", "econ_try_open_t_clear", "econ_try_open_g_clear"))
    local({ i <- id; observeEvent(input[[i]], econ_override(NULL), ignoreInit = TRUE) })
  econ_area_d <- reactive({ x <- areas_all(); req(x); econ_area(x, econ_p()) })

  areas_table_data <- reactive({
    x <- areas_all()
    req(x, input$areas_kind, input$areas_source, input$areas_sort)
    x <- as.data.table(x)
    if (input$areas_kind != "both") x <- x[kind == input$areas_kind]
    if (nzchar(input$areas_county %||% "")) x <- x[county == input$areas_county]
    if (nzchar(input$areas_ea %||% "")) {
      ow <- tryCatch(area_owners_d(), error = function(e) NULL)
      x <- if (is.null(ow)) x[0L] else x[area_id %in% ow$area_id[!is.na(ow$ea_area) & trimws(ow$ea_area) == input$areas_ea]]
    }
    if (input$areas_source != "any") x <- x[grepl(input$areas_source, area_source, fixed = TRUE)]
    if (nzchar(trimws(input$areas_search %||% ""))) x <- x[grepl(trimws(input$areas_search), area_name, ignore.case = TRUE, fixed = TRUE)]
    x <- data.table::copy(x)
    ec <- tryCatch(econ_area_d(), error = function(e) NULL)
    x[, econ_sort := if (is.null(ec)) NA_real_ else { v <- ec$ead_central[match(area_id, ec$area_id)]; if (all(is.na(v))) ec$ehh_central[match(area_id, ec$area_id)] else v }]
    if (input$areas_sort == "area_name") x[order(area_name)] else x[order(-get(input$areas_sort), area_name, na.last = TRUE)]
  })

  # People under the forecast: an approximate, secondary figure. The potential areas are those that sit under a risk polygon (Low or above); the
  # exposure table counts everyone inside each whole area, not only the part the polygon covers, so the true figure is lower. Overlapping areas of one
  # kind share people, so the sum of each area's split people is the floor and the sum of the whole areas the ceiling.
  output$areas_forecast <- renderUI({
    req(areas_started())
    sit <- tryCatch(as.data.table(situation_latest_clean()), error = function(e) NULL)
    sid <- if (is.null(sit) || nrow(sit) == 0L) NA else suppressWarnings(as.integer(sit$fgs_statement_id[1L]))
    pot <- if (is.na(sid)) NULL else tryCatch(as.data.table(fetch_potential_area_list(sid, 2L)), error = function(e) NULL)
    ex <- areas_all()
    if (is.null(pot) || is.null(ex)) return(NULL)
    rows <- forecast_people_rows(ex, pot)
    if (nrow(rows) == 0L) return(tags$p(class = "app-caption", "No flood warning or alert area sits under the current forecast's risk polygons."))
    tags$div(class = "forecast-panel",
             tags$h2("Under the current forecast (approximate)"),
             tags$table(
               tags$thead(tags$tr(tags$th("Kind"), tags$th(class = "n", "Areas"), tags$th(class = "n", "People in those areas"), tags$th(class = "n", "of them in a High or Medium band"))),
               tags$tbody(lapply(seq_len(nrow(rows)), function(i) tags$tr(
                 tags$td(rows$Kind[i]), tags$td(class = "n", rows$areas[i]),
                 tags$td(class = "n", sprintf("%s to %s", format(round(rows$people_low[i]), big.mark = ","), format(round(rows$people_high[i]), big.mark = ","))),
                 tags$td(class = "n", format(round(rows$hm_high[i]), big.mark = ","))))) ),
             tags$p(class = "app-caption", "Not a forecast of who will be flooded. These are the people who live inside each whole area that sits under a risk polygon, so the real figure is lower. The low figure shares people who are in overlapping areas; the high figure counts them in each. Flood warning areas and flood alert areas are counted apart and should not be added together."))
  })

  output$areas_note <- renderUI({
    loaded <- if (areas_started()) areas_all() else NULL            # read first: a missing table is recorded once a fetch fails
    if ("ea_area_exposure" %in% names(data_gaps())) return(tags$p(class = "text-muted", gap_text("ea_area_exposure", "Warning areas")))
    if (areas_started() && is.null(loaded)) return(tags$p(class = "text-muted", "Warning area figures could not be loaded."))
    NULL
  })

  output$areas_band_legend <- renderUI({
    tags$div(class = "band-legend", lapply(seq_len(nrow(FLOOD_BANDS)), function(i)
      tags$span(tags$i(style = paste0("background:", FLOOD_BANDS$fill[i])), sprintf("%s (%s)", FLOOD_BANDS$band[i], FLOOD_BANDS$range[i]))))
  })

  # What was issued in the last 12 months, per area (NULL when the warning episodes table cannot be read).
  areas_issue_counts <- reactive({
    req(areas_started())
    tryCatch(as.data.table(fetch_area_issue_counts()), error = function(e) NULL)
  })

  areas_display <- function(x) {
    ic <- areas_issue_counts()
    issued <- if (is.null(ic)) rep(NA_integer_, nrow(x)) else { n <- ic$issued_12m[match(x$area_id, ic$area_id)]; as.integer(ifelse(is.na(n), 0L, n)) }
    ec <- tryCatch(econ_area_d(), error = function(e) NULL)
    m <- if (is.null(ec)) rep(NA_integer_, nrow(x)) else match(x$area_id, ec$area_id)
    ead_c <- if (is.null(ec)) rep(NA_real_, nrow(x)) else round(ec$ead_central[m])
    ead_r <- if (is.null(ec)) rep("", nrow(x)) else ifelse(is.na(ec$ead_central[m]), "", sprintf("%s to %s", fmt_gbp(ec$ead_low[m]), fmt_gbp(ec$ead_high[m])))
    data.table(
      Area = vapply(seq_len(nrow(x)), function(i) area_open_link(x$area_id[i], x$area_name[i]), character(1)),
      Kind = ifelse(x$kind == "flood_warning", "Warning", "Alert"),
      `EA area` = { ow <- tryCatch(area_owners_d(), error = function(e) NULL); o <- if (is.null(ow)) rep(NA_character_, nrow(x)) else ow$ea_area[match(x$area_id, ow$area_id)]; ifelse(is.na(o), "", o) },
      People = round(x$people), `Aged 65+` = round(x$over65),
      `In most deprived 20%` = sprintf("%.0f%%", 100 * x$share_people_imd_1_2),
      `People by flood band` = band_bar_html(x),
      `Households at High or Medium` = round(x$households_rs_high_medium),
      `Critical sites` = x$sites,
      `Risk score` = score_bar_html(x$risk_score),
      `Issued, last 12 months` = issued,
      `Expected annual damage (central)` = ead_c, `Range, low to high` = ead_r)
  }

  # The Environment Agency area that manages each warning and alert area (the feed's ea_area), for the area page and the Target Areas table.
  area_owners_d <- reactive(tryCatch(as.data.table(fetch_area_owners()), error = function(e) NULL))
  ea_area_choices <- function(ids = NULL) {
    ow <- tryCatch(area_owners_d(), error = function(e) NULL)
    if (is.null(ow)) return(c("All" = ""))
    v <- ow$ea_area[is.null(ids) | ow$area_id %in% ids]
    c("All" = "", sort(unique(trimws(v[!is.na(v) & nzchar(trimws(v))]))))
  }
  observe(updateSelectInput(session, "areas_ea", choices = ea_area_choices(), selected = isolate(input$areas_ea)))

  output$areas_table <- DT::renderDataTable({
    x <- areas_table_data()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "No areas to show."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(areas_display(x), rownames = FALSE, selection = "single", escape = FALSE,
                  options = list(pageLength = 15, scrollX = TRUE, dom = "tip", order = list(),
                                 columnDefs = list(list(orderable = FALSE, targets = c(0L, 6L, 9L))),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ areas"))) |>
      DT::formatRound(c("People", "Aged 65+", "Households at High or Medium"), digits = 0, mark = ",") |>
      DT::formatCurrency("Expected annual damage (central)", currency = "\u00a3", digits = 0)
  })

  # The row selected in the table: its written description and the areas that share people with it sit below the table.
  areas_selected <- reactive({
    row <- input$areas_table_rows_selected
    if (is.null(row)) return(NULL)
    tbl <- areas_table_data()
    if (row > nrow(tbl)) NULL else tbl[row]
  })

  # The written description of an area, from its exposure row. Used under the table and on the detail page.
  area_description <- function(a) {
    n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    bands <- c(`Very Low` = a$people_rs_very_low, Low = a$people_rs_low, Medium = a$people_rs_medium, High = a$people_rs_high)
    tags$div(
      tags$h3(a$area_name),
      tags$p(class = "app-caption", sprintf("%s, %s. %s km2.", a$type_text, tools::toTitleCase(a$area_source), format(a$area_km2, nsmall = 1))),
      tags$ul(
        tags$li(sprintf("%s people live in %s households (%s addresses).", n(a$people), n(a$households), n(a$addresses))),
        tags$li(sprintf("%s people (%.0f%%) are in a High or Medium band for rivers and the sea; %s are in Flood Zone 3.",
                        n(a$people_rs_high_medium), 100 * a$share_people_high_medium, n(a$people_fz3))),
        tags$li(sprintf("By band: %s.", paste(sprintf("%s %s", names(bands), n(bands)), collapse = ", "))),
        tags$li(sprintf("%s people (%.0f%%) are also in another area of this kind. Counted once across overlapping areas this area has %s; split evenly it has %s.",
                        n(a$people_shared), 100 * a$share_people_shared, n(a$people_unique), n(a$people_split))),
        tags$li(sprintf("%s over 65s; %.0f%% of people live in the most deprived fifth of England.", n(a$over65), 100 * a$share_people_imd_1_2)),
        if (!is.na(a$risk_score)) tags$li(sprintf("Risk score %.1f of 100 (the people-weighted average of the 100 m cells inside the area; the highest cell scores %.0f).", a$risk_score, a$risk_score_max)),
        tags$li(sprintf("%s critical sites: %s health, %s education, %s emergency, %s utilities; %s in a High or Medium band.",
                        a$sites, a$sites_health, a$sites_education, a$sites_emergency, a$sites_utilities, a$sites_rs_high_medium))),
      tags$p(actionLink("areas_open_selected", "Open the full Target Area page with the maps and critical sites")))
  }

  output$areas_description <- renderUI({
    a <- areas_selected()
    if (is.null(a)) return(tags$p(class = "text-muted", "Select a row in the table for a written description of the area."))
    area_description(a)
  })

  overlaps_table <- function(a) {
    if (is.null(a)) return(DT::datatable(data.frame(Note = "Select an area above."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    o <- safe_fetch(fetch_area_overlaps, a$area_id)
    if (is.null(o) || nrow(o) == 0L) return(DT::datatable(data.frame(Note = "No other area of this kind shares people with it."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    o <- as.data.table(o)
    o[, Other := fifelse(area_id_a == a$area_id, name_b, name_a)]
    DT::datatable(o[, .(`Overlapping area` = Other, People = round(people), Addresses = round(addresses))], rownames = FALSE, selection = "none",
                  options = list(pageLength = 10, dom = "tip"))
  }
  output$areas_overlaps <- DT::renderDataTable(overlaps_table(areas_selected()))

  observeEvent(input$areas_open_selected, {
    a <- areas_selected(); req(a)
    area_goto(a$area_id)
    updateTabsetPanel(session, "main_tabs", selected = "Target Area")
    updateSelectizeInput(session, "area_pick", selected = a$area_id, server = TRUE, choices = area_choices_of(areas_all()))
  })

  # A restored link: Shiny hands the saved area back after the first flush (onRestored), usually after the picker was first filled with nothing selected, and a
  # server-side picker cannot take its restored value by itself. Apply the saved area as soon as both the saved value and the choices are there.
  observeEvent(list(restored_area(), area_picker_ready()), {
    id <- restored_area()
    req(id, nzchar(id), area_picker_ready())
    restored_area(NULL)
    x <- tryCatch(areas_all(), error = function(e) NULL); req(x)
    if (id %in% x$area_id) {
      area_goto(id)
      updateSelectizeInput(session, "area_pick", selected = id, server = TRUE, choices = area_choices_of(x))
    }
  })

  # An area link anywhere (table, map popup) opens its detail page.
  observeEvent(input$area_open, {
    id <- gsub("[^A-Za-z0-9_.-]", "", input$area_open)
    x <- tryCatch(areas_all(), error = function(e) NULL)
    if (is.null(x)) x <- safe_fetch(fetch_area_exposure)
    req(x, id %in% x$area_id)
    area_goto(id)
    updateTabsetPanel(session, "main_tabs", selected = "Target Area")
    updateSelectizeInput(session, "area_pick", selected = id, server = TRUE, choices = area_choices_of(x))
  })

  area_sel <- reactive({
    req(input$area_pick)
    x <- as.data.table(areas_all())
    r <- x[area_id == input$area_pick]
    req(nrow(r) == 1L)
    r
  })

  area_n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")

  output$area_head <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL)
    if (is.null(a)) return(tags$p(class = "text-muted", "Choose an area above, or select one in the Warning areas table."))
    cells <- tryCatch(area_cells(), error = function(e) NULL)
    tags$div(tags$div(class = "page-title-row", tags$h1(class = "app-title", a$area_name), watch_star("area", a$area_id, a$area_name)),
             tags$p(class = "app-lead", sprintf("%s %s.%s", a$type_text, a$area_id,
                                                if (!is.null(cells) && nrow(cells)) sprintf(" Held in %s cells of 100 m.", area_n(nrow(cells))) else ""),
                    {  ot <- area_owner_text(tryCatch(area_owners_d(), error = function(e) NULL), a$area_id)
                       if (nzchar(ot)) paste0(" ", ot) else "" }))
  })

  output$area_rfg <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    cur <- rfg_current(rfg_updates_all()); req(!is.null(cur))
    areas <- tryCatch(as.data.table(fetch_rfg_areas(cur$update_key)), error = function(e) NULL)
    txt <- rfg_flag_text(rfg_area_flag(areas, a$area_id, a$people), "area")
    req(!is.null(txt))
    tags$div(class = "alert alert-warning", txt, " ", nav_link("Open rapid flood guidance", "Rapid Flood Guidance"))
  })

  output$area_kpis <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    tags$div(class = "kpi-row",
             tile(area_n(a$people), "people"),
             tile(area_n(a$households), "households"),
             tile(area_n(a$over65), sprintf("aged 65 or over (%.0f%%)", 100 * a$over65 / max(a$people, 1))),
             tile(sprintf("%.0f%%", 100 * a$share_people_imd_1_2), "live in the most deprived 20% of neighbourhoods"),
             tile(area_n(a$sites), "critical sites"))
  })

  # The rivers and sea band table of one area (a one-row table of exposure): used by the full Target Area page and the summary.
  area_bands_ui <- function(a) {
    rows <- lapply(seq_len(nrow(FLOOD_BANDS)), function(i) {
      cc <- FLOOD_BANDS$col[i]
      p <- a[[paste0("people_", cc)]]; h <- a[[paste0("households_", cc)]]
      tags$tr(tags$td(HTML(band_chip(FLOOD_BANDS$band[i]))), tags$td(class = "n", sprintf("%.0f%%", 100 * p / max(a$people, 1))),
              tags$td(class = "n", area_n(p)), tags$td(class = "n", area_n(h)))
    })
    none <- max(a$people - a$people_rs_high - a$people_rs_medium - a$people_rs_low - a$people_rs_very_low, 0)
    tags$div(tags$table(
      tags$thead(tags$tr(tags$th("Band"), tags$th(class = "n", "Share of people"), tags$th(class = "n", "People"), tags$th(class = "n", "Households"))),
      tags$tbody(rows)),
      tags$p(class = "app-caption", sprintf("%s people live outside every band. Unique to this area, not shared with another area of its kind: %s people; split evenly across overlaps: %s.",
                                            area_n(none), area_n(a$people_unique), area_n(a$people_split))))
  }
  output$area_bands <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    area_bands_ui(a)
  })

  output$area_econ <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    p <- econ_p()
    if (!isTRUE(p$has_prob)) return(tags$p(class = "text-muted", "Not available yet. It needs the assumptions table (pipeline notebook 38)."))
    e <- econ_area(a, p)
    n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    tags$div(
      if (isTRUE(p$has_damage))
        tags$div(class = "kpi-row", tile(fmt_gbp(e$ead_low), "low"), tile(fmt_gbp(e$ead_central), "central"), tile(fmt_gbp(e$ead_high), "high"))
      else
        tags$div(tags$p(sprintf("About %s households a year are expected to flood in this area (central case, from the band probabilities).", format(signif(e$ehh_central, 2), trim = TRUE))),
                 tags$p(class = "text-muted", "No pound figure yet: the damage per household has not been set in the assumptions table (pipeline notebook 38).")),
      tags$p(class = "app-caption", sprintf("Households by band: High %s, Medium %s, Low %s, Very Low %s. ", n(a$households_rs_high), n(a$households_rs_medium), n(a$households_rs_low), n(a$households_rs_very_low)), econ_basis_text(p)))
  })

  # Who is vulnerable in one area: Census counts, and how many of them sit in a High or Medium band. Used by the full page and the summary.
  area_vuln_ui <- function(a) {
    if (is.null(a$no_car_households) || is.na(a$no_car_households))
      return(tags$p(class = "text-muted", "Not available yet. It needs the Census vulnerability counts (pipeline notebooks 29, 33 and 35)."))
    hh <- max(a$households, 1); pp <- max(a$people, 1)
    row <- function(label, n, base, hm) tags$tr(tags$td(label), tags$td(class = "n", area_n(n)), tags$td(class = "n", sprintf("%.1f%%", 100 * n / base)), tags$td(class = "n", area_n(hm)))
    tags$div(
      tags$table(
        tags$thead(tags$tr(tags$th("Measure"), tags$th(class = "n", "In this area"), tags$th(class = "n", "Share"), tags$th(class = "n", "In a High or Medium band"))),
        tags$tbody(row("Households with no car or van", a$no_car_households, hh, a$no_car_households_rs_high_medium),
                   row("People in bad or very bad health", a$people_bad_health, pp, a$people_bad_health_rs_high_medium),
                   row("People whose day-to-day activities are limited a lot", a$people_limited_lot, pp, a$people_limited_lot_rs_high_medium))),
      tags$p(class = "app-caption", "Census 2021, shared out to the addresses of each output area, so they are estimates. Households share their base of households; people share their base of people. The last column counts those inside a High or Medium rivers and sea band."))
  }
  output$area_vuln <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    area_vuln_ui(a)
  })

  output$area_sw <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    if (is.null(a$people_sw_high))
      return(tags$p(class = "text-muted", "Not available yet. It needs the surface water layer (pipeline notebooks 30, 33 and 35)."))
    rows <- lapply(seq_len(nrow(FLOOD_BANDS)), function(i) {
      p <- a[[paste0("people_sw_", sub("^rs_", "", FLOOD_BANDS$col[i]))]]
      tags$tr(tags$td(HTML(band_chip(FLOOD_BANDS$band[i]))), tags$td(class = "n", sprintf("%.0f%%", 100 * p / max(a$people, 1))), tags$td(class = "n", area_n(p)))
    })
    tags$div(
      tags$table(tags$thead(tags$tr(tags$th("Band"), tags$th(class = "n", "Share of people"), tags$th(class = "n", "People"))), tags$tbody(rows)),
      tags$p(class = "app-caption", sprintf("%s people are in a High or Medium surface water band. Surface water is a separate hazard from the rivers and sea bands above, from a different Environment Agency dataset, and flood warning areas are not issued for it. It is shown as context and is never added to the figures above.",
                                            area_n(a$people_sw_high + a$people_sw_medium))))
  })

  output$area_sites <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    summary <- tags$p(sprintf("%s critical sites: %s health, %s education, %s emergency, %s utilities. %s are in a High or Medium band.",
                              a$sites, a$sites_health, a$sites_education, a$sites_emergency, a$sites_utilities, a$sites_rs_high_medium))
    s <- area_sites_data()
    if (is.null(s)) return(tags$div(summary, tags$p(class = "app-caption", "The list of named sites is not available yet (pipeline notebook 35 writes it).")))
    if (nrow(as.data.table(s)) == 0L) return(if (isTRUE(a$sites == 0)) tags$p(class = "text-muted", "No critical sites are inside this area.")
                                             else tags$div(summary, tags$p(class = "app-caption", "No critical sites are inside this area.")))
    summary
  })

  output$area_sites_table <- DT::renderDataTable({
    s <- area_sites_data(); req(!is.null(s)); s <- as.data.table(s); req(nrow(s) > 0L)
    chip <- function(b) if (!is.na(b) && b %in% FLOOD_BANDS$band) band_chip(b) else "<span class=\"text-muted\">Outside the bands</span>"
    nm <- site_display_name(s$name, s$site_type)
    star <- vapply(seq_len(nrow(s)), function(i) as.character(watch_star("site", s$site_id[i], nm[i])), character(1))
    d <- data.table(Site = nm, Type = s$site_type, Band = vapply(s$band, chip, character(1)), Watch = star)
    DT::datatable(d, rownames = FALSE, selection = "none", escape = FALSE,
                  options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE, columnDefs = list(list(orderable = FALSE, targets = c(2L, 3L)))))
  })

  output$area_sites_download <- renderUI({
    s <- area_sites_data(); req(!is.null(s), nrow(s) > 0L)
    downloadButton("download_area_sites", "Download this area's critical sites", class = "btn-sm btn-outline-secondary")
  })

  # The sites inside the chosen area, or NULL when the pipeline table is missing (no banner: the page says so).
  area_sites_data <- reactive({
    req(input$area_pick)
    tryCatch(fetch_area_sites(input$area_pick), error = function(e) NULL)
  })
  output$download_area_sites <- downloadHandler(
    filename = function() sprintf("area_%s_critical_sites_%s.csv", gsub("[^A-Za-z0-9_.-]", "", input$area_pick %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      s <- area_sites_data()
      data.table::fwrite(if (is.null(s)) data.table() else as.data.table(s)[, .(Site = site_display_name(name, site_type), Type = site_type, Group = site_group, Band = band)], file, bom = TRUE)
    })

  area_cons_names <- reactive({
    l <- tryCatch(fetch_area_constituency_links(), error = function(e) NULL)
    area_constituency_names(l)
  })

  output$area_cons <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    nm <- unname(area_cons_names()[a$area_id])
    if (length(nm) == 0L || is.na(nm)) return(tags$p(class = "text-muted", "No constituency links found for this area."))
    tags$p(nm)
  })

  # ---- Gauges linked to the chosen area (job 28's thresholds) -----------------------------------------------------------------
  area_gauges_raw <- reactive({
    req(input$area_pick)
    invalidateLater(120000, session)
    tryCatch(fetch_area_gauges(input$area_pick), error = function(e) NULL)
  })

  area_gauges <- reactive({
    raw <- area_gauges_raw()
    if (is.null(raw)) return(NULL)
    area_gauge_rows(raw)
  })

  output$area_gauges_note <- renderUI({
    g <- area_gauges()
    if (is.null(g)) return(tags$p(class = "text-muted", "The linked gauges could not be loaded. The thresholds are in the restricted schema, and notebook 28 builds the links."))
    if (nrow(g) == 0L) return(tags$p("No gauge is linked to this area's flood warning thresholds yet (notebook 28 links the thresholds that match a gauge by its FFFS id and unit)."))
    live <- g[g$status != "No recent reading", , drop = FALSE]
    if (nrow(live) == 0L) return(tags$p(class = "text-muted", "No linked gauge has a reading from the last three hours."))
    near <- live[order(live$headroom), ][1L, ]
    tags$p(sprintf("%d threshold%s on %d gauge%s. Closest: %s at %.2f m against %s %.2f m, %s (%s).", nrow(g), if (nrow(g) == 1L) "" else "s", length(unique(g$measure_uri)), if (length(unique(g$measure_uri)) == 1L) "" else "s",
                   if (nzchar(near$gauge)) near$gauge else "a gauge", near$last_value, near$label, near$threshold,
                   if (near$headroom <= 0) sprintf("%.2f m above it", -near$headroom) else sprintf("%.2f m below it", near$headroom), tolower(near$status)))
  })

  output$area_gauges_table <- DT::renderDataTable({
    g <- area_gauges()
    if (is.null(g) || nrow(g) == 0L) return(DT::datatable(data.frame(Note = "Nothing to list."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(
      Gauge = vapply(seq_len(nrow(g)), function(i) gauge_open_link(g$measure_uri[i], if (nzchar(g$gauge[i])) g$gauge[i] else "gauge"), character(1)),
      River = g$river, Threshold = g$label, `Threshold (m)` = round(g$threshold, 2), `Level (m)` = round(g$last_value, 2),
      `Headroom (m)` = round(g$headroom, 2), Trend = trend_label(g$rate), Status = g$status,
      Read = ifelse(is.na(g$last_time), "", format(g$last_time, "%d %b %H:%M", tz = "UTC")))
    DT::datatable(d, rownames = FALSE, selection = "none", escape = FALSE, options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE,
                                                                                         columnDefs = list(list(orderable = FALSE, targets = 0L)))) |>
      DT::formatStyle("Status", fontWeight = DT::styleEqual(c("At or above", "Close and rising"), c("700", "600")),
                      color = DT::styleEqual(c("At or above", "Close and rising", "Close"), c(APP_SEVERE_HEX, APP_WARNING_HEX, APP_PALETTE$ink)))
  })

  # A gauge link anywhere sends the app to River levels and flows with that gauge's station chosen and the thresholds drawn.
  rt_goto_uri <- reactiveVal(NULL)
  observeEvent(input$goto_gauge, {
    rt_goto_uri(gsub("[^A-Za-z0-9:/._#-]", "", input$goto_gauge))
    updateTabsetPanel(session, "main_tabs", selected = "Hydrometrics")
    updateCheckboxInput(session, "rt_thresholds", value = TRUE)
  })
  observeEvent(list(rt_goto_uri(), rt_reg()), {
    uri <- rt_goto_uri(); reg <- rt_reg()
    req(uri, reg)
    rt_goto_uri(NULL)
    st <- reg$station[match(uri, reg$measure_uri)]
    if (!is.na(st)) rt_sync(reg, RT_ALL, RT_ALL, RT_ALL, st, RT_ALL)
  })

  # ---- Warning issue history for the chosen area (job 25's episodes) ----------------------------------------------------
  area_episodes <- reactive({
    req(input$area_pick)
    tryCatch(fetch_area_episodes(input$area_pick), error = function(e) NULL)
  })

  output$area_issue_summary <- renderUI({
    ep <- area_episodes()
    if (is.null(ep)) return(tags$p(class = "text-muted", "The issue history could not be loaded."))
    s <- area_issue_summary(ep)
    if (s$total == 0L) return(tags$p("No alert or warning has been issued for this area in the history held."))
    d <- function(x) format(x, "%d %b %Y", tz = "UTC")
    tags$ul(
      if (!is.na(s$in_force_since)) tags$li(tags$strong(sprintf("In force now, since %s.", format(s$in_force_since, "%d %b %Y %H:%M", tz = "UTC")))),
      tags$li(sprintf("%d issued in the last 12 months, %d in all.", s$last12, s$total)),
      tags$li(sprintf("%d reached a severe flood warning.", s$severe)),
      tags$li(sprintf("Most recent issue %s. Median time in force %s.", d(s$latest), if (is.na(s$median_minutes)) "not known" else duration_label(s$median_minutes))))
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$area_issue_chart <- plotly::renderPlotly({
      ep <- area_episodes(); req(ep, nrow(ep) > 0L)
      m <- issue_counts_by_month(ep)
      cols <- c(`Flood alert` = APP_ALERT_HEX, `Flood warning` = APP_WARNING_HEX, `Severe flood warning` = APP_SEVERE_HEX)
      fig <- plotly::plot_ly()
      for (lv in names(cols)) {
        z <- m[level == lv]
        fig <- plotly::add_bars(fig, x = z$month, y = z$n, name = lv, marker = list(color = unname(cols[[lv]])), hovertemplate = paste0("%{y} issued<extra>", lv, "</extra>"))
      }
      top <- max(m[, .(t = sum(n)), by = month]$t, 1L)
      app_plot_style(fig, height = 240, barmode = "stack", hovermode = "x unified",
                     xaxis = app_plot_axis(type = "date"), yaxis = app_plot_axis("Issued in the month", grid = TRUE, tickformat = "d", dtick = nice_dtick(top), range = c(0, top * 1.1)),
                     margin = list(t = 10, l = 50, r = 20))
    })
  }

  area_issue_rows <- reactive({
    ep <- data.table::copy(data.table::as.data.table(area_episodes())); req(nrow(ep) > 0L)
    ep[, ea_area_name := area_sel()$area_name]                           # the episodes table has the code; the formatter wants a name column
    warning_episode_rows(ep, as.Date("1900-01-01"), Sys.Date() + 1L)
  })

  output$area_issue_table <- DT::renderDataTable({
    ep <- area_episodes()
    x <- if (is.null(ep)) data.table() else area_issue_rows()
    if (nrow(x) == 0L) return(DT::datatable(data.frame(Note = "Nothing to list."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(x[, !c("Area", "Code")], rownames = FALSE, selection = "none", options = list(pageLength = 8, dom = "tip", order = list(), scrollX = TRUE))
  })

  output$download_area_issues <- downloadHandler(
    filename = function() sprintf("area_%s_issue_history_%s.csv", gsub("[^A-Za-z0-9_.-]", "", input$area_pick %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) data.table::fwrite(tryCatch(area_issue_rows(), error = function(e) data.table()), file, bom = TRUE))

  # ---- Gauge value ---------------------------------------------------------------------------------------------------------------
  gv_open <- reactive(input$main_tabs %in% c("Gauge value", "Gauges near thresholds"))
  gv_links <- reactive({ req(gv_open()); tryCatch(as.data.table(fetch_gauge_area_links()), error = function(e) NULL) })
  gv_ex <- reactive({ req(gv_open()); tryCatch(as.data.table(fetch_area_exposure()), error = function(e) NULL) })
  gv_ea <- reactive({ ex <- gv_ex(); req(!is.null(ex)); econ_area(ex, econ_p()) })
  gv_data_all <- reactive({
    l <- gv_links(); ex <- gv_ex(); req(!is.null(l), !is.null(ex))
    econ_gauge_value(l, gv_ea(), ex)
  })
  # The gauges with at least one linked area in the chosen EA area. Each keeps its whole value, across every area it drives, so a gauge shows one value on every filter.
  gv_data <- reactive({
    g <- gv_data_all()
    ea <- input$gv_ea %||% ""
    if (!nzchar(ea)) return(g)
    ow <- tryCatch(area_owners_d(), error = function(e) NULL); l <- gv_links()
    if (is.null(ow) || is.null(l)) return(g[0L])
    ids <- ow$area_id[!is.na(ow$ea_area) & trimws(ow$ea_area) == ea]
    g[measure_uri %in% unique(l$measure_uri[l$area_id %in% ids])]
  })
  observe({
    l <- gv_links(); req(!is.null(l))
    updateSelectInput(session, "gv_ea", choices = ea_area_choices(unique(l$area_id)), selected = isolate(input$gv_ea))
  })
  gv_money <- reactive(isTRUE(econ_p()$has_prob) && isTRUE(econ_p()$has_damage))

  output$gv_note <- renderUI({
    if (!identical(input$main_tabs, "Gauge value")) return(NULL)
    if (is.null(gv_links())) return(tags$p(class = "text-muted", "The links from gauges to warning areas could not be loaded (pipeline notebook 28)."))
    if (!isTRUE(econ_p()$has_prob)) return(tags$p(class = "text-muted", "The assumptions are not available yet (pipeline notebook 38)."))
    ea_note <- if (nzchar(input$gv_ea %||% "")) tags$p(class = "app-caption", sprintf("Showing the gauges with at least one linked area in the %s area. Each gauge's value is its whole value, across every area it drives, so it can include areas in other EA areas.", input$gv_ea))
    if (!gv_money()) return(tagList(tags$p(class = "text-muted", "No pound figure yet: the damage per household has not been set in the assumptions table (pipeline notebook 38). Gauges are ranked by the households expected to flood in a year in the areas they drive."), ea_note))
    ea_note
  })

  output$gv_kpis <- renderUI({
    g <- tryCatch(gv_data(), error = function(e) NULL); req(!is.null(g), nrow(g) > 0L)
    n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    tags$div(class = "kpi-row",
             tile(n(nrow(g)), "gauges linked to a warning area"),
             tile(n(sum(g$areas)), "gauge and area links"),
             tile(n(sum(g$sole_areas)), "areas with a single gauge"),
             tile(if (gv_money()) fmt_gbp(sum(g$split_central, na.rm = TRUE)) else format(signif(sum(g$ehh_split, na.rm = TRUE), 3), trim = TRUE),
                  if (gv_money()) "expected annual damage behind gauges (central)" else "households a year expected to flood behind gauges"))
  })

  output$gv_table <- DT::renderDataTable({
    g <- gv_data()
    if (nrow(g) == 0L) return(DT::datatable(data.frame(Note = "No gauge is linked to a warning area that has exposure figures."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- data.table(Gauge = vapply(seq_len(nrow(g)), function(i) gauge_open_link(g$measure_uri[i], if (is.na(g$gauge[i]) || !nzchar(g$gauge[i])) "gauge" else g$gauge[i]), character(1)),
                    River = ifelse(is.na(g$river), "", g$river), Areas = g$areas, `Only gauge for` = g$sole_areas, `People in its areas` = round(g$people))
    if (gv_money()) {
      d[, `:=`(`Split value (central)` = round(g$split_central), `Gross value (central)` = round(g$gross_central),
               `Split range, low to high` = sprintf("%s to %s", fmt_gbp(g$split_low), fmt_gbp(g$split_high)))]
    } else {
      d[, `:=`(`Households a year, split` = signif(g$ehh_split, 3), `Households a year, gross` = signif(g$ehh_gross, 3))]
    }
    t <- DT::datatable(d, rownames = FALSE, selection = "single", escape = FALSE,
                       options = list(pageLength = 15, dom = "ftip", scrollX = TRUE, order = list(), columnDefs = list(list(orderable = FALSE, targets = 0L))))
    t <- DT::formatRound(t, "People in its areas", digits = 0, mark = ",")
    if (gv_money()) DT::formatCurrency(t, c("Split value (central)", "Gross value (central)"), currency = "£", digits = 0) else t
  })

  gv_selected <- reactive({
    row <- input$gv_table_rows_selected
    if (is.null(row)) return(NULL)
    g <- gv_data()
    if (row > nrow(g)) NULL else g[row]
  })

  output$gv_detail_title <- renderUI({
    g <- gv_selected()
    if (is.null(g)) return(tags$p(class = "text-muted", "Select a gauge to see the areas behind it."))
    tags$p(tags$strong(if (is.na(g$gauge) || !nzchar(g$gauge)) "This gauge" else g$gauge), sprintf(" drives %d area%s.", g$areas, if (g$areas == 1L) "" else "s"))
  })

  output$gv_detail <- DT::renderDataTable({
    g <- gv_selected(); req(g)
    l <- unique(gv_links()[, .(area_id, measure_uri)]); l[, n_g := .N, by = area_id]
    x <- l[measure_uri == g$measure_uri]
    ex <- gv_ex(); ea <- gv_ea()
    x[, `:=`(name = ex$area_name[match(area_id, ex$area_id)], kind = ex$kind[match(area_id, ex$area_id)], people = ex$people[match(area_id, ex$area_id)],
             ead = ea$ead_central[match(area_id, ea$area_id)], ehh = ea$ehh_central[match(area_id, ea$area_id)])]
    x <- x[!is.na(name)][order(-(if (gv_money()) ead else ehh))]
    d <- data.table(Area = vapply(seq_len(nrow(x)), function(i) area_open_link(x$area_id[i], x$name[i]), character(1)), Kind = ifelse(x$kind == "flood_warning", "Warning", "Alert"),
                    People = round(x$people), `Gauges driving it` = x$n_g)
    if (gv_money()) d[, `:=`(`Value of the area (central)` = round(x$ead), `This gauge's share` = round(x$ead / x$n_g))]
    else d[, `:=`(`Households a year` = signif(x$ehh, 3))]
    t <- DT::formatRound(DT::datatable(d, rownames = FALSE, selection = "none", escape = FALSE, options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE)), "People", digits = 0, mark = ",")
    if (gv_money()) DT::formatCurrency(t, c("Value of the area (central)", "This gauge's share"), currency = "£", digits = 0) else t
  })

  output$gv_basis <- renderUI({
    if (!identical(input$main_tabs, "Gauge value")) return(NULL)
    tags$p(class = "app-caption", "A gauge's thresholds belong to flood warning areas (pipeline notebook 28). Gross is the full value of every area the gauge drives, so gross figures should not be added across gauges. ",
           "Split shares an area's value equally between the gauges that drive it, so split figures add up to the total. This says what depends on a gauge, not what it has been proved to prevent. ", econ_basis_text(econ_p()))
  })

  output$download_gv <- downloadHandler(
    filename = function() sprintf("gauge_value_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      g <- tryCatch(gv_data(), error = function(e) data.table())
      data.table::fwrite(if (nrow(g) == 0L) data.table() else g[, .(Gauge = gauge, River = river, Measure = measure_uri, Areas = areas, `Only gauge for` = sole_areas, People = round(people),
                                                                   `Split low` = round(split_low), `Split central` = round(split_central), `Split high` = round(split_high),
                                                                   `Gross low` = round(gross_low), `Gross central` = round(gross_central), `Gross high` = round(gross_high),
                                                                   `Households a year, split` = ehh_split, `Households a year, gross` = ehh_gross,
                                                                   Basis = if (isTRUE(econ_p()$override)) "your own damage figures, not saved or agreed" else if (isTRUE(econ_p()$provisional)) "provisional damage figures, not agreed or sourced" else "assumptions table")], file, bom = TRUE)
    })

  # ---- River and Tidal Levels ----------------------------------------------------------------------------------------------
  # Observed levels only: the newest reading at each gauge the flood warning thresholds are linked to, its recent trend, the nearest threshold, and the
  # last 24 hours. Nothing here is a forecast.
  tb_open <- reactive(identical(input$main_tabs, "River and Tidal Levels"))

  tb_raw <- reactive({
    req(tb_open())
    invalidateLater(120000, session)
    safe_fetch(fetch_threshold_board)
  })

  # One row per gauge before the filters, so the counts above the table say how many gauges there are.
  tb_gauges <- reactive({
    raw <- tb_raw(); req(!is.null(raw))
    ex <- tryCatch(fetch_area_exposure(), error = function(e) NULL)
    rows <- threshold_board_rows(raw, ex, within_m = as.numeric(input$tb_within), rising_only = FALSE, inforce = inforce_rv(), keep_further = TRUE)
    levels_by_gauge(rows)
  })

  tb_rows <- reactive({
    x <- tb_gauges(); req(!is.null(x))
    if (nrow(x) == 0L) return(x)
    keep <- rep(TRUE, nrow(x))
    if (!identical(input$tb_show %||% "near", "all")) keep <- keep & x$status != "Further"
    if (isTRUE(input$tb_rising)) keep <- keep & x$status %in% c("At or above", "Close and rising")
    k <- input$tb_kind %||% "both"
    if (k == "river") keep <- keep & !x$tidal
    if (k == "tidal") keep <- keep & x$tidal
    q <- tolower(trimws(input$tb_search %||% ""))
    if (nzchar(q)) keep <- keep & (grepl(q, tolower(ifelse(is.na(x$river), "", x$river)), fixed = TRUE) | grepl(q, tolower(ifelse(is.na(x$gauge), "", x$gauge)), fixed = TRUE))
    x[keep, , drop = FALSE]
  })

  # The last 24 hours for the gauges shown (at most 300), for the small trace. A failure leaves the column blank and nothing else.
  tb_traces <- reactive({
    x <- tb_rows(); req(nrow(x) > 0L)
    d <- safe_fetch(fetch_level_traces, head(x$measure_uri, 300L))
    if (is.null(d) || nrow(d) == 0L) return(list())
    d <- d[order(measure_uri, hour)]
    split(d$value, d$measure_uri)
  })

  output$tb_note <- renderUI({
    raw <- if (tb_open()) tb_raw() else NULL
    gap <- intersect(c("ea_fw_threshold_gauge_links", "ea_rt_latest", "ea_rt_readings_all", "ea_rt_measure_register"), names(data_gaps()))
    if (length(gap)) return(tags$p(class = "text-muted", gap_text(gap[1L], "River and Tidal Levels")))
    if (tb_open() && is.null(raw)) return(tags$p(class = "text-muted", "The thresholds and levels could not be loaded. The thresholds are in the restricted schema, so the app needs access to it."))
    if (!is.null(raw) && nrow(raw) == 0L) return(tags$p(class = "text-muted", "No thresholds are linked to gauges yet (pipeline notebook 28)."))
    NULL
  })

  output$tb_kpis <- renderUI({
    g <- tryCatch(tb_gauges(), error = function(e) NULL); req(!is.null(g))
    x <- tryCatch(tb_rows(), error = function(e) NULL); req(!is.null(x))
    tile <- function(big, small) tags$div(tags$b(big), tags$span(small))
    tags$div(class = "kpi-row",
             tile(sum(x$status == "At or above"), "at or above a threshold"),
             tile(sum(x$status == "Close and rising"), "close and rising"),
             tile(sum(x$status == "Close"), "close, not rising"),
             tile(if (is.null(inforce_rv())) "-" else sum(nzchar(x$in_force)), "with an alert or warning in force now"),
             tile(sprintf("%d of %d", nrow(x), nrow(g)), "gauges shown, with a recent reading"))
  })

  tb_display <- function(x) {
    tr <- tryCatch(tb_traces(), error = function(e) list())
    data.table(
      Status = x$status,
      River = ifelse(is.na(x$river), "", x$river),
      Gauge = vapply(seq_len(nrow(x)), function(i) gauge_open_link(x$measure_uri[i], if (is.na(x$gauge[i]) || !nzchar(x$gauge[i])) "gauge" else x$gauge[i]), character(1)),
      Kind = ifelse(x$tidal, "Tidal", "River"),
      `Level (m)` = round(x$last_value, 2),
      Trend = trend_label(x$rate),
      `Observed at (UTC)` = format(x$last_time, "%d %b %H:%M", tz = "UTC"),
      Threshold = ifelse(is.na(x$label) | !nzchar(x$label), sprintf("%.2f m", x$threshold), sprintf("%s %.2f m", x$label, x$threshold)),
      `Headroom (m)` = round(x$headroom, 2),
      `Last 24 hours` = vapply(seq_len(nrow(x)), function(i) level_sparkline(tr[[x$measure_uri[i]]], x$threshold[i]), character(1)),
      `Highest in 24 h (m)` = round(x$max_24h, 2),
      `Target Area` = vapply(seq_len(nrow(x)), function(i) paste0(area_open_link(x$area_id[i], x$area_name[i]), if (x$n_areas[i] > 1L) sprintf(" +%d", x$n_areas[i] - 1L) else ""), character(1)),
      `In force now` = if (is.null(inforce_rv())) rep("Not available", nrow(x)) else x$in_force)
  }

  output$tb_table <- DT::renderDataTable({
    x <- tryCatch(tb_rows(), error = function(e) NULL)
    if (is.null(x) || nrow(x) == 0L) return(DT::datatable(data.frame(Note = "No gauge matches. Try All gauges with a threshold, or a wider distance."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(tb_display(x), rownames = FALSE, selection = "none", escape = FALSE,
                  options = list(pageLength = 20, dom = "ftip", scrollX = TRUE, order = list(), columnDefs = list(list(orderable = FALSE, targets = c(2L, 9L, 11L))))) |>
      DT::formatStyle("In force now", fontWeight = "600", color = DT::styleEqual("Not available", "#505A5F", default = APP_SEVERE_HEX)) |>
      DT::formatStyle("Status", fontWeight = DT::styleEqual(c("At or above", "Close and rising"), c("700", "600")),
                      color = DT::styleEqual(c("At or above", "Close and rising", "Close"), c(APP_SEVERE_HEX, APP_WARNING_HEX, APP_PALETTE$ink)))
  })

  # The file has every column as plain values, with the measure's own id and the area's id, so a row can be traced to its source.
  output$download_tb <- downloadHandler(
    filename = function() sprintf("river_and_tidal_levels_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      x <- tryCatch(tb_rows(), error = function(e) NULL)
      d <- if (is.null(x) || nrow(x) == 0L) data.table() else data.table(
        Status = x$status, River = x$river, Gauge = x$gauge, Kind = ifelse(x$tidal, "Tidal", "River"), `Measure id` = x$measure_uri,
        `Level (m)` = round(x$last_value, 3), `Observed at (UTC)` = format(x$last_time, "%Y-%m-%d %H:%M:%S", tz = "UTC"), `Trend (m per hour)` = round(x$rate, 3),
        `Threshold` = x$label, `Threshold (m)` = round(x$threshold, 3), `Headroom (m)` = round(x$headroom, 3), `Highest in 24 h (m)` = round(x$max_24h, 3),
        `Target Area id` = x$area_id, `Target Area` = x$area_name, `Target Areas for this gauge` = x$n_areas, `In force now` = if (is.null(inforce_rv())) rep("Not available", nrow(x)) else x$in_force)
      data.table::fwrite(d, file, bom = TRUE)
    })

  output$area_responders <- renderUI({
    a <- tryCatch(area_sel(), error = function(e) NULL); req(a)
    g <- tryCatch(fetch_area_geographies(a$area_id), error = function(e) e)
    if (inherits(g, "error")) {
      mi <- missing_table_info(conditionMessage(g))
      return(tags$p(class = "text-muted", if (is.null(mi)) "Who responds could not be loaded." else gap_text("ea_area_geographies", "Who responds")))
    }
    g <- as.data.table(g)
    if (nrow(g) == 0L) return(tags$p(class = "text-muted", "No responder geographies found for this area."))
    responder_tables_ui(g)
  })

  output$download_exp_responders <- downloadHandler(
    filename = function() sprintf("warning_areas_by_responder_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      g <- tryCatch(fetch_area_geographies(NULL), error = function(e) NULL)
      ex <- tryCatch(as.data.table(fetch_area_exposure()), error = function(e) NULL)
      if (is.null(g) || nrow(g) == 0L) { data.table::fwrite(data.table(), file); return(invisible()) }
      g <- as.data.table(g)
      if (!is.null(ex)) g <- merge(g, ex[, .(kind, area_id, area_name = area_name)], by = c("kind", "area_id"), all.x = TRUE)
      data.table::fwrite(add_ea_area(g[, .(Kind = kind, `Area id` = area_id, Area = if ("area_name" %in% names(g)) area_name else NA_character_, Geography = geography, Code = code, Name = name,
                               People = round(people), Households = round(households), `Aged 65+` = round(over65),
                               `People at risk (High or Medium)` = round(people_rs_high_medium), `Share of the area's people` = share_of_area_people)], "Area id", tryCatch(area_owners_d(), error = function(e) NULL)),
                       file, bom = TRUE)
    })

  # The 100 m cells inside the area's boundary.
  area_shape <- reactive({ req(input$area_pick); tryCatch(fetch_area_shape(input$area_pick), error = function(e) NULL) })
  area_cells <- reactive({
    shp <- area_shape(); req(shp)
    cells_for_shape(shp)
  })
  cells_for_shape <- function(shp) {
    bb <- sf::st_bbox(shp)
    # Read at 100 m where the box is small, and in larger squares (worst band wins) where it is not, so a big estuary is whole, not cut off.
    n <- tryCatch(fetch_risk_grid_count(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]), error = function(e) NA_real_)
    if (is.na(n)) return(NULL)
    step <- grid_step_for(n)
    d <- tryCatch(fetch_risk_grid(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]], 0, 200000L, step), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    out <- cells_in_shape(grid_cell_corners(as.data.frame(d), step), shp)
    attr(out, "step") <- step
    out
  }

  # ---- Target Area Summary (Current Situation) ------------------------------------------------------------------------------------
  # The short version of the Target Area page: the questions answered at a glance. The Overview links open it; it links on to the full page. It has its own
  # area, so choosing one here never moves the full page's picker.
  rep_area <- reactiveVal(NULL)
  rep_open <- reactive(identical(input$main_tabs, "Target Area Summary"))

  observeEvent(input$area_report, {
    id <- gsub("[^A-Za-z0-9_.-]", "", input$area_report)
    x <- tryCatch(areas_all(), error = function(e) NULL)
    if (is.null(x)) x <- safe_fetch(fetch_area_exposure)
    req(x, id %in% x$area_id)
    rep_area(id)
    updateTabsetPanel(session, "main_tabs", selected = "Target Area Summary")
    updateSelectizeInput(session, "rep_pick", selected = id, server = TRUE, choices = area_choices_of(x))
  })
  observeEvent(input$rep_pick, if (nzchar(input$rep_pick %||% "")) rep_area(input$rep_pick), ignoreInit = TRUE)

  # Fill the picker once the figures are in. With no area chosen yet, open the severest area in force (a warning before an alert), so the page is never empty
  # in an event: nothing is invented, it is the first row of the in-force list that has figures.
  rep_picker_ready <- reactiveVal(FALSE)
  observe({
    x <- areas_all(); req(x, rep_open())
    if (isolate(rep_picker_ready())) return()
    rep_picker_ready(TRUE)
    x <- as.data.table(x)
    if (is.null(isolate(rep_area()))) {
      f <- isolate(inforce_rv())
      if (!is.null(f) && nrow(f)) {
        f <- as.data.table(f)[order(severity_level, -time_raised)]
        hit <- f$flood_area_id[f$flood_area_id %in% x$area_id]
        if (length(hit)) rep_area(hit[1L])
      }
    }
    updateSelectizeInput(session, "rep_pick", selected = isolate(rep_area()), server = TRUE, choices = area_choices_of(x))
  })

  rep_sel <- reactive({
    id <- rep_area(); req(id)
    x <- as.data.table(areas_all()); r <- x[area_id == id]
    req(nrow(r) == 1L)
    r
  })
  rep_shape <- reactive({ id <- rep_area(); req(id); tryCatch(fetch_area_shape(id), error = function(e) NULL) })
  rep_cells <- reactive({ shp <- rep_shape(); req(shp); cells_for_shape(shp) })
  # NULL when there are no polygons for the area. The reason is kept so the page can say why it fell back to the grid (a permission or missing table is not the same as an area job 39 did not cover).
  rep_nafra_why <- reactiveVal("")
  rep_nafra <- reactive({
    id <- rep_area(); req(id)
    tryCatch({
      r <- fetch_area_nafra(id)
      if (is.null(r)) {
        n <- tryCatch(db_query(sprintf("SELECT COUNT(DISTINCT area_id) AS n FROM %s", TBL_AREA_NAFRA))$n[1L], error = function(e) NA)
        rep_nafra_why(if (is.na(n)) "The table could not be read." else sprintf("The table holds %s areas and none of them is this one.", format(n, big.mark = ",")))
      } else rep_nafra_why("")
      r
    }, error = function(e) {
      rep_nafra_why(paste("The table could not be read:", substr(gsub("\\s+", " ", conditionMessage(e)), 1L, 160L)))
      NULL
    })
  })
  rep_sites <- reactive({ id <- rep_area(); req(id); tryCatch(fetch_area_sites(id), error = function(e) NULL) })

  output$rep_empty <- renderUI({
    if (!is.null(rep_area())) return(NULL)
    tags$p(class = "text-muted", "Choose an area above, or open one from the warnings and alerts in force on the Overview.")
  })

  output$rep_head <- renderUI({
    a <- tryCatch(rep_sel(), error = function(e) NULL); req(a)
    cur <- current_statement()
    ot <- area_owner_text(tryCatch(area_owners_d(), error = function(e) NULL), a$area_id)
    tags$div(class = "rep-head",
             tags$h2(class = "rep-area", a$area_name),
             tags$p(class = "app-lead", sprintf("%s %s.", a$type_text, a$area_id), if (nzchar(ot)) paste0(" ", ot)),
             tags$p(class = "app-caption",
                    if (is.null(cur)) "No statement loaded." else sprintf("Flood Guidance Statement #%s, issued %s. ", cur$statement_id, fmt_statement_time(cur$issued_at, "%d %B %Y %H:%M")),
                    "Senior Warner: [not held yet]. ",
                    HTML(area_open_link(a$area_id, "See the full picture for this area"))))
  })

  output$rep_kpis <- renderUI({
    a <- tryCatch(rep_sel(), error = function(e) NULL); req(a)
    tile <- function(big, small, placeholder = FALSE) tags$div(class = if (placeholder) "rep-placeholder", tags$b(big), tags$span(small))
    tags$div(class = "kpi-row",
             tile(area_n(a$people), "people"),
             tile(area_n(a$over65), "aged 65 or over"),
             tile(area_n(a$households), "households"),
             tile("x%", "of households signed up to get flood warnings (not held yet)", TRUE),
             tile(sprintf("%.0f%%", 100 * a$share_people_imd_1_2), "live in the most deprived 20% of neighbourhoods"),
             tile(area_n(a$sites), "critical sites"))
  })

  # The latest word on this area: what is in force now. Observed from the Environment Agency's warning feed, not inferred from the forecast.
  output$rep_status <- renderUI({
    a <- tryCatch(rep_sel(), error = function(e) NULL); req(a)
    f <- inforce_rv()
    if (is.null(f)) return(tags$p(class = "text-muted", "The warnings in force could not be read."))
    r <- as.data.table(f)[flood_area_id == a$area_id]
    if (nrow(r) == 0L) return(tags$div(class = "rep-status rep-status-none", tags$strong("Nothing in force"), tags$span("No flood warning or alert is in force for this area.")))
    r <- r[order(severity_level)][1L]
    icon <- c("1" = "severe", "2" = "warning", "3" = "alert")[[as.character(r$severity_level)]]
    tags$div(class = paste("rep-status", paste0("rep-status-", icon)), warning_icon(icon),
             tags$strong(toupper(IN_FORCE_LABELS[[as.character(r$severity_level)]]), " IN FORCE"),
             tags$span(sprintf("Raised %s. At this level since %s.",
                               format(as.POSIXct(r$time_raised, tz = "UTC"), "%a %d %b %H:%M"), format(as.POSIXct(r$time_severity_changed, tz = "UTC"), "%a %d %b %H:%M"))))
  })

  output$rep_vuln <- renderUI({ a <- tryCatch(rep_sel(), error = function(e) NULL); req(a); area_vuln_ui(a) })
  output$rep_bands <- renderUI({ a <- tryCatch(rep_sel(), error = function(e) NULL); req(a); area_bands_ui(a) })

  output$rep_sites <- renderUI({
    a <- tryCatch(rep_sel(), error = function(e) NULL); req(a)
    s <- rep_sites()
    if (is.null(s)) return(tags$p(class = "text-muted", "The list of named sites is not available yet (pipeline notebook 35 writes it)."))
    s <- as.data.table(s)
    if (nrow(s) == 0L) return(tags$p(class = "text-muted", "No critical sites are inside this area."))
    top <- head(s[order(-rofrs_rank, name)], 5L)
    chip <- function(b) if (!is.na(b) && b %in% FLOOD_BANDS$band) band_chip(b) else "<span class=\"text-muted\">Outside the bands</span>"
    tags$div(
      tags$table(tags$thead(tags$tr(tags$th("Site"), tags$th("Type"), tags$th("NaFRA2 flood risk"))),
                 tags$tbody(lapply(seq_len(nrow(top)), function(i) tags$tr(tags$td(site_display_name(top$name[i], top$site_type[i])), tags$td(top$site_type[i]), tags$td(HTML(chip(top$band[i]))))))),
      tags$p(class = "app-caption", sprintf("The five highest of %s critical sites, worst band first.", a$sites)))
  })

  # Five days of forecast over this area, from the newest statement only. While that statement is still being processed its rows for this area do not exist
  # yet, and saying "No risk flagged" then would be wrong, so the page says it is waiting.
  output$rep_forecast <- renderUI({
    a <- tryCatch(rep_sel(), error = function(e) NULL); req(a)
    cur <- current_statement()
    if (is.null(cur)) return(tags$p(class = "text-muted", "No statement is loaded."))
    if (identical(situation_alignment(), "behind"))
      return(tags$p(class = "text-muted", sprintf("Statement #%s has been imported and is still being processed. The forecast for this area appears when it finishes.", cur$statement_id)))
    rows <- tryCatch(fetch_area_forecast(cur$statement_id, a$area_id), error = function(e) NULL)
    if (is.null(rows)) return(tags$p(class = "text-muted", "The forecast for this area could not be read."))
    days <- area_forecast_days(rows)
    base <- tryCatch(as.Date(substr(cur$issued_at, 1L, 10L)), error = function(e) NA)
    tagList(forecast_strip_html(days, if (is.na(base)) NULL else base + 0:4),
            tags$p(class = "app-caption", "The worst forecast risk over this area on each day, with the impact and likelihood from the Flood Guidance Statement risk matrix. ",
                   "It is a forecast of risk, not a warning."))
  })

  output$rep_hist <- renderUI({
    cells <- tryCatch(rep_cells(), error = function(e) NULL)
    if (is.null(cells)) return(tags$p(class = "text-muted", "The 100 m grid is not available (pipeline notebook 34)."))
    tagList(risk_histogram_html(risk_score_histogram(cells$risk_score)),
            tags$p(class = "app-caption", sprintf("%s cells of 100 m inside the area, by composite risk score. ", formatC(nrow(cells), format = "d", big.mark = ","),
                                                  if (identical((attr(cells, "step") %||% 100), 100)) "" else "Cells are larger than 100 m here because the area is big. "),
                   HTML(guide_link_html("risk-grid", "How the risk score is calculated"))))
  })

  output$rep_map <- leaflet::renderLeaflet({
    shp <- rep_shape()
    m <- leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25))
    m <- leaflet::addProviderTiles(m, leaflet::providers$Esri.WorldGrayCanvas)
    if (is.null(shp)) return(m)
    bb <- sf::st_bbox(shp)
    bands <- rep_nafra()
    if (!is.null(bands) && nrow(bands) > 0L) {
      m <- add_nafra_bands(m, bands)
    } else {
      cells <- tryCatch(rep_cells(), error = function(e) NULL)
      if (!is.null(cells) && nrow(cells) > 0L) {
        sq <- grid_cells_sf(cells, attr(cells, "step") %||% 100); fill <- grid_band_colour(cells$haz_rs)
        m <- leaflet::addPolygons(m, data = sq, stroke = TRUE, weight = 0.6, color = fill, opacity = 0.85, fillColor = fill, fillOpacity = 0.85, popup = grid_popup(sq))
      }
    }
    m <- leaflet::addPolygons(m, data = shp, fill = FALSE, color = "#BE0553", weight = 2.5, dashArray = "6 5", opacity = 1)
    m <- leaflet::fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    leaflet::addLegend(m, position = "bottomleft", colors = c(FLOOD_BANDS$fill, "#F3F2F1"), labels = c(FLOOD_BANDS$band, "None"), title = "NaFRA2 flood risk", opacity = 0.9)
  })

  output$rep_map_note <- renderUI({
    req(rep_area())
    b <- rep_nafra()
    if (!is.null(b) && nrow(b) > 0L)
      return(tags$p(class = "app-caption", "The NaFRA2 rivers and sea bands as mapped, clipped to the area, with the area outlined. Surface water is not shown."))
    tags$p(class = "app-caption rep-fallback", "The band polygons for this area are not available yet (pipeline notebook 39), so the map shows 100 m grid squares coloured by their NaFRA2 band. The area is outlined.",
      if (nzchar(rep_nafra_why())) tags$span(class = "rep-why", paste("", rep_nafra_why())))
  })

  area_map <- function(mode) {
    shp <- area_shape()
    m <- leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25))
    m <- leaflet::addProviderTiles(m, leaflet::providers$Esri.WorldGrayCanvas)
    if (is.null(shp)) return(m)
    bb <- sf::st_bbox(shp)
    cells <- tryCatch(area_cells(), error = function(e) NULL)
    if (!is.null(cells) && nrow(cells) > 0L) {
      fill <- if (mode == "score") grid_colour(cells$risk_score) else grid_band_colour(cells$haz_rs)
      sq <- grid_cells_sf(cells, attr(cells, "step") %||% 100)
      m <- leaflet::addPolygons(m, data = sq, stroke = TRUE, weight = 0.6, color = fill, opacity = 0.85, fillColor = fill, fillOpacity = 0.85,
                                popup = grid_popup(sq))
    }
    m <- leaflet::addPolygons(m, data = shp, fill = FALSE, color = "#BE0553", weight = 2.5, dashArray = "6 5", opacity = 1)
    m <- leaflet::fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    if (mode == "score") {
      leaflet::addLegend(m, position = "bottomleft", colors = GRID_COLOURS, labels = GRID_LABELS, title = "Risk score", opacity = 0.9)
    } else {
      leaflet::addLegend(m, position = "bottomleft", colors = c(FLOOD_BANDS$fill, "#F3F2F1"), labels = c(FLOOD_BANDS$band, "None"), title = "Flood band", opacity = 0.9)
    }
  }
  output$area_grid_map <- leaflet::renderLeaflet(area_map("score"))
  output$area_band_map <- leaflet::renderLeaflet(area_map("band"))

  output$area_grid_note <- renderUI({
    cells <- tryCatch(area_cells(), error = function(e) NULL)
    if (is.null(input$area_pick) || !nzchar(input$area_pick)) return(NULL)
    if (is.null(cells)) return(tags$p(class = "text-muted", "The 100 m grid is not available (pipeline notebook 34)."))
    if (nrow(cells) == 0L) return(tags$p(class = "text-muted", "No grid cells inside this area."))
    st <- attr(cells, "step") %||% 100
    if (st > 100) tags$p(class = "text-muted small", sprintf("This area is large, so cells are shown as %s m squares: each takes the worst band and the highest score of the 100 m cells in it.", format(st, big.mark = ",")))
    else NULL
  })

  output$download_area_brief <- downloadHandler(
    filename = function() sprintf("area_brief_%s_%s.pdf", gsub("[^A-Za-z0-9_.-]", "", input$area_pick %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      a <- as.data.frame(area_sel())
      sites <- tryCatch(fetch_area_sites(a$area_id), error = function(e) NULL)
      geos <- tryCatch(fetch_area_geographies(a$area_id), error = function(e) NULL)
      cons <- tryCatch(unname(area_constituency_names(fetch_area_constituency_links())[a$area_id]), error = function(e) NA_character_)
      p <- econ_p(); e <- if (isTRUE(p$has_prob)) econ_area(a, p) else NULL
      econ <- if (is.null(e)) NULL else if (isTRUE(p$has_damage)) sprintf("Indicative expected annual damage: %s. %s", econ_range_text(e$ead_low, e$ead_central, e$ead_high), econ_basis_text(p)) else NULL
      area_brief_pdf(file, area_brief_content(a, sites, geos, if (length(cons) == 0L) NA_character_ else cons, econ = econ))
    }, contentType = "application/pdf")

  output$download_area_cells <- downloadHandler(
    filename = function() sprintf("area_%s_cells_100m_%s.csv", gsub("[^A-Za-z0-9_.-]", "", input$area_pick %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      cells <- tryCatch(area_cells(), error = function(e) NULL)
      keep <- c("easting", "northing", "people", "imd_decile", "haz_rs", "critical_sites", "risk_score")
      data.table::fwrite(if (is.null(cells)) data.table() else as.data.table(cells)[, intersect(keep, names(cells)), with = FALSE], file, bom = TRUE)
    })

  output$area_overlaps <- DT::renderDataTable(overlaps_table(tryCatch(area_sel(), error = function(e) NULL)))

  output$areas_coverage <- renderUI({
    req(areas_started())
    cv <- safe_fetch(fetch_area_coverage)
    if (is.null(cv) || nrow(cv) == 0L) return(NULL)
    cv <- as.data.table(cv)
    n <- function(v) format(round(v), big.mark = ",")
    all_ <- cv[kind == "all"]
    line <- function(k, what) {
      r <- cv[kind == k]
      if (nrow(r) == 0L) return(NULL)
      tags$li(sprintf("%s areas cover %s people (%.0f%% of England). %s people in a High or Medium band (%.0f%% of those) are in no %s area.",
                      what, n(r$people), 100 * r$people / all_$people, n(r$people_high_medium_not_in_area),
                      100 * r$people_high_medium_not_in_area / max(all_$people_rs_high_medium, 1), tolower(what)))
    }
    tags$div(
      tags$p(sprintf("%s people in England are in a High or Medium band for rivers and the sea. Each person is counted once here, however many areas they are in.", n(all_$people_rs_high_medium))),
      tags$ul(line("flood_warning", "Flood warning"), line("flood_alert", "Flood alert")),
      tags$p(class = "app-caption", "A gap is not an error. Warning areas follow rivers and coasts the Environment Agency forecasts, and not every band-risk address sits on one."))
  })

  exp_areas <- reactive({
    x <- safe_fetch(fetch_area_exposure)
    if (is.null(x) || nrow(x) == 0L) return(data.table())
    x <- as.data.table(x)[order(kind, -people_rs_high_medium)]
    add_ea_area(x[, .(Kind = kind, `Area id` = area_id, Area = area_name, Source = area_source, County = county, People = round(people),
          Households = round(households), `People at risk (High or Medium)` = round(people_rs_high_medium),
          `People in Flood Zone 3` = round(people_fz3), `People also in another area` = round(people_shared),
          `Critical sites` = sites)], "Area id", tryCatch(area_owners_d(), error = function(e) NULL))
  })
  output$download_exp_areas <- downloadHandler(
    filename = function() sprintf("warning_area_exposure_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content  = function(file) data.table::fwrite(exp_areas(), file, bom = TRUE))

  # ---- Constituency exposure ------------------------------------------------------------------------------
  const_exp_started <- reactive(identical(input$main_tabs, "Constituency exposure"))
  const_exp_all <- reactive({ req(const_exp_started()); safe_fetch(fetch_constituency_exposure) })

  # The situation table (MP, in force counts, the forecast) and the potential areas, joined onto the exposure rows so the table can flag them.
  const_pot_counts <- reactive({
    sit <- tryCatch(situation_latest_clean(), error = function(e) NULL)
    sid <- if (is.null(sit) || nrow(sit) == 0L) NA else suppressWarnings(as.integer(sit$fgs_statement_id[1L]))
    if (is.na(sid)) return(NULL)
    tryCatch(as.data.table(fetch_potential_areas(sid, as.integer(input$const_pot_rank %||% 2L))), error = function(e) NULL)
  })

  # Whether the counts in force, and those under the forecast, were read at all. When not, the page says so and the filter hides nothing.
  const_exp_known <- reactive(list(in_force = !is.null(situation_rv()), potential = !is.null(const_pot_counts())))

  const_exp_full <- reactive({
    x <- const_exp_all(); req(x, input$const_exp_cover)
    x <- as.data.table(x)
    sit <- tryCatch(as.data.table(situation_latest_clean()), error = function(e) NULL)
    if (!is.null(sit) && nrow(sit) > 0L) {
      x <- merge(x, sit[, .(constituency_code = constituency_id, severe_n = severe_warnings, warning_n = warnings, alert_n = alerts)], by = "constituency_code", all.x = TRUE, sort = FALSE)
    } else x[, `:=`(severe_n = NA_integer_, warning_n = NA_integer_, alert_n = NA_integer_)]
    pc <- const_pot_counts()
    if (!is.null(pc) && nrow(pc) > 0L) {
      x <- merge(x, pc[, .(constituency_code = constituency_id, pot_warning = warning_areas, pot_alert = alert_areas)], by = "constituency_code", all.x = TRUE, sort = FALSE)
    } else x[, `:=`(pot_warning = NA_integer_, pot_alert = NA_integer_)]
    for (cn in c("severe_n", "warning_n", "alert_n", "pot_warning", "pot_alert")) set(x, which(is.na(x[[cn]])), cn, 0L)
    x[, gap := if (input$const_exp_cover == "warning") people_high_medium_not_in_warning_area else people_high_medium_not_in_alert_area]
    x[, flagged := (severe_n + warning_n + alert_n + pot_warning + pot_alert) > 0L]
    if (isTRUE(input$const_flagged) && all(unlist(const_exp_known()))) x <- x[flagged == TRUE]
    x[order(-(severe_n + warning_n + alert_n > 0L), -gap)]
  })

  const_exp_data <- reactive({
    x <- const_exp_full(); kn <- const_exp_known()
    inforce_txt <- function(s, w, a) { p <- c(if (s > 0L) sprintf("%d severe", s), if (w > 0L) sprintf("%d warning%s", w, if (w == 1L) "" else "s"), if (a > 0L) sprintf("%d alert%s", a, if (a == 1L) "" else "s")); paste(p, collapse = ", ") }
    pot_txt <- function(w, a) { p <- c(if (w > 0L) sprintf("%d warning area%s", w, if (w == 1L) "" else "s"), if (a > 0L) sprintf("%d alert area%s", a, if (a == 1L) "" else "s")); paste(p, collapse = ", ") }
    x[, .(Constituency = fifelse(is.na(constituency_name), constituency_code, constituency_name), Code = constituency_code,
          `In force now` = if (kn$in_force) mapply(inforce_txt, severe_n, warning_n, alert_n) else rep("Not available", .N),
          `Potential (latest forecast)` = if (kn$potential) mapply(pot_txt, pot_warning, pot_alert) else rep("Not available", .N),
          People = round(people), `At risk (High or Medium)` = round(people_rs_high_medium),
          `Share at risk` = sprintf("%.1f%%", 100 * people_rs_high_medium / pmax(people, 1)),
          `Not in a warning or alert area` = round(gap), `Share of at risk not covered` = sprintf("%.0f%%", 100 * gap / pmax(people_rs_high_medium, 1)))]
  })

  output$const_exp_note <- renderUI({
    loaded <- if (const_exp_started()) const_exp_all() else NULL
    if ("constituency_flood_exposure" %in% names(data_gaps())) return(tags$p(class = "text-muted", gap_text("constituency_flood_exposure", "Constituency exposure")))
    if (const_exp_started() && is.null(loaded)) return(tags$p(class = "text-muted", "Constituency exposure could not be loaded."))
    if (!is.null(loaded) && any(is.na(loaded$constituency_name)))
      return(tags$p(class = "text-muted", sprintf("%d constituency codes did not match the app's constituencies and are shown by code.", sum(is.na(loaded$constituency_name)))))
    NULL
  })

  output$const_exp_table <- DT::renderDataTable({
    x <- const_exp_data()
    nm <- "Not in a warning or alert area"
    setnames(x, nm, if (input$const_exp_cover == "warning") "At risk, in no warning area" else "At risk, in no alert area")
    gapcol <- if (input$const_exp_cover == "warning") "At risk, in no warning area" else "At risk, in no alert area"
    DT::datatable(x, rownames = FALSE, selection = "single",
                  options = list(pageLength = 15, scrollX = TRUE, dom = "ftip", order = list(),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ constituencies"))) |>
      DT::formatRound(c("People", "At risk (High or Medium)", gapcol), digits = 0, mark = ",") |>
      DT::formatStyle("In force now", fontWeight = "600", color = DT::styleEqual("Not available", "#505A5F", default = APP_SEVERE_HEX)) |>
      DT::formatStyle("Potential (latest forecast)", color = APP_WARNING_HEX)
  })

  # One constituency's detail: what is in force, what is potential, the figures. Its brief is the same content as a PDF.
  const_selected <- reactive({
    row <- input$const_exp_table_rows_selected
    if (is.null(row)) return(NULL)
    x <- const_exp_full()
    if (row > nrow(x)) NULL else x[row]
  })

  const_flags <- reactive({
    c <- const_selected(); req(c)
    sit <- tryCatch(as.data.table(situation_latest_clean()), error = function(e) NULL)
    sid <- if (is.null(sit) || nrow(sit) == 0L) NA else suppressWarnings(as.integer(sit$fgs_statement_id[1L]))
    pot <- if (is.na(sid)) NULL else tryCatch(fetch_potential_area_list(sid, as.integer(input$const_pot_rank %||% 2L)), error = function(e) NULL)
    links <- tryCatch(fetch_area_constituency_links(), error = function(e) NULL)
    f <- inforce_rv()
    list(flags = constituency_flags(f, pot, links, c$constituency_code), sit = if (is.null(sit)) NULL else as.data.frame(sit[constituency_id == c$constituency_code]),
         statement = if (is.null(sit) || nrow(sit) == 0L) NA_character_ else sprintf("statement %s issued %s", sit$fgs_statement_id[1L], substr(sit$fgs_issued_at[1L], 1L, 16)))
  })

  # One sentence when rapid flood guidance is in force over the selected constituency, else NULL.
  const_rfg_text <- reactive({
    c <- const_selected(); req(c)
    cur <- rfg_current(rfg_updates_all()); if (is.null(cur)) return(NULL)
    cons <- tryCatch(as.data.table(fetch_rfg_constituencies(cur$update_key)), error = function(e) NULL)
    rfg_flag_text(rfg_constituency_flag(cons, c$constituency_code, c$people), "constituency")
  })

  output$const_detail <- renderUI({
    c <- const_selected()
    if (is.null(c)) return(tags$p(class = "text-muted", "Select a constituency in the table for its detail."))
    fl <- const_flags(); n <- function(v) formatC(round(as.numeric(v)), format = "d", big.mark = ",")
    inf <- fl$flags$in_force; pot <- fl$flags$potential
    tags$div(
      tags$div(class = "page-title-row", tags$h3(if (is.na(c$constituency_name)) c$constituency_code else c$constituency_name),
               watch_star("constituency", c$constituency_code, if (is.na(c$constituency_name)) c$constituency_code else c$constituency_name)),
      if (!is.null(fl$sit) && nrow(fl$sit) == 1L && !is.na(fl$sit$mp_name)) tags$p(class = "app-caption", sprintf("MP: %s%s.", fl$sit$mp_name, if (!is.na(fl$sit$mp_party)) paste0(" (", fl$sit$mp_party, ")") else "")),
      tags$ul(
        tags$li(sprintf("%s people; %s (%.0f%%) are in a High or Medium band for rivers and the sea, and %s of those are in no flood warning area.", n(c$people), n(c$people_rs_high_medium),
                        100 * c$people_rs_high_medium / max(c$people, 1), n(c$people_high_medium_not_in_warning_area))),
        tags$li(if (!fl$flags$in_force_known) INFORCE_UNKNOWN else if (nrow(inf) == 0L) "Nothing is in force now." else tags$span(tags$strong("In force now: "), paste(sprintf("%s (%s)", inf$area, inf$level), collapse = "; "), ".")),
        if (!is.null(const_rfg_text())) tags$li(tags$strong(const_rfg_text())),
        tags$li(if (!fl$flags$potential_known) "The target areas under the forecast could not be read." else if (nrow(pot) == 0L) sprintf("No other area lies under a forecast risk polygon of %s or above.", RANK_LABELS[as.integer(input$const_pot_rank %||% 2L) + 1L])
                else tags$span(tags$strong("Potential, under the latest forecast: "), paste(sprintf("%s (%s, from day %d)", pot$area, tolower(pot$risk), pot$first_day), collapse = "; "), ".")),
        tags$li(if (is.na(c$sites)) "Critical sites are not available yet (pipeline notebook 35)." else sprintf("%s critical sites: %s health, %s education, %s emergency, %s utilities; %s in a High or Medium band.",
                                                                                                         n(c$sites), n(c$sites_health), n(c$sites_education), n(c$sites_emergency), n(c$sites_utilities), n(c$sites_rs_high_medium)))))
  })

  output$download_const_brief <- downloadHandler(
    filename = function() sprintf("constituency_brief_%s_%s.pdf", gsub("[^A-Za-z0-9]", "", const_selected()$constituency_code %||% "none"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      c <- as.data.frame(const_selected()); fl <- const_flags()
      sites <- tryCatch(fetch_constituency_sites(c$constituency_code), error = function(e) NULL)
      ep <- tryCatch(fetch_warning_episodes(c$constituency_code), error = function(e) NULL)
      hist <- if (is.null(ep)) NULL else area_issue_summary(ep)
      constituency_brief_pdf(file, constituency_brief_content(c, fl$sit, sites, fl$flags, hist, fl$statement, RANK_LABELS[as.integer(input$const_pot_rank %||% 2L) + 1L],
                                                              inforce_read_at = feeds_failed()$inforce$read_at))
    }, contentType = "application/pdf")
  output$download_const_exp <- downloadHandler(
    filename = function() sprintf("constituency_exposure_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content  = function(file) data.table::fwrite(const_exp_data(), file, bom = TRUE))

  output$download_areas <- downloadHandler(
    filename = function() sprintf("warning_areas_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- areas_table_data()
      if (nrow(x) == 0L) { data.table::fwrite(data.table(), file); return(invisible()) }
      data.table::fwrite(add_ea_area(x[, .(Kind = kind, `Area id` = area_id, Area = area_name, County = county, Source = area_source, People = round(people),
                               `Aged 65+` = round(over65), `In most deprived 20%` = round(people_imd_1_2), Households = round(households),
                               `People High` = round(people_rs_high), `People Medium` = round(people_rs_medium), `People Low` = round(people_rs_low), `People Very Low` = round(people_rs_very_low),
                               `Households at High or Medium` = round(households_rs_high_medium), `Critical sites` = sites)], "Area id", tryCatch(area_owners_d(), error = function(e) NULL)), file, bom = TRUE)
    }
  )

  output$download_exp_bands <- downloadHandler(
    filename = function() sprintf("warning_areas_by_flood_band_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      x <- safe_fetch(fetch_area_exposure)
      if (is.null(x) || nrow(x) == 0L) { data.table::fwrite(data.table(), file); return(invisible()) }
      x <- as.data.table(x)
      out <- rbindlist(lapply(seq_len(nrow(FLOOD_BANDS)), function(i) {
        cc <- FLOOD_BANDS$col[i]
        x[, .(Kind = kind, `Area id` = area_id, Area = area_name, Band = FLOOD_BANDS$band[i], People = round(get(paste0("people_", cc))), Households = round(get(paste0("households_", cc))))]
      }))
      data.table::fwrite(add_ea_area(out[order(Kind, `Area id`)], "Area id", tryCatch(area_owners_d(), error = function(e) NULL)), file, bom = TRUE)
    })

  output$cov_list_note <- renderUI({
    x <- cov_list()
    if (!is.null(x) && nrow(x) >= COV_LIST_LIMIT) {
      tags$p(class = "text-muted", sprintf("Showing the newest %s warnings. Narrow the period or the kind to see the rest. The shares above use every warning.", format(COV_LIST_LIMIT, big.mark = ",")))
    } else NULL
  })

  output$cov_table <- DT::renderDataTable({
    tbl <- cov_table_data()
    shown <- c("Area", "Code", "Type", "Issued", "Highest level", "FGS coverage", "Earliest statement", "Highest FGS risk", "Flood sources")
    if (nrow(tbl) == 0L) {
      return(DT::datatable(data.frame(Note = "No alerts or warnings were issued in this period."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    }
    hidden <- match(c("cat", "start_raw", "end_raw", "stale"), names(tbl)) - 1L
    DT::datatable(tbl, rownames = FALSE, selection = "single",
                  options = list(pageLength = 15, scrollX = TRUE, dom = "ftip", order = list(),
                                 columnDefs = list(list(visible = FALSE, targets = hidden)),
                                 language = list(info = "Showing _START_ to _END_ of _TOTAL_ warnings"))) |>
      DT::formatStyle("FGS coverage", valueColumns = "cat",
                      backgroundColor = DT::styleEqual(COVERAGE_CATEGORIES, c(APP_PALETTE$ice, APP_PALETTE$tint, "#FFFFFF", "#FFFFFF")),
                      fontWeight = DT::styleEqual(COVERAGE_CATEGORIES, c("600", "400", "400", "400")),
                      color = DT::styleEqual(COVERAGE_CATEGORIES, c(APP_PALETTE$navy, APP_PALETTE$ink, APP_PALETTE$ink, APP_PALETTE$magenta)))
  })

  cov_selected <- reactive({
    row <- input$cov_table_rows_selected
    if (is.null(row)) return(NULL)
    tbl <- cov_table_data()
    if (row > nrow(tbl)) NULL else tbl[row]
  })

  # The statements behind the selected warning: every one that put a polygon over its area for a date it was in force.
  cov_detail_data <- reactive({
    w <- cov_selected()
    req(w)
    start <- as.Date(substr(w$start_raw, 1L, 10L))
    end <- if (is.na(w$end_raw) || !nzchar(w$end_raw)) (if (isTRUE(w$stale)) start else Sys.Date()) else as.Date(substr(w$end_raw, 1L, 10L))
    end <- min(max(end, start), start + 59L)
    d <- safe_fetch(fetch_coverage_detail, w$Code, start, end)
    if (is.null(d)) return(NULL)
    d <- as.data.table(d)
    if (nrow(d) == 0L) return(d)
    d[, `:=`(day = as.Date(substr(issued_at, 1L, 10L)))]
    issued_day <- as.Date(substr(w$start_raw, 1L, 10L))
    d[, .(`Statement issued` = format(as.POSIXct(issued_at, tz = "UTC", tryFormats = c("%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M:%S", "%Y-%m-%d")), "%d %b %Y %H:%M"),
          `Compared with the warning` = fifelse(day < issued_day, "Before", fifelse(day == issued_day, "Same day", "After")),
          Timing = relative_timing(issued_at, w$start_raw),
          `For forecast date` = format(as.Date(substr(forecast_date, 1L, 10L)), "%a %d %b"),
          Covers = fifelse(as.Date(substr(forecast_date, 1L, 10L)) == issued_day, "The issue day", "A later day"),
          Source = tools::toTitleCase(gsub("_", " ", source)), Risk = risk_level,
          Impact = impact_label, Likelihood = likelihood_label,
          Overlap = fifelse(is.na(intersection_pct), "linked", sprintf("%.0f%%", 100 * as.numeric(intersection_pct))),
          Link = fifelse(is.na(link_type) | link_type == "intersects", "overlaps the area", "through the parent alert area"))]
  })

  output$cov_detail_title <- renderUI({
    w <- cov_selected()
    if (is.null(w)) return(tags$p(class = "text-muted", "Select a warning to see the FGS statements that covered its area."))
    tags$h6(sprintf("%s (%s), %s: %s", w$Area, w$Code, w$Issued, w$`FGS coverage`))
  })

  output$cov_detail <- DT::renderDataTable({
    req(cov_selected())
    d <- cov_detail_data()
    if (is.null(d)) return(DT::datatable(data.frame(Note = "The statements could not be loaded."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    if (nrow(d) == 0L) return(DT::datatable(data.frame(Note = "No FGS polygon covered this area on any date the warning was in force."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    DT::datatable(d, rownames = FALSE, selection = "none", options = list(pageLength = 10, scrollX = TRUE, dom = "tip", order = list()))
  })

  output$download_coverage <- downloadHandler(
    filename = function() sprintf("warnings_vs_fgs_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content  = function(file) {
      tbl <- cov_table_data()
      data.table::fwrite(if (nrow(tbl)) tbl[, c("Area", "Code", "Type", "Issued", "Highest level", "FGS coverage", "Earliest statement", "Highest FGS risk", "Flood sources")] else tbl, file)
    }
  )

  # ---------------------------------------------------------------------------
  # Hydrometrics tab (port of explore/Explore_live_readings).
  #
  # The measure register loads the first time the tab is opened, not at start-up.
  # The four drop-downs narrow each other; readings are fetched only for the
  # chosen measures and days, and only when those change or Refresh is pressed.
  # ---------------------------------------------------------------------------

  rt_reg <- reactiveVal(NULL)
  rt_started <- reactiveVal(FALSE)
  rt_or_all <- function(x) if (is.null(x) || length(x) == 0L || !nzchar(x[1L])) RT_ALL else x[1L]

  # What was last pushed to the FFFS box. A server-side selectize clears its options when it is updated, which sends the
  # observer below a blank and then the value back; pushing only when something changed, and debouncing the box, stops that
  # echo being read as the user changing the choice (which flickered the box and never settled).
  rt_state <- new.env()
  rt_state$fffs_choices <- NULL; rt_state$fffs_selected <- NULL; rt_state$syncs <- 0L
  rt_fffs_in <- debounce(reactive(input$rt_fffs), 400)

  rt_sync <- function(reg, area, river, param, stn, fffs = RT_ALL) {
    rt_state$syncs <- rt_state$syncs + 1L
    o <- rt_options(reg, area, river, param, fffs)
    keep <- function(v, choices) if (v %in% choices) v else RT_ALL
    area  <- keep(area, o$areas);  river <- keep(river, o$rivers)
    param <- keep(param, o$parameters); stn <- keep(stn, o$stations); fffs <- keep(fffs, o$fffs)
    updateSelectInput(session, "rt_area",    choices = o$areas,      selected = area)
    updateSelectInput(session, "rt_river",   choices = o$rivers,     selected = river)
    updateSelectInput(session, "rt_param",   choices = o$parameters, selected = param)
    updateSelectInput(session, "rt_station", choices = o$stations,   selected = stn)
    if (!identical(o$fffs, rt_state$fffs_choices) || !identical(fffs, rt_state$fffs_selected)) {
      rt_state$fffs_choices <- o$fffs; rt_state$fffs_selected <- fffs
      updateSelectizeInput(session, "rt_fffs", choices = o$fffs, selected = fffs, server = TRUE)
    }
    rows <- rt_filter_register(reg, area, river, param, stn, fffs)
    rows <- rows[order(tolower(measure_label))][seq_len(min(.N, 500L))]
    # A single station or FFFS ID: preselect up to four of its measures so the chart appears at once.
    pick <- if (!identical(stn, RT_ALL) || !identical(fffs, RT_ALL)) head(rows$measure_uri, 4L) else character()
    updateSelectizeInput(session, "rt_measures", choices = stats::setNames(rows$measure_uri, rows$measure_label),
                         selected = pick, server = TRUE)
  }

  observeEvent(input$main_tabs, {
    if (!identical(input$main_tabs, "Hydrometrics") || rt_started()) return()
    rt_started(TRUE)
    r <- safe_fetch(fetch_rt_register)
    if (is.null(r)) return()
    reg <- rt_prepare_register(r)
    rt_reg(reg)
    rt_sync(reg, RT_ALL, RT_ALL, RT_ALL, RT_ALL, RT_ALL)
  })

  observeEvent(list(input$rt_area, input$rt_river, input$rt_param, input$rt_station, rt_fffs_in()), {
    reg <- rt_reg()
    req(reg)
    rt_sync(reg, rt_or_all(input$rt_area), rt_or_all(input$rt_river), rt_or_all(input$rt_param), rt_or_all(input$rt_station),
            rt_or_all(rt_fffs_in()))
  }, ignoreInit = TRUE)

  rt_data <- eventReactive(list(input$rt_measures, input$rt_days, input$rt_refresh, rt_reg()), {
    reg <- rt_reg()
    if (is.null(reg)) return(list(message = if (has_gap("ea_rt_measure_register")) gap_text("ea_rt_measure_register", "Hydrometrics")
                                            else if (rt_started()) "The measure register could not be loaded." else "Loading the measure register."))
    uris <- input$rt_measures
    if (length(uris) == 0L) return(list(message = "Choose one or more measures. Pick a station to start, or narrow by river or area."))
    if (length(uris) > RT_MAX_MEASURES) return(list(message = sprintf("%d measures chosen. Pick %d or fewer so the chart stays readable.", length(uris), RT_MAX_MEASURES)))
    days <- as.integer(input$rt_days)
    if (is.na(days)) days <- 3L
    now <- as.POSIXct(Sys.time(), tz = "UTC")
    if (days == 0L) {                                           # all available: from the earliest reading held
      first <- safe_fetch(fetch_rt_span, uris)
      days <- if (is.null(first)) 30L else max(1L, as.integer(ceiling(as.numeric(difftime(now, first, units = "days")))))
    }
    sum_uris <- reg[measure_uri %in% uris & parameter %in% "rainfall"]$measure_uri
    readings <- safe_fetch(fetch_rt_readings, uris, days, sum_uris)
    if (is.null(readings)) {
      return(list(message = if (has_gap("ea_rt_readings_all")) gap_text("ea_rt_readings_all", "Readings")
                            else "Could not read the readings. Has notebook 23 run? It creates ea_rt_readings_all once the archive exists."))
    }
    if (nrow(readings) == 0L) return(list(message = "No readings for these measures in that window."))
    boundary <- safe_fetch(fetch_rt_boundary)
    list(readings = readings, chosen = reg[measure_uri %in% uris], days = days, boundary = boundary, now = now)
  }, ignoreNULL = FALSE)

  # The flood warning thresholds for the measures on the chart, read only while the tick is on. They live in the restricted schema, so
  # a failure (no access, job 28 not run) is explained under the chart rather than raised.
  rt_thr <- reactive({
    if (!isTRUE(input$rt_thresholds)) return(NULL)
    d <- rt_data(); uris <- unique(d$readings$measure_uri)
    if (length(uris) == 0L) return(NULL)
    tryCatch(list(ok = TRUE, thr = fetch_fw_thresholds(uris)), error = function(e) {
      message("[", format(Sys.time(), "%H:%M:%S"), "] fetch_fw_thresholds failed: ", substr(conditionMessage(e), 1L, 160L))
      list(ok = FALSE, thr = NULL)
    })
  })

  output$rt_thr_note <- renderUI({
    t <- rt_thr()
    if (is.null(t)) return(NULL)
    if (!t$ok) return(tags$p(class = "text-muted",
      "Thresholds are not available. They are held in the restricted schema, so the app may not have access, or notebook 28 has not run."))
    shown <- t$thr
    if (isTRUE(input$rt_thr_res_only)) shown <- shown[toupper(trimws(rt_text(type))) == "RES"]
    uris_on <- unique(rt_data()$readings$measure_uri)
    if (nrow(t$thr) == 0L) return(tags$p(class = "app-caption", "No flood warning thresholds are linked to these measures."))
    if (nrow(shown) == 0L) return(tags$p(class = "app-caption", "No RES thresholds are linked to these measures. Untick \"Only the RES thresholds\" to see the others."))
    tags$p(class = "app-caption", sprintf("Red dashed lines: %d %sthreshold%s on %d of %d measure%s. Each line is named from the thresholds file's label prefix and target area, for example RES FW 065FWF3007; hover for the value. A star means the value was moved to this gauge's datum.",
                                          nrow(shown), if (isTRUE(input$rt_thr_res_only)) "RES " else "flood warning ", if (nrow(shown) == 1L) "" else "s",
                                          length(unique(shown$measure_uri)), length(uris_on), if (length(uris_on) == 1L) "" else "s"))
  })

  # ---------------------------------------------------------------------------
  # Rain gauges tab.
  #
  # Loaded when the tab is first opened and again on Refresh: one query returns every rainfall measure with its
  # position, newest reading and 1, 12 and 24 hour totals. rain_prepare() keeps one measure per gauge. The map skeleton
  # is drawn once and the circle markers are redrawn through a proxy when a filter changes.
  # ---------------------------------------------------------------------------

  rain_raw     <- reactiveVal(NULL)
  rain_started <- reactiveVal(FALSE)

  # The limit for one reading, from the box: a number from 1 to 1000, else the default.
  rain_cap <- reactive({
    v <- suppressWarnings(as.numeric(input$rain_max_reading)[1L])
    if (is.na(v) || !is.finite(v)) RAIN_MAX_READING else min(max(v, 1), 1000)
  })

  rain_load <- function() {
    cap <- isolate(rain_cap())
    d <- safe_fetch(fetch_rain_gauges, cap)
    if (is.null(d)) { rain_raw(NULL); return(invisible(NULL)) }
    r <- rain_prepare(d, max_mm = cap)
    rain_raw(r)
    updateSelectInput(session, "rain_area", choices = rt_values(r, "ea_area_name"), selected = RT_ALL)
    rp <- r[r$placed]                                          # only a gauge with a position can be flown to
    labels <- paste0(rp$station, ifelse(nzchar(rt_text(rp$fffs_id)), paste0(" \u00b7 FFFS ", rt_text(rp$fffs_id)), ""),
                     " \u00b7 ", rt_text(rp$station_reference))
    ord <- order(tolower(labels))
    updateSelectizeInput(session, "rain_find", choices = stats::setNames(rp$key[ord], labels[ord]), selected = character(), server = TRUE)
    rain_choices(stats::setNames(rp$key[ord], labels[ord]))
    rain_state$pushed <- character()
    updateSelectizeInput(session, "rain_charted", choices = rain_choices(), selected = character(), server = TRUE)
    rain_picks(character())
    invisible(r)
  }

  observeEvent(input$main_tabs, {
    if (!identical(input$main_tabs, "Rain gauges") || rain_started()) return()
    rain_started(TRUE)
    rain_load()
  })
  observeEvent(input$rain_refresh, { if (rain_started()) rain_load() }, ignoreInit = TRUE)
  # Changing the limit re-reads the totals, once the box has settled for a moment.
  rain_cap_settled <- debounce(rain_cap, 900)
  observeEvent(rain_cap_settled(), { if (rain_started()) rain_load() }, ignoreInit = TRUE)

  rain_metric <- reactive({ m <- input$rain_metric; if (is.null(m) || !(m %in% RAIN_METRICS)) "mm_24h" else m })

  rain_view <- reactive({
    r <- rain_raw()
    if (is.null(r) || nrow(r) == 0L) return(NULL)
    rain_filter(r, rt_or_all(input$rain_area), isTRUE(input$rain_hide_stale), isTRUE(input$rain_hide_suspect), rain_metric())
  })

  output$rain_message <- renderUI({
    if (!is.null(rain_raw())) return(NULL)
    gap <- intersect(c("ea_rt_latest", "ea_rt_readings_all", "ea_rt_measure_register"), names(data_gaps()))
    tags$p(class = "text-muted",
           if (length(gap)) gap_text(gap[1L], "Rain gauges")
           else if (rain_started()) "The rain gauge readings could not be loaded." else "Loading the rain gauges.")
  })

  output$rain_summary <- renderUI({
    r <- rain_view()
    if (is.null(r)) return(NULL)
    m <- rain_metric(); s <- rain_summary(r, m)
    window <- tolower(names(RAIN_METRICS)[RAIN_METRICS == m])
    tags$p(class = "text-muted mb-1",
           sprintf("%s gauges shown%s. %s reported in the last %d hours and %s of those had rain in the %s.%s%s%s%s",
                   format(s$n, big.mark = ","),
                   sprintf(" (%s without an FFFS ID)", format(sum(!nzchar(rt_text(r$fffs_id))), big.mark = ",")),
                   format(s$recent, big.mark = ","), RAIN_STALE_HOURS, format(s$wet, big.mark = ","), window,
                   if (is.null(s$wettest)) "" else sprintf(" Wettest: %s, %s.", s$wettest$name, rain_mm(s$wettest$mm)),
                   if (s$suspect > 0L) sprintf(" %s suspect (dashed outline, not counted as wet).", format(s$suspect, big.mark = ",")) else "",
                   if (is.null(s$newest)) "" else sprintf(" Newest reading %s UTC.", format(s$newest, "%a %d %b %H:%M", tz = "UTC")),
                   { u <- sum(!rain_raw()$placed); if (u > 0L) sprintf(" %s more rain gauge%s no position in the register and cannot be mapped.", format(u, big.mark = ","), if (u == 1L) " has" else "s have") else "" }))
  })

  output$rain_map <- leaflet::renderLeaflet({
    m <- leaflet::leaflet()
    m <- leaflet::addProviderTiles(m, leaflet::providers$Esri.WorldGrayCanvas, group = "Light")
    m <- leaflet::addProviderTiles(m, leaflet::providers$OpenStreetMap,    group = "Street")
    m <- leaflet::addLayersControl(m, baseGroups = c("Light", "Street"),
                                   options = leaflet::layersControlOptions(collapsed = TRUE), position = "topright")
    leaflet::setView(m, lng = -2.0, lat = 53.0, zoom = 6)
  })

  observe({
    d <- rain_view()
    m <- rain_metric()
    proxy <- leaflet::leafletProxy("rain_map")
    proxy <- leaflet::clearGroup(proxy, "rain")
    proxy <- leaflet::removeControl(proxy, "rain_legend")
    if (is.null(d) || nrow(d) == 0L) return()
    band <- rain_band(d[[m]], m)
    radius <- ifelse(d$stale | is.na(band), 4, 4 + 1.3 * (band - 1))
    sus <- rain_suspect(d, m)
    proxy <- leaflet::addCircleMarkers(
      proxy, lng = d$long, lat = d$lat, group = "rain", layerId = d$key, radius = radius,
      color = ifelse(sus, "#BE0553", "#243B53"), weight = ifelse(sus, 3, 1), dashArray = ifelse(sus, "3,3", ""),
      opacity = 0.9, fillColor = rain_fill(d, m), fillOpacity = 0.85,
      popup = rain_popup(d), label = paste0(d$station, ": ", rain_mm(d[[m]])))
    leaflet::addLegend(proxy, position = "bottomright", layerId = "rain_legend", opacity = 0.9,
                       colors = c(RAIN_COLOURS, RAIN_STALE_COLOUR),
                       labels = c(rain_band_labels(m), sprintf("No reading for %d hours", RAIN_STALE_HOURS)),
                       title = names(RAIN_METRICS)[RAIN_METRICS == m])
  })

  # The gauges charted beside the map, in the order they were added: those clicked, found or chosen in the box.
  # At most RAIN_MAX_CHARTED; adding one more drops the oldest. rain_add_pick() holds the rule.
  rain_picks <- reactiveVal(character())
  rain_choices <- reactiveVal(character())          # the labelled keys the box offers; a server-side box needs them to set a selection
  rain_state <- new.env(); rain_state$pushed <- character()   # what the box holds, so its echo is not read as the user removing gauges
  rain_charted_in <- debounce(reactive(input$rain_charted), 400)
  rain_set_picks <- function(keys) {
    keys <- as.character(keys)
    if (!identical(keys, rain_picks())) rain_picks(keys)
    if (!identical(keys, rain_state$pushed)) {
      rain_state$pushed <- keys
      updateSelectizeInput(session, "rain_charted", choices = isolate(rain_choices()), selected = keys, server = TRUE)
    }
  }
  rain_valid_keys <- function() { r <- rain_raw(); if (is.null(r)) character() else r$key[r$placed] }

  observeEvent(input$rain_map_marker_click, {
    id <- input$rain_map_marker_click$id
    if (is.null(id)) return()
    rain_set_picks(rain_add_pick(rain_picks(), as.character(id), rain_valid_keys()))
  })
  # Removing a gauge from the box un-charts it. An unknown key is dropped.
  observeEvent(rain_charted_in(), {
    keys <- rain_charted_in()
    keys <- if (is.null(keys)) character() else keys[keys %in% rain_valid_keys()]
    if (identical(keys, rain_state$pushed)) return()                    # the box repeating what was pushed to it
    keys <- head(keys, RAIN_MAX_CHARTED)
    rain_state$pushed <- keys
    if (!identical(keys, rain_picks())) rain_picks(keys)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(input$rain_clear, rain_set_picks(character()), ignoreInit = TRUE)

  # One query for the charted gauges' last 24 hours, when the set changes or Refresh is pressed; the bar width is applied
  # afterwards, so switching between 15 minutes and an hour does not query again.
  rain_readings <- reactive({
    input$rain_refresh
    picks <- rain_picks(); r <- rain_raw()
    if (length(picks) == 0L || is.null(r)) return(NULL)
    rows <- r[match(picks, r$key)]
    rows <- rows[!is.na(rows$key)]
    if (nrow(rows) == 0L) return(NULL)
    list(rows = rows, readings = safe_fetch(fetch_rt_readings, rows$measure_uri, 1L), now = as.POSIXct(Sys.time(), tz = "UTC"))
  })

  rain_chart_data <- reactive({
    x <- rain_readings()
    if (is.null(x)) return(NULL)
    step <- suppressWarnings(as.integer(input$rain_bars)[1L]); if (is.na(step) || !(step %in% c(900L, 3600L))) step <- 3600L
    cap <- rain_cap()
    bars <- lapply(x$rows$measure_uri, function(u) rain_bars(if (is.null(x$readings)) NULL else x$readings[measure_uri == u], step, cap))
    mode <- if (identical(input$rain_mode, "cumulative")) "cumulative" else "bars"
    bars_t <- lapply(bars, `[[`, "bars")
    cum <- lapply(bars_t, function(b) rain_cumulative(b, step, x$now - 86400, x$now))
    c(x, list(step = step, mode = mode, bars = bars_t, cum = cum, ignored = vapply(bars, function(b) as.integer(b$ignored), integer(1L))))
  })

  output$rain_chart_head <- renderUI({
    x <- rain_chart_data()
    if (is.null(x)) return(tags$p(class = "text-muted mb-0", "Click gauges on the map to chart their past 24 hours. Up to ", RAIN_MAX_CHARTED, " at once."))
    if (is.null(x$readings)) return(tags$p(class = "text-muted mb-0", "The readings could not be loaded."))
    unit <- if (x$step == 3600L) "hour" else "15 minutes"
    tags$ul(class = "list-unstyled small mb-1",
      lapply(seq_len(nrow(x$rows)), function(i) {
        b <- x$bars[[i]]
        tags$li(tags$span(style = sprintf("display:inline-block;width:10px;height:10px;border-radius:2px;margin-right:6px;background:%s;", rain_series_colour(i))),
                tags$strong(x$rows$station[i]),
                if (nrow(b) == 0L) ": no readings in the past 24 hours."
                else if (x$mode == "cumulative") {
                  cu <- x$cum[[i]]; nm <- sum(cu$missing)
                  sprintf(": %s in 24 hours%s.%s", rain_mm(max(cu$cum)),
                          if (nm > 0L) sprintf(" at least, with no reading in %d of %d %s", nm, nrow(cu), if (x$step == 3600L) "hours" else "quarter-hours") else "",
                          if (x$ignored[i] > 0L) sprintf(" %d impossible reading%s ignored.", x$ignored[i], if (x$ignored[i] == 1L) "" else "s") else "")
                } else sprintf(": %s in 24 hours, most in one %s %s.%s", rain_mm(sum(b$mm)), unit, rain_mm(max(b$mm)),
                             if (x$ignored[i] > 0L) sprintf(" %d impossible reading%s ignored.", x$ignored[i], if (x$ignored[i] == 1L) "" else "s") else ""))
      }))
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$rain_plot <- plotly::renderPlotly({
      x <- rain_chart_data()
      req(x, !is.null(x$readings))
      start <- x$now - 86400
      fmt <- function(v) format(v, "%Y-%m-%d %H:%M:%S", tz = "UTC")
      cumulative <- identical(x$mode, "cumulative")
      top <- if (cumulative) max(1, ceiling(max(vapply(x$cum, function(cu) max(cu$cum), numeric(1L))) * 1.1))
             else max(1, ceiling(max(vapply(x$bars, function(b) if (nrow(b)) max(b$mm) else 0, numeric(1L))) * 1.15))   # one scale for every gauge
      panels <- lapply(seq_len(nrow(x$rows)), function(i) {
        b <- x$bars[[i]]; cu <- x$cum[[i]]
        p <- plotly::plot_ly()
        if (cumulative && nrow(b) > 0L) {
          # A step line: the total rises in the interval that had rain and holds otherwise. A cross marks each interval with no
          # reading, where the line is a minimum rather than a measurement.
          p <- plotly::add_trace(p, type = "scatter", mode = "lines", x = fmt(cu$t + x$step), y = cu$cum, line = list(shape = "hv", color = rain_series_colour(i), width = 2),
                                 name = x$rows$station[i], hovertemplate = paste0("%{x|%a %d %b %H:%M} UTC<br>%{y:.1f} mm so far<extra>", x$rows$station[i], "</extra>"))
          mi <- cu[missing == TRUE]
          if (nrow(mi) > 0L) p <- plotly::add_trace(p, type = "scatter", mode = "markers", x = fmt(mi$t + x$step / 2), y = mi$cum,
                                                    marker = list(symbol = "x", size = 7, color = APP_PALETTE$ink_muted), name = "No reading", showlegend = i == 1L,
                                                    hovertemplate = "%{x|%a %d %b %H:%M} UTC<br>no reading in this interval<extra></extra>")
        } else if (nrow(b) > 0L) {
          p <- plotly::add_trace(p, type = "bar", x = fmt(b$t), y = b$mm, width = x$step * 1000, offset = 0, name = x$rows$station[i],
                                 marker = list(color = rain_series_colour(i)),
                                 hovertemplate = paste0("%{x|%a %d %b %H:%M} UTC<br>%{y:.1f} mm<extra>", x$rows$station[i], "</extra>"))
        }
        plotly::layout(p, yaxis = app_plot_axis("mm", grid = TRUE, range = c(0, top), tickformat = ".1~f", nticks = 4))
      })
      fig <- plotly::subplot(panels, nrows = length(panels), shareX = TRUE, titleY = TRUE, margin = 0.05)
      app_plot_style(fig, height = 190 * length(panels) + 80, showlegend = TRUE, bargap = 0.04,
                     xaxis = app_plot_axis(range = fmt(c(start, x$now)), type = "date", nticks = 6),
                     title = list(text = if (cumulative) "Running total of rainfall, past 24 hours; a cross marks an interval with no reading, times in UTC"
                                              else sprintf("Rainfall in each %s, past 24 hours, times in UTC", if (x$step == 3600L) "hour" else "15 minutes"),
                                  x = 0.01, xanchor = "left", font = list(size = 13, color = APP_PALETTE$navy)),
                     margin = list(t = 50, l = 60, r = 20))
    })
  }

  # The first charted gauge's period so far against HadUK-Grid (a month, 3 months, 6 months or the water year). The period's rain comes from the gauge's live
  # readings; the bands are the reference lines job 44 builds from HadUK-Grid at the gauge's 1 km cell, matched by WISKI id.
  rain_period_n <- reactive({
    n <- suppressWarnings(as.integer(input$rain_period)[1L])
    if (is.na(n) || !(n %in% RAIN_PERIODS)) 1L else n
  })
  rain_period_start <- reactive({
    n <- rain_period_n(); now <- as.POSIXct(Sys.time(), tz = "UTC")
    starts <- rain_period_starts(now, n)
    chosen <- suppressWarnings(as.Date(input$rain_start)[1L])
    if (length(chosen) == 1L && !is.na(chosen) && chosen %in% starts) chosen else rain_default_start(starts, n)
  })
  # Offering the start months that suit the length chosen; the natural one is picked first.
  observeEvent(rain_period_n(), {
    n <- rain_period_n(); starts <- rain_period_starts(as.POSIXct(Sys.time(), tz = "UTC"), n)
    updateSelectInput(session, "rain_start", choices = stats::setNames(as.character(starts), format(starts, "%B %Y")), selected = as.character(rain_default_start(starts, n)))
  })

  rain_month <- reactive({
    input$rain_refresh
    picks <- rain_picks(); r <- rain_raw()
    if (length(picks) == 0L || is.null(r)) return(NULL)
    row <- r[match(picks[1L], r$key)]
    if (nrow(row) == 0L || is.na(row$key[1L])) return(NULL)
    now <- as.POSIXct(Sys.time(), tz = "UTC")
    n <- rain_period_n(); start <- rain_period_start()
    wiski <- rt_text(row$wiski_id[1L])
    out <- list(station = row$station[1L], wiski = wiski, now = now, n = n, period_start = start, ref = NULL, daily = NULL, ref_failed = FALSE)
    if (!nzchar(wiski) || is.na(start)) return(out)
    out$ref <- safe_fetch(fetch_rain_reference, wiski, as.integer(format(start, "%m")), n)
    out$ref_failed <- is.null(out$ref)
    out$daily <- safe_fetch(fetch_rain_period, row$measure_uri[1L], start, rain_cap())
    out$run <- rain_period_running(out$daily, now, start, isTRUE(input$rain_override))
    out
  })

  output$rain_month_head <- renderUI({
    x <- rain_month()
    if (is.null(x)) return(NULL)
    head <- tags$h2("This period so far against HadUK-Grid")
    if (!nzchar(x$wiski)) return(tagList(head, tags$p(class = "text-muted", sprintf("%s has no WISKI ID in the telemetry mapping, so it cannot be matched to a HadUK-Grid cell. Chart a gauge that has one.", x$station))))
    label <- rain_period_label(x$period_start, x$n)
    if (x$ref_failed) return(tagList(head, tags$p(class = "text-muted", sprintf("The HadUK-Grid reference lines for %s, %s are not in the warehouse. Run job 44 after the pipeline's HadUK-Grid extract; this fills in when it has.", x$station, label))))
    ref <- as.data.table(x$ref)
    if (nrow(ref) == 0L) return(tagList(head, tags$p(class = "text-muted", sprintf("HadUK-Grid has no complete record of %s at the cell for %s.", label, x$station))))
    if (is.null(x$daily)) return(tagList(head, tags$p(class = "text-muted", "The period's readings could not be loaded.")))
    run <- x$run
    when <- function(d) format(x$period_start + d - 1L, "%d %B")
    if (nrow(run$line) == 0L) {
      msg <- if (!is.na(run$gap)) sprintf("%s has too few readings on %s to total %s: a day counts only with 95%% of its readings. The readings archive may begin after the period does. Tick the box above to count short days, with the total shown as a minimum.", x$station, when(run$gap), label)
             else sprintf("%s: the period has only just begun, so there is no complete day to draw yet.", x$station)
      return(tagList(head, tags$p(class = "text-muted", msg)))
    }
    last <- run$line[.N]
    ref_day <- ref[day == last$day]
    over <- isTRUE(run$override) && run$short > 0L
    stand <- if (over) "a minimum, so not compared with the lines" else rain_standing(last$cum, ref_day)
    mean_txt <- if (!over && nrow(ref_day) && !is.na(ref_day$mean)) sprintf(" The mean for the same days is %s (%s of it).", rain_mm(ref_day$mean), if (ref_day$mean > 0) sprintf("%.0f%%", 100 * last$cum / ref_day$mean) else "n/a") else ""
    tagList(head,
      tags$p(class = "mb-1", tags$strong(x$station), sprintf(": %s%s to the end of %s, %s.", if (over) "at least " else "", rain_mm(last$cum), when(last$day), stand), mean_txt),
      tags$small(class = "text-muted d-block mb-2",
        sprintf("%s. Standing is among %d complete years at the gauge's HadUK-Grid cell (%d to %d); the mean covers %s. ", label, ref$years[1L], ref$first_year[1L], ref$last_year[1L],
                if (ref$normal_years[1L] > 0L) "1991 to 2020" else "every complete year"),
        "Bands: lowest to highest year, 5% to 95% and 10% to 90%. ",
        if (over) sprintf("%d day%s had too few readings and %s counted anyway, so the line may sit below the true total. ", run$short, if (run$short == 1L) "" else "s", if (run$short == 1L) "is" else "are")
        else if (!is.na(run$gap)) sprintf("The line stops before %s, a day with too few readings. ", when(run$gap)) else "",
        if (!is.null(run$today)) sprintf("The open circle is today's rain day so far (%d of 96 readings). ", run$today$readings) else "",
        "Rain days run from 09:00 to 09:00 UTC. The gauge's readings are not quality controlled, and HadUK-Grid is interpolated from gauges including this one."))
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$rain_month_plot <- plotly::renderPlotly({
      x <- rain_month()
      req(x, nzchar(x$wiski), !is.null(x$ref), !is.null(x$daily))
      ref <- as.data.table(x$ref); req(nrow(ref) > 0L)
      run <- x$run; req(nrow(run$line) > 0L)
      label <- rain_period_label(x$period_start, x$n)
      # The colours of the Met Office's monthly rainfall accumulation graphs: grey bands that darken towards the middle, a pale teal line for the lowest year and a
      # salmon one for the highest, a dark mean, and the gap between the gauge and the mean shaded brown when it is drier and blue when it is wetter.
      band <- function(fig, lo, hi, fill, name) plotly::add_ribbons(fig, x = ref$day, ymin = ref[[lo]], ymax = ref[[hi]], name = name, line = list(width = 0),
                                                                     fillcolor = fill, hoverinfo = "skip")
      fig <- plotly::plot_ly()
      fig <- band(fig, "lowest", "highest", RAIN_PERIOD_COLOURS$band_outer, "Lowest to highest")
      fig <- band(fig, "p5", "p95", RAIN_PERIOD_COLOURS$band_mid, "5% to 95%")
      fig <- band(fig, "p10", "p90", RAIN_PERIOD_COLOURS$band_inner, "10% to 90%")
      fig <- plotly::add_lines(fig, x = ref$day, y = ref$lowest, name = "Lowest", line = list(color = RAIN_PERIOD_COLOURS$lowest, width = 1), hovertemplate = "%{y:.1f} mm lowest<extra></extra>")
      fig <- plotly::add_lines(fig, x = ref$day, y = ref$highest, name = "Highest", line = list(color = RAIN_PERIOD_COLOURS$highest, width = 1), hovertemplate = "%{y:.1f} mm highest<extra></extra>")
      cf <- if (isTRUE(run$override) && run$short > 0L) NULL else rain_cross_fill(run$line$day, run$line$cum, ref$mean[match(run$line$day, ref$day)])
      if (!is.null(cf) && nrow(cf) > 1L) {
        no_line <- list(width = 0)
        fig <- plotly::add_lines(fig, x = cf$day, y = cf$mean, line = no_line, showlegend = FALSE, hoverinfo = "skip")
        fig <- plotly::add_lines(fig, x = cf$day, y = cf$hi, line = no_line, fill = "tonexty", fillcolor = RAIN_PERIOD_COLOURS$wetter, name = "Wetter than the mean", hoverinfo = "skip")
        fig <- plotly::add_lines(fig, x = cf$day, y = cf$lo, line = no_line, showlegend = FALSE, hoverinfo = "skip")
        fig <- plotly::add_lines(fig, x = cf$day, y = cf$mean, line = no_line, fill = "tonexty", fillcolor = RAIN_PERIOD_COLOURS$drier, name = "Drier than the mean", hoverinfo = "skip")
      }
      fig <- plotly::add_lines(fig, x = ref$day, y = ref$mean, name = if (ref$normal_years[1L] > 0L) "1991 to 2020 mean" else "Mean", line = list(color = RAIN_PERIOD_COLOURS$mean, width = 1.5),
                               hovertemplate = "%{y:.1f} mm mean<extra></extra>")
      fig <- plotly::add_lines(fig, x = run$line$day, y = run$line$cum, name = x$station, line = list(color = RAIN_PERIOD_COLOURS$current, width = 2.5, dash = if (isTRUE(run$override) && run$short > 0L) "dot" else "solid"),
                               hovertemplate = paste0("Day %{x}: %{y:.1f} mm so far<extra>", x$station, "</extra>"))
      if (!is.null(run$today)) fig <- plotly::add_markers(fig, x = run$today$day, y = run$today$cum, name = "Today so far", marker = list(symbol = "circle-open", size = 9, color = RAIN_PERIOD_COLOURS$current, line = list(width = 2)),
                                                          hovertemplate = "Day %{x} so far: %{y:.1f} mm<extra>in progress</extra>")
      top <- max(ref$highest, run$line$cum, na.rm = TRUE)
      app_plot_style(fig, height = 440, hovermode = "x unified", showlegend = TRUE,
                     xaxis = app_plot_axis(sprintf("Day of the period from %s (rain days, 09:00 to 09:00 UTC)", format(x$period_start, "%d %B %Y")), range = c(1, max(ref$day)), nticks = 12),
                     yaxis = app_plot_axis("Rainfall so far (mm)", grid = TRUE, rangemode = "tozero", range = c(0, top * 1.08)),
                     title = list(text = sprintf("%s: %s so far against HadUK-Grid", x$station, label), x = 0.01, xanchor = "left", font = list(size = 13, color = APP_PALETTE$navy)),
                     margin = list(t = 50, l = 60, r = 20)) |>
        plotly::layout(legend = list(orientation = "h", x = 0, xanchor = "left", y = -0.26, yanchor = "top", font = list(size = 12, color = APP_PALETTE$ink)))
    })
  }

  # Find a gauge: fly to it, open its popup and add it to the chart, whether or not the filters would draw it.
  observeEvent(input$rain_find, {
    r <- rain_raw()
    if (is.null(r) || !nzchar(rt_text(input$rain_find))) return()
    row <- r[r$key == input$rain_find]
    if (nrow(row) != 1L) return()
    rain_set_picks(rain_add_pick(rain_picks(), row$key, rain_valid_keys()))
    proxy <- leaflet::leafletProxy("rain_map")
    proxy <- leaflet::clearPopups(proxy)
    proxy <- leaflet::setView(proxy, lng = row$long, lat = row$lat, zoom = 12)
    leaflet::addPopups(proxy, lng = row$long, lat = row$lat, popup = rain_popup(row))
  }, ignoreInit = TRUE)

  output$rt_message <- renderUI({
    m <- rt_data()$message
    if (is.null(m)) NULL else tags$p(class = "text-muted", m)
  })

  output$rt_summary <- renderUI({
    d <- rt_data()
    if (is.null(d$readings)) return(NULL)
    s <- rt_summary(d$readings, d$boundary, d$now)
    bl <- rt_bucket_label(rt_bucket_seconds(d$days))
    tags$p(class = "text-muted mb-0",
           sprintf("%s %s: %s archived, %s live (right of the dashed line). Newest %s UTC, %s minutes ago.%s%s",
                   format(s$readings, big.mark = ","), if (nzchar(bl)) "points" else "readings",
                   format(s$archive, big.mark = ","), format(s$live, big.mark = ","),
                   format(s$newest, "%a %d %b %H:%M", tz = "UTC"), format(s$age_minutes),
                   if (nzchar(bl)) sprintf(" Over this span each point is the %s mean of the readings in it (the total for rainfall).", bl) else "",
                   if (is.null(d$boundary)) " Nothing is archived yet, so there is no archive | live line." else ""))
  })

  if (requireNamespace("plotly", quietly = TRUE)) {
    output$rt_plot <- plotly::renderPlotly({
      d <- rt_data()
      req(d$readings)
      panels <- rt_panels(d$readings, d$chosen)
      start <- d$now - d$days * 86400
      cols <- APP_SERIES
      uris <- unique(d$readings$measure_uri)
      plots <- lapply(panels$units, function(u) {
        p <- plotly::plot_ly()
        for (uri in uris[panels$unit_of[uris] == u]) {
          g <- d$readings[measure_uri == uri]
          p <- plotly::add_lines(p, x = g$date_time, y = g$value, name = panels$label_of[[uri]],
                                 line = list(color = cols[(match(uri, uris) - 1L) %% length(cols) + 1L], width = 1.6),
                                 hovertemplate = paste0("%{y} ", u, "<extra>", panels$label_of[[uri]], "</extra>"))
        }
        thr <- rt_thr()
        if (!is.null(thr) && isTRUE(thr$ok)) {                               # a red dashed line across the panel for each threshold
          for (uri in uris[panels$unit_of[uris] == u]) {
            tl <- rt_threshold_lines(thr$thr, uri, isTRUE(input$rt_thr_res_only))
            for (j in seq_len(nrow(tl))) {                                   # the label is written at the right-hand end, above the line
              p <- plotly::add_trace(p, type = "scatter", mode = "lines+text", x = c(start, d$now), y = rep(tl$value[j], 2L), name = tl$label[j], showlegend = FALSE,
                                     line = list(color = "#D4351C", width = 1.5, dash = "dash"), text = c("", tl$short[j]), textposition = "top left",
                                     textfont = list(color = "#D4351C", size = 12), hoverinfo = "text",
                                     hovertext = sprintf("%s: %s %s", tl$label[j], tl$value[j], u))
            }
          }
        }
        plotly::layout(p, yaxis = app_plot_axis(u, grid = TRUE, tickformat = ".3~g", nticks = 6), showlegend = TRUE)
      })
      fig <- plotly::subplot(plots, nrows = length(plots), shareX = TRUE, titleY = TRUE, margin = 0.04)
      app_plot_style(fig, height = 280 * length(plots) + 90, hovermode = "x unified",
                     xaxis = app_plot_axis(range = format(c(start, d$now), "%Y-%m-%d %H:%M:%S", tz = "UTC"), type = "date", nticks = 8),
                     shapes = rt_live_shapes(d$boundary, start, d$now),
                     title = list(text = sprintf("Last %d day%s, times in UTC", d$days, if (d$days == 1L) "" else "s"),
                                  x = 0.01, xanchor = "left", font = list(size = 13, color = APP_PALETTE$navy)),
                     margin = list(t = 50, l = 60, r = 20))
    })
  }

  # Briefing draft for the selected row. Text only: the pipeline writes the
  # draft and a person sends it by their own route. Nothing here sends mail.
  output$briefing_panel <- renderUI({
    row <- input$situation_table_rows_selected
    if (is.null(row)) {
      return(tags$p(class = "text-muted", "Select a constituency to see its MP briefing draft."))
    }
    d  <- situation_filtered()
    cid <- d$constituency_id[row]
    cname <- d$constituency_name[row]
    b  <- briefing_view()
    draft <- if (is.null(b)) NULL else b[constituency_id == cid]
    map_btn <- tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                           onclick = goto_js(cid), icon("map-location-dot"), " Show on map")
    if (is.null(b)) {                                        # the drafts could not be read at all
      return(tags$div(
        tags$div(class = "d-flex justify-content-between align-items-center", tags$h6(cname), map_btn),
        tags$p(class = "text-muted",
               if (has_gap("mp_briefing_drafts")) gap_text("mp_briefing_drafts", "Briefing drafts")
               else "Briefing drafts could not be loaded.")))
    }

    if (is.null(draft) || nrow(draft) == 0L) {
      held <- briefing_all()
      held_ids <- if (is.null(held) || nrow(held) == 0L || !("statement_id" %in% names(held))) integer() else unique(as.integer(held$statement_id))
      elsewhere <- length(held_ids) > 0L && !(sit_statement_id() %in% held_ids)
      return(tags$div(
        tags$div(class = "d-flex justify-content-between align-items-center", tags$h6(cname), map_btn),
        tags$p(class = "text-muted",
               if (elsewhere) sprintf("The briefing drafts held are for statement #%s, not for the statement shown here (#%s), so none is shown. They follow when the pipeline has built them.",
                                      paste(held_ids, collapse = ", "), sit_statement_id())
               else "No briefing draft. The constituency is below the pipeline's briefing threshold, or the seat has no matched MP.")))
    }
    draft <- draft[1L]
    tags$div(
      tags$div(class = "d-flex justify-content-between align-items-center gap-2 flex-wrap",
               tags$h6(sprintf("%s: briefing draft for %s", cname, draft$mp_name)),
               tags$span(class = "d-flex gap-2", downloadButton("download_brief_pdf", "Download this draft as PDF", class = "btn-sm btn-outline-secondary"), map_btn)),
      tags$p(class = "text-muted mb-1",
             sprintf("Status: %s%s. To: %s. %s",
                     draft$status,
                     if (!is.na(draft$reviewed_by) && nzchar(draft$reviewed_by))
                       paste0(" (by ", draft$reviewed_by, ")") else "",
                     if (is.na(draft$mp_email)) "no email held" else draft$mp_email,
                     if (identical(draft$status, "draft")) "DRAFT ONLY, nothing has been sent."
                     else if (DEMO_MODE) "Recorded in this demonstration only. Nothing was sent."
                     else "This app sends nothing. The status was set elsewhere.")),
      tags$p(tags$strong("Subject: "), draft$subject),
      tags$div(class = "briefing-body", draft$body),
      if (DEMO_MODE) tags$div(
        class = "mt-2 d-flex align-items-center gap-2 flex-wrap",
        actionButton("rv_reviewed", "Mark reviewed", class = "btn-sm btn-outline-secondary"),
        actionButton("rv_sent",     "Mark sent",     class = "btn-sm btn-outline-secondary"),
        actionButton("rv_rejected", "Reject",        class = "btn-sm btn-outline-secondary"),
        tags$span(class = "demo-note", "Demonstration: held in this session only. Nothing is saved or sent."))
    )
  })


  # ---------------------------------------------------------------------------
  # Previous forecast statements (History).
  #
  # One earlier statement at a time, picked here. It has its own map and its own list, so nothing on it can be mistaken for the current situation, and the
  # banner says which statement it is and that it is history.
  # ---------------------------------------------------------------------------

  arch_is_current <- reactive({
    s <- selected_statement(); cur <- current_statement()
    !is.null(s) && !is.null(cur) && identical(as.integer(s$statement_id), as.integer(cur$statement_id))
  })

  output$arch_banner <- renderUI({
    s <- selected_statement()
    if (is.null(s)) return(NULL)
    if (isTRUE(arch_is_current())) {
      return(tags$div(class = "alert alert-info", role = "status",
        tags$strong("This is the current statement. "), "Pick an earlier one to see history, or open the ", nav_link("Overview", "Overview"), " for the current situation."))
    }
    tags$div(class = "alert alert-secondary historic-banner", role = "status",
      tags$strong("Historic: "), sprintf("statement #%s, issued %s. This is not the current situation. ", s$statement_id, fmt_statement_time(s$issued_at, "%a %d %b %Y %H:%M")),
      nav_link("Go to the current situation", "Overview"))
  })

  output$arch_headline <- renderUI({
    s <- selected_statement()
    if (is.null(s)) return(NULL)
    tags$div(class = "ov-headline", style = paste0("border-left-color:", risk_border_colour(field_or_dash(s$headline)), ";"),
             tags$div(class = "ov-kicker", sprintf("Flood Guidance Statement #%s, issued %s", s$statement_id, fmt_statement_time(s$issued_at, "%Y-%m-%d %H:%M"))),
             tags$p(class = "ov-text", field_or_dash(s$headline)))
  })

  arch_polys <- reactive({
    s <- selected_statement(); req(s)
    data_version()
    safe_fetch(fetch_risk_polygons, as.integer(s$statement_id), as.integer(input$arch_day %||% 1L))
  })

  output$arch_map <- leaflet::renderLeaflet({
    m <- leaflet::addProviderTiles(leaflet::leaflet(), leaflet::providers$OpenStreetMap)
    leaflet::setView(m, lng = -2.0, lat = 53.2, zoom = 6)
  })

  observe({
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("arch_map"), "arch_polygons")
    add_fgs_shapes(proxy, arch_polys(), "arch_polygons", RISK_COLOUR_HEX)
  })

  # The alerts and warnings that were in force on the chosen forecast day (day 1 is the statement's own date, in UTC). They sit beside the forecast, not in place of it.
  arch_day_date <- reactive({ s <- selected_statement(); req(s); as.Date(as_utc(s$issued_at)) + (as.integer(input$arch_day %||% 1L) - 1L) })
  arch_issued <- reactive({
    d <- arch_day_date(); data_version()
    d0 <- as.POSIXct(format(d), tz = "UTC")
    ep <- tryCatch(as.data.table(fetch_issued_between(d0, d0 + 86400)), error = function(e) NULL)
    if (is.null(ep)) return(NULL)
    issued_on_day(ep, d)
  })

  observe({
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("arch_map"), "arch_issued")
    if (!isTRUE(input$arch_issued_on)) return()
    x <- arch_issued(); if (is.null(x) || nrow(x) == 0L) return()
    shp <- tryCatch(fetch_area_shapes(x$area_code), error = function(e) NULL)
    if (is.null(shp) || nrow(shp) == 0L) return()
    k <- match(shp$ea_area_code, x$area_code)
    col <- unname(ISSUED_COLOURS[x$level[k]])
    leaflet::addPolygons(proxy, data = shp, group = "arch_issued", color = col, weight = 3, fillColor = col, fillOpacity = 0.12, dashArray = "6 4",
                         popup = sprintf("<strong>%s</strong><br>%s, in force on this day", htmltools::htmlEscape(x$area[k]), x$level[k]))
  })

  output$arch_issued_list <- renderUI({
    s <- selected_statement(); if (is.null(s)) return(NULL)
    x <- arch_issued(); d <- arch_day_date()
    head <- tags$h2(sprintf("Alerts and warnings issued on %s", format(d, "%a %d %b %Y")))
    if (is.null(x)) return(tagList(head, tags$p(class = "text-muted", "The issued alerts and warnings could not be read.")))
    if (nrow(x) == 0L) return(tagList(head, tags$p(class = "text-muted", "No flood alert or flood warning was in force on this day.")))
    n <- table(factor(x$level, levels = unname(ISSUED_LEVELS)))
    tagList(head,
      tags$p(class = "app-caption", paste0(paste(sprintf("%d %s%s", n, tolower(names(n)), ifelse(n == 1L, "", "s"))[n > 0L], collapse = ", "), ". Dashed outlines on the map are these target areas; the filled polygons are the forecast risk. Times are UTC.")),
      tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Level"), tags$th("Target area"), tags$th("Raised"), tags$th("Withdrawn"))),
        tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(tags$td(x$level[i]), tags$td(x$area[i]),
          tags$td(format(x$from[i], "%d %b %H:%M")), tags$td(if (is.na(x$to[i])) "Still in force" else format(x$to[i], "%d %b %H:%M")))))))
  })

  arch_situation <- reactive({
    s <- selected_statement(); req(s)
    if (!POC_FEATURES) return(NULL)                            # POC-ONLY: the rebuild of a past statement's constituencies
    d <- safe_fetch(fetch_situation_for_statement, as.integer(s$statement_id), as.character(s$issued_at))
    if (is.null(d)) return(NULL)
    clean_situation(d)
  })

  output$arch_table <- DT::renderDataTable({
    d <- arch_situation()
    if (is.null(d)) return(DT::datatable(data.frame(Note = "The constituencies for this statement could not be rebuilt."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    d <- d[fgs_worst_rank >= 2L][order(-fgs_worst_rank, constituency_name)]
    if (nrow(d) == 0L) return(DT::datatable(data.frame(Note = "No constituency was forecast at Low risk or above in this statement."), rownames = FALSE, selection = "none", options = list(dom = "t")))
    lab <- function(r) RANK_LABELS[pmin(pmax(as.integer(r), 0L, na.rm = FALSE), 4L) + 1L]
    tbl <- data.table(Constituency = d$constituency_name, MP = ifelse(is.na(d$mp_name), "", d$mp_name), `Worst risk` = lab(d$fgs_worst_rank),
                      `Worst day` = format(as.Date(d$fgs_worst_date), "%a %d %b"))
    for (k in 1:5) tbl[[paste("Day", k)]] <- lab(d[[paste0("fgs_rank_day", k)]])
    DT::datatable(tbl, rownames = FALSE, selection = "none", options = list(pageLength = 20, dom = "tip", scrollX = TRUE, order = list()))
  })

  # The draft of the selected constituency, for the PDF.
  selected_draft <- reactive({
    row <- input$situation_table_rows_selected
    req(row)
    d <- situation_filtered()
    req(row <= nrow(d))
    b <- briefing_view()
    req(!is.null(b))
    x <- b[constituency_id == d$constituency_id[row]]
    req(nrow(x) > 0L)
    x[1L]
  })

  # One draft as a PDF: its own layout (the subject, then the message in paragraphs), not a screenshot of the page.
  output$download_brief_pdf <- downloadHandler(
    filename = function() {
      x <- tryCatch(selected_draft(), error = function(e) NULL)
      if (is.null(x)) return("briefing_draft.pdf")
      sprintf("briefing_%s_statement_%s.pdf", gsub("[^A-Za-z0-9]+", "_", x$constituency_name), x$statement_id)
    },
    content = function(file) email_draft_pdf(file, email_draft_content(selected_draft())),
    contentType = "application/pdf")

  # Every draft for the latest statement, one row per email, for a mail merge. It holds all the drafts the pipeline wrote, whatever the Nations filter says;
  # the Nation column lets the file be narrowed. Quotes, commas and line breaks in the body are quoted so they survive.
  output$briefs_csv_note <- renderUI({
    x <- exp_mail()
    if (nrow(x) == 0L) return(tags$span(class = "text-muted small", "No briefing drafts are held for the latest statement."))
    n_none <- sum(is.na(x[["To (MP email)"]]) | !nzchar(trimws(x[["To (MP email)"]])))
    tags$span(class = "text-muted small", sprintf("%s drafts for statement %s, one row each%s.", format(nrow(x), big.mark = ","), x$Statement[1L],
                                                   if (n_none > 0L) sprintf("; %d without an email address", n_none) else ""))
  })
  output$download_briefs_csv <- downloadHandler(
    filename = function() { x <- exp_mail(); sprintf("briefing_drafts_statement_%s_%s.csv", if (nrow(x)) x$Statement[1L] else "none", exp_stamp()) },
    content = function(file) data.table::fwrite(exp_mail(), file, bom = TRUE, quote = TRUE))

  # ---------------------------------------------------------------------------
  # Exposure history tab (job 21).
  #
  # Heat grid: constituencies (rows) by calendar month (columns). The table is
  # sparse, so absent months are zero days, and days_covered (the denominator)
  # sits in each column header's tooltip. "Share" divides by days_covered so a
  # thin month is not mistaken for a quiet one. A row click opens that
  # constituency's history.
  # ---------------------------------------------------------------------------

  exposure_prepared <- reactive({
    e <- exposure_scoped()
    req(e)
    e <- e[source == input$exp_source]
    if (nrow(e) == 0L) return(NULL)
    e <- copy(e)
    e[, covered := as.numeric(days_covered)]
    e[, base := as.numeric(if (input$exp_metric == "days_flagged") days_flagged else days_medium_or_above)]
    e[, value := if (input$exp_metric == "share") 100 * base / pmax(covered, 1) else base]
    this_month <- as.Date(format(Sys.Date(), "%Y-%m-01"))
    months <- rev(format(seq(this_month, by = "-1 month", length.out = 12L), "%Y-%m"))
    list(e = e, months = months)
  })

  output$exposure_legend <- renderUI({
    p <- tryCatch(exposure_prepared(), error = function(e) NULL)
    if (is.null(p)) return(NULL)
    top <- max(p$e$value, 1, na.rm = TRUE)
    unit <- if (input$exp_metric == "share") "%" else " days"
    tags$div(class = "legend-row", tags$span("0"), tags$span(class = "legend-bar"),
             tags$span(paste0(round(top), unit)), tags$span("(darkest cell shown)"))
  })

  output$exposure_grid <- renderUI({
    e0 <- exposure_scoped()
    if (is.null(e0)) {
      return(tags$div(class = "alert alert-warning",
        "fgs_constituency_exposure could not be read. Check the pipeline health badge."))
    }
    p <- exposure_prepared()
    if (is.null(p)) {
      return(tags$div(class = "empty-state",
        "No flagged days in the last 12 months for this source."))
    }
    e <- p$e; months <- p$months
    share <- input$exp_metric == "share"

    cov_of <- e[, .(c = max(covered, na.rm = TRUE)), by = month]
    cov_of <- setNames(cov_of$c, cov_of$month)

    totals <- e[, .(base = sum(base, na.rm = TRUE)), by = .(constituency_id, constituency_name)]
    all_cov <- sum(cov_of[months], na.rm = TRUE)
    totals[, total := if (share) 100 * base / pmax(all_cov, 1) else base]
    totals <- head(totals[order(-total, constituency_name)], input$exp_top_n)
    totals <- totals[total > 0]
    if (nrow(totals) == 0L) {
      return(tags$div(class = "empty-state", "No constituency reached this measure in the last 12 months."))
    }

    vmax <- max(e[constituency_id %in% totals$constituency_id, value], 1, na.rm = TRUE)
    ramp <- grDevices::colorRampPalette(c("#fff3bf", "#e08020", "#b02020"))(100L)
    cell_idx <- function(v) max(1L, ceiling(100 * v / vmax))
    cell_bg  <- function(v) if (is.na(v) || v <= 0) "#f1f3f5" else ramp[cell_idx(v)]
    cell_fg  <- function(v) if (!is.na(v) && v > 0 && cell_idx(v) > 60L) "#ffffff" else "#212529"
    fmt <- function(v) if (share) sprintf("%d%%", round(v)) else as.character(round(v))

    header <- tags$tr(
      tags$th(""),
      lapply(months, function(m) {
        tags$th(title = if (!is.na(cov_of[m])) sprintf("%s days with a statement", cov_of[m]) else "No statement history",
                format(as.Date(paste0(m, "-01")), "%b %y"))
      }),
      tags$th(if (share) "Overall" else "Total")
    )
    rows <- lapply(seq_len(nrow(totals)), function(i) {
      cid <- totals$constituency_id[i]
      cell_rows <- e[constituency_id == cid]
      tags$tr(
        onclick = sprintf("Shiny.setInputValue('exp_pick','%s',{priority:'event'});", gsub("[^A-Za-z0-9_]", "", cid)),
        tags$td(class = "name", totals$constituency_name[i]),
        lapply(months, function(m) {
          v <- cell_rows[month == m, sum(value, na.rm = TRUE)]
          tags$td(class = "cell", style = paste0("background:", cell_bg(v), ";color:", cell_fg(v), ";"),
                  if (v > 0) fmt(v) else "")
        }),
        tags$td(class = "total", fmt(totals$total[i]))
      )
    })
    tags$div(style = "overflow-x: auto;",
             tags$table(class = "exposure-grid", tags$thead(header), tags$tbody(rows)))
  })

  # Row click: that constituency's month-by-month history in a pop-up.
  observeEvent(input$exp_pick, {
    p <- exposure_prepared()
    req(p)
    e <- exposure_scoped()[source == input$exp_source & constituency_id == input$exp_pick]
    if (nrow(e) == 0L) return()
    cname <- e$constituency_name[1L]
    cov <- as.numeric(e$days_covered); names(cov) <- e$month
    hist <- data.table(month = p$months)
    hist <- merge(hist, e[, .(month, med = as.numeric(days_medium_or_above), any = as.numeric(days_flagged), cov = as.numeric(days_covered))],
                  by = "month", all.x = TRUE, sort = FALSE)
    hist <- hist[match(p$months, month)]
    hist[is.na(med), `:=`(med = 0, any = 0)]
    rows <- lapply(seq_len(nrow(hist)), function(i) {
      h <- hist[i]
      pct <- if (!is.na(h$cov) && h$cov > 0) 100 * h$med / h$cov else NA_real_
      tags$tr(tags$td(format(as.Date(paste0(h$month, "-01")), "%b %Y")),
              tags$td(h$med), tags$td(h$any),
              tags$td(if (is.na(h$cov)) "no statements" else h$cov),
              tags$td(style = "width:35%;",
                      if (!is.na(pct)) tags$div(class = "exp-bar", style = sprintf("width:%d%%;", round(pct)))))
    })
    showModal(modalDialog(
      title = paste0(cname, ": exposure, last 12 months"), size = "l", easyClose = TRUE,
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th("Month"), tags$th("Medium or above"), tags$th("Any risk"),
                           tags$th("Days covered"), tags$th("Share at Medium or above"))),
        tags$tbody(rows)),
      footer = tagList(
        tags$button(type = "button", class = "btn btn-outline-secondary",
                    onclick = goto_js(input$exp_pick), "Show on map"),
        modalButton("Close"))))
  })

  # The draft of the new look (newlook.R), on what this session already holds.
  if (NEW_LOOK) new_look_server(input, output, session, list(current_statement = current_statement, recent = recent_rv, inforce = inforce_rv, data_version = data_version,
                                                              read_at = function(feed) feeds_read_at[[feed]]))
}
