# =============================================================================
# timing.R
# The timing log: how long each query and each page takes. Off unless FGS_TIMING_LOG=1.
#
# Each measurement is one comma separated line in the R console, which on Posit Connect is the
# content's Logs. tools/timing_summary.R reads those logs and ranks the slow queries and pages.
#
# A line starts with FGSTIMING and holds the fields in TIMING_FIELDS, in that order:
#   time          when it finished, UTC
#   process       a name for this R process (Connect may run several)
#   session       a counter within the process, not a person: 0 is work outside any session
#   open_sessions how many sessions this process was serving
#   kind          fetch (one fetch_* call), query (a query made outside one), page (what the
#                 browser waited for) or cache_clear
#   name          the fetch function, or "first load" or "change" for a page
#   view          the tab that was open
#   ms            how long it took
#   cache         hit, miss, or missing_table (an answer remembered, not asked); blank if not cached
#   queries       warehouse queries made by this call itself, not by a fetch it called
#   query_ms      time spent in them, with retries and their pauses
#   rows          rows returned, blank if it is not a table
#   ok            1, or 0 if it stopped with an error
#
# It never writes a user name, SQL, or the arguments of a call. A failure to log is ignored: the
# log must not be able to break a page.
# =============================================================================

TIMING_FIELDS <- c("time", "process", "session", "open_sessions", "kind", "name", "view", "ms", "cache", "queries", "query_ms", "rows", "ok")

.fgs_timing <- new.env(parent = emptyenv())
.fgs_timing$stack <- list()     # the fetch calls in progress, innermost last
.fgs_timing$made  <- 0L         # sessions started in this process
.fgs_timing$open  <- 0L         # sessions open now

timing_seconds <- function() as.numeric(Sys.time())

# A field is made of plain characters only, so nothing can forge a line or add a column.
timing_clean <- function(x) if (length(x) != 1L || is.na(x)) "" else substr(gsub("[^A-Za-z0-9_ .:-]", "", as.character(x)), 1L, 60L)

timing_line <- function(kind, name, view = "", session = 0L, ms = NA, cache = "", queries = 0L, query_ms = 0, rows = NA, ok = TRUE, at = Sys.time()) {
  n <- function(v) if (length(v) != 1L || is.na(v)) "" else sprintf("%.0f", v)
  paste(c("FGSTIMING", format(at, "%Y-%m-%dT%H:%M:%OS3", tz = "UTC"), timing_clean(basename(tempdir())), n(session), n(.fgs_timing$open),
          kind, timing_clean(name), timing_clean(view), n(ms), cache, n(queries), n(query_ms), n(rows), if (ok) "1" else "0"), collapse = ",")
}

timing_write <- function(...) {
  if (!isTRUE(TIMING_LOG)) return(invisible())
  tryCatch({
    s <- shiny::getDefaultReactiveDomain()
    id <- if (is.null(s)) 0L else s$userData$timing_id
    view <- if (is.null(s)) "" else tryCatch(shiny::isolate(s$input$main_tabs), error = function(e) "")
    message(timing_line(..., session = if (is.null(id)) 0L else id, view = if (is.null(view)) "" else view))
  }, error = function(e) NULL)
  invisible()
}

# fn with its calls timed and logged under `name`. The value, and any error, pass through untouched.
timing_wrap <- function(fn, name) {
  force(fn); force(name)
  function(...) {
    depth <- length(.fgs_timing$stack) + 1L
    .fgs_timing$stack[[depth]] <- list(cache = "", queries = 0L, query_ms = 0)
    t0 <- timing_seconds(); ok <- FALSE; rows <- NA
    on.exit({
      f <- .fgs_timing$stack[[depth]]
      .fgs_timing$stack <- .fgs_timing$stack[seq_len(depth - 1L)]
      timing_write("fetch", name, ms = 1000 * (timing_seconds() - t0), cache = f$cache, queries = f$queries, query_ms = f$query_ms, rows = rows, ok = ok)
    })
    value <- fn(...)
    ok <- TRUE
    if (is.data.frame(value)) rows <- nrow(value)
    value
  }
}

# Wrap every fetch_* function in `env`. Called once, at the end of data.R.
timing_wrap_fetches <- function(env) {
  for (n in grep("^fetch_", ls(env), value = TRUE)) {
    f <- get(n, envir = env, inherits = FALSE)
    if (is.function(f)) assign(n, timing_wrap(f, n), envir = env)
  }
  invisible()
}

# with_cache() says how the call in progress was answered.
timing_cache <- function(state) {
  k <- length(.fgs_timing$stack)
  if (k > 0L) .fgs_timing$stack[[k]]$cache <- state
  invisible()
}

# db_query() adds its time to the fetch in progress, or logs its own line when there is none.
timing_query <- function(started, ok) {
  if (!isTRUE(TIMING_LOG)) return(invisible())
  ms <- 1000 * (timing_seconds() - started); k <- length(.fgs_timing$stack)
  if (k > 0L) {
    f <- .fgs_timing$stack[[k]]
    f$queries <- f$queries + 1L; f$query_ms <- f$query_ms + ms
    .fgs_timing$stack[[k]] <- f
  } else timing_write("query", "outside a fetch", ms = ms, queries = 1L, query_ms = ms, ok = ok)
  invisible()
}

# Number the session, count it while it is open, and log the page times its browser reports.
timing_session <- function(session, input) {
  if (!isTRUE(TIMING_LOG)) return(invisible())
  .fgs_timing$made <- .fgs_timing$made + 1L
  .fgs_timing$open <- .fgs_timing$open + 1L
  session$userData$timing_id <- .fgs_timing$made
  session$onSessionEnded(function() .fgs_timing$open <- max(0L, .fgs_timing$open - 1L))
  shiny::observeEvent(input$timing_page, {
    p <- input$timing_page
    ms <- suppressWarnings(as.numeric(p$ms))
    if (length(ms) == 1L && is.finite(ms) && ms >= 0 && ms < 3600000)
      timing_write("page", if (isTRUE(p$first)) "first load" else "change", ms = ms)
  })
  invisible()
}

# The browser's half: from opening the page, or choosing a tab, until the server has gone quiet. This is the wait a person sees, including any time spent queueing
# behind someone else. An idle counts only once the server has been busy since the click, and only if it stays idle for a moment.
timing_js <- function() r"---(
(function () {
  var t0 = 0, first = true, waiting = true, sawBusy = false, timer = null;
  $(document).on('shiny:inputchanged', function (e) {
    if (e.name !== 'main_tabs' || (first && waiting)) return;
    clearTimeout(timer); t0 = performance.now(); waiting = true; sawBusy = false;
  });
  $(document).on('shiny:busy', function () { sawBusy = true; clearTimeout(timer); });
  $(document).on('shiny:idle', function () {
    if (!waiting || !sawBusy) return;
    var ms = Math.round(performance.now() - t0);
    clearTimeout(timer);
    timer = setTimeout(function () {
      waiting = false;
      Shiny.setInputValue('timing_page', { ms: ms, first: first }, { priority: 'event' });
      first = false;
    }, 400);
  });
})();
)---"
