# =============================================================================
# tools/timing_summary.R
# Ranks the slow pages and queries from the timing log (see timing.R).
#
#   Rscript tools/timing_summary.R connect-log.txt [more-logs.txt ...]
#
# Give it logs saved from Posit Connect. Other lines, and anything Connect puts before a timing line, are ignored.
# =============================================================================

TIMING_COLUMNS <- c("time", "process", "session", "open_sessions", "kind", "name", "view", "ms", "cache", "queries", "query_ms", "rows", "ok")

timing_parse <- function(lines) {
  x <- sub("^.*?FGSTIMING,", "", grep("FGSTIMING,", lines, value = TRUE, fixed = TRUE), perl = TRUE)
  p <- strsplit(paste0(trimws(x), ",end"), ",", fixed = TRUE)          # the end marker keeps a trailing blank field
  p <- p[lengths(p) == length(TIMING_COLUMNS) + 1L]                      # a line cut short is dropped
  m <- if (length(p)) do.call(rbind, p)[, seq_along(TIMING_COLUMNS), drop = FALSE] else matrix(character(), 0L, length(TIMING_COLUMNS))
  d <- stats::setNames(as.data.frame(m, stringsAsFactors = FALSE), TIMING_COLUMNS)
  for (n in c("session", "open_sessions", "ms", "queries", "query_ms", "rows", "ok")) d[[n]] <- suppressWarnings(as.numeric(d[[n]]))
  d$time <- as.POSIXct(d$time, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  d <- unique(d[!is.na(d$time), , drop = FALSE])                         # two saved logs may overlap
  d[order(d$time), , drop = FALSE]
}

secs <- function(ms) round(ms / 1000, 2)
q95 <- function(x) if (length(x)) unname(stats::quantile(x, 0.95, na.rm = TRUE)) else NA_real_
med <- function(x) if (length(x)) stats::median(x, na.rm = TRUE) else NA_real_

# One row per page: how long people waited, and how much of it was the warehouse, for them and for others on the same process.
timing_pages <- function(d) {
  p <- d[d$kind == "page", , drop = FALSE]
  if (nrow(p) == 0L) return(NULL)
  q <- d[d$kind %in% c("fetch", "query") & d$query_ms > 0, , drop = FALSE]
  near <- vapply(seq_len(nrow(p)), function(i) {
    # the browser reports about half a second after the page settles
    w <- q[q$process == p$process[i] & q$time <= p$time[i] & q$time >= p$time[i] - p$ms[i] / 1000 - 1, , drop = FALSE]
    mine <- w$session == p$session[i]
    c(min(sum(w$query_ms[mine]), p$ms[i]), min(sum(w$query_ms[!mine]), p$ms[i]))
  }, numeric(2))
  p$own <- near[1L, ]; p$others <- near[2L, ]
  key <- ifelse(p$name == "first load", "(opening the app)", p$view)
  out <- do.call(rbind, lapply(split(p, key), function(g) data.frame(times = nrow(g), median_s = secs(med(g$ms)), p95_s = secs(q95(g$ms)), worst_s = secs(max(g$ms)),
    own_queries_s = secs(med(g$own)), others_queries_s = secs(med(g$others)))))
  out <- cbind(page = rownames(out), out); rownames(out) <- NULL
  out[order(-out$median_s), , drop = FALSE]
}

# One row per fetch: how often the cache answered, and the cost when it did not.
timing_queries <- function(d) {
  f <- d[d$kind %in% c("fetch", "query"), , drop = FALSE]
  if (nrow(f) == 0L) return(NULL)
  out <- do.call(rbind, lapply(split(f, f$name), function(g) {
    a <- g[g$queries > 0, , drop = FALSE]
    data.frame(calls = nrow(g), from_cache_pct = round(100 * mean(g$cache == "hit")), asked = nrow(a), median_s = secs(med(a$query_ms)), p95_s = secs(q95(a$query_ms)),
               total_s = secs(sum(a$query_ms)), median_rows = med(a$rows), errors = sum(g$ok == 0))
  }))
  out <- cbind(query = rownames(out), out); rownames(out) <- NULL
  out[order(-out$total_s), , drop = FALSE]
}

timing_report <- function(d, top = 25L) {
  if (nrow(d) == 0L) { cat("No timing lines found. Is FGS_TIMING_LOG set to 1?\n"); return(invisible()) }
  line <- function(...) cat(sprintf(...), "\n", sep = "")
  line("%s to %s UTC. %d R processes, %d sessions, at most %d open at once on one process.", format(min(d$time), "%d %b %H:%M"), format(max(d$time), "%d %b %H:%M"),
       length(unique(d$process)), nrow(unique(d[d$session > 0, c("process", "session"), drop = FALSE])), as.integer(max(d$open_sessions, na.rm = TRUE)))
  line("The shared cache was cleared %d times.", sum(d$kind == "cache_clear"))
  show <- function(title, x) { line("\n%s", title); if (is.null(x)) line("None recorded.") else print(utils::head(x, top), row.names = FALSE) }
  show("PAGES, slowest first (seconds). own_queries_s is this person's warehouse time; others_queries_s is time the process spent on other people's.", timing_pages(d))
  show("QUERIES, most total time first (seconds, when the warehouse was asked).", timing_queries(d))
  invisible()
}

if (sys.nframe() == 0L) {
  files <- commandArgs(trailingOnly = TRUE)
  if (length(files) == 0L) stop("Give one or more saved log files.")
  options(width = 200)
  timing_report(timing_parse(unlist(lapply(files, readLines, warn = FALSE))))
}
