# ── Detailed usage events ───────────────────────────────────────────────────
# Everything people do in the app, one row per action, in usage_events. The browser
# (www/js/track.js) queues actions and sends them as one batch every ~30 s; each batch is
# written with a single INSERT, so tracking costs one small query per active session per
# half minute. Server-side events (cross-sections, profiles, report runs) go into a
# per-session buffer that's written with the next browser batch and when the session ends.
# The older `usage` table (app opens, watershed selections, report runs) is unchanged.

USAGE_EVENTS_MAX_BATCH <- 500       # rows accepted per batch
USAGE_EVENTS_MAX_CHARS <- 400000    # size of one batch, as JSON

# Created on first start, so no manual migration is needed (also in functions_sync/setup_db.R)
usage_events_ready <- tryCatch({
  if (!DBI::dbExistsTable(conn, "usage_events")) {   # checked first: IF NOT EXISTS prints NOTICEs
  dbExecute(conn, "CREATE TABLE IF NOT EXISTS usage_events (
      id bigserial PRIMARY KEY,
      ts timestamptz NOT NULL,
      session_token text NOT NULL,
      event text NOT NULL,
      target text,
      detail jsonb)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS usage_events_event_ts_idx ON usage_events (event, ts)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS usage_events_session_idx ON usage_events (session_token)")
  }
  TRUE
}, error = function(e) {
  # e.g. a read-only role without CREATE: the table must then be made by setup_db.R
  ok <- tryCatch(DBI::dbExistsTable(conn, "usage_events"), error = function(e) FALSE)
  if (!ok) message("usage_events unavailable, detailed usage tracking is off: ", conditionMessage(e))
  ok
})

# rows: JSON array of {ts, event, target, detail}
usage_events_write <- function(token, rows_json) {
  if (!usage_events_ready || !nzchar(rows_json) || rows_json == "[]") return(invisible())
  tryCatch(
    dbExecute(conn, "
      INSERT INTO usage_events (ts, session_token, event, target, detail)
      SELECT coalesce(r.ts, now()), $1, left(r.event, 40), left(r.target, 200), r.detail
      FROM jsonb_to_recordset($2::jsonb) AS r(ts timestamptz, event text, target text, detail jsonb)
      WHERE r.event IS NOT NULL",
      params = list(token, rows_json)),
    # the last batch of a session can arrive after the app has stopped and closed the pool
    error = function(e) if (!grepl("pool has been closed", conditionMessage(e)))
      message("usage_events write failed: ", conditionMessage(e)))
  invisible()
}

# Call once in server(): wires the browser batches and the end-of-session flush, and
# returns track(event, target, detail) for server-side events
usage_events_server <- function(input, session) {
  token <- session$token
  buf   <- list()
  t0    <- Sys.time()

  flush_buf <- function() {
    if (!length(buf)) return()
    rows <- buf; buf <<- list()
    usage_events_write(token, as.character(jsonlite::toJSON(rows, auto_unbox = TRUE, null = "null", digits = NA)))
  }

  observeEvent(input$track_batch, {
    b <- input$track_batch
    if (!is.character(b) || length(b) != 1 || nchar(b) > USAGE_EVENTS_MAX_CHARS) return()
    rows <- tryCatch(jsonlite::fromJSON(b, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(rows) || !length(rows)) return()
    rows <- head(rows, USAGE_EVENTS_MAX_BATCH)
    # One INSERT for the browser batch and anything the server queued since the last one
    usage_events_write(token, as.character(jsonlite::toJSON(c(rows, buf), auto_unbox = TRUE,
                                                            null = "null", digits = NA)))
    buf <<- list()
  }, ignoreNULL = TRUE)

  session$onSessionEnded(function() {
    buf[[length(buf) + 1]] <<- list(ts = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                                    event = "session_end", target = "",
                                    detail = list(minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2)))
    flush_buf()
  })

  function(event, target = "", detail = NULL) {
    buf[[length(buf) + 1]] <<- list(ts = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                                    event = event, target = as.character(target), detail = detail)
    invisible()
  }
}

# Log a server-side event from anywhere that has the session (modules included)
track_event <- function(session, event, target = "", detail = NULL) {
  f <- session$userData$track
  if (is.function(f)) tryCatch(f(event, target, detail), error = function(e) NULL)
  invisible()
}

# ── Plots for the Usage tab (aggregates only, built when the tab is opened) ──
USAGE_FEATURES <- "
  CASE
    WHEN event = 'watershed'                                      THEN 'Select a watershed'
    WHEN event = 'report_run'                                     THEN 'Run a report'
    WHEN event = 'export' AND target LIKE 'seekocat%'             THEN 'Seek-o-cat: download (csv / zip)'
    WHEN event = 'export' AND target LIKE 'seeko-%'               THEN 'Seek-o-cat: download (csv / zip)'
    WHEN event = 'export'                                         THEN 'Download (report / data)'
    WHEN event = 'seekocat_open' OR (event = 'page' AND target = 'seekocat') THEN 'Seek-o-cat: open tab'
    WHEN event = 'seekocat_search'                                THEN 'Seek-o-cat: search'
    WHEN event = 'seekocat_link'                                  THEN 'Seek-o-cat: open report / file'
    WHEN event IN ('seekocat_pin', 'seekocat_point') OR (event = 'map_view' AND target = 'seeko') THEN 'Seek-o-cat: map'
    WHEN event = 'input' AND target LIKE 'seeko-%'                THEN 'Seek-o-cat: filters'
    WHEN event = 'profile'                                        THEN 'Profile Tool'
    WHEN event = 'xsection'                                       THEN 'Groundwater cross-section'
    WHEN event = 'input' AND target = 'gwxs-mode'                 THEN 'Groundwater tool on'
    WHEN event = 'wlmap' OR target = 'wlmap-mode'                 THEN 'Water licences tool'
    WHEN target IN ('lidar-master-chk', 'lidar-years', 'lidar-info') THEN 'Lidar'
    WHEN target LIKE 'snow%'                                      THEN 'Snow'
    WHEN target LIKE 'stn%'                                       THEN 'Stations'
    WHEN target LIKE 's2-%'                                       THEN 'Satellite timelapse'
    WHEN target = 'map_pdf'                                       THEN 'Export map PDF'
    WHEN target = 'map_fullscreen'                                THEN 'Full screen'
    WHEN event IN ('layer_on', 'basemap')                         THEN 'Layer control'
    WHEN event IN ('guide_open', 'guide_click')                   THEN 'How-to guide'
    WHEN event = 'input' AND target = 'psql_zoom_to_name'         THEN 'Search by name'
  END"

make_usage_event_plots <- function(days = 90) {
  if (!usage_events_ready) return(NULL)
  since <- format(Sys.time() - days * 86400, "%Y-%m-%d")
  feat <- dbGetQuery(conn, paste0("
    WITH f AS (SELECT session_token, ", USAGE_FEATURES, " AS feature
               FROM usage_events WHERE ts >= $1)
    SELECT feature, count(DISTINCT session_token)::int AS sessions,
           (SELECT count(DISTINCT session_token) FROM usage_events WHERE ts >= $1)::int AS total
    FROM f WHERE feature IS NOT NULL GROUP BY feature"), params = list(since))
  daily <- dbGetQuery(conn, "
    SELECT (ts AT TIME ZONE 'America/Vancouver')::date AS date, event, count(*)::int AS n
    FROM usage_events WHERE ts >= $1 AND event NOT IN ('tab_hidden', 'tab_visible')
    GROUP BY 1, 2", params = list(since))
  top <- dbGetQuery(conn, "
    SELECT event || ': ' || coalesce(nullif(target, ''), '-') AS action, count(*)::int AS n,
           count(DISTINCT session_token)::int AS sessions
    FROM usage_events WHERE ts >= $1 AND event IN ('input', 'click', 'control', 'layer_on', 'basemap', 'export')
    GROUP BY 1 ORDER BY sessions DESC LIMIT 30", params = list(since))
  # Seek-o-cat: what people search for (and which searches find nothing), and which reports they open
  seeko_q <- dbGetQuery(conn, "
    SELECT coalesce(nullif(lower(trim(target)), ''), 'author: ' || lower(trim(detail->>'author'))) AS search,
           count(DISTINCT session_token)::int AS sessions,
           bool_or((detail->>'n')::int = 0) AS no_results
    FROM usage_events WHERE ts >= $1 AND event = 'seekocat_search'
    GROUP BY 1 ORDER BY sessions DESC, 1 LIMIT 25", params = list(since))
  seeko_r <- tryCatch(dbGetQuery(conn, "
    SELECT e.target AS report_id, left(coalesce(r.title, ''), 60) AS title,
           count(DISTINCT e.session_token)::int AS sessions,
           count(*) FILTER (WHERE e.detail->>'kind' = 'file')::int AS files
    FROM usage_events e
    LEFT JOIN ecocat_reports r ON r.report_id::text = e.target
    WHERE e.ts >= $1 AND e.event = 'seekocat_link' AND e.target <> ''
    GROUP BY 1, 2 ORDER BY sessions DESC LIMIT 25", params = list(since)),
    error = function(e) NULL)   # ecocat_reports missing: functions_sync/load_ecocat.R not run yet
  # ...and the latest of each (last time each search / report was seen), newest first
  seeko_q_recent <- dbGetQuery(conn, "
    SELECT coalesce(nullif(lower(trim(target)), ''), 'author: ' || lower(trim(detail->>'author'))) AS search,
           max(ts) AS last, count(DISTINCT session_token)::int AS sessions,
           bool_or((detail->>'n')::int = 0) AS no_results
    FROM usage_events WHERE ts >= $1 AND event = 'seekocat_search'
    GROUP BY 1 ORDER BY last DESC LIMIT 25", params = list(since))
  seeko_r_recent <- tryCatch(dbGetQuery(conn, "
    SELECT e.target AS report_id, left(coalesce(r.title, ''), 60) AS title,
           max(e.ts) AS last, count(DISTINCT e.session_token)::int AS sessions
    FROM usage_events e
    LEFT JOIN ecocat_reports r ON r.report_id::text = e.target
    WHERE e.ts >= $1 AND e.event = 'seekocat_link' AND e.target <> ''
    GROUP BY 1, 2 ORDER BY last DESC LIMIT 25", params = list(since)),
    error = function(e) NULL)
  when <- function(t) format(t, "%b %d %H:%M", tz = "America/Vancouver")

  sub <- sprintf("Last %d days", days)
  list(
    features = if (nrow(feat)) ggplot(feat, aes(sessions / total, reorder(feature, sessions),
                                               text = paste0("<b>", feature, "</b><br>", sessions, " of ", total, " sessions (", round(100 * sessions / total), "%)"))) +
      geom_col(fill = "steelblue") +
      geom_text(aes(x = sessions / total + 0.03, label = sessions), size = 3.5) +
      scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.12))) +
      theme_bw() + labs(x = "Share of sessions", y = "", title = "Features used", subtitle = sub),
    daily = if (nrow(daily)) ggplot(daily, aes(date, n, fill = event,
                                            text = paste0(format(date, "%a %b %d"), "<br>", event, ": ", n))) + geom_col() +
      theme_bw() + labs(x = "", y = "Events", fill = "", title = "Activity per day", subtitle = sub),
    top = if (nrow(top)) ggplot(top, aes(sessions, reorder(action, sessions),
                                        text = paste0("<b>", action, "</b><br>", sessions, " sessions, ", n, " times"))) +
      geom_col(fill = "grey40") + theme_bw() +
      labs(x = "Sessions", y = "", title = "Most used controls", subtitle = sub),
    seeko_searches = if (nrow(seeko_q)) ggplot(seeko_q, aes(sessions, reorder(substr(search, 1, 50), sessions),
                                                            fill = ifelse(no_results, "No results", "Found reports"),
                                                            text = paste0("<b>", search, "</b><br>", sessions, " sessions",
                                                                          ifelse(no_results, "<br>no results", "")))) +
      geom_col() + scale_fill_manual(values = c("Found reports" = "steelblue", "No results" = "#d62728")) +
      theme_bw() + labs(x = "Sessions", y = "", fill = "", title = "Seek-o-cat: top searches", subtitle = sub),
    seeko_reports = if (!is.null(seeko_r) && nrow(seeko_r)) ggplot(seeko_r, aes(sessions, reorder(paste0(report_id, "  ", title), sessions),
                                                                                 text = paste0("<b>", report_id, "</b> ", title, "<br>", sessions, " sessions, ", files, " file opens"))) +
      geom_col(fill = "#0b6a88") + theme_bw() +
      labs(x = "Sessions", y = "", title = "Seek-o-cat: most opened reports (report page or files)", subtitle = sub),
    seeko_searches_recent = if (nrow(seeko_q_recent)) ggplot(seeko_q_recent, aes(last, reorder(substr(search, 1, 50), as.numeric(last)),
                                                                                 colour = ifelse(no_results, "No results", "Found reports"),
                                                                                 text = paste0("<b>", search, "</b><br>last: ", when(last), "<br>",
                                                                                               sessions, " sessions", ifelse(no_results, "<br>no results", "")))) +
      geom_point(size = 3) + scale_colour_manual(values = c("Found reports" = "steelblue", "No results" = "#d62728")) +
      theme_bw() + labs(x = "Last searched", y = "", colour = "", title = "Seek-o-cat: most recent searches", subtitle = sub),
    seeko_reports_recent = if (!is.null(seeko_r_recent) && nrow(seeko_r_recent)) ggplot(seeko_r_recent, aes(last, reorder(paste0(report_id, "  ", title), as.numeric(last)),
                                                                                                           text = paste0("<b>", report_id, "</b> ", title, "<br>last: ", when(last),
                                                                                                                         "<br>", sessions, " sessions"))) +
      geom_point(size = 3, colour = "#0b6a88") + theme_bw() +
      labs(x = "Last opened", y = "", title = "Seek-o-cat: most recently opened reports", subtitle = sub))
}
