# ── Live usage (top of the admin Usage tab) ─────────────────────────────────
# LIVE_SESSIONS holds the sessions connected to THIS R process. It's a reactiveVal at the
# top level, so it's shared by every session of the process: a change made by one session
# re-renders the dashboard in the admin's session. If the server runs several R processes
# for the app, each one only sees its own sessions; the "active in the last 5 minutes"
# count from usage_events covers all of them.

LIVE_SESSIONS <- reactiveVal(list())   # token -> list(start, tab, ws, reports)

# Call once in server()
live_session_start <- function(session) {
  token <- session$token
  s <- isolate(LIVE_SESSIONS())
  s[[token]] <- list(start = Sys.time(), tab = "", ws = "", reports = 0L)
  LIVE_SESSIONS(s)
  session$onSessionEnded(function() {
    s <- isolate(LIVE_SESSIONS())
    s[[token]] <- NULL
    LIVE_SESSIONS(s)
  })
}

# Set fields of a session's entry, e.g. live_session_set(session, ws = "Bowron River")
live_session_set <- function(session, ...) {
  token <- session$token
  s <- isolate(LIVE_SESSIONS())
  if (is.null(s[[token]])) return(invisible())
  s[[token]] <- utils::modifyList(s[[token]], list(...))
  LIVE_SESSIONS(s)
  invisible()
}

live_session_bump_reports <- function(session) {
  s <- isolate(LIVE_SESSIONS())[[session$token]]
  if (!is.null(s)) live_session_set(session, reports = s$reports + 1L)
}

# Counts across all processes, from usage_events. "Active" means the browser sent an
# event in the window: an open but idle tab sends nothing, so it isn't counted.
usage_live_counts <- function() {
  if (!usage_events_ready) return(NULL)
  tryCatch(dbGetQuery(conn, "
    WITH day AS (SELECT date_trunc('day', now() AT TIME ZONE 'America/Vancouver')
                        AT TIME ZONE 'America/Vancouver' AS t0)
    SELECT count(DISTINCT session_token) FILTER (WHERE ts >= now() - interval '5 minutes')::int AS active5,
           count(DISTINCT session_token) FILTER (WHERE ts >= now() - interval '1 hour')::int    AS active60,
           count(DISTINCT session_token) FILTER (WHERE ts >= (SELECT t0 FROM day))::int          AS today,
           count(*) FILTER (WHERE event = 'report_run' AND ts >= (SELECT t0 FROM day))::int     AS reports_today
    FROM usage_events WHERE ts >= now() - interval '25 hours'"),
    error = function(e) NULL)
}

usage_tab_labels <- c("watershedBC Prototype" = "Map", seekocat = "Seek-o-cat",
                      guide = "How to use", admin_usage = "Usage")

# The dashboard: four number tiles, then a table of the sessions connected to this process
usage_live_ui <- function(sessions, counts, me) {
  tile <- function(value, label, note = NULL, main = FALSE)
    div(class = paste("usage-tile", if (main) "usage-tile-main"),
        div(class = "usage-tile-value", value),
        div(class = "usage-tile-label", label),
        if (!is.null(note)) div(class = "usage-tile-note", note))
  num <- function(x) if (is.null(x) || is.na(x)) "–" else format(x, big.mark = ",")

  now <- Sys.time()
  rows <- lapply(names(sessions), function(tok) {
    s <- sessions[[tok]]
    mins <- as.numeric(difftime(now, s$start, units = "mins"))
    tags$tr(class = if (identical(tok, me)) "usage-me",
      tags$td(format(s$start, "%H:%M", tz = "America/Vancouver"), if (identical(tok, me)) tags$em(" (you)")),
      tags$td(if (mins < 60) sprintf("%.0f min", mins) else sprintf("%.1f h", mins / 60)),
      tags$td(unname(usage_tab_labels[s$tab]) %|NA|% s$tab),
      tags$td(if (nzchar(s$ws)) s$ws else "–"),
      tags$td(s$reports))
  })
  rows <- rows[order(-vapply(sessions, function(s) as.numeric(s$start), 0))]   # newest first

  tagList(
    div(class = "usage-tiles",
        tile(num(length(sessions)), "Connected now", "this server process", main = TRUE),
        tile(num(counts$active5), "Active in last 5 min", paste0(num(counts$active60), " in the last hour")),
        tile(num(counts$today), "Sessions today", "since midnight, Pacific"),
        tile(num(counts$reports_today), "Reports today")),
    if (length(rows))
      tags$table(class = "table table-condensed usage-live-table",
                 tags$thead(tags$tr(tags$th("Connected at"), tags$th("For"), tags$th("Viewing"),
                                    tags$th("Watershed"), tags$th("Reports"))),
                 tags$tbody(rows)))
}

`%|NA|%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a

# ggplot -> plotly with the ggplot's title and subtitle as a plotly title
usage_plotly <- function(p) {
  if (is.null(p)) return(NULL)
  lab <- p$labels
  title <- lab$title %||% ""
  if (!is.null(lab$subtitle)) title <- paste0(title, "<br><sup>", lab$subtitle, "</sup>")
  p <- p + labs(title = NULL, subtitle = NULL)
  plotly::ggplotly(p, tooltip = "text") %>%
    plotly::layout(title = list(text = title, x = 0, xanchor = "left", font = list(size = 15)),
                   margin = list(t = if (nzchar(title)) 60 else 20)) %>%
    plotly::config(displaylogo = FALSE)
}

# The Usage tab (inserted for an admin after login)
usage_tab_ui <- function() {
  plot <- function(id, h) div(class = "usage-plot", plotly::plotlyOutput(id, height = h) %>% withSpinner(color = "steelblue"))
  div(class = "usage-page",
      tags$style(HTML("
        .usage-page { max-width: 1100px; padding: 10px 15px 40px; }
        .usage-head { display: flex; align-items: center; gap: 12px; margin-bottom: 12px; }
        .usage-head h3 { margin: 0; flex: 1; }
        .usage-updated { color: #777; font-size: 12px; }
        .usage-tiles { display: grid; grid-template-columns: repeat(4, 1fr); gap: 12px; margin-bottom: 12px; }
        .usage-tile { border: 1px solid #dde3e8; border-radius: 6px; padding: 12px 14px; background: #fff; }
        .usage-tile-main { border-color: #0b6a88; background: #f0f7fa; }
        .usage-tile-value { font-size: 30px; font-weight: 600; line-height: 1.1; color: #0b6a88; font-variant-numeric: tabular-nums; }
        .usage-tile-label { font-size: 13px; font-weight: 600; color: #333; margin-top: 4px; }
        .usage-tile-note { font-size: 11px; color: #888; }
        .usage-live-table { font-size: 12px; margin-bottom: 20px; }
        .usage-live-table tr.usage-me td { color: #888; }
        .usage-plot { border-top: 1px solid #eee; padding-top: 10px; margin-top: 10px; }
        @media (max-width: 800px) { .usage-tiles { grid-template-columns: repeat(2, 1fr); } }")),
      div(class = "usage-head",
          tags$h3("Usage"),
          span(class = "usage-updated", textOutput("usage_updated", inline = TRUE)),
          actionButton("usage_refresh", "Refresh", icon = icon("rotate"), class = "btn-default btn-sm")),
      uiOutput("usage_live"),
      plot("usage_visits", 400),
      plot("usage_recent", 750),
      plot("usage_top", 800),
      plot("usage_total", 450),
      plot("usage_features", 500),
      plot("usage_daily", 420),
      plot("usage_controls", 700),
      plot("usage_seeko_searches", 600),
      plot("usage_seeko_searches_recent", 600),
      plot("usage_seeko_reports", 600),
      plot("usage_seeko_reports_recent", 600))
}
