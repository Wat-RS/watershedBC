# ── Seek-o-cat ──────────────────────────────────────────────────────────────
# Search, map and bulk-download reports from the BC Ecological Reports Catalogue (EcoCat).
# Ported from the stand-alone SeekoCat app. Data come from the ecocat_reports table, built and
# refreshed by functions_sync/load_ecocat.R.
#
#   seeko_ui(id)                  the tab's contents
#   seeko_server(id, active)      `active` is a reactive that is TRUE while the tab is shown.
#                                 Nothing is read from the database until the tab is first opened.
#
# The report table (~50,000 rows, without the search text) is read once per R process and shared
# by all sessions for SEEKO_CACHE_HOURS. Keyword search runs in PostgreSQL on
# ecocat_reports.search_text (title, descriptions, author, date and attached file names).

SEEKO_CACHE_HOURS <- 12
SEEKO_MAX_BULK_REPORTS <- 100   # most reports allowed in one zip
SEEKO_MAX_BULK_MB <- 500        # once a zip's files reach this size, the remaining reports are skipped
SEEKO_REPORT_URL <- "https://a100.gov.bc.ca/pub/acat/public/viewReport.do?reportId="
SEEKO_DOCUMENTS_URL <- "https://a100.gov.bc.ca/pub/acat/documents"

seeko_cache <- new.env()

# ── Data ────────────────────────────────────────────────────────────────────

# The report table with the html cells the app shows, sorted newest first. Reports with only an
# estimated year sort at the start of that year (after the dated ones); undated reports come last.
seeko_load <- function(con = conn) {
  if (!is.null(seeko_cache$data) &&
      difftime(Sys.time(), seeko_cache$loaded_at, units = "hours") < SEEKO_CACHE_HOURS)
    return(seeko_cache$data)

  r <- DBI::dbGetQuery(con,
    "SELECT report_id, title, author, date_published, date_display, year, year_estimated, year_basis,
            short_description, download_links, n_files, x, y, ecocat_x, ecocat_y, outside_bc
       FROM ecocat_reports")

  sort_date <- ifelse(is.na(r$date_published), sprintf("%04d-00-00", r$year), r$date_published)
  sort_date[is.na(r$year)] <- NA
  r <- r[order(sort_date, decreasing = TRUE, na.last = TRUE), ]
  r$row <- seq_len(nrow(r))   # row id used by the map points and the table's map pins
  rownames(r) <- NULL

  r$search_author <- tolower(ifelse(is.na(r$author), "", r$author))
  r$report_link <- paste0("<a href='", SEEKO_REPORT_URL, r$report_id, "' target='_blank'>", r$report_id, "</a>")
  # reports with many files show "12 files", which expands on click
  r$links_cell <- ifelse(
    r$n_files > 3,
    paste0("<details class='seeko-files'><summary>", r$n_files, " files</summary>", r$download_links, "</details>"),
    r$download_links)
  # map pin: zooms the map to the report (only for reports with coordinates)
  r$zoom_cell <- ifelse(
    is.na(r$x), "",
    paste0("<a href='#' class='seeko-zoom' data-row='", r$row, "' title='Show on map'><i class='fa fa-location-dot'></i></a>"))
  off <- which(r$outside_bc)
  r$zoom_cell[off] <- paste0(
    "<span class='seeko-offmap' title='EcoCat places this report outside BC (",
    round(r$ecocat_y[off], 3), ", ", round(r$ecocat_x[off], 3),
    "), so it is not shown on the map'><i class='fa fa-triangle-exclamation'></i></span>")

  seeko_cache$data <- r
  seeko_cache$loaded_at <- Sys.time()
  r
}

# Splits a query into lower-case terms: words, plus "quoted phrases" kept whole
seeko_terms <- function(query) {
  query <- tolower(trimws(if (is.null(query)) "" else query))
  phrases <- regmatches(query, gregexpr('"[^"]+"', query))[[1]]
  words <- strsplit(gsub('"[^"]*"?', " ", query), "[[:space:]]+")[[1]]
  terms <- trimws(c(gsub('"', "", phrases, fixed = TRUE), words))
  unique(terms[nzchar(terms)])
}

# report_ids whose search text contains every term (NULL = no terms, i.e. everything)
seeko_search_ids <- function(query, con = conn) {
  terms <- seeko_terms(query)
  if (length(terms) == 0) return(NULL)
  patterns <- paste0("%", gsub("([\\\\%_])", "\\\\\\1", terms), "%")   # LIKE escapes \ % _ with a backslash
  where <- paste0("search_text LIKE $", seq_along(patterns), collapse = " AND ")
  DBI::dbGetQuery(con, paste("SELECT report_id FROM ecocat_reports WHERE", where),
                  params = as.list(patterns))$report_id
}

# TRUE where `text` contains every term of `query` (used for the author box, in memory)
seeko_match_all <- function(text, query) {
  terms <- seeko_terms(query)
  if (length(terms) == 0) return(rep(TRUE, length(text)))
  Reduce(`&`, lapply(terms, function(term) grepl(term, text, fixed = TRUE)))
}

# Message the table shows when nothing matches: what was searched, and what to try.
# (DataTables inserts it as HTML, so the user's words are escaped.)
seeko_empty_message <- function(q, in_view, loc, include_undated, years, year_limits) {
  esc <- function(x) htmltools::htmlEscape(trimws(x))
  text <- if (is.null(q$text)) "" else trimws(q$text)
  author <- if (is.null(q$author)) "" else trimws(q$author)
  head <- if (nzchar(text) && nzchar(author)) {
    paste0("No reports match <b>&ldquo;", esc(text), "&rdquo;</b> by <b>&ldquo;", esc(author), "&rdquo;</b>")
  } else if (nzchar(text)) {
    paste0("No reports match <b>&ldquo;", esc(text), "&rdquo;</b>")
  } else if (nzchar(author)) {
    paste0("No reports by <b>&ldquo;", esc(author), "&rdquo;</b>")
  } else {
    "No reports match the filters"
  }
  if (in_view) head <- paste0(head, " in the current map view")

  tips <- c(
    if (in_view) "Zoom out or move the map, or untick <i>Table follows the map view</i>.",
    if (length(seeko_terms(text)) > 1) "Try fewer words: a report must contain every word.",
    if (nzchar(text)) "Try a shorter word: the search matches parts of words (<i>salmon</i> also finds <i>salmonid</i>).",
    if (length(years) == 2 && length(year_limits) == 2 && !identical(as.numeric(years), as.numeric(year_limits)))
      paste0("Widen the year range (now ", years[1], "&ndash;", years[2], ")."),
    if (isFALSE(include_undated)) "Tick <i>Include undated reports</i>.",
    if (!identical(loc, "all") && !in_view) "Set Location to <i>All</i>.")
  paste0("<div class='seeko-empty'><i class='fa fa-magnifying-glass'></i> <b>", head, ".</b>",
         if (length(tips)) paste0("<ul>", paste0("<li>", tips, "</li>", collapse = ""), "</ul>"),
         "</div>")
}

# Plain (non-HTML) table for csv export: links become URLs
seeko_export_table <- function(df) {
  urls <- regmatches(df$download_links, gregexpr("(?<=href=')[^']+", df$download_links, perl = TRUE))
  data.frame(
    report_id = df$report_id,
    title = df$title,
    author = df$author,
    date_published = df$date_published,
    year_estimated = df$year_estimated,
    year_basis = df$year_basis,
    short_description = df$short_description,
    report_url = sprintf("%s%s", SEEKO_REPORT_URL, df$report_id),   # (paste0 would give one row for no reports)
    download_urls = vapply(urls, paste, character(1), collapse = " ; "),
    longitude = df$ecocat_x,   # as given by EcoCat
    latitude = df$ecocat_y,
    location_outside_bc = df$outside_bc)
}

# ── Bulk download ───────────────────────────────────────────────────────────

# Attached files of one report, from its download_links html: data.frame(label, url)
seeko_report_files <- function(html) {
  if (is.na(html) || !nzchar(html)) return(data.frame(label = character(0), url = character(0)))
  pieces <- strsplit(html, "<br>", fixed = TRUE)[[1]]
  urls <- regmatches(pieces, regexpr("(?<=href=')[^']+", pieces, perl = TRUE))
  labels <- trimws(gsub("<[^>]+>", "", pieces[grepl("href='", pieces, fixed = TRUE)]))
  keep <- startsWith(urls, SEEKO_DOCUMENTS_URL)
  data.frame(label = labels[keep], url = urls[keep])
}

# Names that are safe as file / folder names on any system
seeko_safe_name <- function(x, max_chars = 150) {
  x <- gsub("[^A-Za-z0-9._ ()-]+", "_", x)
  x <- gsub("^[ ._]+|[ ._]+$", "", substr(x, 1, max_chars))
  ifelse(nzchar(x), x, "file")
}

# Downloads every file of the reports in `df` into one folder per report under `root`, and writes
# overview.csv (one row per report) and files.csv (one row per file) into `root`.
# Stops downloading once `max_mb` is reached; the files left out are marked in files.csv.
seeko_build_bulk_folder <- function(df, root, progress = function(i, n, title) NULL, max_mb = SEEKO_MAX_BULK_MB) {
  dir.create(root, recursive = TRUE)
  files <- vector("list", nrow(df))
  total_mb <- 0
  for (i in seq_len(nrow(df))) {
    r <- df[i, ]
    progress(i, nrow(df), r$title)
    f <- seeko_report_files(r$download_links)
    if (nrow(f) == 0) next
    folder <- paste0(r$report_id, "_", seeko_safe_name(gsub("[^A-Za-z0-9]+", "_", r$title), 60))
    f$report_id <- r$report_id
    f$folder <- folder
    f$file <- make.unique(seeko_safe_name(basename(utils::URLdecode(f$url))), sep = "_")
    if (total_mb >= max_mb) {
      f$downloaded <- FALSE
      f$size_mb <- NA_real_
      f$note <- paste0("skipped: the ", max_mb, " MB zip limit was reached")
    } else {
      dir.create(file.path(root, folder))
      res <- tryCatch(
        curl::multi_download(utils::URLencode(f$url), file.path(root, folder, f$file), progress = FALSE),
        error = function(e) NULL)
      ok <- if (is.null(res)) rep(FALSE, nrow(f)) else res$success %in% TRUE & res$status_code %in% 200
      unlink(file.path(root, folder, f$file[!ok]))
      f$downloaded <- ok
      f$size_mb <- round(file.size(file.path(root, folder, f$file)) / 1e6, 2)
      f$note <- ifelse(ok, "", "download failed")
      total_mb <- total_mb + sum(f$size_mb, na.rm = TRUE)
    }
    files[[i]] <- f
  }
  files <- do.call(rbind, files)
  if (is.null(files)) files <- data.frame(report_id = integer(0), folder = character(0), label = character(0),
                                          file = character(0), url = character(0), downloaded = logical(0),
                                          size_mb = numeric(0), note = character(0))
  files <- files[, c("report_id", "folder", "label", "file", "url", "downloaded", "size_mb", "note")]

  overview <- seeko_export_table(df)
  per_report <- function(v, fun) vapply(df$report_id, function(id) fun(v[files$report_id == id]), numeric(1))
  overview$folder <- files$folder[match(df$report_id, files$report_id)]
  overview$files_listed <- per_report(files$downloaded, length)
  overview$files_downloaded <- per_report(files$downloaded, sum)
  overview$size_mb <- per_report(files$size_mb, function(s) round(sum(s, na.rm = TRUE), 2))

  utils::write.csv(overview, file.path(root, "overview.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  utils::write.csv(files, file.path(root, "files.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(files)
}

# ── Map helpers ─────────────────────────────────────────────────────────────

# Points only carry a row id + short label; popups are built on click.
# cluster = TRUE groups nearby points into count bubbles that split apart on zoom
seeko_add_points <- function(map, df, cluster = FALSE) {
  df <- df[!is.na(df$x), ]
  if (nrow(df) == 0) return(map)
  addCircleMarkers(
    map, lng = df$x, lat = df$y, layerId = as.character(df$row), group = "reports",
    fillOpacity = 0.8, weight = 0, fillColor = SEEKO_COL_POINT, radius = 7,
    label = paste0(substr(df$title, 1, 40), "..."),
    clusterOptions = if (cluster) markerClusterOptions(chunkedLoading = TRUE))
}

# Map colours: every report, the report under the mouse in the table, ticked reports
SEEKO_COL_POINT <- "#0b6a88"
SEEKO_COL_HOVER <- "#f28e2b"
SEEKO_COL_TICKED <- "#d62728"

# Ticked reports as red points drawn on top of the others (group "ticked")
seeko_add_ticked <- function(map, df) {
  df <- df[!is.na(df$x), ]
  if (nrow(df) == 0) return(map)
  addCircleMarkers(
    map, lng = df$x, lat = df$y, layerId = paste0("t", df$row), group = "ticked",
    fillOpacity = 1, fillColor = SEEKO_COL_TICKED, color = "#ffffff", weight = 1.5, radius = 6,
    label = paste0("Ticked: ", substr(df$title, 1, 40), "..."),
    options = pathOptions(className = "seeko-ticked"))
}

seeko_popup <- function(r) {
  paste0(
    "<b>", htmltools::htmlEscape(r$title), "</b>",
    "<br><b>Date:</b> ", htmltools::htmlEscape(r$date_display),
    "<br><b>Author:</b> ", htmltools::htmlEscape(r$author),
    "<br><b>Report:</b> ", r$report_link,
    "<br><b>Download Links:</b><br> ", r$download_links)
}

# ── UI ──────────────────────────────────────────────────────────────────────

seeko_css <- "
  .seeko-tab { padding-top: 6px; }
  .seeko-tab .seeko-side .shiny-options-group { margin-bottom: 0; }
  .seeko-tab .seeko-go { background-color: var(--watrs-deep); border-color: var(--watrs-dark); color: #fff; }
  .seeko-tab .seeko-go:hover, .seeko-tab .seeko-go:focus { background-color: var(--watrs-dark); color: #fff; }
  .seeko-tab .seeko-side { background-color: #f3f8fa; border: 1px solid rgba(11, 106, 136, 0.25);
                           border-top: 3px solid var(--watrs-deep); border-radius: 6px;
                           padding: 14px 14px 8px 14px; margin-bottom: 12px; }
  .seeko-tab .seeko-side div.caption-box { background: #fff; }
  .seeko-tab .seeko-side h4 { margin-top: 0; }
  .seeko-tab .seeko-side h5 { margin: 14px 0 6px 0; padding-top: 10px; font-size: 14px;
                              border-top: 1px solid rgba(11, 106, 136, 0.2); }
  .seeko-tab .seeko-side .form-group { margin-bottom: 10px; }
  .seeko-tab .seeko-side .checkbox { margin-top: 0; margin-bottom: 6px; }
  .seeko-tab .seeko-hint { font-size: 11px; color: var(--watrs-mute); margin: -6px 0 8px 0; }
  .seeko-tab .seeko-count { font-weight: 600; margin-top: 12px; }
  .seeko-tab .seeko-side .shiny-download-link { display: block; width: 100%; margin-bottom: 6px;
                                                font-size: 12px; text-align: left; }
  .seeko-tab .irs--shiny .irs-bar { background: var(--watrs-deep); border-color: var(--watrs-deep); }
  .seeko-tab .irs--shiny .irs-from, .seeko-tab .irs--shiny .irs-to,
  .seeko-tab .irs--shiny .irs-single { background: var(--watrs-deep); }
  .seeko-tab .seeko-bulk-btns .btn { font-size: 12px; margin: 0 4px 6px 0; }
  .seeko-tab .seeko-bulk-status { font-size: 12px; margin-bottom: 6px; }
  .seeko-tab .seeko-bulk-ui { min-height: 84px; }   /* keeps the table from jumping when the first box is ticked */
  .seeko-tab .seeko-table { font-size: 80%; }
  .seeko-tab table.dataTable thead th { color: var(--watrs-dark); }
  /* checkbox column: ticked when the row is selected */
  .seeko-tab table.dataTable td.select-box { text-align: center; cursor: pointer; }
  .seeko-tab table.dataTable td.select-box::before { content: '\\2610'; font-size: 18px; color: var(--watrs-mute); }
  .seeko-tab table.dataTable tr.selected td.select-box::before { content: '\\2611'; color: var(--watrs-deep); }
  .seeko-tab table.dataTable tbody tr.selected > td { background-color: var(--watrs-ice) !important;
                                                      box-shadow: none !important; color: inherit !important; }
  .seeko-tab table.dataTable tbody tr.selected a { color: var(--watrs-deep) !important; }
  .seeko-tab table.dataTable td.zoom-cell { text-align: center; font-size: 15px; padding: 0; }
  .seeko-tab table.dataTable td.zoom-cell a { display: block; padding: 10px 8px; }   /* whole cell is the click target */
  .seeko-tab table.dataTable td.zoom-cell .seeko-offmap { color: #b8860b; cursor: help; font-size: 13px; }
  .seeko-tab details.seeko-files > summary { cursor: pointer; color: var(--watrs-deep); font-weight: 600; }
  /* no results: a friendly box instead of a bare line (the empty row has no tick box) */
  .seeko-tab table.dataTable td.dataTables_empty { padding: 0; background: none !important; }
  .seeko-tab table.dataTable td.dataTables_empty::before { content: none !important; }
  .seeko-tab .seeko-empty { text-align: left; margin: 14px 0; padding: 14px 18px; font-size: 13px; line-height: 1.5;
                            background: #f3f8fa; border: 1px solid rgba(11, 106, 136, 0.25);
                            border-left: 4px solid var(--watrs-deep); border-radius: 6px; color: var(--watrs-slate); }
  .seeko-tab .seeko-empty .fa { color: var(--watrs-deep); margin-right: 4px; }
  .seeko-tab .seeko-empty ul { margin: 8px 0 0 0; padding-left: 20px; }
  .seeko-tab .seeko-empty li { margin-bottom: 2px; }
  .seeko-tab .seeko-split { display: none; }
  .seeko-tab .seeko-map { height: 480px; }

  /* DESKTOP: three panes filling the window (search | map over table). The bars between them
     are dragged to resize; the search pane folds away. Sizes are set by seeko_layout_js. */
  @media (min-width: 768px) {
    .seeko-tab .seeko-layout { display: flex; align-items: stretch; height: calc(100vh - 130px); min-height: 480px; }
    .seeko-tab .seeko-side-pane { flex: none; width: 340px; overflow-y: auto; overflow-x: hidden; }
    .seeko-tab .seeko-side-pane .seeko-side { margin-bottom: 0; min-height: 100%; }
    .seeko-tab .seeko-layout.seeko-collapsed .seeko-side-pane { display: none; }
    .seeko-tab .seeko-main { flex: 1 1 0; min-width: 0; display: flex; flex-direction: column; }
    .seeko-tab .seeko-map { flex: none; height: 45%; }
    .seeko-tab .seeko-table-pane { flex: 1 1 0; min-height: 0; overflow: auto;
                                   border: 1px solid rgba(11, 106, 136, 0.25); border-radius: 6px; padding: 6px 8px; }
    /* column headings stay in sight while the table scrolls */
    .seeko-tab .seeko-table-pane table.dataTable thead th { position: sticky; top: 0; z-index: 2; background: #fff; }
    .seeko-tab .seeko-split { display: block; flex: none; position: relative; touch-action: none; user-select: none; }
    .seeko-tab .seeko-split::after { content: ''; position: absolute; border-radius: 2px;
                                     background: rgba(11, 106, 136, 0.3); transition: background 0.15s; }
    .seeko-tab .seeko-split:hover::after, .seeko-tab .seeko-split.seeko-dragging::after { background: var(--watrs-deep); }
    .seeko-tab .seeko-split-v { width: 18px; cursor: col-resize; }
    .seeko-tab .seeko-split-v::after { left: 7px; width: 4px; top: 50%; height: 48px; margin-top: -24px; }
    .seeko-tab .seeko-split-h { height: 14px; cursor: row-resize; }
    .seeko-tab .seeko-split-h::after { top: 5px; height: 4px; left: 50%; width: 48px; margin-left: -24px; }
    .seeko-tab .seeko-layout.seeko-collapsed .seeko-split-v { cursor: default; }
    .seeko-tab .seeko-layout.seeko-collapsed .seeko-split-v::after { display: none; }
    .seeko-tab .seeko-collapse { position: absolute; top: 0; left: 1px; width: 16px; height: 44px; padding: 0;
                                 border: 1px solid rgba(11, 106, 136, 0.35); border-radius: 4px; background: #fff;
                                 color: var(--watrs-deep); font-size: 10px; line-height: 1; cursor: pointer; }
    .seeko-tab .seeko-collapse:hover, .seeko-tab .seeko-collapse:focus { background: var(--watrs-deep); color: #fff; }
    .seeko-tab .seeko-layout.seeko-collapsed .seeko-collapse .fa { transform: rotate(180deg); }
    body.seeko-resizing { user-select: none; }
    body.seeko-resizing .seeko-map { pointer-events: none; }   /* the map must not swallow the drag */
  }

  /* PHONES: each report is a card (title, then tick / pin / id / date, author, description, files) */
  @media (max-width: 767px) {
    .seeko-tab .seeko-desktop { display: none; }
    .seeko-tab .seeko-layout { height: auto !important; }
    .seeko-tab .seeko-side-pane { width: auto !important; }
    .seeko-tab .seeko-map { height: 360px !important; margin-bottom: 12px; }
    .seeko-tab .seeko-table { font-size: 13px; }
    .seeko-tab .seeko-table .dataTables_length, .seeko-tab .seeko-table .dataTables_filter { float: none; text-align: left; }
    .seeko-tab .seeko-table table.dataTable, .seeko-tab .seeko-table table.dataTable tbody { display: block; width: 100% !important; }
    .seeko-tab .seeko-table table.dataTable thead { display: none; }
    .seeko-tab .seeko-table table.dataTable tbody tr {
      display: grid; grid-template-columns: 30px 30px auto 1fr; column-gap: 6px; align-items: center;
      grid-template-areas: 'title title title title' 'tick pin id date' 'author author author author'
                           'descr descr descr descr' 'files files files files';
      padding: 10px 8px; border-bottom: 1px solid rgba(11, 106, 136, 0.2); }
    .seeko-tab .seeko-table table.dataTable tbody td { display: block; width: auto !important; padding: 2px 0; border: 0;
                                                       min-width: 0; overflow-wrap: anywhere; }
    .seeko-tab .seeko-table table.dataTable tbody td:empty:not(.select-box) { display: none; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(1) { grid-area: tick; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(2) { grid-area: pin; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(2) a { padding: 4px 0; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(3) { grid-area: id; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(3)::before { content: 'Report '; color: var(--watrs-mute); }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(4) { grid-area: author; color: var(--watrs-mute); }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(5) { grid-area: date; text-align: right; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(6) { grid-area: title; font-weight: 600; font-size: 14px;
                                                                    color: var(--watrs-dark); }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(7) { grid-area: descr; }
    .seeko-tab .seeko-table table.dataTable tbody td:nth-child(8) { grid-area: files; }
    .seeko-tab .seeko-table table.dataTable tbody td.dataTables_empty { grid-area: auto; grid-column: 1 / -1; }
  }"

# Desktop pane layout: fits the panes to the window, drags the two bars (search | map+table and
# map | table), and folds the search pane away. Sizes and the folded state are remembered in the
# browser (localStorage). Double-clicking a bar puts its pane back to the default size.
seeko_layout_js <- "
$(function() {
  var store = function(key, value) {
    try {
      if (value === undefined) return window.localStorage.getItem('seeko.' + key);
      if (value === null) window.localStorage.removeItem('seeko.' + key);
      else window.localStorage.setItem('seeko.' + key, value);
    } catch (e) {}
    return null;
  };
  var desktop = function() { return window.matchMedia('(min-width: 768px)').matches; };
  var clamp = function(v, lo, hi) { return Math.max(lo, Math.min(Math.max(lo, hi), v)); };

  $('.seeko-layout').each(function() {
    var layout = this;
    var side = layout.querySelector('.seeko-side-pane');
    var main = layout.querySelector('.seeko-main');
    var map = layout.querySelector('.seeko-map');
    var button = layout.querySelector('.seeko-collapse');

    // the panes fill the window below the navbar (the page footer stays one scroll away)
    var fit = function() {
      if (!desktop()) { layout.style.height = ''; return; }
      var r = layout.getBoundingClientRect();
      if (!r.width) return;   // tab not shown
      layout.style.height = Math.max(480, window.innerHeight - (r.top + window.scrollY) - 10) + 'px';
    };
    var setSide = function(w) { side.style.width = clamp(w, 220, layout.clientWidth - 320) + 'px'; };
    var setMap = function(h) { map.style.height = clamp(h, 120, main.clientHeight - 160) + 'px'; };
    var setCollapsed = function(on) {
      layout.classList.toggle('seeko-collapsed', on);
      button.title = on ? 'Show the search panel' : 'Hide the search panel';
      button.setAttribute('aria-expanded', on ? 'false' : 'true');
      $(side).trigger(on ? 'hidden' : 'shown');   // tells Shiny to (stop) updating the outputs inside
    };

    // saved sizes are applied once the tab is first shown (the panes have no size before that),
    // and re-clamped whenever the window changes size
    var restored = false;
    var refit = function() {
      fit();
      if (!desktop() || !layout.clientWidth) return;
      if (!restored) {
        restored = true;
        if (store('sideW')) side.style.width = store('sideW') + 'px';
        if (store('mapH')) map.style.height = store('mapH') + 'px';
      }
      if (side.style.width) setSide(parseFloat(side.style.width));
      if (map.style.height) setMap(parseFloat(map.style.height));
    };
    setCollapsed(store('collapsed') === '1');
    $(window).on('resize', refit);
    if (window.ResizeObserver) new ResizeObserver(refit).observe(layout);
    $(document).on('shown.bs.tab', refit);
    refit();

    button.addEventListener('click', function() {
      var on = !layout.classList.contains('seeko-collapsed');
      setCollapsed(on);
      store('collapsed', on ? '1' : null);
    });
    button.addEventListener('pointerdown', function(e) { e.stopPropagation(); });

    var drag = function(bar, start, move, save, reset) {
      bar.addEventListener('pointerdown', function(e) {
        if (e.button !== 0 || !desktop()) return;
        if (bar.classList.contains('seeko-split-v') && layout.classList.contains('seeko-collapsed')) return;
        e.preventDefault();
        var from = start(), x0 = e.clientX, y0 = e.clientY;
        bar.setPointerCapture(e.pointerId);
        bar.classList.add('seeko-dragging');
        document.body.classList.add('seeko-resizing');
        var onMove = function(ev) { move(from, ev.clientX - x0, ev.clientY - y0); };
        var onUp = function() {
          bar.removeEventListener('pointermove', onMove);
          bar.removeEventListener('pointerup', onUp);
          bar.removeEventListener('pointercancel', onUp);
          bar.classList.remove('seeko-dragging');
          document.body.classList.remove('seeko-resizing');
          save();
        };
        bar.addEventListener('pointermove', onMove);
        bar.addEventListener('pointerup', onUp);
        bar.addEventListener('pointercancel', onUp);
      });
      bar.addEventListener('dblclick', function(e) { if (e.target === bar) reset(); });
    };
    drag(layout.querySelector('.seeko-split-v'),
         function() { return side.getBoundingClientRect().width; },
         function(from, dx) { setSide(from + dx); },
         function() { store('sideW', Math.round(parseFloat(side.style.width))); },
         function() { side.style.width = ''; store('sideW', null); });
    drag(layout.querySelector('.seeko-split-h'),
         function() { return map.getBoundingClientRect().height; },
         function(from, dx, dy) { setMap(from + dy); },
         function() { store('mapH', Math.round(parseFloat(map.style.height))); },
         function() { map.style.height = ''; store('mapH', null); });
  });
});"

seeko_ui <- function(id) {
  ns <- NS(id)
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  div(class = "seeko-tab",
    tags$head(
      tags$style(HTML(seeko_css)),
      tags$script(HTML(seeko_layout_js)),
      # Enter in either search box runs the search straight away
      tags$script(HTML(sprintf(
        "$(document).on('keydown', '#%s, #%s', function(e) {
           if (e.key === 'Enter') { $(this).trigger('change'); $('#%s').click(); }
         });", ns("sel_search"), ns("sel_search_auth"), ns("sel_search_go"))))),
    div(class = "seeko-layout",
      # LEFT: search, filters, counts, export (scrolls on its own; folds away with the button on the bar)
      div(class = "seeko-side-pane", div(class = "seeko-side",
        h4("Search EcoCat reports"),
        textInput(ns("sel_search"), "Keywords, authors, year, etc.", value = "", width = "100%"),
        div(class = "seeko-hint", "Results update as you type. Finds reports with all the words; use \"quotes\" for an exact phrase."),
        textInput(ns("sel_search_auth"), "Author", value = "", width = "100%"),
        actionButton(ns("sel_search_go"), "Search", icon = icon("magnifying-glass"), width = "100%", class = "seeko-go"),

        h5("Filters"),
        sliderInput(ns("year_range"), "Year", min = 1900, max = this_year, value = c(1900, this_year),
                    step = 1, sep = "", width = "100%"),
        checkboxInput(ns("include_undated"), "Include undated reports", value = TRUE),
        radioButtons(ns("loc_filter"), "Location", inline = TRUE,
                     choices = c("All" = "all", "On the map" = "map", "No location" = "none"), selected = "all"),
        checkboxInput(ns("area_only"), "Table follows the map view", value = FALSE),
        div(class = "seeko-hint", "When ticked, panning or zooming the map filters the table (reports with a location only)."),

        div(class = "seeko-count", textOutput(ns("count"))),
        div(class = "caption-box", textOutput(ns("map_note"), inline = TRUE)),
        downloadButton(ns("export_filtered"), "Export current results (.csv)"),
        downloadButton(ns("export_all"), "Export all reports (.csv)"),
        radioButtons(ns("point_mode"), "Map points", inline = TRUE,
                     choices = c("Show all points" = "all", "Group points" = "group"), selected = "all"),
        h5("Bulk download"),
        div(class = "seeko-bulk-btns",
            actionButton(ns("bulk_select_all"), "Tick all results"),
            actionButton(ns("bulk_clear"), "Clear ticks")),
        div(class = "seeko-bulk-ui", uiOutput(ns("bulk_ui"))))),

      # bar between the search pane and the rest: drag to resize, button folds the search pane away
      div(class = "seeko-split seeko-split-v", title = "Drag to resize",
          tags$button(type = "button", class = "seeko-collapse", title = "Hide the search panel",
                      `aria-label` = "Hide or show the search panel", icon("chevron-left"))),

      # RIGHT: map over table, with a bar between them to drag; the table scrolls in its own pane
      div(class = "seeko-main",
        uiOutput(ns("status")),
        div(class = "seeko-map", leafletOutput(ns("map_reports"), height = "100%")),
        div(class = "seeko-split seeko-split-h", title = "Drag to resize"),
        div(class = "seeko-table-pane",
          div(class = "seeko-hint", style = "margin: 0 0 6px 0;",
              "The pin beside a report shows it on the map."),
          div(class = "seeko-table", DT::DTOutput(ns("report_table")) %>% withSpinner(color = "steelblue")),
          div(class = "seeko-hint", style = "margin-top: 10px;",
              HTML("Seek-o-cat searches reports from the BC
                    <a href='https://a100.gov.bc.ca/pub/acat/public/welcome.do' target='_blank'>Ecological Reports Catalogue (EcoCat)</a>.
                    Dates marked ~ are estimated; always check the report itself."))))))
}

# ── Server ──────────────────────────────────────────────────────────────────

seeko_server <- function(id, active = reactive(TRUE)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # DATA: read when the tab is first opened
    dat <- reactiveVal(NULL)
    load_error <- reactiveVal(NULL)
    observeEvent(active(), {
      if (!isTRUE(active()) || !is.null(dat())) return()
      t0 <- Sys.time()
      r <- tryCatch(seeko_load(), error = function(e) {
        load_error(conditionMessage(e))
        track_event(session, "seekocat_error", "load", list(message = substr(conditionMessage(e), 1, 300)))
        NULL
      })
      if (is.null(r)) return()
      dat(r)
      lim <- range(r$year, na.rm = TRUE)
      updateSliderInput(session, "year_range", min = lim[1], max = lim[2], value = lim)
      # load_s: seconds to get the table (near 0 when it came from the shared cache)
      track_event(session, "seekocat_open", "", list(reports = nrow(r),
                                                     load_s = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)))
    })

    year_limits <- reactive(range(req(dat())$year, na.rm = TRUE))

    output$status <- renderUI({
      if (is.null(load_error())) return(NULL)
      div(class = "alert alert-warning",
          "The EcoCat report table could not be loaded (", load_error(), "). ",
          "It is built by functions_sync/load_ecocat.R.")
    })

    # SEARCH STATE: the search runs as you type (after a short pause), or straight away on
    # Search / Enter; the filters apply as they are changed
    query <- reactiveVal(list(text = "", author = ""))
    area <- reactiveVal(NULL)   # map bounds to search within, or NULL for everywhere
    year_range <- debounce(reactive(input$year_range), 400)
    typed <- debounce(reactive(list(text = input$sel_search, author = input$sel_search_auth)), 500)
    observeEvent(typed(), ignoreInit = TRUE, {
      if (!identical(typed(), query())) query(typed())
    })
    map_bounds <- debounce(reactive(input$map_reports_bounds), 400)

    observeEvent(input$sel_search_go, {
      query(list(text = input$sel_search, author = input$sel_search_auth))
      if (isTRUE(input$area_only)) area(input$map_reports_bounds)
    })

    # with "current map view" ticked, the results follow the map as it is moved or zoomed
    observeEvent(map_bounds(), {
      if (isTRUE(input$area_only)) area(map_bounds())
    })
    observeEvent(input$area_only, ignoreInit = TRUE, {
      area(if (isTRUE(input$area_only)) input$map_reports_bounds else NULL)
      # only reports with a location can be in the map view, so Location follows
      if (isTRUE(input$area_only) && !identical(input$loc_filter, "map"))
        updateRadioButtons(session, "loc_filter", selected = "map")
    })
    # ...and choosing "All" or "No location" switches the map-view filter off again
    observeEvent(input$loc_filter, ignoreInit = TRUE, {
      if (!identical(input$loc_filter, "map") && isTRUE(input$area_only))
        updateCheckboxInput(session, "area_only", value = FALSE)
    })

    # keyword search runs in the database, only when the keywords change
    text_ids <- reactive({
      req(dat())
      tryCatch(seeko_search_ids(query()$text), error = function(e) {
        showNotification(paste("Search failed:", conditionMessage(e)), type = "error")
        integer(0)
      })
    })

    # every filter except the map view: these are the points drawn on the map
    matched <- reactive({
      reports <- req(dat())
      ids <- text_ids()
      keep <- if (is.null(ids)) rep(TRUE, nrow(reports)) else reports$report_id %in% ids
      keep <- keep & seeko_match_all(reports$search_author, query()$author)

      years <- year_range()
      if (!is.null(years)) {
        in_range <- !is.na(reports$year) & reports$year >= years[1] & reports$year <= years[2]
        keep <- keep & (in_range | (is.na(reports$year) & !isFALSE(input$include_undated)))
      }

      if (identical(input$loc_filter, "map")) keep <- keep & !is.na(reports$x)
      if (identical(input$loc_filter, "none")) keep <- keep & is.na(reports$x)
      reports[keep, ]
    })

    # ...and the map view on top: these are the reports in the table (live as the map moves)
    filtered_data <- reactive({
      df <- matched()
      bounds <- area()
      if (is.null(bounds)) return(df)
      df[!is.na(df$x) & df$x >= bounds$west & df$x <= bounds$east &
           df$y >= bounds$south & df$y <= bounds$north, ]
    })

    # USAGE LOG (functions_monitoring/usage_events.R). The browser tracker (www/js/track.js) logs
    # filter changes, clicks on report / file links and the map view; the events here are the
    # ones only the server can describe well.
    # One event per finished search: the query has to stay the same for 2 s, so typing
    # "bull trout" logs "bull trout" and not "bull", "bull t", ...
    settled_query <- debounce(query, 2000)
    observeEvent(settled_query(), ignoreInit = TRUE, {
      q <- settled_query()
      if (!nzchar(trimws(q$text)) && !nzchar(trimws(q$author))) return()
      years <- isolate(input$year_range)
      track_event(session, "seekocat_search", substr(trimws(q$text), 1, 200),
                  list(author = substr(trimws(q$author), 1, 100),
                       n = nrow(matched()),                     # reports matching (0 = no results)
                       n_view = if (!is.null(area())) nrow(filtered_data()),
                       years = if (!identical(as.numeric(years), as.numeric(year_limits()))) paste(years, collapse = "-"),
                       loc = input$loc_filter))
    })

    output$count <- renderText({
      n <- format(nrow(filtered_data()), big.mark = ",")
      if (is.null(area())) return(paste0("Number of reports: ", n))
      paste0("Number of reports: ", n, " in the map view (", format(nrow(matched()), big.mark = ","), " match the filters)")
    })

    output$map_note <- renderText({
      n <- nrow(matched())
      n_map <- sum(!is.na(matched()$x))
      paste0("Note: not all reports are on the map. ", n_map, " of these ", n,
             " reports have coordinates and are shown as points; the other ", n - n_map,
             " have no coordinates and are listed in the table only.")
    })

    # EXPORT
    output$export_filtered <- downloadHandler(
      filename = function() paste0("seekocat_results_", Sys.Date(), ".csv"),
      content = function(file) {
        df <- filtered_data()
        shown <- input$report_table_rows_all   # also respect the table's own search box
        if (!is.null(shown)) df <- df[shown, ]
        track_event(session, "export", "seekocat_csv", list(n = nrow(df)))
        utils::write.csv(seeko_export_table(df), file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      })

    output$export_all <- downloadHandler(
      filename = function() paste0("seekocat_all_reports_", Sys.Date(), ".csv"),
      content = function(file) {
        track_event(session, "export", "seekocat_csv_all")
        utils::write.csv(seeko_export_table(req(dat())), file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      })

    # TABLE (server-side processing: only the visible page is sent to the browser)
    table_cols <- c(MAP = "zoom_cell", REPORT_ID = "report_link", AUTHOR = "author", DATE_PUBLISHED = "date_display",
                    TITLE = "title", SHORT_DESCRIPTION = "short_description", DOWNLOAD_LINKS = "links_cell")
    output$report_table <- DT::renderDT({
      df <- filtered_data()
      # first column is the tick box; ticking = selecting the row. Ticks are kept by report id
      # (ticked_ids), so they survive the table being rebuilt when the map moves
      # (rep() and not "": cbind would make one blank row out of an empty result)
      tbl <- cbind(` ` = rep("", nrow(df)), setNames(df[, table_cols], names(table_cols)))
      DT::datatable(
        tbl,
        rownames = FALSE,
        class = "stripe row-border",
        escape = -c(2, 3, 8),   # html columns (not escaped): map pin, report link, file links (title / description are escaped)
        selection = list(mode = "multiple", selected = which(df$report_id %in% isolate(ticked_ids()))),
        options = list(
          paging = TRUE, deferRender = TRUE, pageLength = 100,
          order = list(),
          # no results: say why and what to try, instead of DataTables' "No data available in table"
          language = list(
            emptyTable = seeko_empty_message(isolate(query()), !is.null(isolate(area())), isolate(input$loc_filter),
                                             isolate(input$include_undated), isolate(input$year_range), isolate(year_limits())),
            zeroRecords = "<div class='seeko-empty'><b>Nothing in these results matches the table's search box.</b><br>Clear the box above the table to see them all.</div>",
            info = "Showing _START_ to _END_ of _TOTAL_ reports",
            infoEmpty = "No reports"),
          columnDefs = list(
            list(targets = 0, orderable = FALSE, searchable = FALSE, className = "select-box", width = "24px"),
            list(targets = 1, orderable = FALSE, searchable = FALSE, className = "zoom-cell", width = "24px")),
          # clicking a link or a file list opens it without ticking the row;
          # the map pin asks the server to show that report on the map;
          # hovering a row highlights its point on the map
          drawCallback = DT::JS(sprintf("function() {
            var body = $(this.api().table().body());
            body.find('a, summary').off('click.seeko')
              .on('click.seeko', function(e) {
                e.stopPropagation();
                if ($(this).hasClass('seeko-zoom')) {
                  e.preventDefault();
                  Shiny.setInputValue('%s', $(this).data('row'), {priority: 'event'});
                  document.getElementById('%s').scrollIntoView({behavior: 'smooth', block: 'nearest'});
                }
              });
            var hover = function(tr, on) {
              var row = $(tr).find('a.seeko-zoom').data('row');
              var w = HTMLWidgets.find('#%s');
              var map = w && w.getMap && w.getMap();
              if (row === undefined || !map || !map._seekoHover) return;
              map._seekoHover(row, on);
            };
            body.find('tr').off('.seekohl')
              .on('mouseenter.seekohl', function() { hover(this, true); })
              .on('mouseleave.seekohl', function() { hover(this, false); });
          }", ns("zoom_to"), ns("map_reports"), ns("map_reports")))))
    }, server = TRUE)

    # BULK DOWNLOAD
    table_proxy <- DT::dataTableProxy("report_table")
    # ticked report ids, including ticks on reports that are not in the table right now
    ticked_ids <- reactiveVal(integer(0))
    observeEvent(input$report_table_rows_selected, ignoreNULL = FALSE, {
      df <- isolate(filtered_data())
      idx <- input$report_table_rows_selected
      sel <- df$report_id[idx[idx <= nrow(df)]]
      new <- union(setdiff(ticked_ids(), df$report_id), sel)   # ticks outside the table are kept
      if (!setequal(new, ticked_ids())) ticked_ids(new)
    })
    observeEvent(input$bulk_clear, {
      ticked_ids(integer(0))
      DT::selectRows(table_proxy, NULL)
    })
    observeEvent(input$bulk_select_all, {
      df <- filtered_data()
      n <- length(union(ticked_ids(), df$report_id))
      if (n > SEEKO_MAX_BULK_REPORTS) {
        showNotification(paste0("That would tick ", n, " reports. Narrow the search or the map view to ",
                                SEEKO_MAX_BULK_REPORTS, " or fewer, or tick reports individually."), type = "warning")
      } else {
        ticked_ids(union(ticked_ids(), df$report_id))
        DT::selectRows(table_proxy, seq_len(nrow(df)))
      }
    })

    ticked_reports <- reactive({
      d <- req(dat())
      d[d$report_id %in% ticked_ids(), ]
    })

    output$bulk_ui <- renderUI({
      df <- ticked_reports()
      if (nrow(df) == 0)
        return(div(class = "seeko-bulk-status", "Tick the boxes in the table to choose reports to download together."))
      status <- paste0(nrow(df), " report", if (nrow(df) != 1) "s", " ticked, ", sum(df$n_files), " files.")
      if (nrow(df) > SEEKO_MAX_BULK_REPORTS)
        return(div(class = "seeko-bulk-status", status, " The limit is ", SEEKO_MAX_BULK_REPORTS, " reports per zip."))
      tagList(
        div(class = "seeko-bulk-status", status, " The zip has one folder per report, plus overview.csv and files.csv,",
            " up to about ", SEEKO_MAX_BULK_MB, " MB."),
        downloadButton(ns("bulk_zip"), "Download ticked reports (.zip)"))
    })

    output$bulk_zip <- downloadHandler(
      filename = function() paste0("seekocat_reports_", Sys.Date(), ".zip"),
      contentType = "application/zip",
      content = function(file) {
        df <- utils::head(ticked_reports(), SEEKO_MAX_BULK_REPORTS)
        t0 <- Sys.time()
        root <- file.path(tempfile("seekocat_"), paste0("seekocat_reports_", Sys.Date()))
        on.exit(unlink(dirname(root), recursive = TRUE), add = TRUE)
        files <- withProgress(message = "Downloading reports", value = 0, {
          f <- seeko_build_bulk_folder(df, root, progress = function(i, n, title) {
            setProgress((i - 1) / n, detail = paste0(i, " of ", n, ": ", substr(title, 1, 40)))
          })
          setProgress(1, detail = "Creating zip")
          zip::zip(file, files = basename(root), root = dirname(root))
          f
        })
        left_out <- sum(!files$downloaded)
        track_event(session, "export", "seekocat_zip",
                    list(n = nrow(df), files = nrow(files), left_out = left_out,
                         mb = round(sum(files$size_mb, na.rm = TRUE), 1),
                         seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")))))
        if (left_out > 0)
          showNotification(paste0(left_out, " of ", nrow(files), " files are not in the zip (size limit or failed download). ",
                                  "See files.csv inside the zip."), type = "warning", duration = 15)
      })

    # MAP: drawn once (when the tab is first shown), searches only swap the points
    output$map_reports <- renderLeaflet({
      leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
        addTiles(
          urlTemplate = "https://maps.gov.bc.ca/arcgis/rest/services/province/web_mercator_cache/MapServer/tile/{z}/{y}/{x}",
          attribution = "&copy; Government of British Columbia, DataBC",
          options = tileOptions(maxNativeZoom = 17, maxZoom = 19),
          group = "BC Basemap") %>%
        addProviderTiles("CartoDB.Positron", group = "Light") %>%
        addProviderTiles("Esri.WorldImagery", group = "Satellite") %>%
        addLayersControl(baseGroups = c("BC Basemap", "Light", "Satellite"),
                         options = layersControlOptions(collapsed = TRUE)) %>%
        fitBounds(-139, 48.3, -114, 60) %>%
        htmlwidgets::onRender(sprintf("function(el, x) {
          var map = this;
          // the map pane can be resized (dragged bars, folded search pane): keep the tiles in step
          if (window.ResizeObserver) new ResizeObserver(function() { map.invalidateSize(); }).observe(el);
          // point size grows with zoom: fine dots for the whole province (so dense areas do not
          // merge into one blob), bigger and more opaque ones close up
          var style = function() {
            var z = map.getZoom();
            return { radius: Math.max(1, Math.min(8, 1.2 * Math.pow(1.25, z - 5))),
                     fillOpacity: z < 8 ? 0.55 : 0.85 };
          };
          // ticked points stay big and opaque at every zoom so they can be found
          var apply = function(l, s) {
            if (l.options.className === 'seeko-ticked') { l.setRadius(Math.max(5, s.radius + 3)); return; }
            if (l._seekoHover) return;
            l.setRadius(s.radius); l.setStyle({ fillOpacity: s.fillOpacity });
          };
          map.on('layeradd', function(e) { if (e.layer instanceof L.CircleMarker) apply(e.layer, style()); });
          map.on('zoomend', function() {
            var s = style();
            map.eachLayer(function(l) { if (l instanceof L.CircleMarker) apply(l, s); });
          });
          // hovering a table row highlights its point (called from the table, see drawCallback)
          map._seekoHover = function(row, on) {
            var l = map.layerManager.getLayer('marker', String(row));
            if (!l) return;
            if (on) {
              l._seekoHover = true;
              l.setStyle({ fillColor: '%s', fillOpacity: 1, color: '#ffffff', weight: 2 });
              l.setRadius(Math.max(8, style().radius * 2));
              if (l._map) l.bringToFront();
            } else {
              l._seekoHover = false;
              l.setStyle({ fillColor: '%s', weight: 0 });
              apply(l, style());
            }
          };
        }", SEEKO_COL_HOVER, SEEKO_COL_POINT))
    })

    # points are drawn once the map exists in the browser (it reports its bounds when ready)
    map_ready <- reactiveVal(FALSE)
    observeEvent(input$map_reports_bounds, once = TRUE, map_ready(TRUE))

    # the map shows every point that matches the filters (not only those in view), so moving the
    # map only refilters the table and never redraws the points
    redraw_points <- function(fit) {
      df <- matched()
      df <- df[!is.na(df$x), ]
      map <- leafletProxy("map_reports") %>%
        clearPopups() %>%
        clearGroup("reports") %>%
        clearMarkerClusters() %>%
        seeko_add_points(df, cluster = identical(input$point_mode, "group"))
      if (fit && nrow(df) > 0) fitBounds(map, min(df$x), min(df$y), max(df$x), max(df$y))
      draw_ticked()   # again, so the ticked points stay on top
    }
    # ticked reports in red, on top of the other points
    draw_ticked <- function() {
      leafletProxy("map_reports") %>%
        clearGroup("ticked") %>%
        seeko_add_ticked(ticked_reports())
    }
    observe({
      req(map_ready())
      ticked_reports()
      isolate(draw_ticked())
    })
    # a new search or filter zooms the map to its results (the table then follows the new view)
    observe({
      req(map_ready())
      matched()
      isolate(redraw_points(fit = TRUE))
    })
    observeEvent(input$point_mode, ignoreInit = TRUE, { req(map_ready(), dat()); redraw_points(fit = FALSE) })

    # POPUP: built for the clicked point only
    observeEvent(input$map_reports_marker_click, {
      # ticked points have ids "t<row>"
      r <- req(dat())[suppressWarnings(as.integer(sub("^t", "", input$map_reports_marker_click$id))), ]
      if (nrow(r) != 1 || is.na(r$x)) return()
      track_event(session, "seekocat_point", r$report_id,
                  list(ticked = startsWith(as.character(input$map_reports_marker_click$id), "t")))
      leafletProxy("map_reports") %>%
        clearPopups() %>%
        addPopups(lng = r$x, lat = r$y, popup = seeko_popup(r), options = popupOptions(maxHeight = 300))
    })

    # MAP PIN in a table row: zoom to that report and open its popup
    observeEvent(input$zoom_to, {
      r <- req(dat())[as.integer(input$zoom_to), ]
      if (nrow(r) != 1 || is.na(r$x)) return()
      track_event(session, "seekocat_pin", r$report_id)
      leafletProxy("map_reports") %>%
        clearPopups() %>%
        setView(lng = r$x, lat = r$y, zoom = 12) %>%
        addPopups(lng = r$x, lat = r$y, popup = seeko_popup(r), options = popupOptions(maxHeight = 300))
    })
  })
}
