# ── Screenshots for the "How to use" tab ────────────────────────────────────
# Drives the running app in headless Chrome (chromote), takes the screenshots used by
# functions_app/app_13_guide.R and records where each annotated control sits in them.
# Callouts are drawn by the guide page in HTML on top of the images, so the text stays
# sharp and is edited in app_13_guide.R, not here.
#
# Re-run after a change to the interface:
#   1. start the app:  shiny::runApp(port = 7788)            (needs database access)
#   2. in a terminal:  Rscript functions_guide/make_guide_screenshots.R [http://127.0.0.1:7788]
# Writes www/images/guide/*.webp and www/images/guide/guide_shots.json. A full run
# (every report module on McMillan Creek) takes a few minutes.

library(chromote)
library(jsonlite)

app_url <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(app_url)) app_url <- "http://127.0.0.1:7788"
out_dir <- "www/images/guide"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

W <- 1440; H <- 1300
b <- ChromoteSession$new(width = W, height = H)

js <- function(expr) {
  r <- b$Runtime$evaluate(expr, awaitPromise = TRUE, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS error: ", r$exceptionDetails$exception$description %||% expr)
  r$result$value
}
`%||%` <- function(a, b) if (is.null(a)) b else a

wait_for <- function(expr, timeout = 120, what = expr) {
  t0 <- Sys.time()
  repeat {
    if (isTRUE(tryCatch(js(expr), error = function(e) FALSE))) return(invisible(TRUE))
    if (difftime(Sys.time(), t0, units = "secs") > timeout) stop("Timed out waiting for: ", what)
    Sys.sleep(0.5)
  }
}
# Shiny is idle (no busy class, no progress bar; outputs held by req() stay
# marked 'recalculating' forever, so that class can't be used) for `quiet` seconds in a row
wait_idle <- function(timeout = 600, quiet = 2) {
  t0 <- Sys.time(); calm <- 0
  repeat {
    busy <- js("document.documentElement.classList.contains('shiny-busy') ||
                !!document.querySelector('#shiny-notification-panel .progress')")
    calm <- if (isTRUE(busy)) 0 else calm + 0.5
    if (calm >= quiet) return(invisible(TRUE))
    if (difftime(Sys.time(), t0, units = "secs") > timeout) stop("Timed out waiting for the app")
    Sys.sleep(0.5)
  }
}

# Page rectangle of an element. A selector may be prefixed with "fg:" for its .form-group,
# or "label:" for the <label> around an input.
js_el <- "function el(s) {
  if (s.startsWith('fg:'))    { var e = document.querySelector(s.slice(3)); return e && (e.closest('.form-group') || e); }
  if (s.startsWith('label:')) { var e = document.querySelector(s.slice(6)); return e && (e.closest('label') || e); }
  if (s.startsWith('text:'))  { var p = s.slice(5).split('|');
    return [...document.querySelectorAll(p[0])].find(function(x) { return x.textContent.trim().indexOf(p[1]) === 0; }); }
  return document.querySelector(s); }"
rect <- function(sel) {
  js(sprintf("(function(){ %s; var e = el(%s); if (!e) return null; var r = e.getBoundingClientRect();
              if (!r.width) return null;
              return {x: r.left + scrollX, y: r.top + scrollY, w: r.width, h: r.height}; })()",
             js_el, toJSON(sel, auto_unbox = TRUE)))
}

click_xy <- function(x, y) {
  for (t in c("mouseMoved", "mousePressed", "mouseReleased"))
    b$Input$dispatchMouseEvent(type = t, x = x, y = y, button = "left", clickCount = 1)
}
click <- function(sel) {
  js(sprintf("(function(){ %s; var e = el(%s); e.scrollIntoView({block: 'center'}); })()", js_el, toJSON(sel, auto_unbox = TRUE)))
  Sys.sleep(0.3)
  r <- js(sprintf("(function(){ %s; var r = el(%s).getBoundingClientRect(); return {x: r.left + r.width/2, y: r.top + r.height/2}; })()",
                  js_el, toJSON(sel, auto_unbox = TRUE)))
  click_xy(r$x, r$y)
}
to_top <- function() { js("window.scrollTo(0, 0)"); Sys.sleep(0.3) }

# Map helpers (the main map is the leaflet widget #mymap)
map_js <- "HTMLWidgets.find('#mymap').getMap()"
set_view <- function(lat, lng, z) { js(sprintf("void %s.setView([%f, %f], %d, {animate: false})", map_js, lat, lng, z)); Sys.sleep(3) }
map_xy <- function(lat, lng) {   # viewport pixel of a coordinate (page scrolled to the top)
  js(sprintf("(function(){ var m = %s, p = m.latLngToContainerPoint([%f, %f]), r = m.getContainer().getBoundingClientRect();
              return {x: r.left + p.x, y: r.top + p.y}; })()", map_js, lat, lng))
}
draw_line <- function(pts) {     # click each vertex, then the last one again to finish
  for (i in seq_len(nrow(pts))) { p <- map_xy(pts[i, 1], pts[i, 2]); click_xy(p$x, p$y); Sys.sleep(0.4) }
  click_xy(p$x, p$y)
}

# ── Screenshot + annotation record ──────────────────────────────────────────
shots <- list()
shot <- function(name, clip, marks = character(), pad = 0) {
  clip <- list(x = max(0, clip$x - pad), y = max(0, clip$y - pad), w = clip$w + 2 * pad, h = clip$h + 2 * pad)
  doc_h <- js("document.documentElement.scrollHeight")
  b$Emulation$setDeviceMetricsOverride(width = W, height = max(H, ceiling(clip$y + clip$h) + 10),
                                       deviceScaleFactor = 1, mobile = FALSE)
  Sys.sleep(0.8)
  to_top()
  m <- lapply(marks, function(s) {
    r <- rect(s)
    if (is.null(r)) { message("  (", name, ": not found ", s, ")"); return(NULL) }
    round(100 * c((r$x - clip$x) / clip$w, (r$y - clip$y) / clip$h, r$w / clip$w, r$h / clip$h), 2)
  })
  m <- m[!vapply(m, is.null, TRUE)]
  img <- b$Page$captureScreenshot(format = "webp", quality = 88, captureBeyondViewport = TRUE,
                                  clip = list(x = clip$x, y = clip$y, width = clip$w, height = clip$h, scale = 1))
  writeBin(base64_dec(img$data), file.path(out_dir, paste0(name, ".webp")))
  b$Emulation$setDeviceMetricsOverride(width = W, height = H, deviceScaleFactor = 1, mobile = FALSE)
  Sys.sleep(0.5)
  shots[[name]] <<- list(w = round(clip$w), h = round(clip$h), marks = m)
  write_json(shots, file.path(out_dir, "guide_shots.json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
  message("saved ", name, " (", round(clip$w), "x", round(clip$h), ", ", length(m), " marks)")
}
union_rect <- function(...) {
  rs <- Filter(Negate(is.null), list(...))
  x0 <- min(sapply(rs, `[[`, "x")); y0 <- min(sapply(rs, `[[`, "y"))
  list(x = x0, y = y0, w = max(sapply(rs, function(r) r$x + r$w)) - x0, h = max(sapply(rs, function(r) r$y + r$h)) - y0)
}

# ── 1. Start-up: sidebar and map controls ──────────────────────────────────
b$Page$navigate(app_url)
wait_for("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && document.querySelector('.leaflet-control-zoom'))",
         what = "app to load")
js("var s = document.createElement('style'); s.textContent = '::-webkit-scrollbar { display: none; }'; document.head.appendChild(s);")
wait_idle(); Sys.sleep(4)

side <- rect("#side_col"); side$h <- rect("#run_button")$y + 60 - side$y
shot("sidebar", side, pad = 4, marks = c(
  search = "fg:#psql_zoom_to_name", zoom_to = "#zoom_to_button", source = "#watershed_source",
  modules = "#run_modules", run = "#run_button"))

shot("map_controls", union_rect(rect("#toggle_side"), rect("#mymap"), rect("#map_pdf")), pad = 4, marks = c(
  menu = "#toggle_side", zoom = ".leaflet-control-zoom", measure = ".leaflet-control-measure",
  lidar = "#lidar-control", snow = ".snow-panel", stations = ".stn-panel", geohazards = ".geo-panel",
  profile = "text:.leaflet-bar a|Profile Tool", groundwater = "text:.leaflet-bar a|Groundwater",
  layers = ".leaflet-control-layers", scale = ".leaflet-control-scale",
  fullscreen = "#map_fullscreen", pdf = "#map_pdf", timelapse = "label:#s2-toggle"))

# Overlay menus opened (Lidar years, Stations list), cropped to the top-left of the map
js("document.getElementById('lidar-master-chk').click()"); Sys.sleep(1)
js("(function(){ var c = document.getElementById('lidar-caret'); if (c) c.click(); })()"); Sys.sleep(0.5)
mp <- rect("#mymap")
shot("map_lidar", list(x = mp$x, y = mp$y, w = 420, h = 690), pad = 2, marks = c(lidar = "#lidar-control"))
js("document.getElementById('lidar-master-chk').click()"); Sys.sleep(0.5)

# ── 2. Map tools, on a clean map: Profile Tool, then Groundwater ──────────
# Lower McMillan Creek, Prince George (Hart Highway area), where GWELLS wells are fairly dense
set_view(53.948, -122.76, 13)
click("text:.leaflet-bar a|Profile Tool"); Sys.sleep(0.8)
to_top()
draw_line(rbind(c(53.945, -122.800), c(53.945, -122.720)))
wait_for("!!document.querySelector('#profile_panel .plotly')", 120, "profile plot"); wait_idle(120); Sys.sleep(3)
shot("profile_tool", union_rect(rect("#mymap"), rect("#profile_panel")), pad = 4, marks = c(
  button = "text:.leaflet-bar a|Profile Tool", plot = "#profile_panel .plotly"))
click("#profile_close"); Sys.sleep(1.5)

to_top(); set_view(53.948, -122.76, 13)
click("text:.leaflet-bar a|Groundwater"); Sys.sleep(1)
wait_idle(120); Sys.sleep(4)
shot("gw_wells", rect("#mymap"), pad = 2, marks = c(button = "text:.leaflet-bar a|Groundwater"))
to_top()
draw_line(rbind(c(53.945, -122.800), c(53.945, -122.720)))
wait_for("!!document.querySelector('#gwxs-panel .plotly')", 180, "cross-section plot"); wait_idle(240); Sys.sleep(2)
# A wider buffer than the default shows more wells in the example
js("$('#gwxs-buffer').val(250).trigger('change')"); Sys.sleep(2); wait_idle(240); Sys.sleep(4)
shot("gw_xs", union_rect(rect("#mymap"), rect("#gwxs-panel")), pad = 4, marks = c(
  buffer = "fg:#gwxs-buffer", plot = "#gwxs-panel .plotly"))

# Click a well head (preferably one with a pumping test, drawn red) to open its details
well_xy <- "(function(){
  var gd = document.querySelector('#gwxs-panel .js-plotly-plot'); if (!gd) return null;
  var fl = gd._fullLayout, tr = gd._fullData.find(function(t){ return t.name === 'Well head'; });
  if (!tr) return null;
  var c = tr.marker && tr.marker.color, i = Math.floor(tr.x.length / 2);
  if (Array.isArray(c)) { var j = c.findIndex(function(v){ return /red|#d|#e4|#c/i.test(String(v)); }); if (j >= 0) i = j; }
  var xa = fl.xaxis, ya = fl.yaxis, r = gd.getBoundingClientRect();
  return {x: r.left + xa._offset + xa.l2p(tr.x[i]), y: r.top + ya._offset + ya.l2p(tr.y[i]), page: r.top + scrollY}; })()"
pt <- js(well_xy)
if (!is.null(pt)) {
  js(sprintf("window.scrollTo(0, %f)", pt$page - 100)); Sys.sleep(0.6)
  pt <- js(well_xy)
  click_xy(pt$x, pt$y); Sys.sleep(2); wait_idle(120); Sys.sleep(2)
  det <- rect("#gwxs-details")
  if (is.null(det) || det$h < 50) det <- rect("#gwxs-panel")
  shot("gw_details", list(x = det$x, y = det$y, w = det$w, h = min(det$h, 1100)), pad = 6)
} else message("  no well markers found in the cross-section")
to_top()
click("text:.leaflet-bar a|Groundwater"); Sys.sleep(2)     # tool off: wells and section removed

# ── 3. Pick a watershed (McMillan Creek, Prince George) ────────────────────
set_view(53.98, -122.77, 12)
p <- map_xy(53.9801, -122.7681); click_xy(p$x, p$y)
wait_for("!!document.querySelector('#btn_confirm_delineate')", 30, "delineation pop-up"); Sys.sleep(1)
shot("delineate", rect(".modal-dialog"), pad = 12, marks = c(confirm = "#btn_confirm_delineate",
                                                             cancel = ".modal-footer button[data-dismiss], .modal-footer button[data-bs-dismiss]"))
click("#btn_confirm_delineate")
wait_idle(120); Sys.sleep(3)

# ── 4. Run every report module ─────────────────────────────────────────────
js("document.querySelectorAll('#run_modules input[type=checkbox]').forEach(function(c){ if (!c.checked) c.click(); })")
Sys.sleep(1)
to_top()
click("#run_button")
Sys.sleep(5)
wait_for("(function(){ var e = document.getElementById('report-downloadPDF'); return e && e.offsetParent !== null; })()",
         timeout = 1500, what = "report to finish")
wait_idle(600, quiet = 4); Sys.sleep(5)

side <- rect("#side_col"); side$h <- rect("#ws_selection_pred_time")$y + 40 - side$y
shot("sidebar_done", side, pad = 4, marks = c(modules = "#run_modules", run = "#run_button"))
shot("map_results", union_rect(rect("#mymap"), rect("#report-module_tabs")), pad = 4, marks = c(
  layers = ".leaflet-control-layers", legend = ".leaflet-bottom.leaflet-right .legend, .leaflet-top.leaflet-right .legend",
  title = "#ws_selection", tabs = "#report-module_tabs",
  pdf = "#report-downloadPDF", zip = "#report-downloadAllSpatial"))

# ── 5. One screenshot per results tab ──────────────────────────────────────
tabs <- c(streamflow = "Streamflow & Freshwater", allocations = "Water Allocations", groundwater = "Groundwater",
          profile = "Stream Profile", disturbance = "Forest Disturbance", cef = "CEF Human Disturbance",
          climate = "ClimateBC", snow = "Snow Remote Sensing", landslide = "Landslide Zonation",
          imagery = "Satellite Imagery")
tab_marks <- list(
  streamflow  = c(step = "#report-discharge_step", caption = ".tab-pane.active .caption-box",
                  station = "fg:#report-plot_discharge_site_sel"),
  groundwater = c(key = ".table-scroll:has(#report-gwws-key)", stats = ".table-scroll:has(#report-gwws-stats)"))
for (k in names(tabs)) {
  sel <- sprintf("#report-module_tabs a[data-value='%s']", tabs[[k]])
  if (is.null(rect(sel))) { message("  tab missing: ", tabs[[k]]); next }
  click(sel); Sys.sleep(1.5); wait_idle(300); Sys.sleep(3)
  nav <- rect("#report-module_tabs")
  pane <- rect("#report-module_tabs + .tab-content > .tab-pane.active")
  shot(paste0("tab_", k), list(x = nav$x, y = nav$y, w = nav$w, h = min(pane$y + pane$h - nav$y, 1250)), pad = 6,
       marks = tab_marks[[k]] %||% character())
}


message("Done: ", length(shots), " screenshots in ", out_dir)
b$close()
