# ── Drawn area of interest ──────────────────────────────────────────────────
# An extra "Watershed data source": instead of picking a watershed polygon with a map
# click, the user draws their own polygon and the report runs on that. A drawn area is
# not a drainage basin, so the discharge estimate is skipped for it (see app.R).

AOI_DRAWN   <- "Draw Your Own Area"   # the watershed_source choice
AOI_MAX_KM2 <- 20000                  # same ceiling the report applies to every source

# Drawn ring (lng/lat matrix, not closed) -> one-row sf in BC Albers shaped like the rows
# the other sources put in new_ws(). Returns a message (character) if it can't be used.
aoi_from_ring <- function(xy) {
  xy <- xy[stats::complete.cases(xy), , drop = FALSE]
  if (nrow(xy) < 3) return("An area needs at least three corners.")
  geom <- st_transform(st_sfc(st_polygon(list(rbind(xy, xy[1, ]))), crs = 4326), 3005)
  if (!isTRUE(st_is_valid(geom))) return("That shape crosses over itself. Draw it again without crossing lines.")
  km2 <- as.numeric(st_area(geom)) / 1e6
  if (km2 >= AOI_MAX_KM2)
    return(sprintf("That area is %s km²; reports are limited to %s km².",
                   format(round(km2), big.mark = ","), format(AOI_MAX_KM2, big.mark = ",")))
  # The data behind the report only covers BC (bc_bound_buffer_100 is one simple polygon).
  # If the check itself fails, let the area through rather than block drawing.
  in_bc <- tryCatch(
    dbGetQuery(conn, "SELECT bool_or(ST_Intersects(geometry, ST_GeomFromText($1, 4326))) AS hit FROM bc_bound_buffer_100",
               params = list(st_as_text(st_transform(geom, 4326))))$hit,
    error = function(e) { message("BC bounds check failed: ", conditionMessage(e)); TRUE })
  if (!isTRUE(in_bc)) return("That area is outside British Columbia, where there is no data to report on.")
  st_sf(gnis_name = "Drawn area", gnis_id = "drawn", area_m2 = km2 * 1e6, area_km2 = km2, geom = geom)
}

# Polygon drawing, all in the browser. Armed while the AOI_DRAWN source is selected: click
# to add corners, click the first (or last) corner again to close, Esc to start over. The
# closed ring arrives as input$aoi_polygon; the sketch stays until the server sends
# 'aoi_clear' (once it has drawn the accepted area, or rejected it).
add_aoi_draw_tool <- function(map) {
  htmlwidgets::onRender(map, "
    function(el, x, data) {
      var map = this, pts = [], shape = null, guide = null, sent = false, busy = false;
      var hint = L.DomUtil.create('div', '', map.getContainer());
      hint.style.cssText = 'position:absolute;bottom:72px;left:50%;transform:translateX(-50%);z-index:1000;display:none;' +
        'background:rgba(255,255,255,0.9);font:12px sans-serif;padding:3px 10px;border-radius:4px;pointer-events:none;';

      function armed() {
        var r = document.querySelector('input[name=watershed_source]:checked');
        return !!r && r.value === data.source;
      }
      // Snow inspect keeps its clicks, as it does for the other sources
      function snowInspect() {
        var m = document.getElementById('snow-master-chk'), i = document.getElementById('snow-inspect');
        return !!(m && i && m.checked && i.checked);
      }
      function clear() {
        if (shape) { map.removeLayer(shape); shape = null; }
        if (guide) { map.removeLayer(guide); guide = null; }
        pts = []; sent = false;
      }
      function refresh() {
        var on = armed();
        if (!on) clear();
        hint.style.display = on ? 'block' : 'none';
        hint.textContent = !pts.length || sent ? 'Click the map to start drawing your area'
          : 'Click to add corners \\u00b7 click the first corner to close the area \\u00b7 Esc to start over';
        // the line tools set their own cursor and double-click behaviour while they draw
        if (!map._profileDrawing) {
          map.getContainer().style.cursor = on ? 'crosshair' : '';
          (pts.length && !sent) ? map.doubleClickZoom.disable() : map.doubleClickZoom.enable();
        }
      }
      function near(p, e) { return map.latLngToContainerPoint(p).distanceTo(e.containerPoint) < 10; }
      function finish() {
        sent = true;
        if (guide) { map.removeLayer(guide); guide = null; }
        map.removeLayer(shape);
        shape = L.polygon(pts, { color: '#0000ff', weight: 2, fillOpacity: 0.05, interactive: false }).addTo(map);
        Shiny.setInputValue('aoi_polygon', { lng: pts.map(function(p) { return p.lng; }),
                                             lat: pts.map(function(p) { return p.lat; }) }, { priority: 'event' });
        refresh();
      }

      // A line tool that finishes on this click has already switched itself off by the time
      // 'click' reaches this handler, so note whether one was drawing before the click
      map.on('preclick', function() { busy = !!map._profileDrawing; });
      map.on('click', function(e) {
        if (!armed() || busy || snowInspect()) return;
        if (sent) clear();                                  // start a new area
        if (pts.length >= 3 && (near(pts[0], e) || near(pts[pts.length - 1], e))) { finish(); return; }
        if (pts.length && (near(pts[0], e) || near(pts[pts.length - 1], e))) return;   // too few corners to close
        pts.push(e.latlng);
        if (!shape) shape = L.polyline(pts, { color: '#0000ff', weight: 2, dashArray: '6 4', interactive: false }).addTo(map);
        else shape.setLatLngs(pts);
        refresh();
      });
      map.on('mousemove', function(e) {
        if (!pts.length || sent) return;
        var seg = [pts[pts.length - 1], e.latlng, pts[0]];
        if (!guide) guide = L.polyline(seg, { color: '#0000ff', weight: 1, opacity: 0.6, dashArray: '2 4', interactive: false }).addTo(map);
        else guide.setLatLngs(seg);
      });
      document.addEventListener('keydown', function(e) {
        if (e.key === 'Escape' && pts.length && !sent) { clear(); refresh(); }
      });

      // The map can render more than once: point the page-level hooks at the current map
      // and register them once (see app_9)
      window._aoiClear = function() { clear(); refresh(); };
      window._aoiRefresh = refresh;
      if (!window._aoiHandler) {
        window._aoiHandler = true;
        Shiny.addCustomMessageHandler('aoi_clear', function(msg) { if (window._aoiClear) window._aoiClear(); });
        $(document).on('change', 'input[name=watershed_source]', function() { if (window._aoiRefresh) window._aoiRefresh(); });
      }
      refresh();
    }", data = list(source = AOI_DRAWN))
}
