# ── Geohazards menu ─────────────────────────────────────────────────────────
# A "Geohazards" menu on the map (below Stations) with:
#   * Landslides: the Preliminary Canadian Landslide Database (Brideau et al.), read from the
#     PostGIS table `landslides` (functions_sync/load_landslides.R). The ~36k points and popups
#     are sent to the browser only the first time the layer is switched on (input$ls_load), then
#     drawn there with WebGL (Leaflet.glify, shipped with leafgl) by add_landslides() below,
#     which also draws the in-view legend whose checkboxes turn each landslide type on and off.
#   * InSAR deformation: NRCan "Pilot national scale maps of active deformation processes in
#     Canada" (Samsonov), Sentinel-1 2017-2024 ascending line-of-sight velocity, from the NRCan
#     datacube WMS (requested by the browser directly, nothing goes through the server).


# Landslides ------------------------------------------------------------------

LS_CSV_FALLBACK <- "data/landslides/Canadian_landslide_database_December2026_version15.csv"

ls_meta <- tryCatch(
  dbGetQuery(conn, "SELECT version, release, source FROM landslides_meta WHERE table_name = 'landslides'"),
  error = function(e) data.frame())
LS_VERSION <- if (nrow(ls_meta)) ls_meta$version[1] else 15L
LS_SOURCE  <- if (nrow(ls_meta)) ls_meta$source[1] else "https://zenodo.org/records/24750942"

ls_raw <- tryCatch(
  dbGetQuery(conn, "SELECT ls_id, name, type, material, size_class, timing, trigger, reference,
                           deformation_insar_data, volume_m3, longitude, latitude
                      FROM landslides"),
  error = function(e) {
    message("Landslides: PostGIS read failed (", conditionMessage(e), "), using ", LS_CSV_FALLBACK)
    d <- read.csv(LS_CSV_FALLBACK, fileEncoding = "UTF-8-BOM", check.names = FALSE,
                  stringsAsFactors = FALSE, na.strings = c("", "NA"))
    d <- unique(d[, c("LS_ID", "Name", "Type", "Material", "Size_class", "Timing", "Trigger", "Reference",
                      "Deformation_InSAR_data", "Volume_m3", "Longitude", "Latitude")])
    names(d) <- tolower(names(d))
    d$volume_m3 <- suppressWarnings(as.numeric(d$volume_m3))
    d
  })
ls_raw$type[is.na(ls_raw$type) | ls_raw$type == ""] <- "Unknown"

ls_popup <- function(d) {
  esc <- function(x) ifelse(is.na(x) | x == "", "&ndash;", htmltools::htmlEscape(x))
  opt <- function(lab, x) ifelse(is.na(x) | x == "", "", paste0("<br>", lab, ": ", htmltools::htmlEscape(x)))
  sprintf(
    "<b>%s</b><br>ID: %s<br>Type: %s<br>Material: %s<br>Timing: %s<br>Trigger: %s%s%s%s<br>Reference: %s<br><span style='color:#888'>Canadian Landslide Database v%s</span>",
    esc(d$name), esc(d$ls_id), esc(d$type), esc(d$material), esc(d$timing), esc(d$trigger),
    opt("Size class", d$size_class),
    ifelse(is.na(d$volume_m3), "", sprintf("<br>Volume: %s m&sup3;", format(d$volume_m3, big.mark = ",", scientific = FALSE, trim = TRUE))),
    opt("InSAR deformation", d$deformation_insar_data),
    esc(d$reference), LS_VERSION)
}

ls_levels <- sort(unique(ls_raw$type))
ls_pal    <- colorFactor("viridis", domain = ls_levels)
LS_N      <- nrow(ls_raw)

# Everything the browser needs, sent once (session$sendCustomMessage('ls_data')). type is a
# 0-based index into levels / colors.
ls_data <- list(
  lng    = round(ls_raw$longitude, 5), lat = round(ls_raw$latitude, 5),
  type   = match(ls_raw$type, ls_levels) - 1L,
  levels = ls_levels, colors = unname(ls_pal(ls_levels)),
  popup  = ls_popup(ls_raw))
rm(ls_raw)

LS_GROUP <- sprintf("Landslides v%s (Brideau et al. 2026)", LS_VERSION)

# InSAR -----------------------------------------------------------------------

INSAR_WMS    <- "https://datacube.services.geo.ca/wrapper/ogc/land-deformation"
INSAR_LAYER  <- "mosaic-asc"
INSAR_LEGEND <- "https://datacube.services.geo.ca/assets/legend/legend_land_deformation.png"
INSAR_INFO   <- "https://open.canada.ca/data/en/dataset/1da588c1-0dc6-45e4-9e63-9acf2fdc353a"

# Menu ------------------------------------------------------------------------

geohazard_control <- function() {
  row <- function(key, swatch, label, n = NULL)
    tags$label(
      style = "display:flex; align-items:center; padding:1px 0; cursor:pointer; font-weight:normal; white-space:nowrap;",
      tags$input(type = "checkbox", class = "geo-layer-chk", `data-key` = key, style = "margin:0 5px 0 0;"),
      swatch, label,
      if (!is.null(n)) tags$span(style = "color:#888; margin-left:4px;", n))
  dot  <- tags$span(style = "display:inline-block; width:9px; height:9px; border-radius:50%; border:1px solid #333; margin-right:5px; background:#440154;")
  ramp <- tags$span(style = "display:inline-block; width:14px; height:9px; border:1px solid #333; margin-right:5px; background:linear-gradient(90deg,#30123b,#28bceb,#a4fc3c,#fb8022,#7a0403);")
  tags$div(
    id = "geo-control",
    style = "background:white; border-radius:4px; box-shadow:0 1px 5px rgba(0,0,0,0.4); font:12px/1.5 'Helvetica Neue',Arial,sans-serif; padding:6px 12px; max-width:260px;",
    tags$label(
      style = "display:flex; align-items:center; font-weight:bold; font-size:13px; cursor:pointer; margin:0;",
      tags$input(type = "checkbox", id = "geo-master-chk", style = "margin-right:6px;"),
      "Geohazards",
      tags$span(id = "geo-info", title = "About these layers (click)",
                style = "margin-left:8px; cursor:pointer; color:#0b6a88; font-weight:normal;", HTML("&#9432;")),
      tags$span(id = "geo-caret", title = "Show/hide layers",
                style = "margin-left:auto; padding-left:10px; cursor:pointer;", HTML("&#9662;"))),
    tags$div(
      id = "geo-list", style = "display:none; margin-top:4px;",
      row("ls", dot, sprintf("Landslides v%s", LS_VERSION), format(LS_N, big.mark = ",")),
      row("insar", ramp, "InSAR deformation"),
      tags$div(
        id = "geo-insar-legend", style = "display:none; margin:2px 0 2px 19px;",
        tags$img(src = INSAR_LEGEND, alt = "-0.12 to 0.12 m/year", style = "width:150px; display:block;"),
        tags$div(style = "display:flex; align-items:center; color:#555;",
                 "Opacity",
                 tags$input(type = "range", id = "geo-insar-opacity", min = 0, max = 100, value = 70,
                            style = "width:90px; margin-left:6px;")))),
    tags$div(
      id = "geo-help",
      style = "display:none; margin-top:6px; padding-top:6px; border-top:1px solid #ddd; white-space:normal;",
      tags$b("Landslides"), sprintf(" Preliminary Canadian Landslide Database v%s (Brideau et al. 2026), ", LS_VERSION),
      tags$a(href = LS_SOURCE, target = "_blank", rel = "noopener", "Zenodo"),
      ". Coloured by type; hover a point for its name, click for details. The panel on the right counts the landslides in view by type, and its checkboxes turn each type on and off.",
      tags$br(),
      tags$b("InSAR deformation"), " Ground deformation rate (m/year), Sentinel-1 2017–2024, ascending orbit, ",
      "line of sight (Samsonov, NRCan). Negative ≈ subsidence or eastward motion; positive ≈ uplift or westward motion. ",
      "Pilot product, ", tags$a(href = INSAR_INFO, target = "_blank", rel = "noopener", "Open Government"), ".")
  )
}

# Landslide points and the in-view legend (top right, collapsible). The points are drawn with
# one Leaflet.glify WebGL layer in LS_GROUP (so the Geohazards menu shows / hides it like any
# group); unticking a type in the legend redraws the layer without it. The legend lists each
# type's count within the map bounds (all types, ticked or not). It is shown while the
# Landslides layer is on (add_geohazards() fires 'lsshow' / 'lshide').
add_landslides <- function(map) {
  map$dependencies <- c(map$dependencies, list(htmltools::htmlDependency(   # same as leafgl's
    "Leaflet.glify", "3.2.0", system.file("htmlwidgets/Leaflet.glify", package = "leafgl"),
    script = c("addGlifyPoints.js", "addGlifyPolygons.js", "addGlifyPolylines.js", "glify-browser.js"))))
  map |>
    htmlwidgets::onRender(sub("{{LS_GROUP}}", jsonlite::toJSON(LS_GROUP, auto_unbox = TRUE), fixed = TRUE, "
      function(el, x) {
        var map = this, LS_GROUP = {{LS_GROUP}};
        var data = null, pts = null, cur = null, rgb = [], hidden = {}, gl = null;

        // Data arrives once per map (session$sendCustomMessage('ls_data', ...)); the handler is
        // registered once per page and points at the current map
        window._lsOnData = function(d) {
          data = d; rgb = []; hidden = {};
          for (var k = 0; k < d.colors.length; k++) {
            var h = parseInt(d.colors[k].slice(1, 7), 16);
            rgb[k] = { r: (h >> 16 & 255) / 255, g: (h >> 8 & 255) / 255, b: (h & 255) / 255 };
          }
          pts = new Array(d.lat.length);   // [lat, lng, type, row]
          for (var i = 0; i < d.lat.length; i++) pts[i] = [d.lat[i], d.lng[i], d.type[i], i];
          draw(); run();
        };
        if (!window._lsHandler && window.Shiny) {
          window._lsHandler = true;
          Shiny.addCustomMessageHandler('ls_data', function(d) { if (window._lsOnData) window._lsOnData(d); });
        }

        // ---- Points: one glify layer, redrawn with the ticked types ----
        function shown() {
          var out = [];
          for (var i = 0; i < pts.length; i++) if (!hidden[pts[i][2]]) out.push(pts[i]);
          return out.length ? out : [[-90, 0, 0, -1]];   // glify needs at least one point
        }
        function draw() {
          if (!pts || !L.glify) return;
          cur = shown();
          if (gl) { gl.setData(cur); return; }
          gl = L.glify.points({
            map: map, data: cur, size: 10, opacity: 0.8, className: 'ls-points',
            // keep the drawn frame so Export PDF (html2canvas) can copy it; WebGL clears it otherwise
            preserveDrawingBuffer: true,
            color: function(i) { return rgb[cur[i][2]]; },   // glify passes (index, LatLng)
            click: function(e, p) {
              if (p[3] < 0 || !map.hasLayer(gl.layer)) return;   // layer hidden: no popups
              hideTip();
              L.popup().setLatLng([p[0], p[1]]).setContent(data.popup[p[3]]).openOn(map);
            },
            hover: showTip, hoverWait: 30
          });
          var group = map.layerManager.getLayerGroup(LS_GROUP, true);
          map.layerManager.addLayer(gl.layer, 'glify', 'ls_points', LS_GROUP);
          if (!map.hasLayer(group)) map.removeLayer(gl.layer);
        }

        // ---- Hover: name, type and timing (taken from the popup) in a tooltip. glify only reports
        //      hovering a point, so the tooltip closes once the pointer moves away from it ----
        var tip = L.tooltip({ direction: 'top', offset: [0, -6], opacity: 0.95 }), tipAt = null;
        function tipHtml(row) {
          var parts = data.popup[row].split('<br>'), out = [parts[0]];   // <b>name</b>
          parts.forEach(function(x) {
            if (/^(Type|Timing): /.test(x) && x.indexOf('&ndash;') < 0) out.push(x);
          });
          return out.join('<br>');
        }
        function showTip(e, p) {
          if (!p || p[3] < 0 || !map.hasLayer(gl.layer)) return;
          tipAt = L.latLng(p[0], p[1]);
          tip.setLatLng(tipAt).setContent(tipHtml(p[3]));
          if (!map.hasLayer(tip)) tip.addTo(map);
          map.getContainer().style.cursor = 'pointer';
        }
        function hideTip() {
          if (map.hasLayer(tip)) map.removeLayer(tip);
          if (tipAt) map.getContainer().style.cursor = '';
          tipAt = null;
        }
        map.on('mousemove', function(e) {
          if (tipAt && map.latLngToContainerPoint(tipAt).distanceTo(e.containerPoint) > 12) hideTip();
        });
        map.on('mouseout zoomstart lshide', hideTip);

        // ---- Legend / tally control (collapsible) ----
        var ctl = L.control({position: 'topright'});
        ctl.onAdd = function() {
          var d = L.DomUtil.create('div', 'ls-tally leaflet-control');
          d.style.cssText = 'background:rgba(255,255,255,0.92);border-radius:4px;' +
            'box-shadow:0 1px 4px rgba(0,0,0,0.3);font:12px/1.4 sans-serif;min-width:170px';
          L.DomEvent.disableScrollPropagation(d);
          L.DomEvent.disableClickPropagation(d);
          var hdr = L.DomUtil.create('div', '', d);
          hdr.style.cssText = 'cursor:pointer;padding:6px 10px;font-weight:bold;' +
            'display:flex;align-items:center;justify-content:space-between';
          var title = L.DomUtil.create('span', '', hdr);
          var caret = L.DomUtil.create('span', '', hdr);
          caret.style.marginLeft = '8px'; caret.innerHTML = '&#9662;';
          var body = L.DomUtil.create('div', '', d);
          body.style.cssText = 'padding:0 10px 8px 10px;max-height:300px;overflow-y:auto';
          var collapsed = window.innerWidth <= 768;   // start collapsed on phones
          if (collapsed) { body.style.display = 'none'; caret.innerHTML = '&#9656;'; }
          hdr.onclick = function() {
            collapsed = !collapsed;
            body.style.display = collapsed ? 'none' : 'block';
            caret.innerHTML = collapsed ? '&#9656;' : '&#9662;';
          };
          // one listener for every checkbox and the All / None links in the body
          body.addEventListener('change', function(e) {
            var t = e.target.getAttribute('data-type');
            if (t === null) return;
            if (e.target.checked) delete hidden[t]; else hidden[t] = true;
            hideTip(); draw(); run();
          });
          body.addEventListener('click', function(e) {
            var all = e.target.getAttribute('data-all');
            if (all === null) return;
            e.preventDefault();
            hidden = {};
            if (all === 'none') for (var k = 0; k < data.levels.length; k++) hidden[k] = true;
            draw(); run();
          });
          this._title = title; this._body = body;
          return d;
        };
        ctl.addTo(map);

        function update() {
          if (!data) { ctl._title.textContent = 'Loading landslides...'; ctl._body.innerHTML = ''; return; }
          var b = map.getBounds(), s = b.getSouth(), n = b.getNorth(), w = b.getWest(), e = b.getEast(),
              counts = [], total = 0, i, q;
          for (i = 0; i < data.levels.length; i++) counts[i] = 0;
          for (i = 0; i < pts.length; i++) {
            q = pts[i];
            if (q[0] >= s && q[0] <= n && q[1] >= w && q[1] <= e) {
              counts[pts[i][2]]++;
              if (!hidden[pts[i][2]]) total++;
            }
          }
          // types in view (largest first), then types with none in view, which are greyed
          var rows = data.levels.map(function(_, k) { return k; })
            .sort(function(a, c) { return counts[c] - counts[a] || (data.levels[a] < data.levels[c] ? -1 : 1); });
          ctl._title.textContent = 'Landslides in view: ' + total.toLocaleString();
          var html = '<div style=\"margin:0 0 4px;color:#555\">Show: ' +
            '<a href=\"#\" data-all=\"all\">all</a> · <a href=\"#\" data-all=\"none\">none</a></div>';
          rows.forEach(function(k) {
            html += '<label style=\"display:flex;align-items:center;margin:2px 0;font-weight:normal;cursor:pointer;' +
              (counts[k] ? '' : 'color:#999;') + '\">' +
              '<input type=\"checkbox\" data-type=\"' + k + '\"' + (hidden[k] ? '' : ' checked') +
              ' style=\"margin:0 5px 0 0\">' +
              '<span style=\"width:10px;height:10px;border-radius:50%;margin-right:6px;flex:none;' +
              'background:' + data.colors[k] + ';display:inline-block;' + (hidden[k] ? 'opacity:0.3;' : '') + '\"></span>' +
              '<span style=\"flex:1\">' + data.levels[k] + '</span>' +
              '<b style=\"margin-left:8px;font-weight:' + (counts[k] ? 'bold' : 'normal') + '\">' +
              counts[k].toLocaleString() + '</b></label>';
          });
          var top = ctl._body.scrollTop;
          ctl._body.innerHTML = html;
          ctl._body.scrollTop = top;   // keep the scroll position while ticking types
        }
        var run = update.bind(ctl);
        map.on('moveend', run); run();

        // ---- Tie the legend to the Landslides toggle in the Geohazards menu (off by default;
        //      add_geohazards() fires these events and asks the server for the points) ----
        var tallyEl = ctl.getContainer();
        tallyEl.style.display = 'none';
        map.on('lsshow', function(){ tallyEl.style.display = 'block'; run(); });
        map.on('lshide', function(){ tallyEl.style.display = 'none'; });
      }
    "))
}

# Menu control and its behaviour. Fires 'lsshow' / 'lshide' on the map for the landslide tally.
add_geohazards <- function(map) {
  map %>%
    addControl(geohazard_control(), position = "topleft", className = "geo-panel") %>%
    htmlwidgets::onRender(sprintf("
    function(el, x) {
      var map = this, ctrl = document.getElementById('geo-control');
      if (!ctrl) return;
      var LS_GROUP = %s, WMS = %s, LAYER = %s;
      var master = document.getElementById('geo-master-chk'), list = document.getElementById('geo-list'),
          caret = document.getElementById('geo-caret'), info = document.getElementById('geo-info'),
          help = document.getElementById('geo-help'), legend = document.getElementById('geo-insar-legend'),
          opacity = document.getElementById('geo-insar-opacity'),
          cbs = ctrl.querySelectorAll('.geo-layer-chk'), collapsed = false, requested = false,
          lsOn = false, insar = null;
      L.DomEvent.disableClickPropagation(ctrl);
      L.DomEvent.disableScrollPropagation(ctrl);
      if (!map.getPane('geohazPane')) {
        map.createPane('geohazPane');
        map.getPane('geohazPane').style.zIndex = 360;   // above lidar (350), below overlays (400)
      }
      function checked(key) { return ctrl.querySelector('.geo-layer-chk[data-key=\"' + key + '\"]').checked; }
      function apply() {
        caret.innerHTML = collapsed ? '&#9656;' : '&#9662;';
        caret.style.visibility = master.checked ? 'visible' : 'hidden';
        list.style.display = master.checked && !collapsed ? 'block' : 'none';

        var ls = master.checked && checked('ls'), g = map.layerManager.getLayerGroup(LS_GROUP, true);
        if (ls && !requested && window.Shiny) {
          requested = true;
          Shiny.setInputValue('ls_load', Date.now(), { priority: 'event' });
        }
        if (ls && !map.hasLayer(g)) map.addLayer(g);
        if (!ls && map.hasLayer(g)) map.removeLayer(g);
        if (ls !== lsOn) { lsOn = ls; map.fire(ls ? 'lsshow' : 'lshide'); }

        var on = master.checked && checked('insar');
        legend.style.display = checked('insar') ? 'block' : 'none';
        if (on && !insar) {
          insar = L.tileLayer.wms(WMS, {
            layers: LAYER, styles: '', format: 'image/png', transparent: true, version: '1.3.0',
            pane: 'geohazPane', opacity: opacity.value / 100, maxZoom: 18,
            attribution: 'InSAR: NRCan (Samsonov), Open Government Licence - Canada' });
          map.addLayer(insar);
        }
        if (!on && insar) { map.removeLayer(insar); insar = null; }
      }
      master.checked = false;
      apply();
      master.addEventListener('change', apply);
      cbs.forEach(function(cb) { cb.addEventListener('change', apply); });
      opacity.addEventListener('input', function() { if (insar) insar.setOpacity(opacity.value / 100); });
      caret.addEventListener('click', function(e) {
        e.preventDefault(); e.stopPropagation();        // don't toggle the Geohazards checkbox
        collapsed = !collapsed; apply();
      });
      info.addEventListener('click', function(e) {
        e.preventDefault(); e.stopPropagation();
        help.style.display = (help.style.display === 'none') ? 'block' : 'none';
      });
    }", jsonlite::toJSON(LS_GROUP, auto_unbox = TRUE), jsonlite::toJSON(INSAR_WMS, auto_unbox = TRUE),
       jsonlite::toJSON(INSAR_LAYER, auto_unbox = TRUE)))
}

geohazards_server <- function(input, output, session, map_id = "mymap") {
  # Landslide points are sent only when the layer is first switched on (per map render);
  # add_landslides() draws them
  observeEvent(input$ls_load, session$sendCustomMessage("ls_data", ls_data))
}
