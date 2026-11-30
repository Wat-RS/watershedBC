# LOAD FUNCTIONS #######################################################################

rm(list=ls())
source("functions_app/app_1_libs.R")
source("functions_app/app_2_db.R")
source("functions_app/app_3_load_dat.R")
source("functions_app/app_4_discharge_matchStn_forceUpdate.R")
source("functions_app/app_5_leaflet.R")
source("functions_app/app_7_tooltips.R")
source("functions_app/app_8_report.R")
source("functions_app/app_9_lidar_profile.R")
source("functions_app/app_10_snow.R")
source("functions_app/app_11_stations.R")
source("functions_app/app_12_groundwater.R")
source("functions_app/app_13_guide.R")
source("functions_app/app_14_draw_aoi.R")
source("functions_app/app_15_water_licences.R")
source("functions_app/app_16_seekocat.R")
source("functions_app/app_17_report.R", local = TRUE)   # local: uses helpers defined in app.R (caption, get_snow_vrt, ...)
source("functions_monitoring/usage.R")
source("functions_monitoring/usage_events.R")

# Remote (S3 /vsicurl) raster reads: don't let GDAL list the bucket "directory" on every open,
# and cache fetched byte ranges within the process
terra::setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")
terra::setGDALconfig("CPL_VSIL_CURL_ALLOWED_EXTENSIONS", ".tif,.vrt")
terra::setGDALconfig("VSI_CACHE", "TRUE")
terra::setGDALconfig("AWS_NO_SIGN_REQUEST", "YES")
terra::setGDALconfig("AWS_DEFAULT_REGION", "ca-central-1")

# Snow probability VRT over 73 remote day-of-year COGs. Building it opens every file header,
# so it's built once per R process (on first use) and reused by every run.
snow_days <- str_pad(seq(1, 365, 5), 3, "left", 0)
snow_vrt_file <- NULL
get_snow_vrt <- function() {
  if (is.null(snow_vrt_file) || !file.exists(snow_vrt_file)) {
    f <- tempfile(fileext = ".vrt")
    terra::vrt(paste0("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/snow_prob_bc/cal_doy_", snow_days, ".tif"),
               f, options = "-separate")
    snow_vrt_file <<- f
  }
  snow_vrt_file
}


# Distinct-visit count for the footer: one query per process every 10 min instead of a
# full scan of the usage table on every app open
visit_cache <- new.env()
get_visit_count <- function(max_age_s = 600) {
  if (is.null(visit_cache$n) || difftime(Sys.time(), visit_cache$at, units = "secs") > max_age_s) {
    n <- tryCatch(dbGetQuery(conn, "SELECT count(DISTINCT session_token)::int AS n FROM usage")$n,
                  error = function(e) NA)
    if (!is.na(n)) { visit_cache$n <- n; visit_cache$at <- Sys.time() }
  }
  visit_cache$n %||% NA   # on a failed refresh, keep showing the last good count
}

onStop(function() {
  pool::poolClose(conn)
})

# LANDSLIDE LAYER (load once at startup) ###############################################

library(leafgl)
library(htmlwidgets)

# Cached as RDS (much faster than parsing the CSV); delete the .rds to rebuild from the CSV
ls_csv <- "data/landslides/Canadian_landslide_database_May2026_version14.csv"
ls_rds <- sub("\\.csv$", ".rds", ls_csv)
if (file.exists(ls_rds)) {
  ls_pts <- readRDS(ls_rds)
} else {
  ls_pts <- read.csv(ls_csv) |>
    st_as_sf(coords = c("Longitude","Latitude"), crs = 4326) |> st_zm()
  ls_pts$Type[is.na(ls_pts$Type) | ls_pts$Type == ""] <- "Unknown"
  ls_pts$lab <- sprintf(
    "<b>%s</b><br>ID: %s<br>Type: %s<br>Material: %s<br>Timing: %s<br>Trigger: %s<br>Reference: %s",
    ls_pts$Name, ls_pts$LS_ID, ls_pts$Type, ls_pts$Material, ls_pts$Timing, ls_pts$Trigger, ls_pts$Reference)
  ls_pts <- ls_pts[, c("Type", "lab")]   # only these are used by the map
  try(saveRDS(ls_pts, ls_rds))
}

ls_pal <- colorFactor("viridis", domain = ls_pts$Type)

ls_xy         <- st_coordinates(ls_pts)
ls_levels     <- sort(unique(ls_pts$Type))
ls_tally_data <- list(
  lng    = unname(ls_xy[,1]), lat = unname(ls_xy[,2]), type = ls_pts$Type,
  levels = ls_levels,         colors = unname(ls_pal(ls_levels)))

# The ~31k landslide points (~5 MB) are only sent to the browser the first time the layer
# is switched on (the layer is hidden by default). The map JS asks for them via input$ls_load.
LS_GROUP <- "Landslides v14 (Brideau et al. 2026)"

add_landslide_points <- function(map) {
  leafgl::addGlPoints(map,
    data = ls_pts, group = LS_GROUP,
    fillColor = ls_pal(ls_pts$Type), radius = 10, fillOpacity = 0.8,
    popup = ls_pts$lab)
}

# Map groups ────────────────────────────────────────────────────────────────
BASE_GROUPS    <- c("BC Basemap","WorldImagery","WorldTopoMap")
# WSC and the other station networks are toggled from the Stations menu (app_11_stations.R)
REF_OVERLAYS   <- c(LS_GROUP)
# Layers added by a run; cleared on each new selection/run
RESULT_GROUPS  <- c("FWA Wetland","FWA Lake","FWA Glacier","Glacier 1985","Glacier 2021",
                    "Fire","Cutblock","Roads", WL_GROUPS, GW_GROUPS, "Sub-basins")

# Display-only simplification (~10 m) before sending result geometry to the browser;
# analysis and downloads keep the full-resolution objects
map_simplify <- function(x, tol = 10) {
  x <- sf::st_as_sf(dplyr::ungroup(x))
  if (nrow(x) == 0) return(st_transform(x, 4326))
  x %>% st_transform(3005) %>% st_simplify(preserveTopology = TRUE, dTolerance = tol) %>% st_transform(4326)
}

# Console noise from a report run that says nothing about the result: sf's reminders about
# attributes when clipping, and tidyterra resampling rasters for plots. Anything else still prints.
options(dplyr.summarise.inform = FALSE)   # "summarise() has regrouped the output"
quiet_run <- function(expr) withCallingHandlers(expr,
  warning = function(w) if (grepl("attributes are constant over geometries|assumed to be spatially constant|repeating attributes for all sub-geometries",
                                  conditionMessage(w))) invokeRestart("muffleWarning"),
  message = function(m) if (grepl("resampled to .* cells for plotting", conditionMessage(m))) invokeRestart("muffleMessage"))

# leaflet errors on a zero-length label vector (empty layer), so pass NULL instead
map_label <- function(x) if (length(x) == 0) NULL else x

# Helper: landslide in-view tally + lazy-load hook + collapsible legends for any leaflet map
add_landslides <- function(map) {
  map |>
    htmlwidgets::onRender("
      function(el, x) {
        var map = this, data = null, colMap = {}, requested = false;
        var LS_GROUP = 'Landslides v14 (Brideau et al. 2026)';

        // Tally data arrives with the points (session$sendCustomMessage('ls_tally', ...))
        window._lsOnData = function(d) {
          data = d; colMap = {};
          for (var i = 0; i < data.levels.length; i++) colMap[data.levels[i]] = data.colors[i];
          run();
        };
        if (!window._lsHandler && window.Shiny) {
          window._lsHandler = true;
          Shiny.addCustomMessageHandler('ls_tally', function(d) { if (window._lsOnData) window._lsOnData(d); });
        }

        // ---- Landslide tally control (collapsible) ----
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
          this._title = title; this._body = body;
          return d;
        };
        ctl.addTo(map);

        function update() {
          if (!data) { ctl._title.textContent = 'Loading landslides...'; ctl._body.innerHTML = ''; return; }
          var b = map.getBounds(), counts = {}, total = 0;
          for (var i = 0; i < data.lat.length; i++) {
            if (b.contains([data.lat[i], data.lng[i]])) {
              counts[data.type[i]] = (counts[data.type[i]] || 0) + 1; total++;
            }
          }
          var rows = Object.keys(counts).sort(function(a,b){return counts[b]-counts[a];});
          ctl._title.textContent = 'Landslides in view: ' + total.toLocaleString();
          var html = '';
          rows.forEach(function(t){
            html += '<div style=\"display:flex;align-items:center;margin:2px 0\">' +
              '<span style=\"width:10px;height:10px;border-radius:50%;margin-right:6px;' +
              'background:' + (colMap[t]||'#999') + ';display:inline-block\"></span>' +
              '<span style=\"flex:1\">' + t + '</span>' +
              '<b style=\"margin-left:8px\">' + counts[t].toLocaleString() + '</b></div>';
          });
          ctl._body.innerHTML = html;
        }
        var run = update.bind(ctl);
        map.on('moveend', run); run();

        // ---- Request the points from the server the first time the layer is switched on ----
        map.on('overlayadd', function(e){
          if (e.name === LS_GROUP && !requested && window.Shiny) {
            requested = true;
            Shiny.setInputValue('ls_load', Date.now(), {priority: 'event'});
          }
        });

        // ---- Tie tally visibility to the Landslides layer toggle (off by default) ----
        var tallyEl = ctl.getContainer();
        tallyEl.style.display = 'none';
        map.on('overlayadd',    function(e){ if (e.name === 'Landslides v14 (Brideau et al. 2026)'){ tallyEl.style.display = 'block'; run(); } });
        map.on('overlayremove', function(e){ if (e.name === 'Landslides v14 (Brideau et al. 2026)'){ tallyEl.style.display = 'none'; } });

        // ---- Make standard leaflet legends collapsible (lidar, Points, Polygons, etc.) ----
        function makeLegendsCollapsible() {
          var legs = el.querySelectorAll('.leaflet-control.legend, .info.legend');
          for (var i = 0; i < legs.length; i++) {
            (function(lg){
              if (lg._collapsible) return;
              lg._collapsible = true;
              var wrap = document.createElement('div');
              while (lg.firstChild) wrap.appendChild(lg.firstChild);
              // The title moves into a header row that stays visible when collapsed
              // (addLegend puts it in a <strong> inside its own div at the top)
              var st = wrap.querySelector('strong');
              var hdr = document.createElement('div');
              hdr.style.cssText = 'cursor:pointer;font-weight:bold;display:flex;' +
                'align-items:center;justify-content:space-between';
              var title = document.createElement('span');
              title.textContent = st ? st.textContent : 'Legend';
              if (st) { var box = st.parentNode === wrap ? st : st.parentNode; box.parentNode.removeChild(box); }
              var caret = document.createElement('span');
              caret.style.marginLeft = '8px';
              hdr.appendChild(title); hdr.appendChild(caret);
              wrap.style.marginTop = '3px';
              lg.appendChild(hdr); lg.appendChild(wrap);
              var collapsed = window.innerWidth <= 768;   // start collapsed on phones
              wrap.style.display = collapsed ? 'none' : 'block';
              caret.innerHTML = collapsed ? '&#9656;' : '&#9662;';
              L.DomEvent.disableClickPropagation(hdr);
              hdr.onclick = function(){
                collapsed = !collapsed;
                wrap.style.display = collapsed ? 'none' : 'block';
                caret.innerHTML = collapsed ? '&#9656;' : '&#9662;';
              };
            })(legs[i]);
          }
          titleLayers();
        }

        // ---- Basemap / layer list: a title, and collapsible on desktop (wrsl.css) ----
        // The list is rebuilt whenever a report adds its layers, so the state is kept here
        var layersCollapsed = false;
        function titleLayers() {
          var lc = el.querySelector('.leaflet-control-layers');
          if (!lc || lc.querySelector('.layers-hdr')) return;
          var hdr = document.createElement('div');
          hdr.className = 'layers-hdr';
          hdr.innerHTML = '<span>Basemaps and layers</span><span style=\"margin-left:8px\"></span>';
          lc.insertBefore(hdr, lc.firstChild);
          function apply() {
            lc.classList.toggle('layers-collapsed', layersCollapsed);
            hdr.lastChild.innerHTML = layersCollapsed ? '&#9656;' : '&#9662;';
          }
          L.DomEvent.disableClickPropagation(hdr);
          hdr.onclick = function(){ layersCollapsed = !layersCollapsed; apply(); };
          apply();
        }
        makeLegendsCollapsible();
        map.on('overlayadd', makeLegendsCollapsible);
        map.on('overlayremove', makeLegendsCollapsible);
        // legends added after a run arrive via leafletProxy, so watch the control corners too
        var corners = el.querySelector('.leaflet-control-container');
        if (corners && window.MutationObserver)
          new MutationObserver(makeLegendsCollapsible).observe(corners, {childList: true, subtree: true});
      }
    ")
}

# Session expiry countdown (footer). The server keepalive holds the session for keepalive_s;
# after that shinyapps.io drops it after idle_timeout_s with no traffic (instance idle
# timeout setting), so any input/output resets the clock. This is an estimate, client-side.
keepalive_s    <- 15 * 60
idle_timeout_s <- 15 * 60
session_countdown_js <- tags$script(HTML(sprintf("
  (function(){
    var keepaliveEnd = null, lastActivity = Date.now(), timer = null;
    var idleMs = %d * 1000;
    function touch(){ lastActivity = Date.now(); }
    function tick(){
      var el = document.getElementById('session-countdown');
      if (!el || keepaliveEnd === null) return;
      if (Date.now() < keepaliveEnd) { el.textContent = ''; return; }   // hidden while keepalive holds the session
      var left = Math.max(0, Math.max(keepaliveEnd, lastActivity) + idleMs - Date.now());
      var m = Math.floor(left / 60000), s = Math.floor(left %% 60000 / 1000);
      el.textContent = ' · session expires in ~' + m + ':' + (s < 10 ? '0' : '') + s;
      el.style.color = left < 5 * 60000 ? '#c0392b' : '';
    }
    $(document).on('shiny:connected', function(){
      keepaliveEnd = Date.now() + %d * 1000; touch(); tick();
      timer = setInterval(tick, 1000);
    });
    $(document).on('shiny:inputchanged shiny:value', touch);
    $(document).on('shiny:disconnected', function(){
      clearInterval(timer);
      var el = document.getElementById('session-countdown');
      if (el) el.textContent = ' · session expired';
    });
  })();", idle_timeout_s, keepalive_s)))

# UI ###########################################################################

# new_ws2 <- st_read(conn, query = "SELECT * FROM fwa_named WHERE gnis_name = 'Bowser River'") %>% mutate(area_km2 = area_m2/(1000*1000))
# new_ws2 <- st_read(conn, query = "SELECT * FROM fwa_named WHERE gnis_name = 'Bowron River'") %>% mutate(area_km2 = area_m2/(1000*1000))
# new_ws2 <- st_read(conn, query = "SELECT * FROM fwa_named WHERE gnis_name = 'Nithi River'") %>% mutate(area_km2 = area_m2/(1000*1000))
# new_ws2 <- st_read(conn, query = "SELECT * FROM fwa_named WHERE gnis_name = 'Parsnip River'") %>% mutate(area_km2 = area_m2/(1000*1000))

ui <- function(request)   # function of request so URL bookmarks restore inputs

  tagList(useShinyjs(),
          disconnectMessage(text = "Your session timed out or lost its connection. Reload to return to your selected watershed.",
                            refresh = "Reload"),
          # ?v= changes whenever the file does, so browsers don't keep a stale cached copy
          navbarPage(id = "main_nav",
                     theme = paste0("css/wrsl.css?v=", as.integer(file.mtime("www/css/wrsl.css"))),
                     title = tags$img(src = "images/watershedbc-wordmark.svg", class = "navbar-logo",
                                      style = "max-height:30px;", alt = "watershedBC"),
                     windowTitle = "watershedBC",
                     collapsible = TRUE,
                     header = tagList(
                     tags$head(
                       map_head_tags,
                       tags$script(HTML("document.addEventListener('DOMContentLoaded', function(){
                                        if (window.innerWidth < 768) document.body.classList.add('side-collapsed'); });")),
                       tags$link(rel = "icon", href = "images/watrs-favicon.png"),
                       session_countdown_js,
                       tags$script(src = "js/track.js")),
                     tags$style(HTML(".table-scroll {max-height: 200px; overflow-y: auto;}
                              .nav-tabs > li > a { font-size: 13px; padding: 6px 10px; }
                              .caption-box { background: #f8f9fa; border-left: 4px solid #337ab7;
                                            padding: 10px 14px; margin: 6px 0 18px 0;
                                            font-size: 12px; color: #444; line-height: 1.5; }
                              .btn-default.shiny-download-link {display: block; width: 100%; margin-bottom: 4px;
                                                                font-size: 12px; padding: 4px 10px; text-align: left;}
                              downloadAllSpatial {background-color: #337ab7; color: #fff; border-color: #2e6da4;
                                                   font-weight: bold; margin-bottom: 8px; }
                              .downloads-section h5 { margin-top: 10px; margin-bottom: 6px; }
                              .report-downloads { margin-bottom: 8px; }
                              .report-downloads .btn-default.shiny-download-link {display: inline-block; width: auto; margin-right: 6px;}
                              .report-downloads .btn-success {margin-right: 6px; margin-bottom: 4px;}
                              #report_tabs { margin-bottom: 10px; border-bottom: 2px solid #337ab7; padding-bottom: 4px; }
                              #report_tabs > li > a { padding: 5px 12px; }
                              #report_tabs .report-close { margin-left: 8px; font-weight: bold; opacity: 0.6; }
                              #report_tabs .report-close:hover { opacity: 1; color: #c9302c; }
                              #report_tabs .report-eye { margin-right: 6px; cursor: pointer; }
                              #report_tabs .report-eye.off { opacity: 0.3; text-decoration: line-through; }"))),
                     
                     tabPanel(title = "watershedBC Prototype",
                              
                              # modalDialog(HTML(tooltip_startup_popup),
                              #             title = "Disclaimer: watershedBC is a prototype",
                              #             size = "m", easyClose = FALSE,
                              #             footer = modalButton("I accept the disclaimer")),
                              
                              #### ROW ####
                              shiny::fluidRow(
                                
                                # ── LEFT SIDEBAR ──────────────────────────────────────────────────────
                                shiny::column(width = 2, 
                                              id = "side_col",
                                              shiny::h3("Get started"),
                                              shiny::HTML("<b>1</b> — Click anywhere on the map<br>
                                                           <b>2</b> — Confirm the delineation pop-up<br>
                                                           <b>3</b> — Select modules and click <b>Run Report</b>"), br(), br(),
                                              
                                              shiny::selectizeInput(inputId = "psql_zoom_to_name",
                                                                    label = "Or search by watershed name",
                                                                    choices = NULL, selected = "", multiple = FALSE),
                                              shiny::actionButton(inputId = "zoom_to_button", label = "Zoom to..",
                                                                  icon("paper-plane"),
                                                                  style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                                              br(), br(),
                                              
                                              shiny::radioButtons(
                                                inputId  = "watershed_source",
                                                label    = "Watershed data source",
                                                selected = "Freshwater Atlas Named Watersheds",
                                                choices  = c("Freshwater Atlas Named Watersheds",
                                                             "Freshwater Atlas by Stream Order",
                                                             "Custom Basin at Point of Interest",
                                                             "Water Survey of Canada Basins",
                                                             "Coastal Watersheds with Typing",
                                                             "Coastal Important Fisheries Watersheds",
                                                             AOI_DRAWN)),
                                              
                                              # ── Watershed source tooltips ────────────────────────────────────── ####
                                              radioTooltip(id = "watershed_source",
                                                           choice = "Freshwater Atlas Named Watersheds",
                                                           title  = paste0("Named drainage polygons from BC's Freshwater Atlas (FWA). ",
                                                                           "~11,500 named systems province-wide. Each polygon represents the area ",
                                                                           "draining to a named reach. Best starting point for most analyses. ",
                                                                           "Click the map to select the smallest named watershed at that point."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "watershed_source",
                                                           choice = "Freshwater Atlas by Stream Order",
                                                           title  = paste0("FWA watershed units summarised by Strahler stream order (~1.35 million units). ",
                                                                           "Smaller polygons in headwaters, larger polygons near mainstems. ",
                                                                           "Use for detailed sub-watershed delineation where named polygons are too coarse."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "watershed_source",
                                                           choice = "Custom Basin at Point of Interest",
                                                           title  = paste0("Pre-delineated drainage basins at ~1 km pour-point spacing across BC (~946k basins). ",
                                                                           "Delineated with WhiteboxTools from the Copernicus GLO-30 DEM. ",
                                                                           "Use when your point of interest does not coincide with a named stream or WSC gauge."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "watershed_source",
                                                           choice = "Water Survey of Canada Basins",
                                                           title  = paste0("Official drainage basins for Water Survey of Canada (WSC) hydrometric stations ",
                                                                           "(~2,900 gauged basins in BC and Yukon). ",
                                                                           "Clicking the map selects the nearest active or discontinued WSC gauge basin. ",
                                                                           "Best for comparing modelled discharge against observed streamflow records."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "watershed_source",
                                                           choice = "Coastal Watersheds with Typing",
                                                           title  = paste0("Coastal watershed basins from the Detailed Coastal Watershed Basin Model (DCWBM) ",
                                                                           "with hydrological regime typing (rain-dominated, hybrid, nival, glacial) ",
                                                                           "based on 1991–2020 climate normals at 100 m resolution. ",
                                                                           "Developed by the BC Ministry of Forests for the coastal hydrology program."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "watershed_source",
                                                           choice = "Coastal Important Fisheries Watersheds",
                                                           title  = paste0("Important Fisheries Watersheds (IFW) along the BC coast — a subset of the DCWBM ",
                                                                           "coastal basins identified as priority systems for Pacific salmon and other fish species. ",
                                                                           "Includes watershed typing and key biological attributes."),
                                                           placement = "right", trigger = "hover"),

                                              radioTooltip(id = "watershed_source",
                                                           choice = AOI_DRAWN,
                                                           title  = paste0("Draw any area on the map instead of picking a watershed: click to add corners, ",
                                                                           "then click the first corner again to close it. The report summarises everything inside the area. ",
                                                                           "A drawn area is not a drainage basin, so streamflow is not estimated for it."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              br(),
                                              
                                              # ── Module checkboxes ────────────────────────────────────────────── ####
                                              shiny::checkboxGroupInput(
                                                inputId  = "run_modules",
                                                label    = "Modules to include in report",
                                                selected = c("Streamflow and Freshwater", "Forest Disturbance"
                                                             # "CEF Human Disturbance - 2021", "Stream Profile",
                                                             # "Water Allocations", "ClimateBC",
                                                             # "Snow Remote Sensing", "Landslide Zonation", "Satellite Imagery"
                                                ),
                                                choices  = c("Streamflow and Freshwater", "Forest Disturbance",
                                                             "CEF Human Disturbance - 2021", "Stream Profile",
                                                             "Water Allocations", "Groundwater", "ClimateBC",
                                                             "Snow Remote Sensing", "Landslide Zonation", "Satellite Imagery"
                                                )),
                                              
                                              # ── Module tooltips ──────────────────────────────────────────────── ####
                                              radioTooltip(id = "run_modules", choice = "Streamflow and Freshwater",
                                                           title = paste0("Estimates mean annual and daily discharge by scalling a similar WSC gauge to the watershed of interest."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Forest Disturbance",
                                                           title = paste0("Retrieves wildfire perimeters and consolidated cutblock polygons from 1900–present. ",
                                                                          "Computes annual and cumulative disturbed area, and a Simplified Equivalent Clearcut ",
                                                                          "Area (ECA) index assuming 60-year recovery for both fire and harvest."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "CEF Human Disturbance - 2021",
                                                           title = paste0("The Cumulative Effects Framework (CEF) consolidated human disturbance footprint for 2021. ",
                                                                          "Integrates roads, cutblocks, pipelines, transmission lines, urban areas, and other ",
                                                                          "anthropogenic features into a single spatial layer. Source: BC Data Catalogue."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Stream Profile",
                                                           title = paste0("Extracts longitudinal elevation profiles for the main stem and up to five major tributaries ",
                                                                          "using XYZ vertex coordinates embedded in the Freshwater Atlas stream network. "),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Water Allocations",
                                                           title = paste0("Water licences, approvals, applications, restrictions and reserves in the watershed, ",
                                                                          "and licensed demand by month against estimated streamflow (environmental flow needs). ",
                                                                          "For licences anywhere in BC, use the Water licences tool on the map."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Groundwater",
                                                           title = paste0("Mapped aquifers, water wells (GWELLS), lithology, pumping tests and well capture zones ",
                                                                          "within the watershed. For well logs along a line, use the Groundwater tool on the map."),
                                                           placement = "right", trigger = "hover"),

                                              radioTooltip(id = "run_modules", choice = "ClimateBC",
                                                           title = paste0("Extracts watershed-averaged climate normals for four periods (1961–1990 to 1991–2020) ",
                                                                          "and future projections under SSP1-2.6, SSP2-4.5, SSP3-7.0, and SSP5-8.5 scenarios from ",
                                                                          "ClimateBC (Wang et al. 2016) at 800 m resolution. Variables: MAT, MAP, PAS, CMD."),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Snow Remote Sensing",
                                                           title = paste0("Day-of-year snow cover probability by elevation and snow season duration from MODIS"),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Landslide Zonation",
                                                           title = paste0("Preliminary rule-based landslide susceptibility model combining mean annual precipitation and terrain slope (%)"),
                                                           placement = "right", trigger = "hover"),
                                              
                                              radioTooltip(id = "run_modules", choice = "Satellite Imagery",
                                                           title = paste0("Cloud-free satellite imagery from 1985–1990, 2020–2023 and 2023"),
                                                           placement = "right", trigger = "hover"),
                                              br(),
                                              shiny::actionButton(inputId = "run_button", label = "Run Report",
                                                                  icon("paper-plane"),
                                                                  style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                                              br(), br(),
                                              textOutput(outputId = "ws_run"),
                                              textOutput(outputId = "ws_selection_pred_time"),
                                              br(), br()
                                ),
                                
                                # ── MAIN PANEL ──────────────────────────────────────────────────────── ####
                                shiny::column(width = 10, id = "main_col",
                                              
                                              tags$button(id = "toggle_side", class = "btn btn-default btn-sm",
                                                          style = "margin-bottom:6px;",
                                                          onclick = "document.body.classList.toggle('side-collapsed');
                                                                     setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 50);",
                                                          icon("bars"), "Menu"),
                                              
                                              leafletOutput("mymap", height = "700px") %>% withSpinner(color = "steelblue"),
                                              
                                              map_toolbar,
                                              profile_panel_ui,
                                              gwxs_ui("gwxs"),
                                              # NOTE: "Delineation on map click" checkbox removed.
                                              # Clicking the map now triggers a confirmation pop-up automatically.
                                              
                                              br(),
                                              h3(htmlOutput(outputId = "ws_selection")),
                                              
                                              #### RESULTS TABSET ####
                                              # One tab per report: "Current report" (filled by Run Report) and the
                                              # reports kept with "Keep this report" (app_17; server: KEPT REPORTS)
                                              tags$script(HTML("
                                                // Eye (show / hide on the map) on every report tab; a kept tab also gets a
                                                // new title and a close (x). Shiny can't rename a tab, so the link is edited.
                                                // (Shiny requires a one-argument handler, so the retry lives in decorate())
                                                Shiny.addCustomMessageHandler('report_tab_decorate', function(m) { decorate(m, 0); });
                                                function decorate(m, tries) {
                                                  var a = document.querySelector('#report_tabs a[data-value=\"' + m.value + '\"]');
                                                  if (!a) {   // a tab inserted in the same flush may not be in the page yet
                                                    if (tries < 40) setTimeout(function() { decorate(m, tries + 1); }, 50);
                                                    return;
                                                  }
                                                  if (m.label) a.textContent = m.label;
                                                  a.querySelectorAll('.report-eye, .report-close').forEach(function(e) { e.remove(); });
                                                  var eye = document.createElement('span');
                                                  eye.className = 'report-eye' + (m.hidden ? ' off' : '');
                                                  eye.title = 'Show / hide this watershed on the map';
                                                  eye.innerHTML = '&#128065;';
                                                  eye.addEventListener('click', function(e) {
                                                    e.preventDefault(); e.stopPropagation();
                                                    eye.classList.toggle('off');
                                                    Shiny.setInputValue('toggle_report_map', m.value, {priority: 'event'});
                                                  });
                                                  a.insertBefore(eye, a.firstChild);
                                                  if (m.closable) {
                                                    var x = document.createElement('span');
                                                    x.className = 'report-close'; x.innerHTML = '&times;'; x.title = 'Close this report';
                                                    x.addEventListener('click', function(e) {
                                                      e.preventDefault(); e.stopPropagation();
                                                      Shiny.setInputValue('close_report', m.value, {priority: 'event'});
                                                    });
                                                    a.appendChild(x);
                                                  }
                                                }")),
                                              tabsetPanel(id = "report_tabs", type = "pills",
                                                          tabPanel(title = "Current report", value = "report", report_ui("report")))
                                )   # end column width=10
                              )),
                     tabPanel(title = "Seek-o-cat", value = "seekocat", seeko_ui("seeko")),
                     tabPanel(title = "How to use", value = "guide", guide_ui()),
                     tabPanel(title = "Disclaimer", HTML(tooltip_startup_popup)),
                     
                     # "Usage" tab is admin-only: inserted server-side after login (see ADMIN below)

                     navbarMenu("Other experimental apps",
                                HTML("<a href='http://bcgov-env.shinyapps.io/nbchydro/' target='_blank'>RemoteLogger Hydrology Data</a>"),
                                HTML("<a href='http://bcgov-env.shinyapps.io/nbcclim/' target='_blank'>Northern BC Climate Research</a>"),
                                ),    # end fluidRow
                     
                     #### FOOTER ####
                     footer = tagList(
                     shiny::fluidRow(
                       shiny::column(width = 12,
                                     HTML("watershedBC is a <b>prototype</b> — results are not validated and should not be used for regulatory or engineering decisions.<br>
                                                     <b>More info:</b> <a href='https://github.com/Wat-RS/watershedBC/' target='_blank'>https://github.com/Wat-RS/watershedBC/</a> |
                                                     Contact: <i>alex.bevington@unbc.ca</i>"), br())),
                     
                     shiny::fluidRow(
                       shiny::column(width = 12, class = "wrsl-footer",
                                     HTML("<a href='https://watershedlab.ca' target='_blank'>Watershed Remote Sensing Lab</a>,
                                           University of Northern British Columbia"),
                                     textOutput("visit_count", inline = TRUE),
                                     tags$span(id = "session-countdown"),
                                     uiOutput("admin_link", inline = TRUE))))))
          # shiny::fluidRow(
          #              shiny::column(width = 12,
          #                            style = "background-color:#003366; border-top:2px solid #fcba19;",
          #                            tags$footer(class = "footer",
          #                                        tags$div(class = "container",
          #                                                 style = "display:flex; justify-content:center; flex-direction:column; text-align:center; height:46px;",
          #                                                 tags$ul(style = "display:flex; flex-direction:row; flex-wrap:wrap; margin:0; list-style:none; align-items:center; height:100%;",
          #                                                         tags$li(a(href="https://www2.gov.bc.ca/gov/content/home","Home",style="font-size:1em;font-weight:normal;color:white;padding-left:5px;padding-right:5px;border-right:1px solid #4b5e7e;")),
          #                                                         tags$li(a(href="https://www2.gov.bc.ca/gov/content/home/disclaimer","Disclaimer",style="font-size:1em;font-weight:normal;color:white;padding-left:5px;padding-right:5px;border-right:1px solid #4b5e7e;")),
          #                                                         tags$li(a(href="https://www2.gov.bc.ca/gov/content/home/privacy","Privacy",style="font-size:1em;font-weight:normal;color:white;padding-left:5px;padding-right:5px;border-right:1px solid #4b5e7e;")),
          #                                                         tags$li(a(href="https://www2.gov.bc.ca/gov/content/home/accessibility","Accessibility",style="font-size:1em;font-weight:normal;color:white;padding-left:5px;padding-right:5px;border-right:1px solid #4b5e7e;")),
          #                                                         tags$li(a(href="https://www2.gov.bc.ca/gov/content/home/copyright","Copyright",style="font-size:1em;font-weight:normal;color:white;padding-left:5px;padding-right:5px;border-right:1px solid #4b5e7e;")),
          #                                                         tags$li(a(href="https://www2.gov.bc.ca/StaticWebResources/static/gov3/html/contact-us.html","Contact",style="font-size:1em;font-weight:normal;color:white;padding-left:5px;padding-right:5px;")))))))))


caption <- function(...) {
  HTML(paste0('<div class="caption-box">', ..., '</div>'))
}

# SERVER #######################################################################

server <- function(input, output, session) {

  # Detailed usage events (www/js/track.js + functions_monitoring/usage_events.R)
  session$userData$track <- usage_events_server(input, session)

  lidar_profile_server(input, output, session)
  snow_server(input, output, session)
  station_networks_server(input, output, session)
  gwxs_server("gwxs")              # well log cross-section tool (app_12)
  wlmap_server("wlmap")            # province-wide water licence points (app_15)
  seeko_server("seeko", active = reactive(identical(input$main_nav, "seekocat")))   # EcoCat search tab (app_16)

  # Watershed reports (app_17_report.R): one live report that Run Report fills, plus the
  # reports the user kept (see KEPT REPORTS below)
  MAX_KEPT     <- 8L                                  # each kept report holds its rasters in memory
  live_id      <- "report"
  reports      <- list(report = report_server("report"))   # module id -> report API
  kept_ids     <- character()                         # kept report ids
  kept_info    <- list()                              # id -> list(name, area_km2, outline, label)
  n_made       <- 1L                                  # report instances created (for unique ids)
  n_kept_total <- 0L                                  # numbering of kept tabs
  sel_n        <- 0L                                  # selections made so far
  live_run_sel <- -1L                                 # selection the live report was run on
  live         <- function() reports[[live_id]]
  shinyjs::hide("report_tabs")                        # tab row appears once a report is kept
  
  # 1. SETUP ───────────────────────────────────────────────────────────────────── ####
  
  updateSelectizeInput(session, "psql_zoom_to_name", choices = c("", names$name), server = TRUE)
  
  session_start <- Sys.time() %>% format("%Y-%m-%d %H:%M:%S %Z", tz = "UTC")
  session_token <- session$token

  # Visitor counter: log this app open, then show distinct sessions in the footer
  tryCatch(
    dbExecute(conn, "INSERT INTO usage (date_time, session_token, action) VALUES ($1, $2, 'app open')",
              params = list(session_start, session_token)),
    error = function(e) message("Visit log failed: ", conditionMessage(e)))
  output$visit_count <- renderText({
    n <- get_visit_count()
    if (is.na(n)) "" else paste0(" · ", format(n, big.mark = ","), " visits since Dec 2023")
  })
  
  new_ws           <- reactiveVal()
  basin_source     <- reactiveVal()
  pending_click    <- reactiveVal(NULL)   # stores lat/lng awaiting confirmation
  ws_point         <- reactiveVal(NULL)   # lat/lng of the delineated watershed, saved in the URL bookmark
  ws_poly          <- reactiveVal(NULL)   # corners of a drawn area (app_14), saved in the URL bookmark instead
  restore_trigger  <- reactiveVal(NULL)   # set on bookmark restore to re-run delineation
  restore_poly     <- reactiveVal(NULL)   # set on bookmark restore to re-apply a drawn area

  # Keepalive: stops shinyapps.io dropping idle sessions, for the first keepalive_s only
  # (after that the normal idle timeout applies, so forgotten tabs don't burn active hours)
  keepalive_until <- Sys.time() + keepalive_s
  observe({ if (Sys.time() < keepalive_until) invalidateLater(60000); NULL })

  # 1b. URL BOOKMARK ──────────────────────────────────────────────────────────── ####
  #     Only the delineation point is stored; watershed_source and run_modules come
  #     along as ordinary inputs. Everything transient is excluded from the URL.
  onBookmark(function(state) {
    state$values$ws_point <- ws_point()
    state$values$ws_poly  <- ws_poly()
  })
  onBookmarked(function(url) {
    updateQueryString(url)
  })
  onRestore(function(state) {
    pt <- state$values$ws_point
    pl <- state$values$ws_poly
    if (length(pl$lng) >= 3 && length(pl$lng) == length(pl$lat)) {
      restore_poly(cbind(as.numeric(unlist(pl$lng)), as.numeric(unlist(pl$lat))))
    } else if (!is.null(pt$lat) && !is.null(pt$lng)) {
      pending_click(list(lat = as.numeric(pt$lat), lng = as.numeric(pt$lng)))
      restore_trigger(Sys.time())
    }
  })
  bookmark_selection <- function() {
    setBookmarkExclude(c("btn_confirm_delineate", "zoom_to_button", "run_button", "ls_load",
                         "psql_zoom_to_name",
                         "delineate_mode", "profile_mode", "profile_line", "profile_close", "snow_mode", "snow_click", "stn_load", "aoi_polygon",
                         "main_nav",
                         grep("^admin_|^mymap_|^plotly_|^\\.clientValue|^gwxs-|^wlmap-|^seeko-", names(input), value = TRUE),
                         # report module (app_17): only the Daily/Weekly/Monthly toggle is kept in the URL
                         "report_tabs", "close_report", "toggle_report_map",
                         setdiff(grep("^report(_[0-9]+)?-", names(input), value = TRUE), "report-discharge_step")))
    session$doBookmark()
  }
  
  output$mymap <- renderLeaflet({
    initial_map %>%
      add_profile_tool() %>%
      gwxs_add_tool("gwxs") %>%
      wlmap_add_tool("wlmap") %>%
      add_snow_tool() %>%
      add_aoi_draw_tool() %>%
      add_delineate_tool(AOI_DRAWN) %>%     # after the other tools: it reads their state
      add_station_networks() %>%
      add_landslides() %>%
      addLayersControl(
        baseGroups    = BASE_GROUPS,
        overlayGroups = REF_OVERLAYS,
        options = layersControlOptions(collapsed = TRUE)) %>%
      hideGroup("Landslides v14 (Brideau et al. 2026)") %>%
      fitBounds(-140, 48, -113, 60)
  })

  # Landslide points are sent only when the layer is first switched on (per map render)
  observeEvent(input$ls_load, {
    leafletProxy("mymap") %>% add_landslide_points()
    session$sendCustomMessage("ls_tally", ls_tally_data)
  })

  # 2. MAP CLICK → CONFIRMATION MODAL ─────────────────────────────────────────── ####
  #    Replaces the old "Watershed Delineation on Map Click" checkbox.
  #    A click on the map stores the coordinates and shows a modal asking the
  #    user to confirm before triggering the (potentially slow) PostGIS query.
  
  observeEvent(input$mymap_click, {
    
    if (isFALSE(input$delineate_mode)) return() # Delineate watershed button is off (app_5)
    if (isTRUE(input$profile_mode)) return()   # drawing an elevation profile line
    if (isTRUE(input[["gwxs-mode"]])) return() # drawing a well cross-section line
    if (isTRUE(input[["wlmap-mode"]])) return() # Water licences tool on: clicks show licences
    if (isTRUE(input$snow_mode))    return()   # Snow layer on: clicks show snow values
    if (input$watershed_source == AOI_DRAWN) return()   # clicks draw the area (app_14)
    point <- input$mymap_click
    pending_click(list(lat = point$lat, lng = point$lng))
    
    showModal(modalDialog(
      title = "Delineate watershed at this location?",
      HTML(paste0(
        "<b>Clicked location</b><br>",
        "Lat: ", round(point$lat, 5), " &nbsp; Lon: ", round(point$lng, 5), "<br><br>",
        "<b>Data source</b><br>",
        input$watershed_source, "<br><br>",
        "<small><i>Selecting a watershed may take a few seconds depending on the data source.</i></small>")),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("btn_confirm_delineate", "Delineate here", style = "color: #fff; background-color: #337ab7; border-color: #2e6da4")),
      easyClose = TRUE,
      size = "s"
    ))
  })
  
  coast_ifw_data   <- reactiveVal(NULL)
  
  observeEvent(input$watershed_source, {
    
    coastal_sources <- c("Coastal Important Fisheries Watersheds")
    
    if (input$watershed_source %in% coastal_sources) {
      
      # Load from PostGIS on first use only
      if (is.null(coast_ifw_data())) {
        withProgress(message = "Loading coastal watersheds...", max = 1, {
          incProgress(0.3, detail = "Querying database...")
          
          ifw <- st_read(conn,
                         query = 'SELECT "WSNAME", area_km2,
                            ST_SimplifyPreserveTopology(geom, 100) AS geom
                     FROM dcwbm_bsn_typed_ifw_1991_2020_100m',
                         quiet = TRUE) %>%
            st_transform(4326)
          
          coast_ifw_data(ifw)
          incProgress(0.7, detail = "Done.")
        })
      }
      
      # Add to map and show
      leafletProxy("mymap") %>%
        clearGroup("Coast - IFW") %>%
        addPolygons(data        = coast_ifw_data(),
                    weight      = 2,
                    fillColor   = "green",
                    fillOpacity = 0,
                    color       = "grey",
                    group       = "Coast - IFW",
                    label       = coast_ifw_data()$WSNAME) %>%
        showGroup("Coast - IFW")
      
    } else {
      # Hide when a non-coastal source is selected
      leafletProxy("mymap") %>% hideGroup("Coast - IFW")
    }
  })
  
  
  
  # 3. CONFIRMED MAP CLICK → WATERSHED SELECTION ──────────────────────────────── ####
  
  # Same delineation runs for a confirmed click and for a bookmark restore
  observeEvent(input$btn_confirm_delineate, { removeModal(); delineate_pending() })
  observeEvent(restore_trigger(), { delineate_pending() })

  delineate_pending <- function() {

    point_df <- as.data.frame(pending_click())
    
    withProgress(message = "Finding watershed...", max = 1, {
      
      tic()
      incProgress(1, detail = "Querying database...")
      
      if (input$watershed_source == "Freshwater Atlas Named Watersheds") {
        basin_source("FWA")
        bas <- st_read(conn, query = paste0(
          "SELECT * FROM fwa_named
           WHERE ST_Intersects(geom, ST_Transform(ST_SetSRID(ST_MakePoint(",
          point_df$lng, ",", point_df$lat, "), 4326), 3005))
           ORDER BY area_m2 ASC LIMIT 1"))
        if (nrow(bas) > 0) {
          bas <- bas %>% st_cast("POLYGON", warn = FALSE) %>%
            mutate(area_km2 = area_m2 / 1e6)
        }
      }
      
      if (input$watershed_source == "Freshwater Atlas by Stream Order") {
        basin_source("FWA Order")
        bas <- st_read(conn, query = paste0(
          "SELECT * FROM fwa_rollup
           WHERE ST_Intersects(geom, ST_Transform(ST_SetSRID(ST_MakePoint(",
          point_df$lng, ",", point_df$lat, "), 4326), 3005))
           ORDER BY area_m2 ASC LIMIT 1"))
        bas <- bas %>% st_cast("POLYGON", warn = FALSE)
        bas$overl <- bas %>% st_intersects(
          point_df %>% st_as_sf(coords = c("lng","lat"), crs = 4326) %>% st_transform(st_crs(bas)),
          sparse = FALSE)
        bas <- bas[bas$overl == TRUE, ] %>% mutate(area_m2 = as.numeric(st_area(.)))
        if (nrow(bas) > 0)
          bas <- bas %>% mutate(area_km2 = area_m2 / 1e6) %>%
          rename(gnis_name = id, gnis_id = iFWA)
      }
      
      if (input$watershed_source == "Custom Basin at Point of Interest") {
        basin_source("basinsv4")
        bas <- st_read(conn, query = paste0(
          "SELECT * FROM basinsv4
           WHERE ST_Intersects(geom, ST_Transform(ST_SetSRID(ST_MakePoint(",
          point_df$lng, ",", point_df$lat, "), 4326), 3005))
           ORDER BY area_m2 ASC LIMIT 1"))
        if (nrow(bas) > 0)
          bas <- bas %>% mutate(area_km2 = area_m2 / 1e6) %>%
          rename(gnis_name = id, gnis_id = basin) %>%
          ms_simplify(keep = 0.5)
      }
      
      if (input$watershed_source == "Water Survey of Canada Basins") {
        basin_source("WSC")
        point_sf  <- st_as_sf(point_df, coords = c("lng","lat"), crs = 4326)
        wsc_pp_id <- wsc_pp %>%
          mutate(dist = as.numeric(st_distance(., point_sf))) %>%
          filter(dist == min(dist)) %>% pull(stationnum)
        bas <- st_read(conn, query = paste0(
          "SELECT stationnum,name,area,geometry FROM wsc_drainagebasin_clean_3005
           WHERE stationnum = '", wsc_pp_id, "'")) %>% rename(geom = geometry)
        bas <- bas %>% rmapshaper::ms_simplify(keep = 0.8)
        if (nrow(bas) > 0)
          bas <- bas %>%
          mutate(gnis_name = paste0(stationnum, " ", name),
                 gnis_id   = stationnum,
                 area_km2  = area / 1e6) %>%
          ms_simplify(keep = 0.5) %>%
          st_transform(crs = 3005)
      }
      
      if (input$watershed_source == "Coastal Watersheds with Typing") {
        basin_source("COAST")
        bas <- st_read(conn, query = paste0(
          "SELECT * FROM dcwbm_bsn_typed_1991_2020_100m
           WHERE ST_Intersects(geom, ST_Transform(ST_SetSRID(ST_MakePoint(",
          point_df$lng, ",", point_df$lat, "), 4326), 3005))
           ORDER BY area_km2 ASC LIMIT 1"))
        if (nrow(bas) > 0)
          bas <- bas %>% rename(gnis_name = iFWA) %>%
          mutate(gnis_id = gnis_name) %>%
          ms_simplify(keep = 0.5)
      }
      
      if (input$watershed_source == "Coastal Important Fisheries Watersheds") {
        basin_source("COAST_IFW")
        bas <- st_read(conn, query = paste0(
          "SELECT * FROM dcwbm_bsn_typed_ifw_1991_2020_100m
           WHERE ST_Intersects(geom, ST_Transform(ST_SetSRID(ST_MakePoint(",
          point_df$lng, ",", point_df$lat, "), 4326), 3005))
           ORDER BY area_km2 ASC LIMIT 1"))
        if (nrow(bas) > 0)
          bas <- bas %>% rename(gnis_name = WSNAME) %>%
          mutate(gnis_id = gnis_name) %>%
          ms_simplify(keep = 0.5)
      }
      
      if (nrow(bas) > 0) {
        bas_4326 <- bas %>% st_transform(4326)
        new_ws(bas)
        
        output$ws_selection <- renderText({
          base_text <- paste0("You selected <b>", new_ws()$gnis_name, "</b> (",
                              format(round(as.numeric(new_ws()$area_km2), 0), big.mark = ","),
                              " km²)")
          if ("regime" %in% names(new_ws()))
            paste0(base_text, "<br>Regime: ", new_ws()$regime)
          else base_text
        })
        output$ws_selection_pred_time <- renderText({
          paste0("Estimated run time ~ ",
                 0.5 + round((new_ws()$area_km2 * 0.03) / 60, 1), " min")
        })
        
        bbbb <- st_bbox(bas_4326)
        leafletProxy("mymap") %>% leaflet::clearGroup("Watershed")
        leafletProxy("mymap") %>%
          addPolygons(data = bas_4326, weight = 2, fillOpacity = 0,
                      color = "blue", group = "Watershed") %>%
          fitBounds(bbbb$xmin[[1]], bbbb$ymin[[1]], bbbb$xmax[[1]], bbbb$ymax[[1]])
        
        tictoc <- toc(quiet = TRUE)$callback_msg
        output$ws_run <- renderText({ tictoc })
        
        track_event(session, "watershed", new_ws()$gnis_name, list(area_km2 = round(new_ws()$area_km2, 1), source = basin_source()))
        dbWriteTable(conn, "usage",
                     data.frame(date_time        = as.character(session_start),
                                session_token    = session_token,
                                gnis_name        = new_ws()$gnis_name,
                                gnis_id          = new_ws()$gnis_id,
                                processing_time  = tictoc,
                                action           = "select watershed",
                                area_km2         = round(new_ws()$area_km2, 1),
                                basin_source     = basin_source()),
                     append = TRUE)

        ws_point(as.list(point_df)); ws_poly(NULL)
        bookmark_selection()
      } else {
        showModal(modalDialog(
          title  = "No watershed found",
          "No watershed polygon was found at that location for the selected data source. Try a different source or click a different location.",
          easyClose = TRUE, footer = modalButton("OK")
        ))
      }
    })
  }
  
  # 3b. DRAWN AREA → SELECTION (app_14_draw_aoi.R) ────────────────────────────── ####
  #     The closed polygon stands in for a watershed: same new_ws() shape, so the report
  #     runs on it unchanged apart from the discharge estimate, which is skipped.

  observeEvent(input$aoi_polygon, {
    use_drawn_aoi(cbind(as.numeric(unlist(input$aoi_polygon$lng)), as.numeric(unlist(input$aoi_polygon$lat))))
    session$sendCustomMessage("aoi_clear", TRUE)   # drop the browser sketch, accepted or not
  })
  observeEvent(restore_poly(), { use_drawn_aoi(restore_poly()) })

  use_drawn_aoi <- function(xy) {
    tic()
    bas <- aoi_from_ring(xy)
    if (is.character(bas)) {
      toc(quiet = TRUE)
      showNotification(bas, type = "warning", duration = 8)
      return()
    }
    basin_source("DRAWN")
    new_ws(bas)

    output$ws_selection <- renderText({
      paste0("You drew an area of <b>", format(signif(new_ws()$area_km2, 3), big.mark = ","), " km²</b>",
             "<br><small>Not a drainage basin: streamflow is not estimated for a drawn area.</small>")
    })
    output$ws_selection_pred_time <- renderText({
      paste0("Estimated run time ~ ", 0.5 + round((new_ws()$area_km2 * 0.03) / 60, 1), " min")
    })

    bas_4326 <- st_transform(bas, 4326)
    bbbb <- st_bbox(bas_4326)
    leafletProxy("mymap") %>%
      leaflet::clearGroup("Watershed") %>%
      addPolygons(data = bas_4326, weight = 2, fillOpacity = 0, color = "blue", group = "Watershed") %>%
      fitBounds(bbbb$xmin[[1]], bbbb$ymin[[1]], bbbb$xmax[[1]], bbbb$ymax[[1]])

    tictoc <- toc(quiet = TRUE)$callback_msg
    output$ws_run <- renderText({ tictoc })

    track_event(session, "watershed", bas$gnis_name, list(area_km2 = round(bas$area_km2, 1), source = basin_source()))
    dbWriteTable(conn, "usage",
                 data.frame(date_time        = as.character(session_start),
                            session_token    = session_token,
                            gnis_name        = bas$gnis_name,
                            gnis_id          = bas$gnis_id,
                            processing_time  = tictoc,
                            action           = "select watershed",
                            area_km2         = round(bas$area_km2, 1),
                            basin_source     = basin_source()),
                 append = TRUE)

    ws_poly(list(lng = round(xy[, 1], 5), lat = round(xy[, 2], 5))); ws_point(NULL)
    bookmark_selection()
  }

  # 4. SELECT FROM LIST ────────────────────────────────────────────────────────── ####
  
  observeEvent(input$zoom_to_button, {
    req(input$psql_zoom_to_name != "")
    tic(quiet = TRUE)
    basin_source("FWA")
    
    withProgress(message = "Finding watershed...", max = 1, {
      split_name <- strsplit(strsplit(input$psql_zoom_to_name, "id:")[[1]][2], ")")[[1]][1]
      bas  <- st_read(conn, query = paste0("SELECT * FROM fwa_named WHERE gnis_id = ", split_name)) %>%
        mutate(area_km2 = area_m2 / 1e6)
      bas4326 <- bas %>% st_transform(4326)
      new_ws(bas)
      
      if (nrow(bas) > 0) {
        output$ws_selection <- renderText({
          paste0("You selected <b>", new_ws()$gnis_name, "</b> (",
                 format(round(as.numeric(new_ws()$area_km2), 0), big.mark = ","), " km²)")
        })
        output$ws_selection_pred_time <- renderText({
          paste0("Estimated run time ~ ",
                 0.5 + round((new_ws()$area_km2 * 0.03) / 60, 1), " min")
        })
        
        bbbb <- st_bbox(bas4326)
        leafletProxy("mymap") %>% leaflet::clearGroup("Watershed")
        leafletProxy("mymap") %>%
          addPolygons(data = bas4326, fillOpacity = 0, weight = 2, color = "blue", group = "Watershed") %>%
          fitBounds(bbbb$xmin[[1]], bbbb$ymin[[1]], bbbb$xmax[[1]], bbbb$ymax[[1]])
        
        tictoc <- toc(quiet = TRUE)$callback_msg
        output$ws_run <- renderText({ tictoc })
        track_event(session, "watershed", new_ws()$gnis_name, list(area_km2 = round(new_ws()$area_km2, 1), source = basin_source()))
        dbWriteTable(conn, "usage",
                     data.frame(date_time       = as.character(session_start),
                                session_token   = session_token,
                                gnis_name       = new_ws()$gnis_name,
                                gnis_id         = new_ws()$gnis_id,
                                processing_time = tictoc,
                                action          = "select watershed",
                                area_km2        = round(new_ws()$area_km2, 1),
                                basin_source    = basin_source()),
                     append = TRUE)
      }
    })
  })
  
  # RUN REPORT ####
  
  observeEvent(input$run_button, quiet_run({

    # A run always fills the live report; show it if a kept report was open
    if (!identical(input$report_tabs, live_id)) updateTabsetPanel(session, "report_tabs", selected = live_id)
    report <- live()
    report$reset()

    if (is.null(new_ws())) {
      output$ws_run <- renderText("")
      Sys.sleep(1)
      output$ws_run <- renderText("Please select a watershed first.")
    } else if (new_ws()$area_km2 >= 20000) {
      output$ws_run <- renderText({
        "Watershed is too large (>20,000 km²). Please select a smaller watershed."
      })
    } else {

      # The report itself (functions_app/app_17_report.R)
      time <- report$run(ws        = new_ws(),
                         is_drawn  = identical(basin_source(), "DRAWN"),   # drawn area (app_14): no discharge
                         src_label = input$watershed_source,
                         modules   = input$run_modules)

      live_run_sel <<- sel_n   # the live report now matches the current selection
      if (live_id %in% hidden_ids) { hidden_ids <<- setdiff(hidden_ids, live_id); decorate_tab(live_id) }   # a new run is shown
      redraw_map()

      output$ws_run <- renderText({ time })
      output$ws_selection_pred_time <- renderText({ "Processing complete! ✓" })

      track_event(session, "report_run", new_ws()$gnis_name, list(modules = as.list(input$run_modules), time = time, area_km2 = round(new_ws()$area_km2, 1)))
      dbWriteTable(conn, "usage",
                   data.frame(date_time=as.character(session_start), session_token=session_token,
                              gnis_name=new_ws()$gnis_name, gnis_id=new_ws()$gnis_id,
                              processing_time=time, action="processing",
                              area_km2=round(new_ws()$area_km2,1), basin_source=basin_source()),
                   append=TRUE)
    }
  })) # end observeEvent run_button (quiet_run)

  # KEPT REPORTS ───────────────────────────────────────────────────────────────── ####
  #   Run Report always fills the live report ("Current report", first tab). "Keep this
  #   report" turns the live report's tab into a numbered tab of its own, with a close (×),
  #   and a new live report is inserted in front of it. Kept reports are module instances
  #   that stay alive, so their plots, station picker and downloads keep working.

  #   The map shows every report at once: kept reports (dashed outline + their layers) and
  #   the live report (blue outline of the current selection + its layers once run on it).
  #   The eye on each tab hides or shows that report on the map. All reports share the layer
  #   groups (Fire, Cutblock, ...), so the layers menu toggles a layer type for all of them.

  hidden_ids    <- character()   # reports switched off on the map (eye on the tab)
  map_ctrl_done <- FALSE         # layer control added once; later redraws keep the user's layer choices

  # Clears and redraws all report layers on the main map. Called when a report is run,
  # kept, closed or toggled, and on a new selection; switching tabs only zooms.
  redraw_map <- function() {
    proxy <- leafletProxy("mymap") %>%
      leaflet::clearGroup(c("Watershed", KEPT_GROUP, RESULT_GROUPS)) %>%
      removeControl("legend_points") %>% removeControl("legend_polygons") %>% removeControl("legend_gw") %>% removeControl("legend_wl")
    any_layers <- FALSE
    for (id in setdiff(kept_ids, hidden_ids)) {
      # dashed, not clickable, so a click inside a kept watershed still delineates
      proxy %>% addPolygons(data = kept_info[[id]]$outline, group = KEPT_GROUP, color = "#555555", weight = 1.5,
                            dashArray = "6,4", fill = FALSE, label = kept_info[[id]]$label,
                            options = pathOptions(interactive = FALSE))
      reports[[id]]$add_layers(proxy)
      any_layers <- TRUE
    }
    if (!live_id %in% hidden_ids) {
      if (live_run_sel == sel_n) { live()$add_layers(proxy); any_layers <- TRUE }
      if (!is.null(new_ws()) && nrow(new_ws()) > 0)
        proxy %>% addPolygons(data = st_transform(new_ws(), 4326), weight = 2, fillOpacity = 0, color = "blue", group = "Watershed")
    }
    if (any_layers) {
      proxy %>%
        addLayersControl(baseGroups    = BASE_GROUPS,
                         overlayGroups = c(REF_OVERLAYS, KEPT_GROUP, RESULT_GROUPS),
                         options = layersControlOptions(collapsed = TRUE)) %>%
        addLegend("bottomright", colors = c("yellow","steelblue","grey","brown","blue","red","darkgreen"), layerId = "legend_polygons",
                  labels = c("FWA Wetland","FWA Lake","FWA Glacier","Glacier 1985","Glacier 2021","Wildfire","Cutblock"),
                  title = "Polygons", opacity = 1)
      if (!map_ctrl_done) {   # default off, the first time only
        proxy %>% hideGroup(c("Roads","Glacier 1985","Glacier 2021","Licensed Works","Water Restrictions"))
        map_ctrl_done <<- TRUE
      }
    }
  }

  # Zooms to a report: a kept one, or the live one (its selection)
  zoom_to_report <- function(id) {
    outline <- if (id %in% kept_ids) kept_info[[id]]$outline
               else if (!is.null(new_ws()) && nrow(new_ws()) > 0) st_geometry(st_transform(new_ws(), 4326))
    if (is.null(outline)) return()
    bb <- st_bbox(outline)
    leafletProxy("mymap") %>% fitBounds(bb$xmin[[1]], bb$ymin[[1]], bb$xmax[[1]], bb$ymax[[1]])
  }

  # Adds the eye (and for a kept report the close ×, and a new title) to a report tab
  decorate_tab <- function(id, label = NULL, closable = FALSE)
    session$sendCustomMessage("report_tab_decorate", list(value = id, label = label, closable = closable,
                                                         hidden = id %in% hidden_ids))
  decorate_tab(live_id)

  keep_obs <- list()
  watch_keep <- function(id) {
    keep_obs[[id]] <<- observeEvent(reports[[id]]$keep(), ignoreInit = TRUE, keep_report(id))
  }
  watch_keep(live_id)

  keep_report <- function(id) {
    if (!identical(id, live_id)) return()
    inf <- isolate(reports[[id]]$info())
    if (is.null(inf)) return()
    if (length(kept_ids) >= MAX_KEPT) {
      showNotification(paste0("You can keep up to ", MAX_KEPT, " reports. Close one (×) to keep another."),
                       type = "warning", duration = 8)
      return()
    }
    n_kept_total <<- n_kept_total + 1L
    label <- paste0(n_kept_total, " \u00b7 ", inf$name)
    reports[[id]]$mark_kept()
    kept_ids <<- c(kept_ids, id)
    kept_info[[id]] <<- c(inf, label = label)
    decorate_tab(id, label, closable = TRUE)

    # New live report, in front of the one just kept
    n_made <<- n_made + 1L
    new_id <- paste0("report_", n_made)
    insertTab("report_tabs", tabPanel(title = "Current report", value = new_id, report_ui(new_id)),
              target = id, position = "before", select = FALSE)
    reports[[new_id]] <<- report_server(new_id)
    watch_keep(new_id)
    live_id <<- new_id
    live_run_sel <<- -1L
    decorate_tab(new_id)

    shinyjs::show("report_tabs")
    redraw_map()   # the kept report stays; the new live report starts on the same selection, outline only
    track_event(session, "report_keep", inf$name, list(kept = length(kept_ids)))
  }

  observeEvent(input$close_report, {
    id <- input$close_report
    req(id %in% kept_ids)
    if (identical(input$report_tabs, id)) updateTabsetPanel(session, "report_tabs", selected = live_id)
    removeTab("report_tabs", id)
    kept_ids   <<- setdiff(kept_ids, id)
    hidden_ids <<- setdiff(hidden_ids, id)
    kept_info[[id]] <<- NULL
    keep_obs[[id]]$destroy(); keep_obs[[id]] <<- NULL
    reports[[id]] <<- NULL   # its UI is gone; its outputs are released when the session ends
    shinyjs::toggle("report_tabs", condition = length(kept_ids) > 0)
    redraw_map()
  })

  # Eye on a tab: show / hide that report on the map (the browser flips the icon itself)
  observeEvent(input$toggle_report_map, {
    id <- input$toggle_report_map
    req(id %in% c(kept_ids, live_id))
    hidden_ids <<- if (id %in% hidden_ids) setdiff(hidden_ids, id) else c(hidden_ids, id)
    redraw_map()
  })

  # Selecting a report tab zooms the map to it
  observeEvent(input$report_tabs, ignoreInit = TRUE, zoom_to_report(input$report_tabs))

  # A new selection goes to the live report: show it, and drop the live report's old layers
  observeEvent(new_ws(), ignoreInit = TRUE, {
    sel_n <<- sel_n + 1L
    if (!identical(isolate(input$report_tabs), live_id)) updateTabsetPanel(session, "report_tabs", selected = live_id)
    redraw_map()
  })
  
  # ADMIN / USAGE PLOTS ──────────────────────────────────────────────────────────
  # Credentials live in .Renviron as WATERSHEDBC_ADMIN_USER and WATERSHEDBC_ADMIN_PASSWORD.
  # If either is unset, login is disabled.
  # The Usage tab and its plots only exist for a session after a successful login.

  # .Renviron is only read at R startup; re-read it so credentials added mid-session work
  if ((!nzchar(Sys.getenv("WATERSHEDBC_ADMIN_USER")) || !nzchar(Sys.getenv("WATERSHEDBC_ADMIN_PASSWORD"))) &&
      file.exists(".Renviron")) readRenviron(".Renviron")
  admin_user     <- Sys.getenv("WATERSHEDBC_ADMIN_USER")
  admin_pw       <- Sys.getenv("WATERSHEDBC_ADMIN_PASSWORD")
  login_enabled  <- nzchar(admin_user) && nzchar(admin_pw)
  is_admin       <- reactiveVal(FALSE)
  admin_attempts <- 0L

  output$admin_link <- renderUI({
    if (!login_enabled) return(NULL)
    link <- if (is_admin()) actionLink("admin_logout", "Sign out", style = "font-size:11px;")
            else            actionLink("admin_login",  "Sign in",  style = "font-size:11px;")
    tagList(tags$br(), link)
  })

  observeEvent(input$admin_login, {
    showModal(modalDialog(
      title = "Sign in", easyClose = TRUE, size = "s",
      textInput("admin_username", "Username"),
      passwordInput("admin_password", "Password"),
      uiOutput("admin_msg"),
      tags$script(HTML("setTimeout(function(){ $('#admin_username').focus(); }, 300);
        $('#admin_username, #admin_password').on('keyup', function(e){ if (e.key === 'Enter') $('#admin_submit').click(); });")),
      footer = tagList(modalButton("Cancel"), actionButton("admin_submit", "Log in", class = "btn-primary"))))
  })

  observeEvent(input$admin_submit, {
    if (admin_attempts >= 5L) {
      output$admin_msg <- renderUI(tags$p(style = "color:#c00;", "Too many attempts. Reload the page to try again."))
      return()
    }
    un <- isolate(input$admin_username)
    pw <- isolate(input$admin_password)
    updateTextInput(session, "admin_password", value = "")
    if (login_enabled && length(un) == 1 && length(pw) == 1 &&
        identical(enc2utf8(trimws(un)), enc2utf8(admin_user)) &&
        identical(enc2utf8(pw), enc2utf8(admin_pw))) {
      is_admin(TRUE)
      removeModal()
      insertTab("main_nav", select = TRUE, target = "Disclaimer", position = "after",
                tabPanel(title = "Usage", value = "admin_usage",
                         shiny::fluidRow(
                           shiny::column(width = 12,
                                         plotOutput("usage_visits", width = 800, height = 400) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_recent", width = 800, height = 800) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_top",    width = 800, height = 800) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_total",  width = 800, height = 800) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_features", width = 800, height = 500) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_daily",    width = 800, height = 400) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_controls", width = 800, height = 700) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_seeko_searches", width = 800, height = 600) %>% withSpinner(color = "steelblue"),
                                         plotOutput("usage_seeko_reports",  width = 800, height = 600) %>% withSpinner(color = "steelblue")))))
    } else {
      admin_attempts <<- admin_attempts + 1L
      Sys.sleep(1)   # slow down guessing
      output$admin_msg <- renderUI(tags$p(style = "color:#c00;", "Incorrect username or password."))
    }
  })

  observeEvent(input$admin_logout, {
    is_admin(FALSE)
    removeTab("main_nav", target = "admin_usage")
    updateNavbarPage(session, "main_nav", selected = "watershedBC Prototype")
  })

  usage_plots       <- reactive({ req(is_admin()); make_usage_plots() })
  usage_event_plots <- reactive({ req(is_admin()); make_usage_event_plots() })

  output$usage_visits   <- renderPlot({ usage_plots()$visits })
  output$usage_recent   <- renderPlot({ usage_plots()$recent })
  output$usage_top      <- renderPlot({ usage_plots()$top    })
  output$usage_total    <- renderPlot({ usage_plots()$total  })
  output$usage_features <- renderPlot({ req(usage_event_plots()$features) })
  output$usage_daily    <- renderPlot({ req(usage_event_plots()$daily) })
  output$usage_controls <- renderPlot({ req(usage_event_plots()$top) })
  output$usage_seeko_searches <- renderPlot({ req(usage_event_plots()$seeko_searches) })
  output$usage_seeko_reports  <- renderPlot({ req(usage_event_plots()$seeko_reports) })

}

shinyApp(ui, server, enableBookmarking = "url")