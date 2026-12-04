# ── "How to use" tab ────────────────────────────────────────────────────────
# A user guide with annotated screenshots in collapsible sections. The screenshots and
# the position of each annotated control are made by functions_guide/make_guide_screenshots.R
# (www/images/guide/*.webp + guide_shots.json); re-run it after changing the interface.
# Callouts are HTML drawn over the images: a numbered box per control, matched to the
# numbered list under the image. A control missing from guide_shots.json gets no box and
# keeps its place in the list without a number.

GUIDE_DIR   <- "www/images/guide"
GUIDE_SHOTS <- tryCatch(jsonlite::read_json(file.path(GUIDE_DIR, "guide_shots.json")),
                        error = function(e) list())

# One annotated screenshot. `items` is a list of c(id, title, text); ids match the marks
# recorded for that screenshot. Numbering follows the order of `items`.
guide_fig <- function(shot, items = list(), caption = NULL) {
  s <- GUIDE_SHOTS[[shot]]
  f <- file.path(GUIDE_DIR, paste0(shot, ".webp"))
  if (is.null(s) || !file.exists(f)) return(NULL)
  src <- sprintf("images/guide/%s.webp?v=%d", shot, as.integer(file.mtime(f)))
  n <- 0
  rows <- lapply(items, function(it) {
    m <- s$marks[[it[1]]]
    num <- if (!is.null(m)) { n <<- n + 1; n }
    list(id = it[1], num = num, m = m, title = it[2], text = it[3])
  })
  boxes <- lapply(Filter(function(r) !is.null(r$num), rows), function(r) {
    m <- unlist(r$m)
    tags$div(class = "gmark", `data-mark` = paste0(shot, "-", r$id),
             style = sprintf("left:%.2f%%; top:%.2f%%; width:%.2f%%; height:%.2f%%;", m[1], m[2], m[3], m[4]),
             tags$span(class = "gbadge", r$num))
  })
  tags$figure(class = "guide-fig",
    tags$div(class = "guide-shot", style = sprintf("max-width:%dpx;", s$w),
             tags$img(src = src, loading = "lazy", alt = caption %||% shot,
                      width = s$w, height = s$h),
             boxes),
    if (!is.null(caption)) tags$figcaption(caption),
    if (length(rows))
      tags$ul(class = "guide-legend",
              lapply(rows, function(r)
                tags$li(`data-mark` = paste0(shot, "-", r$id),
                        tags$span(class = if (is.null(r$num)) "gbadge gbadge-none" else "gbadge", r$num %||% "•"),
                        tags$b(r$title), if (nzchar(r$text)) HTML(paste0(" — ", r$text))))))
}

# Collapsible section
guide_sec <- function(title, ..., open = FALSE, sub = FALSE)
  tags$details(class = if (sub) "guide-sec guide-sub" else "guide-sec", open = if (open) NA,
               tags$summary(title), tags$div(class = "guide-body", ...))

guide_module <- function(name, what, tab, items = list())
  guide_sec(name, sub = TRUE, HTML(what), guide_fig(paste0("tab_", tab), items))

guide_css <- tags$style(HTML("
  .guide-page { max-width: 1240px; margin: 0 auto 40px auto; font-size: 14px; line-height: 1.55; }
  .guide-page h2 { margin-top: 10px; }
  .guide-page .lead { font-size: 15px; color: #444; }
  .guide-sec { border: 1px solid #d9dee3; border-radius: 6px; margin: 10px 0; background: #fff; }
  .guide-sec > summary { cursor: pointer; padding: 10px 14px; font-size: 17px; font-weight: 600; color: #003366;
                         list-style: none; display: flex; align-items: center; gap: 8px; }
  .guide-sec > summary::-webkit-details-marker { display: none; }
  .guide-sec > summary::before { content: '\\25B8'; color: #337ab7; transition: transform .15s; display: inline-block; }
  .guide-sec[open] > summary::before { transform: rotate(90deg); }
  .guide-sec > summary:hover { background: #f4f7fa; }
  .guide-body { padding: 4px 18px 14px 18px; }
  .guide-sub { margin: 8px 0; border-color: #e6e9ec; }
  .guide-sub > summary { font-size: 15px; padding: 7px 12px; }
  .guide-fig { margin: 12px 0 18px 0; }
  .guide-fig figcaption { font-size: 12px; color: #666; margin-top: 4px; }
  .guide-shot { position: relative; border: 1px solid #ccc; box-shadow: 0 1px 4px rgba(0,0,0,.12); }
  .guide-shot img { display: block; width: 100%; height: auto; }
  .gmark { position: absolute; border: 2px solid #e8590c; border-radius: 4px; pointer-events: none;
           box-shadow: 0 0 0 2px rgba(255,255,255,.7); transition: background .1s; }
  .gmark.hl { background: rgba(232, 89, 12, .18); border-width: 3px; }
  .gbadge { display: inline-flex; align-items: center; justify-content: center; min-width: 22px; height: 22px;
            padding: 0 5px; border-radius: 11px; background: #e8590c; color: #fff; font: bold 12px/1 sans-serif; }
  .gmark .gbadge { position: absolute; left: -11px; top: -11px; box-shadow: 0 0 0 2px #fff; }
  .gbadge-none { background: #adb5bd; }
  .guide-legend { list-style: none; padding: 0; margin: 10px 0 0 0; columns: 2 420px; column-gap: 28px; }
  .guide-legend li { break-inside: avoid; margin: 0 0 7px 0; padding: 2px 4px; border-radius: 4px; }
  .guide-legend li .gbadge { margin-right: 6px; }
  .guide-legend li:hover { background: #fff1e6; }
  .guide-steps { counter-reset: s; list-style: none; padding: 0; }
  .guide-steps li { counter-increment: s; margin: 6px 0; padding-left: 34px; position: relative; }
  .guide-steps li::before { content: counter(s); position: absolute; left: 0; top: 0; width: 24px; height: 24px;
                            border-radius: 12px; background: #337ab7; color: #fff; font-weight: bold;
                            text-align: center; line-height: 24px; }
  .guide-page table.guide-tab { border-collapse: collapse; margin: 8px 0 12px 0; }
  .guide-page table.guide-tab td, .guide-page table.guide-tab th { border-top: 1px solid #e3e6e9; padding: 5px 10px; vertical-align: top; }
  .guide-note { background: #fff8e6; border-left: 4px solid #fcba19; padding: 8px 12px; margin: 10px 0; }
  .guide-tools { margin: 6px 0 12px 0; font-size: 13px; }
  .guide-tools a { cursor: pointer; margin-right: 14px; }
"))

# Hovering a list item highlights its box on the screenshot; expand/collapse all
guide_js <- tags$script(HTML("
  $(document).on('mouseenter mouseleave', '.guide-legend li[data-mark]', function(e) {
    $('.gmark[data-mark=\"' + $(this).data('mark') + '\"]').toggleClass('hl', e.type === 'mouseenter');
  });
  $(document).on('click', '#guide-expand',   function() { $('.guide-page details').attr('open', ''); });
  $(document).on('click', '#guide-collapse', function() { $('.guide-page details').removeAttr('open'); });
"))

src_tab <- function(rows)
  tags$table(class = "guide-tab", lapply(rows, function(r) tags$tr(tags$td(tags$b(r[1])), tags$td(r[2]))))

guide_ui <- function() tags$div(class = "guide-page", guide_css, guide_js,
  tags$h2("How to use watershedBC"),
  tags$p(class = "lead",
    "watershedBC builds a report for any watershed in British Columbia: pick a watershed on the map, choose the ",
    "report modules you want, and run it. Results appear on the map and in tabs below it, and can be downloaded as a PDF ",
    "and as spatial data. Click a heading below to open it. Hover over an item in a list to highlight it on the screenshot."),
  tags$div(class = "guide-note", HTML(
    "<b>watershedBC is a prototype.</b> Results are indicative only, have not been validated and must not be used for ",
    "regulatory, engineering or water-management decisions. Always go back to the source data.")),
  tags$div(class = "guide-tools", tags$a(id = "guide-expand", "Expand all"), tags$a(id = "guide-collapse", "Collapse all")),

  # ── Quick start ──────────────────────────────────────────────────────────
  guide_sec("Quick start", open = TRUE,
    tags$ol(class = "guide-steps",
      tags$li(HTML("Go to the <b>watershedBC Prototype</b> tab and choose a <b>Watershed data source</b> in the sidebar ",
                   "(Freshwater Atlas Named Watersheds is a good start).")),
      tags$li(HTML("<b>Click the map</b> where your watershed is, or type a name in <b>Or search by watershed name</b> and click <b>Zoom to..</b>.")),
      tags$li(HTML("In the pop-up, click <b>Delineate here</b>. The watershed is outlined on the map.")),
      tags$li(HTML("Tick the <b>Modules to include in report</b> you want, then click <b>Run Report</b>.")),
      tags$li(HTML("Read the results in the tabs under the map, and use <b>Export Report PDF</b> or ",
                   "<b>Download all spatial data (.zip)</b> above the results tabs to keep them.")))),

  # ── Sidebar ──────────────────────────────────────────────────────────────
  guide_sec("The sidebar",
    tags$p("The sidebar on the left holds everything needed to choose a watershed and run a report. ",
           "Use the Menu button above the map to hide it and widen the map."),
    guide_fig("sidebar", list(
      c("search",  "Search by watershed name", "type part of a named stream or watershed and pick it from the list."),
      c("zoom_to", "Zoom to..", "zooms the map to the watershed picked in the search box. Then click the map inside it to delineate."),
      c("source",  "Watershed data source", "which set of watershed polygons a map click selects from (see <i>Choosing a watershed</i>). Hover over an option for a description."),
      c("modules", "Modules to include in report", "the analyses to run. Hover over a module for a description; each is described under <i>Report modules</i>."),
      c("run",     "Run Report", "runs the ticked modules for the selected watershed. Larger watersheds and more modules take longer; a progress bar shows each step.")))),

  # ── Map ──────────────────────────────────────────────────────────────────
  guide_sec("The map and its tools",
    tags$p("The map is where you choose a watershed and where report results are drawn. Its controls:"),
    guide_fig("map_controls", list(
      c("menu",        "Menu", "shows or hides the sidebar."),
      c("zoom",        "Zoom", "zoom in and out (the mouse wheel and double-click also work)."),
      c("measure",     "Measure", "measure distances and areas on the map."),
      c("lidar",       "Lidar", "lidar hillshades. Tick to show them; the arrow lists the acquisition years and the ⓘ explains how to use these layers in QGIS or ArcGIS Pro."),
      c("snow",        "Snow", "maps of mean snow onset, melt-out and snow duration. While this layer is on, a map click shows the snow values at that point instead of starting a delineation."),
      c("stations",    "Stations (beta)", "hydrometric (WSC) and weather station networks. Each network is loaded the first time it is switched on."),
      c("geohazards",  "Geohazards", "the Canadian landslide database (coloured by type; the legend counts the landslides in view and its checkboxes turn each type on and off) and NRCan InSAR ground deformation (m/year)."),
      c("profile",     "Profile Tool", "draw a line for an elevation profile (see <i>Profile Tool</i>)."),
      c("groundwater", "Groundwater", "draw a line for a well log cross-section (see <i>Groundwater tool</i>)."),
      c("layers",      "Basemaps and layers", "switch basemap (BC Basemap, NRCan topographic and base maps, imagery, Esri topographic, hillshade, OpenStreetMap; hover over a name for a description) and turn layers on and off, including the layers each report adds."),
      c("scale",       "Scale bar", ""),
      c("fullscreen",  "Full Screen", "shows the map full screen (Esc to leave)."),
      c("pdf",         "Export Map PDF", "saves the current map view as a PDF."),
      c("timelapse",   "Satellite timelapse", "an animated Sentinel-2 timelapse of the map view, which can be exported as a video.")
    )),
    guide_fig("map_lidar", list(c("lidar", "Lidar", "with the layer on and the list of acquisition years open. Tick or untick individual years.")))),

  # ── Choosing a watershed ─────────────────────────────────────────────────
  guide_sec("Choosing a watershed",
    tags$p(HTML("Pick a <b>Watershed data source</b> first. A map click selects the watershed from that source that contains the point:")),
    src_tab(list(
      c("Freshwater Atlas Named Watersheds", "~11,500 named drainage polygons from the BC Freshwater Atlas. The smallest named watershed at the point is selected. Best starting point."),
      c("Freshwater Atlas by Stream Order", "~1.35 million FWA watershed units rolled up by stream order, for sub-watersheds where named polygons are too coarse."),
      c("Custom Basin at Point of Interest", "~946,000 basins delineated every ~1 km along BC waterways from the Copernicus GLO-30 DEM, for points not on a named stream or gauge."),
      c("Water Survey of Canada Basins", "~2,900 basins above WSC hydrometric stations. Best for comparing with observed streamflow."),
      c("Coastal Watersheds with Typing", "Coastal basins with hydrologic regime typing (rain, hybrid, snow, glacial), BC Ministry of Forests."),
      c("Coastal Important Fisheries Watersheds", "The subset of coastal basins identified as Important Fisheries Watersheds; their outlines are drawn on the map when selected."))),
    tags$p(HTML("Then click the map. A pop-up confirms the location and data source:")),
    guide_fig("delineate", list(
      c("confirm", "Delineate here", "selects the watershed. It is outlined on the map and its name and area appear under the map."),
      c("cancel",  "Cancel", "closes the pop-up without selecting anything."))),
    tags$p(HTML("To report on an area that is not a watershed, choose <b>Draw Your Own Area</b> instead. Click the map to add corners, ",
                "then click the first corner again to close the area (Esc starts over). There is no pop-up: the closed area is selected ",
                "straight away, and clicking the map again starts a new one. Every module runs on a drawn area except the streamflow ",
                "estimate, which needs a drainage basin. Areas must be in BC and under 20,000 km².")),
    tags$p(HTML("The page address (URL) updates with your selection, so you can bookmark or share the link to come back to the same watershed."))),

  # ── Running a report ─────────────────────────────────────────────────────
  guide_sec("Running a report and downloading results",
    tags$p(HTML("Tick the modules you want and click <b>Run Report</b>. The run time and status show under the button:")),
    guide_fig("sidebar_done", list(
      c("modules", "Modules", "all modules ticked in this example."),
      c("run",     "Run Report", "run again after changing modules or the watershed."))),
    tags$p("The results are drawn on the map and summarised in one tab per module under it, with the download buttons above the tabs:"),
    guide_fig("map_results", list(
      c("layers", "Layers", "each module adds its layers here; turn them on and off."),
      c("legend", "Legend", ""),
      c("title",  "Selected watershed", "name, ID and area."),
      c("tabs",   "Results tabs", "one per module. Only the tabs for the modules you ran are shown."),
      c("pdf",    "Export Report PDF", "a PDF report with the map, every plot and table, and the captions explaining them."),
      c("zip",    "Download all spatial data (.zip)", "the watershed boundary and the report's spatial layers, for use in GIS."))),
    tags$p(HTML("<b>Interactive plots.</b> Hover over a plot for values. The toolbar to the right of each plot (it appears on hover) ",
                "can save the plot as an image, zoom, pan and reset the view; click legend entries to hide or show series."))),

  # ── Report modules ───────────────────────────────────────────────────────
  guide_sec("Report modules",
    tags$p("Each module adds a results tab, layers on the map and a section in the PDF report. Open a module to see an example ",
           "(McMillan Creek, Prince George)."),
    guide_module("Streamflow and Freshwater",
      "Mean annual and daily discharge estimated by scaling the flow record of a similar Water Survey of Canada gauge (chosen by a random-forest match; <b>not validated</b>). Also lakes, wetlands and glaciers from the Freshwater Atlas, glacier change 1985–2021, dams, and the watershed's hypsometry.",
      "streamflow", list(
        c("step",    "Daily / Weekly / Monthly", "time step of the discharge plot."),
        c("caption", "Caption", "how to read the plot and where the data come from. Every plot has one."),
        c("station", "Reference station", "the WSC gauge used for scaling, ranked by match score. Pick another to compare."))),
    guide_module("Forest Disturbance",
      "Cutblocks and wildfire area by year and cumulatively, a <i>simplified</i> equivalent clearcut area (ECA; not a formal ECA), disturbance by elevation band, and roads by type from the Digital Road Atlas.",
      "disturbance"),
    guide_module("CEF Human Disturbance – 2021",
      "The 2021 human disturbance footprint from the provincial Cumulative Effects Framework (roads, cutblocks, pipelines, transmission lines, urban areas and more), by disturbance type.",
      "cef"),
    guide_module("Stream Profile",
      "Longitudinal elevation profiles of the main stem and up to five major tributaries, from the Freshwater Atlas stream network.",
      "profile"),
    guide_module("Water Allocations",
      "Current water licences, approvals, pending applications, restrictions (allocation notations) and reserves in the watershed; licensed volume by purpose, source, licensee and priority date; and licensed demand by month against the estimated streamflow, screened with the BC Environmental Flow Needs Policy or a Tessmann threshold. Includes a searchable licence table with CSV download. For licences anywhere in BC, use the <b>Water licences</b> tool on the map.",
      "allocations"),
    guide_module("Groundwater",
      "Mapped aquifers (area and % of the watershed), GWELLS water wells (density, depth, depth to water, yield, depth to bedrock), lithology by depth from well logs, pumping tests and aquifer parameters, and well capture zones. For well logs along a line, use the <b>Groundwater</b> tool on the map.",
      "groundwater", list(
        c("key",   "Key numbers", "wells, well density, aquifer coverage, capture zones and pumping tests."),
        c("stats", "Well statistics", "depth, water level, yield, depth to bedrock and aquifer parameters."))),
    guide_module("ClimateBC",
      "Watershed-averaged mean annual temperature, precipitation, precipitation as snow and climatic moisture deficit for 1961–1990 to 1991–2020, with CMIP6 projections under four emissions scenarios (ClimateBC, 800 m).",
      "climate"),
    guide_module("Snow Remote Sensing",
      "Snow-cover probability by day of year and elevation, and a map of snow season duration, from a MODIS / VIIRS / Landsat composite (2001–2023).",
      "snow"),
    guide_module("Landslide Zonation",
      "A preliminary rule-based landslide susceptibility map combining slope (GLO-30) and mean annual precipitation (ClimateBC).",
      "landslide"),
    guide_module("Satellite Imagery",
      "Cloud-free mosaics of the watershed: Landsat 1985–1990, Landsat 2020–2023 and Sentinel-2 2023.",
      "imagery")),

  # ── Profile tool ─────────────────────────────────────────────────────────
  guide_sec("Profile Tool (elevation profile)",
    tags$ol(class = "guide-steps",
      tags$li(HTML("Click <b>Profile Tool</b> on the map.")),
      tags$li(HTML("Click points on the map to draw a line. Click the last point again to finish; <b>Esc</b> cancels.")),
      tags$li(HTML("The elevation profile appears under the map. Hover over it to see the position on the map; the ✕ closes it."))),
    guide_fig("profile_tool", list(
      c("button", "Profile Tool", "highlighted while drawing."),
      c("plot",   "Elevation profile", "lidar where available. Where the Snow layer covers the line, snow metrics are shown along it too.")))),

  # ── Groundwater tool ─────────────────────────────────────────────────────
  guide_sec("Groundwater tool (well log cross-section)",
    tags$p(HTML("Click <b>Groundwater</b> on the map. Every well in the provincial GWELLS database is shown, coloured by type: ",
                "<span style='color:#e6ab02'>●</span> unconsolidated, <span style='color:#8c510a'>●</span> bedrock, ",
                "<span style='color:#808080'>●</span> unknown. Click a well for its record.")),
    guide_fig("gw_wells", list(c("button", "Groundwater", "highlighted while the tool is on. Click again to turn it off and hide the wells."))),
    tags$ol(class = "guide-steps",
      tags$li(HTML("Click points on the map to draw a line (up to 50 km). Click the last point again to finish; <b>Esc</b> cancels.")),
      tags$li(HTML("Wells within the <b>buffer</b> of the line (50 m by default, up to 5 km; the example uses 250 m) are placed along it as columns of lithology, under the ground profile.")),
      tags$li(HTML("Hover over a well to see where it is on the map; click it to open its details."))),
    guide_fig("gw_xs", list(
      c("buffer",  "Buffer (m)", "how far from the line wells are included. Change it to redraw the section."),
      c("plot",    "Cross-section", "ground surface; each well's lithology coloured by material; screens; depth to bedrock; static water level; mapped aquifers along the line. Well heads with a pumping test are red."))),
    tags$p(HTML("Use the plot toolbar (on hover, right of the plot) to save, zoom and pan; click legend entries to hide or show materials and features.")),
    guide_fig("gw_details", list(), caption = "Details of a clicked well: record, lithology, screens and pumping tests, with a link to its GWELLS page."),
    tags$p(HTML("Depths are converted from feet to metres and yields from US gpm to L/s. Screen intervals are read live from the GWELLS API."))),

  # ── Tips ─────────────────────────────────────────────────────────────────
  guide_sec("Tips and limitations",
    tags$ul(
      tags$li("Large watersheds (thousands of km²) and many modules take longer. Start with a few modules."),
      tags$li("A session times out after a period of inactivity (see the countdown in the footer). Reload the page; the URL brings back your watershed."),
      tags$li("Discharge estimates and the simplified ECA are not validated. Use them for orientation, not decisions."),
      tags$li(HTML("Found a problem or have an idea? Open an issue on <a href='https://github.com/Wat-RS/watershedBC/issues' target='_blank'>GitHub</a>."))))
)
