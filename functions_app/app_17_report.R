# WATERSHED REPORT MODULE ######################################################
#
#   One self-contained report: the results tabset, its plots, tables, map layers and
#   downloads. app.R keeps one "live" instance that Run Report fills; "Keep this report"
#   freezes it into its own tab and app.R starts a new live instance. Everything lives in
#   the module's namespace, so several reports exist side by side (the groundwater and
#   water allocation sections are nested modules of each report), and a kept report's
#   interactive parts (reference station picker, Daily/Weekly/Monthly) keep working.
#
#   report_ui(id)       Keep + download buttons, results tabset
#   report_server(id)   returns
#     run(ws, is_drawn, src_label, modules)
#                 computes the report for one selection (sf polygon in EPSG:3005) and
#                 returns the elapsed-time string. Runs inside the module's reactive
#                 domain, so showTab / updateSelectInput / shinyjs / withProgress all
#                 address this module's namespaced IDs even when called from app.R.
#     reset()     hides the results tabs and buttons
#     keep        reactive: the Keep button's click count
#     mark_kept() hides the Keep button for good
#     add_layers(proxy)  adds this report's result layers to the main map (app.R draws the rest)
#     info()      reactive: NULL, or list(name, area_km2, outline (EPSG:4326)) of the last run

KEPT_GROUP <- "Kept reports"   # map group with the outlines of kept reports (app.R)

# Run-module checkbox value -> results tab title
REPORT_TABS <- c(
  "Streamflow and Freshwater"    = "Streamflow & Freshwater",
  "Forest Disturbance"           = "Forest Disturbance",
  "CEF Human Disturbance - 2021" = "CEF Human Disturbance",
  "Stream Profile"               = "Stream Profile",
  "Water Allocations"            = "Water Allocations",
  "Groundwater"                  = "Groundwater",
  "ClimateBC"                    = "ClimateBC",
  "Snow Remote Sensing"          = "Snow Remote Sensing",
  "Landslide Zonation"           = "Landslide Zonation",
  "Satellite Imagery"            = "Satellite Imagery"
)

report_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "report-downloads",
        shinyjs::hidden(actionButton(ns("keep"), "Keep this report", icon = icon("thumbtack"),
                                     class = "btn-success btn-sm",
                                     title = "Save this report in its own tab and keep it while you run others")),
        shinyjs::hidden(downloadButton(ns("downloadPDF"),        "Export Report PDF")),
        shinyjs::hidden(downloadButton(ns("downloadAllSpatial"), "Download all spatial data (.zip)"))),
    tabsetPanel(id = ns("module_tabs"), type = "tabs",
                
                # ── Streamflow & Freshwater ──────────────────────────────────────####
                tabPanel("Streamflow & Freshwater",
                         br(),
                         # Discharge estimate: hidden for a drawn area, which shows the note instead
                         shinyjs::hidden(div(id = ns("discharge_na"), class = "caption-box", HTML(
                           "<b>Streamflow is not estimated for a drawn area.</b> The discharge model scales a gauged
                            basin to the watershed of interest, which only makes sense for a drainage basin.
                            To get a hydrograph, pick a watershed from one of the other data sources."))),
                         div(id = ns("discharge_block"),
                         htmlOutput(ns("warn_discharge_ref")),
                         radioButtons(ns("discharge_step"), NULL, choices = c("Daily", "Weekly", "Monthly"),
                                      inline = TRUE),
                         plotlyOutput(ns("plot_discharge")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_discharge")),
                         br(),
                         shiny::selectInput(inputId = ns("plot_discharge_site_sel"),
                                            label   = "WSC reference station (ranked by model match score)",
                                            choices = setNames(stn_training$station_number, stn_training$total_name),
                                            width = "600px"),
                         htmlOutput(ns("text_discharge_ref")),
                         div(class = "table-scroll", tableOutput(ns("table_discharge_ref"))),
                         leafletOutput(ns("map_discharge_ref"), height = "400px", width = "600px") %>% withSpinner(color = "steelblue"),
                         br()),
                         div(class = "table-scroll", tableOutput(ns("table_named"))),
                         htmlOutput(ns("text_table_named")),
                         br(),
                         plotlyOutput(ns("plot_hypsometry")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_hypsometry")),
                         br(),
                         plotlyOutput(ns("plot_fwa")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_fwa")),
                         br(), br()
                ),
                # ── Water Allocations ────────────────────────────────────────────####
                tabPanel("Water Allocations", wlws_ui(ns("wlws"))),
                # ── Groundwater ──────────────────────────────────────────────────####
                tabPanel("Groundwater", gwws_ui(ns("gwws"))),
                # ── Stream Profile ───────────────────────────────────────────────####
                tabPanel("Stream Profile",
                         br(),
                         plotlyOutput(ns("plot_profile")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_profile")),
                         br(), br()
                ),
                # ── Forest Disturbance ───────────────────────────────────────────####
                tabPanel("Forest Disturbance",
                         br(),
                         plotlyOutput(ns("plot_timeseries")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_timeseries")),
                         br(),
                         plotlyOutput(ns("plot_timeseries_cumsum")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_timeseries_cumsum")),
                         br(),
                         plotlyOutput(ns("plot_eca")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_eca")),
                         br(),
                         plotlyOutput(ns("plot_elevbins")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_elevbins")),
                         br(),
                         plotlyOutput(ns("plot_dra")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_dra")),
                         br(), br()
                ),
                
                # ── CEF Human Disturbance ────────────────────────────────────────####
                tabPanel("CEF Human Disturbance",
                         br(),
                         plotlyOutput(ns("plot_cef_group")) %>% withSpinner(color = "steelblue"),
                         plotlyOutput(ns("plot_cef_group_flag")) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_cef_group_flag")),
                         br(), br()
                ),
                
                # ── ClimateBC ────────────────────────────────────────────────────####
                tabPanel("ClimateBC",
                         br(),
                         plotlyOutput(ns("plot_mat")) %>% withSpinner(color = "steelblue"), htmlOutput(ns("text_plot_mat")), br(),
                         plotlyOutput(ns("plot_map")) %>% withSpinner(color = "steelblue"), htmlOutput(ns("text_plot_map")), br(),
                         plotlyOutput(ns("plot_pas")) %>% withSpinner(color = "steelblue"), htmlOutput(ns("text_plot_pas")), br(),
                         plotlyOutput(ns("plot_cmd")) %>% withSpinner(color = "steelblue"), htmlOutput(ns("text_plot_cmd")),
                         br(), br()
                ),
                
                # ── Snow Remote Sensing ──────────────────────────────────────────####
                tabPanel("Snow Remote Sensing",
                         br(),
                         plotlyOutput(ns("plot_snowrs_plot"), width = 800, height = 600) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_snowrs_elev")),
                         br(),
                         plotOutput(ns("plot_snowrs_map"),  width = 800, height = 600) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_snowrs_map")),
                         br(), br()
                ),
                
                # ── Landslide Zonation ─────────────────────────────────────────── ####
                tabPanel("Landslide Zonation",
                         br(),
                         fluidRow(plotOutput(ns("plot_rlf_map"),  width = 800, height = 400) %>% withSpinner(color = "steelblue"),
                                  plotOutput(ns("plot_rlf_mapz"), width = 800, height = 400) %>% withSpinner(color = "steelblue")),
                         htmlOutput(ns("text_plot_rlf_map")),
                         br(),
                         fluidRow(plotOutput(ns("plot_rlf_slp"),  width = 800, height = 400) %>% withSpinner(color = "steelblue"),
                                  plotOutput(ns("plot_rlf_slpz"), width = 800, height = 400) %>% withSpinner(color = "steelblue")),
                         htmlOutput(ns("text_plot_rlf_slp")),
                         br(),
                         plotOutput(ns("plot_rlf_ls"),   width = 800, height = 400) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_rlf")),
                         br(), br()
                ),
                
                # ── Satellite Imagery ──────────────────────────────────────────── ####
                tabPanel("Satellite Imagery",
                         br(),
                         plotOutput(ns("plot_landsat_1985"),  width = 800, height = 800) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_landsat_1985")),
                         br(),
                         plotOutput(ns("plot_landsat_2020"),  width = 800, height = 800) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_landsat_2020")),
                         br(),
                         plotOutput(ns("plot_sentinel_2023"), width = 800, height = 800) %>% withSpinner(color = "steelblue"),
                         htmlOutput(ns("text_plot_sentinel_2023")),
                         br(), br()
                )
                
    ) # end tabsetPanel
  )
}

report_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    wl_ws <- wlws_server("wlws")     # water allocations report section (app_15)
    gw_ws <- gwws_server("gwws")     # groundwater report section (app_12)

    new_ws2_forRF      <- reactiveVal()
    gg_plot_discharge2 <- reactiveVal()
    discharge_obs      <- NULL       # reference-station observer, recreated each run
    map_drawer         <- NULL       # add_layers() of the last run
    info               <- reactiveVal(NULL)
    kept               <- FALSE

    # Hide all results tabs until a report is run
    observe({ for (tab in REPORT_TABS) hideTab(inputId = "module_tabs", target = tab) })

    reset <- function() withReactiveDomain(session, {
      for (tab in REPORT_TABS) hideTab(inputId = "module_tabs", target = tab)
      for (btn in c("keep", "downloadPDF", "downloadAllSpatial")) shinyjs::hide(btn)
    })

    run <- function(ws, is_drawn, src_label, modules) withReactiveDomain(session, {

      reset()
      new_ws2 <- ws

      # A drawn area (app_14) is not a drainage basin: no discharge estimate for it
      shinyjs::toggle("discharge_block", condition = !is_drawn)
      shinyjs::toggle("discharge_na",    condition = is_drawn)

        tic()
        new_ws2_wkt  <- st_as_text(st_geometry(new_ws2 %>% ms_explode()))
        new_ws2_4326 <- new_ws2 %>% st_transform(4326)
        
        withProgress(message = "Processing...", max = 20, {
          
          # DEM / OVERVIEW ──────────────────────────────────────────────────────────────── ####
          
          incProgress(1, detail = "Get DEM...")
          
          dem <- terra::rast("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/COP_GLO30_FOR_watershedBC_cog.tif",
                             win = terra::ext(new_ws2_4326))
          dem <- terra::mask(dem, vect(new_ws2_4326))
          dem_v     <- dem %>% as_tibble() %>% pull(COP_GLO30_FOR_watershedBC_cog)
          if (is_drawn && all(is.na(dem_v))) {   # e.g. drawn over open ocean, or smaller than a DEM cell
            showNotification("There is no elevation data inside that area, so a report can't be run. Draw a larger area on land.",
                             type = "warning", duration = 8)
            req(FALSE)
          }
          dem_quant <- data.frame(dem   = quantile(dem_v, probs = seq(0,1,0.01), na.rm = TRUE),
                                  quant = rev(seq(0,1,0.01)) * 100)
          min_coords <- xyFromCell(dem, which.min(values(dem)))
          min_pt     <- data.frame(x = min_coords[1,1], y = min_coords[1,2]) %>%
            st_as_sf(coords = c("x","y"), crs = 4326)
          min_coords <- min_pt %>% st_transform(3005) %>% filter(row_number() == 1) %>% st_coordinates()
          new_ws2    <- new_ws2 %>%
            mutate(LONGITUDE = min_coords[1,1][[1]], LATITUDE = min_coords[1,2][[1]])
          
          dem_min <- dem_quant %>% filter(quant == 100) %>% pull(dem)
          dem_max <- dem_quant %>% filter(quant ==   0) %>% pull(dem)
          ws_area <- new_ws2$area_km2
          melton  <- ((dem_max / 1000) - (dem_min / 1000)) / sqrt(ws_area)
          h60     <- dem_quant %>% filter(quant == 60) %>% pull(dem)
          
          gg_hyps <- dem_quant %>%
            ggplot() +
            geom_hline(yintercept = h60, linetype = 2, color = "black") +
            geom_line(aes(quant, dem), color = "steelblue") +
            geom_text(data = data.frame(x = 90, y = h60 * 1.05,
                                        label = paste0("h60 = ", h60, " m")),
                      aes(x, y, label = label), inherit.aes = FALSE, size = 3.5) +
            theme_bw() +
            scale_x_continuous(expand = c(0,0)) +
            scale_y_continuous(expand = c(0,0)) +
            labs(x = "Cumulative watershed area (%)", y = "Elevation (m a.s.l.)",
                 title = paste0("Basin Hypsometry  |  Melton Ratio = ", round(melton, 2),
                                "  |  Elev. range ", dem_min, "–", dem_max, " m"))
          
          output$plot_hypsometry <- renderPlotly({ ggplotly(gg_hyps, dynamicTicks = TRUE, width = 800) })
          
          output$text_plot_hypsometry <- renderUI({caption(
            "<b>Hypsometric curve</b> — shows the cumulative distribution of elevation within the watershed, ",
            "expressed as the percentage of total watershed area lying <i>above</i> a given elevation. ",
            "The dashed line marks <b>h60</b>: the elevation at which 60% of watershed area lies above, a key ",
            "index used in snowmelt hydrology to characterise the snow accumulation zone (Stanton 1966). ",
            "The <b>Melton Ratio</b> (R<sub>me</sub> = ΔH / √A) is a dimensionless relief index; values >0.6 are ",
            "commonly associated with debris-flow-prone catchments (Melton 1965; Wilford et al. 2004). ",
            "Elevation range and minimum outlet elevation are also shown.<br>",
            "<b>Source:</b> Copernicus DEM GLO-30, 30 m resolution (ESA / Copernicus, 2021). ")})
          
          output$text_table_named <- renderUI({caption(
            "<b>Named watersheds table</b> — lists Freshwater Atlas named watershed polygons that intersect the ",
            "selected watershed, classified as upstream (smaller area), downstream (larger area), or the ",
            "watershed of interest. Useful for understanding the catchment hierarchy.<br>",
            "<b>Source:</b> BC Freshwater Atlas Named Watersheds (BC Ministry of Water, Land and Resource Stewardship; ",
            "BC Data Catalogue open licence OGL-BC 2.0).")})
          
          # STREAMFLOW AND FRESHWATER ──────────────────────────────────────────────────── ####
          wl_ws$set_flow(NULL)   # monthly flow for the water allocations tab, set again by render_discharge()
          
          if ("Streamflow and Freshwater" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Streamflow & Freshwater")
            incProgress(1, detail = "Get Watersheds")
            
            my_named <- postgis_get_pol("fwa_named", "*", elev = FALSE,
                                        my_wkt = new_ws2_wkt,
                                        min_area_km2 = new_ws2$area_km2 * 0.01)
            if (nrow(my_named) > 0) {
              my_named <- my_named %>%
                mutate(area_km2 = area_m2 / 1e6) %>%
                dplyr::select(gnis_name, area_km2) %>%
                arrange(-area_km2) %>%
                mutate(Location = case_when(
                  is_drawn                       ~ "Overlaps drawn area",   # no upstream/downstream for a drawn area
                  gnis_name == new_ws2$gnis_name ~ "Watershed of Interest",
                  area_km2  > new_ws2$area_km2   ~ "Downstream",
                  area_km2  < new_ws2$area_km2   ~ "Upstream",
                  TRUE ~ ""))
              output$table_named <- renderTable(
                my_named %>% st_drop_geometry() %>%
                  mutate(area_km2 = round(area_km2, 1)) %>%
                  rename(Name = gnis_name, `Area (km²)` = area_km2),
                digits = 2)
            }
            
            incProgress(1, detail = "Get Wetlands")
            my_wl <- postgis_get_pol("fwa_wetlands", "waterbody_type", my_wkt = new_ws2_wkt, my_dem = dem)
            if (nrow(my_wl) == 0)
              my_wl <- st_as_sf(data.frame(clipped_area_m2=0,waterbody_type="",elevation=0,area_m2=0,lat=0,long=0,type="fwa_wetlands"), coords=c("long","lat"), crs=3005)
            
            incProgress(1, detail = "Get Lakes")
            my_lk <- postgis_get_pol("fwa_lakes", "waterbody_type", my_wkt = new_ws2_wkt, my_dem = dem)
            if (nrow(my_lk) == 0)
              my_lk <- st_as_sf(data.frame(clipped_area_m2=0,waterbody_type="",elevation=0,area_m2=0,lat=0,long=0,type="fwa_lakes"), coords=c("long","lat"), crs=3005)
            
            incProgress(1, detail = "Get Glaciers")
            my_gl <- postgis_get_pol("fwa_glaciers", "waterbody_type", my_wkt = new_ws2_wkt, my_dem = dem)
            if (nrow(my_gl) == 0)
              my_gl <- st_as_sf(data.frame(clipped_area_m2=0,waterbody_type="",elevation=0,area_m2=0,lat=0,long=0,type="fwa_glaciers"), coords=c("long","lat"), crs=3005)
            
            my_gl_1985 <- bcdata::bcdc_query_geodata("a4c778e3-837d-4fd3-9cb2-a9b25ab46d1d") %>%
              select(GBA_GLHIST_SYSID, GLACIER_ID, SOURCE_YEAR, FEATURE_AREA_SQM) %>%
              filter(INTERSECTS(new_ws2)) %>% collect()
            if (nrow(my_gl_1985) > 0)
              my_gl_1985 <- my_gl_1985 %>% st_intersection(new_ws2) %>% mutate(clipped_area_m2 = as.numeric(st_area(.)))
            else
              my_gl_1985 <- st_as_sf(data.frame(GLACIER_ID=0,FEATURE_AREA_SQM=0,lat=0,long=0,SOURCE_YEAR=1985), coords=c("long","lat"), crs=3005)
            
            my_gl_2021 <- bcdata::bcdc_query_geodata("832b4523-7853-4ec5-8f9c-4314a0154927") %>%
              select(GLACIER_ID, SOURCE_YEAR, FEATURE_AREA_SQM) %>%
              filter(INTERSECTS(new_ws2)) %>% collect()
            if (nrow(my_gl_2021) > 0)
              my_gl_2021 <- my_gl_2021 %>% st_intersection(new_ws2) %>% mutate(clipped_area_m2 = as.numeric(st_area(.)))
            else
              my_gl_2021 <- st_as_sf(data.frame(GLACIER_ID=0,FEATURE_AREA_SQM=0,lat=0,long=0,SOURCE_YEAR=2021), coords=c("long","lat"), crs=3005)
            
            my_gl_1985 <- my_gl_1985 |> mutate(type = "gl_1985")
            my_gl_2021 <- my_gl_2021 |> mutate(type = "gl_2021")
            
            my_fwa <- bind_rows(
              data.frame(type=c("W","L","G","G 1985","G 2021"), area_m2=c(0,0,0,0,0)),
              my_wl %>% st_drop_geometry(),
              my_lk %>% st_drop_geometry(),
              my_gl %>% st_drop_geometry(),
              my_gl_1985 %>% st_drop_geometry(),
              my_gl_2021 %>% st_drop_geometry()) %>%
              st_drop_geometry() %>%
              mutate(type = case_when(
                type == "fwa_wetlands" ~ "Wetland (FWA)",
                type == "fwa_glaciers" ~ "Glacier (FWA)",
                type == "fwa_lakes"    ~ "Lake (FWA)",
                type == "gl_1985"    ~ "Glacier (1985)",
                type == "gl_2021"    ~ "Glacier (2021)"))
            
            (gg_my_fwa <- my_fwa %>%
                group_by(type) %>%
                dplyr::summarize(area_km2 = sum(clipped_area_m2, na.rm = TRUE) / 1e6) %>%
                filter(!is.na(type)) %>%
                ggplot() +
                geom_col(aes(type, area_km2, fill = type), color = "black") +
                theme_bw() +
                labs(x = "", y = "Area (km²)", title = "Freshwater Atlas Water Body Coverage", fill = "") +
                # scale_fill_manual(values = c("darkblue","blue","steelblue","grey2")) +
                scale_y_continuous(n.breaks = 8))
            
            output$plot_fwa <- renderPlotly({ ggplotly(gg_my_fwa, dynamicTicks = TRUE, width = 800) })
            
            output$text_plot_fwa <- renderUI({ caption(
              "<b>Freshwater Atlas (FWA) water body coverage</b> — total area of lakes, wetlands, and glaciers ",
              "clipped to the watershed boundary. FWA glacier extents reflect mapping circa 2000–2010 and may ",
              "not represent current conditions — compare with the 1985 and 2021 glacier inventories shown ",
              "on the interactive map.<br>",
              "<b>Sources:</b> BC Freshwater Atlas (lakes, wetlands, glaciers — BC Ministry of Water, Land and ",
              "Resource Stewardship); BC Glacier Historical database (1985 — BC Data Catalogue ID: a4c778e3); ",
              "BC Glacier Inventory (2021 — BC Data Catalogue ID: 832b4523). All data served under OGL-BC 2.0.")})
            
            # Dams and discharge feed the hydrograph only: skipped for a drawn area
            if (!is_drawn) {
            # DAMS ───────────────────────────────────────────────────────────────────── ####
            incProgress(1, detail = "Dams...")
            dams <- postgis_get_point("dams", new_ws2_wkt)
            if (nrow(dams) == 0)
              dams <- st_as_sf(data.frame(total_licence_storage=0,long=0,lat=0), coords=c("long","lat"), crs=3005)
            new_ws2 <- new_ws2 %>%
              mutate(total_licence_storage = sum(dams$total_licence_storage),
                     regulated_percent     = 100 * (total_licence_storage / 1e9) / area_km2,
                     regulated             = case_when(regulated_percent > 0.003 ~ "regulated", TRUE ~ "unregulated"))
            
            # DISCHARGE ──────────────────────────────────────────────────────────────── ####
            incProgress(1, detail = "Estimating discharge...")
            new_ws2_forRF(pred_Q_prepWS(w = new_ws2, my_wetlands = my_wl, my_glaciers = my_gl, my_lakes = my_lk))
            ref_rank <- pred_Q_rankRef(w = new_ws2_forRF())
            ref_stn  <- ref_rank$station_number[1]
            updateSelectInput(inputId = "plot_discharge_site_sel", choices = ref_choices(ref_rank), selected = ref_stn)
            
            output$text_plot_discharge <- renderUI({ caption(
              "<b>Estimated discharge</b> — daily mean discharge estimates generated by ",
              "regression model trained on historical Water Survey of Canada (WSC) streamflow records. ",
              "The model identifies the most hydrologically similar ",
              "reference gauge based on watershed descriptors (ClimateBC climate normals, terrain indices ",
              "from the Copernicus GLO-30 DEM, Freshwater Atlas water body fractions, and dam storage / water licenses). ",
              "Discharge at the ungauged watershed is estimated by scaling the reference gauge record using ",
              "a simple area–precipitation index ratio (Morin 2002; Oudin et al. 2010).<br>",
              "<b>⚠ This model is a prototype and has NOT been validated.</b> Estimates may be unreliable.",
              "Do not use for regulatory, engineering, or water management decisions.<br>",
              "<b>Reference gauge:</b> The dropdown below lists candidate stations ranked by the model, with a ",
              "match (100% = as similar as the station's own basin); the top-ranked station is used unless you ",
              "choose another. The map shows the watershed ",
              "of interest (black), the reference gauge basin (green) and the top five candidate gauges.<br>",
              "<b>Sources:</b> WSC HYDAT database (Environment and Climate Change Canada); ",
              "ClimateBC v7.3 (Wang et al. 2016, <i>PLOS ONE</i>); Copernicus GLO-30 DEM."
            )})
            
            # Discharge plot + reference basin map for a given reference station ────────── ####
            discharge_stn <- NULL
            render_discharge <- function(my_force_station) {
              withProgress(message = "Updating reference station...", max = 2, {
                ref_stn_ws <- st_read(conn, query = paste0(
                  "SELECT stationnum,name,area,geometry FROM wsc_drainagebasin_clean_3005 WHERE stationnum = '",
                  my_force_station, "'")) %>% rename(geom = geometry)
                bbbbb <- st_bbox(bind_rows(ref_stn_ws %>% st_transform(4326), ws %>% st_transform(4326)))
                
                ref_lbl  <- paste0("Reference basin: ", my_force_station)
                ref_pt   <- stn_training %>% filter(station_number == my_force_station) %>% slice(1)
                cand_pts <- ref_rank %>% filter(rank <= 5, station_number != my_force_station, !is.na(lon))
                ref_q    <- ref_quality(ref_rank, new_ws2_forRF(), my_force_station)
                output$warn_discharge_ref  <- renderUI(ref_warning_html(ref_q, my_force_station))
                output$text_discharge_ref  <- renderUI(ref_explain_html(ref_rank, new_ws2_forRF(), my_force_station))
                output$table_discharge_ref <- renderTable(ref_compare_table(ref_rank, new_ws2_forRF(), my_force_station),
                                                          align = "l", spacing = "xs", na = "")
                
                output$map_discharge_ref <- renderLeaflet({
                  wsc_pp_ac <- wsc_pp %>% filter(status == "active")      %>% mutate(id = stationnum)
                  wsc_pp_dc <- wsc_pp %>% filter(status == "discontinued") %>% mutate(id = stationnum)
                  leaflet() %>%
                    addWMSTiles("http://maps.gov.bc.ca/arcserver/rest/services/province/roads_wm/MapServer/tile/{z}/{y}/{x}",
                                layers = "GRB_BSK", options = WMSTileOptions(format="image/png", transparent=TRUE)) %>%
                    addMeasure(primaryLengthUnit="kilometers", secondaryLengthUnit="meters",
                               primaryAreaUnit="hectares", secondaryAreaUnit="sqmeters", position="topleft") %>%
                    addCircleMarkers(data=wsc_pp_ac, lng=wsc_pp_ac$lon, lat=wsc_pp_ac$lat,
                                     color="steelblue", radius=1, group="WSC Active",
                                     label=paste0(wsc_pp_ac$name," - ",wsc_pp_ac$stationnum," [active]")) %>%
                    addCircleMarkers(data=wsc_pp_dc, lng=wsc_pp_dc$lon, lat=wsc_pp_dc$lat,
                                     color="grey", radius=1, group="WSC Discontinued",
                                     label=paste0(wsc_pp_dc$name," - ",wsc_pp_dc$stationnum," [discontinued]")) %>%
                    addPolygons(data = ref_stn_ws %>% st_transform(4326), opacity=1, fillOpacity=0.2,
                                fillColor="green", weight=2, color="green", group=ref_lbl,
                                label=paste0("Reference basin: ", my_force_station, " - ", ref_pt$name)) %>%
                    addPolygons(data = ws %>% st_transform(4326), opacity=1, fillOpacity=0, weight=2,
                                color="black", group="Watershed of Interest", label="Watershed of Interest") %>%
                    addCircleMarkers(lng=cand_pts$lon, lat=cand_pts$lat, radius=6, weight=2, color="darkorange",
                                     fillOpacity=0.8, group="Other top-5 candidates",
                                     label=paste0("#", cand_pts$rank, " ", cand_pts$station_number, " - ", cand_pts$name,
                                                  " (match ", fmt_score(cand_pts$match), ")")) %>%
                    addCircleMarkers(lng=ref_pt$lon, lat=ref_pt$lat, radius=7, weight=2, color="darkgreen",
                                     fillColor="green", fillOpacity=1, group=ref_lbl,
                                     label=paste0("Reference gauge: ", my_force_station, " - ", ref_pt$name)) %>%
                    fitBounds(bbbbb$xmin[[1]], bbbbb$ymin[[1]], bbbbb$xmax[[1]], bbbbb$ymax[[1]]) %>%
                    addLegend(position = "bottomright", opacity = 1,
                              colors = c("black", "green", "darkorange", "steelblue", "grey"),
                              labels = c("Watershed of interest", "Reference basin + gauge",
                                         "Other top-5 candidates", "WSC active", "WSC discontinued")) %>%
                    addLayersControl(overlayGroups = c("Watershed of Interest", ref_lbl, "Other top-5 candidates",
                                                       "WSC Active", "WSC Discontinued"),
                                     options = layersControlOptions(collapsed=TRUE)) %>%
                    addMouseCoordinates()
                })
                
                w_rf    <- new_ws2_forRF()
                # Daily flow for the flow-against-licensed-demand comparison (app_15)
                wl_ws$set_flow(tryCatch(pred_Q_daily(w_rf, my_force_station), error = function(e) {
                  message("Monthly flow for water allocations failed: ", conditionMessage(e)); NULL }))
                wsc_obs <- if (src_label == "Water Survey of Canada Basins") ws$gnis_id
                make_discharge_plot <- function(step) {
                  gg <- pred_Q_rf(w = w_rf, force_station = my_force_station, wsc_STATION_NUMBER = wsc_obs, step = step)
                  # PDF copy carries the match warning (the app shows it as a banner above the plot)
                  gg_plot_discharge2(if (ref_q$level == "good") gg else
                    gg + labs(subtitle = str_wrap(paste0(
                      if (ref_q$level == "poor") "WARNING: poor reference station match - " else "Caution: weak reference station match - ",
                      paste(ref_q$issues, collapse = "; ")), 100)))
                  gg
                }
                # Fill the PDF copy now, in case the plot is never viewed (hidden outputs don't render)
                make_discharge_plot(isolate(input$discharge_step))
                # Re-renders when the Daily / Weekly / Monthly toggle changes
                output$plot_discharge <- renderPlotly({
                  plotly::ggplotly(make_discharge_plot(input$discharge_step), dynamicTicks=TRUE, width=800)
                })
              })
              discharge_stn <<- my_force_station
            }
            
            # Render directly: if the predicted station equals the dropdown's current value,
            # updateSelectInput() doesn't fire the observer and the previous watershed's plot stayed
            render_discharge(ref_stn)
            
            # Reference station override. Replace (not stack) the observer from any previous run;
            # skip when the dropdown just echoes the station already rendered.
            if (!is.null(discharge_obs)) discharge_obs$destroy()
            discharge_obs <<- observeEvent(input$plot_discharge_site_sel, ignoreInit = TRUE, {
              my_force_station <- input$plot_discharge_site_sel
              if (!identical(my_force_station, discharge_stn)) render_discharge(my_force_station)
            })
            } else if (!is.null(discharge_obs)) {
              discharge_obs$destroy(); discharge_obs <<- NULL   # the last watershed's station picker
            }

          } 
          
          # FOREST DISTURBANCE ─────────────────────────────────────────────────────────── ####
          
          if ("Forest Disturbance" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Forest Disturbance")
            incProgress(1, detail = "Get Roads")
            
            dra <- postgis_get_line(to_clip = "dra", my_wkt = new_ws2_wkt)
            if (nrow(dra) > 0) {
              dra <- dra %>% st_make_valid() %>%
                mutate(length_km = as.numeric(st_length(.)) / 1000,
                       type = "dra", group = transport_line_surface_code_desc)
            } else {
              dra <- st_as_sf(data.frame(lon=-111,lat=55,length_km=0), coords=c("lon","lat"), crs=4326) %>%
                mutate(type="test",group="test") %>% filter(type != "test")
            }
            
            gg_dra <- dra %>% st_drop_geometry() %>% group_by(group) %>%
              dplyr::summarize(length_km = sum(length_km)) %>%
              ggplot() + geom_col(aes(group, length_km)) + theme_bw() +
              labs(x="", y="Length (km)",
                   title=paste0("Road network — total ", round(sum(dra$length_km),1), " km")) +
              scale_y_continuous(n.breaks=8)
            output$plot_dra <- renderPlotly({ ggplotly(gg_dra, dynamicTicks=TRUE, width=800) })
            output$text_plot_dra <- renderUI({ caption(
              "<b>Road network length by surface type</b> — total road length within the watershed, broken down by ",
              "surface classification (paved, loose, overgrown, etc.). Roads are a key driver of hydrological ",
              "connectivity, hillslope erosion, and fine-sediment delivery to streams. Road density ",
              "(km road per km² watershed) is used in some cumulative effects frameworks as an indicator ",
              "of landscape-level disturbance.<br>",
              "<b>Source:</b> BC Digital Road Atlas (DRA), BC Ministry of Transportation and Infrastructure. ",
              "BC Data Catalogue — updated continuously. Note: the DRA may not capture all resource roads ",
              "or recently decommissioned roads. For fine-scale road analysis, cross-reference with ",
              "Lidar-derived or remotely sensed road layers."
            )})
            
            incProgress(1, detail = "Get Wildfires")
            my_wf <- postgis_get_pol("fire", "fire_year", my_wkt = new_ws2_wkt, my_dem = dem)
            incProgress(1, detail = "Get Cutblocks")
            my_cb <- postgis_get_pol("cutblocks", "harvest_year", my_wkt = new_ws2_wkt, my_dem = dem)
            
            if (nrow(my_wf) == 0)
              my_wf <- st_as_sf(data.frame(clipped_area_m2=0,fire_year=1900,elevation=0,area_m2=0,lat=0,long=0,type="fire"), coords=c("long","lat"), crs=3005)
            if (nrow(my_cb) == 0)
              my_cb <- st_as_sf(data.frame(clipped_area_m2=0,harvest_year=1900,elevation=0,area_m2=0,lat=0,long=0,type="cutblock"), coords=c("long","lat"), crs=3005)
            
            # Annual disturbance ──────────────────────────────────────────────────────── 
            gg_timeseries <- bind_rows(
              my_wf %>% st_drop_geometry() %>% rename(year=fire_year) %>% dplyr::select(clipped_area_m2,year) %>% mutate(type="Wildfire"),
              my_cb %>% st_drop_geometry() %>% rename(year=harvest_year) %>% dplyr::select(clipped_area_m2,year) %>% mutate(type="Cutblock"),
              data.frame(year=seq(1900,lubridate::year(Sys.Date()),1), clipped_area_m2=0, type="Cutblock"),
              data.frame(year=seq(1900,lubridate::year(Sys.Date()),1), clipped_area_m2=0, type="Wildfire")) %>%
              group_by(type,year) %>%
              dplyr::summarize(area_km2 = sum(clipped_area_m2)/1e6) %>%
              ggplot() +
              geom_col(aes(year, area_km2, fill=type)) + theme_bw() +
              labs(x="", y="Area (km²)", title="Annual forest disturbance", fill="") +
              scale_fill_manual(values=c("darkgreen","orange")) +
              scale_y_continuous(n.breaks=8) + scale_x_continuous(n.breaks=10)
            output$plot_timeseries <- renderPlotly({ ggplotly(gg_timeseries, dynamicTicks=TRUE, width=800) })
            
            output$text_plot_timeseries <- renderUI({ caption(
              "<b>Annual forest disturbance history</b> — area of wildfire and harvesting within the watershed ",
              "by year, from 1900 to present. Bars represent new disturbance (not cumulative).<br>",
              "<b>Known limitations:</b> Cutblocks do not include forest removal on private land; cutblock ",
              "mapping is inconsistent before ~1950; older fire polygons are often poorly georeferenced; ",
              "wildfire polygons do not account for unburned islands within the perimeter.<br>",
              "<b>Sources:</b> BC Consolidated Cutblocks ",
              "(<a href='https://catalogue.data.gov.bc.ca/dataset/harvested-areas-of-bc-consolidated-cutblocks-' target='_blank'>BC Data Catalogue</a>); ",
              "BC Historical Wildfire Perimeters ",
              "(<a href='https://catalogue.data.gov.bc.ca/dataset/fire-perimeters-historical' target='_blank'>BC Data Catalogue</a>). ",
              "Both datasets are updated annually."
            )})
            
            # Cumulative disturbance ────────────────────────────────────────────────────
            a <- bind_rows(
              my_wf %>% st_drop_geometry() %>% rename(year=fire_year) %>% dplyr::select(clipped_area_m2,year) %>% mutate(type="Wildfire"),
              my_cb %>% st_drop_geometry() %>% rename(year=harvest_year) %>% dplyr::select(clipped_area_m2,year) %>% mutate(type="Cutblock"))
            gg_timeseries_cumsum <- a %>% filter(!is.na(year)) %>%
              bind_rows(data.frame(year=seq(1900,lubridate::year(Sys.Date()),1), clipped_area_m2=0, type="Cutblock"),
                        data.frame(year=seq(1900,lubridate::year(Sys.Date()),1), clipped_area_m2=0, type="Wildfire")) %>%
              group_by(type,year) %>%
              dplyr::summarize(area_km2=sum(clipped_area_m2)/1e6) %>%
              arrange(year) %>% mutate(cumsum=cumsum(area_km2)) %>%
              ggplot() +
              geom_col(aes(year, 100*(cumsum/new_ws2$area_km2), fill=type)) + theme_bw() +
              labs(x="", y="Cumulative disturbance (% of watershed)", title="Cumulative forest disturbance", fill="") +
              scale_fill_manual(values=c("darkgreen","orange")) +
              scale_y_continuous(n.breaks=8) + scale_x_continuous(n.breaks=10)
            output$plot_timeseries_cumsum <- renderPlotly({ ggplotly(gg_timeseries_cumsum, dynamicTicks=TRUE, width=800) })
            output$text_plot_timeseries_cumsum <- renderUI({ caption(
              "<b>Cumulative forest disturbance</b> — total area disturbed by wildfire and harvest, accumulated ",
              "over time as a percentage of total watershed area. Values can exceed 100% where the same area ",
              "has been disturbed more than once (e.g. harvested, regrown, then burned). ",
              "This metric complements the annual disturbance chart by showing the long-term footprint of ",
              "disturbance independent of recovery. It does NOT account for forest regeneration — see ",
              "Simplified ECA below for a recovery-adjusted index.<br>",
              "<b>Sources:</b> same as annual disturbance chart above."
            )})
            
            # ECA ───────────────────────────────────────────────────────────────────────
            eca <- bind_rows(
              my_wf %>% mutate(type="WILDFIRE") %>% rename(year=fire_year) %>% st_drop_geometry(),
              my_cb %>% mutate(type="CUTBLOCK") %>% rename(year=harvest_year) %>% st_drop_geometry()) %>%
              as_tibble() %>%
              mutate(ws_area = as.numeric(st_area(new_ws2[1,])) / 1e6,
                     eca = 100)
            
            # One recovery row per polygon per year since disturbance (vectorised; same rows as
            # binding a data frame per polygon)
            slope   <- 100 / 60
            eca_yrs <- Map(`:`, eca$year + 1, lubridate::year(lubridate::now()))
            idx     <- rep(seq_len(nrow(eca)), lengths(eca_yrs))
            yrs     <- unlist(eca_yrs)
            e <- bind_rows(
              eca,
              tibble(year    = yrs,
                     type    = eca$type[idx],
                     area    = eca$clipped_area_m2[idx] / 1e6,
                     ws_area = eca$ws_area[idx],
                     eca     = pmax(eca$eca[idx] - (yrs - eca$year[idx]) * slope, 0)))  # last: tibble() would mask `eca`
            
            gg_eca <- e %>%
              mutate(eca_area=(eca/100)*area, eca_area_ws_perc=100*(eca_area/ws_area)) %>%
              group_by(type,year) %>%
              summarize(eca=sum(eca_area_ws_perc, na.rm=TRUE)) %>%
              mutate(eca=signif(eca,3)) %>%
              group_by(year) %>% mutate(total_eca=sum(eca)) %>%
              ggplot() +
              geom_col(aes(year, eca, fill=type, group=total_eca)) + theme_bw() +
              scale_y_continuous(n.breaks=8) + scale_x_continuous(n.breaks=10) +
              labs(x="Year", y="Simplified ECA (%)", title="Simplified Equivalent Clearcut Area (ECA)") +
              scale_fill_manual(values=c("darkgreen","orange"))
            output$plot_eca <- renderPlotly({ ggplotly(gg_eca, dynamicTicks=TRUE, width=800) })
            
            output$text_plot_eca <- renderUI({ caption(
              "<b>Simplified Equivalent Clearcut Area (ECA)</b> — a basin-wide index of effective hydrological ",
              "disturbance that accounts for forest recovery. ECA expresses the area of forest disturbance ",
              "as a fraction of total watershed area, with a recovery factor applied to reduce the contribution ",
              "of older disturbances as vegetation regrows. Here, both wildfire and cutblocks are assumed to ",
              "recover linearly over 60 years (slope = 100/60 %/yr). There is significant uncertainty on these recovery times.<br>",
              "<b>Important caveats:</b> This Simplified ECA does not account for: non-forested areas (alpine, ",
              "wetlands, rock); permanent disturbances (roads, powerlines); variable recovery rates by site ",
              "or species; or forest health disturbances (mountain pine beetle, root disease). It should be ",
              "interpreted as an order-of-magnitude index only, and is <b>not equivalent</b> to a formally ",
              "audited ECA as defined under BC forest practice regulations.<br>",
              "<b>Reference:</b> Winkler, R.D. &amp; Boon, S. (2017). Equivalent Clearcut Area as an indicator ",
              "of hydrologic change in snow-dominated watersheds of southern BC. ",
              "<i>BC Ministry of Forests, Lands and NRO, Extension Note EN-118.</i>")})
            
            # Elevation bins ────────────────────────────────────────────────────────────
            incProgress(1, detail = "Polygon elevations")
            gg_elevbins <- bind_rows(
              my_wl %>% st_drop_geometry() %>% dplyr::select(type,clipped_area_m2,elevation),
              my_lk %>% st_drop_geometry() %>% dplyr::select(type,clipped_area_m2,elevation),
              my_gl %>% st_drop_geometry() %>% dplyr::select(type,clipped_area_m2,elevation),
              my_wf %>% st_drop_geometry() %>% dplyr::select(type,clipped_area_m2,elevation),
              my_cb %>% st_drop_geometry() %>% dplyr::select(type,clipped_area_m2,elevation)) %>%
              as_tibble() %>%
              mutate(bin=cut(elevation, breaks=seq(0,5000,100), labels=seq(0,4900,100))) %>%
              group_by(type,bin) %>%
              dplyr::summarize(area_km2=sum(clipped_area_m2/1e6)) %>%
              mutate(bin=as.numeric(as.character(bin))) %>%
              ggplot() +
              geom_col(aes(bin, area_km2, fill=type)) +
              labs(x="Centroid elevation (m)", y="Area (km²)", title="Land cover types by elevation band") +
              theme_bw() + coord_flip() +
              scale_fill_manual(values=c("darkgreen","orange","grey60","steelblue","#aec7e8"))
            output$plot_elevbins <- renderPlotly({ ggplotly(gg_elevbins, dynamicTicks=TRUE, width=800) })
            output$text_plot_elevbins <- renderUI({ caption(
              "<b>Land cover by elevation band</b> — distribution of wildfire, cutblocks, lakes, wetlands, and ",
              "glaciers across 100 m elevation bins, based on the centroid elevation of each polygon. ",
              "This allows rapid identification of which elevation zones are most affected by disturbance, ",
              "and how water body coverage (important for streamflow buffering) varies with elevation. ",
              "Note that centroid elevation is an approximation — large polygons spanning multiple elevation ",
              "bands are assigned a single value, which may underrepresent high-elevation or low-elevation margins.<br>",
              "<b>Elevation source:</b> Copernicus GLO-30 DEM sampled at polygon centroids."
            )})
            
          } # end Forest Disturbance
          
          # CEF HUMAN DISTURBANCE ──────────────────────────────────────────────────────── ####
          
          if ("CEF Human Disturbance - 2021" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "CEF Human Disturbance")
            incProgress(1, detail = "Get CEF disturbance")
            
            bc_cef_2021 <- postgis_get_pol("bc_cef_2021", "*", my_wkt = new_ws2_wkt, elev = FALSE)
            
            bc_cef_2021_sum <- bc_cef_2021 %>%
              mutate(area_km22 = as.numeric(st_area(.))/1e6) %>%
              st_drop_geometry() %>%
              group_by(cef_disturb_group, cef_human_disturb_flag) %>%
              summarize(area=sum(area_km22))
            
            output$plot_cef_group <- renderPlotly({
              plot_ly(bc_cef_2021_sum,
                      labels=~paste0(gsub("_"," ",gsub("BTM - ","",cef_disturb_group))),
                      values=~area, type="pie", hole=0.6, width=800,
                      textinfo="percent", hoverinfo="text",
                      text=~paste0(cef_human_disturb_flag,"\n",cef_disturb_group,"\n",round(area,1)," km²"),
                      showlegend=TRUE) %>%
                layout(title="CEF Human Disturbance 2021 — by disturbance group",
                       xaxis=list(showgrid=FALSE,zeroline=FALSE,showticklabels=FALSE),
                       yaxis=list(showgrid=FALSE,zeroline=FALSE,showticklabels=FALSE))
            })
            
            bc_cef_2021_sum_flag <- bc_cef_2021 %>%
              mutate(area_km22=as.numeric(st_area(.))/1e6) %>%
              st_drop_geometry() %>%
              group_by(cef_human_disturb_flag) %>%
              summarize(area=sum(area_km22))
            
            output$plot_cef_group_flag <- renderPlotly({
              plot_ly(bc_cef_2021_sum_flag,
                      labels=~paste0(gsub("_"," ",gsub("BTM - ","",cef_human_disturb_flag))),
                      values=~area, type="pie", hole=0.6, width=800,
                      textinfo="percent", hoverinfo="text",
                      text=~paste0(cef_human_disturb_flag,"\n",round(area,1)," km²"),
                      showlegend=TRUE) %>%
                layout(title="CEF Human Disturbance 2021 — summarised by flag",
                       xaxis=list(showgrid=FALSE,zeroline=FALSE,showticklabels=FALSE),
                       yaxis=list(showgrid=FALSE,zeroline=FALSE,showticklabels=FALSE))
            })
            
            output$text_plot_cef_group_flag <- renderUI({ caption(
              "<b>Cumulative Effects Framework (CEF) Human Disturbance 2021</b> — a consolidated spatial ",
              "layer integrating multiple anthropogenic disturbance types into a single provincial-scale ",
              "footprint dataset. The top chart breaks down disturbance by detailed group (e.g. harvested ",
              "areas, roads, mines, urban, agriculture). The lower chart summarises into broad flags ",
              "(e.g. 'Human Disturbance', 'Natural Landbase'). Areas are shown as km² and as a percentage ",
              "of total watershed area.<br>",
              "<b>Disturbance types included:</b> harvested areas, roads and linear features, pipelines, ",
              "transmission lines, mines and quarries, agriculture, urban and industrial development, ",
              "and other anthropogenic footprints mapped as of 2021.<br>",
              "<b>Source:</b> BC CEF Human Disturbance Footprint 2021 ",
              "(<a href='https://catalogue.data.gov.bc.ca/dataset/ce-disturbance-2021/' target='_blank'>BC Data Catalogue</a>). ",
              "Developed by the BC Ministry of Forests for Cumulative Effects Framework assessments. ",
              "Methodology: ",
              "<a href='https://www2.gov.bc.ca/gov/content/environment/natural-resource-stewardship/cumulative-effects-framework' target='_blank'>CEF program page</a>."
            )})
            
          } # end CEF
          
          # STREAM PROFILE ───────────────────────────────────────────────────────────────####
          
          if ("Stream Profile" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Stream Profile")
            incProgress(1, detail = "Getting stream profile")
            
            SO <- if (new_ws2$area_km2 < 1000) 1 else 2
            
            my_stream_network <- bcdata::bcdc_query_geodata("freshwater-atlas-stream-network") %>%
              filter(INTERSECTS(new_ws2)) %>%
              filter(STREAM_ORDER >= SO) %>%
              filter(!is.na(GNIS_NAME)) %>%
              collect()
            
            if (nrow(my_stream_network) == 0)
              my_stream_network <- bcdata::bcdc_query_geodata("freshwater-atlas-stream-network") %>%
              filter(INTERSECTS(new_ws2)) %>%
              filter(STREAM_ORDER >= SO) %>%
              collect() %>% mutate(GNIS_NAME = new_ws2$gnis_name)
            
            my_stream_network_l <- my_stream_network %>%
              st_intersection(new_ws2) %>%
              group_by(GNIS_NAME) %>% summarize() %>%
              mutate(length_km = round(as.numeric(st_length(.)/1000), 1)) %>%
              st_drop_geometry()
            
            if (nrow(my_stream_network_l) > 0) {
              my_stream_network_pt <- my_stream_network %>%
                st_cast(to = "POINT") %>%
                dplyr::select(geometry, BLUE_LINE_KEY, GNIS_NAME) %>%
                mutate(coords=st_coordinates(.), X=coords[,"X"], Y=coords[,"Y"], Z=coords[,"Z"]) %>%
                dplyr::select(-coords) %>% arrange(Z) %>%
                st_intersection(new_ws2)
              my_stream_network_pt <- my_stream_network_pt[seq(1, nrow(my_stream_network_pt), 10), ]
              
              keys <- my_stream_network %>% st_drop_geometry() %>% filter(!is.na(GNIS_NAME)) %>%
                group_by(BLUE_LINE_KEY, GNIS_NAME) %>% dplyr::summarize(n=n()) %>%
                arrange(-n) %>% ungroup() %>% filter(row_number() <= 5) %>% pull(BLUE_LINE_KEY)
              
              max_magnitude <- my_stream_network %>% st_drop_geometry() %>%
                filter(!is.na(GNIS_NAME), BLUE_LINE_KEY %in% keys) %>%
                group_by(BLUE_LINE_KEY, GNIS_NAME) %>%
                dplyr::summarize(STREAM_MAGNITUDE_MAX=max(STREAM_MAGNITUDE)) %>%
                arrange(-STREAM_MAGNITUDE_MAX)
              
              my_stream_network_main_pt <- my_stream_network_pt %>%
                filter(BLUE_LINE_KEY == max_magnitude[1,]$BLUE_LINE_KEY) %>%
                mutate(dist_seg_m = replace_na(as.numeric(st_distance(geometry,lag(geometry),by_element=TRUE)),0),
                       dist_tot_m = cumsum(dist_seg_m))
              
              # Each tributary starts at its confluence: the distance from the outlet of the nearest
              # point on the streams already placed. Main stem first, then tributaries largest first,
              # so a tributary of a tributary joins the stream it flows into.
              # (The old version looked for a main-stem point that was both the closest and had the
              # shortest segment, which is almost never the same point, so every tributary was dropped.)
              if (nrow(max_magnitude) > 1) {
                for (i in 2:nrow(max_magnitude)) {
                  trib_pt <- my_stream_network_pt %>%
                    filter(BLUE_LINE_KEY == max_magnitude[i,]$BLUE_LINE_KEY) %>%
                    mutate(dist_seg_m=replace_na(as.numeric(st_distance(geometry,lag(geometry),by_element=TRUE)),0),
                           dist_tot_m=cumsum(dist_seg_m))
                  if (nrow(trib_pt) == 0) next
                  confluence <- my_stream_network_main_pt[st_nearest_feature(trib_pt[1,], my_stream_network_main_pt),]
                  my_stream_network_main_pt <- bind_rows(
                    my_stream_network_main_pt,
                    trib_pt %>% mutate(dist_tot_m = dist_tot_m + confluence$dist_tot_m[1]))
                }
              }

              my_stream_network_main_pt <- my_stream_network_main_pt %>%
                full_join(max_magnitude, by = c("BLUE_LINE_KEY", "GNIS_NAME")) %>% mutate(name=GNIS_NAME)
              
              t <- my_stream_network_main_pt %>%
                left_join(my_stream_network_l %>% st_drop_geometry(), by = "GNIS_NAME") %>%
                mutate(label=paste0(GNIS_NAME," (",round(length_km,1)," km)"))
              
              t$label <- with(t, reorder(label, -length_km))
              
              gg_profile <- ggplot(t) +
                geom_line(aes(dist_tot_m/1000, Z, color=label)) + theme_bw() +
                labs(x="Distance from outlet (km)", y="Elevation (m a.s.l.)",
                     color="Stream", title="Longitudinal stream profile")
              output$plot_profile <- renderPlotly({ ggplotly(gg_profile, dynamicTicks=TRUE, width=800) })


            } else {
              output$plot_profile <- renderPlotly({ req(FALSE) })   # no streams: blank, stops the spinner
            }
            
            output$text_plot_profile <- renderUI({ caption(
              "<b>Longitudinal stream profile</b> — elevation plotted against distance from the watershed outlet for the ",
              "main stem and up to five major named tributaries. Profile shape reveals geomorphic structure: ",
              "steep upper reaches indicate high-energy headwater zones; concave-up profiles suggest graded ",
              "equilibrium conditions; knickpoints (abrupt elevation steps) indicate lithological boundaries, ",
              "faults, or recent incision following glacial retreat or base-level change.<br>",
              "Each tributary starts at its confluence: its lowest point is snapped to the nearest point on the main stem ",
              "or on a larger tributary already placed, so it begins at that point's distance from the outlet.<br>",
              "Stream order filter: order ≥1 (watershed &lt;1,000 km²) or ≥2 (≥1,000 km²) to reduce noise. ",
              "Only streams with GNIS names are shown.<br>",
              "<b>Source:</b> BC Freshwater Atlas Stream Network — XYZ vertex coordinates are sourced from ",
              "the provincial DEM compilation. BC Data Catalogue (OGL-BC 2.0)."
            )})
            
          } # end Stream Profile
          
          # CLIMATEBC ────────────────────────────────────────────────────────────────────####
          
          if ("ClimateBC" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "ClimateBC")
            incProgress(1, detail = "Get ClimateBC")
            
            base_url <- "https://bcbasin.s3.ca-central-1.amazonaws.com/climateBC_cog/"
            vars    <- c("PAS","MAT","MAP","CMD")
            periods <- c("Normal_1961_1990","Normal_1971_2000","Normal_1981_2010","Normal_1991_2020",
                         "13GCMs_ensemble_ssp126_2011-2040","13GCMs_ensemble_ssp126_2041-2070","13GCMs_ensemble_ssp126_2071-2100",
                         "13GCMs_ensemble_ssp245_2011-2040","13GCMs_ensemble_ssp245_2041-2070","13GCMs_ensemble_ssp370_2071-2100",
                         "13GCMs_ensemble_ssp370_2011-2040","13GCMs_ensemble_ssp585_2041-2070","13GCMs_ensemble_ssp585_2071-2100")
            combos <- expand.grid(period=periods, var=vars, stringsAsFactors=FALSE)
            
            climateBC <- rast(lapply(seq_len(nrow(combos)), function(i) {
              url <- sprintf("/vsicurl/%sBC_800m_%s_%s_cog.tif", base_url, combos$period[i], combos$var[i])
              rrr <- rast(url); crs(rrr) <- "EPSG:4326"
              r_crop <- crop(rrr, vect(new_ws2 %>% st_transform(crs(rrr))))
              names(r_crop) <- paste0(combos$period[i], "_", combos$var[i])
              r_crop
            }))
            
            climateBC_pts <- terra::spatSample(vect(new_ws2 %>% st_transform(4326)), method="regular", size=1000)
            climateBC_pts_dat <- terra::extract(climateBC, climateBC_pts) %>% as_tibble() %>%
              pivot_longer(-ID) %>%
              mutate(
                period = case_when(
                  str_detect(name,"Normal_1961_1990") ~ "1961-1990",
                  str_detect(name,"Normal_1971_2000") ~ "1971-2000",
                  str_detect(name,"Normal_1981_2010") ~ "1981-2010",
                  str_detect(name,"Normal_1991_2020") ~ "1991-2020",
                  str_detect(name,"_2011-2040_")      ~ "2011-2040",
                  str_detect(name,"_2041-2070_")      ~ "2041-2070",
                  str_detect(name,"_2071-2100_")      ~ "2071-2100",
                  TRUE ~ "Error"),
                parameter = case_when(
                  str_detect(name,"MAP") ~ "Mean Annual Precipitation",
                  str_detect(name,"MAT") ~ "Mean Annual Temperature",
                  str_detect(name,"CMD") ~ "Cumulative Moisture Deficit",
                  str_detect(name,"PAS") ~ "Precipitation as Snow",
                  TRUE ~ "Error"),
                model = case_when(
                  str_detect(name,"Normal_")  ~ "Historic",
                  str_detect(name,"13GCMs_") ~ "13_GCMs",
                  TRUE ~ "Error"),
                ssp = case_when(
                  str_detect(name,"_ssp126_") ~ "SSP1-2.6",
                  str_detect(name,"_ssp245_") ~ "SSP2-4.5",
                  str_detect(name,"_ssp370_") ~ "SSP3-7.0",
                  str_detect(name,"_ssp585_") ~ "SSP5-8.5",
                  TRUE ~ "Historic"),
                year = case_when(
                  period=="1961-1990"~1975, period=="1971-2000"~1985,
                  period=="1981-2010"~1995, period=="1991-2020"~2005,
                  period=="2011-2040"~2025, period=="2041-2070"~2055,
                  period=="2071-2100"~2085, TRUE~0))
            
            make_clim_plot <- function(param_name, y_label) {
              ggplotly(
                climateBC_pts_dat %>%
                  filter(parameter==param_name, model %in% c("Historic","13_GCMs")) %>%
                  group_by(period,ssp,year) %>%
                  dplyr::summarize(
                    q25  = quantile(value, 0.25, na.rm=TRUE),
                    mean = mean(value, na.rm=TRUE),
                    q75  = quantile(value, 0.75, na.rm=TRUE)) %>%
                  ggplot() +
                  geom_rect(aes(xmin=year-14, xmax=year+15, ymin=q25, ymax=q75,
                                color=ssp, fill=ssp, group=period), alpha=0.25) +
                  geom_point(aes(x=year, y=mean, color=ssp), size=2) +
                  labs(x="Period mid-point", y=y_label, color="Scenario", fill="Scenario") +
                  theme_bw(),
                dynamicTicks=TRUE, width=800)
            }
            
            make_clim_gg <- function(param_name, y_label) {
              climateBC_pts_dat %>%
                filter(parameter == param_name, model %in% c("Historic","13_GCMs")) %>%
                group_by(period, ssp, year) %>%
                dplyr::summarize(
                  q25  = quantile(value, 0.25, na.rm=TRUE),
                  mean = mean(value, na.rm=TRUE),
                  q75  = quantile(value, 0.75, na.rm=TRUE)) %>%
                ggplot() +
                geom_rect(aes(xmin=year-14, xmax=year+15, ymin=q25, ymax=q75,
                              color=ssp, fill=ssp, group=period), alpha=0.25) +
                geom_point(aes(x=year, y=mean, color=ssp), size=2) +
                labs(x="Period mid-point", y=y_label, color="Scenario", fill="Scenario") +
                theme_bw()
            }
            
            clim_caption <- function(var_name = "t", var_desc = "t", units = "t") {
              caption(
                "<b>", var_name, " (", units, ")</b> — ", var_desc, " ",
                "Shaded rectangles span the 25th–75th percentile of values sampled across the watershed ",
                "for each climate normal period (historic) or projection window (future). ",
                "Points show the spatial mean. Each future window represents a 30-year ensemble mean from ",
                "13 CMIP6 General Circulation Models (GCMs) for the specified SSP scenario.<br>",
                "<b>SSP scenarios:</b> SSP1-2.6 = low emissions (Paris-aligned); SSP2-4.5 = intermediate; ",
                "SSP3-7.0 = high emissions; SSP5-8.5 = very high emissions (fossil-fuel intensive).<br>",
                "<b>Source:</b> ClimateBC v7.3 (Wang et al. 2016, <i>PLOS ONE</i> 11(12): e0156720). ",
                "800 m downscaled grids for BC; 13-GCM ensemble from CMIP6. ",
                "<a href='https://climatebc.ca/' target='_blank'>climatebc.ca</a>."
              )
            }
            
            gg_mat      <- make_clim_gg("Mean Annual Temperature",    "Mean Annual Temperature (\u00b0C)")
            gg_map_clim <- make_clim_gg("Mean Annual Precipitation",  "Mean Annual Precipitation (mm/yr)")
            gg_pas      <- make_clim_gg("Precipitation as Snow",      "Precipitation as Snow (mm/yr)")
            gg_cmd      <- make_clim_gg("Cumulative Moisture Deficit","Cumulative Moisture Deficit (mm)")
            
            output$plot_mat <- renderPlotly({ make_clim_plot("Mean Annual Temperature", "Mean Annual Temperature (°C)") })
            output$plot_map <- renderPlotly({ make_clim_plot("Mean Annual Precipitation","Mean Annual Precipitation (mm/yr)") })
            output$plot_pas <- renderPlotly({ make_clim_plot("Precipitation as Snow",   "Precipitation as Snow (mm/yr)") })
            output$plot_cmd <- renderPlotly({ make_clim_plot("Cumulative Moisture Deficit","Cumulative Moisture Deficit (mm)") })
            
            output$text_plot_mat <- renderUI({ clim_caption("Mean Annual Temperature","Watershed-averaged mean annual temperature (MAT).","°C") })
            output$text_plot_map <- renderUI({ clim_caption("Mean Annual Precipitation","Watershed-averaged mean annual precipitation (MAP). An increase in MAP generally increases total runoff, though the timing shift from snow to rain can reduce summer baseflow in nival watersheds.","mm/yr") })
            output$text_plot_pas <- renderUI({ clim_caption("Precipitation as Snow","Watershed-averaged precipitation falling as snow (PAS). PAS is a key driver of snowpack accumulation and spring freshet timing. Declining PAS increases the rain fraction and shifts runoff earlier in the water year.","mm/yr") })
            output$text_plot_cmd <- renderUI({ clim_caption("Cumulative Moisture Deficit","Watershed-averaged annual moisture deficit (CMD). CMD is the sum of monthly differences between potential evapotranspiration (PET) and precipitation when PET exceeds precipitation — a proxy for summer drought stress. Higher CMD values indicate greater soil moisture deficits and increased wildfire risk.","mm") })
            
          } # end ClimateBC
          
          # WATER ALLOCATIONS ────────────────────────────────────────────────────────────####
          
          if ("Water Allocations" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Water Allocations")
            incProgress(1, detail = "Water allocations")
            wl_ws$run(new_ws2)

          } # end Water Allocations
          
          # LANDSLIDE ZONATION ───────────────────────────────────────────────────────────####
          
          if ("Landslide Zonation" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Landslide Zonation")
            incProgress(1, detail = "Calculating landslide zonation...")
            
            slp <- rast("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/slp_perc_cog.tif",
                        win = ext(new_ws2 %>% st_transform(3005)))
            slp <- mask(slp, vect(new_ws2 %>% st_transform(crs(slp))))
            
            url_map <- sprintf("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/climateBC_cog/BC_800m_Normal_1991_2020_MAP_cog.tif")
            rrr <- rast(url_map); crs(rrr) <- "EPSG:4326"
            map_raster <- crop(rrr, vect(new_ws2 %>% st_transform(crs(rrr)))) %>%
              terra::mask(vect(new_ws2 %>% st_transform(4326)))
            
            rcl_map <- matrix(c(0,2000,1, 2000,3000,2, 3000,Inf,3), ncol=3, byrow=TRUE)
            rlf <- classify(map_raster, rcl_map, include.lowest=TRUE)
            rlf <- project(rlf, slp, method="near") #resample(project(rlf, slp, method="near"), slp, method="near")
            levels(rlf) <- data.frame(value=1:3, label=c("Low (<2000 mm)","Moderate (2000–3000 mm)","High (>3000 mm)"))
            
            rcl_slp <- matrix(c(0,60,1, 60,Inf,2), ncol=3, byrow=TRUE)
            slp_cls <- classify(slp, rcl_slp, include.lowest=TRUE)
            levels(slp_cls) <- data.frame(value=1:2, label=c("≤60%",">60%"))
            
            ls_susc <- rlf + (slp_cls * 10)
            rcl_ls  <- matrix(c(11,1, 12,2, 13,3, 21,3, 22,4, 23,5), ncol=2, byrow=TRUE)
            ls_susc <- classify(ls_susc, rcl_ls)
            levels(ls_susc) <- data.frame(value=1:5, label=c("Low","Low–Moderate","Moderate","High","High"))
            
            ws_border <- geom_sf(data=new_ws2, fill=NA, linewidth=0.8, colour="black")
            rlf_cols  <- c("Low (<2000 mm)"="#fee090","Moderate (2000–3000 mm)"="#f46d43","High (>3000 mm)"="#d73027")
            slp_cols  <- c("≤60%"="#d9f0d3",">60%"="#1b7837")
            susc_cols <- c("Low"="#1a9641","Low–Moderate"="#a6d96a","Moderate"="orange","High"="#d73027")
            
            gg_rlf_map <- ggplot() + tidyterra::geom_spatraster(data=map_raster) +
              scale_fill_gradientn(colours=rev(hcl.colors(9,"Blues 3")),na.value=NA) + ws_border +
              labs(title="A) Mean Annual Precipitation (1991–2020)", fill="mm/yr") + theme_void()
            output$plot_rlf_map <- renderPlot({ print(gg_rlf_map) })
            
            gg_rlf_mapz <- ggplot() + tidyterra::geom_spatraster(data=rlf, aes(fill=label)) +
              scale_fill_manual(values=rlf_cols, limits=names(rlf_cols), na.value=NA, drop=FALSE) + ws_border +
              labs(title="B) Precipitation zone", fill=NULL) + theme_void()
            output$plot_rlf_mapz <- renderPlot({ print(gg_rlf_mapz) })
            
            gg_rlf_slp <- ggplot() + tidyterra::geom_spatraster(data=slp) +
              scale_fill_gradientn(colours=hcl.colors(9,"Viridis"), na.value=NA) + ws_border +
              labs(title="C) Slope (%)", fill="%") + theme_void()
            output$plot_rlf_slp <- renderPlot({ print(gg_rlf_slp) })
            
            gg_rlf_slpz <- ggplot() + tidyterra::geom_spatraster(data=slp_cls, aes(fill=label)) +
              scale_fill_manual(values=slp_cols, limits=names(slp_cols), na.value=NA, drop=FALSE) + ws_border +
              labs(title="D) Steep terrain (>60%)", fill=NULL) + theme_void()
            output$plot_rlf_slpz <- renderPlot({ print(gg_rlf_slpz) })
            
            gg_rlf_ls <- ggplot() + tidyterra::geom_spatraster(data=ls_susc, aes(fill=label)) +
              scale_fill_manual(values=susc_cols, limits=names(susc_cols), na.value=NA, drop=FALSE) + ws_border +
              labs(title="E) Landslide susceptibility (composite)", fill=NULL) + theme_void()
            output$plot_rlf_ls <- renderPlot({ print(gg_rlf_ls) })
            
            output$text_plot_rlf_map <- renderUI({ caption(
              "<b>Panels A &amp; B — Mean Annual Precipitation (MAP)</b> — continuous and classified precipitation ",
              "from the ClimateBC 1991–2020 normal period at 800 m resolution. Three MAP zones are used: ",
              "Low (&lt;2,000 mm/yr), Moderate (2,000–3,000 mm/yr), and High (&gt;3,000 mm/yr). Higher precipitation ",
              "increases pore-water pressure and soil saturation, both of which strongly influence shallow ",
              "landslide initiation (Jakob &amp; Hungr 2005)."
            )})
            output$text_plot_rlf_slp <- renderUI({ caption(
              "<b>Panels C &amp; D — Slope gradient</b> — continuous slope (%) and binary classification into ",
              "≤60% and &gt;60% slope classes. The 60% threshold (~31°) is widely used in BC forest practice ",
              "as a first-order indicator of terrain instability and potential for shallow translational or ",
              "rotational landslides (BC MFLNRORD Terrain Stability Mapping Standards)."
            )})
            output$text_plot_rlf <- renderUI({ caption(
              "<b>Panel E — Composite landslide susceptibility</b> — combines the MAP zone and slope class ",
              "into a 5-class susceptibility index using a simple look-up table rule:<br>",
              "Low MAP + gentle slope → Low; Moderate MAP + steep slope → High; High MAP + steep slope → High.<br>",
              "<b>⚠ Important limitations:</b> This is a simplified first-pass screening tool only. It does NOT ",
              "incorporate soil type, surficial geology, forest cover, aspect, slope curvature, proximity to ",
              "drainage, or historical landslide inventory data. It has NOT been validated against observed ",
              "landslide events and should NOT be used for site-level hazard assessment, land-use planning, ",
              "or engineering design. For formal terrain stability assessment in BC, refer to qualified ",
              "geoscience professionals and the Terrain Stability Mapping standards.<br>",
              "<b>Sources:</b> Slope — derived from Copernicus GLO-30 DEM; MAP — ClimateBC v7.3 (Wang et al. 2016). ",
              "Jakob, M. &amp; Hungr, O. (Eds.) (2005). <i>Debris-flow Hazards and Related Phenomena.</i> Springer."
            )})
            
          } # end Landslide Zonation
          
          # SNOW REMOTE SENSING ──────────────────────────────────────────────────────────####
          
          if ("Snow Remote Sensing" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Snow Remote Sensing")
            incProgress(1, detail = "Mapping snow probability...")
            
            snow <- rast(get_snow_vrt(), win = terra::ext(new_ws2_4326))
            names(snow) <- snow_days

            # Separate object so the 30 m `dem` (used by the DEM download) isn't replaced by the snow grid
            snow_dem <- project(dem, snow, method="bilinear")
            snow_dem <- terra::mask(snow_dem, vect(new_ws2_4326))
            snow     <- terra::mask(snow, vect(new_ws2_4326))

            elev_vals <- values(snow_dem, mat=FALSE)
            breaks    <- seq(0, 10, by=1)
            labels    <- paste0(head(breaks*10,-1), "-", tail(breaks*10,-1), "%")
            
            results <- map_dfr(names(snow), function(i) {
              prob_vals <- values(snow[[i]], mat=FALSE)
              valid     <- !is.na(prob_vals) & !is.na(elev_vals)
              if (sum(valid)==0) return(tibble())
              tibble(prob=prob_vals[valid], elev=elev_vals[valid]) %>%
                mutate(prob_bin=cut(prob, breaks=breaks, labels=labels, include.lowest=TRUE, right=TRUE)) %>%
                filter(!is.na(prob_bin)) %>%
                summarise(elev_p05=quantile(elev,0,na.rm=TRUE), n_pixels=n(), .by=prob_bin) %>%
                mutate(doy=i)
            }, .progress=TRUE)
            
            results <- results %>% mutate(prob_bin=factor(prob_bin, levels=labels))
            d <- as.data.frame(snow_dem$COP_GLO30_FOR_watershedBC_cog)$COP_GLO30_FOR_watershedBC_cog
            
            p_snow_elev <- results %>%
              mutate(prob_bin=ifelse(prob_bin %in% c("50-60%","60-70%","70-80%","80-90%","90-100%"),
                                     "50-100%","0-50%")) %>%
              group_by(prob_bin, doy) %>% summarize(elev_p05=min(elev_p05)) %>%
              full_join(data.frame(doy=names(snow), prob_bin="50-100%", elev_p05=max(d)), by = c("prob_bin", "doy", "elev_p05")) %>%
              filter(prob_bin=="50-100%") %>%
              mutate(date=as.Date("2000-01-01") + as.numeric(doy),
                     date=if_else(month(date)>=9, date-years(1), date)) %>%
              group_by(doy,prob_bin,date) %>% summarise(elev_p05=min(elev_p05)) %>%
              ggplot(aes(x=date, y=elev_p05)) +
              geom_ribbon(aes(ymin=elev_p05, ymax=max(d), fill=">50% snow"), color="black") +
              geom_ribbon(aes(ymin=min(d),   ymax=elev_p05, fill="<50% snow"), color="black") +
              scale_fill_manual(values=c("orange","steelblue")) +
              scale_x_date(date_labels="%b", date_breaks="1 month",
                           limits=as.Date(c("1999-09-01","2000-08-31")), expand=c(0,0)) +
              theme_classic() +
              labs(x="", y="Elevation (m a.s.l.)",
                   fill="Snow probability at this elevation",
                   title="Snow line elevation — median day-of-year, 2001–2023") +
              scale_y_continuous(n.breaks=7, expand=c(0,0)) +
              theme(legend.position="bottom", legend.title=element_blank())
            
            snow_season <- sum(snow > 2, na.rm=TRUE) * 5
            snow_season <- terra::mask(snow_season, vect(new_ws2_4326))
            brks     <- c(0,30,60,90,120,150,180,240,300,365)
            lbls     <- c("<30","30-60","60-90","90-120","120-150","150-180","180-240","240-300","300-365")
            rcl_dur  <- cbind(head(brks,-1), tail(brks,-1), seq_along(lbls))
            snow_class <- terra::classify(snow_season, rcl_dur, include.lowest=TRUE)
            levels(snow_class) <- data.frame(id=seq_along(lbls), label=lbls)
            cols <- setNames(hcl.colors(length(lbls),"Spectral"), lbls)
            
            p_snow_map <- ggplot() +
              tidyterra::geom_spatraster(data=snow_class) +
              scale_fill_manual(values=cols, name="Snow season\n(days)", limits=lbls, drop=TRUE, na.value=NA) +
              geom_sf(data=new_ws2_4326, fill=NA, color="black", linewidth=1) +
              theme_void() +
              labs(title="Snow season duration (days with >50% snow probability, 2001–2023 median)")
            
            output$plot_snowrs_plot  <- renderPlotly({ ggplotly(p_snow_elev) %>%
                layout(xaxis=list(tickformat="%b", dtick="M1")) })
            output$plot_snowrs_map   <- renderPlot({ p_snow_map })
            
            output$text_plot_snowrs_elev <- renderUI({ caption(
              "<b>Snow line elevation transect</b> — shows the elevation at which at least 50% of pixels have ",
              "snow present, for each 5-day interval through the water year (September–August). The blue area ",
              "above the line represents the snow-covered zone (&gt;50% probability); the orange area below ",
              "is the snow-free zone. The curve reveals the seasonal rise (melt-out) and fall (accumulation) ",
              "of the transient snow line, and the minimum snow line elevation in mid-winter."
            )})
            output$text_plot_snowrs_map <- renderUI({ caption(
              "<b>Snow season duration map</b> — spatial distribution of annual snow season length, defined as ",
              "the number of days per year when a pixel has &gt;50% probability of snow cover. Longer snow ",
              "seasons (blue/purple) indicate persistent snowpacks at high elevations; shorter seasons ",
              "(red/orange) indicate transitional or rain-dominated zones.<br>",
              "<b>Source:</b> MODIS Terra &amp; Aqua "
            )})
            
          } # end Snow Remote Sensing
          
          # SATELLITE IMAGERY ────────────────────────────────────────────────────────────####
          
          if ("Satellite Imagery" %in% modules) {
            
            showTab(inputId = "module_tabs", target = "Satellite Imagery")
            incProgress(1, detail = "Loading satellite imagery...")
            
            v     <- vect(new_ws2 %>% st_transform(4326))
            ext4326 <- terra::ext(new_ws2_4326)
            
            r1985 <- terra::rast("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/1985_1990v3_COG_AV_JP_BIG.tif",
                                 win = ext4326)
            output$plot_landsat_1985 <- renderPlot({
              plot(r1985, main = "Landsat TM — 1985–1990 mosaic (true colour)", mar = 2)
              plot(v, add = TRUE, border = "red", lwd = 2)
            }, height = 800, width = 800)
            output$text_plot_landsat_1985 <- renderUI({ caption(
              "<b>Landsat 5 TM mosaic, 1985–1990</b> — cloud-free median composite of Landsat 5 Thematic Mapper ",
              "surface reflectance imagery (Bands 3-2-1 = RGB true colour). The 5-year window improves cloud ",
              "and shadow gap-filling in cloudy coastal and mountain environments. Spatial resolution: 30 m.<br>",
              "This image provides a baseline land-cover snapshot for assessing long-term change — particularly ",
              "forest cover, glacier extent, and land clearing — relative to the 2020 and 2023 composites.<br>",
              "<b>Source:</b> Landsat 5 TM Collection 2 Level-2 surface reflectance (USGS). Processed and ",
              "mosaicked by BC Ministry of Forests. Served as a JPEG-compressed Cloud-Optimised GeoTIFF ",
              "(COG) from AWS S3 (ca-central-1). Watershed boundary overlay in red."
            )})
            
            r2020 <- terra::rast("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/2020_2023v3_COG_AV_JP_BIG.tif",
                                 win = ext4326)
            output$plot_landsat_2020 <- renderPlot({
              plot(r2020, main = "Landsat OLI — 2020–2023 mosaic (true colour)", mar = 2)
              plot(v, add = TRUE, border = "red", lwd = 2)
            }, height = 800, width = 800)
            output$text_plot_landsat_2020 <- renderUI({ caption(
              "<b>Landsat 8/9 OLI mosaic, 2020–2023</b> — cloud-free median composite of Landsat 8 and 9 ",
              "Operational Land Imager (OLI) surface reflectance imagery (Bands 4-3-2 = RGB true colour). ",
              "Spatial resolution: 30 m. Cross-compare with the 1985–1990 composite to identify deforestation, ",
              "wildfire scars, glacier retreat, lake changes, or land development over the ~35-year interval.<br>",
              "<b>Source:</b> Landsat 8/9 OLI Collection 2 Level-2 surface reflectance (USGS). Processed and ",
              "mosaicked by BC Ministry of Forests. Served as a COG from AWS S3 (ca-central-1)."
            )})
            
            r2023 <- terra::rast("/vsicurl/https://bcbasin.s3.ca-central-1.amazonaws.com/BC_2023v2_4326_v2_bigTiff_JPEG.tif",
                                 win = ext4326)
            output$plot_sentinel_2023 <- renderPlot({
              plot(r2023, main = "Sentinel-2 MSI — 2023 mosaic (true colour)", mar = 2)
              plot(v, add = TRUE, border = "red", lwd = 2)
            }, height = 800, width = 800)
            output$text_plot_sentinel_2023 <- renderUI({ caption(
              "<b>Sentinel-2 MSI mosaic, 2023</b> — cloud-free median composite of Sentinel-2 Level-2A ",
              "surface reflectance imagery (Bands B4-B3-B2 = RGB true colour). Spatial resolution: 10 m ",
              "(3× finer than Landsat), enabling detection of finer landscape features such as individual ",
              "cutblock units, riparian corridors, small water bodies, and built infrastructure.<br>",
              "<b>Download:</b> Use the 'Imagery — S2 2023' download button to retrieve the clipped GeoTIFF ",
              "for use in GIS software.<br>",
              "<b>Source:</b> Copernicus Sentinel-2 MSI (ESA). Level-2A atmospheric correction via sen2cor. ",
              "Mosaicked by BC Ministry of Forests. Served as a COG from AWS S3 (ca-central-1). ",
              "Contains modified Copernicus Sentinel data 2023."
            )})
            
          } # end Satellite Imagery

          # GROUNDWATER (module in app_12_groundwater.R) ─────────────────────────────────####

          if ("Groundwater" %in% modules) {
            showTab(inputId = "module_tabs", target = "Groundwater")
            incProgress(1, detail = "Groundwater")
            gw_ws$run(new_ws2)
          }

          # UPDATE LEAFLET MAP ───────────────────────────────────────────────────────────####
          
          incProgress(1, detail = "Update map")

          # Sub-basins (upstream named watersheds): on the map and in the downloads
          if ("Streamflow and Freshwater" %in% modules) {
            random_hex_color <- function() paste0("#",paste(sample(c(0:9,letters[1:6]),6,replace=TRUE),collapse=""))
            sub_basins <- my_named[my_named$Location %in% c("Upstream","Watershed of Interest","Overlaps drawn area"),] %>%
              mutate(weight=1+(as.numeric(area_km2)/max(area_km2)*3)) %>%
              arrange(-area_km2) %>% rowwise() %>% mutate(random_color=random_hex_color())
          }

          # Display copies, simplified once so a kept report redraws quickly
          if ("Forest Disturbance" %in% modules) {
            dra_map <- map_simplify(dra)
            wf_map  <- map_simplify(my_wf %>% filter(clipped_area_m2>0))
            cb_map  <- map_simplify(my_cb %>% filter(clipped_area_m2>0))
          }
          if ("Streamflow and Freshwater" %in% modules && nrow(sub_basins) > 0) {
            sub_map  <- map_simplify(sub_basins)
            wl_map   <- map_simplify(my_wl %>% filter(clipped_area_m2>0))
            lk_map   <- map_simplify(my_lk %>% filter(clipped_area_m2>0))
            gl_map   <- map_simplify(my_gl %>% filter(clipped_area_m2>0))
            gl85_map <- map_simplify(my_gl_1985 %>% filter(FEATURE_AREA_SQM>0))
            gl21_map <- map_simplify(my_gl_2021 %>% filter(FEATURE_AREA_SQM>0))
          }

          # Adds this report's layers to the main map (proxy from app.R). Adds only: app.R
          # clears the map, draws the outlines, layer control and legend, and calls this for
          # every report that is shown, so kept reports stay on the map together.
          add_layers <- function(map_proxy) {
            if ("Forest Disturbance" %in% modules) {
              map_proxy %>%
                addPolylines(data=dra_map, group="Roads", color="black", weight=1,
                             label=map_label(dra_map$transport_line_surface_code_desc)) %>%
                addPolygons(data=wf_map, group="Fire",
                            fillColor="red", color="red", weight=2, fillOpacity=0.8, label=map_label(if (nrow(wf_map)) paste0("Fire year: ",wf_map$fire_year))) %>%
                addPolygons(data=cb_map, group="Cutblock",
                            fillColor="darkgreen", color="darkgreen", weight=1, fillOpacity=0.8, label=map_label(if (nrow(cb_map)) paste0("Harvest year: ",cb_map$harvest_year)))
            }

            # a layer that can't be drawn must not stop the rest of the run
            if ("Water Allocations" %in% modules)
              tryCatch(wl_ws$add_to_map(map_proxy), error = function(e) message("Water allocation map layers failed: ", conditionMessage(e)))

            if ("Streamflow and Freshwater" %in% modules && nrow(sub_basins) > 0) {
              map_proxy %>%
                addPolygons(data=sub_map, group="Sub-basins",
                            label=map_label(sub_map$gnis_name), fillOpacity=0.1,
                            weight=sub_map$weight, color=sub_map$random_color) %>%
                addPolygons(data=wl_map, group="FWA Wetland",
                            fillColor="yellow",color="pink",weight=1,fillOpacity=0.3,label=map_label(wl_map$waterbody_type)) %>%
                addPolygons(data=lk_map, group="FWA Lake",
                            fillColor="steelblue",color="steelblue",weight=1,fillOpacity=1,label=map_label(lk_map$waterbody_type)) %>%
                addPolygons(data=gl_map, group="FWA Glacier",
                            fillColor="grey",color="grey",weight=1,fillOpacity=0.3,label=map_label(gl_map$waterbody_type)) %>%
                addPolygons(data=gl85_map, group="Glacier 1985",
                            fillColor="brown",color="brown",weight=1,fillOpacity=0.3) %>%
                addPolygons(data=gl21_map, group="Glacier 2021",
                            fillColor="blue",color="blue",weight=1,fillOpacity=0.3)
            }

            if ("Groundwater" %in% modules) gw_ws$add_to_map(map_proxy)
            invisible(map_proxy)
          }
          map_drawer <<- add_layers

          # MAP FOR REPORT 
          
          # ── Static ggplot map for PDF export (never rendered in UI) ──────────────────
          gg_map_static <- ggplot() +
            geom_sf(data = new_ws2 %>% st_transform(4326),
                    fill = NA, colour = "black", linewidth = 0.8)
          
          if ("Forest Disturbance" %in% modules) {
            if (nrow(my_wf) > 0 && any(my_wf$clipped_area_m2 > 0))
              gg_map_static <- gg_map_static +
                geom_sf(data = my_wf %>% filter(clipped_area_m2 > 0) %>% st_transform(4326),
                        fill = "red", colour = "red", alpha = 0.6)
            if (nrow(my_cb) > 0 && any(my_cb$clipped_area_m2 > 0))
              gg_map_static <- gg_map_static +
                geom_sf(data = my_cb %>% filter(clipped_area_m2 > 0) %>% st_transform(4326),
                        fill = "darkgreen", colour = "darkgreen", alpha = 0.6)
          }
          
          if ("Streamflow and Freshwater" %in% modules) {
            if (nrow(my_lk) > 0 && any(my_lk$clipped_area_m2 > 0))
              gg_map_static <- gg_map_static +
                geom_sf(data = my_lk %>% filter(clipped_area_m2 > 0) %>% st_transform(4326),
                        fill = "steelblue", colour = "steelblue")
            if (nrow(my_gl) > 0 && any(my_gl$clipped_area_m2 > 0))
              gg_map_static <- gg_map_static +
                geom_sf(data = my_gl %>% filter(clipped_area_m2 > 0) %>% st_transform(4326),
                        fill = "grey80", colour = "grey60")
          }
          
          if ("Water Allocations" %in% modules) gg_map_static <- wl_ws$add_to_static(gg_map_static)

          if ("Groundwater" %in% modules) gg_map_static <- gw_ws$add_to_static(gg_map_static)

          gg_map_static <- gg_map_static +
            annotation_scale(location = "bl") +
            annotation_north_arrow(location = "tr", style = north_arrow_minimal()) +
            theme_bw() +
            labs(title = paste0(new_ws2$gnis_name, " — ", round(new_ws2$area_km2, 1), " km²"),
                 subtitle = src_label,
                 x = "Longitude", y = "Latitude")
          
          # DOWNLOAD HANDLERS ────────────────────────────────────────────────────────────
          
          output$downloadWatershed  <- downloadHandler(
            filename = function() paste0(gsub(" ","-",new_ws2$gnis_name),"_",new_ws2$gnis_id,"_watershed.kml"),
            content  = function(file) st_write(new_ws2 %>% rename(Name=gnis_name,Description=area_km2) %>%
                                                 mutate(Description=paste0(round(Description,2)," km²")) %>%
                                                 select(Name,Description), file))
          output$downloadSubbasins  <- downloadHandler(
            filename = function() paste0(gsub(" ","-",new_ws2$gnis_name),"_",new_ws2$gnis_id,"_subbasins.kml"),
            content  = function(file) st_write(sub_basins %>% rename(Name=gnis_name,Description=area_km2) %>%
                                                 mutate(Description=paste0(round(Description,2)," km²")) %>%
                                                 select(Name,Description), file))
          output$downloadImagery1985 <- downloadHandler(
            filename = function() paste0(gsub(" ","-",new_ws2$gnis_name),"_",new_ws2$gnis_id,"_L5_1985.tif"),
            content  = function(file) terra::writeRaster(r1985, file))
          output$downloadImagery2020 <- downloadHandler(
            filename = function() paste0(gsub(" ","-",new_ws2$gnis_name),"_",new_ws2$gnis_id,"_L8_2020.tif"),
            content  = function(file) terra::writeRaster(r2020, file))
          output$downloadImagery2023 <- downloadHandler(
            filename = function() paste0(gsub(" ","-",new_ws2$gnis_name),"_",new_ws2$gnis_id,"_S2_2023.tif"),
            content  = function(file) terra::writeRaster(r2023, file))
          output$downloadFire <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_fire.gpkg"),
            content  = function(file) {
              dat <- my_wf %>% filter(clipped_area_m2 > 0)
              if (nrow(dat) > 0) st_write(dat %>% st_transform(4326), file, driver = "GPKG", delete_dsn = TRUE)
            })
          
          output$downloadCutblocks <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_cutblocks.gpkg"),
            content  = function(file) {
              dat <- my_cb %>% filter(clipped_area_m2 > 0)
              if (nrow(dat) > 0) st_write(dat %>% st_transform(4326), file, driver = "GPKG", delete_dsn = TRUE)
            })
          
          output$downloadRoads <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_roads.gpkg"),
            content  = function(file) {
              if (nrow(dra) > 0) st_write(dra %>% st_transform(4326), file, driver = "GPKG", delete_dsn = TRUE)
            })
          
          output$downloadLakes <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_lakes.gpkg"),
            content  = function(file) {
              dat <- my_lk %>% filter(clipped_area_m2 > 0)
              if (nrow(dat) > 0) st_write(dat %>% st_transform(4326), file, driver = "GPKG", delete_dsn = TRUE)
            })
          
          output$downloadWetlands <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_wetlands.gpkg"),
            content  = function(file) {
              dat <- my_wl %>% filter(clipped_area_m2 > 0)
              if (nrow(dat) > 0) st_write(dat %>% st_transform(4326), file, driver = "GPKG", delete_dsn = TRUE)
            })
          
          output$downloadGlaciers <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_glaciers.gpkg"),
            content  = function(file) {
              # Write FWA glaciers as default layer, add 1985/2021 as extra layers
              gl_fwa <- my_gl %>% filter(clipped_area_m2 > 0)
              if (nrow(gl_fwa) > 0) {
                st_write(gl_fwa %>% st_transform(4326), file,
                         layer = "glaciers_fwa", driver = "GPKG", delete_dsn = TRUE)
              }
              gl_85 <- my_gl_1985 %>% filter(FEATURE_AREA_SQM > 0)
              if (nrow(gl_85) > 0) {
                st_write(gl_85 %>% st_transform(4326) %>%
                           select(any_of(c("GLACIER_ID", "SOURCE_YEAR", "clipped_area_m2"))),
                         file, layer = "glaciers_1985", driver = "GPKG", append = TRUE)
              }
              gl_21 <- my_gl_2021 %>% filter(FEATURE_AREA_SQM > 0)
              if (nrow(gl_21) > 0) {
                st_write(gl_21 %>% st_transform(4326) %>%
                           select(any_of(c("GLACIER_ID", "SOURCE_YEAR", "clipped_area_m2"))),
                         file, layer = "glaciers_2021", driver = "GPKG", append = TRUE)
              }
            })
          
          output$downloadDEM <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_DEM_30m.tif"),
            content  = function(file) terra::writeRaster(dem, file, overwrite = TRUE))
          
          # ── Download ALL spatial data (.zip) ─────────────────────────────────
          output$downloadAllSpatial <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_all_spatial.zip"),
            content  = function(file) {
              withProgress(message = "Zipping...", max = 3, {
                
                tmpdir <- tempdir()
                outdir <- file.path(tmpdir, "spatial_export")
                if (dir.exists(outdir)) unlink(outdir, recursive = TRUE)
                dir.create(outdir)
                
                ws_prefix <- gsub(" ", "-", new_ws2$gnis_name)
                
                # Helper to write vector layers safely
                safe_write_vec <- function(dat, fname, filter_col = "clipped_area_m2") {
                  if (!is.null(dat) && nrow(dat) > 0) {
                    if (!is.null(filter_col) && filter_col %in% names(dat))
                      dat <- dat %>% filter(.data[[filter_col]] > 0)
                    if (nrow(dat) > 0)
                      st_write(dat %>% st_transform(4326),
                               file.path(outdir, fname), driver = "GPKG",
                               delete_dsn = TRUE, quiet = TRUE)
                  }
                }
                
                # ── Boundaries ──
                st_write(new_ws2 %>% rename(Name = gnis_name, Description = area_km2) %>%
                           mutate(Description = paste0(round(Description, 2), " km²")) %>%
                           select(Name, Description),
                         file.path(outdir, paste0(ws_prefix, "_watershed.kml")),
                         quiet = TRUE)
                
                if (exists("sub_basins") && nrow(sub_basins) > 0)
                  st_write(sub_basins %>% rename(Name = gnis_name, Description = area_km2) %>%
                             mutate(Description = paste0(round(Description, 2), " km²")) %>%
                             select(Name, Description),
                           file.path(outdir, paste0(ws_prefix, "_subbasins.kml")),
                           quiet = TRUE)
                
                # ── DEM ──
                if (exists("dem"))
                  terra::writeRaster(dem,
                                     file.path(outdir, paste0(ws_prefix, "_DEM_30m.tif")),
                                     overwrite = TRUE)
                
                # ── Disturbance (if Forest Disturbance module was run) ──
                if ("Forest Disturbance" %in% modules) {
                  if (exists("my_wf")) safe_write_vec(my_wf, paste0(ws_prefix, "_fire.gpkg"))
                  if (exists("my_cb")) safe_write_vec(my_cb, paste0(ws_prefix, "_cutblocks.gpkg"))
                  if (exists("dra") && nrow(dra) > 0)
                    st_write(dra %>% st_transform(4326),
                             file.path(outdir, paste0(ws_prefix, "_roads.gpkg")),
                             driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
                }
                
                # ── Water features (if Streamflow module was run) ──
                if ("Streamflow and Freshwater" %in% modules) {
                  if (exists("my_lk")) safe_write_vec(my_lk, paste0(ws_prefix, "_lakes.gpkg"))
                  if (exists("my_wl")) safe_write_vec(my_wl, paste0(ws_prefix, "_wetlands.gpkg"))
                  
                  # Glaciers — multi-layer gpkg
                  gl_path <- file.path(outdir, paste0(ws_prefix, "_glaciers.gpkg"))
                  gl_written <- FALSE
                  if (exists("my_gl") && nrow(my_gl %>% filter(clipped_area_m2 > 0)) > 0) {
                    st_write(my_gl %>% filter(clipped_area_m2 > 0) %>% st_transform(4326),
                             gl_path, layer = "glaciers_fwa", driver = "GPKG",
                             delete_dsn = TRUE, quiet = TRUE)
                    gl_written <- TRUE
                  }
                  if (exists("my_gl_1985") && nrow(my_gl_1985 %>% filter(FEATURE_AREA_SQM > 0)) > 0) {
                    st_write(my_gl_1985 %>% filter(FEATURE_AREA_SQM > 0) %>% st_transform(4326) %>%
                               select(any_of(c("GLACIER_ID", "SOURCE_YEAR", "clipped_area_m2"))),
                             gl_path, layer = "glaciers_1985", driver = "GPKG",
                             delete_dsn = !gl_written, append = gl_written, quiet = TRUE)
                    gl_written <- TRUE
                  }
                  if (exists("my_gl_2021") && nrow(my_gl_2021 %>% filter(FEATURE_AREA_SQM > 0)) > 0) {
                    st_write(my_gl_2021 %>% filter(FEATURE_AREA_SQM > 0) %>% st_transform(4326) %>%
                               select(any_of(c("GLACIER_ID", "SOURCE_YEAR", "clipped_area_m2"))),
                             gl_path, layer = "glaciers_2021", driver = "GPKG",
                             delete_dsn = !gl_written, append = gl_written, quiet = TRUE)
                  }
                }
                
                # ── Imagery (if Satellite Imagery module was run) ──
                if ("Satellite Imagery" %in% modules) {
                  if (exists("r1985")) terra::writeRaster(r1985,
                                                          file.path(outdir, paste0(ws_prefix, "_L5_1985.tif")), overwrite = TRUE)
                  if (exists("r2020")) terra::writeRaster(r2020,
                                                          file.path(outdir, paste0(ws_prefix, "_L8_2020.tif")), overwrite = TRUE)
                  if (exists("r2023")) terra::writeRaster(r2023,
                                                          file.path(outdir, paste0(ws_prefix, "_S2_2023.tif")), overwrite = TRUE)
                }
                
                # ── Zip it ──
                files_to_zip <- list.files(outdir, full.names = TRUE)
                zip(file, files = files_to_zip, flags = "-j")})
            })
          
          output$downloadPDF <- downloadHandler(
            filename = function() paste0(gsub(" ", "-", new_ws2$gnis_name), "_", new_ws2$gnis_id, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_report.pdf"),
            contentType = "application/pdf",       # ← add this
            content = function(file) {
              
              # Helper: return object only if module was run, otherwise NULL
              mod <- function(module_name, obj) {
                if (module_name %in% modules) obj else NULL
              }
              
              render_report(my_params = list(
                
                # ── Watershed summary ──────────────────────────────────────────────────
                watershed_name     = new_ws2$gnis_name,
                watershed_source   = src_label,
                watershed_area_km2 = round(new_ws2$area_km2, 1),
                run_modules        = modules,
                # new_leaflet        = new_leaflet,
                gg_map_static = gg_map_static,
                
                # ── Streamflow & Freshwater ────────────────────────────────────────────
                gg_discharge = if (!is_drawn) mod("Streamflow and Freshwater", gg_plot_discharge2()),
                gg_hyps      = mod("Streamflow and Freshwater", gg_hyps),
                gg_fwa       = mod("Streamflow and Freshwater", gg_my_fwa),
                table_named  = mod("Streamflow and Freshwater",
                                   my_named %>% st_drop_geometry() %>%
                                     mutate(area_km2 = round(area_km2, 1)) %>%
                                     rename(gnis_name = gnis_name, area_km2 = area_km2)),
                
                # ── Forest Disturbance ─────────────────────────────────────────────────
                gg_timeseries        = mod("Forest Disturbance", gg_timeseries),
                gg_timeseries_cumsum = mod("Forest Disturbance", gg_timeseries_cumsum),
                gg_eca               = mod("Forest Disturbance", gg_eca),
                gg_elevbins          = mod("Forest Disturbance", gg_elevbins),
                gg_dra               = mod("Forest Disturbance", gg_dra),
                
                # ── CEF Human Disturbance ─────────────────────────────────────────────
                bc_cef_2021_sum      = mod("CEF Human Disturbance - 2021", bc_cef_2021_sum),
                bc_cef_2021_sum_flag = mod("CEF Human Disturbance - 2021", bc_cef_2021_sum_flag),
                
                # ── Stream Profile ─────────────────────────────────────────────────────
                gg_profile = mod("Stream Profile", gg_profile),
                
                # ── Water Allocations ──────────────────────────────────────────────────
                wl_pages = mod("Water Allocations", wl_ws$report()),

                # ── Groundwater ────────────────────────────────────────────────────────
                gw_pages = mod("Groundwater", gw_ws$report()),
                
                # ── ClimateBC ──────────────────────────────────────────────────────────
                gg_mat      = mod("ClimateBC", gg_mat),
                gg_map_clim = mod("ClimateBC", gg_map_clim),
                gg_pas      = mod("ClimateBC", gg_pas),
                gg_cmd      = mod("ClimateBC", gg_cmd),
                
                # ── Snow Remote Sensing ────────────────────────────────────────────────
                p_snow_map  = mod("Snow Remote Sensing", p_snow_map),
                p_snow_elev = mod("Snow Remote Sensing", p_snow_elev),
                
                # ── Landslide Zonation ─────────────────────────────────────────────────
                gg_rlf_map  = mod("Landslide Zonation", gg_rlf_map),
                gg_rlf_mapz = mod("Landslide Zonation", gg_rlf_mapz),
                gg_rlf_slp  = mod("Landslide Zonation", gg_rlf_slp),
                gg_rlf_slpz = mod("Landslide Zonation", gg_rlf_slpz),
                gg_rlf_ls   = mod("Landslide Zonation", gg_rlf_ls),
                
                # ── Satellite Imagery ──────────────────────────────────────────────────
                r1985 = mod("Satellite Imagery", r1985),
                r2020 = mod("Satellite Imagery", r2020),
                r2023 = mod("Satellite Imagery", r2023)
              ), pdf_path = file)
            }
          )
          
          # FINISH ───────────────────────────────────────────────────────────────────────

          updateTabsetPanel(session, "module_tabs", selected = "Overview")
          if (!kept) shinyjs::show("keep")
          shinyjs::show("downloadAllSpatial")
          shinyjs::show("downloadPDF")

          info(list(name     = new_ws2$gnis_name,
                    area_km2 = new_ws2$area_km2,
                    outline  = st_geometry(new_ws2_4326)))

          # elapsed time, returned to app.R
          paste0(round(as.numeric(strsplit(toc(quiet = TRUE)$callback_msg," ")[[1]][1])/60, 1), " min elapsed")
        }) # end withProgress
    }) # end run

    list(run       = run,
         reset     = reset,
         keep      = reactive(input$keep),
         mark_kept = function() { kept <<- TRUE; withReactiveDomain(session, shinyjs::hide("keep")) },
         add_layers = function(proxy) if (!is.null(map_drawer)) withReactiveDomain(session, map_drawer(proxy)),
         info      = info)
  })
}
