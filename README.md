# watershedBC

**Watershed reports for anywhere in British Columbia, on demand.**

watershedBC is an open-source R Shiny app. Click any point on the map (or search a named stream), pick a watershed, and get a report: discharge estimates, land-cover, forest disturbance, roads, water licences, climate, snow, landslide susceptibility and satellite imagery, all summarised for that watershed and downloadable as a PDF.

> ⚠️ **watershedBC is a prototype.** Results are indicative only, have not been validated, and must not be used for regulatory, engineering or water-management decisions. Always go back to the source data.

- **App:** https://watershedbc.ca
- **Issues & feedback:** https://github.com/Wat-RS/watershedBC/issues
- **Contact:** Alex Bevington, alex.bevington@unbc.ca

---

## Contents

- [What the tool does](#what-the-tool-does)
- [Where the data comes from](#where-the-data-comes-from)
- [Live vs. pre-processed layers](#live-vs-pre-processed-layers)
- [Partners](#partners)
- [Contributing](#contributing)
- [Running the app locally](#running-the-app-locally)
- [Repository layout](#repository-layout)
- [License](#license)

---

## What the tool does

### 1. Pick a watershed

Choose a watershed source, then click the map or search by name:

| Source | What it is |
|---|---|
| **Freshwater Atlas Named Watersheds** | ~11,500 named drainage polygons from the BC Freshwater Atlas (FWA). Best starting point. |
| **Freshwater Atlas by Stream Order** | ~1.35 million FWA watershed units rolled up by stream order, so every stream segment has a polygon for its whole upstream area. |
| **Custom Basin at Point of Interest** | ~946,000 basins delineated every ~1 km along BC waterways from the Copernicus GLO-30 DEM (WhiteboxTools). For points not on a named stream or gauge. |
| **Water Survey of Canada Basins** | ~2,900 drainage basins above WSC hydrometric stations in BC and Yukon. Best for comparing against observed flow. |
| **Coastal Watersheds with Typing** | Detailed Coastal Watershed Basin Model (DCWBM) basins with hydrologic regime typing (rain, hybrid, snow, glacial) from 1991–2020 normals. BC Ministry of Forests. |
| **Coastal Important Fisheries Watersheds** | The DCWBM subset identified as Important Fisheries Watersheds (IFW). |

### 2. Choose report modules

| Module | What you get |
|---|---|
| **Streamflow and Freshwater** | Mean annual and daily discharge estimated by scaling a similar WSC gauge (random-forest matching; *not validated*); wetlands, lakes and glaciers from the FWA; glacier change 1985 → 2021; dams. |
| **Forest Disturbance** | Cutblocks and wildfire area by year, roads by type, and a *simplified* ECA (40-year linear recovery; **this is not a formal ECA**). |
| **CEF Human Disturbance – 2021** | Human disturbance footprint from the provincial Cumulative Effects Framework. |
| **Stream Profile** | Longitudinal profiles of the named streams in the watershed. |
| **Water Allocations** | Water rights licences and water approval points. |
| **Groundwater** | Mapped aquifers (area and % of watershed), GWELLS wells (density, depth, depth to water, yield), lithology by depth, pumping tests and aquifer parameters, and well capture zones. |
| **ClimateBC** | Mean annual precipitation, temperature and climatic moisture deficit (1991–2020) plus CMIP6 projections. |
| **Snow Remote Sensing** | Snow-cover timing from a multi-sensor (MODIS / VIIRS / Landsat) composite, 2001–2023. |
| **Landslide Zonation** | Landslide susceptibility from slope (GLO-30) and precipitation (ClimateBC). |
| **Satellite Imagery** | Cloud-free Landsat 1985–1990, Landsat 2020–2023 and Sentinel-2 2023 mosaics. |

### 3. Explore the map and download the report

The map has two drawing tools in the top-left corner:

- **Profile Tool**: draw a line to get an elevation profile (lidar where available).
- **Groundwater**: a well log cross-section, described below.

A **How to use** tab in the app walks through the interface, the report modules and both map tools with annotated screenshots.

The map also has reference layers you can switch on (lidar hillshades, BC streams/roads/place names, WSC and weather stations, and a Geohazards menu with the Canadian landslide database and NRCan InSAR ground deformation), a measure tool, and PDF export of the current view. Each report can be downloaded as a PDF.

### 4. Groundwater

Groundwater appears in two places: the **Groundwater** report module, which summarises a watershed, and the **Groundwater** map tool, which draws a cross-section along a line.

#### Groundwater report module

Tick **Groundwater** under report modules. The watershed is clipped against the GWELLS and aquifer tables in PostGIS, and the result appears in a **Groundwater** tab, on the map and in the PDF report.

| Output | What it shows |
|---|---|
| Key numbers | Number of wells, wells per km², share of the watershed over a mapped aquifer, capture zones and pumping tests. |
| Aquifers | Each mapped aquifer that overlaps the watershed: name, type (material, subtype), productivity, vulnerability, demand, area inside the watershed and % of watershed. Overlaps between aquifers are counted only once in the total coverage. |
| Wells | Statistics (n, min, median, mean, max) for well depth, depth to water (static water level), yield and depth to bedrock. There are also histograms and wells drilled per decade. |
| Lithology | Material by depth (clay, silt, sand, gravel, till, bedrock, …) from the well logs, classified from the driller's descriptions. |
| Pumping tests | Summary of tests in the watershed: transmissivity, hydraulic conductivity, storativity and specific capacity. |
| Capture zones | Well capture zones (wellhead protection areas) that overlap the watershed. |
| Map layers | GW Aquifers, GW Wells (coloured by unconsolidated / bedrock / unknown), GW Capture Zones and GW Pumping Tests. Each can be turned on or off in the layer control. Watersheds with more than 4,000 wells use clustered points. |

GWELLS records depths in feet and yields in US gpm. The app converts them to metres and L/s.

#### Groundwater map tool (well log cross-section)

1. Click **Groundwater** on the map. Every well in the GWELLS database (~130,000) appears on the map as a WebGL point layer, coloured by well type. The layer loads once per session (about 1–2 s) and is hidden again when you close the tool.
2. Click to add points along a line (up to 50 km), then click the last point again to finish. Esc cancels.
3. Wells within the **buffer** (default 50 m, up to 5 km; editable in the panel) are projected onto the line, keeping their offset from it. If there are more than 300 wells in the buffer, the 300 closest to the line are kept.
4. The cross-section shows:
   - the ground profile (MRDEM-30 DTM, with Copernicus GLO-30 as a fallback),
   - each well as a column of lithology coloured by material, with hollow bars for wells without a log,
   - screen intervals,
   - depth to bedrock,
   - static water level,
   - mapped aquifers along the line, labelled by aquifer ID,
   - well heads, in red where a pumping test exists.
5. Hover over a well to highlight it on the map. Click it to open the details panel: well record, lithology, screens and pumping tests. You can also download the cross-section wells as CSV.

Screen intervals are not in the database. They are fetched live from the GWELLS API for the wells shown, in batches with a cap, and cached for the session. Lines with no wells, and lines that are too long, show a message instead of a plot.

### 5. Seek-o-cat: search EcoCat reports

The **Seek-o-cat** tab searches the ~49,000 reports in the BC [Ecological Reports Catalogue (EcoCat)](https://a100.gov.bc.ca/pub/acat/public/welcome.do): fish and fish habitat inventories, environmental assessments, monitoring reports, well reports and more. It started as a stand-alone app (SeekoCat) and now lives in watershedBC.

| Feature | What it does |
|---|---|
| Keyword search | Searches title, short and long description, author, date and the names of attached files. A report must contain every word; use `"quotes"` for an exact phrase. Words match parts of words (`salmon` also finds `salmonid`). Results update as you type. |
| Author search | A separate box that searches the author field only. |
| Filters | Year range, include undated reports, location (all / on the map / no location). |
| Map | Every matching report with coordinates, as points that grow with zoom (or grouped into clusters). Click a point for its details and download links. |
| Table follows the map view | When ticked, panning or zooming the map filters the table to the reports in view. |
| Table | Newest first. Hovering a row highlights its point on the map (orange); the pin zooms the map to it. |
| Bulk download | Tick reports (they turn red on the map; ticks are kept while you search and pan), then download them as one zip: a folder per report, plus `overview.csv` and `files.csv`. Up to 100 reports and about 500 MB per zip. |
| Export | The current results, or all reports, as CSV (links become plain URLs). |

**Dates.** About 1,700 reports have no usable publication date on EcoCat (blank, or impossible years like 9999). Seek-o-cat estimates one, and marks it so it can't be mistaken for a real date. The first rule that gives a year wins:

| Rule | Shown as |
|---|---|
| Well construction / identification reports: construction date of the well in GWELLS | `~2004 (well construction date)` |
| Fish collection permit number in the title or description (e.g. `SU06-21378` → 2006) | `~2006 (est. from permit no.)` |
| Latest year in the title | `~1998 (est. from title)` |
| Latest year in the description (a lower limit) | `1998 or later (year in description)` |
| Year the first file was added to EcoCat | `n.d. (added to EcoCat in 2012)`, counted as undated |

Years later than the upload year are ignored. The estimates are in the `ecocat_date_estimates` table for review.

**Locations.** About 14,000 reports have no coordinates and are listed in the table only. 25 reports that EcoCat places more than 20 km outside BC are coordinate errors on EcoCat (e.g. Fraser River reports in the Pacific). They are kept off the map and marked ⚠ in the table; the CSV export still gives EcoCat's coordinates. Points just across the boundary (estuaries, coastline, border rivers) are normal and are kept.

Seek-o-cat is a search tool: always check the report itself on EcoCat.

---

## Where the data comes from

| Theme | Source |
|---|---|
| Watersheds, streams, lakes, wetlands, glaciers | [BC Freshwater Atlas](https://catalogue.data.gov.bc.ca/dataset/freshwater-atlas-named-watersheds) – BC Data Catalogue |
| Gauged basins and flow records | Water Survey of Canada – [HYDAT](https://www.canada.ca/en/environment-climate-change/services/water-overview/quantity/monitoring/survey/data-products-services/national-archive-hydat.html) and [hydrometric basin polygons](https://collaboration.cmc.ec.gc.ca/cmc/hydrometrics/www/HydrometricNetworkBasinPolygons/) |
| Coastal watersheds and typing (DCWBM, IFW) | BC Ministry of Forests |
| Cutblocks | [Harvested Areas of BC (Consolidated Cutblocks)](https://catalogue.data.gov.bc.ca/dataset/harvested-areas-of-bc-consolidated-cutblocks-) |
| Wildfire | [BC Wildfire Service fire perimeters – historical and current](https://catalogue.data.gov.bc.ca/dataset/fire-perimeters-historical) |
| Roads | Digital Road Atlas (DRA) – BC Data Catalogue |
| Human disturbance | [CEF Disturbance 2021](https://catalogue.data.gov.bc.ca/dataset/ce-disturbance-2021/) |
| Water licences and approvals | [Water Rights Licences](https://catalogue.data.gov.bc.ca/dataset/water-rights-licences-public), [Water Approval Points](https://catalogue.data.gov.bc.ca/dataset/water-approval-points) |
| Glacier change | BC glacier extents 1985 and 2021 – BC Data Catalogue |
| Climate | [ClimateBC](https://climatebc.ca/) v7.3 (Wang et al. 2016); CMIP6 13-GCM ensemble |
| Elevation | Copernicus GLO-30 DEM |
| Lidar | Lidar DTM hillshades by acquisition year, plus a province-wide mosaic <!-- TODO: confirm source (LidarBC?) --> |
| Snow | MODIS Terra/Aqua, VIIRS, Landsat composite |
| Imagery | USGS Landsat Collection 2 L2; ESA Copernicus Sentinel-2 L2A; Hansen Global Forest Change Landsat tiles |
| Landslide inventory | [Preliminary Canadian Landslide Database v15](https://zenodo.org/records/24750942) (Brideau et al. 2026), loaded into PostGIS by `functions_sync/load_landslides.R` |
| InSAR ground deformation | NRCan [Pilot national scale maps of active deformation processes in Canada](https://open.canada.ca/data/en/dataset/1da588c1-0dc6-45e4-9e63-9acf2fdc353a) (Samsonov), Sentinel-1 2017–2024 ascending LOS, WMS |
| Wells, lithology, pumping tests | [GWELLS – Ground Water Wells](https://catalogue.data.gov.bc.ca/dataset/ground-water-wells), [Ground Water Wells Aquifer Parameters / Pumping Tests](https://catalogue.data.gov.bc.ca/dataset/f88bf3aa-de63-4a81-8c6b-7db0c73dc65b) – BC Data Catalogue; screens from the [GWELLS API](https://apps.nrs.gov.bc.ca/gwells/) |
| Aquifers and capture zones | [Ground Water Aquifers](https://catalogue.data.gov.bc.ca/dataset/ground-water-aquifers) and well capture zones – BC Data Catalogue |
| Cross-section ground profile | NRCan [MRDEM-30](https://open.canada.ca/data/en/dataset/18752265-bda3-498c-a4ba-9dfe68cb98da) DTM (fallback: Copernicus GLO-30) |
| EcoCat reports (Seek-o-cat) | [Ecological Catalogue (formerly AquaCat)](https://catalogue.data.gov.bc.ca/dataset/7904d8e9-64b4-4acc-89f1-70a42bc1da6e) point layer – BC Data Catalogue; report pages and file links scraped from [EcoCat](https://a100.gov.bc.ca/pub/acat/public/welcome.do); well construction dates from the GWELLS API |

---

## Live vs. pre-processed layers

watershedBC pulls data from three kinds of place. This matters for keeping the data current, and for contributing (see [Contributing](#contributing)).

### 🟢 Live: fetched at request time from public services

These are always as current as the provider. **No database needed.**

| Layer | Service |
|---|---|
| Glacier extents 1985 and 2021 | BC Data Catalogue (`bcdata`) |
| FWA stream network (Stream Profile) | BC Data Catalogue (`bcdata`) |
| Water rights licences, water approval points | BC Data Catalogue (`bcdata`) |
| BC streams, roads and place names (map overlays) | DataBC WMS – `openmaps.gov.bc.ca` |
| BC basemap | `maps.gov.bc.ca` tiles |
| World imagery / topo basemaps | Esri tiles |
| Landsat 2000 / 2021 basemaps | Hansen Global Forest Change tiles |
| Lidar hillshades | WMTS – `geoserver.watershedbc.ca` |
| Well screen intervals (Groundwater map tool) | GWELLS API – `apps.nrs.gov.bc.ca/gwells/api/v2` |
| MRDEM-30 DTM (Groundwater cross-section) | NRCan COG – `canelevation-dem.s3.ca-central-1.amazonaws.com` |

### 🔵 Cloud-optimized rasters: public, read in place

Rasters are stored as Cloud-Optimized GeoTIFFs in a public S3 bucket (`bcbasin.s3.ca-central-1.amazonaws.com`) and read over HTTP with GDAL `/vsicurl/`. **No database needed**, but they are static snapshots.

GLO-30 DEM and slope · ClimateBC 1991–2020 normals · snow-cover timing · Landsat 1985–1990 and 2020–2023 mosaics · Sentinel-2 2023 mosaic

### 🟠 Pre-processed: PostGIS database

Large vector layers are loaded into a PostGIS database so they can be clipped to a watershed in seconds. They are refreshed periodically with the scripts in `functions_prep/`. **These need database access.**

| Table(s) | Contents | Refreshed by |
|---|---|---|
| `fwa_named`, `fwa_named_names` | FWA named watersheds and search list | `getData_FWA_named_list.R` |
| `fwa_rollup` | FWA watersheds rolled up by stream order | `getData_fwa_rollup.R`, `getData_fwa_rollup_merge.R` |
| `basinsv4` | Custom basins at ~1 km pour points | <!-- TODO --> |
| `wsc_stationloc`, `wsc_drainagebasin_clean_3005` | WSC stations and gauged basins | `getData_WSC_Basins.R` |
| `wsc_monthly_with_attri_dams_*`, `daily_wsc_clean_*`, `wsc_pp_fasstr_calc_daily_stats` | Flow records and attributes for the discharge model | <!-- TODO --> |
| `dcwbm_bsn_typed_1991_2020_100m`, `dcwbm_bsn_typed_ifw_1991_2020_100m` | Coastal typed watersheds and IFW | `getGBR_typedWS.R`, `getData_iFWA.R` |
| `fwa_lakes`, `fwa_wetlands`, `fwa_glaciers` | FWA waterbodies | `getData_BCGW.R` |
| `cutblocks`, `fire` | Consolidated cutblocks, wildfire perimeters | `getData_BCGW.R`, `fire_cb.R` |
| `dra` | Digital Road Atlas | `getData_DRA.R` |
| `bc_cef_2021` | CEF human disturbance | `getData_CEF.R` |
| `dams` | Dams | <!-- TODO --> |
| `gw_aquifer`, `gw_capture`, `gw_gwells`, `gw_lithology`, `gw_gwells_tests` | Aquifers, well capture zones, GWELLS wells, well lithology, pumping tests and aquifer parameters (screen intervals are read live from the GWELLS API) | `functions_sync/load_groundwater.R` (tests table + indexes) |
| `ecocat_reports`, `ecocat_scrape`, `ecocat_date_estimates` | EcoCat reports for the Seek-o-cat tab: catalogue + scraped report pages, estimated years for undated reports, search text, point geometry (see [Seek-o-cat data](#seek-o-cat-data)) | `functions_sync/load_ecocat.R` |
| `usage` | Anonymous app usage log (sessions, reports run) | the app itself |

### Seek-o-cat data

`functions_sync/load_ecocat.R` mines EcoCat and writes three tables:

| Table | Contents |
|---|---|
| `ecocat_scrape` | One row per report page scraped from EcoCat (title, author, date, descriptions, file links). This is the scraper's memory: later runs only fetch reports that are not in it. |
| `ecocat_date_estimates` | Estimated years for reports with no usable date, and the rule used. Its GWELLS lookups are reused on the next run. |
| `ecocat_reports` | The table the app reads: catalogue and scrape joined, cleaned dates, estimates, outside-BC check, lower-case `search_text`, `n_files`, and a point `geom` (EPSG:3005, GiST index) for spatial queries. |

Each run downloads the catalogue layer, scrapes the reports missing from `ecocat_scrape` (new ids, catalogue reports never scraped, and reports with a blank or impossible date, which EcoCat sometimes fixes), then walks up from the highest known report id until 1,500 ids in a row do not exist. That finds reports with no location, which are not in the catalogue layer. Each table is rewritten in one transaction, so the app never reads a half-written table.

```bash
Rscript functions_sync/load_ecocat.R              # incremental (~15–30 min); run monthly
Rscript functions_sync/load_ecocat.R noscrape     # rebuild ecocat_reports only
Rscript functions_sync/load_ecocat.R full         # re-scrape every report page (several hours)
Rscript functions_sync/load_ecocat.R from=63105   # look for new report ids after 63105
Rscript functions_sync/load_ecocat.R seed=PATH/scrape.rds estimates=PATH/date_estimates.csv
                                                  # first load from the old SeekoCat files
```

Run it from the project root. It uses the same `.Renviron` credentials as the app. The app reads `ecocat_reports` the first time someone opens the tab and keeps it in memory for 12 hours, shared by all sessions, so new data appears without a redeploy. Keyword search runs in PostgreSQL. A trigram index (`pg_trgm`) makes it faster but needs a database admin to run `CREATE EXTENSION pg_trgm;` once; without it a search scans the table (~0.3 s).

### Usage tracking for Seek-o-cat

Seek-o-cat events go into `usage_events` with the rest of the app's anonymous usage log, and the admin **Usage** tab has a *top searches* plot (searches that found nothing in red) and a *most opened reports* plot.

| Event | Target | Detail |
|---|---|---|
| `seekocat_open` | | reports loaded, seconds to load (near 0 from the shared cache) |
| `seekocat_search` | the keywords | author, `n` reports found (0 = no results), `n_view` in the map view, year range, location filter. Logged once the query has stayed the same for 2 s, not per keystroke |
| `seekocat_link` | report id | `kind` report page or file, `where` table or map popup, link text |
| `seekocat_pin` / `seekocat_point` | report id | table map pin / map point clicked (`ticked` for red points) |
| `export` | `seekocat_csv`, `seekocat_csv_all`, `seekocat_zip` | reports; for the zip also files, files left out, MB and seconds |
| `seekocat_error` | `load` | error message if `ecocat_reports` could not be read |
| `input` | `seeko-year_range`, `seeko-loc_filter`, `seeko-area_only`, … | filter changes (from `www/js/track.js`) |
| `map_view` | `seeko` | where people look on the Seek-o-cat map (rounded) |

Search box keystrokes, table row numbers and map row ids are not logged: the server events above record the same actions by report id.

---

## Partners

watershedBC began in the BC Government's GitHub organization ([bcgov/watershedBC](https://github.com/bcgov/watershedBC)) and is now developed by the [Watershed Remote Sensing Lab](https://watershedlab.ca) (Wat-RS) at the University of Northern British Columbia.

The project is built in collaboration with the Province of British Columbia. <!-- TODO: name the ministries/branches and the nature of the collaboration, e.g. BC Ministry of Forests (coastal watershed typing, DCWBM/IFW), Ministry of Water, Land and Resource Stewardship, GeoBC / LidarBC, BC Wildfire Service. --> Most of the underlying data is published openly by the Province through the [BC Data Catalogue](https://catalogue.data.gov.bc.ca/).

watershedBC is not an official Government of British Columbia product.

---

## Contributing

Contributions are welcome: bug reports, ideas, code, documentation and data.

### The problem: access to the database

The app connects to a private PostGIS database **when it starts**: it loads the watershed search list, WSC stations and discharge-model tables before the UI appears. That means a fresh clone **won't start without database credentials**, even if you only want to change a button colour. The database is tens of gigabytes of provincial-scale vector data, so it can't simply be shipped with the repo.

Until that's solved, here is how to help.

### Ways to contribute without database access

1. **Open an issue.** Bugs, confusing results, missing datasets, report wording, ideas. This is the most useful thing most people can do: https://github.com/Wat-RS/watershedBC/issues
2. **Work on anything that only uses live or COG data** (the 🟢 and 🔵 layers above). Prototype a new module or plot in a standalone R script for a single watershed polygon (e.g. one downloaded with `bcdata`), then open a PR or issue with the script. We'll wire it into the app.
3. **Front-end, map and report work.** CSS (`www/css/`), JavaScript (`www/js/`), map controls (`functions_app/app_5_leaflet.R`) and the PDF report template (`functions_report/report.Rmd`) can all be developed and reviewed from code. Describe how you tested it in the PR.
4. **Data preparation scripts.** Improvements to `functions_prep/` (new sources, faster processing, updated vintages) only need public data to develop.
5. **Documentation.** This README, the in-app help text (`functions_app/app_7_tooltips.R`), and method descriptions.

### Getting database access

If you're working on something that needs the full app (e.g. changing how a PostGIS layer is summarised), contact alex.bevington@unbc.ca. Read-only credentials can be provided to collaborators.

### Roadmap: making contribution easier

We'd like anyone to be able to run the app. Planned steps, and help is very welcome:

- [ ] **Demo mode:** if no database credentials are set, start the app with a small bundled sample (one region, e.g. a single FWA named watershed group) stored as a GeoPackage, instead of failing.
- [ ] **Sample database:** a Docker `postgis` image or `pg_dump` of a small region, with a one-line setup.
- [ ] **Documented schema:** columns, CRS and source for every table, generated from the prep scripts.
- [ ] **Reproducible build:** run `functions_prep/` end-to-end to rebuild the full database from public sources.
- [ ] **`renv` lockfile** for pinned R package versions.

### Pull requests

1. Fork the repo and create a branch from `main`.
2. Keep PRs focused: one feature or fix per PR.
3. Don't commit data files (`*.sqlite`, `*.gpkg`, `data/`), logs or credentials. `.Renviron` must never be committed.
4. Describe what you changed and how you tested it.

---

## Running the app locally

Requires R (developed on R 4.6) and the packages listed in `functions_app/app_1_libs.R`.

1. Clone the repo:
   ```bash
   git clone https://github.com/Wat-RS/watershedBC.git
   ```
2. Create a `.Renviron` file in the project root with database credentials (see [Getting database access](#getting-database-access)):
   ```
   aw_dbname=...
   aw_host=...
   aw_port=...
   aw_user=...
   aw_password=...
   ```
3. Open `watershedBC.Rproj` in RStudio and run `app.R`, or:
   ```r
   shiny::runApp()
   ```

---

## Repository layout

```
app.R                     Main Shiny app (UI + server)
functions_app/            App components
  app_1_libs.R            Packages
  app_2_db.R              Database connection pool + PostGIS clip helpers
  app_3_load_dat.R        Data loaded at startup (search list, WSC stations)
  app_4_discharge_*.R     Discharge estimation
  app_5_leaflet.R         Base map, layers, lidar control
  app_7_tooltips.R        Help text and disclaimer
  app_8_report.R          Report generation
  app_9_lidar_profile.R   Profile Tool (elevation profile along a line)
  app_12_groundwater.R    Groundwater report module + well log cross-section tool
  app_13_guide.R          "How to use" tab (annotated screenshots)
  app_16_seekocat.R       Seek-o-cat tab: EcoCat report search, map, table, bulk download
functions_guide/          make_guide_screenshots.R: rebuilds the guide screenshots (www/images/guide/) from the running app
functions_sync/           Database sync scripts (load_groundwater.R: pumping tests + gw_* indexes;
                          load_ecocat.R: mines EcoCat into the ecocat_* tables)
functions_report/         PDF report template (report.Rmd)
functions_prep/           Scripts that build the PostGIS tables from public data
functions_monitoring/     Usage statistics (Usage tab)
www/                      CSS, JavaScript and images
```

---

## License

Code is released under the [Apache License 2.0](LICENSE). Data remain under their original licenses, mostly the [Open Government Licence – British Columbia](https://www2.gov.bc.ca/gov/content/data/open-data/open-government-licence-bc) and the [Open Government Licence – Canada](https://open.canada.ca/en/open-government-licence-canada).
