# ── Water licensing tables ──────────────────────────────────────────────────
# Loads every public water licensing layer from the BC Data Catalogue into PostGIS as wl_*
# tables, for the water licence module (functions_app/app_15_water_licences.R).
# Same conventions as the gw_* tables: lowercase columns, EPSG:3005; geometry column "geom".
#
#   wl_licences          Water Rights Licences (surface PODs and groundwater wells, all statuses)
#   wl_approvals         Water Approval Points (short-term use, changes in and about a stream)
#   wl_applications      Water Rights Applications (pending)
#   wl_notations         Water Allocation Notations, points (fully recorded, possible shortage...)
#   wl_notation_streams  Streams with Water Allocation Notations (FWA segments, ~1M lines)
#   wl_notation_aquifers Aquifers with Water Allocation Notations
#   wl_reserves          Water Reserve polygons
#   wl_reservations      Water Reservations, points
#   wl_reserve_aquifers  Water Reserves, aquifers
#   wl_mgmt_points       Sensitive streams and protected rivers, points
#   wl_mgmt_lines        Water Resource Management Streams (~1M lines)
#   wl_works_lines       Licensed works, lines (ditches, pipes, penstocks)
#   wl_works_points      Licensed works, points
#   wl_districts         Water Management Districts
#   wl_precincts         Water Management Precincts
#   wl_og_permits        BC Energy Regulator short-term water use permits
#   wl_og_applications   BC Energy Regulator short-term water use applications
#   wl_prot_orders       Temporary protection orders (fish population / critical flow)
#   wl_meta              one row per table: source record, row count, time of the last load
#
# Safe to re-run. Each layer is downloaded into <table>_load and only swapped in (one
# transaction) when the download has the feature count the WFS reports, so a failed or
# partial download leaves the existing table as it was and the app never sees a missing table.
# Licensee mailing addresses are not kept.
#
# Run from the project folder (reads aw_* from .Renviron):  Rscript functions_sync/load_water_licences.R
# Just some layers:  Rscript functions_sync/load_water_licences.R wl_licences wl_approvals

library(DBI)
library(sf)
library(dplyr)
library(bcdata)

only <- commandArgs(trailingOnly = TRUE)     # table names; empty = all

# source: "bcdata" goes through R (views the WFS won't page with GDAL, and small layers);
#         "gdal" streams the WFS straight into Postgres in OBJECTID ranges (big line layers)
layers <- tibble::tribble(
  ~table,                 ~source,  ~record,
  "wl_licences",          "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_RIGHTS_LICENCES_SV",
  "wl_approvals",         "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_APPROVALS_SVW",
  "wl_applications",      "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_RIGHTS_APPLICTNS_SV",
  "wl_notations",         "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_NOTATION_SV",
  "wl_notation_aquifers", "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_NOTATION_AQUIFERS_SP",
  "wl_reserves",          "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_RESERVES_POLY",
  "wl_reservations",      "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_RESERVATION_SV",
  "wl_reserve_aquifers",  "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_RESERVES_AQUIFERS_SP",
  "wl_mgmt_points",       "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_RESOURCE_MGMT_POINT",
  "wl_works_points",      "bcdata", "WHSE_WATER_MANAGEMENT.WLS_WATER_LICENCED_WRK_LOC_SP",
  "wl_districts",         "bcdata", "WHSE_ADMIN_BOUNDARIES.LWADM_WATMGMT_DIST_AREA_SVW",
  "wl_precincts",         "bcdata", "WHSE_ADMIN_BOUNDARIES.LWADM_WATMGMT_PREC_AREA_SVW",
  "wl_og_permits",        "bcdata", "WHSE_MINERAL_TENURE.OG_WATER_SOURCE_PERMIT_SP",
  "wl_og_applications",   "bcdata", "WHSE_MINERAL_TENURE.OG_WATER_SOURCE_APPL_SP",
  "wl_prot_orders",       "bcdata", "WHSE_WATER_MANAGEMENT.WLS_TEMP_PROT_ORDER_SV",
  "wl_works_lines",       "gdal",   "WHSE_WATER_MANAGEMENT.WLS_WATER_LICENCED_WRK_LINE_SP",
  "wl_notation_streams",  "gdal",   "WHSE_WATER_MANAGEMENT.WLS_WATER_NOTATION_STREAMS_SP",
  "wl_mgmt_lines",        "gdal",   "WHSE_WATER_MANAGEMENT.WLS_WATER_RESOURCE_MGMT_LINE")
if (length(only)) layers <- layers %>% filter(table %in% only)

# Columns never kept: download ids, annotation blobs, licensee / applicant mailing addresses
DROP_COLS <- c("id", "ogc_fid", "gml_id", "objectid", "se_anno_cad_data",
               "address_line_1", "address_line_2", "address_line_3", "address_line_4", "country", "postal_code")

# Extra (non-spatial) indexes the app's queries use
EXTRA_IDX <- list(
  wl_licences         = c("licence_number", "pod_number", "licence_status"),
  wl_approvals        = "approval_status",
  wl_notation_streams = "blue_line_key",
  wl_og_permits       = "status")

CHUNK_FEATURES <- 100000   # gdal: fetch in OBJECTID ranges above this (deep paging times out)
MIN_COMPLETE   <- 0.98     # a download with under this share of the WFS count is not swapped in

con <- dbConnect(RPostgres::Postgres(),
                 dbname = Sys.getenv("aw_dbname"), host = Sys.getenv("aw_host"),
                 port = Sys.getenv("aw_port"), user = Sys.getenv("aw_user"),
                 password = Sys.getenv("aw_password"))
dsn <- sprintf("PG:dbname=%s host=%s port=%s user=%s password=%s",
               Sys.getenv("aw_dbname"), Sys.getenv("aw_host"), Sys.getenv("aw_port"),
               Sys.getenv("aw_user"), Sys.getenv("aw_password"))
q <- function(x) as.character(dbQuoteIdentifier(con, x))

# Feature count and OBJECTID range of a WFS layer (two tiny requests)
wfs_info <- function(record) {
  u <- paste0("https://openmaps.gov.bc.ca/geo/pub/wfs?service=WFS&version=2.0.0&request=GetFeature",
              "&typeNames=pub:", record, "&outputFormat=application/json&count=1&propertyName=OBJECTID&sortBy=OBJECTID")
  lo <- jsonlite::fromJSON(u)
  hi <- jsonlite::fromJSON(paste0(u, "+D"))
  list(n = lo$numberMatched, min_id = lo$features$properties$OBJECTID, max_id = hi$features$properties$OBJECTID)
}

load_bcdata <- function(record, stage) {
  x <- collect(bcdc_query_geodata(record)) %>% rename_with(tolower)
  n <- nrow(x)
  x <- x %>% select(-any_of(DROP_COLS)) %>% st_zm()
  x <- x[!st_is_empty(x), ]                      # ~10k licence and ~8k application rows have no location at source
  if (is.na(st_crs(x))) st_crs(x) <- 3005
  x <- st_transform(x, 3005)
  # one geometry type per table (polygon layers mix POLYGON and MULTIPOLYGON)
  types <- unique(as.character(st_geometry_type(x)))
  if (any(grepl("POLYGON", types)))    x <- st_cast(x, "MULTIPOLYGON")
  if (any(grepl("LINESTRING", types))) x <- st_cast(x, "MULTILINESTRING")
  st_geometry(x) <- "geom"
  st_write(x, con, stage, delete_layer = TRUE, quiet = TRUE)
  n
}

load_gdal <- function(record, stage, info) {
  n_chunks <- max(1, ceiling(info$n / CHUNK_FEATURES))
  step <- ceiling((info$max_id - info$min_id + 1) / n_chunks)
  for (k in seq_len(n_chunks)) {
    a <- info$min_id + (k - 1) * step
    b <- a + step
    if (n_chunks > 1) message("  chunk ", k, "/", n_chunks, ": OBJECTID ", a, " to ", b - 1)
    sf::gdal_utils("vectortranslate",
                   source      = "WFS:https://openmaps.gov.bc.ca/geo/pub/wfs",
                   destination = dsn,
                   options = c("-f", "PostgreSQL", "-nln", stage, "-append",
                               "-t_srs", "EPSG:3005", "-dim", "XY", "-nlt", "PROMOTE_TO_MULTI",
                               "-lco", "GEOMETRY_NAME=geom",
                               "-sql", sprintf('SELECT * FROM "pub:%s"%s ORDER BY OBJECTID', record,
                                               if (n_chunks > 1) sprintf(" WHERE OBJECTID >= %.0f AND OBJECTID < %.0f", a, b) else "")),
                   # COPY instead of row-by-row INSERT: about 10x faster to a remote database
                   config_options = c(OGR_WFS_PAGING_ALLOWED = "ON", OGR_WFS_PAGE_SIZE = "10000", PG_USE_COPY = "YES"),
                   quiet = TRUE)
  }
  for (col in DROP_COLS) dbExecute(con, sprintf("ALTER TABLE %s DROP COLUMN IF EXISTS %s", q(stage), q(col)))
  dbGetQuery(con, sprintf("SELECT count(*)::int AS n FROM %s", q(stage)))$n
}

dbExecute(con, "CREATE TABLE IF NOT EXISTS wl_meta (table_name text PRIMARY KEY, record text, n_rows integer, synced_at timestamptz)")

for (i in seq_len(nrow(layers))) {
  l <- layers[i, ]
  stage <- paste0(l$table, "_load")
  message(i, "/", nrow(layers), " ", l$table)
  tryCatch({
    info <- wfs_info(l$record)
    dbExecute(con, paste("DROP TABLE IF EXISTS", q(stage)))
    n_got <- if (l$source == "gdal") load_gdal(l$record, stage, info) else load_bcdata(l$record, stage)
    if (n_got < MIN_COMPLETE * info$n)
      stop("downloaded ", n_got, " of ", info$n, " features; existing table kept")

    # Swap in and index, all or nothing
    n_rows <- dbWithTransaction(con, {
      dbExecute(con, paste("DROP TABLE IF EXISTS", q(l$table)))
      dbExecute(con, sprintf("ALTER TABLE %s RENAME TO %s", q(stage), q(l$table)))
      dbExecute(con, sprintf("CREATE INDEX %s ON %s USING gist (geom)", q(paste0(l$table, "_geom_idx")), q(l$table)))
      for (col in EXTRA_IDX[[l$table]])
        dbExecute(con, sprintf("CREATE INDEX %s ON %s (%s)", q(paste0(l$table, "_", col, "_idx")), q(l$table), q(col)))
      n <- dbGetQuery(con, sprintf("SELECT count(*)::int AS n FROM %s", q(l$table)))$n
      dbExecute(con, "INSERT INTO wl_meta VALUES ($1, $2, $3, now())
                      ON CONFLICT (table_name) DO UPDATE SET record = $2, n_rows = $3, synced_at = now()",
                params = list(l$table, l$record, n))
      n
    })
    dbExecute(con, paste("ANALYZE", q(l$table)))
    message(l$table, ": ", n_rows, " rows (", info$n, " in the WFS", if (n_rows < info$n) paste0(", ", info$n - n_rows, " without a location"), ")")
  }, error = function(e) {
    message("FAILED ", l$table, ": ", conditionMessage(e))
    try(dbExecute(con, paste("DROP TABLE IF EXISTS", q(stage))), silent = TRUE)
  })
}

print(dbGetQuery(con, "SELECT table_name, n_rows, synced_at FROM wl_meta ORDER BY 1"))
dbDisconnect(con)
