rm(list = ls())

library(DBI)
library(sf)
library(dplyr)
library(bcdata)

mode <- "update" # add rows not in the table yet
# mode <- "check" # update, plus remove rows no longer in the source (exact replica)
# mode <- "rebuild" # drop each table and load it fresh
# mode <- "delete" # drop each table and stop

layers <- readr::read_csv("functions_sync/sync_layers.csv", show_col_types = FALSE)
# layers <- layers %>% filter(table %in% c("bcgw_fwa_glaciers"))   # run just some layers

con <- dbConnect(RPostgres::Postgres(),
                 dbname = Sys.getenv("aw_dbname"),
                 host = Sys.getenv("aw_host"),
                 port = Sys.getenv("aw_port"),
                 user = Sys.getenv("aw_user"),
                 password = Sys.getenv("aw_password"))

dsn <- sprintf("PG:dbname=%s host=%s port=%s user=%s password=%s",
               Sys.getenv("aw_dbname"),
               Sys.getenv("aw_host"),
               Sys.getenv("aw_port"),
               Sys.getenv("aw_user"),
               Sys.getenv("aw_password"))

q <- function(x) as.character(dbQuoteIdentifier(con, x))

split_cols <- function(s) if (is.na(s)) character() else tolower(trimws(strsplit(s, ";")[[1]]))

# Feature count and OBJECTID range of a WFS layer (two tiny requests)
CHUNK_FEATURES <- 100000   # chunk when a layer has more features than this
wfs_info <- function(record) {
  u <- paste0("https://openmaps.gov.bc.ca/geo/pub/wfs?service=WFS&version=2.0.0&request=GetFeature",
              "&typeNames=pub:", record, "&outputFormat=application/json&count=1&propertyName=OBJECTID&sortBy=OBJECTID")
  lo <- jsonlite::fromJSON(u)
  hi <- jsonlite::fromJSON(paste0(u, "+D"))
  list(n = lo$numberMatched, min_id = lo$features$properties$OBJECTID, max_id = hi$features$properties$OBJECTID)
}


for(i in 1:nrow(layers)){ #l <- layers[1,]
  
  l <- layers[i,]
  
  message(i, " ", l$table, " (", mode, ")")
  
  stage <- paste0(l$table, "_stage")
  
  tryCatch({
    
    # 0a. type from the CSV
    # STATIC / FIXED: load once, then leave alone (rebuild and delete still apply)
    # REPLACE: drop and reload every run, so the table is exactly the current source
    # UPDATE: follows mode
    type <- toupper(l$type)
    if (type %in% c("STATIC", "FIXED") && mode %in% c("update", "check") && dbExistsTable(con, l$table)) {
      message(l$table, ": ", type, ", already loaded, skipped")
      next
    }
    if (type == "REPLACE" && mode != "delete") {
      dbExecute(con, paste0("DROP TABLE IF EXISTS ", q(l$table)))
    }
    
    # 0. rebuild / delete: drop the table first
    if (mode %in% c("rebuild", "delete")) {
      dbExecute(con, paste0("DROP TABLE IF EXISTS ", q(l$table)))
      dbExecute(con, paste0("DROP TABLE IF EXISTS ", q(stage)))
      message(l$table, ": dropped")
    }
    if (mode == "delete") next
    
    # 0b. update: skip the download if the source and the table have the same feature count
    if (mode == "update" && l$source %in% c("gdal", "bcdata") && dbExistsTable(con, l$table)) {
      n_wfs <- wfs_info(l$record)$n
      n_tbl <- dbGetQuery(con, paste0("SELECT count(*)::int AS n FROM ", q(l$table)))$n
      message(l$table, ": BCGW count ", n_wfs, ", PostgreSQL count ", n_tbl)
      if (n_wfs == n_tbl) {
        message(l$table, ": counts match, skipped")
        next
      }
      if (n_tbl == 2 * n_wfs) {
        # exactly doubled: every feature is in twice with different hashes (download method changed).
        # Match the two copies on geometry + values (ignoring column order and polygon vs multipolygon)
        # and keep the newer copy, whose hash matches the current download method
        message(l$table, ": exactly doubled, removing the older copy of each feature")
        dbExecute(con, sprintf(
          "DELETE FROM %1$s WHERE ctid IN (
             SELECT ctid FROM (
               SELECT ctid, row_number() OVER (
                        PARTITION BY md5(ST_AsBinary(ST_Multi(geom)) ||
                                         convert_to((to_jsonb(t) - 'row_hash' - 'geom')::text, 'UTF8'))
                        ORDER BY ctid DESC) AS rn
               FROM %1$s t) x
             WHERE rn > 1)", q(l$table)))
        n_tbl <- dbGetQuery(con, paste0("SELECT count(*)::int AS n FROM ", q(l$table)))$n
        message(l$table, ": PostgreSQL count now ", n_tbl)
        if (n_tbl == n_wfs) {
          message(l$table, ": intact, counts match, skipped")
          next
        }
      }
      if (n_tbl > n_wfs) {
        # more rows than the source: duplicated (or features removed at source), so rebuild it
        message(l$table, ": PostgreSQL has ", n_tbl - n_wfs, " more rows than BCGW, rebuilding")
        dbExecute(con, paste0("DROP TABLE IF EXISTS ", q(l$table)))
      } else {
        message(l$table, ": counts differ by ", n_wfs - n_tbl, ", updating")
      }
    }
    
    # 1. Load the layer into a staging table (replaced each run)
    if (l$source == "gdal") {
      # gdal: stream the WFS straight into Postgres, nothing held in R
      # Big layers (> CHUNK_FEATURES) are fetched in OBJECTID ranges: deep paging by position
      # times out on the server (FWA watersheds died at ~600k), a range query doesn't
      info <- wfs_info(l$record)
      dbExecute(con, paste0("DROP TABLE IF EXISTS ", q(stage)))
      n_chunks <- max(1, ceiling(info$n / CHUNK_FEATURES))
      step <- ceiling((info$max_id - info$min_id + 1) / n_chunks)
      message(l$table, ": ", info$n, " features in WFS, ", n_chunks, " chunk(s)")
      
      for (k in seq_len(n_chunks)) {
        a <- info$min_id + (k - 1) * step
        b <- a + step
        if (n_chunks > 1) message("  chunk ", k, "/", n_chunks, ": OBJECTID ", a, " to ", b - 1)
        sf::gdal_utils("vectortranslate",
                       source      = "WFS:https://openmaps.gov.bc.ca/geo/pub/wfs",
                       destination = dsn,
                       options = c("-f", "PostgreSQL",
                                   "-nln", stage,
                                   "-append",
                                   "-t_srs", "EPSG:3005",
                                   "-dim", "XY",
                                   "-nlt", "PROMOTE_TO_MULTI",
                                   "-lco", "GEOMETRY_NAME=geom",
                                   # ORDER BY: some layers (VRI, views) refuse to page without a sort
                                   "-sql", sprintf('SELECT * FROM "pub:%s"%s ORDER BY OBJECTID', l$record,
                                                   if (n_chunks > 1) sprintf(" WHERE OBJECTID >= %.0f AND OBJECTID < %.0f", a, b) else "")),
                       config_options = c(OGR_WFS_PAGING_ALLOWED = "ON", OGR_WFS_PAGE_SIZE = "10000"),
                       quiet = n_chunks > 1)
      }
    } else {
      # bcdata (layers the WFS won't page, e.g. dams, water rights) or a local file, through R
      x <- if (l$source == "bcdata") collect(bcdc_query_geodata(l$record)) else st_read(l$record, quiet = TRUE)
      x <- x %>% st_transform(3005) %>% st_zm() %>% rename_with(tolower)
      st_geometry(x) <- "geom"
      st_write(x, con, stage, delete_layer = TRUE, quiet = TRUE)
    }
    
    # 2. Drop ID columns that change on every download (plus the CSV's ignore_cols), so they don't affect the hash
    for (col in unique(c("id", "ogc_fid", "gml_id", "objectid", "se_anno_cad_data", split_cols(l$ignore_cols))))
      dbExecute(con, sprintf("ALTER TABLE %s DROP COLUMN IF EXISTS %s", q(stage), q(col)))
    
    # 3. Fingerprint every row once, in the stage
    dbExecute(con, sprintf("ALTER TABLE %s ADD COLUMN row_hash text", q(stage)))
    dbExecute(con, sprintf("UPDATE %s s SET row_hash = md5(s::text)", q(stage)))
    n_src <- dbGetQuery(con, sprintf("SELECT count(*)::int AS n FROM %s", q(stage)))$n
    
    # 4. First run: create an empty target with a unique hash column
    if (!dbExistsTable(con, l$table)) {
      dbExecute(con, sprintf("CREATE TABLE %s AS SELECT * FROM %s WHERE false", q(l$table), q(stage)))
      dbExecute(con, sprintf("CREATE UNIQUE INDEX ON %s (row_hash)", q(l$table)))
      dbExecute(con, sprintf("CREATE INDEX ON %s USING gist (geom)", q(l$table)))
    }
    
    # 5. Insert only rows whose hash isn't in the target yet (columns matched by name)
    cols <- paste(sapply(dbListFields(con, stage), q), collapse = ", ")
    n_new <- dbExecute(con, sprintf("INSERT INTO %s (%s) SELECT %s FROM %s ON CONFLICT (row_hash) DO NOTHING",
                                    q(l$table), cols, cols, q(stage)))
    
    # 6. check: remove rows no longer in the source, unless the download looks broken
    n_old <- 0
    if (mode == "check") {
      n_tgt <- dbGetQuery(con, sprintf("SELECT count(*)::int AS n FROM %s", q(l$table)))$n
      if (n_src < 0.5 * n_tgt) {
        warning(l$table, ": source has under half the table's rows, nothing removed")
      } else {
        n_old <- dbExecute(con, sprintf("DELETE FROM %s t WHERE NOT EXISTS (SELECT 1 FROM %s s WHERE s.row_hash = t.row_hash)",
                                        q(l$table), q(stage)))
      }
    }
    
    dbExecute(con, sprintf("DROP TABLE %s", q(stage)))
    
    message(l$table, ": ", n_src, " in source, ", n_new, " added, ", n_old, " removed")
    
  }, error = function(e) message("FAILED ", l$table, ": ", conditionMessage(e)))
  
}

dbDisconnect(con)