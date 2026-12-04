# ── Canadian landslide database tables ──────────────────────────────────────
# Loads the Preliminary Canadian Landslide Database (Brideau et al., Zenodo) into PostGIS for
# the Geohazards menu on the map (functions_app/app_18_geohazards.R):
#
#   landslides                       one row per landslide (LS_ID), point geometry
#   landslides_additional_processes  the "additional processes" points (gullying, thermokarst...)
#   landslides_meta                  one row per table: version, Zenodo record, rows, load time
#
# Same conventions as the other tables: lowercase column names, EPSG:3005, geometry column "geom".
# Each table is written to <table>_load and swapped in inside one transaction, so the app never
# sees a missing or half-written table. Safe to re-run.
#
#   Rscript functions_sync/load_landslides.R                    # version below, from Zenodo
#   Rscript functions_sync/load_landslides.R record=24750942 version=15 month=December2026
#
# For a new release: update LS_RECORD / LS_VERSION / LS_MONTH (or pass them), re-run, then
# restart the app (it reads the table once at startup).

suppressPackageStartupMessages({
  library(DBI)
  library(sf)
})

args <- commandArgs(trailingOnly = TRUE)
arg  <- function(k, default) {
  v <- sub(paste0("^", k, "="), "", grep(paste0("^", k, "="), args, value = TRUE))
  if (length(v)) v[1] else default
}
LS_RECORD  <- arg("record",  "24750942")
LS_VERSION <- arg("version", "15")
LS_MONTH   <- arg("month",   "December2026")

dir <- "data/landslides"
dir.create(dir, showWarnings = FALSE, recursive = TRUE)

# File names on Zenodo are not consistent between releases (v15's main csv has a space before
# ".csv"), so they are matched from the record's file list
files <- jsonlite::fromJSON(paste0("https://zenodo.org/api/records/", LS_RECORD))$files
get_csv <- function(pattern, local) {
  f <- files[grepl(pattern, files$key) & grepl("\\.csv\\s*$", files$key), ]
  if (nrow(f) != 1) stop("expected one file matching ", pattern, " in Zenodo record ", LS_RECORD)
  path <- file.path(dir, local)
  if (!file.exists(path) || file.size(path) != f$size)
    curl::curl_download(f$links$self, path)
  path
}
csv_main <- get_csv("landslide_database_[A-Za-z]+[0-9]{4}_version",
                    sprintf("Canadian_landslide_database_%s_version%s.csv", LS_MONTH, LS_VERSION))
csv_add  <- get_csv("additional_processes",
                    sprintf("Canadian_landslide_database_%s_version%s_additional_processes.csv", LS_MONTH, LS_VERSION))

read_ls <- function(path) {
  d <- read.csv(path, fileEncoding = "UTF-8-BOM", check.names = FALSE, stringsAsFactors = FALSE,
                na.strings = c("", "NA"))
  d <- d[, nzchar(names(d)) & !grepl("^V[0-9]+$|^\\.\\.\\.", names(d)), drop = FALSE]   # trailing empty columns
  names(d) <- gsub("[^a-z0-9]+", "_", tolower(names(d)))                    # Discharge_estimate_m3/s -> discharge_estimate_m3_s
  names(d) <- sub("_$", "", names(d))
  d <- d[!is.na(d$longitude) & !is.na(d$latitude), ]
  dup <- duplicated(d)                                                       # v15 repeats LS07578 verbatim
  if (any(dup)) message(basename(path), ": dropped ", sum(dup), " exact duplicate row(s): ", paste(d[dup, 1], collapse = ", "))
  d <- d[!dup, ]
  d$type[is.na(d$type)] <- "Unknown"
  for (n in c("volume_m3", "discharge_estimate_m3_s", "deposit_area_m2"))
    if (n %in% names(d)) d[[n]] <- suppressWarnings(as.numeric(d[[n]]))
  d$modified_in_version <- suppressWarnings(as.integer(d$modified_in_version))
  st_as_sf(d, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
    st_transform(3005) |> st_set_geometry("geom")
}
ls  <- read_ls(csv_main)
add <- read_ls(csv_add)
message("landslides: ", nrow(ls), " rows, ", length(unique(ls$type)), " types")

con <- dbConnect(RPostgres::Postgres(),
                 dbname = Sys.getenv("aw_dbname"), host = Sys.getenv("aw_host"),
                 port = Sys.getenv("aw_port"), user = Sys.getenv("aw_user"),
                 password = Sys.getenv("aw_password"))
on.exit(dbDisconnect(con))

swap_in <- function(x, tbl) {
  tmp <- paste0(tbl, "_load")
  st_write(x, con, tmp, delete_layer = TRUE, quiet = TRUE)
  n <- dbGetQuery(con, paste("SELECT count(*)::int AS n FROM", tmp))$n
  if (n != nrow(x)) stop(tmp, ": wrote ", n, " of ", nrow(x), " rows")
  dbWithTransaction(con, {
    dbExecute(con, paste("DROP TABLE IF EXISTS", tbl))
    dbExecute(con, paste("ALTER TABLE", tmp, "RENAME TO", tbl))
    dbExecute(con, sprintf("ALTER INDEX IF EXISTS %s_geom_geom_idx RENAME TO %s_geom_idx", tmp, tbl))
    dbExecute(con, sprintf("CREATE INDEX IF NOT EXISTS %s_geom_idx ON %s USING gist (geom)", tbl, tbl))
    dbExecute(con, sprintf("COMMENT ON TABLE %s IS %s", tbl, dbQuoteLiteral(con, sprintf(
      "Preliminary Canadian Landslide Database v%s (%s), https://zenodo.org/records/%s", LS_VERSION, LS_MONTH, LS_RECORD))))
  })
  dbExecute(con, paste("ANALYZE", tbl))
  message(tbl, ": ", n, " rows")
}
swap_in(ls, "landslides")
if (anyDuplicated(ls$ls_id)) {
  warning("ls_id not unique: ", paste(unique(ls$ls_id[duplicated(ls$ls_id)]), collapse = ", "))
  dbExecute(con, "CREATE INDEX IF NOT EXISTS landslides_ls_id_idx ON landslides (ls_id)")
} else dbExecute(con, "ALTER TABLE landslides ADD PRIMARY KEY (ls_id)")
dbExecute(con, "CREATE INDEX IF NOT EXISTS landslides_type_idx ON landslides (type)")
swap_in(add, "landslides_additional_processes")

meta <- data.frame(
  table_name = c("landslides", "landslides_additional_processes"),
  version = as.integer(LS_VERSION), release = LS_MONTH,
  source = paste0("https://zenodo.org/records/", LS_RECORD),
  n_rows = c(nrow(ls), nrow(add)), loaded_at = Sys.time())
dbWriteTable(con, "landslides_meta", meta, overwrite = TRUE)
print(meta)
