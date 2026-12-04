# ── Groundwater tables ──────────────────────────────────────────────────────
# Loads the pumping test / aquifer parameter points (gw_gwells_tests) from the BC Data
# Catalogue and creates the indexes the groundwater module (functions_app/app_12_groundwater.R)
# relies on. The other gw_* tables were loaded the same way (bcdata, lowercase columns,
# EPSG:3005, geometry column "geometry"):
#   gw_aquifer      ground-water-aquifers
#   gw_capture      ground-water-well-capture-zones
#   gw_gwells       groundwater-wells
#   gw_lithology    lithology-of-ground-water-wells
#   gw_gwells_tests groundwater-wells-pumping-tests-and-aquifer-parameters
# Safe to re-run: the tests table is replaced and indexes use IF NOT EXISTS.
# GWELLS units: depths and water levels in feet, yield in US gallons per minute.

library(DBI)
library(sf)
library(dplyr)

con <- dbConnect(RPostgres::Postgres(),
                 dbname = Sys.getenv("aw_dbname"), host = Sys.getenv("aw_host"),
                 port = Sys.getenv("aw_port"), user = Sys.getenv("aw_user"),
                 password = Sys.getenv("aw_password"))

# Pumping tests and aquifer parameters (permanent id of
# "groundwater-wells-pumping-tests-and-aquifer-parameters")
tests <- bcdata::bcdc_query_geodata("f88bf3aa-de63-4a81-8c6b-7db0c73dc65b") %>% bcdata::collect()
names(tests) <- tolower(names(tests))
tests <- tests %>% st_transform(3005) %>% st_set_geometry("geometry")
st_write(tests, con, "gw_gwells_tests", delete_layer = TRUE, quiet = TRUE)
message("gw_gwells_tests: ", nrow(tests), " rows")

# Indexes
idx <- c(
  "CREATE INDEX IF NOT EXISTS gw_aquifer_geometry_idx      ON gw_aquifer      USING gist (geometry)",
  "CREATE INDEX IF NOT EXISTS gw_capture_geometry_idx      ON gw_capture      USING gist (geometry)",
  "CREATE INDEX IF NOT EXISTS gw_gwells_geometry_idx       ON gw_gwells       USING gist (geometry)",
  "CREATE INDEX IF NOT EXISTS gw_lithology_geometry_idx    ON gw_lithology    USING gist (geometry)",
  "CREATE INDEX IF NOT EXISTS gw_gwells_tests_geometry_idx ON gw_gwells_tests USING gist (geometry)",
  "CREATE INDEX IF NOT EXISTS gw_aquifer_aquifer_id_idx    ON gw_aquifer      (aquifer_id)",
  "CREATE INDEX IF NOT EXISTS gw_gwells_tag_idx            ON gw_gwells       (well_tag_number)",
  "CREATE INDEX IF NOT EXISTS gw_gwells_aquifer_id_idx     ON gw_gwells       (aquifer_id)",
  "CREATE INDEX IF NOT EXISTS gw_lithology_tag_idx         ON gw_lithology    (well_tag_number)",
  "CREATE INDEX IF NOT EXISTS gw_gwells_tests_tag_idx      ON gw_gwells_tests (well_tag_number)"
)
for (s in idx) dbExecute(con, s)
for (t in c("gw_aquifer", "gw_capture", "gw_gwells", "gw_lithology", "gw_gwells_tests"))
  dbExecute(con, paste("ANALYZE", t))

print(dbGetQuery(con, "SELECT tablename, indexname FROM pg_indexes WHERE tablename LIKE 'gw\\_%' ORDER BY 1, 2"))
dbDisconnect(con)
