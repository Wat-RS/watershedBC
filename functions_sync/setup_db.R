# setup_db.R -- create the watershedBC PostGIS database, roles and app tables (idempotent)
library(DBI)

env <- function(x, default = NULL) {
  v <- Sys.getenv(x)
  if (nzchar(v)) v else if (!is.null(default)) default else stop("set ", x)
}

db   <- env("aw_dbname")
host <- env("aw_host")
port <- env("aw_port", "5432")
user <- env("aw_user")
pw   <- env("aw_password")
admin    <- Sys.getenv("PG_ADMIN_USER", "postgres")
admin_pw <- Sys.getenv("PG_ADMIN_PASSWORD")

connect_admin <- function(dbname) dbConnect(RPostgres::Postgres(), dbname = dbname, host = host,
                                            port = port, user = admin, password = admin_pw)

con <- connect_admin("postgres")

dbGetQuery(con, "SELECT datname FROM pg_database")

qi <- function(con, x) as.character(dbQuoteIdentifier(con, x))
ql <- function(con, x) as.character(dbQuoteLiteral(con, x))
has <- function(con, sql, x) nrow(dbGetQuery(con, sql, params = list(x))) > 0

message("== Role and database")

if (!has(con, "SELECT 1 FROM pg_roles WHERE rolname = $1", user))
  dbExecute(con, paste("CREATE ROLE", qi(con, user), "LOGIN PASSWORD", ql(con, pw)))
if (!has(con, "SELECT 1 FROM pg_database WHERE datname = $1", db))
  dbExecute(con, paste("CREATE DATABASE", qi(con, db), "OWNER", qi(con, user)))

dbGetQuery(con, "SELECT datname FROM pg_database")

dbDisconnect(con)

message("== PostGIS and app tables")

con <- connect_admin(db)
dbExecute(con, "CREATE EXTENSION IF NOT EXISTS postgis")

# Anonymous usage log written by the app (app.R)
dbExecute(con, "CREATE TABLE IF NOT EXISTS usage (
  date_time text, session_token text, gnis_name text, gnis_id text,
  processing_time text, action text, area_km2 double precision, basin_source text)")
dbExecute(con, "CREATE INDEX IF NOT EXISTS usage_session_idx ON usage (session_token)")
dbExecute(con, paste("ALTER TABLE usage OWNER TO", qi(con, user)))

# Detailed usage events (www/js/track.js, functions_monitoring/usage_events.R)
dbExecute(con, "CREATE TABLE IF NOT EXISTS usage_events (
  id bigserial PRIMARY KEY, ts timestamptz NOT NULL, session_token text NOT NULL,
  event text NOT NULL, target text, detail jsonb)")
dbExecute(con, "CREATE INDEX IF NOT EXISTS usage_events_event_ts_idx ON usage_events (event, ts)")
dbExecute(con, "CREATE INDEX IF NOT EXISTS usage_events_session_idx ON usage_events (session_token)")
dbExecute(con, paste("ALTER TABLE usage_events OWNER TO", qi(con, user)))

ro <- Sys.getenv("RO_USER")

if (nzchar(ro)) {
  message("== Read-only role ", ro)
  ro_pw <- env("RO_PASSWORD")
  if (!has(con, "SELECT 1 FROM pg_roles WHERE rolname = $1", ro))
    dbExecute(con, paste("CREATE ROLE", qi(con, ro), "LOGIN PASSWORD", ql(con, ro_pw)))
  for (s in c(
    paste("GRANT CONNECT ON DATABASE", qi(con, db), "TO", qi(con, ro)),
    paste("GRANT USAGE ON SCHEMA public TO", qi(con, ro)),
    paste("GRANT SELECT ON ALL TABLES IN SCHEMA public TO", qi(con, ro)),
    # tables the sync script creates later are readable too
    paste("ALTER DEFAULT PRIVILEGES FOR ROLE", qi(con, user), "IN SCHEMA public GRANT SELECT ON TABLES TO", qi(con, ro)),
    # the app logs usage on every session, so a read-only user still needs this
    paste("GRANT INSERT ON usage TO", qi(con, ro)),
    paste("GRANT INSERT ON usage_events TO", qi(con, ro)),
    paste("GRANT USAGE ON SEQUENCE usage_events_id_seq TO", qi(con, ro))
  )) dbExecute(con, s)
}

dbGetQuery(con, "SELECT postgis_full_version()")
"PostgreSQL" %in% sf::st_drivers()$name

if (Sys.getenv("RUN_SYNC") == "yes") {
  message("== First sync (update mode)")
  Sys.setenv(SYNC_MODE = "update")
  source("functions_sync/sync_db.R")
}

message("Done: ", db, " on ", host, ":", port, ", owner ", user)
