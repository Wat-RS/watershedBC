# create_db.R -- build a local copy of the watershedBC PostGIS database from scratch
#
# Run from the project root:
#   Rscript functions_sync/create_db.R            # everything: install, init, start, setup, load, check
#   Rscript functions_sync/create_db.R start      # or one step: install | init | start | stop | status |
#                                                 #   setup | load | check | dump
#
# What it does
#   1. install  portable PostgreSQL + PostGIS in PG_HOME (Windows; no admin rights, no service).
#               Default PG_HOME: %LOCALAPPDATA%/watershedBC/pgsql (~/.local/share/... elsewhere)
#               On Linux/macOS install them with your package manager instead (see below).
#   2. init     create a cluster in PG_HOME/data with the admin user from .Renviron
#   3. start    start the server on aw_port (log: PG_HOME/postgres.log)
#   4. setup    roles, database, PostGIS and the usage table (functions_sync/setup_db.R)
#   5. load     fill the database:
#                 - WSBC_DUMP set (a .dump file path or URL) -> pg_restore the full database
#                 - otherwise -> download the public BCGW layers (functions_sync/sync_db.R)
#   6. check    list which tables the app needs are present / missing
#
#   dump        (maintainers) write a pg_dump of the database in .Renviron to WSBC_DUMP_OUT,
#               to publish as the WSBC_DUMP others restore from
#
# .Renviron is created with local defaults if it doesn't exist; missing keys are appended,
# existing values are never changed. Stop the server and delete PG_HOME to start over.
#
# Linux / macOS: install PostgreSQL + PostGIS first (e.g. `apt install postgresql-17-postgis-3`,
# `brew install postgresql@17 postgis`), make sure pg_ctl/initdb/pg_restore are on PATH (or set
# PG_BIN), then run this script; the install step is skipped.

# ── Config ─────────────────────────────────────────────────────────────────────

if (file.exists(".Renviron")) readRenviron(".Renviron")

PG_VERSION <- Sys.getenv("PG_VERSION", "17.6-1")          # EDB binaries build
PG_MAJOR   <- sub("\\..*", "", PG_VERSION)
# Outside the project on purpose: a live data folder must not sit in OneDrive/Dropbox/git
PG_HOME    <- normalizePath(Sys.getenv("PG_HOME", file.path(
                if (.Platform$OS.type == "windows") Sys.getenv("LOCALAPPDATA") else "~/.local/share",
                "watershedBC", "pgsql")), winslash = "/", mustWork = FALSE)
PG_DATA    <- file.path(PG_HOME, "data")
PG_LOG     <- file.path(PG_HOME, "postgres.log")
is_win     <- .Platform$OS.type == "windows"

# Tables the app reads (app.R, functions_app/). Used by check().
APP_TABLES <- c(
  # startup
  "fwa_named_names", "wsc_stationloc",
  "wsc_monthly_with_attri_dams_reg_20240204", "wsc_monthly_with_attri_dams_nat_20240204", "usage",
  # watershed sources
  "fwa_named", "fwa_rollup", "basinsv4", "wsc_drainagebasin_clean_3005",
  "dcwbm_bsn_typed_1991_2020_100m", "dcwbm_bsn_typed_ifw_1991_2020_100m",
  # report modules
  "cutblocks", "fire", "dra", "dams", "bc_cef_2021", "fwa_lakes", "fwa_wetlands", "fwa_glaciers",
  # discharge model
  "daily_wsc_clean_20240205", "wsc_pp_fasstr_calc_daily_stats")

# ── Helpers ────────────────────────────────────────────────────────────────────

say <- function(...) message("\n== ", ...)

rand_pw <- function(n = 20) paste(sample(c(letters, LETTERS, 0:9), n, TRUE), collapse = "")

# Write .Renviron defaults for a local database (never overwrites a value already set)
ensure_renviron <- function(path = ".Renviron") {
  defaults <- c(
    aw_dbname = "watershedbc", aw_host = "localhost", aw_port = "5432",
    aw_user = "watershedbc", aw_password = rand_pw(),
    PG_ADMIN_USER = "postgres", PG_ADMIN_PASSWORD = rand_pw())
  have <- names(defaults)[nzchar(Sys.getenv(names(defaults)))]
  add  <- defaults[setdiff(names(defaults), have)]
  if (!length(add)) return(invisible())
  say("Adding to ", path, ": ", paste(names(add), collapse = ", "))
  cat(c(if (!file.exists(path)) "# watershedBC local database (created by functions_sync/create_db.R)",
        "", paste0(names(add), "=", add), ""),
      file = path, sep = "\n", append = TRUE)
  do.call(Sys.setenv, as.list(add))
}

# Path to a PostgreSQL program: ./pgsql/bin, then PG_BIN, then PATH
pg_bin <- function(x) {
  exe <- if (is_win) paste0(x, ".exe") else x
  for (d in c(file.path(PG_HOME, "bin"), Sys.getenv("PG_BIN")))
    if (nzchar(d) && file.exists(file.path(d, exe))) return(file.path(d, exe))
  p <- Sys.which(x)
  if (nzchar(p)) return(unname(p))
  stop(x, " not found: run the install step, or put PostgreSQL on PATH / set PG_BIN")
}

# Run a PostgreSQL program; stops on failure unless ok_fail
run <- function(prog, args, pw = NULL, ok_fail = FALSE) {
  if (!is.null(pw)) { old <- Sys.getenv("PGPASSWORD"); Sys.setenv(PGPASSWORD = pw)
                      on.exit(Sys.setenv(PGPASSWORD = old)) }
  status <- system2(pg_bin(prog), shQuote(args))
  if (status != 0 && !ok_fail) stop(prog, " failed (exit ", status, ")")
  invisible(status)
}

download <- function(url, dest) {
  if (file.exists(dest)) return(dest)
  message("Downloading ", url)
  options(timeout = max(3600, getOption("timeout")))
  tmp <- paste0(dest, ".part")
  utils::download.file(url, tmp, mode = "wb", quiet = FALSE)
  file.rename(tmp, dest)
  dest
}

is_running <- function() file.exists(PG_DATA) &&
  system2(pg_bin("pg_ctl"), c("-D", shQuote(PG_DATA), "status"), stdout = FALSE, stderr = FALSE) == 0

admin_pw <- function() Sys.getenv("PG_ADMIN_PASSWORD")

# ── Steps ──────────────────────────────────────────────────────────────────────

install <- function() {
  if (!is_win) { say("Not Windows: using PostgreSQL from PATH / PG_BIN"); pg_bin("pg_ctl"); return(invisible()) }
  if (file.exists(file.path(PG_HOME, "bin", "pg_ctl.exe")) &&
      length(Sys.glob(file.path(PG_HOME, "share", "extension", "postgis.control")))) {
    say("PostgreSQL + PostGIS already in ", PG_HOME); return(invisible())
  }
  dl <- file.path(dirname(PG_HOME), "pgsql_download")
  dir.create(dl, showWarnings = FALSE)

  say("Installing PostgreSQL ", PG_VERSION, " in ", PG_HOME)
  z <- download(sprintf("https://get.enterprisedb.com/postgresql/postgresql-%s-windows-x64-binaries.zip", PG_VERSION),
                file.path(dl, sprintf("postgresql-%s.zip", PG_VERSION)))
  ex <- file.path(dl, "pg"); unlink(ex, recursive = TRUE)
  utils::unzip(z, exdir = ex)                       # extracts to pg/pgsql/
  dir.create(PG_HOME, showWarnings = FALSE)
  file.copy(list.files(file.path(ex, "pgsql"), full.names = TRUE), PG_HOME, recursive = TRUE)

  say("Installing PostGIS for PostgreSQL ", PG_MAJOR)
  idx <- sprintf("https://download.osgeo.org/postgis/windows/pg%s/", PG_MAJOR)
  html <- readLines(idx, warn = FALSE)
  bundles <- unique(unlist(regmatches(html, gregexpr(
    sprintf("postgis-bundle-pg%s-[0-9.]+x64\\.zip", PG_MAJOR), html))))
  if (!length(bundles)) stop("No PostGIS bundle found at ", idx)
  b <- bundles[order(numeric_version(sub(".*-([0-9.]+)x64\\.zip", "\\1", bundles)), decreasing = TRUE)][1]
  z <- download(paste0(idx, b), file.path(dl, b))
  ex <- file.path(dl, "postgis"); unlink(ex, recursive = TRUE)
  utils::unzip(z, exdir = ex)
  root <- list.dirs(ex, recursive = FALSE)[1]       # postgis-bundle-pgNN-x.y.zx64/
  for (d in c("bin", "lib", "share", "gdal-data", "utils"))
    if (dir.exists(file.path(root, d))) file.copy(file.path(root, d), PG_HOME, recursive = TRUE, overwrite = TRUE)
  message("Installed ", b, ". Downloads kept in ", dl, " (safe to delete)")
}

init <- function() {
  if (file.exists(file.path(PG_DATA, "PG_VERSION"))) { say("Cluster already initialised: ", PG_DATA); return(invisible()) }
  say("Initialising cluster in ", PG_DATA)
  pwfile <- tempfile(); writeLines(admin_pw(), pwfile); on.exit(unlink(pwfile))
  run("initdb", c("-D", PG_DATA, "-U", Sys.getenv("PG_ADMIN_USER"), "--pwfile", pwfile,
                  "-E", "UTF8", "--no-locale", "--auth=scram-sha-256"))
  # Settings for big spatial loads on a workstation
  cat("\n# watershedBC (create_db.R)",
      paste0("port = ", Sys.getenv("aw_port")),
      "listen_addresses = 'localhost'",
      "shared_buffers = 1GB", "work_mem = 64MB", "maintenance_work_mem = 1GB",
      "max_wal_size = 8GB", "checkpoint_timeout = 30min", "",
      file = file.path(PG_DATA, "postgresql.conf"), sep = "\n", append = TRUE)
}

start <- function() {
  if (is_running()) { say("Server already running"); return(invisible()) }
  say("Starting PostgreSQL on port ", Sys.getenv("aw_port"), " (log: ", PG_LOG, ")")
  run("pg_ctl", c("-D", PG_DATA, "-l", PG_LOG, "-w", "start"))
}

stop_server <- function() {
  if (!is_running()) { say("Server not running"); return(invisible()) }
  say("Stopping PostgreSQL"); run("pg_ctl", c("-D", PG_DATA, "-m", "fast", "-w", "stop"))
}

status <- function() { say("Server ", if (is_running()) "running" else "stopped", " (", PG_DATA, ")") }

setup <- function() {
  say("Roles, database, PostGIS, usage table (setup_db.R)")
  Sys.unsetenv("RUN_SYNC")                          # loading is done by load() below
  source("functions_sync/setup_db.R", local = new.env())
}

load_data <- function() {
  dump <- Sys.getenv("WSBC_DUMP")
  if (nzchar(dump)) {
    if (grepl("^https?://", dump)) {
      dir.create(file.path(dirname(PG_HOME), "pgsql_download"), showWarnings = FALSE)
      dump <- download(dump, file.path(dirname(PG_HOME), "pgsql_download", basename(dump)))
    }
    say("Restoring ", dump, " into ", Sys.getenv("aw_dbname"))
    # Restore as the app user so it owns every table; existing objects are replaced.
    # pg_restore exits non-zero on harmless warnings (e.g. extension exists), so don't stop on it.
    st <- run("pg_restore", c("-h", Sys.getenv("aw_host"), "-p", Sys.getenv("aw_port"),
                              "-U", Sys.getenv("aw_user"), "-d", Sys.getenv("aw_dbname"),
                              "--no-owner", "--no-privileges", "--clean", "--if-exists",
                              "-j", as.character(max(1, parallel::detectCores() - 1)), dump),
              pw = Sys.getenv("aw_password"), ok_fail = TRUE)
    if (st != 0) warning("pg_restore reported errors (exit ", st, "); see the output above")
  } else {
    say("No WSBC_DUMP set: loading public BCGW layers (sync_db.R). This takes hours and ~tens of GB.")
    source("functions_sync/sync_db.R", local = new.env())
  }
}

check <- function() {
  say("Checking tables in ", Sys.getenv("aw_dbname"))
  con <- DBI::dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("aw_dbname"),
                        host = Sys.getenv("aw_host"), port = Sys.getenv("aw_port"),
                        user = Sys.getenv("aw_user"), password = Sys.getenv("aw_password"))
  on.exit(DBI::dbDisconnect(con))
  tbl <- DBI::dbGetQuery(con, "SELECT relname AS table, n_live_tup AS rows FROM pg_stat_user_tables")
  have <- APP_TABLES %in% tbl$table
  print(data.frame(table = APP_TABLES, present = have,
                   rows = tbl$rows[match(APP_TABLES, tbl$table)]), row.names = FALSE)
  if (all(have)) message("\nAll app tables present. Start the app with shiny::runApp()")
  else message("\nMissing ", sum(!have), " app table(s): the app needs these. ",
               "Restore a full dump (set WSBC_DUMP) or build them with the prep scripts.")
  invisible(all(have))
}

# Maintainers: dump the database in .Renviron (can be the production server) for others to restore
dump_db <- function() {
  out <- Sys.getenv("WSBC_DUMP_OUT", sprintf("watershedbc_%s.dump", format(Sys.Date(), "%Y%m%d")))
  say("Dumping ", Sys.getenv("aw_dbname"), "@", Sys.getenv("aw_host"), " to ", out)
  # usage and usage_events are the private session logs: schema only, no rows
  run("pg_dump", c("-h", Sys.getenv("aw_host"), "-p", Sys.getenv("aw_port"),
                   "-U", Sys.getenv("aw_user"), "-d", Sys.getenv("aw_dbname"),
                   "-Fc", "-Z", "6", "--no-owner", "--no-privileges",
                   "--exclude-table-data=usage", "--exclude-table-data=usage_events", "-f", out),
      pw = Sys.getenv("aw_password"))
  message("Done: ", out, " (", round(file.size(out) / 1e9, 2), " GB)")
}

# ── Main ───────────────────────────────────────────────────────────────────────

if (!file.exists("functions_sync/setup_db.R")) stop("Run from the watershedBC project root")
ensure_renviron()

step <- commandArgs(trailingOnly = TRUE)
if (!length(step)) step <- "all"
if (interactive() && exists("CREATE_DB_STEP")) step <- CREATE_DB_STEP   # e.g. CREATE_DB_STEP <- "start"

local_server <- Sys.getenv("aw_host") %in% c("localhost", "127.0.0.1", "::1")

switch(step[1],
  install = install(),
  init    = init(),
  start   = start(),
  stop    = stop_server(),
  status  = status(),
  setup   = setup(),
  load    = load_data(),
  check   = check(),
  dump    = dump_db(),
  all     = {
    if (local_server) { install(); init(); start() }
    else say("aw_host is ", Sys.getenv("aw_host"), ": not local, skipping install/init/start")
    setup(); load_data(); check()
    message("\nStop the server with: Rscript functions_sync/create_db.R stop")
  },
  stop("Unknown step '", step[1], "'. Use install|init|start|stop|status|setup|load|check|dump|all")
)
