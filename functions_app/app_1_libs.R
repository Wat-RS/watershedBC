# ══════════════════════════════════════════════════════════════════════════════
# Package management
#
#   pkg_app      attached with library() when the app starts
#   pkg_app_ns   installed but NOT attached (called as pkg::fn, saves startup time)
#   pkg_prep     only needed by prep / model / monitoring scripts, never the app
#
# A minimum version can be given as "pkg >= x.y.z". Older installs get updated.
#
# Usage in prep scripts:
#   source("functions_app/app_1_libs.R")   # loads the app packages
#   pkg_load(pkg_prep)                      # adds the prep packages
# ══════════════════════════════════════════════════════════════════════════════

pkg_app <- c(
  # DATABASE
  "DBI", "pool",
  # SPATIAL
  "sf", "terra", "rmapshaper",
  # PLOTS
  "ggplot2", "plotly", "ggspatial",
  # SHINY
  "shiny", "shinyjs", "shinycssloaders", "shinydisconnect", "shinyBS",
  # LEAFLET
  "leaflet", "leaflet.extras2", "htmltools", "htmlwidgets", "xml2",
  # WRANGLING
  "purrr", "tidyr", "dplyr", "stringr", "lubridate", "readr", "forcats",
  # UTILITIES
  "tictoc")

pkg_app_ns <- c(
  "RPostgres", "ranger",   
  "bcdata", "elevatr", "tidyterra", "leafgl",
  "jsonlite", "tibble", "viridisLite",
  "DT", "zip", "curl")   # DT, zip, curl: Seek-o-cat tab (app_16)

pkg_prep <- c(
  # DATA
  "bcmaps", "tidyhydat", "fasstr", "climr",
  # SPATIAL
  "stars", "mapview",
  # MODELS
  "randomForest",
  # WRANGLING / UTILITIES
  "janitor", "glue", "future.apply", "RPostgreSQL", "remotes", "rvest",
  # PLOTS / REPORTS
  "patchwork", "ggrepel", "RColorBrewer", "rmarkdown", "webshot", "chromote")

# ── Helpers ───────────────────────────────────────────────────────────────────

# Split "pkg >= 1.2.3" into name + minimum version (NA if none given)
pkg_parse <- function(spec) {
  parts <- strsplit(trimws(spec), "\\s*>=\\s*")
  data.frame(
    pkg = vapply(parts, `[`, "", 1),
    min = vapply(parts, function(p) if (length(p) > 1) p[2] else NA_character_, ""),
    stringsAsFactors = FALSE)}

pkg_version <- function(pkg) {
  vapply(pkg, function(p) tryCatch(as.character(utils::packageVersion(p)),
                                   error = function(e) NA_character_), "")}

# Install missing / outdated packages, optionally attach them, quietly.
# Returns (invisibly) a data.frame of package, installed version and status.
pkg_load <- function(specs,
                     attach  = TRUE,
                     install = !nzchar(Sys.getenv("SHINY_PORT")),  # never on the server
                     repos   = "https://cloud.r-project.org",
                     verbose = interactive()) {
  p   <- pkg_parse(specs)
  is_old <- function(v) !is.na(v) & !is.na(p$min) &
    package_version(ifelse(is.na(v), "0.0", v)) < package_version(ifelse(is.na(p$min), "0.0", p$min))
  ver  <- pkg_version(p$pkg)
  need <- p$pkg[is.na(ver) | is_old(ver)]

  if (length(need) && install) {
    message("Installing: ", paste(need, collapse = ", "))
    utils::install.packages(need, repos = repos, dependencies = TRUE, quiet = TRUE)
    ver <- pkg_version(p$pkg)
  }

  ok  <- !is.na(ver)
  old <- is_old(ver)
  if (attach) {
    suppressPackageStartupMessages(suppressWarnings(
      for (x in p$pkg[ok]) library(x, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE)
    ))
  }

  out <- data.frame(package = p$pkg, version = unname(ver), min = p$min,
                    status = ifelse(!ok, "MISSING", ifelse(old, "OUTDATED",
                             ifelse(p$pkg %in% need, "installed", "ok"))),
                    row.names = NULL, stringsAsFactors = FALSE)

  if (any(!ok)) warning("Packages not available: ", paste(p$pkg[!ok], collapse = ", "), call. = FALSE)
  if (any(old)) warning("Packages below minimum version: ", paste(p$pkg[old], collapse = ", "), call. = FALSE)
  if (verbose) message(sprintf("%d packages %s (%d new, %d missing)",
                               sum(ok), if (attach) "loaded" else "checked",
                               sum(out$status == "installed"), sum(!ok)))
  invisible(out)
}

# ── Load the app ──────────────────────────────────────────────────────────────

pkg_status <- rbind(
  pkg_load(pkg_app),
  pkg_load(pkg_app_ns, attach = FALSE)
)
# View(pkg_status)   # package versions in this session

# ── Deployment hint (never runs) ──────────────────────────────────────────────
# rsconnect/renv find dependencies by scanning for library() / pkg:: calls, and
# can't see the character vectors above. Keep this block in sync with pkg_app
# and pkg_app_ns so shinyapps.io installs them. pkg_prep is deliberately absent.
if (FALSE) {
  library(DBI); library(pool); library(sf); library(terra); library(rmapshaper)
  library(ggplot2); library(plotly); library(ggspatial)
  library(shiny); library(shinyjs); library(shinycssloaders); library(shinydisconnect); library(shinyBS)
  library(leaflet); library(htmltools); library(htmlwidgets); library(xml2)
  library(purrr); library(tidyr); library(dplyr); library(stringr); library(lubridate)
  library(readr); library(forcats); library(tictoc)
  library(RPostgres); library(ranger); library(bcdata); library(elevatr); library(tidyterra)
  library(leafgl); library(jsonlite); library(tibble); library(viridisLite)
  library(DT); library(zip); library(curl)
}
