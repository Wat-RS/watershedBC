# ── EcoCat (Seek-o-cat) tables ──────────────────────────────────────────────
# Mines the BC Ecological Reports Catalogue (EcoCat) and writes the tables the Seek-o-cat tab
# (functions_app/app_16_seekocat.R) reads:
#
#   ecocat_scrape          one row per report page scraped from a100.gov.bc.ca (raw text)
#                          This is the scraper's memory: only reports not in it are fetched.
#   ecocat_date_estimates  estimated years for reports with no usable date (reviewable)
#   ecocat_reports         the app table: catalogue + scrape joined, cleaned, with search text
#                          and a point geometry (geom, EPSG:3005) for spatial queries
#
# Steps:
#   1. download the EcoCat point layer from the BC Data Catalogue
#   2. scrape report pages not yet in ecocat_scrape (new ids, catalogue reports missing from
#      the scrape, reports with blank / impossible dates), walking up from the highest known id
#      until 1500 ids in a row do not exist
#   3. estimate years for undated reports (well construction date from GWELLS, permit number,
#      year in title / description, year of first upload)
#   4. take reports placed far outside BC off the map (coordinate errors on EcoCat)
#   5. write the three tables
#
#   Rscript functions_sync/load_ecocat.R                # incremental (about 15 min)
#   Rscript functions_sync/load_ecocat.R full           # re-scrape every report page (several hours)
#   Rscript functions_sync/load_ecocat.R from=63105     # look for new ids after 63105
#   Rscript functions_sync/load_ecocat.R seed=PATH/scrape.rds [estimates=PATH/date_estimates.csv]
#       first run: start ecocat_scrape from the old SeekoCat scrape.rds instead of scraping
#       every page again (and reuse its GWELLS lookups)
#   Rscript functions_sync/load_ecocat.R noscrape       # rebuild ecocat_reports only (no web requests
#                                                       # except the catalogue layer and new wells)
#
# Run from the project root. The app caches ecocat_reports for ECOCAT_CACHE_HOURS, so new data
# shows up within that time without a redeploy.

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(stringr)
  library(sf)
})

ECOCAT_REPORT_URL <- "https://a100.gov.bc.ca/pub/acat/public/viewReport.do?reportId="

# ── Scraping ────────────────────────────────────────────────────────────────

# One report page as a one-row data.frame, or NULL if the report does not exist (403/404).
# Pages are fetched with curl (not read_html(url)) so failed requests do not leak connections.
ecocat_scrape_report <- function(id) {
  url <- paste0(ECOCAT_REPORT_URL, id)
  res <- NULL
  for (attempt in 1:3) {
    res <- tryCatch(curl::curl_fetch_memory(url), error = function(e) NULL)
    if (!is.null(res) && res$status_code %in% c(200, 403, 404)) break
    Sys.sleep(5 * attempt)
  }
  if (is.null(res) || !res$status_code %in% c(200, 403, 404)) stop("Could not reach ", url)
  if (res$status_code != 200) return(NULL)
  tryCatch({
    page <- rvest::read_html(res$content)
    title <- rvest::html_text(rvest::html_elements(page, "h1"))
    tds <- rvest::html_text(rvest::html_elements(page, "td"))
    a <- rvest::html_elements(page, "a")
    links <- unique(na.omit(data.frame(link = rvest::html_attr(a, "href"), text = rvest::html_text(a))))
    links <- links[startsWith(links$link, "https://a100.gov.bc.ca/pub/acat/documents"), ]
    data.frame(
      report_id = as.integer(id),
      title = title[1],
      authors = gsub("Author:", "", tds[40]),
      date = gsub("Date Published: ", "", tds[43]),
      short = tds[39],
      long = tds[46],
      download = paste0("<a href='", links$link, "' target='_blank'>", links$text, "</a>", collapse = "<br>"),
      scraped_at = Sys.time())
  }, error = function(e) NULL)
}

# Scrapes the reports in `todo`, then walks up from `start_id` until `stop_after` ids in a row
# are missing. Returns the new rows.
ecocat_scrape_new <- function(todo, known_ids, start_id, stop_after = 1500) {
  new <- vector("list", 0)
  message(length(todo), " known reports to scrape")
  for (id in sort(todo)) {
    r <- ecocat_scrape_report(id)
    if (!is.null(r)) new[[length(new) + 1]] <- r
  }
  id <- start_id
  misses <- 0
  while (misses < stop_after) {
    id <- id + 1
    if (id %in% todo || id %in% known_ids) { misses <- 0; next }
    r <- ecocat_scrape_report(id)
    if (is.null(r)) {
      misses <- misses + 1
    } else {
      misses <- 0
      new[[length(new) + 1]] <- r
      if (length(new) %% 100 == 0) message("  ", length(new), " scraped, at id ", id)
    }
  }
  message(length(new), " reports scraped (searched up to id ", id, ")")
  bind_rows(new)
}

# ── Building the report table ───────────────────────────────────────────────

ecocat_this_year <- function() as.integer(format(Sys.Date(), "%Y"))

# Catalogue layer (all reports with a location) + scraped reports missing from it (no location).
# Impossible years (9999, 1111, ...) are data-entry errors on EcoCat and are treated as no date.
ecocat_build_base <- function(catalogue, scrape) {
  scrape_date <- str_squish(str_remove(scrape$date, "^Date Published:"))
  scrape_date <- as.character(as.Date(paste("01", scrape_date), format = "%d %b %Y"))
  m <- match(catalogue$report_id, scrape$report_id)

  spatial <- data.frame(
    report_id = as.integer(catalogue$report_id),
    title = catalogue$title,
    author = catalogue$author,
    date_published = coalesce(as.character(catalogue$date_published), scrape_date[m]),
    short_description = catalogue$short_description,
    long_description = coalesce(catalogue$long_description, scrape$long[m]),
    download_links = scrape$download[m],
    x = catalogue$x,
    y = catalogue$y)

  ns <- !scrape$report_id %in% spatial$report_id
  non_spatial <- data.frame(
    report_id = as.integer(scrape$report_id[ns]),
    title = str_squish(str_remove(scrape$title[ns], "^Report:")),
    author = na_if(str_squish(scrape$authors[ns]), ""),
    date_published = scrape_date[ns],
    short_description = na_if(str_squish(scrape$short[ns]), ""),
    long_description = scrape$long[ns],
    download_links = scrape$download[ns],
    x = NA_real_,
    y = NA_real_)

  out <- bind_rows(spatial, non_spatial) %>% arrange(report_id)
  yr <- suppressWarnings(as.integer(substr(out$date_published, 1, 4)))
  out$date_published[is.na(yr) | yr < 1900 | yr > ecocat_this_year()] <- NA
  out
}

# Construction year of a well from the BC groundwater wells database (GWELLS API)
ecocat_well_year <- function(wtn) {
  res <- tryCatch(curl::curl_fetch_memory(paste0("https://apps.nrs.gov.bc.ca/gwells/api/v2/wells/", wtn)),
                  error = function(e) NULL)
  if (is.null(res) || res$status_code != 200) return(NA_integer_)
  txt <- rawToChar(res$content)
  for (field in c("construction_end_date", "construction_start_date", "alteration_end_date", "alteration_start_date")) {
    y <- as.integer(str_match(txt, paste0('"', field, '":"([0-9]{4})'))[, 2])
    if (!is.na(y) && y >= 1900 && y <= ecocat_this_year()) return(y)
  }
  NA_integer_
}

# Estimated year for each report without a usable date. The first rule that gives a year wins:
#   well         well construction reports: construction date of the well (GWELLS)
#   permit       fish collection permit number, e.g. SU06-21378 -> 2006
#   title        latest year mentioned in the title
#   description  latest year mentioned in the description
#   upload       year the first file was added to EcoCat (shown as undated)
# Years after the upload year are ignored (a report cannot be newer than its upload).
# `old` is a previous estimates table: its GWELLS lookups are reused.
ecocat_estimate_dates <- function(base, old = NULL) {
  this_year <- ecocat_this_year()
  need <- base[is.na(base$date_published), c("report_id", "title", "short_description", "long_description", "download_links")]
  message(nrow(need), " reports without a usable date")

  # document urls carry the upload time in milliseconds
  stamps <- str_extract_all(coalesce(need$download_links, ""), "(?<=_)1[0-9]{12}(?=[_.])")
  need$upload_year <- vapply(stamps, function(s) {
    if (length(s) == 0) return(NA_integer_)
    as.integer(format(as.POSIXct(min(as.numeric(s)) / 1000, origin = "1970-01-01", tz = "UTC"), "%Y"))
  }, integer(1))
  latest_possible <- pmin(need$upload_year, this_year, na.rm = TRUE)

  year_pattern <- "(?<![0-9])(19[0-9]{2}|20[0-2][0-9])(?![0-9])"
  latest_year <- function(text) {
    found <- str_extract_all(coalesce(text, ""), year_pattern)
    mapply(function(y, cap) {
      y <- as.integer(y)
      y <- y[y <= cap]
      if (length(y) == 0) NA_integer_ else max(y)
    }, found, latest_possible)
  }
  permit_year <- function(text) {
    yy <- as.integer(str_match(coalesce(text, ""), "(?<![A-Za-z])[A-Z]{2}([0-9]{2})-[0-9]{4,}")[, 2])
    y <- ifelse(yy > this_year %% 100, 1900L + yy, 2000L + yy)
    ifelse(!is.na(y) & y <= latest_possible, y, NA_integer_)
  }

  # well tag number of well construction / identification reports
  need$wtn <- as.integer(str_match(need$title, regex("^well .*report.*?([0-9]+)", ignore_case = TRUE))[, 2])
  need$well <- NA_integer_
  if (!is.null(old) && nrow(old) > 0) {
    old <- old[old$year_basis %in% "well", ]
    need$well <- as.integer(old$year_estimated[match(need$report_id, old$report_id)])
  }
  lookup <- which(!is.na(need$wtn) & is.na(need$well))
  message("Looking up ", length(lookup), " wells in GWELLS...")
  need$well[lookup] <- vapply(need$wtn[lookup], ecocat_well_year, integer(1))

  is_well <- !is.na(need$wtn)   # well tag numbers look like years, so skip the text rules for these
  need <- need %>%
    mutate(
      permit = permit_year(paste(title, short_description)),
      from_title = ifelse(is_well, NA, latest_year(title)),
      from_description = ifelse(is_well, NA, coalesce(latest_year(short_description), latest_year(long_description))),
      year_estimated = coalesce(well, permit, from_title, from_description, upload_year),
      year_basis = case_when(
        !is.na(well) ~ "well",
        !is.na(permit) ~ "permit",
        !is.na(from_title) ~ "title",
        !is.na(from_description) ~ "description",
        !is.na(upload_year) ~ "upload"))

  est <- need %>%
    filter(!is.na(year_estimated)) %>%
    transmute(report_id, year_estimated = as.integer(year_estimated), year_basis, upload_year, title)
  message(nrow(est), " estimated years; ", nrow(need) - nrow(est), " reports have nothing to go on")
  print(table(est$year_basis))
  est
}

# Final app table: estimates, outside-BC check, display date, filter year, search text.
# Points more than `max_outside_km` from BC are coordinate errors on EcoCat (e.g. Fraser River
# reports placed in the Pacific): they are taken off the map, EcoCat's coordinates are kept in
# ecocat_x / ecocat_y. Points in the sea or just across the border are normal and kept.
ecocat_finish <- function(base, est, max_outside_km = 20) {
  na_blank <- function(v) ifelse(is.na(v), "", v)
  r <- base
  m <- match(r$report_id, est$report_id)
  use <- is.na(r$date_published) & !is.na(m)
  r$year_estimated <- NA_integer_
  r$year_basis <- NA_character_
  r$year_estimated[use] <- est$year_estimated[m[use]]
  r$year_basis[use] <- est$year_basis[m[use]]

  r$ecocat_x <- r$x
  r$ecocat_y <- r$y
  r$outside_bc <- FALSE
  if (requireNamespace("bcmaps", quietly = TRUE)) {
    bc <- st_union(bcmaps::bc_bound_hres())
    has_xy <- which(!is.na(r$x))
    pts <- st_transform(st_as_sf(r[has_xy, c("x", "y")], coords = c("x", "y"), crs = 4326), st_crs(bc))
    far <- has_xy[as.numeric(st_distance(pts, bc)) / 1000 > max_outside_km]
    r$outside_bc[far] <- TRUE
    r$x[far] <- NA_real_
    r$y[far] <- NA_real_
  } else {
    message("bcmaps not installed: locations outside BC are not checked")
  }

  basis_label <- c(permit = "est. from permit no.", well = "well construction date", title = "est. from title",
                   description = "est. from description", upload = "added to EcoCat")
  r %>%
    mutate(
      date_display = case_when(
        !is.na(date_published) ~ date_published,
        year_basis == "upload" ~ paste0("n.d. (added to EcoCat in ", year_estimated, ")"),
        year_basis == "description" ~ paste0(year_estimated, " or later (year in description)"),
        !is.na(year_estimated) ~ paste0("~", year_estimated, " (", basis_label[year_basis], ")"),
        TRUE ~ NA_character_),
      # year used by the app's year filter: the real year, else an estimate (an upload year is not one)
      year = coalesce(suppressWarnings(as.integer(substr(date_published, 1, 4))),
                      ifelse(year_basis %in% "upload", NA_integer_, year_estimated)),
      n_files = lengths(regmatches(na_blank(download_links), gregexpr("href='", na_blank(download_links), fixed = TRUE))),
      # lower-case search text: title, description, author, date, long description, file names
      search_text = tolower(paste(na_blank(title), na_blank(short_description), na_blank(author), na_blank(date_display),
                                  na_blank(long_description), gsub("<[^>]+>", " ", na_blank(download_links)))),
      long_description = NULL,
      updated_at = Sys.time())
}

# Writes a table inside a transaction, so the app never sees it half-written
ecocat_write <- function(con, name, df, sql_after = character(0)) {
  dbWithTransaction(con, {
    dbWriteTable(con, name, df, overwrite = TRUE)
    for (s in sql_after) dbExecute(con, s)
  })
  message(name, ": ", nrow(df), " rows")
}

# ── Run ─────────────────────────────────────────────────────────────────────

if (sys.nframe() == 0L || isTRUE(getOption("ecocat.run"))) {
  args <- commandArgs(trailingOnly = TRUE)
  arg_value <- function(name) { v <- sub(paste0("^", name, "="), "", grep(paste0("^", name, "="), args, value = TRUE)); if (length(v)) v[1] else NA }
  full <- "full" %in% args
  noscrape <- "noscrape" %in% args
  from <- suppressWarnings(as.integer(arg_value("from")))
  seed <- arg_value("seed")
  seed_est <- arg_value("estimates")

  if (file.exists(".Renviron")) readRenviron(".Renviron")
  con <- dbConnect(RPostgres::Postgres(),
                   dbname = Sys.getenv("aw_dbname"), host = Sys.getenv("aw_host"),
                   port = Sys.getenv("aw_port"), user = Sys.getenv("aw_user"),
                   password = Sys.getenv("aw_password"))

  # 1. CATALOGUE LAYER
  message("Downloading the EcoCat catalogue layer...")
  # permanent id of "ecological-catalogue-formerly-aquacat"
  pts <- bcdata::collect(bcdata::bcdc_query_geodata("7904d8e9-64b4-4acc-89f1-70a42bc1da6e"))
  xy <- st_coordinates(st_transform(pts, 4326))
  pts <- st_drop_geometry(pts)
  catalogue <- data.frame(
    report_id = as.integer(pts$REPORT_ID), title = pts$TITLE, author = pts$AUTHOR,
    date_published = as.character(pts$DATE_PUBLISHED), short_description = pts$SHORT_DESCRIPTION,
    long_description = pts$LONG_DESCRIPTION, x = xy[, 1], y = xy[, 2])
  # a report can have several points: keep the first (as the old SeekoCat app did when mapping)
  catalogue <- catalogue[!duplicated(catalogue$report_id), ]
  message(nrow(pts), " catalogue points, ", nrow(catalogue), " reports")

  # 2. SCRAPE
  if (dbExistsTable(con, "ecocat_scrape") && !full) {
    scrape <- dbReadTable(con, "ecocat_scrape")
  } else if (!is.na(seed) && !full) {
    message("Seeding the scrape from ", seed)
    scrape <- readRDS(seed)
    scrape <- data.frame(report_id = as.integer(scrape$report_id), title = scrape$title, authors = scrape$authors,
                         date = scrape$date, short = scrape$short, long = scrape$long, download = scrape$download,
                         scraped_at = as.POSIXct(NA))
  } else {
    scrape <- data.frame(report_id = integer(0), title = character(0), authors = character(0), date = character(0),
                         short = character(0), long = character(0), download = character(0), scraped_at = as.POSIXct(character(0)))
  }

  if (!noscrape) {
    # catalogue reports missing from the scrape, and reports whose stored date is blank or
    # impossible (gaps and data-entry errors on EcoCat, some get fixed there over time)
    yr <- suppressWarnings(as.integer(str_extract(scrape$date, "[0-9]{4}")))
    todo <- union(setdiff(catalogue$report_id, scrape$report_id),
                  scrape$report_id[is.na(yr) | yr < 1900 | yr > ecocat_this_year()])
    # walk up from the highest id already scraped (not the highest catalogue id), so reports
    # that are not in the catalogue layer (no location) are not skipped
    start_id <- if (!is.na(from)) from else if (nrow(scrape)) max(scrape$report_id) else 0L
    new <- ecocat_scrape_new(todo, scrape$report_id, start_id)
    if (nrow(new)) scrape <- bind_rows(new, scrape) %>% distinct(report_id, .keep_all = TRUE) %>% arrange(report_id)   # new rows win
    ecocat_write(con, "ecocat_scrape", scrape,
                 "ALTER TABLE ecocat_scrape ADD PRIMARY KEY (report_id)")
  }

  # 3. DATE ESTIMATES
  base <- ecocat_build_base(catalogue, scrape)
  old <- if (dbExistsTable(con, "ecocat_date_estimates")) dbReadTable(con, "ecocat_date_estimates")
         else if (!is.na(seed_est)) readr::read_csv(seed_est, show_col_types = FALSE)
         else NULL
  est <- ecocat_estimate_dates(base, old)
  ecocat_write(con, "ecocat_date_estimates", est)

  # 4-5. APP TABLE
  reports <- ecocat_finish(base, est)
  ecocat_write(con, "ecocat_reports", reports, c(
    "ALTER TABLE ecocat_reports ADD PRIMARY KEY (report_id)",
    "ALTER TABLE ecocat_reports ADD COLUMN geom geometry(Point, 3005)",
    "UPDATE ecocat_reports SET geom = ST_Transform(ST_SetSRID(ST_MakePoint(x, y), 4326), 3005) WHERE x IS NOT NULL",
    "CREATE INDEX ecocat_reports_geom_idx ON ecocat_reports USING gist (geom)"))

  # trigram index makes keyword search (LIKE '%term%') fast; needs the pg_trgm extension
  trgm <- tryCatch({
    dbExecute(con, "CREATE EXTENSION IF NOT EXISTS pg_trgm")
    dbExecute(con, "CREATE INDEX IF NOT EXISTS ecocat_reports_search_trgm_idx ON ecocat_reports USING gin (search_text gin_trgm_ops)")
    TRUE
  }, error = function(e) { message("No trigram index (", conditionMessage(e), "): search scans the table"); FALSE })
  dbExecute(con, "ANALYZE ecocat_reports")

  message(nrow(reports), " reports in ecocat_reports (", sum(!is.na(reports$x)), " on the map, ",
          sum(reports$outside_bc), " left off as outside BC; ", sum(is.na(reports$date_published)),
          " without a date, of which ", sum(!is.na(reports$year_estimated)), " have an estimated year)")
  dbDisconnect(con)
}
