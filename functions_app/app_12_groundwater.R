# ── Groundwater ─────────────────────────────────────────────────────────────
# Two Shiny modules built on the gw_* PostGIS tables (functions_sync/load_groundwater.R):
#
#   gwxs  Well log cross-section. A map button lets the user draw a line; wells within a
#         buffer of it (ST_DWithin) are placed along it (ST_LineLocatePoint) and drawn as
#         lithology columns under a DEM ground profile. Clicking a well shows its record,
#         lithology, screens and pumping tests.
#   gwws  Groundwater section of the watershed report: aquifers, wells, capture zones and
#         pumping tests within the watershed, map layers and PDF pages.
#
# Units: GWELLS stores depths and water levels in feet and yield in US gallons per minute;
# everything is converted to metres and L/s here. Pumping test parameters are as published
# (transmissivity m²/day, hydraulic conductivity m/day, specific capacity L/s/m).
# Screen intervals are not in the BC Data Catalogue layers, so they are read live from the
# GWELLS API (one request per 100 wells) and skipped if it doesn't answer.

GW_FT  <- 0.3048        # ft -> m
GW_GPM <- 0.0630902     # US gpm -> L/s

GW_MRDEM <- "https://canelevation-dem.s3.ca-central-1.amazonaws.com/mrdem-30/mrdem-30-dtm.tif"
GW_GLO30 <- "https://bcbasin.s3.ca-central-1.amazonaws.com/COP_GLO30_FOR_watershedBC_cog.tif"
GW_API   <- "https://apps.nrs.gov.bc.ca/gwells/api/v2/wells/subsurface"

GWXS_MAX_KM     <- 50     # longest cross-section line
GWXS_MAX_BUFFER <- 5000   # m
GWXS_MAX_WELLS  <- 300    # nearest wells kept when more are inside the buffer

# Lithology classes (legend order, shallow-to-deep convention) and colours
GW_MATERIALS <- c(
  "Topsoil / fill / organic" = "#6b4226",
  "Clay"                     = "#7fa7c9",
  "Silt"                     = "#b5c98a",
  "Sand"                     = "#f3df4d",
  "Sand & gravel"            = "#f0ad35",
  "Gravel / cobbles"         = "#d9752b",
  "Till / hardpan"           = "#7d9a7b",
  "Bedrock"                  = "#b5577d",
  "Unclassified"             = "#d0d0d0"
)
GW_AQ_COLS   <- c("Sand and Gravel" = "#e6ab02", "Bedrock" = "#8c510a")
GW_WELL_COLS <- c("Unconsolidated" = "#e6ab02", "Bedrock" = "#8c510a", "Unknown" = "#808080")

# Map groups added by the watershed module (appended to RESULT_GROUPS in app.R)
GW_GROUPS <- c("GW Aquifers", "GW Wells", "GW Capture Zones", "GW Pumping Tests")

# ── Helpers ─────────────────────────────────────────────────────────────────

gw_esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x)))
gw_num <- function(x, d = 1) ifelse(is.na(x), "–", format(round(x, d), big.mark = ",", nsmall = d))
gw_int_array <- function(x) paste0("{", paste(as.integer(unique(x)), collapse = ","), "}")
# Same caption box as app.R's caption(), which this file can't see (runApp evaluates
# app.R in its own environment; sourced files live in the global one)
gw_caption <- function(...) HTML(paste0('<div class="caption-box">', ..., '</div>'))

# Material class from a lithology record. The standardised field is used when present
# (6% of rows), otherwise the driller's raw text. Bedrock and till words win; otherwise
# the first-named noun (so "silty clay" is clay and "clay and sand" is clay), and sand with
# gravel together is "Sand & gravel". Adjective forms (sandy, silty) only as a fallback.
gw_classify <- function(material, raw, descr = NA) {
  txt <- tolower(paste(ifelse(is.na(material) | grepl("nothing entered", material), "", material),
                       ifelse(is.na(raw), "", raw)))
  txt[!nzchar(trimws(txt))] <- tolower(ifelse(is.na(descr), "", descr))[!nzchar(trimws(txt))]
  rock <- "bedrock|granit|basalt|sandstone|shale|volcanic|limestone|quartzite|slate|schist|gneiss|conglomerate|siltstone|mudstone|claystone|\\bcoal\\b|diorite|andesite|argillite|greenstone|dolomite|marble|lava|tuff|breccia|bentonite|crystalline|quartz|fractur"
  till <- "\\btill\\b|hardpan|hard pan|diamict|boulder clay"
  soil <- "topsoil|top soil|\\bsoils?\\b|\\bfill\\b|\\bpeat\\b|organic|muskeg|\\bloam\\b|overburden|\\bdirt\\b"
  first <- function(p) { r <- regexpr(p, txt); ifelse(r > 0, r, Inf) }
  pos <- cbind(clay = first("\\bclays?\\b"), silt = first("\\bsilts?\\b"),
               sand = first("\\b(quick)?sands?\\b"),
               gravel = first("gravels?\\b|\\bgrvl\\b|cobble|boulder|stones|\\brocks\\b"))
  adj <- cbind(clay = first("clayey|clayish"), silt = first("silty"),
               sand = first("sandy"), gravel = first("gravelly|gravely"))
  pick <- function(m) {
    out <- rep(NA_character_, nrow(m))
    has <- is.finite(apply(m, 1, min))
    out[has] <- colnames(m)[apply(m[has, , drop = FALSE], 1, which.min)]
    out
  }
  noun <- pick(pos); adjc <- pick(adj)
  sg   <- is.finite(pos[, "sand"]) & is.finite(pos[, "gravel"])
  cls  <- dplyr::case_when(
    grepl(rock, txt) ~ "Bedrock",
    # generic "rock" is bedrock unless the log starts with an unconsolidated material
    grepl("\\brock\\b", txt) & !grepl("^\\W*(\\w+ )?(sand|gravel|clay|silt|till|boulder|cobble)", txt) ~ "Bedrock",
    grepl(till, txt) ~ "Till / hardpan",
    sg & !(noun %in% c("clay", "silt")) ~ "Sand & gravel",
    !is.na(noun) ~ noun,
    grepl(soil, txt) ~ "Topsoil / fill / organic",
    !is.na(adjc) ~ adjc,
    TRUE ~ "Unclassified")
  cls <- dplyr::recode(cls, clay = "Clay", silt = "Silt", sand = "Sand", gravel = "Gravel / cobbles")
  cls[grepl(soil, txt) & cls %in% c("Unclassified")] <- "Topsoil / fill / organic"
  cls
}

# DEM values at EPSG:3005 points, read in small windows grouped by `grp` (e.g. 5 km of
# line each) so a long line doesn't pull a huge block. MRDEM-30 (bare-earth DTM) first,
# GLO-30 for points MRDEM leaves empty.
gw_dem_at <- function(xy, grp = rep(1, nrow(xy))) {
  z   <- rep(NA_real_, nrow(xy))
  pts <- st_sfc(lapply(seq_len(nrow(xy)), function(i) st_point(xy[i, ])), crs = 3005)
  for (src in c(GW_MRDEM, GW_GLO30)) {
    todo <- which(is.na(z))
    if (!length(todo)) break
    r <- try(terra::rast(paste0("/vsicurl/", src)), silent = TRUE)
    if (inherits(r, "try-error")) next
    v <- terra::vect(st_transform(pts[todo], terra::crs(r)))
    px <- terra::res(r)[1]
    for (g in split(seq_along(todo), grp[todo])) {
      win <- terra::intersect(terra::ext(v[g]) + 3 * px, terra::ext(r))
      if (is.null(win)) next
      vals <- try(terra::extract(terra::crop(r, win), v[g], method = "bilinear", ID = FALSE)[[1]], silent = TRUE)
      if (!inherits(vals, "try-error")) z[todo[g]] <- vals
    }
    z[!is.na(z) & z < -100] <- NA
  }
  z
}

# Screen intervals from the GWELLS API, cached per process (public, rarely changes).
# Returns well_tag_number, top_m, bottom_m; NULL (and a message) if the API fails.
gw_screen_cache <- new.env()
gw_fetch_screens <- function(tags) {
  tags <- unique(as.integer(tags))
  need <- tags[!as.character(tags) %in% ls(gw_screen_cache)]
  ok <- TRUE
  for (ch in split(need, ceiling(seq_along(need) / 100))) {
    res <- tryCatch({
      h <- curl::new_handle(timeout = 20, connecttimeout = 8)
      r <- curl::curl_fetch_memory(sprintf("%s?wells=%s&limit=100", GW_API, paste(ch, collapse = ",")), handle = h)
      if (r$status_code != 200) stop("HTTP ", r$status_code)
      jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)$results
    }, error = function(e) { message("GWELLS screens failed: ", conditionMessage(e)); NULL })
    if (is.null(res)) { ok <- FALSE; break }
    for (w in res) {
      s <- w$screen_set
      gw_screen_cache[[as.character(w$well_tag_number)]] <- if (length(s)) data.frame(
        well_tag_number = as.integer(w$well_tag_number),
        top_m    = as.numeric(vapply(s, function(x) x$start %||% NA_character_, "")) * GW_FT,
        bottom_m = as.numeric(vapply(s, function(x) x$end   %||% NA_character_, "")) * GW_FT) else
        data.frame(well_tag_number = integer(), top_m = numeric(), bottom_m = numeric())
    }
    # wells the API didn't return: remember as "no screens"
    for (t in setdiff(ch, vapply(res, function(w) as.integer(w$well_tag_number), 1L)))
      gw_screen_cache[[as.character(t)]] <- data.frame(well_tag_number = integer(), top_m = numeric(), bottom_m = numeric())
  }
  got <- intersect(as.character(tags), ls(gw_screen_cache))
  out <- dplyr::bind_rows(lapply(got, function(k) gw_screen_cache[[k]]))
  attr(out, "complete") <- ok
  out
}

# ── Cross-section queries (PostGIS) ─────────────────────────────────────────

# Wells within `buffer` m of the line, located along it, nearest first. offset_m is the
# perpendicular distance, positive to the left of the drawing direction.
gwxs_wells <- function(line_wkt, buffer, max_wells = GWXS_MAX_WELLS) {
  dbGetQuery(conn, "
    WITH l AS (SELECT ST_GeomFromText($1, 3005) AS g)
    SELECT w.well_tag_number, w.well_status, w.well_class, w.well_subclass, w.intended_water_use,
           w.licence_status, w.aquifer_id, w.aquifer_material,
           w.finished_well_depth * 0.3048 AS depth_m, w.total_depth_drilled * 0.3048 AS total_depth_m,
           w.bedrock_depth * 0.3048 AS bedrock_m, w.static_water_level * 0.3048 AS swl_m,
           w.yield * 0.0630902 AS yield_ls, w.yield_estimation_duration, w.artesian_cond,
           w.artesian_flow * 0.0630902 AS artesian_flow_ls, w.ground_elevation * 0.3048 AS reported_elev_m,
           w.ground_elevation_method, w.screen_intake_method, w.diameter AS diameter_in,
           w.surface_seal_depth * 0.3048 AS seal_depth_m, w.construction_end_date,
           w.street_address, w.city, w.well_details_url, w.observation_well_number,
           w.observation_well_status, w.coordinate_acquisition_code, w.company_of_person_responsible,
           a.name AS aquifer_name, a.subtype AS aquifer_subtype, a.material AS aquifer_mapped_material,
           loc.f * ST_Length(l.g) AS dist_m,
           ST_Distance(w.geometry, l.g) *
             CASE WHEN (ST_X(s.b) - ST_X(s.a)) * (ST_Y(w.geometry) - ST_Y(s.p)) -
                       (ST_Y(s.b) - ST_Y(s.a)) * (ST_X(w.geometry) - ST_X(s.p)) < 0 THEN -1 ELSE 1 END AS offset_m,
           ST_X(w.geometry) AS x, ST_Y(w.geometry) AS y,
           ST_X(ST_Transform(w.geometry, 4326)) AS lon, ST_Y(ST_Transform(w.geometry, 4326)) AS lat
    FROM gw_gwells w
    CROSS JOIN l
    CROSS JOIN LATERAL (SELECT ST_LineLocatePoint(l.g, w.geometry) AS f) loc
    CROSS JOIN LATERAL (SELECT ST_LineInterpolatePoint(l.g, GREATEST(loc.f - 1e-6, 0)) AS a,
                               ST_LineInterpolatePoint(l.g, LEAST(loc.f + 1e-6, 1)) AS b,
                               ST_LineInterpolatePoint(l.g, loc.f) AS p) s
    LEFT JOIN gw_aquifer a ON a.aquifer_id = w.aquifer_id
    WHERE ST_DWithin(w.geometry, l.g, $2)
    ORDER BY ST_Distance(w.geometry, l.g)
    LIMIT $3",
    params = list(line_wkt, as.numeric(buffer), as.integer(max_wells + 1)))
}

gw_lithology_for <- function(tags) {
  if (!length(tags)) return(NULL)
  l <- dbGetQuery(conn, "
    SELECT well_tag_number, lithology_from * 0.3048 AS top_m, lithology_to * 0.3048 AS bottom_m,
           lithology_material, lithology_raw_data, lithology_description, lithology_observation,
           lithology_colour, lithology_hardness
    FROM gw_lithology WHERE well_tag_number = ANY($1::int[])
    ORDER BY well_tag_number, lithology_from", params = list(gw_int_array(tags)))
  l <- l[!is.na(l$top_m) & !is.na(l$bottom_m) & l$bottom_m > l$top_m, ]   # drops 0-length / inverted
  l$class <- gw_classify(l$lithology_material, l$lithology_raw_data, l$lithology_description)
  l
}

GW_TEST_COLS <- "well_tag_number, pumping_test_start_date, pumping_test_description, pumping_test_duration,
                 analysis_method, boundary_effect, transmissivity, hydraulic_conductivity, storativity,
                 specific_yield, specific_capacity, aquifer_id, aquifer_subtype, aquifer_material"

gw_tests_for <- function(tags) {
  if (!length(tags)) return(NULL)
  dbGetQuery(conn, paste("SELECT", GW_TEST_COLS, "FROM gw_gwells_tests WHERE well_tag_number = ANY($1::int[])
                          ORDER BY well_tag_number, pumping_test_start_date"),
             params = list(gw_int_array(tags)))
}

# Mapped aquifers crossed by the line, as along-line intervals
gwxs_aquifers <- function(line_wkt) {
  dbGetQuery(conn, "
    WITH l AS (SELECT ST_GeomFromText($1, 3005) AS g)
    SELECT a.aquifer_id, a.name, a.material, a.subtype,
           ST_LineLocatePoint(l.g, ST_StartPoint(d.geom)) * ST_Length(l.g) AS d0,
           ST_LineLocatePoint(l.g, ST_EndPoint(d.geom))   * ST_Length(l.g) AS d1
    FROM gw_aquifer a CROSS JOIN l
    CROSS JOIN LATERAL ST_Dump(ST_Intersection(l.g, a.geometry)) d
    WHERE ST_Intersects(a.geometry, l.g) AND GeometryType(d.geom) = 'LINESTRING'",
    params = list(line_wkt))
}

# Everything the cross-section plot needs. line: sfc LINESTRING in EPSG:3005.
# `prof` (ground profile) can be passed in to avoid resampling the DEM on a buffer change.
gwxs_compute <- function(line, buffer = 50, prof = NULL, progress = function(detail) NULL) {
  wkt <- st_as_text(st_geometry(line)[[1]], digits = 15)   # the default 7 digits rounds Albers to ~1 m
  len <- as.numeric(st_length(line))
  if (is.null(prof)) {
    progress("Ground profile")
    n   <- max(50, min(1500, ceiling(len / 15)))
    pts <- st_coordinates(st_cast(st_line_sample(line, sample = seq(0, 1, length.out = n)), "POINT"))[, 1:2, drop = FALSE]
    d   <- seq(0, len, length.out = n)
    prof <- data.frame(pt = seq_len(n), dist_m = d, x = pts[, 1], y = pts[, 2],
                       z = gw_dem_at(pts, floor(d / 5000)))
    ll <- st_coordinates(st_transform(st_as_sf(prof, coords = c("x", "y"), crs = 3005), 4326))
    prof$lon <- ll[, 1]; prof$lat <- ll[, 2]
  }
  progress("Wells")
  wells  <- gwxs_wells(wkt, buffer)
  capped <- nrow(wells) > GWXS_MAX_WELLS
  wells  <- head(wells, GWXS_MAX_WELLS)
  litho <- screens <- tests <- NULL
  screens_ok <- TRUE
  if (nrow(wells)) {
    progress("Well elevations")
    wells$z <- gw_dem_at(as.matrix(wells[, c("x", "y")]), floor(wells$dist_m / 5000))
    gap <- is.na(wells$z)                                    # off the DEM: use the profile
    if (any(gap) && any(!is.na(prof$z)))
      wells$z[gap] <- approx(prof$dist_m, prof$z, wells$dist_m[gap], rule = 2)$y
    progress("Lithology")
    litho <- gw_lithology_for(wells$well_tag_number)
    tests <- gw_tests_for(wells$well_tag_number)
    progress("Screens (GWELLS API)")
    screens <- gw_fetch_screens(wells$well_tag_number)
    screens_ok <- isTRUE(attr(screens, "complete"))
    screens <- screens[!is.na(screens$top_m) & !is.na(screens$bottom_m), ]
  }
  aq <- tryCatch(gwxs_aquifers(wkt), error = function(e) NULL)
  list(line = line, len = len, buffer = buffer, prof = prof, wells = wells, litho = litho,
       screens = screens, screens_ok = screens_ok, tests = tests, aq = aq, capped = capped)
}

# ── Cross-section plot ──────────────────────────────────────────────────────

gwxs_plot <- function(res, source = "gwxs") {
  prof <- res$prof; w <- res$wells; len <- res$len
  p <- plot_ly(source = source)
  zr <- range(prof$z, na.rm = TRUE)
  if (!all(is.finite(zr))) zr <- c(0, 100)
  if (nrow(w)) {
    log_bottom <- if (!is.null(res$litho) && nrow(res$litho)) tapply(res$litho$bottom_m, res$litho$well_tag_number, max) else numeric()
    w$depth_plot <- dplyr::coalesce(w$depth_m, w$total_depth_m, unname(log_bottom[as.character(w$well_tag_number)]))
    zr <- range(c(zr, w$z, w$z - w$depth_plot), na.rm = TRUE)
  }
  pad  <- max(5, diff(zr) * 0.05)
  ylo  <- zr[1] - pad
  bw   <- max(len * 0.006, 6)                               # column width (m along line)

  # Ground surface, filled down to the bottom of the axis (an invisible baseline at ylo;
  # "tozeroy" would stop at 0 m and leave deep wells below sea level unfilled)
  p <- add_trace(p, x = range(prof$dist_m), y = c(ylo, ylo), type = "scatter", mode = "lines",
                 line = list(width = 0), hoverinfo = "skip", showlegend = FALSE)
  p <- add_trace(p, data = prof, x = ~dist_m, y = ~z, type = "scatter", mode = "lines",
                 name = "Ground (MRDEM-30 / GLO-30)", fill = "tonexty", fillcolor = "rgba(196,170,130,0.25)",
                 line = list(color = "#7a5a33", width = 1.5), customdata = ~paste0("g:", pt),
                 hovertemplate = "Ground %{y:.0f} m<br>%{x:,.0f} m along line<extra></extra>")

  if (nrow(w)) {
    tag_lab <- function(t) paste0("Well ", t)
    aq_lab  <- ifelse(is.na(w$aquifer_id), "no aquifer assigned",
                      paste0("Aquifer ", w$aquifer_id, ifelse(is.na(w$aquifer_subtype), "", paste0(" (", w$aquifer_subtype, ")"))))
    names(aq_lab) <- w$well_tag_number
    zi <- setNames(w$z, w$well_tag_number); di <- setNames(w$dist_m, w$well_tag_number)

    # Lithology columns, one bar trace per material class
    li <- res$litho
    if (!is.null(li) && nrow(li)) {
      li <- li[li$well_tag_number %in% w$well_tag_number, ]
      k  <- as.character(li$well_tag_number)
      li$x    <- di[k]; li$base <- zi[k] - li$bottom_m; li$h <- li$bottom_m - li$top_m
      li$txt  <- sprintf("<b>%s</b> · %s<br>%.1f–%.1f m: %s<br><i>%s</i>%s", tag_lab(k), aq_lab[k], li$top_m, li$bottom_m,
                         gw_esc(dplyr::coalesce(li$lithology_raw_data, li$lithology_material, "")), li$class,
                         ifelse(grepl("water", tolower(paste(li$lithology_description, li$lithology_observation))),
                                " · water-bearing", ""))
      for (cl in intersect(names(GW_MATERIALS), unique(li$class))) {
        d <- li[li$class == cl, ]
        p <- add_trace(p, type = "bar", x = d$x, y = d$h, base = d$base, width = bw, name = cl,
                       marker = list(color = GW_MATERIALS[[cl]], line = list(color = "#555555", width = 0.5)),
                       text = d$txt, hoverinfo = "text", textposition = "none",
                       customdata = paste0("w:", d$well_tag_number), legendgroup = "litho")
      }
    }
    # Wells without a lithology log: hollow column to the well depth
    nolog <- w[!(w$well_tag_number %in% li$well_tag_number) & !is.na(w$depth_plot) & w$depth_plot > 0, ]
    if (nrow(nolog))
      p <- add_trace(p, type = "bar", x = nolog$dist_m, y = nolog$depth_plot, base = nolog$z - nolog$depth_plot,
                     width = bw, name = "No lithology log",
                     marker = list(color = "rgba(255,255,255,0.6)", line = list(color = "#888888", width = 1)),
                     text = sprintf("<b>%s</b> · %s<br>No lithology log · depth %.1f m", tag_lab(nolog$well_tag_number),
                                    aq_lab[as.character(nolog$well_tag_number)], nolog$depth_plot),
                     hoverinfo = "text", textposition = "none", customdata = paste0("w:", nolog$well_tag_number))
    # Screens (GWELLS API)
    sc <- res$screens
    if (!is.null(sc) && nrow(sc)) {
      k <- as.character(sc$well_tag_number)
      p <- add_trace(p, type = "bar", x = di[k], y = sc$bottom_m - sc$top_m, base = zi[k] - sc$bottom_m,
                     width = bw * 0.35, name = "Screen",
                     marker = list(color = "#1a1a1a", pattern = list(shape = "-", fgcolor = "white", size = 4)),
                     text = sprintf("<b>%s</b><br>Screen %.1f–%.1f m", tag_lab(k), sc$top_m, sc$bottom_m),
                     hoverinfo = "text", textposition = "none", customdata = paste0("w:", k))
    }
    # Depth to bedrock
    br <- w[!is.na(w$bedrock_m), ]
    if (nrow(br))
      p <- add_trace(p, type = "scatter", mode = "markers", x = br$dist_m, y = br$z - br$bedrock_m,
                     name = "Depth to bedrock", marker = list(symbol = "line-ew", size = 16, line = list(width = 3, color = "#000000")),
                     text = sprintf("<b>%s</b><br>Bedrock at %.1f m depth", tag_lab(br$well_tag_number), br$bedrock_m),
                     hoverinfo = "text", customdata = paste0("w:", br$well_tag_number))
    # Static water level (artesian wells flagged)
    sw <- w[!is.na(w$swl_m), ]
    if (nrow(sw))
      p <- add_trace(p, type = "scatter", mode = "markers", x = sw$dist_m, y = sw$z - sw$swl_m,
                     name = "Static water level", marker = list(symbol = "triangle-down", size = 10, color = "#1f78b4",
                                                                line = list(color = "white", width = 1)),
                     text = sprintf("<b>%s</b><br>Static water level %.1f m below ground (%.0f m)%s", tag_lab(sw$well_tag_number),
                                    sw$swl_m, sw$z - sw$swl_m, ifelse(sw$artesian_cond %in% "Y", "<br>Artesian", "")),
                     hoverinfo = "text", customdata = paste0("w:", sw$well_tag_number))
    # Well heads: hover summary; ring when pumping tests exist
    has_test <- w$well_tag_number %in% res$tests$well_tag_number
    p <- add_trace(p, type = "scatter", mode = "markers", x = w$dist_m, y = w$z, name = "Well head",
                   marker = list(size = ifelse(has_test, 10, 7), color = unname(ifelse(has_test, "#e31a1c", "#333333")),
                                 line = list(color = "white", width = 1)),
                   text = sprintf("<b>%s</b> · %s<br>%s, %s<br>Depth %s m · yield %s L/s<br>%.0f m %s of line%s<br><i>Click for details</i>",
                                  tag_lab(w$well_tag_number), aq_lab[as.character(w$well_tag_number)],
                                  gw_esc(w$well_class), gw_esc(w$intended_water_use), gw_num(w$depth_plot), gw_num(w$yield_ls, 2),
                                  abs(w$offset_m), ifelse(w$offset_m >= 0, "left", "right"),
                                  ifelse(has_test, "<br>Pumping test available", "")),
                   hoverinfo = "text", customdata = paste0("w:", w$well_tag_number))
  }

  # Mapped aquifers crossed by the line: a strip above the ground, one lane per overlap
  shapes <- list(); top <- zr[2] + pad
  aq <- res$aq
  if (!is.null(aq) && nrow(aq)) {
    aq <- aq %>% mutate(a = pmin(d0, d1), b = pmax(d0, d1)) %>% filter(b - a > 1) %>% arrange(a)
    lane_end <- numeric(); aq$lane <- NA
    for (i in seq_len(nrow(aq))) {
      l <- which(lane_end <= aq$a[i])[1]
      if (is.na(l)) { l <- length(lane_end) + 1 }
      lane_end[l] <- aq$b[i]; aq$lane[i] <- l
    }
    lane_h <- max(3, diff(zr) * 0.03)
    aq$yy <- top + pad * 0.3 + (aq$lane - 1) * lane_h * 1.4
    for (i in seq_len(nrow(aq))) {
      p <- add_trace(p, type = "scatter", mode = "lines", x = c(aq$a[i], aq$b[i]), y = rep(aq$yy[i], 2),
                     line = list(color = unname(GW_AQ_COLS[aq$material[i]]) %|NA|% "#999999", width = 8),
                     name = "Mapped aquifer", legendgroup = "aq", showlegend = i == 1, hoverinfo = "text",
                     text = sprintf("Aquifer %s%s<br>%s", aq$aquifer_id[i],
                                    ifelse(is.na(aq$name[i]), "", paste0(": ", gw_esc(aq$name[i]))), gw_esc(aq$subtype[i])))
    }
    # aquifer number on each band long enough to hold it
    lab <- aq[aq$b - aq$a > len * 0.04, ]
    if (nrow(lab))
      p <- add_text(p, x = (lab$a + lab$b) / 2, y = lab$yy, text = lab$aquifer_id, textfont = list(size = 9, color = "white"),
                    hoverinfo = "skip", showlegend = FALSE)
    top <- max(aq$yy) + lane_h
  }

  p %>%
    layout(barmode = "overlay", bargap = 0, hovermode = "closest", margin = list(t = 10),
           xaxis = list(title = "Distance along line (m)", range = c(-bw, len + bw), zeroline = FALSE),
           yaxis = list(title = "Elevation (m)", range = c(ylo, top + pad * 0.5), zeroline = FALSE),
           legend = list(orientation = "h", y = -0.2, traceorder = "normal")) %>%   # fills would reverse it
    config(displaylogo = FALSE) %>%
    event_register("plotly_click") %>%
    event_register("plotly_hover") %>%
    event_register("plotly_unhover") %>%
    # Bar widths are in metres along the line, so columns would get fatter on screen when
    # zooming in. Rescale them to the same share of the visible x range after each zoom.
    htmlwidgets::onRender("
      function(el, x, data) {
        var last = null;
        el.on('plotly_relayout', function() {
          var r = el._fullLayout.xaxis.range, span = Math.abs(r[1] - r[0]);
          if (!isFinite(span) || span === last) return;
          last = span;
          var idx = [], w = [];
          el.data.forEach(function(t, i) {
            if (t.type !== 'bar') return;
            idx.push(i); w.push(span * data.frac * (t.name === 'Screen' ? 0.35 : 1));
          });
          if (idx.length) Plotly.restyle(el, { width: w }, idx);
        });
      }", data = list(frac = bw / (len + 2 * bw)))
}

`%|NA|%` <- function(a, b) ifelse(is.na(a), b, a)

# ── Cross-section module ────────────────────────────────────────────────────

# Map button + line drawing (same interaction as the elevation profile tool, app_9):
# click to add points, click the last point again to finish, Esc to cancel.
# Sets <id>-mode while drawing (app.R skips the delineation dialog) and <id>-line when done.
gwxs_add_tool <- function(map, id = "gwxs") {
  htmlwidgets::onRender(map, "
    function(el, x, data) {
      var map = this, ns = data.ns, drawing = false, pts = [], line = null, guide = null;
      var Btn = L.Control.extend({
        options: { position: 'topleft' },
        onAdd: function() {
          var d = L.DomUtil.create('div', 'leaflet-bar');
          d.innerHTML = '<a href=\"#\" role=\"button\" title=\"Well log cross-section: click along a line, click the last point again to finish\" ' +
                        'style=\"width:auto; padding:0 8px; white-space:nowrap; font-size:12px; font-weight:bold;\">' +
                        '<i class=\"fa fa-bore-hole\" style=\"font-size:15px; margin-right:5px;\"></i>Groundwater</a>';
          L.DomEvent.disableClickPropagation(d);
          // a toggle: on while drawing or while a cross-section is open; turning it off clears everything
          L.DomEvent.on(d.firstChild, 'click', function(e) { L.DomEvent.preventDefault(e); (drawing || line) ? stop() : start(); });
          return d;
        }
      });
      var btn  = new Btn().addTo(map).getContainer().firstChild;
      var hint = L.DomUtil.create('div', '', map.getContainer());
      hint.style.cssText = 'position:absolute;bottom:48px;left:50%;transform:translateX(-50%);z-index:1000;display:none;' +
        'background:rgba(255,255,255,0.9);font:12px sans-serif;padding:3px 10px;border-radius:4px;pointer-events:none;';
      function clear() {
        if (line)  { map.removeLayer(line);  line = null; }
        if (guide) { map.removeLayer(guide); guide = null; }
        pts = [];
        refresh();
      }
      function refresh() { btn.style.background = (drawing || line) ? '#cde4f0' : ''; }
      function setMode(on, delay) {
        drawing = on; map._gwxsDrawing = on;
        map._profileDrawing = on;            // the snow tool skips clicks while this is set
        refresh();
        map.getContainer().style.cursor = on ? 'crosshair' : '';
        on ? map.doubleClickZoom.disable() : map.doubleClickZoom.enable();
        hint.style.display = on ? 'block' : 'none';
        hint.innerHTML = 'Cross-section: click to add points \\u00b7 click the last point to finish \\u00b7 Esc to cancel<br>' +
          'Wells: <span style=\"color:#e6ab02\">\\u25cf</span> unconsolidated <span style=\"color:#8c510a\">\\u25cf</span> bedrock ' +
          '<span style=\"color:#808080\">\\u25cf</span> unknown';
        setTimeout(function() { Shiny.setInputValue(ns + 'mode', drawing); }, delay || 0);
      }
      function start() { if (map._profileDrawing) return; clear(); setMode(true); }
      function stop()  {
        clear(); setMode(false);
        Shiny.setInputValue(ns + 'off', Date.now(), { priority: 'event' });   // server drops the section and the wells
      }
      // the Delineate watershed button (app_5) calls this to stop a line being drawn
      (map._toolsOff = map._toolsOff || []).push(function() { if (drawing) stop(); });
      function finish() {
        setMode(false, 500);
        if (guide) { map.removeLayer(guide); guide = null; }
        line.setStyle({ dashArray: null });
        Shiny.setInputValue(ns + 'line', { lng: pts.map(function(p) { return p.lng; }),
                                           lat: pts.map(function(p) { return p.lat; }) }, { priority: 'event' });
      }
      map.on('click', function(e) {
        if (!drawing) return;
        var last = pts[pts.length - 1];
        if (last && map.latLngToContainerPoint(last).distanceTo(e.containerPoint) < 10) {
          if (pts.length > 1) finish();
          return;
        }
        pts.push(e.latlng);
        if (!line) line = L.polyline(pts, { color: '#2166ac', weight: 3, dashArray: '6 4' }).addTo(map);
        else line.setLatLngs(pts);
      });
      map.on('mousemove', function(e) {
        if (!drawing || !pts.length) return;
        var seg = [pts[pts.length - 1], e.latlng];
        if (!guide) guide = L.polyline(seg, { color: '#2166ac', weight: 2, opacity: 0.6, dashArray: '2 4', interactive: false }).addTo(map);
        else guide.setLatLngs(seg);
      });
      document.addEventListener('keydown', function(e) { if (drawing && e.key === 'Escape') stop(); });
      window._gwxsClear = clear;               // register the handler once (see app_9)
      if (!window._gwxsHandler) {
        window._gwxsHandler = true;
        Shiny.addCustomMessageHandler('gwxs_clear', function(msg) { if (window._gwxsClear) window._gwxsClear(); });
      }
    }", data = list(ns = paste0(id, "-")))
}

gwxs_ui <- function(id) uiOutput(NS(id, "panel"))

# Every GWELLS well (lon/lat to ~1 m, aquifer material) for the map while the tool is on.
# Queried once per R process (~1 s) and shared by all sessions.
GWXS_ALL_GROUPS <- paste("gwxs_all", names(GW_WELL_COLS))   # same order as GW_WELL_COLS
gw_all_wells_cache <- new.env()
gw_all_wells <- function() {
  if (is.null(gw_all_wells_cache$w)) {
    w <- dbGetQuery(conn, "
      SELECT round(ST_X(ST_Transform(geometry, 4326))::numeric, 5)::float8 AS lon,
             round(ST_Y(ST_Transform(geometry, 4326))::numeric, 5)::float8 AS lat,
             CASE WHEN aquifer_material IN ('Unconsolidated', 'Bedrock') THEN aquifer_material ELSE 'Unknown' END AS mat
      FROM gw_gwells")
    gw_all_wells_cache$w <- st_as_sf(w, coords = c("lon", "lat"), crs = 4326)
  }
  gw_all_wells_cache$w
}

gwxs_server <- function(id, map_id = "mymap") {
  moduleServer(id, function(input, output, session) {
    ns    <- session$ns
    src   <- ns("xs")
    map   <- function() leafletProxy(map_id, session = session$rootScope())
    line  <- reactiveVal(NULL)    # sfc LINESTRING, EPSG:3005
    res   <- reactiveVal(NULL)
    sel   <- reactiveVal(NULL)    # clicked well tag

    run <- function(ln, buffer, prof = NULL) {
      r <- withProgress(message = "Building cross-section...", value = 0, {
        i <- 0
        tryCatch(gwxs_compute(ln, buffer, prof, function(d) { i <<- i + 1; setProgress(i / 6, detail = d) }),
                 error = function(e) { message("Cross-section failed: ", conditionMessage(e)); NULL })
      })
      km <- round(as.numeric(st_length(ln)) / 1000, 2)
      if (is.null(r)) {
        track_event(session, "xsection", "failed", list(km = km, buffer_m = buffer))
        showNotification("Couldn't build the cross-section for this line.", type = "error")
        return()
      }
      track_event(session, "xsection", if (is.null(prof)) "new" else "rebuffer",
                  list(km = km, buffer_m = buffer, wells = nrow(r$wells), capped = isTRUE(r$capped)))
      if (r$capped) showNotification(sprintf("More than %d wells in the buffer: showing the %d nearest the line.",
                                             GWXS_MAX_WELLS, GWXS_MAX_WELLS), type = "warning")
      if (!r$screens_ok) showNotification("GWELLS API didn't answer: screens are not shown.", type = "warning")
      sel(NULL); res(r)
      buf <- st_transform(st_buffer(ln, buffer), 4326)
      m <- map() %>% clearGroup("gwxs") %>%
        addPolygons(data = buf, group = "gwxs", color = "#2166ac", weight = 1, fillOpacity = 0.08, dashArray = "4 4")
      if (nrow(r$wells))
        m %>% addCircleMarkers(lng = r$wells$lon, lat = r$wells$lat, group = "gwxs", radius = 4, weight = 1,
                               color = "white", fillColor = "#2166ac", fillOpacity = 1,
                               label = paste("Well", r$wells$well_tag_number),
                               options = pathOptions(bubblingMouseEvents = FALSE))
    }

    observeEvent(input$line, {
      xy <- cbind(unlist(input$line$lng), unlist(input$line$lat))
      ln <- st_transform(st_sfc(st_linestring(xy), crs = 4326), 3005)
      km <- as.numeric(st_length(ln)) / 1000
      if (km > GWXS_MAX_KM) {
        showNotification(sprintf("That line is %.0f km; cross-sections are limited to %d km.", km, GWXS_MAX_KM), type = "warning")
        session$sendCustomMessage("gwxs_clear", TRUE)
        return()
      }
      line(ln)
      run(ln, buffer())
    })

    buffer <- reactive({
      b <- suppressWarnings(as.numeric(input$buffer))
      # if (length(b) != 1 || is.na(b)) 500 else min(max(b, 10), GWXS_MAX_BUFFER)
      if (length(b) != 1 || is.na(b)) 50 else min(max(b, 10), GWXS_MAX_BUFFER)
    })
    buffer_d <- debounce(buffer, 800)
    observeEvent(buffer_d(), {
      r <- res(); req(r, line())
      if (!isTRUE(all.equal(r$buffer, buffer_d()))) run(line(), buffer_d(), prof = r$prof)
    }, ignoreInit = TRUE)

    # Panel X, or the map button switched off (also Esc while drawing): drop the section,
    # its map layers and the all-wells points
    close_xs <- function() {
      res(NULL); line(NULL); sel(NULL)
      map() %>% clearGroup("gwxs") %>% clearGroup("gwxs_hover") %>% hideGroup(GWXS_ALL_GROUPS)
    }
    observeEvent(input$close, { session$sendCustomMessage("gwxs_clear", TRUE); close_xs() })
    observeEvent(input$off, close_xs())

    # All GWELLS wells as WebGL points while the tool is in use: sent to this browser once
    # (~3 MB, compressed by the websocket), then only shown / hidden. Visible while drawing
    # or while a cross-section is open.
    wells_sent <- FALSE
    observeEvent(input$mode, {
      if (isTRUE(input$mode)) {
        if (!wells_sent) {
          w <- tryCatch(gw_all_wells(), error = function(e) { message("All-wells query failed: ", conditionMessage(e)); NULL })
          if (is.null(w)) return()
          m <- map()
          for (i in rev(seq_along(GWXS_ALL_GROUPS))) {   # "Unknown" first, so it's drawn underneath
            d <- w[w$mat == names(GW_WELL_COLS)[i], ]
            if (nrow(d)) m <- leafgl::addGlPoints(m, data = d, group = GWXS_ALL_GROUPS[i],
                                                  fillColor = unname(GW_WELL_COLS[i]), fillOpacity = 0.85, radius = 5)
          }
          wells_sent <<- TRUE
        }
        map() %>% showGroup(GWXS_ALL_GROUPS)
      } else if (is.null(line())) {
        map() %>% hideGroup(GWXS_ALL_GROUPS)   # cancelled, or the line was refused
      }
    }, ignoreInit = TRUE)

    output$panel <- renderUI({
      r <- res(); req(r)
      n <- nrow(r$wells)
      n_log <- if (n) length(intersect(r$wells$well_tag_number, r$litho$well_tag_number)) else 0
      tags$div(
        style = "border:1px solid #ddd; border-radius:4px; padding:6px 10px; margin-bottom:6px;",
        tags$div(
          style = "display:flex; align-items:center; gap:14px; font-size:12px; flex-wrap:wrap;",
          tags$b(style = "font-size:14px;", "Well log cross-section"),
          tags$span(sprintf("%s m line · %d well%s within", format(round(r$len), big.mark = ","), n, if (n == 1) "" else "s")),
          tags$span(style = "display:inline-flex; align-items:center; gap:4px;",
                    tags$div(style = "width:90px; margin:0;", class = "gwxs-buffer",
                             numericInput(ns("buffer"), NULL, value = r$buffer, min = 10, max = GWXS_MAX_BUFFER, step = 50)),
                    "m of the line"),
          if (n) tags$span(sprintf("%d with lithology logs · %d with screens · %d with pumping tests", n_log,
                                   length(unique(r$screens$well_tag_number)), length(unique(r$tests$well_tag_number)))),
          if (n) downloadLink(ns("csv"), tagList(icon("download"), "CSV")),
          actionLink(ns("close"), icon("xmark"), title = "Close cross-section", style = "margin-left:auto; color:#666;")
        ),
        if (!n) tags$div(style = "padding:8px 0; color:#a94442;",
                         sprintf("No wells in the GWELLS database within %s m of this line. Increase the buffer distance or draw another line.",
                                 format(r$buffer, big.mark = ","))),
        plotlyOutput(ns("plot"), height = "520px"),
        tags$div(style = "font-size:11px; color:#777;",
                 "Columns are placed at each well's position along the line; wells off the line are projected onto it, so neighbouring columns can be far apart on the ground. ",
                 "Well-head elevation is from the DEM at the well (MRDEM-30, GLO-30 where missing), not the driller's reported elevation. ",
                 "Depths from GWELLS (converted from feet). Materials are classified from the driller's description. Red well heads have pumping test results."),
        uiOutput(ns("details"))
      )
    })

    output$plot <- renderPlotly({ r <- res(); req(r); gwxs_plot(r, source = src) })

    # Events gwxs_plot() registers, recorded up front (see plotly_events_registered())
    plotly_events_registered(session, src, c("plotly_click", "plotly_hover", "plotly_unhover"))
    observeEvent(event_data("plotly_click", source = src), {
      ev <- event_data("plotly_click", source = src); r <- res()
      cd <- unlist(ev$customdata)
      if (length(cd) && grepl("^w:", cd[[1]])) {
        sel(as.integer(sub("^w:", "", cd[[1]])))
      } else if (!is.null(r) && nrow(r$wells) && length(ev$x)) {
        # a click on the ground line (it wins "closest" near well heads): nearest column
        d <- abs(r$wells$dist_m - ev$x[[1]])
        if (min(d) < max(r$len * 0.02, 50)) sel(r$wells$well_tag_number[which.min(d)])
      }
    })
    observeEvent(event_data("plotly_hover", source = src), {
      cd <- event_data("plotly_hover", source = src)$customdata; r <- res(); req(r, length(cd))
      cd <- cd[[1]]; req(length(cd) == 1, !is.na(cd))
      pt <- if (grepl("^w:", cd)) r$wells[r$wells$well_tag_number == as.integer(sub("^w:", "", cd)), c("lon", "lat")]
            else if (grepl("^g:", cd)) r$prof[r$prof$pt == as.integer(sub("^g:", "", cd)), c("lon", "lat")]
      req(nrow(pt) > 0)
      map() %>% clearGroup("gwxs_hover") %>%
        addCircleMarkers(pt$lon[1], pt$lat[1], radius = 7, color = "white", weight = 2,
                         fillColor = "#d7301f", fillOpacity = 1, group = "gwxs_hover")
    })
    observeEvent(event_data("plotly_unhover", source = src), {
      map() %>% clearGroup("gwxs_hover")
    })

    output$details <- renderUI({
      t <- sel(); r <- res(); req(t, r)
      gwxs_details_ui(t, r)
    })

    output$csv <- downloadHandler(
      filename = function() "well_cross_section.csv",
      content  = function(file) {
        r <- res()
        w <- r$wells %>% select(-x, -y)
        li <- if (!is.null(r$litho) && nrow(r$litho)) r$litho %>% rename(litho_top_m = top_m, litho_bottom_m = bottom_m, litho_class = class)
        out <- if (!is.null(li)) left_join(w, li, by = "well_tag_number") else w
        write.csv(rename(out, ground_dem_m = z), file, row.names = FALSE)
      })
  })
}

# Details for one well (clicked in the cross-section)
gwxs_details_ui <- function(tag, r) {
  w <- r$wells[r$wells$well_tag_number == tag, ][1, ]
  if (is.na(w$well_tag_number)) return(NULL)
  kv <- function(k, v) if (!is.null(v) && length(v) && !is.na(v) && nzchar(as.character(v))) tags$tr(tags$td(style = "color:#666; padding-right:10px;", k), tags$td(v))
  dt <- function(x) if (is.na(x)) NA else format(as.Date(x), "%Y-%m-%d")
  tbl <- function(df) {
    if (is.null(df) || !nrow(df)) return(NULL)
    tags$table(class = "table table-condensed", style = "font-size:11px; margin-bottom:6px;",
               tags$thead(tags$tr(lapply(names(df), tags$th))),
               tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, ], function(v) tags$td(ifelse(is.na(v), "", as.character(v))))))))
  }
  li <- r$litho[r$litho$well_tag_number == tag, ]
  sc <- r$screens[r$screens$well_tag_number == tag, ]
  te <- r$tests[r$tests$well_tag_number == tag, ]
  tags$div(
    style = "border-top:1px solid #ddd; margin-top:6px; padding-top:6px; font-size:12px;",
    tags$div(style = "display:flex; gap:12px; align-items:baseline;",
             tags$b(style = "font-size:14px;", paste("Well", tag)),
             tags$a(href = w$well_details_url, target = "_blank", rel = "noopener", "GWELLS record"),
             tags$span(style = "color:#888;", sprintf("%.0f m along line, %.0f m %s of it", w$dist_m, abs(w$offset_m),
                                                      ifelse(w$offset_m >= 0, "left", "right")))),
    fluidRow(
      column(5,
        tags$table(style = "font-size:12px;",
          kv("Status / class", paste(w$well_status, "·", w$well_class, if (!is.na(w$well_subclass) && w$well_subclass != "Not Applicable") paste0("(", w$well_subclass, ")"))),
          kv("Intended use", w$intended_water_use),
          kv("Licence", w$licence_status),
          kv("Address", trimws(paste(w$street_address %|NA|% "", w$city %|NA|% ""))),
          kv("Completed", dt(w$construction_end_date)),
          kv("Driller", w$company_of_person_responsible),
          kv("Finished depth", if (!is.na(w$depth_m)) sprintf("%.1f m", w$depth_m)),
          kv("Total depth drilled", if (!is.na(w$total_depth_m)) sprintf("%.1f m", w$total_depth_m)),
          kv("Depth to bedrock", if (!is.na(w$bedrock_m)) sprintf("%.1f m", w$bedrock_m)),
          kv("Static water level", if (!is.na(w$swl_m)) sprintf("%.1f m below ground", w$swl_m)),
          kv("Yield", if (!is.na(w$yield_ls)) sprintf("%.2f L/s (%.0f US gpm)", w$yield_ls, w$yield_ls / GW_GPM)),
          kv("Artesian", if (w$artesian_cond %in% "Y") paste0("Yes", if (!is.na(w$artesian_flow_ls)) sprintf(", flow %.2f L/s", w$artesian_flow_ls))),
          kv("Diameter", if (!is.na(w$diameter_in)) sprintf("%.0f in", w$diameter_in)),
          kv("Surface seal depth", if (!is.na(w$seal_depth_m)) sprintf("%.1f m", w$seal_depth_m)),
          kv("Intake", w$screen_intake_method),
          kv("Aquifer", if (!is.na(w$aquifer_id)) paste0(w$aquifer_id, if (!is.na(w$aquifer_name)) paste0(" – ", w$aquifer_name), " · ", w$aquifer_subtype %|NA|% w$aquifer_material)),
          kv("Aquifer material (well)", w$aquifer_material),
          kv("Ground elevation", sprintf("%.0f m (DEM)%s", w$z, if (!is.na(w$reported_elev_m)) sprintf(" · %.0f m reported (%s)", w$reported_elev_m, w$ground_elevation_method %|NA|% "method unknown") else "")),
          kv("Observation well", if (!is.na(w$observation_well_number)) paste(w$observation_well_number, w$observation_well_status %|NA|% ""))
        )),
      column(7,
        tags$b("Lithology"),
        if (nrow(li)) tbl(data.frame(`From (m)` = round(li$top_m, 1), `To (m)` = round(li$bottom_m, 1),
                                     Description = li$lithology_raw_data, Class = li$class,
                                     Notes = trimws(paste(li$lithology_description %|NA|% "", li$lithology_observation %|NA|% "")),
                                     check.names = FALSE))
        else tags$p(style = "color:#888;", "No lithology log."),
        tags$b("Screens"),
        if (nrow(sc)) tbl(data.frame(`From (m)` = round(sc$top_m, 1), `To (m)` = round(sc$bottom_m, 1), check.names = FALSE))
        else tags$p(style = "color:#888;", if (r$screens_ok) "None recorded in GWELLS." else "GWELLS API unavailable."),
        tags$b("Pumping tests and aquifer parameters"),
        if (nrow(te)) tbl(data.frame(Date = vapply(te$pumping_test_start_date, dt, ""), Test = te$pumping_test_description,
                                     `Duration (min)` = te$pumping_test_duration, Method = te$analysis_method,
                                     `T (m²/d)` = signif(te$transmissivity, 3), `K (m/d)` = signif(te$hydraulic_conductivity, 3),
                                     S = signif(te$storativity, 3), Sy = signif(te$specific_yield, 3),
                                     `Spec. cap. (L/s/m)` = signif(te$specific_capacity, 3), Boundary = te$boundary_effect,
                                     check.names = FALSE))
        else tags$p(style = "color:#888;", "No pumping tests.")
      )
    )
  )
}

# ── Watershed summary: queries (PostGIS) ────────────────────────────────────

GW_WS_CTE <- "WITH ws AS (SELECT ST_MakeValid(ST_GeomFromText($1, 3005)) AS g) "

# Polygons clipped to the watershed: area inside it plus simplified WGS84 WKT for the map
gw_clip_sql <- function(tbl, cols) paste0(GW_WS_CTE,
  "SELECT ", cols, ", ST_Area(x.g) AS area_ws_m2, ST_Area(t.geometry) AS area_total_m2,
          ST_AsText(ST_Transform(ST_SimplifyPreserveTopology(x.g, 10), 4326)) AS wkt
   FROM ", tbl, " t CROSS JOIN ws
   CROSS JOIN LATERAL (SELECT CASE WHEN ST_CoveredBy(t.geometry, ws.g) THEN t.geometry
                                   ELSE ST_CollectionExtract(ST_Intersection(t.geometry, ws.g), 3) END AS g OFFSET 0) x
   WHERE ST_Intersects(t.geometry, ws.g) AND NOT ST_IsEmpty(x.g)")

gw_ws_query <- function(ws) {
  wkt  <- st_as_text(st_union(st_make_valid(st_geometry(st_transform(ws, 3005)))), digits = 15)
  q    <- function(sql) dbGetQuery(conn, sql, params = list(wkt))
  area <- as.numeric(sum(st_area(st_transform(ws, 3005))))

  aq <- q(gw_clip_sql("gw_aquifer", "t.aquifer_id, t.name, t.location, t.material, t.subtype, t.vulnerability,
                       t.productivity, t.demand, t.water_use, t.quality_concern, t.litho_stratographic_unit,
                       t.mapping_year, t.aquifer_details_url"))
  # Aquifers are stacked, so the covered area is the union (overall and per material)
  cover <- q(paste0(GW_WS_CTE,
    "SELECT COALESCE(t.material, 'All') AS material, ST_Area(ST_Union(ST_Intersection(t.geometry, ws.g))) AS area_m2
     FROM gw_aquifer t CROSS JOIN ws WHERE ST_Intersects(t.geometry, ws.g)
     GROUP BY ROLLUP (t.material)"))
  cover$material[is.na(cover$material)] <- "All"
  wells <- q(paste0(GW_WS_CTE,
    "SELECT t.well_tag_number, t.well_status, t.well_class, t.intended_water_use, t.licence_status,
            t.aquifer_id, t.aquifer_material, t.finished_well_depth * 0.3048 AS depth_m,
            t.bedrock_depth * 0.3048 AS bedrock_m, t.static_water_level * 0.3048 AS swl_m,
            t.yield * 0.0630902 AS yield_ls, t.artesian_cond, t.construction_end_date, t.construction_start_date,
            t.observation_well_number, t.observation_well_status, t.screen_intake_method, t.well_details_url,
            ST_X(ST_Transform(t.geometry, 4326)) AS lon, ST_Y(ST_Transform(t.geometry, 4326)) AS lat
     FROM gw_gwells t CROSS JOIN ws WHERE ST_Intersects(t.geometry, ws.g)"))
  litho <- q(paste0(GW_WS_CTE,
    "SELECT l.well_tag_number, l.lithology_from * 0.3048 AS top_m, l.lithology_to * 0.3048 AS bottom_m,
            l.lithology_material, l.lithology_raw_data, l.lithology_description
     FROM gw_lithology l CROSS JOIN ws WHERE ST_Intersects(l.geometry, ws.g)
       AND l.lithology_to > l.lithology_from"))
  if (nrow(litho)) litho$class <- gw_classify(litho$lithology_material, litho$lithology_raw_data, litho$lithology_description)
  cap <- q(gw_clip_sql("gw_capture", "t.well_capture_zone_id, t.capture_zone_id, t.well_tag_no, t.time_of_travel,
                        t.zone_method, t.well_protect_plan_report_url"))
  tests <- q(paste0(GW_WS_CTE, "SELECT ", gsub("(\\w+)", "t.\\1", GW_TEST_COLS),
                    ", ST_X(ST_Transform(t.geometry, 4326)) AS lon, ST_Y(ST_Transform(t.geometry, 4326)) AS lat
                     FROM gw_gwells_tests t CROSS JOIN ws WHERE ST_Intersects(t.geometry, ws.g)"))
  list(area_m2 = area, aq = aq, cover = cover, wells = wells, litho = litho, cap = cap, tests = tests,
       name = ws$gnis_name[1])
}

# ── Watershed summary: tables and plots ─────────────────────────────────────

gw_stat_row <- function(label, x, unit, d = 1) {
  x <- x[!is.na(x)]
  if (!length(x)) return(data.frame(Variable = label, n = 0, Min = NA, P25 = NA, Median = NA, Mean = NA, P75 = NA, Max = NA, Unit = unit))
  q <- quantile(x, c(0, 0.25, 0.5, 0.75, 1))
  data.frame(Variable = label, n = length(x), Min = round(q[1], d), P25 = round(q[2], d), Median = round(q[3], d),
             Mean = round(mean(x), d), P75 = round(q[4], d), Max = round(q[5], d), Unit = unit, row.names = NULL)
}

gw_summarise <- function(g) {
  a_km2 <- g$area_m2 / 1e6
  w  <- g$wells
  cv <- setNames(g$cover$area_m2, g$cover$material)
  pct <- function(m) if (is.na(cv[m])) 0 else 100 * cv[[m]] / g$area_m2
  yr <- as.integer(format(dplyr::coalesce(w$construction_end_date, w$construction_start_date), "%Y"))

  key <- data.frame(Metric = c(
      "Watershed area", "Mapped aquifers intersecting", "Area covered by mapped aquifers",
      "  sand and gravel aquifers", "  bedrock aquifers",
      "Wells (GWELLS)", "Well density", "Wells assigned to an aquifer", "Wells with a lithology log",
      "Water supply wells", "Artesian wells", "Observation wells (provincial network)",
      "Wells completed in bedrock", "Wells completed since 2000",
      "Well capture zones intersecting", "Wells with pumping tests"),
    Value = c(
      sprintf("%s km²", format(round(a_km2, 1), big.mark = ",")),
      nrow(g$aq),
      sprintf("%.1f%% (%s km²)", pct("All"), gw_num(cv["All"] / 1e6 %|NA|% 0, 1)),
      sprintf("%.1f%%", pct("Sand and Gravel")),
      sprintf("%.1f%%", pct("Bedrock")),
      format(nrow(w), big.mark = ","),
      sprintf("%.2f wells/km²", nrow(w) / a_km2),
      sprintf("%s (%.0f%%)", format(sum(!is.na(w$aquifer_id)), big.mark = ","), 100 * mean(!is.na(w$aquifer_id)) %|NA|% 0),
      format(length(unique(g$litho$well_tag_number)), big.mark = ","),
      format(sum(w$well_class %in% "Water Supply"), big.mark = ","),
      format(sum(w$artesian_cond %in% "Y"), big.mark = ","),
      format(sum(!is.na(w$observation_well_number)), big.mark = ","),
      format(sum(w$aquifer_material %in% "Bedrock"), big.mark = ","),
      format(sum(yr >= 2000, na.rm = TRUE), big.mark = ","),
      nrow(g$cap),
      format(length(unique(g$tests$well_tag_number)), big.mark = ",")))

  stats <- bind_rows(
    gw_stat_row("Finished well depth", w$depth_m, "m"),
    gw_stat_row("Depth to water (static level)", w$swl_m, "m below ground"),
    gw_stat_row("Depth to bedrock", w$bedrock_m, "m"),
    gw_stat_row("Yield (wells reporting > 0)", w$yield_ls[w$yield_ls > 0], "L/s", 2),
    gw_stat_row("Transmissivity", g$tests$transmissivity, "m²/day", 2),
    gw_stat_row("Hydraulic conductivity", g$tests$hydraulic_conductivity, "m/day", 3),
    gw_stat_row("Storativity", g$tests$storativity, "–", 5),
    gw_stat_row("Specific capacity", g$tests$specific_capacity, "L/s/m", 3)) %>%
    # 3 significant figures as text (renderTable would round storativity to 0.00)
    mutate(across(Min:Max, ~ ifelse(is.na(.x), NA, formatC(signif(.x, 3), format = "fg", digits = 3, big.mark = ","))))

  aq_tab <- if (nrow(g$aq)) g$aq %>%
    group_by(aquifer_id) %>%
    summarise(Name = dplyr::first(dplyr::coalesce(name, location)), Material = dplyr::first(material),
              Subtype = dplyr::first(subtype), Vulnerability = dplyr::first(vulnerability),
              Productivity = dplyr::first(productivity), Demand = dplyr::first(demand),
              area_ws = sum(area_ws_m2), area_tot = dplyr::first(area_total_m2), .groups = "drop") %>%
    mutate(`Area in watershed (km²)` = round(area_ws / 1e6, 2), `% of watershed` = round(100 * area_ws / g$area_m2, 1),
           `% of aquifer in watershed` = round(100 * pmin(1, area_ws / area_tot), 0),
           `Wells in watershed` = as.integer(table(factor(w$aquifer_id, levels = aquifer_id)))) %>%
    left_join(g$tests %>% group_by(aquifer_id) %>%
                summarise(`Median T (m²/d)` = signif(median(transmissivity, na.rm = TRUE), 3), .groups = "drop"),
              by = "aquifer_id") %>%
    arrange(-area_ws) %>% select(-area_ws, -area_tot) %>% rename(Aquifer = aquifer_id) else NULL

  cap_tab <- if (nrow(g$cap)) g$cap %>%
    transmute(`Capture zone` = capture_zone_id, `Well tag` = well_tag_no, `Time of travel` = time_of_travel,
              Method = zone_method, `Area in watershed (ha)` = round(area_ws_m2 / 1e4, 1),
              `% of zone in watershed` = round(100 * pmin(1, area_ws_m2 / area_total_m2), 0)) %>%
    arrange(`Capture zone`) else NULL

  test_tab <- if (nrow(g$tests)) g$tests %>%
    mutate(Aquifer = ifelse(is.na(aquifer_id), "Not assigned", paste0(aquifer_id, " – ", aquifer_subtype %|NA|% aquifer_material %|NA|% ""))) %>%
    group_by(Aquifer) %>%
    summarise(Tests = n(), Wells = n_distinct(well_tag_number),
              `Median T (m²/d)` = signif(median(transmissivity, na.rm = TRUE), 3),
              `Median K (m/d)` = signif(median(hydraulic_conductivity, na.rm = TRUE), 3),
              `Median S` = signif(median(storativity, na.rm = TRUE), 3),
              `Median spec. cap. (L/s/m)` = signif(median(specific_capacity, na.rm = TRUE), 3),
              Methods = paste(sort(unique(na.omit(analysis_method))), collapse = ", "), .groups = "drop") %>%
    mutate(across(starts_with("Median"), ~ ifelse(is.na(.x) | is.nan(.x), NA,
                                                  formatC(signif(.x, 3), format = "fg", digits = 3, big.mark = ",")))) %>%
    arrange(-Tests) else NULL

  list(key = key, stats = stats, aq_tab = aq_tab, cap_tab = cap_tab, test_tab = test_tab)
}

gw_plots <- function(g) {
  w <- g$wells; out <- list()
  ttl <- function(x) paste0(x, if (!is.na(g$name)) paste0(" — ", g$name) else "")

  if (nrow(g$aq)) {
    d <- g$aq %>% group_by(aquifer_id, material, subtype) %>% summarise(a = sum(area_ws_m2), .groups = "drop") %>%
      mutate(pct = 100 * a / g$area_m2, lab = paste0(aquifer_id, " · ", subtype %|NA|% "")) %>%
      arrange(pct) %>% mutate(lab = factor(lab, levels = unique(lab))) %>% tail(25)
    out$aq <- ggplot(d, aes(pct, lab, fill = material,
                            text = sprintf("Aquifer %s\n%s\n%.1f%% of watershed", aquifer_id, subtype, pct))) +
      geom_col() + scale_fill_manual(values = GW_AQ_COLS, na.value = "grey60") + theme_bw() +
      labs(x = "% of watershed area", y = NULL, fill = "Material", title = ttl("Mapped aquifers"))
  }
  if (nrow(w)) {
    d <- bind_rows(
      data.frame(var = "Finished well depth (m)", v = w$depth_m),
      data.frame(var = "Depth to water (m below ground)", v = w$swl_m),
      data.frame(var = "Depth to bedrock (m)", v = w$bedrock_m),
      data.frame(var = "Yield (L/s, log scale)", v = log10(w$yield_ls[w$yield_ls > 0]))) %>%
      filter(!is.na(v), is.finite(v)) %>%
      group_by(var) %>% filter(n() >= 5) %>% ungroup()   # a histogram of 1-4 wells says nothing
    if (nrow(d)) {
      d$var <- factor(d$var, levels = unique(d$var))
      med <- d %>% group_by(var) %>% summarise(m = median(v), n = n(), .groups = "drop")
      out$dist <- ggplot(d, aes(v)) + geom_histogram(bins = 30, fill = "steelblue", colour = "white") +
        geom_vline(data = med, aes(xintercept = m), linetype = 2) +
        facet_wrap(~var, scales = "free") + theme_bw() +
        labs(x = "Yield panel: log10(L/s); dashed line = median", y = "Wells", title = ttl("Well depth, water level, bedrock and yield"))
    }
    yr <- as.integer(format(dplyr::coalesce(w$construction_end_date, w$construction_start_date), "%Y"))
    d <- data.frame(decade = floor(yr / 10) * 10, use = forcats::fct_lump_n(factor(w$intended_water_use %|NA|% "Unknown"), 5)) %>%
      filter(!is.na(decade), decade >= 1900)
    if (nrow(d))
      out$time <- ggplot(d, aes(factor(decade), fill = use)) + geom_bar() + theme_bw() +
        scale_fill_brewer(palette = "Set2") +
        labs(x = "Decade completed", y = "Wells", fill = "Intended use", title = ttl("Wells by decade completed"))
  }
  li <- g$litho
  if (!is.null(li) && nrow(li)) {
    brk <- c(0, 5, 10, 20, 30, 50, 75, 100, 150, Inf)
    lab <- c("0–5", "5–10", "10–20", "20–30", "30–50", "50–75", "75–100", "100–150", ">150")
    # logged thickness of each class in each depth bin (intervals split at bin edges)
    d <- bind_rows(lapply(seq_len(length(brk) - 1), function(i) {
      th <- pmax(0, pmin(li$bottom_m, brk[i + 1]) - pmax(li$top_m, brk[i]))
      data.frame(bin = lab[i], class = li$class, th = th)[th > 0, ]
    })) %>% group_by(bin, class) %>% summarise(th = sum(th), .groups = "drop") %>%
      group_by(bin) %>% mutate(pct = 100 * th / sum(th), n = sum(th)) %>% ungroup() %>%
      mutate(bin = factor(bin, levels = rev(lab)), class = factor(class, levels = names(GW_MATERIALS)))
    out$litho <- ggplot(d, aes(pct, bin, fill = class, text = sprintf("%s m: %s %.0f%%", bin, class, pct))) +
      geom_col() + scale_fill_manual(values = GW_MATERIALS, drop = FALSE) + theme_bw() +
      labs(x = "% of logged thickness", y = "Depth below ground (m)", fill = NULL,
           title = ttl(sprintf("Lithology by depth (%s logged wells)", format(length(unique(li$well_tag_number)), big.mark = ","))))
  }
  te <- g$tests
  if (!is.null(te) && nrow(te)) {
    d <- bind_rows(data.frame(p = "Transmissivity (m²/day)", v = te$transmissivity, m = te$aquifer_material),
                   data.frame(p = "Hydraulic conductivity (m/day)", v = te$hydraulic_conductivity, m = te$aquifer_material),
                   data.frame(p = "Specific capacity (L/s/m)", v = te$specific_capacity, m = te$aquifer_material)) %>%
      filter(!is.na(v), v > 0) %>% mutate(m = m %|NA|% "Not recorded")
    if (nrow(d))
      out$tests <- ggplot(d, aes(m, v)) + geom_boxplot(outlier.shape = NA, fill = "grey90") +
        geom_jitter(width = 0.15, height = 0, colour = "steelblue", alpha = 0.7) +
        scale_y_log10() + facet_wrap(~p, scales = "free_y") + theme_bw() +
        labs(x = "Aquifer material (from the well record)", y = NULL, title = ttl(sprintf("Pumping tests (%d tests)", nrow(te))))
  }
  out
}

# A data frame as a ggplot page for the PDF report (the report prints ggplots only)
gw_table_page <- function(df, title, max_rows = 30) {
  if (is.null(df) || !nrow(df)) return(NULL)
  df <- head(df, max_rows)
  df[] <- lapply(df, function(x) { x <- ifelse(is.na(x), "", as.character(x)); ifelse(nchar(x) > 34, paste0(substr(x, 1, 32), "…"), x) })
  long <- data.frame(row = rep(seq_len(nrow(df)), ncol(df)), col = rep(seq_len(ncol(df)), each = nrow(df)),
                     txt = unlist(df, use.names = FALSE))
  hdr <- vapply(names(df), function(h) paste(strwrap(h, 14), collapse = "\n"), "")    # long headers on 2-3 lines
  hw  <- vapply(strsplit(hdr, "\n"), function(l) max(nchar(l)), 1)
  wid <- pmax(hw, apply(df, 2, function(x) max(nchar(x)))) + 2
  xs  <- cumsum(c(0, head(wid, -1)))
  long$x <- xs[long$col]
  # font size (mm) so the widest table still fits ~10.4 in at ~0.55 em per character
  sz <- min(2.6, 10.4 * 72 / (sum(wid) * 0.55 * ggplot2::.pt))
  ggplot(long) +
    geom_text(aes(x, -row, label = txt), hjust = 0, size = sz) +
    annotate("text", x = xs, y = 0.1, label = hdr, hjust = 0, vjust = 0, fontface = "bold", size = sz * 1.04, lineheight = 0.9) +
    geom_hline(yintercept = -0.4, linewidth = 0.3) +
    scale_x_continuous(limits = c(0, sum(wid))) + scale_y_continuous(limits = c(-max(nrow(df), 20) - 0.5, 2.2)) +
    theme_void() + labs(title = title) + theme(plot.margin = margin(15, 15, 15, 15))
}

# ── Watershed summary module ────────────────────────────────────────────────

gwws_ui <- function(id) {
  ns <- NS(id)
  sp <- function(x) withSpinner(x, color = "steelblue")
  tagList(
    br(),
    htmlOutput(ns("msg")),
    fluidRow(column(5, div(class = "table-scroll", tableOutput(ns("key")))),
             column(7, div(class = "table-scroll", tableOutput(ns("stats"))))),
    htmlOutput(ns("text_key")),
    br(),
    div(class = "table-scroll", tableOutput(ns("aq_tab"))),
    plotlyOutput(ns("plot_aq")) %>% sp(),
    htmlOutput(ns("text_aq")),
    br(),
    plotlyOutput(ns("plot_dist"), height = "550px") %>% sp(),
    htmlOutput(ns("text_dist")),
    br(),
    plotlyOutput(ns("plot_time")) %>% sp(),
    htmlOutput(ns("text_time")),
    br(),
    plotlyOutput(ns("plot_litho")) %>% sp(),
    htmlOutput(ns("text_litho")),
    br(),
    div(class = "table-scroll", tableOutput(ns("test_tab"))),
    plotlyOutput(ns("plot_tests")) %>% sp(),
    htmlOutput(ns("text_tests")),
    br(),
    div(class = "table-scroll", tableOutput(ns("cap_tab"))),
    htmlOutput(ns("text_cap")),
    br(), br()
  )
}

# Returns functions for app.R's run: run(ws) computes, add_to_map(proxy) adds the layers,
# add_to_static(gg) adds them to the report map, report() gives the PDF pages.
gwws_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    dat <- reactiveVal(NULL)   # list(g = query result, s = summary, p = plots) or list(error = ...)

    run <- function(ws) {
      r <- tryCatch({
        g <- gw_ws_query(ws)
        list(g = g, s = gw_summarise(g), p = gw_plots(g))
      }, error = function(e) { message("Groundwater module failed: ", conditionMessage(e)); list(error = conditionMessage(e)) })
      dat(r)
      invisible(r)
    }

    ok  <- reactive({ d <- dat(); req(d, is.null(d$error)); d })
    gpl <- function(p, ...) {
      if (is.null(p)) return(plotly_empty() %>% layout(title = list(text = "No data in this watershed", font = list(size = 13))))
      ggplotly(p, tooltip = if ("text" %in% names(p$mapping)) "text" else "all", ...) %>%
        config(displaylogo = FALSE)
    }

    output$msg <- renderUI({
      d <- dat(); req(d)
      if (!is.null(d$error)) return(gw_caption("<b>Groundwater:</b> the summary could not be computed (", htmltools::htmlEscape(d$error), ")."))
      if (!nrow(d$g$wells) && !nrow(d$g$aq)) gw_caption("<b>No mapped aquifers or GWELLS wells</b> were found in this watershed.")
    })
    output$key   <- renderTable(ok()$s$key, striped = TRUE, spacing = "xs")
    output$stats <- renderTable(ok()$s$stats, striped = TRUE, spacing = "xs", na = "–")
    output$text_key <- renderUI({ ok(); gw_caption(
      "<b>Groundwater summary</b> — mapped aquifers, water wells, well capture zones and pumping tests within the watershed. ",
      "Mapped aquifers overlap where they are stacked (e.g. an unconfined sand and gravel aquifer over a bedrock aquifer), so the covered ",
      "area is the union of all aquifer polygons; per-aquifer percentages can add to more than 100%. ",
      "Well counts include every well in GWELLS (any class or status, including closed and abandoned); density is wells per km² of watershed. ",
      "Depths, water levels and yields are as reported by drillers at construction, converted from feet and US gallons per minute; ",
      "static water level is a single measurement, not a long-term average. Yield statistics exclude wells reporting zero.<br>",
      "<b>Source:</b> BC Ground Water Aquifers, Groundwater Wells (GWELLS), Lithology of Ground Water Wells, ",
      "Groundwater Wells Pumping Tests and Aquifer Parameters, and Ground Water Well Capture Zones — BC Ministry of Water, Land and ",
      "Resource Stewardship, BC Data Catalogue (OGL-BC 2.0).")})

    output$aq_tab  <- renderTable({ ok()$s$aq_tab }, striped = TRUE, spacing = "xs", na = "–")
    output$plot_aq <- renderPlotly({ gpl(ok()$p$aq) })
    output$text_aq <- renderUI({ ok(); gw_caption(
      "<b>Mapped aquifers</b> intersecting the watershed, by area inside it. <i>Vulnerability</i>, <i>productivity</i> and <i>demand</i> ",
      "are the provincial aquifer classification ratings (Berardinucci & Ronneseth 2002). 'Wells in watershed' counts wells whose GWELLS record ",
      "is correlated to that aquifer; 'Median T' is the median transmissivity of pumping tests in the watershed assigned to it. ",
      "Aquifer mapping covers areas with enough well data, so unmapped parts of the watershed may still hold groundwater. ",
      "Aquifer polygons are on the main map (layer <i>GW Aquifers</i>).")})

    output$plot_dist <- renderPlotly({ gpl(ok()$p$dist) })
    output$text_dist <- renderUI({ ok(); gw_caption(
      "<b>Well depth, depth to water, depth to bedrock and yield</b> for wells in the watershed (dashed line: median). ",
      "Yield is the driller's estimate at completion, shown on a log scale. Wells are not a random sample: they cluster where people live and ",
      "where water is found, and depths are where drilling stopped, not the base of the aquifer.")})

    output$plot_time <- renderPlotly({ gpl(ok()$p$time) })
    output$text_time <- renderUI({ ok(); gw_caption(
      "<b>Wells by decade completed</b> and intended use (completion date, or start date where missing). ",
      "Reporting of wells became mandatory in BC in 2016 under the Water Sustainability Act, so older wells are under-represented.")})

    output$plot_litho <- renderPlotly({ gpl(ok()$p$litho) })
    output$text_litho <- renderUI({ ok(); gw_caption(
      "<b>Lithology by depth</b> — share of the logged thickness in each depth range by material, from driller's logs of wells in the watershed. ",
      "Materials are classified from the drillers' free-text descriptions with keyword rules (e.g. 'silty clay' → clay, ",
      "'sand and gravel' → sand & gravel, any bedrock rock type → bedrock); logs vary widely in quality. ",
      "Use the <b>Groundwater</b> tool on the map (<i class='fa fa-bore-hole'></i>) to see individual well logs along a line.")})

    output$test_tab   <- renderTable({ ok()$s$test_tab }, striped = TRUE, spacing = "xs", na = "–")
    output$plot_tests <- renderPlotly({ gpl(ok()$p$tests) })
    output$text_tests <- renderUI({ ok(); gw_caption(
      "<b>Pumping tests and aquifer parameters</b> from wells in the watershed, by assigned aquifer. T = transmissivity, K = hydraulic conductivity, ",
      "S = storativity. Values are as published in the provincial pumping test dataset and depend on the test and analysis method. ",
      "Wells with tests are on the main map (layer <i>GW Pumping Tests</i>).")})

    output$cap_tab  <- renderTable({ ok()$s$cap_tab }, striped = TRUE, spacing = "xs", na = "–")
    output$text_cap <- renderUI({ d <- ok(); gw_caption(
      if (is.null(d$s$cap_tab)) "<b>Well capture zones:</b> none intersect this watershed.<br>" else
        "<b>Well capture zones</b> — areas contributing water to a (usually community) supply well within the given time of travel, from well protection plans. ",
      "Shown on the main map (layer <i>GW Capture Zones</i>).<br><b>Source:</b> Ground Water Well Capture Zones, BC Data Catalogue.")})

    add_to_map <- function(proxy) {
      d <- isolate(dat()); if (is.null(d) || !is.null(d$error)) return(proxy)
      g <- d$g
      proxy <- proxy %>% removeControl("legend_gw")
      if (nrow(g$aq)) {
        a <- st_as_sf(g$aq, wkt = "wkt", crs = 4326)
        proxy <- proxy %>% addPolygons(data = a, group = "GW Aquifers", weight = 1, fillOpacity = 0.25,
          color = unname(GW_AQ_COLS[a$material]) %|NA|% "#999999", fillColor = unname(GW_AQ_COLS[a$material]) %|NA|% "#999999",
          label = sprintf("Aquifer %s: %s", a$aquifer_id, a$subtype %|NA|% ""),
          popup = sprintf("<b>Aquifer %s</b>%s<br>%s · %s<br>Vulnerability: %s · Productivity: %s · Demand: %s<br><a href='%s' target='_blank' rel='noopener'>Aquifer details</a>",
                          a$aquifer_id, ifelse(is.na(a$name), "", paste0(" – ", gw_esc(a$name))), gw_esc(a$material), gw_esc(a$subtype),
                          gw_esc(a$vulnerability), gw_esc(a$productivity), gw_esc(a$demand), a$aquifer_details_url))
      }
      if (nrow(g$cap)) {
        cz <- st_as_sf(g$cap, wkt = "wkt", crs = 4326)
        proxy <- proxy %>% addPolygons(data = cz, group = "GW Capture Zones", color = "#7b3294", weight = 2,
          fillOpacity = 0.1, dashArray = "4 3",
          label = sprintf("Capture zone %s (well %s, %s)", cz$capture_zone_id, cz$well_tag_no, cz$time_of_travel %|NA|% "time of travel n/a"))
      }
      w <- g$wells
      if (nrow(w)) {
        mat <- ifelse(w$aquifer_material %in% names(GW_WELL_COLS), w$aquifer_material, "Unknown")
        proxy <- proxy %>% addCircleMarkers(lng = w$lon, lat = w$lat, group = "GW Wells", radius = 3, weight = 0.5,
          color = "#333333", fillColor = unname(GW_WELL_COLS[mat]), fillOpacity = 0.9,
          clusterOptions = if (nrow(w) > 4000) markerClusterOptions(disableClusteringAtZoom = 14),
          label = sprintf("Well %s · %s · %s m deep", w$well_tag_number, w$intended_water_use %|NA|% "", gw_num(w$depth_m, 0)),
          popup = sprintf("<b>Well %s</b><br>%s · %s<br>Depth %s m · water level %s m · yield %s L/s<br>Aquifer: %s<br><a href='%s' target='_blank' rel='noopener'>GWELLS record</a>",
                          w$well_tag_number, gw_esc(w$well_class), gw_esc(w$intended_water_use), gw_num(w$depth_m), gw_num(w$swl_m),
                          gw_num(w$yield_ls, 2), ifelse(is.na(w$aquifer_id), "not assigned", w$aquifer_id), w$well_details_url),
          options = pathOptions(bubblingMouseEvents = FALSE))
      }
      te <- g$tests
      if (nrow(te)) {
        te1 <- te %>% group_by(well_tag_number) %>% summarise(lon = first(lon), lat = first(lat), n = n(),
                                                              t = median(transmissivity, na.rm = TRUE), .groups = "drop")
        proxy <- proxy %>% addCircleMarkers(lng = te1$lon, lat = te1$lat, group = "GW Pumping Tests", radius = 6,
          weight = 2, color = "#e31a1c", fill = FALSE,
          label = sprintf("Well %s: %d pumping test%s, T = %s m²/day", te1$well_tag_number, te1$n, ifelse(te1$n > 1, "s", ""), signif(te1$t, 3)),
          options = pathOptions(bubblingMouseEvents = FALSE))
      }
      proxy %>% addLegend("bottomright", layerId = "legend_gw", title = "Groundwater", opacity = 0.9,
                          colors = unname(c(GW_AQ_COLS, GW_WELL_COLS, "#7b3294", "#e31a1c")),
                          labels = c("Aquifer: sand & gravel", "Aquifer: bedrock", "Well: unconsolidated", "Well: bedrock",
                                     "Well: unknown", "Capture zone", "Pumping test"))
    }

    add_to_static <- function(gg) {
      d <- isolate(dat()); if (is.null(d) || !is.null(d$error)) return(gg)
      if (nrow(d$g$aq)) gg <- gg + geom_sf(data = st_as_sf(d$g$aq, wkt = "wkt", crs = 4326), aes(fill = material),
                                           colour = NA, alpha = 0.35, show.legend = FALSE) +
        scale_fill_manual(values = GW_AQ_COLS, na.value = "grey60")
      if (nrow(d$g$wells)) gg <- gg + geom_point(data = d$g$wells, aes(lon, lat), size = 0.4, colour = "#08306b")
      gg
    }

    report <- function() {
      d <- isolate(dat()); if (is.null(d) || !is.null(d$error)) return(NULL)
      nm <- d$g$name %|NA|% ""
      Filter(Negate(is.null), list(
        gw_table_page(d$s$key, paste("Groundwater summary —", nm)),
        gw_table_page(d$s$stats, paste("Groundwater statistics —", nm)),
        gw_table_page(if (!is.null(d$s$aq_tab)) select(d$s$aq_tab, -any_of("Name")), paste("Mapped aquifers —", nm)),
        d$p$aq, d$p$dist, d$p$time, d$p$litho,
        gw_table_page(if (!is.null(d$s$test_tab)) select(d$s$test_tab, -any_of("Methods")), paste("Pumping tests by aquifer —", nm)),
        d$p$tests,
        gw_table_page(d$s$cap_tab, paste("Well capture zones —", nm))))
    }

    list(run = run, add_to_map = add_to_map, add_to_static = add_to_static, report = report,
         clear = function() dat(NULL))
  })
}
