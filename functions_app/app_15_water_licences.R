# ── Water licences ──────────────────────────────────────────────────────────
# Two Shiny modules built on the wl_* PostGIS tables (functions_sync/load_water_licences.R):
#
#   wlmap  Map button: every point of diversion with a current licence, as WebGL points
#          coloured by purpose. Clicking near one lists the licences at it.
#   wlws   "Water Allocations" section of the watershed report: licences, approvals,
#          applications, restrictions and reserves in the watershed; licensed demand by
#          month against the estimated streamflow (environmental flow needs); a searchable
#          licence table; map layers and PDF pages.
#
# Licensed quantity is the maximum a licence allows, not what is used. Demand here is the
# full licensed quantity of consumptive licences:
#   - m3/year is spread over the days of use, m3/day and m3/sec apply on each day of use;
#   - irrigation-type purposes are used April to September (183 days), the rest all year;
#   - quantity flag "M" repeats a licence's maximum for the purpose at each of its points of
#     diversion, so it is counted once per licence and purpose;
#   - rediversions are skipped (the water is already counted where it is first diverted);
#   - the source layer repeats a row for every joint holder of a licence, so rows are first
#     collapsed to one per licence, point of diversion, purpose and quantity;
#   - power, conservation, fish hatcheries and land / river improvement are non-consumptive, and storage is
#     a volume held back rather than a rate: both are reported but are not part of demand.

WL_GROUPS <- c("Water Rights", "Water Approvals", "Water Applications", "Water Restrictions", "Licensed Works")

WL_PURPOSE_COLS <- c(
  "Waterworks"               = "#1f78b4",
  "Domestic"                 = "#7fc4e8",
  "Irrigation & agriculture" = "#33a02c",
  "Industrial & commercial"  = "#6a3d9a",
  "Power"                    = "#ff7f00",
  "Storage"                  = "#b15928",
  "Conservation & other"     = "#8c8c8c",
  "Short-term approvals"     = "#e31a1c")
WL_SOURCE_COLS <- c("Surface water" = "#1f78b4", "Groundwater" = "#e6ab02")
WL_LEVEL_COLS  <- c("1" = "#4daf4a", "2" = "#f2c500", "3" = "#d95f02")
WL_NOTATION_COLS <- c("FR" = "#d7301f", "FR-EXC" = "#fc8d59", "PWS" = "#e6ab02", "OR" = "#7b3294", "AR" = "#8c510a")
# Water allocation notation types (BC Water Rights). Types not listed are shown by their code.
WL_NOTATION_TYPES <- c("FR" = "Fully recorded", "FR-EXC" = "Fully recorded, with exceptions",
                       "PWS" = "Possible water shortage", "OR" = "Office reserve")

WL_SEASON      <- 4:9      # months irrigation-type licences are used
WL_SEASON_DAYS <- 183
WL_MAP_MAX     <- 6000     # licence points drawn individually before clustering
WL_PREFS <- c("Surface water" = "sw", "Groundwater" = "gw")

# ── Helpers ─────────────────────────────────────────────────────────────────

wl_esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x)))
wl_caption <- function(...) HTML(paste0('<div class="caption-box">', ..., '</div>'))
wl_nr  <- function(x) if (is.null(x)) 0L else nrow(x)
# volumes to 3 significant figures, each value formatted on its own (format() on a vector pads decimals)
wl_vol <- function(x) ifelse(is.na(x), "–", ifelse(abs(x) >= 100, formatC(signif(x, 3), format = "f", digits = 0, big.mark = ","),
                                                   vapply(x, function(v) format(signif(v, 3), scientific = FALSE), "")))
wl_q   <- function(x) ifelse(is.na(x), "–", formatC(signif(x, 3), format = "fg", digits = 3, big.mark = ",", flag = "#") %>% sub("\\.$", "", .))
wl_date <- function(x) { d <- suppressWarnings(as.Date(x)); ifelse(is.na(d), "", format(d, "%Y-%m-%d")) }
# "Jane Doe (123456)" -> "Jane Doe": the number is the client id in the licensing system
wl_name <- function(x) trimws(sub("\\s*\\(\\d+\\)\\s*$", "", ifelse(is.na(x), "", x)))

# Purpose group from the purpose text ("03B - Irrigation: Private"). Storage first, so that
# "Stream Storage: Power" and "Conservation: Storage" are storage.
wl_purpose_group <- function(p) {
  p <- tolower(ifelse(is.na(p), "", p))
  dplyr::case_when(
    grepl("storage", p)                                                        ~ "Storage",
    grepl("power", p)                                                          ~ "Power",
    grepl("waterworks|water works|water delivery|water sales|bulk", p)         ~ "Waterworks",
    grepl("domestic", p)                                                       ~ "Domestic",
    grepl("irrigat|livestock|stock ?water|greenhouse|nursery|crop|lawn|garden|fairway|frost|aquacult|pond", p) ~ "Irrigation & agriculture",
    grepl("conserv|land improve|river improve|fish hatch|swimming|ice &|^$", p) ~ "Conservation & other",
    TRUE                                                                       ~ "Industrial & commercial")
}
# Consumptive (part of demand), non-consumptive (water stays in or returns to the stream) or storage
wl_use_class <- function(p) {
  p <- tolower(ifelse(is.na(p), "", p))
  dplyr::case_when(
    grepl("storage", p)                                         ~ "Storage",
    grepl("power|conserv|land improve|river improve|fish hatch", p) ~ "Non-consumptive",
    TRUE                                                        ~ "Consumptive")
}
wl_is_seasonal <- function(p) grepl("irrigat|lawn|garden|fairway|crop|frost", tolower(ifelse(is.na(p), "", p)))

# The licence layer has one row per joint licence holder: keep one row per licence, point of
# diversion, purpose and quantity, with the holders' names joined
wl_collapse_holders <- function(lic) {
  if (!wl_nr(lic)) return(lic)
  key  <- paste(lic$licence_number, lic$pod_number, lic$purpose_use_code, lic$quantity, lic$quantity_units, sep = "|")
  nm   <- wl_name(lic$primary_licensee_name)
  both <- tapply(nm, key, function(v) { v <- unique(v[nzchar(v)]); paste(c(head(v, 3), if (length(v) > 3) sprintf("and %d more", length(v) - 3)), collapse = "; ") })
  lic  <- lic[!duplicated(key), ]
  lic$primary_licensee_name <- unname(both[key[!duplicated(key)]])
  lic
}

# Annual volume (m3) and rate on a day of use (m3/s) from a quantity and its units
wl_rates <- function(d) {
  u    <- gsub("\\s", "", tolower(ifelse(is.na(d$units), "", d$units)))
  days <- ifelse(d$seasonal, WL_SEASON_DAYS, 365)
  d$annual_m3 <- dplyr::case_when(
    grepl("^m3/s", u)        ~ d$qty * 86400 * days,
    grepl("^m3/d", u)        ~ d$qty * days,
    grepl("^m3/y", u)        ~ d$qty,
    TRUE                     ~ NA_real_)
  d$rate_m3s <- d$annual_m3 / (days * 86400)
  d
}

WL_ITEM_COLS <- c("kind", "id", "holder", "purpose", "group", "use", "seasonal", "source", "stream",
                  "qty", "units", "priority", "annual_m3", "rate_m3s")

# One row per demand item from the licences in the watershed (see the header for the rules)
wl_licence_items <- function(lic) {
  if (!wl_nr(lic)) return(NULL)
  d <- lic %>%
    filter(licence_status %in% "Current", !(rediversion_ind %in% "Y"), !is.na(quantity), quantity > 0)
  if (!nrow(d)) return(NULL)
  d <- bind_rows(d %>% filter(!(quantity_flag %in% "M")),
                 d %>% filter(quantity_flag %in% "M") %>% distinct(licence_number, purpose_use_code, .keep_all = TRUE))
  d %>% transmute(kind = "Licence", id = licence_number, holder = wl_name(primary_licensee_name),
                  purpose = purpose_use, group = wl_purpose_group(purpose_use), use = wl_use_class(purpose_use),
                  seasonal = wl_is_seasonal(purpose_use),
                  source = ifelse(pod_subtype %in% "POD", "Surface water", "Groundwater"),
                  # groundwater licences name the aquifer by its number
                  stream = ifelse(grepl("^[0-9]+$", source_name), paste("Aquifer", source_name), source_name), qty = quantity, units = quantity_units,
                  priority = suppressWarnings(as.Date(priority_date))) %>%
    wl_rates()
}

# Current short-term use approvals (provincial, and BC Energy Regulator permits) as demand items
wl_approval_items <- function(appr, og) {
  out <- list()
  if (wl_nr(appr)) {
    a <- appr %>% mutate(qty = suppressWarnings(as.numeric(gsub(",", "", quantity)))) %>%
      filter(approval_status %in% "Current", !is.na(qty), qty > 0)
    if (nrow(a)) out$a <- a %>%
      transmute(kind = "Short-term approval", id = as.character(approval_file_number), holder = NA_character_,
                purpose = paste("Short-term use:", approval_type), group = "Short-term approvals", use = "Consumptive",
                seasonal = FALSE, source = "Surface water", stream = source, qty, units = quantity_units,
                priority = suppressWarnings(as.Date(approval_start_date))) %>% wl_rates()
  }
  if (wl_nr(og)) {
    o <- og %>% filter(is_active, !is.na(approved_volume_per_day) | !is.na(approved_total_volume))
    if (nrow(o)) out$o <- o %>%
      transmute(kind = "BCER short-term permit", id = as.character(short_term_water_use_num), holder = proponent,
                purpose = dplyr::coalesce(purpose_desc, "Oil and gas short-term use"), group = "Short-term approvals",
                use = "Consumptive", seasonal = FALSE,
                source = ifelse(grepl("well|aquifer|ground", tolower(water_source_type_desc)), "Groundwater", "Surface water"),
                stream = water_source_name,
                # the permit's total volume caps a year of pumping at the daily maximum
                annual_m3 = pmin(approved_volume_per_day * 365, approved_total_volume, na.rm = TRUE),
                qty = annual_m3, units = "m3/year", priority = suppressWarnings(as.Date(approved_start_date))) %>%
      mutate(rate_m3s = annual_m3 / (365 * 86400))
  }
  if (!length(out)) return(NULL)
  bind_rows(out) %>% filter(!is.na(annual_m3)) %>% select(all_of(WL_ITEM_COLS))
}

# Demand (m3/s) in each month by purpose group, consumptive items only
wl_monthly_demand <- function(items) {
  base <- expand.grid(month = 1:12, group = names(WL_PURPOSE_COLS), stringsAsFactors = FALSE)
  if (!wl_nr(items)) return(transform(base, m3s = 0))
  it <- items %>% filter(use == "Consumptive", !is.na(rate_m3s))
  d <- bind_rows(lapply(1:12, function(m)
    it %>% filter(!seasonal | m %in% WL_SEASON) %>% group_by(group) %>%
      summarise(m3s = sum(rate_m3s), .groups = "drop") %>% mutate(month = m)))
  base %>% left_join(d, by = c("month", "group")) %>% mutate(m3s = dplyr::coalesce(m3s, 0))
}

# ── Environmental flow needs ────────────────────────────────────────────────

# BC Environmental Flow Needs Policy (2022), Figure 1: cumulative withdrawal thresholds
# (% of the month's flow) for risk management levels 1 and 2. Above the second is level 3.
# Small streams in a flow-sensitive month have no level 1.
wl_policy_thresholds <- function(sens, small) {
  switch(sens,
         Low      = c(15, 20),
         Moderate = if (small) c(NA, 10) else c(10, 15),
         High     = if (small) c(NA, 5)  else c(5, 10))
}

# Period by period (month, week or day): flow, licensed demand, the policy's risk level and
# the Tessmann threshold.
# flow: list(mad, daily = data.frame(day, date, month, q_mean, q_low)), one row per day of the
# year. base / seasonal: demand (m3/s) of the licences used all year and of those used only in
# the WL_SEASON months.
# scenario "low" uses the 5th percentile flow for what is in the stream; flow sensitivity and
# the Tessmann threshold always come from the long-term means, as the methods define them.
# Both methods are written for monthly means; for weeks and days the same rules are applied to
# that period's mean flow (the policy allows shorter intervals, Tessmann is stretched).
wl_efn_table <- function(flow, base = 0, seasonal = 0, fish = TRUE, scenario = "mean", step = "Monthly") {
  d <- flow$daily
  d$demand <- base + seasonal * (d$month %in% WL_SEASON)
  d$period <- switch(step, Weekly = pmin(ceiling(d$day / 7), 52), Monthly = d$month, d$day)
  m <- d %>% group_by(period) %>%
    summarise(first_day = dplyr::first(date), month = dplyr::first(month),
              q_mean = mean(q_mean, na.rm = TRUE), q_low = mean(q_low, na.rm = TRUE), demand = mean(demand), .groups = "drop") %>%
    arrange(period)
  label <- switch(step, Monthly = month.abb[m$month], Weekly = paste0("Week ", m$period, " (", m$first_day, ")"), m$first_day)
  n    <- nrow(m)
  mad  <- flow$mad
  mmd  <- m$q_mean
  q    <- if (scenario == "low") m$q_low else mmd
  demand <- m$demand
  small <- mad < 10
  pct_mad <- 100 * mmd / mad
  sens <- if (!fish) rep("Low", n) else ifelse(pct_mad >= 20, "Low", ifelse(pct_mad >= 10, "Moderate", "High"))
  thr  <- t(vapply(sens, wl_policy_thresholds, numeric(2), small = small))
  pct_w <- 100 * demand / q
  level <- ifelse(!is.na(thr[, 1]) & pct_w <= thr[, 1], 1L, ifelse(pct_w <= thr[, 2], 2L, 3L))
  best  <- ifelse(is.na(thr[, 1]), 2L, 1L)                     # lowest level the period can have
  limit <- ifelse(is.na(thr[, 1]), thr[, 2], thr[, 1]) / 100 * q
  # Tessmann (1980): MMF if MMF < 40% MAF; 40% MAF if 40% MMF < 40% MAF; otherwise 40% MMF
  tess <- ifelse(mmd < 0.4 * mad, mmd, ifelse(0.4 * mmd < 0.4 * mad, 0.4 * mad, 0.4 * mmd))
  data.frame(period = m$period, label = label, month = m$month, step = step, q = q, demand = demand,
             residual = q - demand, pct_mad = pct_mad,
             sens = sens, pct_w = pct_w, level = level, best = best, t1 = thr[, 1], t2 = thr[, 2],
             limit = limit, headroom = limit - demand, tess = tess, tess_avail = q - tess - demand,
             stringsAsFactors = FALSE, row.names = NULL)
}

# Yearly totals behind the flow comparison: estimated runoff and licensed volumes, each as a
# volume, a depth over the watershed and a share of mean annual runoff.
# items: the demand items in use (consumptive ones are the demand); all_items: every licence
# item in the watershed, for the non-consumptive and storage rows.
wl_annual_table <- function(flow, items, all_items, area_m2, scenario = "mean") {
  yr      <- 365 * 86400
  runoff  <- mean(flow$daily$q_mean, na.rm = TRUE) * yr
  dry     <- mean(flow$daily$q_low, na.rm = TRUE) * yr
  vol     <- function(d, u) if (wl_nr(d)) sum(d$annual_m3[d$use == u], na.rm = TRUE) else 0
  demand  <- vol(items, "Consumptive")
  rows <- list(
    c("Estimated runoff, long-term mean", runoff),
    if (scenario == "low") c("Estimated runoff, dry conditions (5th percentile flow)", dry),
    c("Licensed consumptive demand (licences selected above)", demand),
    c("Runoff less licensed demand", (if (scenario == "low") dry else runoff) - demand),
    c("Licensed non-consumptive use (all licences)", vol(all_items, "Non-consumptive")),
    c("Licensed storage (all licences)", vol(all_items, "Storage")))
  rows <- Filter(Negate(is.null), rows)
  v <- as.numeric(vapply(rows, `[`, "", 2))
  data.frame(`Yearly total` = vapply(rows, `[`, "", 1),
             `Volume (m³/yr)` = ifelse(v < 0, paste0("short by ", wl_vol(-v)), wl_vol(v)),
             `Depth over the watershed (mm/yr)` = ifelse(v < 0, "–", wl_q(1000 * v / area_m2)),
             `% of mean runoff` = ifelse(v < 0, "–", wl_q(100 * v / runoff)),
             check.names = FALSE, stringsAsFactors = FALSE)
}

# log = TRUE: log y axis, which has no zero, so a value of zero or less (demand at or above the
# flow) is drawn on the bottom of the axis, labelled 0, instead of dropping out of the plot.
# log = FALSE: linear axis, where a negative 'flow less demand' shows as it is.
wl_efn_plot <- function(e, flow, method = "policy", scenario = "mean", name = NA, log = TRUE) {
  flow_lab <- if (scenario == "low") "Estimated flow (5th percentile)" else "Estimated flow (long-term mean)"
  thr_lab  <- if (method == "policy") "Withdrawal limit for the lowest risk level" else "Tessmann flow threshold"
  res_lab  <- "Flow less licensed demand"
  ser <- bind_rows(
    data.frame(period = e$period, label = e$label, v = e$q, s = flow_lab),
    data.frame(period = e$period, label = e$label, v = e$residual, s = res_lab),
    data.frame(period = e$period, label = e$label, v = if (method == "policy") e$limit else e$tess, s = thr_lab),
    data.frame(period = e$period, label = e$label, v = e$demand, s = "Licensed demand")) %>%
    mutate(s = factor(s, levels = unique(s)),
           text = ifelse(!is.na(v) & v <= 0 & s == res_lab,
                         sprintf("%s\n%s: none left (demand is %s m³/s more than the flow)", label, s, wl_q(-v)),
                         sprintf("%s\n%s: %s m³/s", label, s, wl_q(v))))
  pos <- ser$v[!is.na(ser$v) & ser$v > 0]
  if (!length(pos)) return(NULL)
  rng <- range(pos)
  if (log) {
    floor_v <- rng[1] / 3
    ser$v   <- ifelse(!is.na(ser$v) & ser$v > 0, ser$v, floor_v)
    ylim    <- c(floor_v, rng[2] * 2)
    brk     <- 10^(ceiling(log10(floor_v * 1.5)):floor(log10(ylim[2])))
    y_scale <- scale_y_log10(breaks = c(floor_v, brk), limits = ylim, expand = c(0, 0),
                             labels = c("0", format(brk, big.mark = ",", scientific = FALSE, drop0trailing = TRUE, trim = TRUE)))
  } else {
    ylim    <- c(min(0, ser$v, na.rm = TRUE), max(ser$v, na.rm = TRUE)) * 1.04
    y_scale <- scale_y_continuous(limits = ylim, expand = c(0, 0),
                                  labels = function(x) format(x, big.mark = ",", scientific = FALSE, drop0trailing = TRUE))
  }
  first <- !duplicated(e$month)                    # x axis: a tick where each month starts
  cols <- setNames(c("#1f78b4", "#08306b", "#33a02c", "#e31a1c"), levels(ser$s))
  ltys <- setNames(c("solid", "dashed", "dotdash", "solid"), levels(ser$s))
  p <- ggplot()
  if (method == "policy") {
    bands <- data.frame(period = e$period, level = factor(e$level, levels = 1:3))
    p <- p + geom_rect(data = bands, aes(xmin = period - 0.5, xmax = period + 0.5, ymin = ylim[1], ymax = ylim[2],
                                         fill = level), alpha = 0.22) +
      scale_fill_manual(values = WL_LEVEL_COLS, drop = FALSE, name = "Risk management level")
  }
  if (!log && ylim[1] < 0) p <- p + geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.3)
  # `text` is only for the plotly tooltip; ggplot warns that it doesn't know the aesthetic
  p <- p + suppressWarnings(geom_line(data = ser, aes(period, v, colour = s, linetype = s, group = s, text = text), linewidth = 0.8, na.rm = TRUE))
  if (nrow(e) <= 12)
    p <- p + suppressWarnings(geom_point(data = ser, aes(period, v, colour = s, text = text), size = 1.3, na.rm = TRUE))
  p + scale_colour_manual(values = cols, name = NULL) + scale_linetype_manual(values = ltys, name = NULL) +
    scale_x_continuous(breaks = e$period[first], labels = month.abb[e$month[first]], expand = c(0, 0)) +
    y_scale + theme_bw() +
    labs(x = NULL, y = if (log) "m³/s (log scale)" else "m³/s",
         title = paste0(if (method == "policy") "Streamflow and licensed demand: BC EFN Policy screening" else
                          "Streamflow and licensed demand: Tessmann threshold", if (!is.na(name)) paste0(" — ", name) else ""),
         subtitle = sprintf("%s · reference gauge %s · estimated mean annual discharge %s m³/s (%s stream)",
                            e$step[1], flow$station, wl_q(flow$mad), if (flow$mad < 10) "small" else "medium-large"))
}

# ggplotly names legend entries "(series,1)" when a layer maps more than one aesthetic, and
# repeats them for each layer: keep the series name, once
wl_clean_legend <- function(p) {
  p <- plotly::plotly_build(p)
  seen <- character()
  for (i in seq_along(p$x$data)) {
    nm <- p$x$data[[i]]$name
    if (is.null(nm)) next
    nm <- sub("^[(]([^,]*),.*[)]$", "\\1", nm)
    if (nm %in% c("1", "2", "3")) nm <- paste("Risk management level", nm)
    p$x$data[[i]]$name <- nm
    p$x$data[[i]]$legendgroup <- nm
    p$x$data[[i]]$showlegend <- isTRUE(p$x$data[[i]]$showlegend) && !(nm %in% seen)
    seen <- c(seen, nm)
  }
  p$x$layout$legend$title$text <- ""
  p
}

# The same table for the page (HTML, coloured level cells) and for the PDF / CSV (plain)
wl_efn_display <- function(e, method = "policy") {
  d <- data.frame(Period = e$label, `Flow (m³/s)` = wl_q(e$q), `Licensed demand (m³/s)` = wl_q(e$demand),
                  `Demand, % of flow` = ifelse(e$pct_w < 0.01 & e$pct_w > 0, "<0.01", wl_q(e$pct_w)),
                  check.names = FALSE, stringsAsFactors = FALSE)
  names(d)[1] <- c(Monthly = "Month", Weekly = "Week (starting)", Daily = "Day")[[e$step[1]]]
  if (method == "policy") {
    d$`Flow, % of MAD` <- round(e$pct_mad)
    d$`Flow sensitivity` <- e$sens
    d$`Level 1 / 2 limit (% of flow)` <- paste0(ifelse(is.na(e$t1), "–", e$t1), " / ", e$t2)
    d$`Risk level` <- e$level
    d$`Room below limit (m³/s)` <- ifelse(e$headroom >= 0, wl_q(e$headroom), paste0("over by ", wl_q(-e$headroom)))
  } else {
    d$`Tessmann threshold (m³/s)` <- wl_q(e$tess)
    d$`Flow less demand (m³/s)` <- ifelse(e$residual >= 0, wl_q(e$residual), paste0("short by ", wl_q(-e$residual)))
    d$`Available above threshold (m³/s)` <- ifelse(e$tess_avail > 0, wl_q(e$tess_avail), "none")
  }
  d
}
wl_efn_html <- function(e, method = "policy") {
  d <- wl_efn_display(e, method)
  cell <- function(v, col) {
    bg <- if (col == "Risk level") WL_LEVEL_COLS[[as.character(v)]] else
      if (col == "Available above threshold (m³/s)" && v == "none") "#f6c9b6" else
        if (col == "Flow less demand (m³/s)" && grepl("^short", v)) "#f6c9b6" else
        if (col == "Room below limit (m³/s)" && grepl("^over", v)) "#f6c9b6" else NULL
    tags$td(style = if (!is.null(bg)) paste0("background:", bg, "; font-weight:bold;"), v)
  }
  tags$table(class = "table table-condensed table-striped", style = "font-size:12px; width:auto;",
             tags$thead(tags$tr(lapply(names(d), tags$th))),
             tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(names(d), function(n) cell(d[i, n], n))))))
}

# ── Watershed queries (PostGIS) ─────────────────────────────────────────────

WL_WS_CTE <- "WITH ws AS (SELECT ST_MakeValid(ST_GeomFromText($1, 3005)) AS g) "
WL_LONLAT <- "ST_X(ST_Transform(t.geom, 4326)) AS lon, ST_Y(ST_Transform(t.geom, 4326)) AS lat"
WL_LIC_COLS <- "t.licence_number, t.licence_status, t.licence_status_date, t.priority_date, t.expiry_date,
                t.pod_number, t.pod_subtype, t.pod_status, t.well_tag_number, t.file_number, t.purpose_use_code,
                t.purpose_use, t.source_name, t.rediversion_ind, t.quantity, t.quantity_units, t.quantity_flag,
                t.quantity_flag_description, t.qty_diversion_max_rate, t.qty_units_diversion_max_rate,
                t.hydraulic_connectivity, t.primary_licensee_name, t.district_precinct_name"

# Lines in the watershed merged per class into one simplified WGS84 geometry for the map
wl_lines_sql <- function(tbl, class_col, tol) paste0(WL_WS_CTE,
  "SELECT ", class_col, " AS class, count(*)::int AS n, sum(ST_Length(t.geom)) / 1000 AS km,
          -- simplifying can collapse short lines, leaving a mixed collection: keep the lines only
          ST_AsText(ST_Transform(ST_Multi(ST_CollectionExtract(ST_Simplify(ST_Collect(t.geom), ", tol, "), 2)), 4326), 5) AS wkt
   FROM ", tbl, " t CROSS JOIN ws WHERE ST_Intersects(t.geom, ws.g) GROUP BY 1")

wl_ws_query <- function(ws) {
  g3005 <- st_union(st_make_valid(st_geometry(st_transform(ws, 3005))))
  wkt   <- st_as_text(g3005, digits = 15)
  area  <- as.numeric(sum(st_area(g3005)))
  tol   <- max(10, min(200, sqrt(area) / 400))          # line simplification for the map (m)
  # every table is optional: one that hasn't been synced yet leaves its part of the section empty
  q <- function(sql) tryCatch(dbGetQuery(conn, paste0(WL_WS_CTE, sql), params = list(wkt)),
                              error = function(e) { message("Water licences query failed: ", conditionMessage(e)); NULL })
  pts <- function(tbl, cols) q(paste0("SELECT ", cols, ", ", WL_LONLAT, " FROM ", tbl,
                                      " t CROSS JOIN ws WHERE ST_Intersects(t.geom, ws.g)"))
  lic <- wl_collapse_holders(pts("wl_licences", WL_LIC_COLS))
  if (is.null(lic)) stop("the wl_licences table is not in the database (run functions_sync/load_water_licences.R)")
  og <- pts("wl_og_permits", "t.short_term_water_use_num, t.pod_number, t.water_source_type_desc, t.water_source_name,
                              t.purpose_desc, t.approved_volume_per_day, t.approved_total_volume, t.approved_start_date,
                              t.approved_end_date, t.status, t.proponent")
  if (wl_nr(og)) og$is_active <- grepl("^(active|approved|issued)", tolower(og$status)) &
      (is.na(og$approved_end_date) | as.Date(og$approved_end_date) >= Sys.Date())
  list(
    area_m2 = area, name = ws$gnis_name[1], lic = lic, og = og,
    appr = pts("wl_approvals", "t.water_approval_id, t.approval_type, t.approval_file_number, t.source, t.works_description,
                                t.quantity, t.quantity_units, t.approval_status, t.approval_start_date, t.approval_expiry_date"),
    apps = q(paste0("SELECT DISTINCT ON (t.file_number, t.purpose_use, t.geom) t.application_job_number, t.file_number, t.application_status,
                            t.pod_subtype, t.purpose_use, t.primary_applicant_name, ", WL_LONLAT, "
                     FROM wl_applications t CROSS JOIN ws
                     WHERE ST_Intersects(t.geom, ws.g) AND t.application_status = 'Active Application'")),
    og_apps = pts("wl_og_applications", "t.short_term_water_use_num, t.application_status, t.purpose_desc, t.proponent"),
    notes = pts("wl_notations", "t.notation_id, t.notation_type, t.notation_description"),
    note_lines = tryCatch(dbGetQuery(conn, wl_lines_sql("wl_notation_streams", "t.primary_notation_type", tol), params = list(wkt)),
                          error = function(e) NULL),
    note_aq = q("SELECT t.aquifer_id, t.notation_id, t.notation_description FROM wl_notation_aquifers t CROSS JOIN ws
                 WHERE ST_Intersects(t.geom, ws.g)"),
    reserves = q("SELECT t.water_reserve_description AS description, t.polygon_type AS type,
                         ST_Area(ST_Intersection(ST_MakeValid(t.geom), ws.g)) / 1e6 AS km2,
                         ST_AsText(ST_Transform(ST_Multi(ST_CollectionExtract(ST_SimplifyPreserveTopology(ST_Intersection(ST_MakeValid(t.geom), ws.g), 20), 3)), 4326)) AS wkt
                  FROM wl_reserves t CROSS JOIN ws WHERE ST_Intersects(t.geom, ws.g)"),
    reservations = q("SELECT t.reservation_id, t.reservation_description FROM wl_reservations t CROSS JOIN ws
                      WHERE ST_Intersects(t.geom, ws.g)"),
    reserve_aq = q("SELECT t.reserve_id, t.water_resource_mgmt_desc AS description FROM wl_reserve_aquifers t CROSS JOIN ws
                    WHERE ST_Intersects(t.geom, ws.g)"),
    mgmt = q("SELECT t.water_resource_mgmt_desc AS description, t.source_type, count(*)::int AS n, sum(ST_Length(t.geom)) / 1000 AS km
              FROM wl_mgmt_lines t CROSS JOIN ws WHERE ST_Intersects(t.geom, ws.g) GROUP BY 1, 2
              UNION ALL
              SELECT t.water_resource_mgmt_desc, t.source_type, 1, NULL FROM wl_mgmt_points t CROSS JOIN ws
              WHERE ST_Intersects(t.geom, ws.g)"),
    orders = q("SELECT t.watershed_name, t.legislation, t.purpose_uses_affctd, t.order_status, t.order_start_date, t.order_end_date
                FROM wl_prot_orders t CROSS JOIN ws WHERE ST_Intersects(t.geom, ws.g)"),
    works = tryCatch(dbGetQuery(conn, wl_lines_sql("wl_works_lines", "'Licensed works'", tol), params = list(wkt)), error = function(e) NULL),
    precincts = q("SELECT t.district_name, t.precinct_name FROM wl_precincts t CROSS JOIN ws
                   WHERE ST_Intersects(t.geom, ws.g) ORDER BY ST_Area(ST_Intersection(ST_MakeValid(t.geom), ws.g)) DESC"),
    synced = tryCatch(dbGetQuery(conn, "SELECT synced_at FROM wl_meta WHERE table_name = 'wl_licences'")$synced_at[1], error = function(e) NA))
}

# ── Watershed summary: tables and plots ─────────────────────────────────────

wl_summarise <- function(g) {
  lic   <- g$lic
  cur   <- lic[lic$licence_status %in% "Current", ]
  items <- wl_licence_items(lic)
  short <- wl_approval_items(g$appr, g$og)
  vol <- function(d, ...) if (wl_nr(d)) sum(dplyr::filter(d, ...)$annual_m3, na.rm = TRUE) else 0
  n_cur_appr <- if (wl_nr(g$appr)) sum(g$appr$approval_status %in% "Current") else 0
  n_stu      <- wl_nr(short)
  pri  <- suppressWarnings(as.Date(cur$priority_date))
  a_km2 <- g$area_m2 / 1e6
  no_units <- if (wl_nr(items)) sum(is.na(items$annual_m3)) else 0
  prec <- if (wl_nr(g$precincts)) paste(unique(paste0(g$precincts$district_name, " / ", g$precincts$precinct_name))[1:min(3, nrow(g$precincts))], collapse = "; ") else "–"
  n_restr <- wl_nr(g$notes) + wl_nr(g$note_aq)

  key <- data.frame(Metric = c(
      "Watershed area", "Water district / precinct",
      "Current licences", "  points of diversion (surface water)", "  wells and dugouts (groundwater)",
      "Licences no longer current (cancelled, expired, abandoned...)",
      "Earliest priority date", "Licensed consumptive use, surface water", "Licensed consumptive use, groundwater",
      "  as depth over the watershed", "Licensed non-consumptive use (power, conservation...)", "Licensed storage",
      "Current approvals (short-term use and works in a stream)", "  short-term use approvals and permits with a quantity",
      "Pending licence applications", "Water allocation notations (restrictions)", "Water reserves and reservations",
      "Licensed works mapped"),
    Value = c(
      sprintf("%s km²", format(round(a_km2, 1), big.mark = ",")), prec,
      format(length(unique(cur$licence_number)), big.mark = ","),
      format(length(unique(cur$pod_number[cur$pod_subtype %in% "POD"])), big.mark = ","),
      format(length(unique(cur$pod_number[!(cur$pod_subtype %in% "POD")])), big.mark = ","),
      format(length(setdiff(unique(lic$licence_number), unique(cur$licence_number))), big.mark = ","),
      if (any(!is.na(pri))) format(min(pri, na.rm = TRUE), "%Y-%m-%d") else "–",
      paste(wl_vol(vol(items, use == "Consumptive", source == "Surface water")), "m³/yr"),
      paste(wl_vol(vol(items, use == "Consumptive", source == "Groundwater")), "m³/yr"),
      sprintf("%s mm/yr", wl_q(1000 * vol(items, use == "Consumptive") / g$area_m2)),
      paste(wl_vol(vol(items, use == "Non-consumptive")), "m³/yr"),
      paste(wl_vol(vol(items, use == "Storage")), "m³"),
      format(n_cur_appr + if (wl_nr(g$og)) sum(g$og$is_active) else 0, big.mark = ","),
      sprintf("%s (%s m³/yr)", n_stu, wl_vol(vol(short))),
      format(wl_nr(g$apps) + wl_nr(g$og_apps), big.mark = ","),
      format(n_restr, big.mark = ","),
      format(wl_nr(g$reserves) + wl_nr(g$reservations) + wl_nr(g$reserve_aq), big.mark = ","),
      if (wl_nr(g$works)) sprintf("%s km", wl_vol(sum(g$works$km))) else "0 km"),
    stringsAsFactors = FALSE)

  purpose_tab <- if (wl_nr(items)) items %>%
    group_by(`Purpose group` = group, Use = use) %>%
    summarise(Licences = n_distinct(id), `Surface water (m³/yr)` = sum(annual_m3[source == "Surface water"], na.rm = TRUE),
              `Groundwater (m³/yr)` = sum(annual_m3[source == "Groundwater"], na.rm = TRUE), .groups = "drop") %>%
    arrange(Use, -(`Surface water (m³/yr)` + `Groundwater (m³/yr)`)) %>%
    mutate(across(ends_with("(m³/yr)"), wl_vol)) else NULL

  stream_tab <- if (wl_nr(items)) items %>%
    mutate(stream = ifelse(is.na(stream) | !nzchar(stream), "(not named)", stream)) %>%
    group_by(Source = stream, Type = source) %>%
    summarise(Licences = n_distinct(id), consumptive = sum(annual_m3[use == "Consumptive"], na.rm = TRUE),
              other = sum(annual_m3[use != "Consumptive"], na.rm = TRUE),
              `Earliest priority` = if (any(!is.na(priority))) format(min(priority, na.rm = TRUE), "%Y-%m-%d") else "",
              `Main purpose` = names(sort(tapply(dplyr::coalesce(annual_m3, 0), group, sum), decreasing = TRUE))[1], .groups = "drop") %>%
    arrange(-consumptive, -other) %>%
    transmute(Source, Type, Licences, `Consumptive (m³/yr)` = wl_vol(consumptive),
              `Non-consumptive and storage (m³/yr)` = wl_vol(other), `Earliest priority`, `Main purpose`) else NULL

  holder_tab <- if (wl_nr(items)) items %>%
    filter(nzchar(holder)) %>% group_by(Licensee = holder) %>%
    summarise(Licences = n_distinct(id), consumptive = sum(annual_m3[use == "Consumptive"], na.rm = TRUE),
              other = sum(annual_m3[use != "Consumptive"], na.rm = TRUE),
              `Main purpose` = names(sort(tapply(dplyr::coalesce(annual_m3, 0), group, sum), decreasing = TRUE))[1], .groups = "drop") %>%
    arrange(-consumptive, -other) %>% head(15) %>%
    transmute(Licensee, Licences, `Consumptive (m³/yr)` = wl_vol(consumptive),
              `Non-consumptive and storage (m³/yr)` = wl_vol(other), `Main purpose`) else NULL

  # Restrictions, reserves and orders in one list
  row <- function(kind, what, detail) if (length(what)) data.frame(Kind = kind, What = what, Detail = detail, stringsAsFactors = FALSE)
  ntype <- function(x) ifelse(x %in% names(WL_NOTATION_TYPES), paste0(WL_NOTATION_TYPES[x], " (", x, ")"), x)
  restr_tab <- bind_rows(
    if (wl_nr(g$notes)) row("Allocation notation (stream)", ntype(g$notes$notation_type), g$notes$notation_description),
    if (wl_nr(g$note_aq)) row("Allocation notation (aquifer)", paste("Aquifer", g$note_aq$aquifer_id), g$note_aq$notation_description),
    if (wl_nr(g$reserves)) row("Water reserve", g$reserves$type, g$reserves$description),
    if (wl_nr(g$reservations)) row("Water reservation", g$reservations$reservation_id, g$reservations$reservation_description),
    if (wl_nr(g$reserve_aq)) row("Water reserve (aquifer)", g$reserve_aq$reserve_id, g$reserve_aq$description),
    if (wl_nr(g$mgmt)) row("Designated stream", g$mgmt$source_type,
                           paste0(trimws(gsub("\\s+", " ", g$mgmt$description)), ifelse(is.na(g$mgmt$km), "", sprintf(" (%.1f km in the watershed)", g$mgmt$km)))),
    if (wl_nr(g$orders)) row("Temporary protection order", paste(g$orders$order_status, g$orders$legislation),
                             paste0(g$orders$watershed_name, ": ", g$orders$purpose_uses_affctd, ", ", g$orders$order_start_date, " to ", g$orders$order_end_date)))
  if (!wl_nr(restr_tab)) restr_tab <- NULL
  note_len <- if (wl_nr(g$note_lines)) g$note_lines %>% transmute(Notation = ntype(class), `Stream segments` = n, `Length (km)` = round(km, 1)) %>%
    arrange(-`Length (km)`) else NULL

  list(key = key, items = items, short = short, purpose_tab = purpose_tab, stream_tab = stream_tab,
       holder_tab = holder_tab, restr_tab = restr_tab, note_len = note_len, no_units = no_units)
}

wl_plots <- function(g, s) {
  out <- list()
  ttl <- function(x) paste0(x, if (!is.na(g$name)) paste0(" — ", g$name) else "")
  it  <- bind_rows(s$items, s$short)
  if (wl_nr(it) && any(!is.na(it$annual_m3))) {
    d <- it %>% filter(!is.na(annual_m3)) %>%
      group_by(use = factor(use, levels = c("Consumptive", "Non-consumptive", "Storage")),
               group = factor(group, levels = names(WL_PURPOSE_COLS)), source) %>%
      summarise(v = sum(annual_m3), n = n_distinct(id), .groups = "drop")
    out$purpose <- ggplot(d, aes(group, v, fill = source,
                                 text = sprintf("%s · %s\n%s m³/yr\n%d licence(s) / approval(s)", group, source, wl_vol(v), n))) +
      geom_col() + facet_wrap(~use, scales = "free") + scale_fill_manual(values = WL_SOURCE_COLS) +
      scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
      theme_bw() + theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "bottom") +
      labs(x = NULL, y = NULL, fill = NULL, title = ttl("Licensed volume by purpose (m³/yr)"))
  }
  li <- s$items
  if (wl_nr(li)) {
    d <- li %>% filter(use == "Consumptive", !is.na(annual_m3), !is.na(priority)) %>%
      mutate(decade = floor(as.integer(format(priority, "%Y")) / 10) * 10,
             group = factor(group, levels = names(WL_PURPOSE_COLS))) %>%
      group_by(decade, group) %>% summarise(v = sum(annual_m3), n = n_distinct(id), .groups = "drop")
    if (nrow(d))
      out$priority <- ggplot(d, aes(factor(decade), v, fill = group,
                                    text = sprintf("%ds · %s\n%s m³/yr · %d licence(s)", decade, group, wl_vol(v), n))) +
        geom_col() + scale_fill_manual(values = WL_PURPOSE_COLS, drop = TRUE) +
        scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) + theme_bw() +
        labs(x = "Decade of priority date", y = "Licensed consumptive volume (m³/yr)", fill = "Purpose",
             title = ttl("Current licences by priority date"))
  }
  dm <- wl_monthly_demand(bind_rows(s$items, s$short))
  if (sum(dm$m3s) > 0)
    out$demand <- ggplot(dm %>% filter(m3s > 0) %>% mutate(group = factor(group, levels = names(WL_PURPOSE_COLS))),
                         aes(month, m3s, fill = group, text = sprintf("%s · %s\n%s m³/s", month.abb[month], group, wl_q(m3s)))) +
      geom_col() + scale_fill_manual(values = WL_PURPOSE_COLS, drop = TRUE) +
      scale_x_continuous(breaks = 1:12, labels = month.abb, limits = c(0.4, 12.6), expand = c(0, 0)) + theme_bw() +
      labs(x = NULL, y = "Licensed consumptive demand (m³/s)", fill = "Purpose", title = ttl("Licensed demand by month"))
  out
}

# Every licence row in the watershed, for the table and the CSV
wl_licence_table <- function(lic) {
  if (!wl_nr(lic)) return(NULL)
  # Volume (m3/yr): the quantity in one unit so rows can be ranked, converted the same way as
  # the summaries (rates over the days of use). Current licences first, largest volume on top.
  lic %>%
    mutate(qty = quantity, units = quantity_units, seasonal = wl_is_seasonal(purpose_use)) %>% wl_rates() %>%
    arrange(licence_status != "Current", dplyr::desc(dplyr::coalesce(annual_m3, -1)), priority_date) %>%
    transmute(Licence = licence_number, Status = licence_status, Licensee = wl_name(primary_licensee_name),
              `Priority date` = wl_date(priority_date), POD = pod_number,
              Source = ifelse(pod_subtype %in% "POD", "Surface water", "Groundwater"), `Source name` = source_name,
              Purpose = purpose_use, Quantity = quantity, Units = quantity_units,
              `Volume (m³/yr)` = round(annual_m3), Use = wl_use_class(purpose_use), Flag = quantity_flag,
              Rediversion = rediversion_ind, `Hydraulic connectivity` = hydraulic_connectivity,
              `Well tag` = well_tag_number, `Expiry date` = wl_date(expiry_date),
              Longitude = round(lon, 5), Latitude = round(lat, 5))
}

# Popup for the licences at one point of diversion (rows of wl_licences)
wl_pod_popup <- function(d, max_rows = 8) {
  d <- d[order(d$licence_status != "Current", d$priority_date), ]
  rows <- vapply(seq_len(min(nrow(d), max_rows)), function(i) sprintf(
    "<tr><td>%s</td><td>%s</td><td>%s</td><td style='text-align:right'>%s %s</td><td>%s</td></tr>",
    wl_esc(d$licence_number[i]), wl_esc(wl_name(d$primary_licensee_name[i])), wl_esc(sub("^\\w+ - ", "", d$purpose_use[i])),
    wl_vol(d$quantity[i]), wl_esc(d$quantity_units[i]), wl_date(d$priority_date[i])), "")
  paste0("<b>", wl_esc(d$pod_number[1]), "</b> · ", if (d$pod_subtype[1] %in% "POD") "surface water" else "groundwater",
         if (!is.na(d$source_name[1])) paste0(" · ", wl_esc(d$source_name[1])) else "",
         "<table class='wl-pop'><tr><th>Licence</th><th>Licensee</th><th>Purpose</th><th>Quantity</th><th>Priority</th></tr>",
         paste(rows, collapse = ""), "</table>",
         if (nrow(d) > max_rows) sprintf("<i>and %d more</i>", nrow(d) - max_rows) else "")
}

# WKT column to sf (WGS84), without rows whose geometry came back empty
wl_sf <- function(d) {
  x <- st_as_sf(d, wkt = "wkt", crs = 4326)
  x[!st_is_empty(x), ]
}

# ── Watershed section module ────────────────────────────────────────────────

wlws_ui <- function(id) {
  ns <- NS(id)
  sp <- function(x) withSpinner(x, color = "steelblue")
  tagList(
    tags$style(HTML(".wl-pop { font-size:11px; margin-top:4px; } .wl-pop td, .wl-pop th { padding:1px 6px 1px 0; vertical-align:top; }
                     .wl-controls .form-group, .wl-controls .checkbox { margin-bottom:2px; }
                     .wl-wide { overflow-x:auto; }")),
    br(),
    htmlOutput(ns("msg")),
    fluidRow(column(5, div(class = "wl-wide", tableOutput(ns("key")))),
             column(7, plotlyOutput(ns("plot_purpose"), height = "460px") %>% sp(),
                    div(class = "wl-wide", tableOutput(ns("purpose_tab"))))),
    htmlOutput(ns("text_key")),
    br(),
    h4("Streamflow and licensed demand (environmental flow needs)"),
    uiOutput(ns("efn_block")),
    br(),
    plotlyOutput(ns("plot_priority")) %>% sp(),
    htmlOutput(ns("text_priority")),
    br(),
    div(class = "table-scroll", tableOutput(ns("stream_tab"))),
    div(class = "table-scroll", tableOutput(ns("holder_tab"))),
    htmlOutput(ns("text_stream")),
    br(),
    div(class = "table-scroll", tableOutput(ns("restr_tab"))),
    div(class = "table-scroll", tableOutput(ns("note_len"))),
    htmlOutput(ns("text_restr")),
    br(),
    h4("All licences in the watershed"),
    downloadLink(ns("csv"), tagList(icon("download"), "Licences CSV")), HTML("&nbsp;&nbsp;"),
    downloadLink(ns("csv_efn"), tagList(icon("download"), "Flow and licensed demand CSV")),
    tags$p(style = "font-size:12px; color:#666; margin:4px 0;",
           HTML("Sorted by <b>Volume (m³/yr)</b>: each quantity converted to a yearly volume (m³/day and m³/s over 365 days, or the 183 days of
                 April to September for irrigation-type purposes), so licences in different units can be ranked. Click a column heading to sort by it.
                 A licence with flag M shows its full quantity at each of its points of diversion; the summaries above count it once.")),
    DT::DTOutput(ns("lic_table")),
    br(), br()
  )
}

# Returns functions for app.R's run: run(ws) computes, set_flow(x) hands over the monthly
# flow estimate (NULL when there is none), add_to_map(proxy) adds the layers,
# add_to_static(gg) adds them to the report map, report() gives the PDF pages.
wlws_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns   <- session$ns
    dat  <- reactiveVal(NULL)   # list(g = query result, s = summary, p = plots) or list(error = ...)
    flow <- reactiveVal(NULL)   # pred_Q_daily() result for the reference station in use
    has_flow <- reactiveVal(FALSE)

    run <- function(ws) {
      r <- tryCatch({
        g <- wl_ws_query(ws)
        s <- wl_summarise(g)
        list(g = g, s = s, p = wl_plots(g, s))
      }, error = function(e) { message("Water licence module failed: ", conditionMessage(e)); list(error = conditionMessage(e)) })
      dat(r)
      invisible(r)
    }

    ok  <- reactive({ d <- dat(); req(d, is.null(d$error)); d })
    gpl <- function(p, ...) {
      if (is.null(p)) return(plotly_empty() %>% layout(title = list(text = "No data in this watershed", font = list(size = 13))))
      wl_clean_legend(ggplotly(p, tooltip = "text", ...)) %>% config(displaylogo = FALSE)
    }
    opt <- function(x, default) if (is.null(x)) default else x

    # Demand items in use for the flow comparison, from the three checkboxes
    efn_items <- function(d, gw = FALSE, short = TRUE) {
      it <- d$s$items
      if (wl_nr(it) && !gw) it <- it[it$source == "Surface water", ]
      sh <- if (short) d$s$short
      if (wl_nr(sh) && !gw) sh <- sh[sh$source == "Surface water", ]
      bind_rows(it, sh)
    }
    efn <- function(d = ok(), f = flow(), gw = isTRUE(input$efn_gw), short = opt(input$efn_short, TRUE),
                    fish = opt(input$efn_fish, TRUE), scenario = opt(input$efn_flow, "mean"),
                    step = opt(input$efn_step, "Monthly")) {
      if (is.null(f)) return(NULL)
      it <- efn_items(d, gw, short)
      if (wl_nr(it)) it <- it[it$use == "Consumptive" & !is.na(it$rate_m3s), ]
      wl_efn_table(f, base = if (wl_nr(it)) sum(it$rate_m3s[!it$seasonal]) else 0,
                   seasonal = if (wl_nr(it)) sum(it$rate_m3s[it$seasonal]) else 0,
                   fish = fish, scenario = scenario, step = step)
    }

    efn_annual <- function(d = ok(), f = flow(), gw = isTRUE(input$efn_gw), short = opt(input$efn_short, TRUE),
                           scenario = opt(input$efn_flow, "mean")) {
      if (is.null(f)) return(NULL)
      wl_annual_table(f, efn_items(d, gw, short), d$s$items, d$g$area_m2, scenario)
    }

    output$msg <- renderUI({
      d <- dat(); req(d)
      if (!is.null(d$error)) return(wl_caption("<b>Water allocations:</b> the summary could not be computed (", htmltools::htmlEscape(d$error), ")."))
      if (!wl_nr(d$g$lic) && !wl_nr(d$g$appr)) wl_caption("<b>No water licences or approvals</b> were found in this watershed.")
    })
    # Key numbers, with the runoff estimate added when the run has one
    output$key <- renderTable({
      d <- ok(); k <- d$s$key; f <- flow()
      if (!is.null(f)) {
        runoff <- mean(f$daily$q_mean, na.rm = TRUE) * 365 * 86400
        cons   <- if (wl_nr(d$s$items)) sum(d$s$items$annual_m3[d$s$items$use == "Consumptive"], na.rm = TRUE) else 0
        k <- bind_rows(k, data.frame(
          Metric = c("Estimated mean annual runoff", "  as depth over the watershed", "Licensed consumptive use, % of mean annual runoff"),
          Value  = c(paste(wl_vol(runoff), "m³/yr"), sprintf("%s mm/yr", wl_q(1000 * runoff / d$g$area_m2)),
                     sprintf("%s%%", wl_q(100 * cons / runoff))), stringsAsFactors = FALSE))
      }
      k
    }, striped = TRUE, spacing = "xs")
    output$plot_purpose <- renderPlotly({ gpl(ok()$p$purpose) })
    output$purpose_tab  <- renderTable({ ok()$s$purpose_tab }, striped = TRUE, spacing = "xs", align = "l")
    output$text_key <- renderUI({ d <- ok(); wl_caption(
      "<b>Water licences and approvals</b> in the watershed, from the provincial water licensing system. A licence gives a right to divert, ",
      "use or store water for a purpose, with a priority date ('first in time, first in right'); one licence can have several purposes and ",
      "several points of diversion. Volumes are the <b>maximum the licences allow</b>, not measured use, which is usually lower. ",
      "Rates (m³/day, m³/s) are converted to a yearly volume over the days of use: April to September (", WL_SEASON_DAYS, " days) for irrigation, lawn and ",
      "garden, and crop purposes, all year otherwise. Where a licence's maximum for a purpose is recorded at each of its points of diversion ",
      "(quantity flag M) it is counted once; rediversions are not counted. <i>Consumptive</i> use takes water out of the stream or aquifer; ",
      "<i>non-consumptive</i> use (power, conservation, fish hatcheries, land and river improvement) passes it through or leaves it in the stream; ",
      "<i>storage</i> is the volume that may be held in a reservoir. Domestic use from a well does not need a licence and is not included. Joint holders of a licence are listed together.",
      if (d$s$no_units > 0) sprintf(" %d licence purpose(s) have a quantity in units that could not be converted and are left out of the volumes.", d$s$no_units),
      "<br><b>Source:</b> Water Rights Licences, Water Approval Points, Water Rights Applications and BC Energy Regulator short-term water use ",
      "permits, BC Data Catalogue (OGL-BC 2.0)",
      if (!is.na(d$g$synced)) paste0(", as downloaded on ", format(as.Date(d$g$synced), "%Y-%m-%d")), ". Points are on the main map.")})

    # Flow against demand. The controls depend on has_flow(), not flow(), so they keep their
    # state when another reference station is picked and only the plot and table re-render.
    output$efn_block <- renderUI({
      d <- ok()
      if (!has_flow()) return(wl_caption(
        "<b>No streamflow estimate for this run.</b> Licensed demand by month is shown below. To compare it with streamflow, ",
        "include the <i>Streamflow and Freshwater</i> module in the run (not available for a drawn area)."),
        plotlyOutput(ns("plot_demand")))
      tagList(
        div(class = "wl-controls", style = "display:flex; flex-wrap:wrap; gap:6px 28px; align-items:flex-start;",
            radioButtons(ns("efn_method"), "Method", inline = FALSE,
                         choices = c("BC EFN Policy screening" = "policy", "Tessmann threshold" = "tessmann")),
            radioButtons(ns("efn_flow"), "Flow in the stream", inline = FALSE,
                         choices = c("Long-term mean" = "mean", "Dry conditions (5th percentile)" = "low")),
            radioButtons(ns("efn_step"), "Time step", inline = FALSE, choices = c("Monthly", "Weekly", "Daily")),
            radioButtons(ns("efn_scale"), "Y axis", inline = FALSE, choices = c("Log" = "log", "Linear" = "linear")),
            div(tags$label("Demand and stream"),
                checkboxInput(ns("efn_short"), "Include short-term use approvals", TRUE),
                checkboxInput(ns("efn_gw"), "Include groundwater licences", FALSE),
                checkboxInput(ns("efn_fish"), "Fish-bearing stream (policy default)", TRUE))),
        plotlyOutput(ns("plot_efn"), height = "440px"),
        div(class = "wl-wide", tableOutput(ns("efn_annual"))),
        div(class = "wl-wide", uiOutput(ns("efn_tab"))),
        plotlyOutput(ns("plot_demand"), height = "330px"),
        htmlOutput(ns("text_efn")))
    })
    output$plot_efn <- renderPlotly({
      d <- ok(); e <- efn(d); req(e)
      gpl(wl_efn_plot(e, flow(), opt(input$efn_method, "policy"), opt(input$efn_flow, "mean"), d$g$name,
                      log = opt(input$efn_scale, "log") == "log"))
    })
    output$efn_annual <- renderTable({ a <- efn_annual(); req(a); a }, striped = TRUE, spacing = "xs", align = "lrrr")
    # 12 months in full; weeks and days in a scrolling box
    output$efn_tab <- renderUI({
      e <- efn(); req(e)
      div(style = if (nrow(e) > 12) "max-height:420px; overflow-y:auto;", wl_efn_html(e, opt(input$efn_method, "policy")))
    })
    output$plot_demand <- renderPlotly({
      d <- ok()
      it <- efn_items(d, isTRUE(input$efn_gw), opt(input$efn_short, TRUE))
      dm <- wl_monthly_demand(it)
      if (sum(dm$m3s) == 0) return(gpl(NULL))
      gpl(wl_plots(d$g, list(items = it, short = NULL))$demand)
    })
    output$text_efn <- renderUI({ f <- flow(); req(f); wl_caption(
      "<b>Streamflow and licensed demand</b> — for each month, week or day of the year, the estimated flow at the watershed outlet against the water that current ",
      "licences upstream allow to be taken. Flow is the estimate from the <i>Streamflow & Freshwater</i> tab (reference gauge ", f$station,
      " scaled to this watershed); demand is the full licensed consumptive quantity of the licences selected above. ",
      "'Flow less licensed demand' is what would be left if every licence were used in full. On the log axis, which has no zero, the line sits on the ",
      "bottom of the plot (labelled 0) when demand is as much as the flow or more; switch to the linear axis to see by how much it falls short. ",
      "Seasonal licences are counted from April 1 to September 30, so a week that straddles either date carries part of that demand. ",
      "The <b>yearly totals</b> table gives the estimated runoff and the licensed volumes for the whole year, as a volume, as a depth over the ",
      "watershed and as a share of mean annual runoff; a small yearly share can still hide months when demand is more than the flow.<br>",
      "<b>BC EFN Policy screening</b> follows the risk assessment in the provincial Environmental Flow Needs Policy (2022, Figure 1). ",
      "Each month's flow sensitivity is its long-term mean flow as a share of mean annual discharge (MAD): low at 20% or more, moderate at ",
      "10–20%, high below 10%. Cumulative withdrawals as a share of the month's flow then give risk management level 1, 2 or 3: ",
      "up to 15% / 15–20% / over 20% in a low-sensitivity month; in a moderately sensitive month up to 10% / 10–15% / over 15% for a ",
      "medium-large stream (MAD 10 m³/s or more) and up to 10% / over 10% (levels 2 and 3 only) for a small one; in a highly sensitive month ",
      "up to 5% / 5–10% / over 10% and up to 5% / over 5%. A stream that is not fish-bearing uses the low-sensitivity limits in every month. ",
      "The level describes how much scrutiny a new application would get; it is not a statement that water is or isn't available. ",
      "The policy is written for monthly means and allows shorter intervals; for the weekly and daily steps the same limits are applied to that period's mean flow.<br>",
      "<b>Tessmann threshold</b> (Tessmann 1980) is a monthly minimum flow: the mean monthly flow where that is under 40% of MAD, 40% of MAD ",
      "where 40% of the mean monthly flow is less than that, and otherwise 40% of the mean monthly flow. Water above the threshold and above ",
      "licensed demand is shown as available. Tessmann is a monthly method: at the weekly and daily steps the same rule is applied to each period's mean flow, which is a stretch of the method.<br>",
      "<b>⚠ Screening only.</b> The flow estimate is an unvalidated prototype, is not naturalized (the reference gauge may itself be affected ",
      "by upstream use) and is a long-term average for each day of the year, so no single dry year is shown (the 5th percentile option is the closest). Licensed quantity overstates actual use, ",
      "return flows and releases from storage are ignored, licences are counted for the whole watershed above the outlet, and months when a ",
      "stream is ice-covered are not treated as more sensitive, as the policy recommends. Not for regulatory or water management decisions.<br>",
      "<b>Sources:</b> Province of British Columbia, <i>Environmental Flow Needs Policy</i> (2022); Tessmann, S.A. (1980), ",
      "<i>Environmental assessment, Technical Appendix E</i>, South Dakota State University.")})

    output$plot_priority <- renderPlotly({ gpl(ok()$p$priority) })
    output$text_priority <- renderUI({ ok(); wl_caption(
      "<b>Current licences by priority date</b> — licensed consumptive volume by the decade of each licence's priority date. ",
      "In a shortage, licences with earlier priority dates are entitled to their water first, whatever the purpose.")})

    output$stream_tab <- renderTable({ ok()$s$stream_tab }, striped = TRUE, spacing = "xs", align = "l")
    output$holder_tab <- renderTable({ ok()$s$holder_tab }, striped = TRUE, spacing = "xs", align = "l")
    output$text_stream <- renderUI({ d <- ok(); req(d$s$stream_tab); wl_caption(
      "<b>Licensed volume by source and by licensee</b> — current licences grouped by the stream, lake or aquifer named on the licence, ",
      "and the 15 licensees with the largest licensed volume.")})

    output$restr_tab <- renderTable({ ok()$s$restr_tab }, striped = TRUE, spacing = "xs", align = "l")
    output$note_len  <- renderTable({ ok()$s$note_len }, striped = TRUE, spacing = "xs", align = "l")
    output$text_restr <- renderUI({ d <- ok(); wl_caption(
      if (is.null(d$s$restr_tab)) "<b>Restrictions and reserves:</b> no water allocation notations, reserves, designated streams or protection orders were found in this watershed.<br>" else paste0(
        "<b>Restrictions and reserves</b> — <i>water allocation notations</i> are flags water officers put on a stream or aquifer where ",
        "water is short, e.g. fully recorded (no more water for some or all purposes) or possible water shortage; the second table gives the length of stream ",
        "carrying each type. <i>Reserves</i> and <i>reservations</i> set water aside by order in council (for treaty nations, hydro power, fish). ",
        "<i>Designated streams</i> are sensitive streams and protected rivers. <i>Temporary protection orders</i> restricted use during past droughts.<br>"),
      "<b>Source:</b> Water Allocation Notations, Water Reserves, Water Resource Management Streams and Temporary Protection Orders, BC Data Catalogue.")})

    output$lic_table <- DT::renderDT({
      t <- wl_licence_table(ok()$g$lic); req(t)
      DT::datatable(t, rownames = FALSE, filter = "top", class = "compact stripe",
                    options = list(pageLength = 15, scrollX = TRUE, dom = "ftip", order = list())) %>%   # keep the ranked order
        DT::formatRound("Volume (m³/yr)", digits = 0, mark = ",")
    })
    output$csv <- downloadHandler(
      filename = function() "water_licences.csv",
      content  = function(file) {
        track_event(session, "export", "water_licences_csv")
        write.csv(wl_licence_table(ok()$g$lic), file, row.names = FALSE, na = "")
      })
    output$csv_efn <- downloadHandler(
      filename = function() "flow_and_licensed_demand.csv",
      content  = function(file) {
        track_event(session, "export", "water_efn_csv")
        e <- efn()
        out <- if (is.null(e)) wl_monthly_demand(efn_items(ok())) %>% mutate(month = month.abb[month]) %>%
          tidyr::pivot_wider(names_from = group, values_from = m3s) else
            e %>% transmute(time_step = step, period = label, flow_m3s = q, licensed_demand_m3s = demand, flow_less_demand_m3s = residual,
                            flow_pct_of_mad = pct_mad, flow_sensitivity = sens, demand_pct_of_flow = pct_w, efn_policy_risk_level = level,
                            policy_level1_limit_pct = t1, policy_level2_limit_pct = t2, tessmann_threshold_m3s = tess,
                            available_above_tessmann_m3s = pmax(tess_avail, 0))
        write.csv(out, file, row.names = FALSE, na = "")
      })

    add_to_map <- function(proxy) {
      d <- isolate(dat()); if (is.null(d) || !is.null(d$error)) return(proxy)
      g <- d$g
      proxy <- proxy %>% removeControl("legend_wl")
      leg <- character()
      wk <- if (wl_nr(g$works)) wl_sf(g$works)
      if (wl_nr(wk)) {
        proxy <- proxy %>% addPolylines(data = wk, group = "Licensed Works",
                                        color = "#555555", weight = 1.5, dashArray = "3 3", label = "Licensed works (ditch, pipe, penstock...)")
      }
      nl <- if (wl_nr(g$note_lines)) wl_sf(g$note_lines)
      if (wl_nr(nl)) {
        col <- unname(WL_NOTATION_COLS[nl$class]); col[is.na(col)] <- "#666666"
        proxy <- proxy %>% addPolylines(data = nl, group = "Water Restrictions", color = col, weight = 2.5, opacity = 0.8,
                                        label = sprintf("Allocation notation: %s", ifelse(nl$class %in% names(WL_NOTATION_TYPES), WL_NOTATION_TYPES[nl$class], nl$class)))
      }
      if (wl_nr(g$reserves)) {
        rs <- wl_sf(g$reserves)
        if (nrow(rs)) proxy <- proxy %>% addPolygons(data = rs, group = "Water Restrictions", color = "#7b3294", weight = 1.5,
                                                     fillOpacity = 0.12, label = paste("Water reserve:", rs$description))
      }
      if (wl_nr(g$notes))
        proxy <- proxy %>% addCircleMarkers(lng = g$notes$lon, lat = g$notes$lat, group = "Water Restrictions", radius = 5, weight = 2,
                                            color = "#d7301f", fill = FALSE, label = g$notes$notation_description,
                                            options = pathOptions(bubblingMouseEvents = FALSE))
      apps <- g$apps
      if (wl_nr(apps))
        proxy <- proxy %>% addCircleMarkers(lng = apps$lon, lat = apps$lat, group = "Water Applications", radius = 5, weight = 2,
                                            color = "#000000", fillColor = "#ffffff", fillOpacity = 1,
                                            label = sprintf("Application %s: %s", apps$file_number, sub("^\\w+ - ", "", apps$purpose_use)),
                                            popup = sprintf("<b>Licence application</b> %s<br>%s<br>%s<br>Applicant: %s", wl_esc(apps$file_number),
                                                            wl_esc(apps$application_status), wl_esc(apps$purpose_use), wl_esc(wl_name(apps$primary_applicant_name))),
                                            options = pathOptions(bubblingMouseEvents = FALSE))
      ap <- if (wl_nr(g$appr)) g$appr[g$appr$approval_status %in% "Current", ]
      if (wl_nr(ap))
        proxy <- proxy %>% addCircleMarkers(lng = ap$lon, lat = ap$lat, group = "Water Approvals", radius = 4, weight = 1, color = "#333333",
                                            fillColor = WL_PURPOSE_COLS[["Short-term approvals"]], fillOpacity = 0.9,
                                            label = sprintf("Approval %s: %s", ap$approval_type, dplyr::coalesce(ap$source, "")),
                                            popup = sprintf("<b>Water approval</b> %s (%s)<br>Source: %s<br>Works: %s<br>Quantity: %s %s<br>%s to %s",
                                                            wl_esc(ap$approval_file_number), wl_esc(ap$approval_type), wl_esc(ap$source), wl_esc(ap$works_description),
                                                            wl_esc(ap$quantity), wl_esc(ap$quantity_units), wl_date(ap$approval_start_date), wl_date(ap$approval_expiry_date)),
                                            options = pathOptions(bubblingMouseEvents = FALSE))
      og <- if (wl_nr(g$og)) g$og[g$og$is_active, ]
      if (wl_nr(og))
        proxy <- proxy %>% addCircleMarkers(lng = og$lon, lat = og$lat, group = "Water Approvals", radius = 4, weight = 1, color = "#333333",
                                            fillColor = "#fb9a99", fillOpacity = 0.9,
                                            label = sprintf("BCER short-term permit %s", og$short_term_water_use_num),
                                            popup = sprintf("<b>BCER short-term water use permit</b> %s<br>%s<br>Source: %s (%s)<br>Up to %s m³/day, %s m³ in total<br>%s to %s",
                                                            wl_esc(og$short_term_water_use_num), wl_esc(og$proponent), wl_esc(og$water_source_name), wl_esc(og$water_source_type_desc),
                                                            wl_vol(og$approved_volume_per_day), wl_vol(og$approved_total_volume), wl_date(og$approved_start_date), wl_date(og$approved_end_date)),
                                            options = pathOptions(bubblingMouseEvents = FALSE))
      cur <- g$lic[g$lic$licence_status %in% "Current", ]
      if (nrow(cur)) {
        # one marker per point of diversion, coloured by the purpose with the largest quantity there
        cur$grp <- wl_purpose_group(cur$purpose_use)
        pods <- split(cur, cur$pod_number)
        pd <- data.frame(pod = names(pods), lon = vapply(pods, function(x) x$lon[1], 1), lat = vapply(pods, function(x) x$lat[1], 1),
                         grp = vapply(pods, function(x) x$grp[which.max(dplyr::coalesce(x$quantity, 0))], ""),
                         n = vapply(pods, function(x) length(unique(x$licence_number)), 1L),
                         popup = if (length(pods) <= WL_MAP_MAX) vapply(pods, wl_pod_popup, "") else NA_character_, stringsAsFactors = FALSE)
        proxy <- proxy %>% addCircleMarkers(lng = pd$lon, lat = pd$lat, group = "Water Rights", radius = 5, weight = 1, color = "#222222",
                                            fillColor = unname(WL_PURPOSE_COLS[pd$grp]), fillOpacity = 0.9,
                                            clusterOptions = if (nrow(pd) > WL_MAP_MAX) markerClusterOptions(disableClusteringAtZoom = 13),
                                            label = sprintf("%s · %s · %d licence%s", pd$pod, pd$grp, pd$n, ifelse(pd$n == 1, "", "s")),
                                            popup = if (nrow(pd) <= WL_MAP_MAX) pd$popup,
                                            popupOptions = popupOptions(maxWidth = 520),
                                            options = pathOptions(bubblingMouseEvents = FALSE))
        leg <- intersect(names(WL_PURPOSE_COLS), unique(pd$grp))
      }
      cols <- unname(WL_PURPOSE_COLS[leg]); labs <- paste("Licence:", leg)
      if (wl_nr(ap) || wl_nr(og)) { cols <- c(cols, WL_PURPOSE_COLS[["Short-term approvals"]]); labs <- c(labs, "Approval") }
      if (wl_nr(apps))            { cols <- c(cols, "#ffffff"); labs <- c(labs, "Application") }
      if (wl_nr(g$note_lines))    { k <- intersect(names(WL_NOTATION_COLS), g$note_lines$class)
                                    cols <- c(cols, unname(WL_NOTATION_COLS[k])); labs <- c(labs, paste("Notation:", WL_NOTATION_TYPES[k])) }
      if (length(cols)) proxy <- proxy %>% addLegend("bottomleft", layerId = "legend_wl", title = "Water allocations",
                                                     colors = cols, labels = labs, opacity = 0.9)
      proxy
    }

    add_to_static <- function(gg) {
      d <- isolate(dat()); if (is.null(d) || !is.null(d$error)) return(gg)
      cur <- d$g$lic[d$g$lic$licence_status %in% "Current", ]
      ap  <- if (wl_nr(d$g$appr)) d$g$appr[d$g$appr$approval_status %in% "Current", ]
      if (wl_nr(cur)) gg <- gg + geom_point(data = cur, aes(lon, lat), colour = "red", size = 1.2, shape = 16)
      if (wl_nr(ap))  gg <- gg + geom_point(data = ap, aes(lon, lat), colour = "blue", size = 1.2, shape = 16)
      gg
    }

    # PDF pages: the flow comparison uses the options currently chosen in the tab
    report <- function() {
      d <- isolate(dat()); if (is.null(d) || !is.null(d$error)) return(NULL)
      nm <- if (is.na(d$g$name)) "" else d$g$name
      f  <- isolate(flow())
      method <- isolate(opt(input$efn_method, "policy")); scen <- isolate(opt(input$efn_flow, "mean"))
      e  <- isolate(efn(d, f))
      Filter(Negate(is.null), list(
        gw_table_page(d$s$key, paste("Water allocations —", nm)),
        d$p$purpose,
        gw_table_page(d$s$purpose_tab, paste("Licensed water by purpose —", nm)),
        if (!is.null(e)) wl_efn_plot(e, f, method, scen, d$g$name, log = isolate(opt(input$efn_scale, "log")) == "log"),
        if (!is.null(e)) gw_table_page(isolate(efn_annual(d, f)), paste("Yearly runoff and licensed volumes —", nm)),
        # the table page for months and weeks; 365 days don't fit a page (they are in the CSV)
        if (!is.null(e) && nrow(e) <= 52) gw_table_page(wl_efn_display(e, method), max_rows = 52,
                                       title = paste0("Streamflow and licensed demand (", if (method == "policy") "BC EFN Policy screening" else "Tessmann threshold",
                                              if (scen == "low") ", 5th percentile flow" else ", long-term mean flow", ") — ", nm)),
        d$p$demand, d$p$priority,
        gw_table_page(d$s$stream_tab, paste("Licensed volume by source —", nm)),
        gw_table_page(d$s$restr_tab, paste("Restrictions and reserves —", nm))))
    }

    list(run = run, set_flow = function(x) { flow(x); has_flow(!is.null(x)) }, add_to_map = add_to_map, add_to_static = add_to_static,
         report = report, clear = function() { dat(NULL); flow(NULL); has_flow(FALSE) })
  })
}

# ── Province-wide map tool ──────────────────────────────────────────────────

WLMAP_GROUPS <- paste("wlmap", names(WL_PURPOSE_COLS)[1:7])    # same order as WL_PURPOSE_COLS

# One point per point of diversion with a current licence (lon/lat to ~1 m), with the purpose
# group of its largest quantity. Queried once per R process and shared by all sessions.
wl_all_pods_cache <- new.env()
wl_all_pods <- function() {
  if (is.null(wl_all_pods_cache$p)) {
    p <- dbGetQuery(conn, "
      SELECT DISTINCT ON (pod_number) pod_number, purpose_use,
             round(ST_X(ST_Transform(geom, 4326))::numeric, 5)::float8 AS lon,
             round(ST_Y(ST_Transform(geom, 4326))::numeric, 5)::float8 AS lat
      FROM wl_licences WHERE licence_status = 'Current'
      ORDER BY pod_number, quantity DESC NULLS LAST")
    p$grp <- wl_purpose_group(p$purpose_use)
    wl_all_pods_cache$p <- st_as_sf(p[, c("lon", "lat", "grp")], coords = c("lon", "lat"), crs = 4326)
  }
  wl_all_pods_cache$p
}

# Map button: a toggle. Sets <id>-mode while on (app.R skips the delineation dialog) and
# sends <id>-click (lat, lng, zoom) for each map click.
wlmap_add_tool <- function(map, id = "wlmap") {
  htmlwidgets::onRender(map, "
    function(el, x, data) {
      var map = this, ns = data.ns, on = false;
      var Btn = L.Control.extend({
        options: { position: 'topleft' },
        onAdd: function() {
          var d = L.DomUtil.create('div', 'leaflet-bar');
          d.innerHTML = '<a href=\"#\" role=\"button\" title=\"Water licences: show every licensed point of diversion in BC, click one for its licences\" ' +
                        'style=\"width:auto; padding:0 8px; white-space:nowrap; font-size:12px; font-weight:bold;\">' +
                        '<i class=\"fa fa-faucet-drip\" style=\"font-size:14px; margin-right:5px;\"></i>Water licences</a>';
          L.DomEvent.disableClickPropagation(d);
          L.DomEvent.on(d.firstChild, 'click', function(e) { L.DomEvent.preventDefault(e); set(!on); });
          return d;
        }
      });
      var btn = new Btn().addTo(map).getContainer().firstChild;
      function set(v) {
        if (v && map._profileDrawing) return;        // another tool is drawing
        on = v; map._wlmapOn = v;
        btn.style.background = on ? '#cde4f0' : '';
        Shiny.setInputValue(ns + 'mode', on);
      }
      // the Delineate watershed button (app_5) calls this to switch the tool off
      (map._toolsOff = map._toolsOff || []).push(function() { if (on) set(false); });
      map.on('click', function(e) {
        if (!on || map._profileDrawing) return;
        Shiny.setInputValue(ns + 'click', { lat: e.latlng.lat, lng: e.latlng.lng, zoom: map.getZoom() }, { priority: 'event' });
      });
    }", data = list(ns = paste0(id, "-")))
}

wlmap_server <- function(id, map_id = "mymap") {
  moduleServer(id, function(input, output, session) {
    map  <- function() leafletProxy(map_id, session = session$rootScope())
    sent <- FALSE
    observeEvent(input$mode, {
      if (isTRUE(input$mode)) {
        if (!sent) {
          p <- tryCatch(wl_all_pods(), error = function(e) { message("All-licences query failed: ", conditionMessage(e)); NULL })
          if (is.null(p)) {
            showNotification("Water licence points are not available (the wl_licences table is missing).", type = "error")
            return()
          }
          m <- map()
          for (i in rev(seq_along(WLMAP_GROUPS))) {   # largest groups last, so waterworks and domestic sit on top
            d <- p[p$grp == names(WL_PURPOSE_COLS)[i], ]
            if (nrow(d)) m <- leafgl::addGlPoints(m, data = d, group = WLMAP_GROUPS[i],
                                                  fillColor = unname(WL_PURPOSE_COLS[i]), fillOpacity = 0.85, radius = 6)
          }
          sent <<- TRUE
        }
        map() %>% showGroup(WLMAP_GROUPS) %>%
          addLegend("bottomleft", layerId = "legend_wlmap", title = "Water licences (click a point)",
                    colors = unname(WL_PURPOSE_COLS[1:7]), labels = names(WL_PURPOSE_COLS)[1:7], opacity = 0.9)
      } else {
        map() %>% hideGroup(WLMAP_GROUPS) %>% clearGroup("wlmap_popup") %>% removeControl("legend_wlmap")
      }
    }, ignoreInit = TRUE)

    # A click: the licences at the nearest point of diversion within ~10 screen pixels
    observeEvent(input$click, {
      cl <- input$click
      r  <- 10 * 156543.03 * cos(cl$lat * pi / 180) / 2^cl$zoom
      d <- tryCatch(dbGetQuery(conn, paste0("
        WITH p AS (SELECT ST_Transform(ST_SetSRID(ST_MakePoint($1, $2), 4326), 3005) AS g)
        SELECT ", WL_LIC_COLS, ", ", WL_LONLAT, ", ST_Distance(t.geom, p.g) AS d
        FROM wl_licences t CROSS JOIN p
        WHERE ST_DWithin(t.geom, p.g, $3) AND t.licence_status = 'Current'
        ORDER BY d LIMIT 300"), params = list(cl$lng, cl$lat, r)), error = function(e) NULL)
      map() %>% clearGroup("wlmap_popup")
      if (!wl_nr(d)) return()
      d <- wl_collapse_holders(d[d$pod_number == d$pod_number[1], ])
      track_event(session, "wlmap", "pod", list(licences = length(unique(d$licence_number))))
      map() %>% addPopups(d$lon[1], d$lat[1], wl_pod_popup(d, 12), group = "wlmap_popup",
                          options = popupOptions(maxWidth = 560, closeOnClick = FALSE))
    })
  })
}
