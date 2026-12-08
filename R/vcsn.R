# VCSN (NIWA Virtual Climate Station Network) daily data for the Rotorua
# district, as exported from the NIWA data portal (one CSV per agent and
# variable, file name "<agent>_<Var>_Rotorua District_<productId>_...csv").
#
# Each CSV has a header row of product metadata followed by one row per day:
# `validityTime` ("MM/DD/YYYY 12:00:00"), `value`, `featureId` (= VCSN agent
# number). Years are stacked newest first; days with no value are blank.
#
# Dates: `validityTime` is UTC. "01/01/2026 12:00:00" is 00:00 NZST on
# 2 Jan 2026, so the NZ date is the label + 1 day; read_vcsn_file() converts.
# With that date, the VCSN conventions (checked against hourly ERA5 at the
# lake, calibration/transient/forcing_compare/05_vcsn_vs_era5.R) are:
#   tmin        : 24 h ending 09:00 NZST on the date
#   rh09        : 09:00 NZST on the date
#   wind10, pet : 24 h starting 09:00 NZST on the date
# Using the raw label would put every variable a day early.

VCSN_VARS <- c(
  MinTemp = "tmin",   # deg C, minimum over the 24 h ending 09:00
  MaxTemp = "tmax",   # deg C (not in the first delivery)
  Rain    = "rain",   # mm (not in the first delivery)
  PET     = "pet",    # mm, Penman evaporation over the 24 h from 09:00
  RelHum  = "rh09",   # %, at 09:00
  WndSpd  = "wind10", # m/s, mean over the 24 h from 09:00, at 10 m
  Radn    = "rad",    # MJ/m2 (not in the first delivery)
  SoilM   = "soilm",
  ETmp    = "tsoil",
  VP      = "vp",
  MSLP    = "mslp"
)

#' Read one VCSN portal CSV into agent / var / date / value.
read_vcsn_file <- function(file) {
  key <- sub("^([0-9]+)_([A-Za-z]+)_.*$", "\\2", basename(file))
  var <- if (key %in% names(VCSN_VARS)) VCSN_VARS[[key]] else tolower(key)
  x <- data.table::fread(file, select = c("validityTime", "value", "featureId"),
                         colClasses = "character", showProgress = FALSE)
  x <- x[nzchar(x$validityTime) & nzchar(x$value), ]
  data.frame(
    agent = as.integer(x$featureId),
    var   = var,
    # validityTime is UTC; the NZ (UTC+12) date is the one VCSN means
    date  = as.Date(as.POSIXct(x$validityTime, tz = "UTC", format = "%m/%d/%Y %H:%M:%S"),
                    tz = "Etc/GMT-12"),
    value = as.numeric(x$value),
    file_agent = as.integer(sub("_.*$", "", basename(file))),
    stringsAsFactors = FALSE
  )
}

#' Read every VCSN CSV in `dir` (long format). Warns when the agent named in a
#' file name and the agent recorded inside it differ, and when the agent set
#' differs between variables.
read_vcsn_dir <- function(dir) {
  files <- list.files(dir, pattern = "^[0-9]+_[A-Za-z]+_.*\\.csv$", full.names = TRUE)
  if (!length(files)) stop("No VCSN CSVs in ", dir)
  x <- do.call(rbind, lapply(files, read_vcsn_file))
  bad <- unique(x[x$agent != x$file_agent, c("var", "file_agent", "agent")])
  if (nrow(bad)) warning("VCSN agent in file name differs from contents: ",
                         paste(apply(bad, 1, paste, collapse = "/"), collapse = "; "))
  x$file_agent <- NULL
  sets <- tapply(x$agent, x$var, function(a) paste(sort(unique(a)), collapse = ","))
  if (length(unique(sets)) > 1) {
    all_a <- sort(unique(x$agent))
    miss <- vapply(names(sets), function(v)
      paste(setdiff(all_a, unique(x$agent[x$var == v])), collapse = ","), "")
    warning("VCSN agent sets differ by variable; missing: ",
            paste(names(miss)[nzchar(miss)], miss[nzchar(miss)], sep = " -> ", collapse = "; "))
  }
  # duplicated agent/var/date (overlapping exports) -> keep first
  x <- x[!duplicated(x[c("agent", "var", "date")]), ]
  x[order(x$var, x$agent, x$date), ]
}

#' VCSN agent locations (sf, WGS84) for the agents present in `vcsn_daily`,
#' with distance to the lake point and whether the cell is inside the
#' catchment polygon (if given).
vcsn_agent_locations <- function(vcsn_daily, vcsn_grid_points, lake_meta,
                                 catchment = NULL) {
  ag <- sort(unique(vcsn_daily$agent))
  g <- sf::st_transform(vcsn_grid_points, 4326)
  g <- g[g$AGENT_NO %in% ag, c("AGENT_NO", "longitude", "latitude")]
  names(g)[1] <- "agent"
  miss <- setdiff(ag, g$agent)
  if (length(miss)) warning("VCSN agents without grid coordinates: ", paste(miss, collapse = ", "))
  lake <- sf::st_sfc(sf::st_point(c(lake_meta$longitude[1], lake_meta$latitude[1])), crs = 4326)
  g$dist_lake_km <- as.numeric(sf::st_distance(g, lake)) / 1000
  if (!is.null(catchment)) {
    catchment <- sf::st_transform(sf::st_union(sf::st_make_valid(catchment)), 4326)
    g$in_catchment <- lengths(sf::st_intersects(g, catchment)) > 0
  }
  rng <- stats::aggregate(date ~ agent + var, vcsn_daily, range)
  per <- do.call(rbind, lapply(split(rng, rng$agent), function(r)
    data.frame(agent = r$agent[1], vars = paste(sort(r$var), collapse = ","),
               start = as.Date(min(r$date[, 1])), end = as.Date(max(r$date[, 2])))))
  g <- merge(g, per, by = "agent")
  g[order(g$dist_lake_km), ]
}

# ---- ERA5 on the VCSN day --------------------------------------------------

# Hourly series -> daily, with the "day" defined by `window`:
#   "end09"   : 24 h ending 09:00 local on the date (NIWA convention)
#   "start09" : 24 h starting 09:00 local on the date
#   "midnight": calendar day
# `Date` is converted to fixed NZST (UTC+12) first, as VCSN uses NZST all year.
era5_vcsn_day <- function(hourly, window = c("end09", "start09", "midnight")) {
  window <- match.arg(window)
  # era5_hourly_met carries all-NA duplicate stamps (overlap of the extend
  # file); keep one complete row per hour
  hourly <- hourly[!is.na(hourly$MET_tmpair), ]
  hourly <- hourly[!duplicated(hourly$Date), ]
  t <- lubridate::with_tz(as.POSIXct(hourly$Date), "Etc/GMT-12")
  # an hourly stamp marks the end of its averaging/accumulation hour, so the
  # 24 h window (D-1 09:00, D 09:00] is "end09" for day D
  base <- as.Date(t - switch(window, midnight = 1, 9 * 3600 + 1), tz = "Etc/GMT-12")
  day <- if (window == "end09") base + 1 else base
  d <- data.table::data.table(date = day, tmpair = hourly$MET_tmpair, wnd = hourly$MET_wndspd,
                              rad = hourly$MET_radswd, rh = hourly$MET_humrel,
                              prs = hourly$MET_prsttn, rain = hourly$MET_pprain)
  out <- d[, .(tmin = min(tmpair), tmax = max(tmpair), wind10 = mean(wnd),
               rad_wm2 = mean(rad), rh_mean = mean(rh), prs = mean(prs),
               rain_m = sum(rain), n_hours = .N), by = date]
  # RH at 09:00 local: the spot value on the date itself, whatever the window
  hr <- as.integer(format(t, "%H", tz = "Etc/GMT-12"))
  rh9 <- data.table::data.table(date = as.Date(t[hr == 9], tz = "Etc/GMT-12"),
                                rh09 = hourly$MET_humrel[hr == 9])
  out <- merge(out, rh9, by = "date", all.x = TRUE)
  as.data.frame(out[n_hours == 24])
}


#' FAO-56 Penman-Monteith reference ET (mm/day) from daily ERA5 aggregates.
#' VCSN PET is NIWA's Penman (1948) estimate for short grass, so expect a
#' systematic offset; this is for timing / seasonality / variability.
fao56_et0 <- function(date, tmin, tmax, rh_mean, wind10, rad_wm2, prs_pa,
                      lat, elev) {
  tmean <- (tmin + tmax) / 2
  u2 <- wind10 * 4.87 / log(67.8 * 10 - 5.42)
  P <- prs_pa / 1000
  gamma <- 0.000665 * P
  es_f <- function(t) 0.6108 * exp(17.27 * t / (t + 237.3))
  es <- (es_f(tmin) + es_f(tmax)) / 2
  ea <- es * rh_mean / 100
  delta <- 4098 * es_f(tmean) / (tmean + 237.3)^2
  J <- as.integer(format(date, "%j"))
  phi <- lat * pi / 180
  dr <- 1 + 0.033 * cos(2 * pi * J / 365)
  dec <- 0.409 * sin(2 * pi * J / 365 - 1.39)
  ws <- acos(-tan(phi) * tan(dec))
  Ra <- 24 * 60 / pi * 0.0820 * dr * (ws * sin(phi) * sin(dec) + cos(phi) * cos(dec) * sin(ws))
  Rs <- rad_wm2 * 0.0864
  Rso <- (0.75 + 2e-5 * elev) * Ra
  Rns <- (1 - 0.23) * Rs
  Rnl <- 4.903e-9 * ((tmax + 273.16)^4 + (tmin + 273.16)^4) / 2 *
    (0.34 - 0.14 * sqrt(pmax(ea, 0))) * (1.35 * pmin(Rs / Rso, 1) - 0.35)
  Rn <- Rns - Rnl
  (0.408 * delta * Rn + gamma * 900 / (tmean + 273) * u2 * (es - ea)) /
    (delta + gamma * (1 + 0.34 * u2))
}

#' Daily VCSN at the agent(s) nearest the lake, paired with raw and
#' bias-corrected ERA5 on the same day under each day-window convention.
#' `n_agents` nearest agents are averaged (1 = the single nearest cell).
vcsn_era5_pairs <- function(vcsn_daily, vcsn_agents, era5_raw_hourly,
                            era5_corr_hourly, lake_meta, n_agents = 1) {
  near <- utils::head(vcsn_agents$agent[order(vcsn_agents$dist_lake_km)], n_agents)
  v <- vcsn_daily[vcsn_daily$agent %in% near, ]
  v <- stats::aggregate(value ~ date + var, v, mean)
  v <- stats::reshape(v, idvar = "date", timevar = "var", direction = "wide")
  names(v) <- sub("^value\\.", "", names(v))
  out <- list()
  for (src in c("raw", "corrected")) {
    h <- if (src == "raw") era5_raw_hourly else era5_corr_hourly
    ed <- lapply(c(end09 = "end09", start09 = "start09"), function(w) {
      e <- era5_vcsn_day(h, w)
      e$pet <- fao56_et0(e$date, e$tmin, e$tmax, e$rh_mean, e$wind10, e$rad_wm2,
                         e$prs, lake_meta$latitude[1], lake_meta$elevation[1])
      e$rain <- e$rain_m * 1000
      e
    })
    # "niwa": each variable on its own VCSN window (tmin ending 09:00, the rest
    # starting 09:00; rh09 is the same-date spot value in both)
    niwa <- ed$start09
    niwa$tmin <- ed$end09$tmin[match(niwa$date, ed$end09$date)]
    ed$niwa <- niwa
    for (w in names(ed)) {
      e <- ed[[w]]
      keep <- intersect(c("tmin", "tmax", "wind10", "rh09", "pet", "rain"), names(v))
      ee <- e[c("date", keep)]
      names(ee)[-1] <- paste0(keep, "_era5")
      m <- merge(v[c("date", keep)], ee, by = "date")
      long <- do.call(rbind, lapply(keep, function(k)
        data.frame(date = m$date, var = k, vcsn = m[[k]], era5 = m[[paste0(k, "_era5")]])))
      long$era5_src <- src
      long$window <- w
      out[[paste(src, w)]] <- long
    }
  }
  res <- do.call(rbind, out)
  res <- res[is.finite(res$vcsn) & is.finite(res$era5), ]
  attr(res, "agents") <- near
  rownames(res) <- NULL
  res
}

#' Summary statistics of VCSN vs ERA5 by variable, source and window.
vcsn_era5_summary <- function(pairs, period = c(1985, 2014)) {
  p <- pairs
  p$year <- as.integer(format(p$date, "%Y"))
  p$month <- as.integer(format(p$date, "%m"))
  p$period <- ifelse(p$year >= period[1] & p$year <= period[2],
                     paste0(period[1], "-", period[2]), "other")
  grp <- split(p, list(p$var, p$era5_src, p$window), drop = TRUE)
  do.call(rbind, lapply(grp, function(d) {
    an <- stats::aggregate(cbind(vcsn, era5) ~ year, d, mean)
    an <- an[table(d$year)[as.character(an$year)] > 330, ]
    mo <- stats::aggregate(cbind(vcsn, era5) ~ month, d, mean)
    data.frame(
      var = d$var[1], era5_src = d$era5_src[1], window = d$window[1],
      n_days = nrow(d), start = min(d$date), end = max(d$date),
      mean_vcsn = mean(d$vcsn), mean_era5 = mean(d$era5),
      bias = mean(d$era5 - d$vcsn), ratio = mean(d$era5) / mean(d$vcsn),
      r_daily = stats::cor(d$vcsn, d$era5),
      r_anom = { a <- d$vcsn - stats::ave(d$vcsn, d$month); b <- d$era5 - stats::ave(d$era5, d$month); stats::cor(a, b) },
      rmse = sqrt(mean((d$era5 - d$vcsn)^2)),
      sd_ratio = stats::sd(d$era5) / stats::sd(d$vcsn),
      seas_amp_vcsn = diff(range(mo$vcsn)), seas_amp_era5 = diff(range(mo$era5)),
      r_annual = if (nrow(an) > 5) stats::cor(an$vcsn, an$era5) else NA_real_,
      iav_sd_ratio = if (nrow(an) > 5) stats::sd(an$era5) / stats::sd(an$vcsn) else NA_real_,
      trend_vcsn_dec = if (nrow(an) > 10) 10 * unname(stats::coef(stats::lm(vcsn ~ year, an))[2]) else NA_real_,
      trend_era5_dec = if (nrow(an) > 10) 10 * unname(stats::coef(stats::lm(era5 ~ year, an))[2]) else NA_real_,
      p05_vcsn = unname(stats::quantile(d$vcsn, .05)), p05_era5 = unname(stats::quantile(d$era5, .05)),
      p95_vcsn = unname(stats::quantile(d$vcsn, .95)), p95_era5 = unname(stats::quantile(d$era5, .95)),
      stringsAsFactors = FALSE)
  }))
}


#' Replace the rain in an hourly met series with VCSN lake rain.
#'
#' Each 24 h window from 09:00 NZST (VCSN's rain day) is rescaled to the mean
#' VCSN total of the agents within `lake_km` of the lake point, keeping the
#' series' own hourly pattern. Where the series is dry in a window (< 0.05 mm)
#' but VCSN is not, the VCSN total is spread evenly over the window's hours;
#' windows without VCSN (outside its record) keep the original rain.
#' Stamps are hour-ending; `MET_pprain` is in m per hour (as era5_corrected_hourly).
#' Tested in calibration/transient/forcing_compare/06_vcsn_rain_lake_test.R
#' (met-source-comparison.qmd, "Lake test"). Attributes of `hourly` are kept.
replace_rain_with_vcsn <- function(hourly, vcsn_daily, vcsn_agents, lake_km = 6.5,
                                   dry_mm = 0.05) {
  cells <- vcsn_agents$agent[vcsn_agents$dist_lake_km <= lake_km]
  stopifnot(length(cells) > 0)
  vr <- vcsn_daily[vcsn_daily$var == "rain" & vcsn_daily$agent %in% cells, ]
  vr <- data.table::as.data.table(vr)[, .(v = mean(value), n = .N), by = date][n == length(cells)]
  t <- lubridate::with_tz(as.POSIXct(hourly$Date), "Etc/GMT-12")
  day <- as.Date(t - 9 * 3600 - 1, tz = "Etc/GMT-12")
  mm <- hourly$MET_pprain * 1000
  d <- data.table::data.table(i = seq_along(mm), day, mm)
  d[, `:=`(W = sum(mm, na.rm = TRUE), nh = .N), by = day]
  d[, V := vr$v[match(day, vr$date)]]
  d[, new := data.table::fifelse(is.na(V) | is.na(mm), mm,
                data.table::fifelse(W > dry_mm, mm * V / W, V / nh))]
  stopifnot(all(d$new >= 0 | is.na(d$new)))
  att <- attributes(hourly)
  hourly$MET_pprain <- d$new / 1000
  attr(hourly, "rain_source") <- list(source = "VCSN", agents = cells,
    vcsn_days = range(vr$date), note = "09:00 NZST VCSN day totals, hourly pattern of the corrected series")
  for (a in setdiff(names(att), c("names", "row.names", "class"))) attr(hourly, a) <- att[[a]]
  message(sprintf("replace_rain_with_vcsn: %d VCSN cells; %d windows rescaled, %d spread evenly, %d kept",
                  length(cells), data.table::uniqueN(d[!is.na(V) & W > dry_mm, day]),
                  data.table::uniqueN(d[!is.na(V) & W <= dry_mm, day]), data.table::uniqueN(d[is.na(V), day])))
  hourly
}
