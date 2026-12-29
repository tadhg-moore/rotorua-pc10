#' Climate change summarised the way the MfE / NIWA climate data portal shows it
#'
#' The portal (climatedata.environment.govt.nz; website/cmip6-nz-data-background.qmd)
#' reports change per GCM for a comparison base period (1986-2005 or
#' 1995-2014), a scenario (SSP1-2.6, SSP2-4.5, SSP3-7.0), a 20-year future
#' period (2021-2040, 2041-2060, 2080-2099) and a season (annual, spring,
#' summer, autumn, winter). This summary does the same from our cropped GCM
#' files, so our inputs can be checked against the portal's maps, and adds the
#' run's own reporting periods (2027-2056, 2041-2070, 2055-2084).
#'
#' It summarises the GCM climate only. Lake and catchment results are reported
#' as scenario minus control over the same periods and seasons.
#'
#' Seasons are by calendar month (summer = Dec, Jan, Feb of the same calendar
#' year), each month weighted equally. Change: tas in degC, hurs in percentage
#' points, pr, PETsrad, rsds and sfcWind in % of the base value.

#' Reporting periods: the portal's three (20-year) and the runs' three (30-year, overlapping; decision Dec 30 2026)
PORTAL_PERIODS <- list(
  portal = list(`2021-2040` = 2021:2040, `2041-2060` = 2041:2060, `2080-2099` = 2080:2099),
  run    = list(`2027-2056` = 2027:2056, `2041-2070` = 2041:2070, `2055-2084` = 2055:2084))

#' Portal base periods
PORTAL_BASELINES <- list(`1986-2005` = 1986:2005, `1995-2014` = 1995:2014)

#' Southern Hemisphere seasons by month
PORTAL_SEASON <- c("Summer", "Summer", "Autumn", "Autumn", "Autumn", "Winter",
                   "Winter", "Winter", "Spring", "Spring", "Spring", "Summer")

#' Year and month of each time step in a 365_day or 360_day netCDF file
#'
#' @param nc open ncdf4 handle
#' @return data frame: year, month
nc_model_calendar <- function(nc) {
  tu  <- ncdf4::ncatt_get(nc, "time", "units")$value
  cal <- ncdf4::ncatt_get(nc, "time", "calendar")$value
  t   <- ncdf4::ncvar_get(nc, "time")
  unit <- tolower(sub(" since.*", "", tu))
  fac <- switch(unit, days = 1, hours = 1 / 24, minutes = 1 / 1440, seconds = 1 / 86400,
                stop("unknown time unit: ", tu))
  org <- as.integer(strsplit(substr(sub(".*since ", "", tu), 1, 10), "-")[[1]])
  if (cal %in% c("365_day", "noleap")) {
    cum <- c(0, cumsum(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)))
    tot <- floor(t * fac + cum[org[2]] + org[3] - 1 + 1e-6)
    doy <- tot %% 365
    data.frame(year = org[1] + tot %/% 365L, month = findInterval(doy, cum[1:12]))
  } else if (cal == "360_day") {
    tot <- floor(t * fac + (org[2] - 1) * 30 + org[3] - 1 + 1e-6)
    data.frame(year = org[1] + tot %/% 360L, month = (tot %% 360L) %/% 30L + 1L)
  } else {
    d <- as.Date(sprintf("%04d-%02d-%02d", org[1], org[2], org[3])) + floor(t * fac + 1e-6)
    data.frame(year = as.integer(format(d, "%Y")), month = as.integer(format(d, "%m")))
  }
}

#' Monthly means of one file, averaged over a set of grid cells
#'
#' @param file netCDF path
#' @param cells list of data frames with longitude, latitude, one per area
#'   (named); an area's value is the mean over its cells with data
#' @return data frame: area, year, month, value
read_area_monthly <- function(file, cells) {
  nc <- ncdf4::nc_open(file); on.exit(ncdf4::nc_close(nc))
  v <- setdiff(names(nc$var), c("lat_bnds", "lon_bnds", "time_bnds", "crs"))[1]
  lon <- ncdf4::ncvar_get(nc, "longitude"); lat <- ncdf4::ncvar_get(nc, "latitude")
  x <- ncdf4::ncvar_get(nc, v)
  cal <- nc_model_calendar(nc)
  if (identical(ncdf4::ncatt_get(nc, v, "units")$value, "K")) x <- x - 273.15
  dim(x) <- c(length(lon) * length(lat), dim(x)[3])
  grp <- cal$year * 100L + cal$month
  dplyr::bind_rows(lapply(names(cells), function(a) {
    cc <- cells[[a]]
    ix <- vapply(cc$longitude, function(z) which.min(abs(lon - z)), 1L)
    iy <- vapply(cc$latitude, function(z) which.min(abs(lat - z)), 1L)
    s <- colMeans(x[ix + (iy - 1L) * length(lon), , drop = FALSE], na.rm = TRUE)
    m <- tapply(s, grp, mean)
    k <- as.integer(names(m))
    data.frame(area = a, year = k %/% 100L, month = k %% 100L, value = as.numeric(m))
  }))
}

#' Portal-style climate change for one GCM, every area, scenario, base period,
#' future period and season
#'
#' @param gcm single GCM name
#' @param files CMIP6 netCDF paths (cmip6_files plus niwa_pet_files)
#' @param catchment_cells output of [catchment_cells()]
#' @param lake_lon,lake_lat lake point; the nearest grid cell with data is used
#'   (the 5 km grid is land-only)
#' @param scenarios SSPs to summarise
#' @param vars variable prefixes of the files
#' @return data frame: area, gcm, scenario, baseline, period_set, period,
#'   season, variable, base_value, future_value, change, change_unit
portal_climate_summary_gcm <- function(gcm, files, catchment_cells, lake_lon, lake_lat,
                                       scenarios = c("ssp126", "ssp245", "ssp370"),
                                       vars = c("tas", "pr", "PETsrad", "hurs", "rsds", "sfcWind")) {
  f <- files[grepl(paste0("_", gcm, "_"), basename(files), fixed = TRUE)]
  f <- f[grepl("\\.nc$", f)]
  # In CI cmip6_files lists the whole synced folder, PETsrad included, so
  # c(cmip6_files, niwa_pet_files) holds those files twice
  f <- f[!duplicated(basename(f))]
  # lake cell: nearest cell with data in the first time step of a tas file
  tf <- f[grepl("^tas_historical_", basename(f))][1]
  nc <- ncdf4::nc_open(tf)
  lon <- ncdf4::ncvar_get(nc, "longitude"); lat <- ncdf4::ncvar_get(nc, "latitude")
  first <- ncdf4::ncvar_get(nc, setdiff(names(nc$var), c("lat_bnds", "lon_bnds", "time_bnds", "crs"))[1],
                            start = c(1, 1, 1), count = c(-1, -1, 1))
  ncdf4::nc_close(nc)
  g <- expand.grid(i = seq_along(lon), j = seq_along(lat))
  g <- g[!is.na(first[cbind(g$i, g$j)]), ]
  d2 <- (lon[g$i] - lake_lon)^2 + (lat[g$j] - lake_lat)^2
  lake_cell <- data.frame(longitude = lon[g$i[which.min(d2)]], latitude = lat[g$j[which.min(d2)]])
  areas <- list(catchment = catchment_cells[c("longitude", "latitude")], lake = lake_cell)

  out <- list()
  for (v in vars) {
    hf <- f[grepl(paste0("^", v, "_historical_"), basename(f))]
    if (!length(hf)) next
    h <- read_area_monthly(hf, areas)
    for (s in scenarios) {
      sf <- f[grepl(paste0("^", v, "_", s, "_"), basename(f))]
      if (!length(sf)) next
      fut <- read_area_monthly(sf, areas)
      fut <- fut[fut$year >= 2015, ]
      for (b in names(PORTAL_BASELINES)) for (ps in names(PORTAL_PERIODS)) {
        for (p in names(PORTAL_PERIODS[[ps]])) {
          bb <- h[h$year %in% PORTAL_BASELINES[[b]], ]
          ff <- fut[fut$year %in% PORTAL_PERIODS[[ps]][[p]], ]
          seas <- function(d) {
            d$season <- PORTAL_SEASON[d$month]
            a1 <- stats::aggregate(value ~ area + season, d, mean)
            a2 <- stats::aggregate(value ~ area, d, mean); a2$season <- "Annual"
            rbind(a1, a2[c("area", "season", "value")])
          }
          r <- merge(seas(bb), seas(ff), by = c("area", "season"), suffixes = c("_b", "_f"))
          absolute <- v %in% c("tas", "hurs")
          out[[length(out) + 1]] <- data.frame(
            area = r$area, gcm = gcm, scenario = s, baseline = b, period_set = ps, period = p,
            season = r$season, variable = v, base_value = r$value_b, future_value = r$value_f,
            change = if (absolute) r$value_f - r$value_b else 100 * (r$value_f / r$value_b - 1),
            change_unit = if (v == "tas") "degC" else if (v == "hurs") "percentage points" else "%",
            n_years = length(unique(ff$year)))
        }
      }
    }
  }
  dplyr::bind_rows(out)
}

#' Ensemble table: median and range across GCMs
#'
#' @param x bound output of [portal_climate_summary_gcm()]
summarise_portal_ensemble <- function(x) {
  x |>
    dplyr::group_by(area, scenario, baseline, period_set, period, season, variable, change_unit) |>
    dplyr::summarise(n_gcm = dplyr::n(), median = stats::median(change),
                     min = min(change), max = max(change), .groups = "drop")
}
