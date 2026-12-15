#' Export the gridded CMIP6 climate change for the web viewer
#'
#' Writes one small JSON file per variable (plus `manifest.json` and
#' `boundary.geojson`) into `website/app/data/climate/`, read by the viewer in
#' `website/app/`. Change is per grid cell (the NIWA 5 km grid cropped to the
#' Rotorua catchment), per GCM, SSP, future period and season, relative to a
#' historical base period. It uses the same definitions as
#' [portal_climate_summary_gcm()]: seasons by calendar month with each month
#' weighted equally; change in degC (tas), percentage points (hurs) or % of the
#' base value (pr, PETsrad, rsds, sfcWind).
#'
#' Depends on `nc_model_calendar()`, `PORTAL_SEASON`, `PORTAL_PERIODS` and
#' `PORTAL_BASELINES` from R/climate_portal_summary.R.
#'
#' @param files CMIP6 netCDF paths (cmip6_files plus niwa_pet_files)
#' @param out_dir output folder
#' @param gcms GCM names
#' @param scenarios SSPs
#' @param baseline name in `PORTAL_BASELINES`
#' @param periods named list of year vectors (default: the portal's three)
#' @param vars variable prefixes of the files
#' @param catchment_cells data frame with longitude, latitude of catchment cells
#'   (flags them in the viewer), or NULL
#' @param catchment_geojson path to a catchment polygon file, or NULL; it is
#'   dissolved and simplified so it stays small
#' @param lake_lon,lake_lat lake point shown on the map
#' @return paths of the files written
export_climate_grid <- function(files, out_dir, gcms, scenarios,
                                baseline = "1995-2014",
                                periods = PORTAL_PERIODS$portal,
                                vars = c("tas", "pr", "hurs", "rsds", "sfcWind", "PETsrad"),
                                catchment_cells = NULL, catchment_geojson = NULL,
                                lake_lon = NULL, lake_lat = NULL) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  seasons <- c("Annual", "Summer", "Autumn", "Winter", "Spring")
  base_years <- PORTAL_BASELINES[[baseline]]
  info <- list(
    tas     = list(label = "Air temperature",   unit = "°C",   change_unit = "°C",  kind = "diff", dp = 2),
    pr      = list(label = "Rainfall",          unit = "mm/day",    change_unit = "%",        kind = "pct",  dp = 1),
    hurs    = list(label = "Relative humidity", unit = "%",         change_unit = "% points", kind = "diff", dp = 2),
    rsds    = list(label = "Solar radiation",   unit = "W/m²", change_unit = "%",        kind = "pct",  dp = 1),
    sfcWind = list(label = "Wind speed",        unit = "m/s",       change_unit = "%",        kind = "pct",  dp = 1),
    PETsrad = list(label = "Potential evapotranspiration", unit = "mm/day", change_unit = "%", kind = "pct", dp = 1))

  # grid from the first file
  g <- grid_from_file(files[grepl("\\.nc$", files)][1])
  nc_cells <- length(g$lon) * length(g$lat)
  cell <- expand.grid(i = seq_along(g$lon), j = seq_along(g$lat))
  cell$lon <- g$lon[cell$i]; cell$lat <- g$lat[cell$j]
  cell$catchment <- FALSE
  if (!is.null(catchment_cells)) {
    for (k in seq_len(nrow(catchment_cells))) {
      m <- which(abs(cell$lon - catchment_cells$longitude[k]) < 0.01 &
                   abs(cell$lat - catchment_cells$latitude[k]) < 0.01)
      cell$catchment[m] <- TRUE
    }
  }

  written <- character()
  summary_vars <- list()
  for (v in vars) {
    inf <- info[[v]]
    change <- list(); base_gcm <- list(); gcm_ok <- character(); ssp_ok <- character()
    for (gcm in gcms) {
      hf <- files[grepl(paste0("^", v, "_historical_", gcm, "_"), basename(files))]
      if (length(hf) != 1) next
      h <- grid_monthly(hf[1])
      hb <- grid_seasonal(h, base_years, seasons)       # seasons x cells
      for (s in scenarios) {
        sf <- files[grepl(paste0("^", v, "_", s, "_", gcm, "_"), basename(files))]
        if (length(sf) != 1) next
        f <- tryCatch(grid_monthly(sf[1]), error = function(e) NULL)
        if (is.null(f)) next
        gcm_ok <- union(gcm_ok, gcm); ssp_ok <- union(ssp_ok, s)
        for (p in names(periods)) {
          fp <- grid_seasonal(f, periods[[p]], seasons)
          ch <- if (inf$kind == "diff") fp - hb else 100 * (fp / hb - 1)
          for (se in seasons)
            change[[s]][[p]][[se]][[gcm]] <- round_na(ch[se, ], inf$dp)
        }
      }
      base_gcm[[gcm]] <- hb
    }
    if (!length(gcm_ok)) { message("export_climate_grid: no files for ", v); next }
    base <- Reduce(`+`, base_gcm) / length(base_gcm)
    base_l <- stats::setNames(lapply(seasons, function(se) round_na(base[se, ], inf$dp + 1)), seasons)
    out <- list(variable = v, label = inf$label, unit = inf$unit, change_unit = inf$change_unit,
                kind = inf$kind, baseline = baseline, seasons = seasons,
                periods = names(periods), ssps = ssp_ok, gcms = gcm_ok,
                base = base_l, change = change)
    f <- file.path(out_dir, paste0(v, ".json"))
    jsonlite::write_json(out, f, auto_unbox = TRUE, digits = NA, na = "null")
    written <- c(written, f)
    summary_vars[[v]] <- list(file = basename(f), label = inf$label, unit = inf$unit,
                              change_unit = inf$change_unit, kind = inf$kind)
  }

  manifest <- list(
    updated = format(Sys.Date()), baseline = baseline, periods = names(periods),
    seasons = seasons, ssps = scenarios, gcms = gcms, cell_size = 0.05,
    lake = if (!is.null(lake_lon)) c(lake_lon, lake_lat),
    cells = list(lon = round(cell$lon, 4), lat = round(cell$lat, 4),
                 catchment = cell$catchment),
    variables = summary_vars)
  mf <- file.path(out_dir, "manifest.json")
  jsonlite::write_json(manifest, mf, auto_unbox = TRUE, digits = NA, na = "null")
  written <- c(written, mf)

  if (!is.null(catchment_geojson) && file.exists(catchment_geojson)) {
    gj <- file.path(out_dir, "boundary.geojson")
    b <- sf::st_read(catchment_geojson, quiet = TRUE)
    b <- sf::st_transform(sf::st_make_valid(b), 2193)
    b <- sf::st_simplify(sf::st_union(b), dTolerance = 150)
    b <- sf::st_transform(sf::st_sf(geometry = b), 4326)
    if (file.exists(gj)) file.remove(gj)
    sf::st_write(b, gj, quiet = TRUE)
    written <- c(written, gj)
  }
  written
}

round_na <- function(x, dp) {
  x <- round(as.numeric(x), dp)
  x
}

#' Longitude and latitude vectors of a cropped CMIP6 file
grid_from_file <- function(file) {
  nc <- ncdf4::nc_open(file); on.exit(ncdf4::nc_close(nc))
  list(lon = ncdf4::ncvar_get(nc, "longitude"), lat = ncdf4::ncvar_get(nc, "latitude"))
}

#' Monthly means per grid cell for one file
#'
#' @return list: x = matrix of months x cells (cell order: longitude fastest),
#'   year, month per row. tas is returned in degC.
grid_monthly <- function(file) {
  nc <- ncdf4::nc_open(file); on.exit(ncdf4::nc_close(nc))
  v <- setdiff(names(nc$var), c("lat_bnds", "lon_bnds", "time_bnds", "crs"))[1]
  x <- ncdf4::ncvar_get(nc, v)
  cal <- nc_model_calendar(nc)
  if (identical(ncdf4::ncatt_get(nc, v, "units")$value, "K")) x <- x - 273.15
  dim(x) <- c(prod(dim(x)[1:2]), dim(x)[3])
  grp <- cal$year * 100L + cal$month
  sums <- rowsum(t(x), grp, reorder = TRUE)
  n <- as.numeric(table(grp)[rownames(sums)])
  k <- as.integer(rownames(sums))
  list(x = sums / n, year = k %/% 100L, month = k %% 100L)
}

#' Season x cell means over a set of years (each month weighted equally)
grid_seasonal <- function(m, years, seasons) {
  keep <- m$year %in% years
  x <- m$x[keep, , drop = FALSE]
  sea <- PORTAL_SEASON[m$month[keep]]
  out <- matrix(NA_real_, length(seasons), ncol(x), dimnames = list(seasons, NULL))
  for (se in seasons) {
    sel <- if (se == "Annual") rep(TRUE, nrow(x)) else sea == se
    out[se, ] <- colMeans(x[sel, , drop = FALSE])
  }
  out
}
