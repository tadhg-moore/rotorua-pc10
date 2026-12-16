#' Export the gridded CMIP6 climate change for the web viewer
#'
#' Writes one small JSON file per variable (plus `manifest.json` and
#' `boundary.geojson`) into `website/climate-viewer/data/climate/`, read by the viewer in
#' `website/climate-viewer/`. Change is per grid cell (the NIWA 5 km grid cropped to the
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
#' @param periods named list of year vectors (default: the portal's three; the
#'   viewer uses `PORTAL_PERIODS$run`, the lake runs' reporting periods)
#' @param vars variable prefixes of the files
#' @param catchment_cells data frame with longitude, latitude of catchment cells
#'   (flags them in the viewer), or NULL
#' @param model_deltas optional table of the deltas that drive the catchment and
#'   lake models (columns agent, gcm, scenario, year, month, variable, kind,
#'   delta, hist_value): `catchment_gcm_deltas_df` bound to the NIWA PET rows of
#'   `catchment_pet_factor_df`. Written beside the portal-style change as
#'   `inputs`, for the viewer's "Model inputs" switch. Only the catchment cells
#'   have them.
#' @param delta_baseline label of the base period of those deltas (1985-2014)
#' @param lake_shape sf lake polygon (target `lake_shape`), or NULL; it is
#'   simplified and written as `lake.geojson` for the viewer
#' @param lake_lon,lake_lat lake point shown on the map
#' @return paths of the files written
export_climate_grid <- function(files, out_dir, gcms, scenarios,
                                baseline = "1995-2014",
                                periods = PORTAL_PERIODS$portal,
                                vars = c("tas", "pr", "hurs", "rsds", "sfcWind", "PETsrad"),
                                catchment_cells = NULL, model_deltas = NULL, delta_baseline = "1985-2014",
                                lake_shape = NULL,
                                lake_lon = NULL, lake_lat = NULL) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  # In CI cmip6_files lists the whole synced folder, PETsrad included, so the
  # same file can arrive twice; without this, PETsrad is skipped (length != 1)
  files <- files[!duplicated(basename(files))]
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
    if (!is.null(model_deltas) && !is.null(catchment_cells)) {
      ag <- catchment_cells[c("agent", "longitude", "latitude")]
      ag$k <- vapply(seq_len(nrow(ag)), function(i)
        which(abs(cell$lon - ag$longitude[i]) < 0.01 & abs(cell$lat - ag$latitude[i]) < 0.01)[1], 1L)
      mi <- model_input_change(model_deltas, v, ag, periods, seasons, gcm_ok, ssp_ok, inf$dp)
      if (!is.null(mi)) out$inputs <- c(list(baseline = delta_baseline, cells = ag$k - 1L), mi)
    }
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

  old <- file.path(out_dir, "boundary.geojson")   # earlier versions wrote a catchment outline
  if (file.exists(old)) file.remove(old)
  if (!is.null(lake_shape)) {
    gj <- file.path(out_dir, "lake.geojson")
    b <- sf::st_union(sf::st_make_valid(sf::st_geometry(lake_shape)))
    b <- sf::st_simplify(sf::st_transform(b, 2193), dTolerance = 40)
    b <- sf::st_sf(geometry = sf::st_transform(b, 4326))
    if (file.exists(gj)) file.remove(gj)
    sf::st_write(b, gj, quiet = TRUE)
    written <- c(written, gj)
  }
  c(written, write_viewer_bundle(dirname(dirname(out_dir))))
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

#' Period and season change from the model's own monthly deltas, per catchment cell
#'
#' Each row of `md` is one cell, GCM, scenario, year and month: the change factor
#' for that year's 30-year window against the base period. This averages them
#' over the years of each period and the months of each season (months equal),
#' on the viewer's scale: degC (tas), percentage points (hurs), % (the rest).
#'
#' @param ag data frame with agent and k (index of the cell in the viewer's grid)
#' @return list(change = scenario > period > season > gcm > values in `ag` order), or NULL
model_input_change <- function(md, v, ag, periods, seasons, gcms, ssps, dp) {
  mv <- c(tas = "MET_tmpair", pr = "MET_pprain", hurs = "MET_humrel", rsds = "MET_radswd",
          sfcWind = "MET_wndspd", PETsrad = "MET_pet")[[v]]
  x <- md[md$variable == mv & md$gcm %in% gcms & md$scenario %in% ssps & md$agent %in% ag$agent, ]
  if (!nrow(x)) return(NULL)
  x$val <- if (v == "tas") x$delta
           else if (v == "hurs") x$hist_value * (x$delta - 1)
           else ifelse(x$kind == "ratio", 100 * (x$delta - 1), 100 * x$delta / x$hist_value)
  x$season <- PORTAL_SEASON[x$month]
  out <- list()
  for (p in names(periods)) {
    xp <- x[x$year %in% periods[[p]], ]
    if (!nrow(xp)) next
    for (se in seasons) {
      xs <- if (se == "Annual") xp else xp[xp$season == se, ]
      a <- stats::aggregate(val ~ agent + gcm + scenario, xs, mean)
      for (g in unique(a$gcm)) for (sc in unique(a$scenario)) {
        r <- a[a$gcm == g & a$scenario == sc, ]
        out[[sc]][[p]][[se]][[g]] <- round(r$val[match(ag$agent, r$agent)], dp)
      }
    }
  }
  list(change = out)
}

#' Bundle the viewer's data into one script
#'
#' Writes `data/climate/bundle.js`, which sets `window.__CLIMATE` to the contents
#' of every data file (the manifest, one JSON per variable, the lake polygon and
#' `img/basemap.json`). The viewer reads from it before trying `fetch()`, so the
#' page also works when `index.html` is opened straight from disk, where
#' browsers block `fetch()`. Called at the end of `export_climate_grid()` and
#' `build_climate_basemap()`.
#'
#' @param viewer_dir the viewer folder
#' @return path of the bundle
write_viewer_bundle <- function(viewer_dir = here::here("website", "climate-viewer")) {
  dd <- file.path(viewer_dir, "data", "climate")
  files <- c(list.files(dd, "\\.(json|geojson)$", full.names = TRUE),
             file.path(viewer_dir, "img", "basemap.json"))
  files <- files[file.exists(files)]
  keys <- sub(paste0("^", normalizePath(viewer_dir, winslash = "/"), "/"), "",
              normalizePath(files, winslash = "/"))
  body <- vapply(files, function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "")
  out <- file.path(dd, "bundle.js")
  writeLines(c("window.__CLIMATE={", paste0('"', keys, '":', body, collapse = ",\n"), "};"),
             out, useBytes = TRUE)
  out
}
