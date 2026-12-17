#' Climate change for the catchment model, per VCSN cell
#'
#' The catchment model runs on VCSN by cell (climate-impact-strategy.qmd,
#' "Catchment model and delivery to the lake"). NIWA's downscaled CMIP6 files
#' (data/processed/rotorua_lakes_cmip6) are on the same 5 km grid, so every
#' VCSN cell has a GCM cell at the same centre and no regridding is needed.
#' The change for each cell is computed exactly as for the lake point:
#' monthly sliding-window deltas (30 years, against the pool years 1980-2025,
#' [transient_deltas_from_point()]) and the heavy-rain intensity factors
#' ([compute_rain_quantile_factors()]), with the cell's VCSN rain as the
#' observed reference.
#'
#' Variables are the GCM's own: tas, rsds, pr, sfcWind and hurs. The catchment
#' model takes only two daily inputs per cell, rain and VCSN Penman PET
#' (decision 15 Dec 2026). Rain gets the `pr` ratio and the intensity factors;
#' PET gets a monthly factor from NIWA's downscaled daily PET, PETsrad
#' ([catchment_pet_factor_niwa()], decision 16 Dec 2026). FAO-56
#' Penman-Monteith PET from the GCM's own tas, rsds, hurs and sfcWind
#' ([catchment_pet_factor()]) is kept as the method sensitivity and fills the
#' three damaged SSP585 PETsrad files ([fill_pet_factor_ssp585()]). The other
#' deltas are kept for information.

#' Catchment cells: the VCSN agents inside the catchment
#'
#' @param vcsn_agents target `vcsn_agents`
#' @return data frame: agent, longitude, latitude
catchment_cells <- function(vcsn_agents) {
  ag <- sf::st_drop_geometry(vcsn_agents)
  ag <- ag[ag$in_catchment, c("agent", "longitude", "latitude")]
  ag[order(ag$agent), ]
}

#' GCM variable names for the catchment hand-off (AEME name -> CMIP6 name)
CATCHMENT_GCM_VARS <- c(MET_tmpair = "tas", MET_radswd = "rsds", MET_pprain = "pr",
                        MET_wndspd = "sfcWind", MET_humrel = "hurs")

#' Deltas and rain factors for every catchment cell, one GCM
#'
#' @param gcm single GCM name
#' @param cmip6_files all cropped CMIP6 netCDF paths
#' @param cells output of [catchment_cells()]
#' @param vcsn_daily target `vcsn_daily` (cell rain for the rain-factor reference)
#' @param scenarios,ref_years,target_years,window_length as for the lake deltas
#' @param excluded GCMs without rain factors (as [compute_rain_factors_all()])
#' @return list: deltas (agent, gcm, scenario, year, month, variable, kind, delta,
#'   hist_value, fut_value, n_years) and rain_factors (agent, gcm, scenario, year,
#'   season, tau, factor, n_wet)
compute_catchment_gcm_climate <- function(gcm, cmip6_files, cells, vcsn_daily, scenarios,
                                          ref_years, target_years, window_length = 30,
                                          excluded = RAIN_FACTOR_EXCLUDED_GCMS) {
  gcm_files <- cmip6_files[grepl(paste0("_", gcm, "_"), cmip6_files)]
  if (!length(gcm_files)) {
    warning("no CMIP6 files found for GCM: ", gcm, call. = FALSE)
    return(list(deltas = data.frame(), rain_factors = data.frame()))
  }
  vars <- names(CATCHMENT_GCM_VARS)
  rain <- vcsn_daily[vcsn_daily$var == "rain", c("agent", "date", "value")]
  dl <- vector("list", nrow(cells)); rf <- vector("list", nrow(cells))
  for (k in seq_len(nrow(cells))) {
    a <- cells$agent[k]
    pt <- metscale::extract_climate_point(
      gcm_files, lon = cells$longitude[k], lat = cells$latitude[k], method = "nearest",
      vars = vars, experiments = c("historical", scenarios), verbose = FALSE)
    d <- transient_deltas_from_point(pt, gcm = gcm, scenarios = scenarios, ref_years = ref_years,
                                     target_years = target_years, window_length = window_length,
                                     vars = vars)
    dl[[k]] <- cbind(agent = a, d)
    if (gcm %in% excluded) next
    r <- rain[rain$agent == a, ]
    ref <- rain_obs_reference(r$date, r$value, ref_years)
    for (s in scenarios) {
      p <- pt[pt$experiment == "historical" | pt$experiment == s, c("Date", "experiment", "MET_pprain")]
      if (!any(p$experiment == s)) next
      # historical to 2014, the SSP after it (as the deltas)
      p <- p[(p$experiment == "historical" & p$Date < as.Date("2015-01-01")) |
               (p$experiment == s & p$Date >= as.Date("2015-01-01")), ]
      p <- p[order(p$Date), ]; p <- p[!duplicated(p$Date), ]
      f <- compute_rain_quantile_factors(p$Date, p$MET_pprain, ref, target_years, window_length)
      if (!is.null(f) && nrow(f)) rf[[k]] <- rbind(rf[[k]], cbind(agent = a, gcm = gcm, scenario = s, f))
    }
  }
  deltas <- dplyr::bind_rows(dl)
  deltas$cmip_var <- unname(CATCHMENT_GCM_VARS[deltas$variable])
  list(deltas = deltas, rain_factors = dplyr::bind_rows(rf))
}

#' FAO-56 Penman-Monteith reference ET from monthly means (mm/day)
#'
#' Monthly form (soil heat flux 0). Net longwave uses tas for Tmax and Tmin
#' (no tasmax/tasmin in the cropped files) and Rso = (0.75 + 2e-5 z) Ra.
#'
#' @param tas air temperature (degC); @param hurs relative humidity (%)
#' @param rsds shortwave down (W/m2); @param wind10 wind speed at 10 m (m/s)
#' @param lat latitude (degrees); @param month 1-12; @param elev elevation (m)
fao56_pet_monthly <- function(tas, hurs, rsds, wind10, lat, month, elev = 280) {
  J <- c(17, 47, 75, 105, 135, 162, 198, 228, 258, 288, 318, 344)[month]
  phi <- lat * pi / 180
  dr <- 1 + 0.033 * cos(2 * pi * J / 365); dl <- 0.409 * sin(2 * pi * J / 365 - 1.39)
  ws <- acos(pmin(1, pmax(-1, -tan(phi) * tan(dl))))
  Ra <- 24 * 60 / pi * 0.082 * dr * (ws * sin(phi) * sin(dl) + cos(phi) * cos(dl) * sin(ws))
  es <- 0.6108 * exp(17.27 * tas / (tas + 237.3)); ea <- es * pmin(hurs, 100) / 100
  D <- 4098 * es / (tas + 237.3)^2
  g <- 0.000665 * 101.3 * ((293 - 0.0065 * elev) / 293)^5.26
  Rs <- rsds * 0.0864; Rso <- (0.75 + 2e-5 * elev) * Ra
  Rnl <- 4.903e-9 * (tas + 273.16)^4 * (0.34 - 0.14 * sqrt(ea)) * (1.35 * pmin(Rs / Rso, 1) - 0.35)
  Rn <- 0.77 * Rs - Rnl; u2 <- wind10 * 4.87 / log(67.8 * 10 - 5.42)
  (0.408 * D * Rn + g * 900 / (tas + 273) * u2 * (es - ea)) / (D + g * (1 + 0.34 * u2))
}

#' Monthly PET factor per cell: FAO-56 PET of the GCM's future window over its
#' reference (pool years 1980-2025) climatology, all four variables changing
#'
#' The factor multiplies VCSN Penman PET. Computed from the hist_value and
#' fut_value of the per-cell deltas, so no new GCM extraction is needed.
#'
#' @param deltas `catchment_gcm_deltas_df`
#' @param cells output of [catchment_cells()] (for latitude)
#' @param elev elevation used for air pressure (m); the ratio is insensitive to it
#' @return rows shaped like `deltas`: variable "MET_pet", cmip_var "pet", kind
#'   "ratio", delta = factor, hist_value / fut_value = PET (mm/day)
catchment_pet_factor <- function(deltas, cells, elev = 280) {
  vars <- c(MET_tmpair = "tas", MET_humrel = "hurs", MET_radswd = "rsds", MET_wndspd = "wind")
  keys <- c("agent", "gcm", "scenario", "year", "month")
  d <- deltas[deltas$variable %in% names(vars), c(keys, "variable", "hist_value", "fut_value", "n_years")]
  w <- tidyr::pivot_wider(d, id_cols = dplyr::all_of(c(keys, "n_years")), names_from = variable,
                          values_from = c(hist_value, fut_value))
  lat <- cells$latitude[match(w$agent, cells$agent)]
  h <- fao56_pet_monthly(w$hist_value_MET_tmpair, w$hist_value_MET_humrel, w$hist_value_MET_radswd,
                         w$hist_value_MET_wndspd, lat, w$month, elev)
  f <- fao56_pet_monthly(w$fut_value_MET_tmpair, w$fut_value_MET_humrel, w$fut_value_MET_radswd,
                         w$fut_value_MET_wndspd, lat, w$month, elev)
  data.frame(w[keys], variable = "MET_pet", kind = "ratio", hist_value = h, fut_value = f,
             delta = f / h, n_years = w$n_years, cmip_var = "pet")
}

#' Read NIWA daily PET (PETsrad) for the catchment cells, one GCM
#'
#' The PETsrad files are on the same NZ5km grid as the other variables, with a
#' 365-day calendar (no 29 Feb). Days are given the month and day of a
#' non-leap year, so monthly means are exact.
#'
#' @param file one PETsrad netCDF path
#' @param cells output of [catchment_cells()]
#' @return data frame: agent, Date, MET_pet (mm/day)
read_niwa_pet_cells <- function(file, cells) {
  nc <- ncdf4::nc_open(file); on.exit(ncdf4::nc_close(nc))
  lon <- ncdf4::ncvar_get(nc, "longitude"); lat <- ncdf4::ncvar_get(nc, "latitude")
  tu <- ncdf4::ncatt_get(nc, "time", "units")$value
  cal <- ncdf4::ncatt_get(nc, "time", "calendar")$value
  if (!identical(cal, "365_day")) stop("expected a 365_day calendar in ", basename(file))
  t <- ncdf4::ncvar_get(nc, "time")
  y0 <- as.integer(substr(sub(".*since ", "", tu), 1, 4))
  if (!grepl("^days since [0-9]{4}-01-01", tu)) stop("unexpected time units: ", tu)
  x <- ncdf4::ncvar_get(nc, "PETsrad")
  tmpl <- as.Date("2001-01-01") + (t %% 365)
  dates <- as.Date(sprintf("%d-%s", y0 + t %/% 365, format(tmpl, "%m-%d")))
  ix <- vapply(cells$longitude, function(v) which.min(abs(lon - v)), 1L)
  iy <- vapply(cells$latitude, function(v) which.min(abs(lat - v)), 1L)
  if (any(abs(lon[ix] - cells$longitude) > 0.01 | abs(lat[iy] - cells$latitude) > 0.01))
    stop("PETsrad grid does not share the VCSN cell centres")
  dplyr::bind_rows(lapply(seq_len(nrow(cells)), function(k)
    data.frame(agent = cells$agent[k], Date = dates, MET_pet = x[ix[k], iy[k], ])))
}

#' Monthly PET factor per cell from NIWA's downscaled PET (PETsrad), one GCM
#'
#' NIWA's own daily PET, so the change follows their method. Same sliding
#' window as every other delta ([transient_deltas_from_point()]); a ratio,
#' multiplying VCSN Penman PET. Missing scenario files are skipped (see
#' [fill_pet_factor_ssp585()]).
#'
#' @param gcm single GCM name
#' @param pet_files PETsrad netCDF paths
#' @inheritParams compute_catchment_gcm_climate
#' @return rows shaped like `catchment_gcm_deltas_df`, variable "MET_pet",
#'   cmip_var "pet", plus `source` = "niwa"
catchment_pet_factor_niwa <- function(gcm, pet_files, cells, scenarios, ref_years,
                                      target_years, window_length = 30) {
  f <- pet_files[grepl(paste0("_", gcm, "_"), pet_files, fixed = TRUE)]
  exps <- sub("^PETsrad_([^_]+)_.*$", "\\1", basename(f))
  if (!"historical" %in% exps) return(data.frame())
  d <- dplyr::bind_rows(lapply(seq_along(f), function(i)
    cbind(read_niwa_pet_cells(f[i], cells), experiment = exps[i])))
  out <- dplyr::bind_rows(lapply(cells$agent, function(a) {
    r <- transient_deltas_from_point(d[d$agent == a, c("Date", "experiment", "MET_pet")],
                                     gcm = gcm, scenarios = scenarios, ref_years = ref_years,
                                     target_years = target_years, window_length = window_length,
                                     vars = "MET_pet")
    if (nrow(r)) cbind(agent = a, r) else NULL
  }))
  if (!nrow(out)) return(out)
  out$kind <- "ratio"; out$delta <- out$fut_value / out$hist_value
  out$cmip_var <- "pet"; out$source <- "niwa"
  out
}

#' Interim fill for SSP585 PET where the NIWA file is missing
#'
#' Three SSP585 PETsrad files are damaged at source (ACCESS-CM2, AWI-CM-1-1-MR
#' truncated; CNRM-CM6-1 unreadable 2038-2095). For those, the FAO-56 factor
#' from the GCM's own variables is rescaled to NIWA's: per GCM and month,
#' log(NIWA factor) = b x log(FAO-56 factor), with b fitted through the origin
#' on that GCM's other SSPs (all cells, years). Rows are flagged
#' `source = "fao56_scaled"`; replace once the files are re-supplied.
#'
#' @param niwa output of [catchment_pet_factor_niwa()], all GCMs
#' @param fao56 output of [catchment_pet_factor()] (FAO-56)
#' @param scenario scenario to fill
#' @return `niwa` with the filled rows appended
fill_pet_factor_ssp585 <- function(niwa, fao56, scenario = "ssp585") {
  keys <- c("agent", "gcm", "scenario", "year", "month")
  have <- unique(niwa$gcm[niwa$scenario == scenario])
  need <- setdiff(intersect(unique(niwa$gcm), unique(fao56$gcm[fao56$scenario == scenario])), have)
  if (!length(need)) return(niwa)
  j <- merge(niwa[c(keys, "delta")], fao56[c(keys, "delta")], by = keys, suffixes = c("_n", "_f"))
  j <- j[j$gcm %in% need & j$scenario != scenario, ]
  b <- stats::aggregate(cbind(xy = log(delta_f) * log(delta_n), xx = log(delta_f)^2) ~ gcm + month,
                        j, sum)
  b$b <- b$xy / b$xx
  add <- fao56[fao56$gcm %in% need & fao56$scenario == scenario, ]
  add$b <- b$b[match(paste(add$gcm, add$month), paste(b$gcm, b$month))]
  add$delta <- exp(add$b * log(add$delta))
  add$hist_value <- NA_real_; add$fut_value <- NA_real_
  add$source <- "fao56_scaled"
  dplyr::bind_rows(niwa, add[names(niwa)])
}

#' A control branch per cell: each cell's ensemble-median delta of one year, held
#'
#' Matches the lake control ([lake_control_deltas()]). `control` holds the
#' 2011 delta, whose 30-year window is 1997-2026, so it carries the climate of
#' the last 30 years (decision 16 Dec 2026); `control2026` holds the 2026 delta
#' (today's climate). Controls keep the plain monthly rain ratio.
#'
#' @param deltas bound `deltas` from [compute_catchment_gcm_climate()]
#' @param target_years years to fill
#' @param year_ref year whose deltas are held
#' @param scenario label of the branch
catchment_control_deltas <- function(deltas, target_years, year_ref = 2011,
                                     scenario = "control") {
  d <- deltas[deltas$year == year_ref, ]
  med <- stats::aggregate(delta ~ agent + variable + cmip_var + kind + month, d, stats::median)
  out <- merge(med, data.frame(year = target_years), by = NULL)
  out$gcm <- "ensemble-median"; out$scenario <- scenario
  out[c("agent", "gcm", "scenario", "year", "month", "variable", "cmip_var", "kind", "delta")]
}

#' Write the catchment hand-off files
#'
#' One folder: deltas (long, parquet, plus a wide CSV with one column per
#' variable), rain factors (parquet), the cells and the year map (CSV), and a
#' README describing how to apply them.
#'
#' @return the file paths written
write_catchment_climate_handoff <- function(deltas, control, rain_factors, cells, year_map,
                                            dir = here::here("data", "processed", "catchment_climate")) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  cols <- c("agent", "gcm", "scenario", "year", "month", "cmip_var", "kind", "delta")
  long <- rbind(deltas[cols], control[cols])
  long <- long[order(long$agent, long$gcm, long$scenario, long$year, long$month, long$cmip_var), ]
  wide <- tidyr::pivot_wider(long[setdiff(cols, "kind")], names_from = cmip_var, values_from = delta)
  files <- c(
    deltas_parquet = file.path(dir, "cell_monthly_deltas.parquet"),
    deltas_csv     = file.path(dir, "cell_monthly_deltas_wide.csv"),
    rain_factors   = file.path(dir, "cell_rain_factors.parquet"),
    cells          = file.path(dir, "cells.csv"),
    year_map       = file.path(dir, "year_map.csv"),
    pet_sources    = file.path(dir, "pet_sources.csv"),
    readme         = file.path(dir, "README.md"))
  arrow::write_parquet(long, files[["deltas_parquet"]])
  readr::write_csv(wide, files[["deltas_csv"]])
  arrow::write_parquet(rain_factors, files[["rain_factors"]])
  readr::write_csv(cells, files[["cells"]])
  readr::write_csv(year_map, files[["year_map"]])
  writeLines(c(
    "# Climate change for the catchment model (per VCSN cell)",
    "",
    paste("Built", format(Sys.Date()), "by the rotorua-pc10 targets pipeline",
          "(R/catchment_climate.R; plan: website/climate-impact-strategy.qmd)."),
    "",
    "- GCMs: NIWA's six CCAM-downscaled CMIP6 models (ACCESS-CM2, AWI-CM-1-1-MR, CNRM-CM6-1, EC-Earth3, GFDL-ESM4,",
    "  NorESM2-MM) x SSP126/245/370 = 18 branches, plus `control` and `control2026`. NZESM is not used; SSP585 is set aside",
    "  (decision 16 Dec 2026) and can be added back.",
    "- `cells.csv`: VCSN agents inside the catchment; GCM cells share the same centres (NIWA NZ5km grid).",
    "- `year_map.csv`: target_year -> source_year, in **hydrological years** (July-June, labelled by the year they end in; `start_month` = 7). Simulated HY2027 (1 Jul 2026 - 30 Jun 2027) takes the VCSN weather of 1 Jul 1982 - 30 Jun 1983, same month and day. The lake model uses the same map.",
    "- `cell_monthly_deltas.parquet` / `cell_monthly_deltas_wide.csv`: per agent, GCM, scenario, year and month,",
    "  the 30-year sliding-window change against the pool years 1980-2025 (the weather-pool period; each SSP supplies 2015-25). `tas` and `rsds` are added (degC, W/m2);",
    "  `pr`, `sfcWind` and `hurs` are ratios (multiply). Scenario `control` = each cell's ensemble-median",
    "  2011 delta (30-year window 1997-2026: the climate of the last 30 years) held for every year;",
    "  results are reported as scenario minus control, i.e. change from 1997-2026. `control2026` holds",
    "  the 2026 delta instead (today's climate). The no-delta run uses no deltas.",
    "- `cell_rain_factors.parquet`: heavy-rain intensity factors (agent, gcm, scenario, year, season, tau, factor).",
    "  A wet day's rain is multiplied by the month's `pr` ratio x the factor at the day's quantile (tau) in the",
    "  cell's 1980-2025 VCSN wet-day distribution for its season, then renormalised so each month's mean change",
    "  equals the `pr` ratio (see R/rain_intensity.R, rain_intensity_multiplier()).",
    "- **The catchment model uses two of these:** `pr` (with the rain factors) for VCSN rain and `pet` for VCSN",
    "  Penman PET (multiply). `pet` = NIWA's downscaled daily PET (PETsrad) in the window over its 1980-2025",
    "  mean, same sliding window (R/catchment_climate.R, catchment_pet_factor_niwa()).",
    "  `pet_sources.csv` lists the PET source of each GCM x SSP (if SSP585 returns, three of its GCMs are",
    "  filled from the FAO-56 factor rescaled to NIWA's, fill_pet_factor_ssp585(), until NIWA re-supplies them).",
    "- `pet_fao56`: sensitivity only. FAO-56 Penman-Monteith PET from the GCM's own tas, rsds, hurs and sfcWind",
    "  (catchment_pet_factor(); tas stands in for tasmax/tasmin). It rises more than NIWA's PET.",
    "- The other variables are for information."
  ), files[["readme"]])
  if ("source" %in% names(deltas)) {
    ps <- unique(deltas[deltas$cmip_var == "pet", c("gcm", "scenario", "source")])
    ps <- ps[order(ps$gcm, ps$scenario), ]
    readr::write_csv(ps, files[["pet_sources"]])
  }
  unname(files[file.exists(files)])
}
