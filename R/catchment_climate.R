#' Climate change for the catchment model, per VCSN cell
#'
#' The catchment model runs on VCSN by cell (climate-impact-strategy.qmd,
#' "Catchment model and delivery to the lake"). NIWA's downscaled CMIP6 files
#' (data/processed/rotorua_lakes_cmip6) are on the same 5 km grid, so every
#' VCSN cell has a GCM cell at the same centre and no regridding is needed.
#' The change for each cell is computed exactly as for the lake point:
#' monthly sliding-window deltas (30 years, against 1985-2014,
#' [transient_deltas_from_point()]) and the heavy-rain intensity factors
#' ([compute_rain_quantile_factors()]), with the cell's VCSN rain as the
#' observed reference.
#'
#' Variables are the GCM's own: tas, rsds, pr, sfcWind and hurs. PET is not
#' computed here: the catchment model calculates it from these with its own
#' method. The cropped files have no tasmax/tasmin, so a change in the daily
#' temperature range is not available (tas's delta applies to both).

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

#' The control branch per cell: each cell's ensemble-median 2026 delta, held
#'
#' Matches the lake control (climate-impact-strategy.qmd: deltas held at the
#' 2026 ensemble-median level). The control keeps the plain monthly rain ratio.
#'
#' @param deltas bound `deltas` from [compute_catchment_gcm_climate()]
#' @param target_years years to fill
#' @param year_ref year whose deltas are held
catchment_control_deltas <- function(deltas, target_years, year_ref = 2026) {
  d <- deltas[deltas$year == year_ref, ]
  med <- stats::aggregate(delta ~ agent + variable + cmip_var + kind + month, d, stats::median)
  out <- merge(med, data.frame(year = target_years), by = NULL)
  out$gcm <- "ensemble-median"; out$scenario <- "control"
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
    "- `cells.csv`: VCSN agents inside the catchment; GCM cells share the same centres (NIWA NZ5km grid).",
    "- `year_map.csv`: target_year -> source_year. Each simulated year takes the VCSN weather of its source year; the lake model uses the same map.",
    "- `cell_monthly_deltas.parquet` / `cell_monthly_deltas_wide.csv`: per agent, GCM, scenario, year and month,",
    "  the 30-year sliding-window change against 1985-2014. `tas` and `rsds` are added (degC, W/m2);",
    "  `pr`, `sfcWind` and `hurs` are ratios (multiply). Scenario `control` = each cell's ensemble-median",
    "  2026 delta held for every year. The no-delta run uses no deltas.",
    "- `cell_rain_factors.parquet`: heavy-rain intensity factors (agent, gcm, scenario, year, season, tau, factor).",
    "  A wet day's rain is multiplied by the month's `pr` ratio x the factor at the day's quantile (tau) in the",
    "  cell's 1985-2014 VCSN wet-day distribution for its season, then renormalised so each month's mean change",
    "  equals the `pr` ratio (see R/rain_intensity.R, rain_intensity_multiplier()). NZESM has no factors: use the plain ratio.",
    "- PET is not supplied: compute it from the changed tas, rsds, hurs and wind with the model's own method.",
    "  No tasmax/tasmin change is available yet (to be added): until then apply the tas delta to both."
  ), files[["readme"]])
  unname(files)
}
