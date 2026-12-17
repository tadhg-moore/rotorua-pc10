#' Daily climate-change rain and PET for the catchment model, as VCSN CSVs
#'
#' The catchment model reads VCSN portal CSVs (one per cell and variable). This
#' file builds a scenario's daily rain and Penman PET for every catchment cell,
#' already resampled and scaled, and writes them in the portal's own layout so
#' the modellers' reader works unchanged. It applies the hand-off exactly as the
#' README of data/processed/catchment_climate/ describes:
#' - weather: the year map (hydrological years, same month and day) on the
#'   cell's VCSN record ([transient_map_dates()], [transient_source_dates()]);
#' - rain: the month's `pr` ratio redistributed by the heavy-rain intensity
#'   factors, with the cell's 1980-2025 VCSN wet days as reference
#'   ([rain_intensity_multiplier()]);
#' - PET: multiplied by the month's `pet` factor (NIWA PETsrad).

#' VCSN portal file keys of the exported variables
CATCHMENT_EXPORT_VARS <- c(rain = "Rain", pet = "PET")

#' One scenario's daily rain and PET on every catchment cell
#'
#' @param vcsn_daily target `vcsn_daily` (agent, var, date, value; NZ dates)
#' @param cells target `catchment_cells_df`
#' @param year_map target `transient_year_map`
#' @param deltas `catchment_gcm_deltas_df` and `catchment_pet_factor_df` bound
#'   (needs agent, gcm, scenario, year, month, cmip_var, delta)
#' @param rain_factors target `catchment_rain_factors_df`
#' @param gcm,scenario the branch
#' @param ref_years target `transient_ref_years` (rain-factor reference)
#' @param from first date exported (the branch point, 1 July 2026)
#' @return data frame: agent, var, date, source_date, base, factor, value.
#'   Cells without VCSN data for a variable are skipped with a warning.
compute_catchment_scenario_daily <- function(vcsn_daily, cells, year_map, deltas, rain_factors,
                                             gcm, scenario, ref_years,
                                             from = as.Date("2026-07-01")) {
  dates <- transient_map_dates(year_map)
  dates <- dates[dates >= from]
  src <- transient_source_dates(dates, year_map)
  yr <- as.integer(format(dates, "%Y")); mo <- as.integer(format(dates, "%m"))
  d <- deltas[deltas$gcm == gcm & deltas$scenario == scenario, ]
  rf <- rain_factors[rain_factors$gcm == gcm & rain_factors$scenario == scenario, ]
  if (!nrow(d)) stop("no deltas for ", gcm, " ", scenario, call. = FALSE)
  out <- list()
  for (a in cells$agent) {
    for (v in names(CATCHMENT_EXPORT_VARS)) {
      base <- vcsn_daily[vcsn_daily$agent == a & vcsn_daily$var == v, ]
      if (!nrow(base)) {
        warning("no VCSN ", v, " for cell ", a, "; skipped", call. = FALSE)
        next
      }
      x <- base$value[match(src, base$date)]
      dv <- d[d$agent == a & d$cmip_var == c(rain = "pr", pet = "pet")[[v]],
              c("year", "month", "delta")]
      if (v == "rain") {
        ref <- rain_obs_reference(base$date, base$value, ref_years)
        f <- rain_intensity_multiplier(dates, x, dv, rf[rf$agent == a, ], ref)
      } else {
        f <- dv$delta[match(paste(yr, mo), paste(dv$year, dv$month))]
      }
      if (anyNA(f)) stop("missing ", v, " factor for cell ", a, call. = FALSE)
      out[[length(out) + 1]] <- data.frame(agent = a, var = v, date = dates, source_date = src,
                                           base = x, factor = f, value = x * f)
    }
  }
  do.call(rbind, out)
}

#' Write daily values as VCSN portal CSVs, one per cell and variable
#'
#' Copies the layout of the raw portal exports (data/raw/vcsn): the same
#' columns and product metadata, all fields quoted, CRLF line ends, calendar
#' years stacked newest first, each opened by a row with no validityTime.
#' `validityTime` is the UTC label: the NZ date minus one day at 12:00 (see
#' R/vcsn.R), so [read_vcsn_file()] reads back the original dates.
#'
#' @param daily data frame with agent, var, date, value (NZ dates)
#' @param raw_dir folder of raw portal CSVs (product metadata template)
#' @param out_dir output folder (created; existing CSVs in it are replaced)
#' @param digits decimals of `value` (the portal uses 1)
#' @return paths written
write_vcsn_portal_csv <- function(daily, raw_dir, out_dir, digits = 1) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  unlink(list.files(out_dir, pattern = "[.]csv$", full.names = TRUE))
  files <- character()
  for (v in unique(daily$var)) {
    key <- CATCHMENT_EXPORT_VARS[[v]]
    tmpl_file <- list.files(raw_dir, pattern = paste0("^[0-9]+_", key, "_.*[.]csv$"),
                            full.names = TRUE)[1]
    if (is.na(tmpl_file)) stop("no raw VCSN ", key, " file in ", raw_dir, call. = FALSE)
    tmpl <- data.table::fread(tmpl_file, nrows = 3, colClasses = "character", na.strings = NULL)
    tmpl <- as.data.frame(tmpl[nzchar(tmpl$validityTime), ][1, ])
    for (a in unique(daily$agent[daily$var == v])) {
      x <- daily[daily$agent == a & daily$var == v, ]
      x <- x[order(x$date), ]
      label <- x$date - 1
      blk <- as.integer(format(label, "%Y"))
      val <- ifelse(is.finite(x$value), as.character(round(x$value, digits)), "")
      rows <- list()
      for (y in sort(unique(blk), decreasing = TRUE)) {
        i <- which(blk == y)
        r <- tmpl[rep(1, length(i) + 1), , drop = FALSE]
        r$validityTime <- c("", format(label[i], "%m/%d/%Y 12:00:00"))
        r$value <- c("", val[i])
        r$endDate <- sprintf("12/31/%d 23:59:59", y)
        r$startDate <- sprintf("01/01/%d 00:00:00", y)
        r$featureId <- as.character(a)
        rows[[length(rows) + 1]] <- r
      }
      rows <- do.call(rbind, rows)
      f <- file.path(out_dir, sprintf("%d_%s_Rotorua District_%s_%s_%s.csv", a, key,
                                      tmpl$productId, min(x$date), max(x$date)))
      q <- function(s) paste0("\"", gsub("\"", "\"\"", s, fixed = TRUE), "\"")
      lines <- c(paste(q(names(rows)), collapse = ","),
                 do.call(paste, c(lapply(rows, q), sep = ",")))
      con <- file(f, open = "wb")
      writeLines(lines, con, sep = "\r\n")
      close(con)
      files <- c(files, f)
    }
  }
  files
}

#' Write a scenario and its control as one VCSN package for the catchment modellers
#'
#' One folder (and a zip of it) holding the scenario run and the control run,
#' each in its own subfolder of VCSN portal CSVs, plus a README that says both
#' must be run and the year map. The control holds the change at the
#' ensemble-median 2011 level (30-year window 1997-2026); its rain takes the
#' plain monthly ratio, as in the lake control. Scenario minus control is the
#' climate-change signal: weather sequence and model drift cancel.
#'
#' @inheritParams compute_catchment_scenario_daily
#' @param deltas the GCM deltas, PET factors and `catchment_control_deltas_df`, bound
#' @param control_scenario scenario name of the control in `deltas`
#' @param raw_dir raw VCSN portal folder (metadata template)
#' @param dir parent output folder; files go to `dir/vcsn_<gcm>_<scenario>_with_control/`
#' @return paths written (CSVs, README, year map, zip)
write_catchment_scenario_vcsn <- function(vcsn_daily, cells, year_map, deltas, rain_factors,
                                          gcm, scenario, ref_years, raw_dir,
                                          control_scenario = "control",
                                          dir = here::here("data", "processed", "catchment_climate"),
                                          from = as.Date("2026-07-01")) {
  name <- paste("vcsn", gcm, scenario, "with_control", sep = "_")
  pkg <- file.path(dir, name)
  unlink(pkg, recursive = TRUE)
  runs <- list(
    list(folder = paste("1_scenario", gcm, scenario, sep = "_"), gcm = gcm, scenario = scenario),
    list(folder = "2_control", gcm = "ensemble-median", scenario = control_scenario))
  csv <- character(); missing <- character(); rng <- NULL
  for (r in runs) {
    daily <- compute_catchment_scenario_daily(vcsn_daily, cells, year_map, deltas, rain_factors,
                                              r$gcm, r$scenario, ref_years, from)
    csv <- c(csv, write_vcsn_portal_csv(daily, raw_dir, file.path(pkg, r$folder)))
    missing <- union(missing, setdiff(paste(rep(cells$agent, each = 2), names(CATCHMENT_EXPORT_VARS)),
                                      paste(daily$agent, daily$var)))
    rng <- if (is.null(rng)) range(daily$date) else range(c(rng, daily$date))
  }
  hy <- c(as.integer(format(rng[1], "%Y")) + 1L, as.integer(format(rng[2], "%Y")))
  readme <- file.path(pkg, "README.md")
  writeLines(c(
    sprintf("# Climate-change rain and PET for the catchment model: %s %s", gcm, toupper(scenario)), "",
    sprintf("Built %s by the rotorua-pc10 pipeline (R/catchment_export.R).", format(Sys.Date())), "",
    "## Run both folders", "",
    "| Folder | What it is |", "|---|---|",
    sprintf("| `%s/` | The climate scenario: %s under %s |", runs[[1]]$folder, gcm, toupper(scenario)),
    sprintf("| `%s/` | The control: the same weather years with the change held at today's climate (1997-2026) |",
            runs[[2]]$folder), "",
    "Please run the catchment model **once with each folder**, starting both from the same",
    sprintf("saved state on %s (the end of your historical run). The effect of climate change is", format(rng[1])),
    "**scenario minus control**, not scenario minus history: both runs share the same weather",
    "sequence and model drift, which cancel in the difference. Please send back flows and",
    "loads from both runs.", "",
    "## The files", "",
    sprintf("- Period: %s to %s, hydrological years %d-%d (July-June).", rng[1], rng[2], hy[1], hy[2]),
    "- Each folder has one file per VCSN cell and variable (rain, PET), in the VCSN portal CSV",
    "  layout: same columns and product metadata as the raw exports. `validityTime` follows the",
    "  portal convention (UTC label, so the NZ date is the label + 1 day). Values have 1 decimal.",
    "  File names are the same in both folders, so your reader only needs pointing at a folder.",
    "- These are **synthetic** series, not observations, although the metadata columns",
    "  still read \"VCSN: Observed ...\" so existing readers work.",
    "",
    "## How they were made", "",
    "- Weather: each simulated hydrological year takes the VCSN weather of one observed",
    sprintf("  year, same month and day (`year_map.csv`); HY%d = Jul 1982 - Jun 1983. Same in both runs.", hy[1]),
    "- Scenario rain: VCSN rain x the month's GCM `pr` ratio, redistributed by heavy-rain",
    "  intensity factors so each month's mean change equals the `pr` ratio.",
    "- Scenario PET: VCSN Penman PET x the month's `pet` factor (NIWA downscaled PET, PETsrad).",
    "- Change factors: per cell, 30-year sliding window against 1980-2025.",
    "- Control: rain and PET x the ensemble-median factor of 2011 (window 1997-2026) for every",
    "  year; plain monthly rain ratio.",
    if (length(missing)) sprintf(
      "- **Not included (both runs):** %s: no VCSN data for it in the raw exports, so nothing to scale.",
      paste(missing, collapse = ", ")),
    if ("27344 rain" %in% missing)
      "  (The raw rain file named for cell 27344 is a copy of 27343, an export error; re-export it.)"
  ), readme)
  ym <- file.path(pkg, "year_map.csv")
  utils::write.csv(year_map, ym, row.names = FALSE)
  zip <- file.path(dir, paste0(name, ".zip"))
  unlink(zip)
  zip::zip(zip, name, root = dir, mode = "mirror")
  c(csv, readme, ym, zip)
}
