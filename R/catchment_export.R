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

#' Write every scenario and one shared control as a VCSN package for the catchment modellers
#'
#' One folder (and a zip of it) with one subfolder of VCSN portal CSVs per run:
#' `control/` and `<gcm>_<scenario>/` for each branch, plus a README that says
#' how to run them, `runs.csv` (the run list) and the year map. The control is
#' the same for every branch, so it is written, and run, once. It holds the
#' change at the ensemble-median 2011 level (30-year window 1997-2026); its rain
#' takes the plain monthly ratio, as in the lake control. Scenario minus control
#' is the climate-change signal: weather sequence and model drift cancel.
#'
#' @inheritParams compute_catchment_scenario_daily
#' @param deltas the GCM deltas, PET factors and `catchment_control_deltas_df`, bound
#' @param gcms,scenarios the branches: every combination is written
#' @param control_scenario scenario name of the control in `deltas`
#' @param raw_dir raw VCSN portal folder (metadata template)
#' @param dir parent output folder
#' @param name package folder and zip name; an existing one is replaced
#' @param claude_md guide copied into the package as CLAUDE.md
#' @param lapply_fun `lapply`, or a parallel equivalent (one call per run)
#' @return paths written (CSVs, README, run list, year map, zip)
write_catchment_vcsn_package <- function(vcsn_daily, cells, year_map, deltas, rain_factors,
                                         gcms, scenarios, ref_years, raw_dir,
                                         control_scenario = "control",
                                         dir = here::here("data", "processed", "catchment_climate"),
                                         name = "vcsn_climate_scenarios",
                                         from = as.Date("2026-07-01"), lapply_fun = lapply,
                                         claude_md = here::here("calibration", "catchment_forcing", "package_CLAUDE.md")) {
  pkg <- file.path(dir, name)
  unlink(pkg, recursive = TRUE)
  br <- expand.grid(scenario = scenarios, gcm = gcms, stringsAsFactors = FALSE)
  runs <- rbind(
    data.frame(folder = "control", type = "control", gcm = "ensemble-median", scenario = control_scenario),
    data.frame(folder = paste(br$gcm, br$scenario, sep = "_"), type = "scenario",
               gcm = br$gcm, scenario = br$scenario))
  jobs <- lapply(seq_len(nrow(runs)), function(i) {
    g <- runs$gcm[i]; s <- runs$scenario[i]
    list(folder = runs$folder[i], gcm = g, scenario = s,
         deltas = deltas[deltas$gcm == g & deltas$scenario == s, ],
         rain_factors = rain_factors[rain_factors$gcm == g & rain_factors$scenario == s, ])
  })
  vcsn <- vcsn_daily[vcsn_daily$var %in% names(CATCHMENT_EXPORT_VARS) & vcsn_daily$agent %in% cells$agent, ]
  # evaluate lazy arguments here: parallel workers cannot
  force(year_map); force(ref_years); force(raw_dir); force(from)
  res <- lapply_fun(jobs, function(j) {
    daily <- compute_catchment_scenario_daily(vcsn, cells, year_map, j$deltas, j$rain_factors,
                                              j$gcm, j$scenario, ref_years, from)
    list(csv = write_vcsn_portal_csv(daily, raw_dir, file.path(pkg, j$folder)),
         have = unique(paste(daily$agent, daily$var)), rng = range(daily$date))
  })
  missing <- setdiff(paste(rep(cells$agent, each = length(CATCHMENT_EXPORT_VARS)), names(CATCHMENT_EXPORT_VARS)),
                     Reduce(intersect, lapply(res, `[[`, "have")))
  rng <- range(do.call(c, lapply(res, `[[`, "rng")))
  hy <- as.integer(format(rng, "%Y")) + c(1L, 0L)
  src1 <- transient_source_dates(rng[1], year_map)
  n_sc <- sum(runs$type == "scenario")
  readme <- file.path(pkg, "README.md")
  writeLines(c(
    "# Climate-change rain and PET for the catchment model", "",
    sprintf("Built %s by the rotorua-pc10 pipeline (R/catchment_export.R).", format(Sys.Date())), "",
    sprintf("## What to run: %d runs (%d scenarios + 1 control)", nrow(runs), n_sc), "",
    "| Folder | What it is |", "|---|---|",
    "| `control/` | The control: the same weather years, with the climate held at the average of the last 30 years (1997-2026) |",
    sprintf("| `<GCM>_<SSP>/` (%d folders) | The climate scenarios: %d climate models (%s) x %d emissions pathways (%s) |",
            n_sc, length(gcms), paste(gcms, collapse = ", "), length(scenarios),
            paste(toupper(scenarios), collapse = ", ")), "",
    "1. Run the catchment model **once with each folder**, always starting from the same saved",
    sprintf("   state on %s (the end of your historical run).", format(rng[1])),
    "2. Run the control **only once**: the same control is compared with every scenario.",
    "3. The effect of climate change is **scenario minus control**, not scenario minus history.",
    "   All runs share the same weather sequence and model drift, which cancel in the difference.",
    "4. Please send back flows and loads from every run, labelled with the folder name.", "",
    "**File names are the same in every folder**, so your reader only needs pointing at a",
    "folder, but keep the folders apart. `runs.csv` lists them.", "",
    "## The files", "",
    sprintf("- Period: %s to %s, hydrological years %d-%d (July-June).", rng[1], rng[2], hy[1], hy[2]),
    "- Each folder has one file per VCSN cell and variable (rain, PET), in the VCSN portal CSV",
    "  layout: same columns and product metadata as the raw exports. `validityTime` follows the",
    "  portal convention (UTC label, so the NZ date is the label + 1 day). Values have 1 decimal.",
    "- These are **synthetic** series, not observations, although the metadata columns",
    "  still read \"VCSN: Observed ...\" so existing readers work.", "",
    "## How they were made", "",
    "- Weather: each simulated hydrological year takes the VCSN weather of one observed",
    sprintf("  year, same month and day (`year_map.csv`); HY%d starts on the weather of %s. Same in every run.",
            hy[1], format(src1)),
    "- Scenario rain: VCSN rain x the month's GCM `pr` ratio, redistributed by heavy-rain",
    "  intensity factors. The ratio is met on average over the 1980-2025 days, so a single",
    "  month can differ from it.",
    "- Scenario PET: VCSN Penman PET x the month's `pet` factor (NIWA downscaled PET, PETsrad).",
    "- Change factors: per cell, 30-year sliding window against 1980-2025.",
    "- Control: rain and PET x the ensemble-median factor of 2011 (window 1997-2026) for every",
    "  year; plain monthly rain ratio.",
    if (length(missing)) sprintf(
      "- **Not included (any run):** %s: no VCSN data for it in the raw exports, so nothing to scale.",
      paste(missing, collapse = ", ")),
    if ("27344 rain" %in% missing)
      "  (The raw rain file named for cell 27344 is a copy of 27343, an export error; re-export it.)"
  ), readme)
  runs_csv <- file.path(pkg, "runs.csv")
  utils::write.csv(runs, runs_csv, row.names = FALSE)
  # guide for a Claude agent working from the package alone; its reader check values
  # (control, cell 27327) must be updated if the control or the year map changes
  guide <- file.path(pkg, "CLAUDE.md")
  if (!file.copy(claude_md, guide, overwrite = TRUE)) stop("cannot copy ", claude_md, call. = FALSE)
  ym <- file.path(pkg, "year_map.csv")
  utils::write.csv(year_map, ym, row.names = FALSE)
  zip <- file.path(dir, paste0(name, ".zip"))
  unlink(zip)
  zip::zip(zip, name, root = dir, mode = "mirror")
  c(unlist(lapply(res, `[[`, "csv")), readme, guide, runs_csv, ym, zip)
}
