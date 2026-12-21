# Climate-scenario meteorology workflow (bias-correction -> delta-change ->
# disaggregation), following metscale::vignette("scenario-workflow").
# Order matters throughout: the ERA5-to-buoy correction is an absolute-level
# adjustment and must be applied to the baseline *before* the delta-change
# step, never folded into the delta itself.

#' Read the processed hourly ERA5-Land CSV into metscale's expected format
#'
#' The file's `Date` column is ISO 8601 UTC (`...Z`). This reads it as UTC
#' and relabels the timezone attribute to `tz` (a fixed offset, e.g.
#' `"Etc/GMT-12"` for NZST) without shifting the underlying instant, so
#' downstream local-time features (day-of-year fits, diurnal disaggregation)
#' use the right wall-clock hour.
#'
#' @param file path to the main hourly file, e.g.
#'   `data/processed/rotorua_era5_hourly_1972-2026.csv`
#' @param extend_file optional second file (e.g. `rotorua_era5_hourly.csv`,
#'   2011-2025; no rows are added now that the main file runs to 2026) used only for rows later than the last row of `file`; the two
#'   files are identical where they overlap. Only columns present in both are
#'   kept (the older file also has `MET_ppsnow`, which nothing uses).
#' @param lat,lon,tz attached as attributes, as `metscale` functions expect
read_era5_hourly_met <- function(file, lat, lon, tz = "Etc/GMT-12",
                                 extend_file = NULL) {
  era5 <- utils::read.csv(file, check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(extend_file)) {
    ext <- utils::read.csv(extend_file, check.names = FALSE, stringsAsFactors = FALSE)
    ext <- ext[ext$Date > max(era5$Date), ] # ISO 8601 strings sort chronologically
    cols <- intersect(names(era5), names(ext))
    era5 <- rbind(era5[, cols], ext[, cols])
  }
  era5$Date <- as.POSIXct(era5$Date, tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  attr(era5$Date, "tzone") <- tz
  era5 <- era5[!is.na(era5$Date), ]
  # The 1950-2026 file has a second row for every hour from 1968 on: all-NA in 1981-2022, and in
  # 1968-80 and Jan 2023 - Aug 2025 the same ERA5 values 12 h out (local time written as UTC; night
  # shortwave of up to ~770 W/m2). The correct copy is the first in file order, so drop all-NA rows
  # and keep the first row per hour, then check that no shifted data are left.
  met_cols <- setdiff(names(era5), "Date")
  n0 <- nrow(era5)
  era5 <- era5[rowSums(!is.na(era5[met_cols])) > 0, ]
  era5 <- era5[!duplicated(era5$Date), ]
  era5 <- era5[order(era5$Date), ]
  if (nrow(era5) < n0) message("read_era5_hourly_met: dropped ", n0 - nrow(era5),
                               " all-NA or duplicated hourly rows")
  if ("MET_radswd" %in% met_cols) {
    hr <- as.integer(format(era5$Date, "%H", tz = tz))
    night <- era5$MET_radswd[hr %in% 0:3]
    if (mean(night > 50, na.rm = TRUE) > 0.001)
      stop("read_era5_hourly_met: shortwave > 50 W/m2 between 00:00 and 03:00 local in ",
           round(100 * mean(night > 50, na.rm = TRUE), 2), "% of night hours; time-shifted rows remain")
  }
  # Source file stores MET_pprain in mm/hour; every other AEME MET_pprain
  # series in this pipeline (buoy, airport, PC10) is metres accumulated
  # over the row's own timestep, so convert here once rather than carrying
  # the mismatch downstream (era5_bias_correction doesn't correct pprain,
  # so an unconverted value would flow uncorrected into every scenario).
  if ("MET_pprain" %in% names(era5)) {
    era5$MET_pprain <- era5$MET_pprain / 1000
  }
  attr(era5, "tz")  <- tz
  attr(era5, "lat") <- lat
  attr(era5, "lon") <- lon
  era5
}

#' CMIP short name -> AEME MET_* name, and additive/ratio delta kind
#' Matches metscale's `.cmip6_var_table` and `vignette("scenario-workflow")`.
GCM_DELTA_KIND <- c(MET_tmpair = "add",   MET_radswd = "add",
                    MET_pprain = "ratio", MET_wndspd = "ratio",
                    MET_humrel = "ratio")

#' Monthly delta-change factors for one GCM, every scenario vs. its own
#' historical baseline, for one or more future windows
#'
#' Wraps [metscale::climate_point_monthly_climatology()] -- called once per
#' GCM (rather than pointing it at the whole multi-GCM directory) because it
#' assumes one file per variable/experiment; a shared directory would merge
#' same-named columns from different models. Change factors are additive
#' for temperature/shortwave and multiplicative (ratio) for the
#' bounded/skewed fields, matching `vignette("scenario-workflow")`.
#'
#' @param gcm single GCM name, as it appears in the CMIP6 file names
#' @param cmip6_files character vector of all cropped CMIP6 netCDF paths
#'   (across all GCMs) -- filtered internally to this `gcm`
#' @param lon,lat lake point coordinates
#' @param scenarios SSP scenario codes to compute deltas for
#' @param ref_years integer vector, historical reference window
#' @param future_windows named list of integer year-vectors, e.g.
#'   `list("2041-2070" = 2041:2070)`
#' @param vars AEME `MET_*` names to compute deltas for (must be named in
#'   [GCM_DELTA_KIND])
#'
#' @return data frame: gcm, scenario, window, variable, month, kind,
#'   hist_value, fut_value, delta -- one row per GCM/scenario/window/
#'   variable/month (empty if this GCM has no files for a scenario)
compute_gcm_monthly_deltas <- function(gcm, cmip6_files, lon, lat,
                                       scenarios, ref_years, future_windows,
                                       vars = names(GCM_DELTA_KIND)) {
  gcm_files <- cmip6_files[grepl(paste0("_", gcm, "_"), cmip6_files, fixed = FALSE)]
  if (!length(gcm_files)) {
    warning("no CMIP6 files found for GCM: ", gcm, call. = FALSE)
    return(data.frame())
  }

  hist_clim <- metscale::climate_point_monthly_climatology(
    gcm_files, lon = lon, lat = lat, vars = vars,
    experiments = "historical", years = ref_years, verbose = FALSE)

  out <- lapply(scenarios, function(scn) {
    scn_files <- gcm_files[grepl(paste0("_", scn, "_"), gcm_files)]
    if (!length(scn_files)) return(NULL)  # e.g. NZESM has no ssp585

    lapply(names(future_windows), function(win) {
      fut_clim <- metscale::climate_point_monthly_climatology(
        scn_files, lon = lon, lat = lat, vars = vars,
        experiments = scn, years = future_windows[[win]], verbose = FALSE)

      dplyr::inner_join(
        hist_clim |> dplyr::select(variable, month, hist_value = value),
        fut_clim  |> dplyr::select(variable, month, fut_value = value),
        by = c("variable", "month")
      ) |>
        dplyr::mutate(
          gcm      = gcm,
          scenario = scn,
          window   = win,
          kind     = GCM_DELTA_KIND[variable],
          delta    = dplyr::if_else(kind == "ratio", fut_value / hist_value,
                                    fut_value - hist_value)
        )
    }) |> dplyr::bind_rows()
  }) |> dplyr::bind_rows()

  out |>
    dplyr::select(gcm, scenario, window, variable, month, kind,
                  hist_value, fut_value, delta)
}

#' Apply one GCM/scenario's monthly delta-change factors to the
#' bias-corrected daily ERA5 baseline
#'
#' @param baseline the bias-corrected daily baseline (from
#'   `metscale::bias_correct_daily_baseline()`), with `MET_*` columns
#' @param deltas data frame for a single gcm/scenario/window, as returned by
#'   one row-group of [compute_gcm_monthly_deltas()] (columns `variable`,
#'   `month`, `delta`, `kind`)
#' @param lat,lon,elev,tz passed to `metscale::expand_met()` to regenerate
#'   the dependent MET_* variables after shifting the primary ones
apply_gcm_delta_to_baseline <- function(baseline, deltas, lat, lon, elev, tz) {
  mo  <- as.integer(format(baseline$Date, "%m"))
  out <- baseline
  for (v in unique(deltas$variable)) {
    dv <- deltas[deltas$variable == v, ]
    f  <- dv$delta[match(mo, dv$month)]
    # unname(): `kind` can carry names, which made identical(kind, "ratio") FALSE so every ratio-type delta
    # (rainfall, wind speed, humidity) was added to the baseline instead of multiplied
    kind <- unname(as.character(dv$kind[1]))
    out[[v]] <- if (identical(kind, "ratio")) out[[v]] * f else out[[v]] + f
  }
  .finalise_delta_met(out, lat, lon, elev, tz, base = baseline)
}

#' Clip to physical bounds and regenerate the dependent MET_* variables
#' after primary variables have been shifted by delta factors
#'
#' Longwave: expand_met() recomputes MET_radlwd from air temperature, humidity and a
#' cloud estimate, which runs about 7 W/m2 below ERA5's own longwave (found 22 Dec 2026:
#' it put every scenario lake about 0.4 C below the historical run, which uses ERA5
#' longwave, with far fewer stratified and anoxic days). With `base` (the same rows
#' before the deltas) the source day's longwave is kept and only the change expand_met()
#' predicts is added: LW = LW_base + (LW_expand(out) - LW_expand(base)). With no deltas
#' the longwave is then exactly ERA5's.
#' @param base the weather before the deltas (same rows as `out`), or NULL for the old
#'   behaviour (longwave entirely from expand_met())
.finalise_delta_met <- function(out, lat, lon, elev, tz, base = NULL) {
  if ("MET_humrel" %in% names(out))
    out$MET_humrel <- pmin(pmax(out$MET_humrel, 0), 100)
  for (v in intersect(c("MET_radswd", "MET_wndspd", "MET_pprain"), names(out)))
    out[[v]][is.finite(out[[v]]) & out[[v]] < 0] <- 0

  keep <- intersect(c("Date", "MET_radswd", "MET_tmpair", "MET_pprain",
                      "MET_humrel", "MET_wndspd", "MET_prsttn"), names(out))
  em <- metscale::expand_met(out[, keep], lat = lat, lon = lon, elev = elev, tz = tz)
  ## expand_met() always derives MET_wnddir/MET_wnduvu/MET_wnduvv, but with no
  ## direction in `keep` these are a fictitious constant-direction decomposition
  ## of MET_wndspd, not a real wind vector. Drop them so downstream disaggregation
  ## shapes MET_wndspd directly (as a plain scalar mean, like temperature) instead
  ## of taking metscale's wind-vector code path -- direction is not needed here
  ## and reconstructing it this way was distorting disaggregated wind speed.
  em[c("MET_wnddir", "MET_wnduvu", "MET_wnduvv")] <- NULL
  if (!is.null(base) && "MET_radlwd" %in% names(base)) {
    stopifnot(nrow(base) == nrow(out), nrow(em) == nrow(out))
    eb <- metscale::expand_met(base[, keep], lat = lat, lon = lon, elev = elev, tz = tz)
    em$MET_radlwd <- pmax(base$MET_radlwd + (em$MET_radlwd - eb$MET_radlwd), 0)
  }
  attr(em, "tz") <- tz; attr(em, "lat") <- lat; attr(em, "lon") <- lon
  em
}

# ---- Transient (trajectory) scenarios -------------------------------------
# The time-slice workflow above gives three fixed-climate snapshots per
# GCM/SSP, each on the same ERA5 weather. For long-term nutrient-loading
# questions (e.g. N reduction from 2032) the lake response is path-dependent,
# so the climate has to evolve through time alongside the loads. The
# transient workflow below builds ONE continuous series per GCM/SSP:
#   1. a year-by-year sequence of real ERA5 weather (shuffled, same for every
#      scenario so differences between runs are the climate signal only),
#   2. monthly delta factors that change every year, from a sliding window
#      along the GCM's own historical -> SSP trajectory,
#   3. the same delta -> expand_met -> disaggregate chain as the slices.

#' Year-by-year monthly delta-change factors along a GCM trajectory
#'
#' For each target year, the "future" climatology is the monthly mean over a
#' sliding window of `window_length` years centred on that year, taken from
#' the GCM's `historical` experiment up to `hist_end` and from the scenario
#' experiment after it; the delta is that against the same fixed historical
#' reference climatology used by [compute_gcm_monthly_deltas()]. Windows that
#' would run past `end_year` are truncated there rather than shifted back
#' (shifting held the last ~15 years of the trajectory flat and under-warmed
#' the end of the run by ~0.6 degC under ssp585). The final years are
#' therefore averaged over fewer years (down to ~16 at 2099; see `n_years`)
#' and still lag the underlying trend by up to ~6 years of change.
#'
#' The point series is read once per GCM with
#' [metscale::extract_climate_point()] and averaged to year x month locally,
#' rather than calling [metscale::climate_point_monthly_climatology()] once
#' per year (~100 netCDF passes per GCM/SSP).
#'
#' @param gcm single GCM name, as in the CMIP6 file names
#' @param cmip6_files all cropped CMIP6 netCDF paths (filtered to `gcm`)
#' @param lon,lat lake point
#' @param scenarios SSP codes
#' @param ref_years reference years: calendar years of the joined historical + SSP series (the pool years 1980-2025 for the scenario runs)
#' @param target_years years to produce deltas for
#' @param window_length sliding-window length, years
#' @param vars AEME `MET_*` names (must be in [GCM_DELTA_KIND])
#' @param hist_end last year of the `historical` experiment
#' @param end_year last year of the SSP experiments
#' @param full_window_only drop target years whose window is cut short by the end of
#'   the GCM record (window y-14..y+15 needs data to y+15: with series ending in 2099,
#'   the last full year is 2084). The truncated windows lag the GCM trend by about
#'   0.1 degC in 2085-99 (website/forcing-method-comparison.qmd), so the scenario
#'   period ends with the last full window instead.
#' @return data frame: gcm, scenario, year, variable, month, kind, hist_value,
#'   fut_value, delta, n_years (years actually found in the window)
compute_gcm_transient_deltas <- function(gcm, cmip6_files, lon, lat, scenarios,
                                         ref_years, target_years,
                                         window_length = 30,
                                         vars = names(GCM_DELTA_KIND),
                                         hist_end = 2014, end_year = 2100,
                                         full_window_only = TRUE) {
  gcm_files <- cmip6_files[grepl(paste0("_", gcm, "_"), cmip6_files, fixed = FALSE)]
  if (!length(gcm_files)) {
    warning("no CMIP6 files found for GCM: ", gcm, call. = FALSE)
    return(data.frame())
  }

  pt <- metscale::extract_climate_point(
    gcm_files, lon = lon, lat = lat, vars = vars,
    experiments = c("historical", scenarios), verbose = FALSE)

  transient_deltas_from_point(pt, gcm = gcm, scenarios = scenarios, ref_years = ref_years,
                              target_years = target_years, window_length = window_length,
                              vars = vars, hist_end = hist_end, end_year = end_year,
                              full_window_only = full_window_only)
}

#' Sliding-window deltas from one extracted GCM point series
#'
#' The calculation behind [compute_gcm_transient_deltas()], shared with the
#' catchment cells ([compute_catchment_gcm_climate()]) so both use one method.
#'
#' @param pt output of [metscale::extract_climate_point()] (Date, experiment, `vars`)
#' @inheritParams compute_gcm_transient_deltas
transient_deltas_from_point <- function(pt, gcm, scenarios, ref_years, target_years,
                                        window_length = 30, vars = names(GCM_DELTA_KIND),
                                        hist_end = 2014, end_year = 2100,
                                        full_window_only = TRUE) {
  ym <- pt |>
    tidyr::pivot_longer(dplyr::all_of(vars), names_to = "variable", values_to = "value") |>
    dplyr::mutate(year  = as.integer(format(Date, "%Y")),
                  month = as.integer(format(Date, "%m"))) |>
    dplyr::group_by(experiment, variable, year, month) |>
    dplyr::summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

  win_tbl <- lapply(target_years, function(y) {
    start <- y - window_length %/% 2 + 1
    data.frame(year_target = y, year = start:min(start + window_length - 1, end_year))
  }) |> dplyr::bind_rows()

  lapply(intersect(scenarios, unique(ym$experiment)), function(scn) {
    combo <- ym |>
      dplyr::filter((experiment == "historical" & year <= hist_end) |
                      (experiment == scn & year > hist_end))
    # Reference climatology from the same joined series, so a reference that runs
    # past hist_end (the pool years, 1980-2025; decision Dec 17 2026) takes this
    # SSP's years. A reference inside the historical experiment is unchanged.
    ref <- combo |>
      dplyr::filter(year %in% ref_years) |>
      dplyr::group_by(variable, month) |>
      dplyr::summarise(hist_value = mean(value, na.rm = TRUE), .groups = "drop")

    win_tbl |>
      dplyr::inner_join(combo, by = "year", relationship = "many-to-many") |>
      dplyr::group_by(year_target, variable, month) |>
      dplyr::summarise(fut_value = mean(value, na.rm = TRUE),
                       n_years = dplyr::n_distinct(year[!is.na(value)]), .groups = "drop") |>
      dplyr::inner_join(ref, by = c("variable", "month")) |>
      dplyr::mutate(
        gcm      = gcm,
        scenario = scn,
        year     = year_target,
        # unname(): see apply_gcm_delta_to_baseline()
        kind     = unname(GCM_DELTA_KIND[variable]),
        delta    = dplyr::if_else(kind == "ratio", fut_value / hist_value,
                                  fut_value - hist_value)
      ) |>
      dplyr::select(gcm, scenario, year, variable, month, kind,
                    hist_value, fut_value, delta, n_years) |>
      dplyr::filter(!full_window_only | n_years == window_length) |>
      # a year is kept only if every variable and month has its full window
      dplyr::group_by(year) |>
      dplyr::filter(!full_window_only | dplyr::n() == length(vars) * 12) |>
      dplyr::ungroup()
  }) |> dplyr::bind_rows()
}

#' Calendar years that are fully present in a daily series
complete_years <- function(daily) {
  yr <- as.integer(format(daily$Date, "%Y"))
  n  <- table(yr)
  yrs <- as.integer(names(n))
  full <- ifelse((yrs %% 4 == 0 & yrs %% 100 != 0) | yrs %% 400 == 0, 366L, 365L)
  yrs[n == full]
}

#' Map each simulated year to a real ERA5 weather year
#'
#' Source years are drawn in shuffled cycles (every source year is used about
#' equally often, and the same year is not repeated at a fixed lag the way a
#' simple loop would), with leap-year targets drawn only from leap-year
#' sources so no 29 February has to be invented or dropped. The mapping
#' depends only on `seed`, so every GCM/SSP (and the no-delta control) sees
#' identical weather.
#'
#' **Balanced map (optional).** With `strata` and/or `score` and `windows`,
#' candidate maps are drawn as above until every window matches the pool:
#' each stratum's count (e.g. ENSO phase) within `strata_tol` years of its
#' pool share x window length, and the window mean of `score` (e.g. annual
#' catchment rain) within `score_tol` (relative) of the pool mean. The first
#' map that passes is kept; it still depends only on `seed`. Without these
#' arguments the result is identical to the unbalanced map for the same seed.
#'
#' **Fixed years (optional).** `fixed` forces chosen target years to chosen
#' source years (e.g. the first scenario year to an El Nino year when one is
#' under way at the branch point). They are set in every candidate map, so
#' the balance check counts them; the other years are drawn as before, and a
#' map is redrawn if a fixed source year recurs within `fixed_gap` years of
#' its fixed slot.
#'
#' @param target_years simulated years
#' @param source_years complete ERA5 baseline years to draw from
#' @param seed RNG seed (restored on exit; the global RNG state is untouched)
#' @param strata named vector (names = source years) of a class per year, or NULL
#' @param score named numeric (names = source years), or NULL
#' @param windows named list of integer vectors of target years to balance
#' @param strata_tol allowed departure of each class count, in years
#' @param score_tol allowed relative departure of the window mean score
#' @param max_tries give up after this many candidate maps
#' @param fixed named integer vector (names = target years, values = source
#'   years), or NULL. Leap and non-leap years must match.
#' @param fixed_gap minimum distance (years) before a fixed source year recurs
#' @param start_month first month of a map year: 1 = calendar years, 7 =
#'   hydrological years (July-June) labelled by the year they end in. With 7,
#'   a year's leap class is that of its February (the label year), so the
#'   leap-year rule above holds unchanged. Stored in the `start_month` column
#'   and used by [transient_source_dates()].
#' @return data frame: target_year, source_year, start_month (balanced maps
#'   carry attribute "balance": tries and the per-window check table)
build_transient_year_map <- function(target_years, source_years, seed = 42,
                                     strata = NULL, score = NULL, windows = NULL,
                                     strata_tol = 1, score_tol = 0.01,
                                     max_tries = 1e5, fixed = NULL,
                                     fixed_gap = 10, start_month = 1L) {
  is_leap <- function(y) (y %% 4 == 0 & y %% 100 != 0) | y %% 400 == 0
  if (!is.null(fixed)) {
    fy <- as.integer(names(fixed)); fixed <- as.integer(fixed)
    if (anyNA(fy) || any(!fy %in% target_years))
      stop("names(fixed) must be target years", call. = FALSE)
    if (any(!fixed %in% source_years))
      stop("fixed source years must be in source_years", call. = FALSE)
    if (any(is_leap(fy) != is_leap(fixed)))
      stop("fixed years must match in leap-year class", call. = FALSE)
    fix_at <- match(fy, target_years)
  }
  draw <- function(pool, n) {
    if (n == 0) return(integer(0))
    if (!length(pool)) stop("no source years available for this leap-year class",
                            call. = FALSE)
    out <- integer(0)
    while (length(out) < n) out <- c(out, pool[sample.int(length(pool))])
    out[seq_len(n)]
  }
  leap <- is_leap(target_years)
  one_map <- function() {
    src <- integer(length(target_years))
    src[leap]  <- draw(source_years[is_leap(source_years)],  sum(leap))
    src[!leap] <- draw(source_years[!is_leap(source_years)], sum(!leap))
    if (!is.null(fixed)) src[fix_at] <- fixed
    src
  }
  fixed_ok <- function(src) {
    if (is.null(fixed)) return(TRUE)
    for (k in seq_along(fix_at)) {
      near <- abs(target_years - target_years[fix_at[k]]) < fixed_gap
      near[fix_at[k]] <- FALSE
      if (any(src[near] == fixed[k])) return(FALSE)
    }
    TRUE
  }
  balance <- !is.null(windows) && (!is.null(strata) || !is.null(score))
  if (!balance) {
    src <- withr::with_seed(seed, {
      repeat { src <- one_map(); if (fixed_ok(src)) break }
      src
    })
    res <- data.frame(target_year = target_years, source_year = src,
                      start_month = as.integer(start_month))
    if (!is.null(fixed)) attr(res, "fixed") <- setNames(fixed, fy)
    return(res)
  }

  key <- as.character(source_years)
  if (!is.null(strata) && anyNA(strata[key]))
    stop("strata missing for source years: ",
         paste(source_years[is.na(strata[key])], collapse = ", "), call. = FALSE)
  if (!is.null(score) && anyNA(score[key]))
    stop("score missing for source years: ",
         paste(source_years[is.na(score[key])], collapse = ", "), call. = FALSE)
  if (any(!unlist(windows) %in% target_years))
    stop("windows must lie within target_years", call. = FALSE)
  classes <- if (!is.null(strata)) sort(unique(strata[key]))
  share <- if (!is.null(strata)) table(factor(strata[key], classes)) / length(key)
  score_mean <- if (!is.null(score)) mean(score[key])

  check <- function(src) {
    rows <- lapply(names(windows), function(w) {
      s <- as.character(src[match(windows[[w]], target_years)])
      n <- length(s)
      res <- data.frame(window = w, ok = TRUE)
      if (!is.null(strata)) {
        cnt <- table(factor(strata[s], classes))
        dev <- as.numeric(cnt) - as.numeric(share) * n
        res$ok <- all(abs(dev) <= strata_tol)
        res[paste0("n_", gsub("[^A-Za-z]", "_", classes))] <- as.list(as.numeric(cnt))
        res[paste0("pool_", gsub("[^A-Za-z]", "_", classes))] <- as.list(round(as.numeric(share) * n, 1))
      }
      if (!is.null(score)) {
        rel <- mean(score[s]) / score_mean - 1
        res$ok <- res$ok && abs(rel) <= score_tol
        res$score_rel <- round(rel, 4)
      }
      res
    })
    do.call(rbind, rows)
  }

  out <- withr::with_seed(seed, {
    for (i in seq_len(max_tries)) {
      src <- one_map()
      if (!fixed_ok(src)) next
      ch <- check(src)
      if (all(ch$ok)) break
    }
    list(src = src, ch = ch, tries = i)
  })
  if (!all(out$ch$ok))
    stop("no balanced year map in ", max_tries, " tries; loosen strata_tol or score_tol",
         call. = FALSE)
  res <- data.frame(target_year = target_years, source_year = out$src,
                    start_month = as.integer(start_month))
  attr(res, "balance") <- list(tries = out$tries, windows = out$ch,
                               strata_tol = strata_tol, score_tol = score_tol)
  if (!is.null(fixed)) attr(res, "fixed") <- setNames(fixed, fy)
  res
}

#' Map year label of a date (calendar or hydrological year ending in the label)
map_year_label <- function(dates, start_month = 1L) {
  y <- as.integer(format(dates, "%Y")); m <- as.integer(format(dates, "%m"))
  if (start_month == 1L) y else y + (m >= start_month)
}

#' Dates covered by a year map
transient_map_dates <- function(year_map) {
  s <- if (is.null(year_map$start_month)) 1L else year_map$start_month[1]
  first <- min(year_map$target_year); last <- max(year_map$target_year)
  if (s == 1L) seq(as.Date(paste0(first, "-01-01")), as.Date(paste0(last, "-12-31")), by = "day")
  else seq(as.Date(sprintf("%d-%02d-01", first - 1L, s)),
           as.Date(sprintf("%d-%02d-01", last, s)) - 1, by = "day")
}

#' Source date of each target date under a year map
#'
#' Same month and day, shifted by (source - target) years of the map year that
#' holds the date. Works for calendar (`start_month` 1) and hydrological maps.
transient_source_dates <- function(dates, year_map) {
  s <- if (is.null(year_map$start_month)) 1L else year_map$start_month[1]
  lab <- map_year_label(dates, s)
  src <- year_map$source_year[match(lab, year_map$target_year)]
  if (anyNA(src)) stop("year_map does not cover ", min(dates[is.na(src)]), call. = FALSE)
  y <- as.integer(format(dates, "%Y")) + (src - lab)
  as.Date(paste0(y, format(dates, "-%m-%d")))
}

#' Stitch the ERA5 daily baseline into a continuous series on target dates
#'
#' @param baseline bias-corrected daily baseline (one row per day)
#' @param year_map output of [build_transient_year_map()] (calendar or
#'   hydrological years, from its `start_month` column)
build_transient_weather <- function(baseline, year_map) {
  dates <- transient_map_dates(year_map)
  src <- transient_source_dates(dates, year_map)
  i <- match(src, as.Date(baseline$Date))
  if (anyNA(i)) stop("baseline lacks source dates, e.g. ", src[is.na(i)][1], call. = FALSE)
  out <- baseline[i, , drop = FALSE]
  tz <- attr(baseline$Date, "tzone")
  out$Date <- if (inherits(baseline$Date, "POSIXct")) {
    as.POSIXct(format(dates), tz = if (is.null(tz) || !nzchar(tz)) "UTC" else tz)
  } else dates
  rownames(out) <- NULL
  out
}

#' Apply year-varying monthly deltas to a stitched weather series
#'
#' @param weather output of [build_transient_weather()]
#' @param deltas one gcm/scenario of [compute_gcm_transient_deltas()]
#'   (columns `variable`, `year`, `month`, `delta`, `kind`); `NULL` gives the
#'   no-delta control (stationary baseline climate)
#' @param rain_factors that branch's [compute_rain_quantile_factors()] (R/rain_intensity.R),
#'   or `NULL` for the plain monthly rain ratio. With factors, the monthly rain ratio is
#'   redistributed by intensity (heavy days follow the GCM's change in heavy rain) while
#'   the monthly mean change stays the delta's.
#' @param rain_ref [rain_obs_reference()] of the ERA5 baseline; needed with `rain_factors`
#' @inheritParams apply_gcm_delta_to_baseline
apply_transient_deltas_to_baseline <- function(weather, deltas, lat, lon, elev, tz,
                                               rain_factors = NULL, rain_ref = NULL) {
  out <- weather
  if (!is.null(deltas) && nrow(deltas)) {
    key <- paste(as.integer(format(out$Date, "%Y")), as.integer(format(out$Date, "%m")))
    for (v in unique(deltas$variable)) {
      dv <- deltas[deltas$variable == v, ]
      f  <- dv$delta[match(key, paste(dv$year, dv$month))]
      if (anyNA(f)) stop("missing transient deltas for ", v, call. = FALSE)
      kind <- unname(as.character(dv$kind[1]))
      if (v == "MET_pprain" && !is.null(rain_factors) && nrow(rain_factors)) {
        if (is.null(rain_ref)) stop("rain_factors need rain_ref", call. = FALSE)
        f <- rain_intensity_multiplier(as.Date(out$Date), out[[v]] * 1000,
                                       dv[, c("year", "month", "delta")], rain_factors, rain_ref)
      }
      out[[v]] <- if (identical(kind, "ratio")) out[[v]] * f else out[[v]] + f
    }
  }
  .finalise_delta_met(out, lat, lon, elev, tz, base = weather)
}

#' Lake control deltas: one year's change held
#'
#' Median over all GCM x SSP branches of each variable's `year_ref` monthly
#' delta, repeated for every target year. Same definition as
#' [catchment_control_deltas()], so the lake and catchment controls match.
#' `year_ref = 2011` (window 1997-2026) gives the climate of the last 30
#' years, the reporting baseline (decision 16 Dec 2026); 2026 gives today's.
lake_control_deltas <- function(deltas_df, target_years, year_ref = 2011,
                                scenario = "control") {
  d <- as.data.frame(deltas_df[deltas_df$year == year_ref, c("variable", "kind", "month", "delta")])
  if (!nrow(d)) stop("no deltas for year ", year_ref, call. = FALSE)
  med <- stats::aggregate(delta ~ variable + kind + month, d, stats::median)
  out <- merge(med, data.frame(year = target_years), by = NULL)
  out$gcm <- "ensemble-median"; out$scenario <- scenario
  out[c("gcm", "scenario", "year", "month", "variable", "kind", "delta")]
}

#' One transient scenario's daily met: stitched ERA5 weather + trajectory deltas
#'
#' @param baseline `era5_corrected_daily_baseline`
#' @param year_map output of [build_transient_year_map()]
#' @param deltas_df all GCMs/scenarios of [compute_gcm_transient_deltas()]
#' @param gcm,scenario which trajectory. `scenario = "control"` holds the
#'   ensemble-median 2011 change (climate of 1997-2026) every year,
#'   `"control2026"` the 2026 change (as [catchment_control_deltas()] does for
#'   the catchment); `scenario = "nodelta"` applies no change at all.
#' @param rain_factors_df all GCMs/scenarios of [compute_rain_quantile_factors()]
#'   (columns gcm, scenario, year, season, tau, factor), or `NULL` for plain monthly
#'   rain ratios. A branch with no factors (NZESM: interpolated daily rain) falls back
#'   to the plain ratio.
#' @param rain_ref [rain_obs_reference()] of `baseline`
build_transient_daily_met <- function(baseline, year_map, deltas_df, gcm, scenario,
                                      lat, lon, elev, tz,
                                      rain_factors_df = NULL, rain_ref = NULL,
                                      control_ref_years = c(control = 2011L, control2026 = 2026L)) {
  weather <- build_transient_weather(baseline, year_map)
  d <- if (identical(scenario, "nodelta")) {
    NULL
  } else if (scenario %in% names(control_ref_years)) {
    lake_control_deltas(deltas_df, target_years = unique(deltas_df$year),
                        year_ref = control_ref_years[[scenario]], scenario = scenario)
  } else {
    deltas_df[deltas_df$gcm == gcm & deltas_df$scenario == scenario, ]
  }
  # control rain: plain monthly ratio (no GCM's intensity factors), as for the catchment
  rf <- if (is.null(rain_factors_df) || scenario %in% c(names(control_ref_years), "nodelta")) NULL else
    rain_factors_df[rain_factors_df$gcm == gcm & rain_factors_df$scenario == scenario, ]
  apply_transient_deltas_to_baseline(weather, d, lat, lon, elev, tz,
                                     rain_factors = rf, rain_ref = rain_ref)
}

#' Disaggregate a scenario's daily met to hourly, wind as a plain scalar
#'
#' Strips the wind direction/vector columns from the donor so
#' `disaggregate_met_to_hourly()` shapes `MET_wndspd` directly (see
#' [.finalise_delta_met()]).
disaggregate_scenario_met <- function(daily, donor, lat, lon, elev, tz, seed = 42) {
  donor[intersect(c("MET_wnddir", "MET_wnduvu", "MET_wnduvv"), names(donor))] <- NULL
  metscale::disaggregate_met_to_hourly(
    daily, donor = donor, method = "fragments", swr = "clearsky",
    lat = lat, lon = lon, elev = elev, tz = tz, seed = seed,
    expand = TRUE, verbose = FALSE)
}
