#' Inflows for a transient climate run, paired with the transient weather
#'
#' Each simulated date takes its inflow from the same calendar day of the ERA5
#' source year that supplied that date's weather (`year_map`), so flow and
#' rainfall stay physically paired. Source years with no inflow record (the
#' inflow series ends 2022-06-30) are replaced by a seeded draw from the years
#' that have one, matching leap-year class; the weather-flow pairing is lost for
#' those years only.
#'
#' Climate response (skipped when `deltas` is NULL, i.e. the control):
#'  - `HYD_flow` is multiplied by the monthly `MET_pprain` ratio of that year
#'    (concentrations are held, so loads scale with flow), unless
#'    `scale_flow = FALSE` (delivery tier T1: observed flows, in-lake climate only);
#'  - `HYD_temp`: with `stream_k` (e.g. stream_temp_k(), R/stream_temperature.R)
#'    each stream gets its own share k x the monthly `MET_tmpair` shift, and
#'    oxygen (saturation) and DIC (carbonate equilibrium) are recomputed at the
#'    new temperature (adjust_stream_temperature()); without it, every stream
#'    gets `temp_damp` x the shift (the pilot setting, 0.5, calibration/scenarios30).
#' Point-source inflows (`fixed`, e.g. geothermal, WWTP) are left unscaled.
#'
#' Alum (`alum_mode = "concentration"`, the default): the dosed inflows' ALU_ala
#' *concentration* is held at the latest year of the record (`alum_ref`,
#' 2021-07-01 to 2022-06-30), repeated by day of year in every simulated year and
#' every branch, whatever the flow. This avoids mapping a pre-dosing weather year
#' onto a zero dose. Note the historical record shows dosing is load-based (dose
#' load is uncorrelated with flow; concentration falls as flow rises), so holding
#' concentration makes the alum load scale with the scenario's flow.
#' `alum_mode = "load"` instead replaces the dose *load* (ALU_ala x HYD_flow) by
#' its mean-by-day-of-year over `alum_ref` and divides by the new flow (the
#' earlier setting, used with a 2016-2022 reference).
#' `alum_dose` (a dose scenario, see alum_scenario_dose() in
#' R/build_alum_scenarios.R) overrides both modes: a data frame of Date and one
#' L/day column per dosed stream, converted to ALU_ala with calc_alum_inflow()
#' after the flow is scaled. The dose is then a load, so annual tonnes of Al are
#' the same in every climate branch.
#' Other nutrient concentrations are carried over from the source year as-is,
#' so they reflect that year's historical loading (a known limitation).
#'
#' @param inflows named list of inflow data frames (Date, HYD_flow, HYD_temp, ...)
#' @param year_map output of build_transient_year_map()
#' @param deltas one gcm/scenario of gcm_transient_deltas_df, or NULL (control)
#' @param from,to dates to cover (include the spin-up)
#' @param alum_names inflows that receive alum
#' @param alum_ref length-2 Date vector, period defining the dose climatology
#' @param alum_mode "concentration" (hold the alum_ref ALU_ala concentration) or "load"
#' @param temp_damp fraction of the air-temperature shift given to stream temperature
#' @param fixed inflows whose flow and temperature do not respond to climate
#' @param seed RNG seed for substitute source years
#' @param alum_dose NULL, or data frame Date + one L/day column per stream in
#'   `alum_names` covering `from` to `to` (overrides `alum_mode`)
#' @param alum_ratio Al:P capacity multiplier passed to calc_alum_inflow() (target ratio_al_p)
#' @param stream_k NULL, or named vector of each inflow's share of the air-temperature
#'   change (stream_temp_k()); overrides `temp_damp`. Every non-fixed inflow must be named.
#'   Needs R/stream_temperature.R sourced.
#' @param scale_flow scale HYD_flow by the monthly rain ratio (pilot); FALSE keeps observed flows
#' @return named list of inflow data frames on the target dates
build_transient_inflows <- function(inflows, year_map, deltas = NULL, from, to,
                                    alum_names = c("Puarenga", "Utuhina"),
                                    alum_ref = as.Date(c("2021-07-01", "2022-06-30")),
                                    alum_mode = c("concentration", "load"),
                                    temp_damp = 0.5, fixed = c("Geothermal", "WWTP"),
                                    seed = 42, alum_dose = NULL, alum_ratio = 1,
                                    stream_k = NULL, scale_flow = TRUE) {
  alum_mode <- match.arg(alum_mode)
  if (!is.null(stream_k)) {
    if (!exists("adjust_stream_temperature", mode = "function"))
      stop("stream_k needs R/stream_temperature.R sourced", call. = FALSE)
    miss <- setdiff(setdiff(names(inflows), c(fixed, "Rainfall")), names(stream_k))
    if (length(miss)) stop("stream_k has no value for: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  is_leap <- function(y) (y %% 4 == 0 & y %% 100 != 0) | y %% 400 == 0
  inflows$Rainfall <- NULL
  from <- as.Date(from); to <- as.Date(to)

  # source years (map years: calendar or hydrological) with a full inflow record
  sm <- if (is.null(year_map$start_month)) 1L else year_map$start_month[1]
  yrs <- map_year_label(as.Date(inflows[[1]]$Date), sm)
  n <- table(yrs)
  have <- as.integer(names(n))[n == ifelse(is_leap(as.integer(names(n))), 366L, 365L)]

  ym <- year_map
  bad <- !ym$source_year %in% have
  if (any(bad)) {
    withr::with_seed(seed, {
      for (i in which(bad)) {
        pool <- have[is_leap(have) == is_leap(ym$target_year[i])]
        ym$source_year[i] <- pool[sample.int(length(pool), 1)]
      }
    })
    message(sum(bad), " of ", nrow(ym), " weather years had no inflow record; ",
            "substituted source years (weather-flow pairing lost for those).")
  }

  dates <- seq(from, to, by = "day")
  ty <- as.integer(format(dates, "%Y"))
  # calendar or hydrological map (start_month column of build_transient_year_map())
  src_date <- transient_source_dates(dates, ym)
  mon <- as.integer(format(dates, "%m"))
  md <- format(dates, "%m-%d")   # day of year of the simulated date (alum climatology)

  factor_for <- function(var) {
    if (is.null(deltas)) return(NULL)
    d <- deltas[deltas$variable == var, ]
    f <- d$delta[match(paste(ty, mon), paste(d$year, d$month))]
    if (anyNA(f)) stop("missing transient deltas for ", var, call. = FALSE)
    f
  }
  f_rain <- factor_for("MET_pprain")
  f_temp <- factor_for("MET_tmpair")

  lapply(stats::setNames(names(inflows), names(inflows)), function(nm) {
    d <- inflows[[nm]]
    out <- d[match(src_date, as.Date(d$Date)), , drop = FALSE]
    out$Date <- dates
    if ("ALU_ala" %in% names(d) && nm %in% alum_names) {
      r <- as.Date(d$Date) >= alum_ref[1] & as.Date(d$Date) <= alum_ref[2]
      v <- if (alum_mode == "load") d$ALU_ala[r] * d$HYD_flow[r] else d$ALU_ala[r]
      clim <- tapply(v, format(as.Date(d$Date)[r], "%m-%d"), mean, na.rm = TRUE)
      if (!"02-29" %in% names(clim) && "02-28" %in% names(clim))   # reference year has no leap day
        clim <- c(clim, "02-29" = unname(clim["02-28"]))
      out$ALU_ala <- as.numeric(clim[md])      # a concentration, or temporarily a load
      out$ALU_ala[is.na(out$ALU_ala)] <- 0
    }
    if (!nm %in% fixed) {
      if (!is.null(f_rain) && scale_flow) out$HYD_flow <- out$HYD_flow * f_rain
      if (!is.null(f_temp)) {
        out <- if (!is.null(stream_k)) adjust_stream_temperature(out, f_temp, unname(stream_k[nm]))
               else { out$HYD_temp <- out$HYD_temp + temp_damp * f_temp; out }
      }
    }
    if (!is.null(alum_dose) && "ALU_ala" %in% names(out) && nm %in% alum_names) {
      l <- alum_dose[[nm]][match(dates, as.Date(alum_dose$Date))]
      if (anyNA(l)) stop("alum_dose does not cover ", from, " to ", to, " for ", nm, call. = FALSE)
      # HYD_flow is m3/day here (as in the rotorua_inflow_list_matrix target)
      out$ALU_ala <- ifelse(out$HYD_flow > 0,
                            calc_alum_inflow(l, out$HYD_flow / 86400) * alum_ratio, 0)
    } else if (alum_mode == "load" && "ALU_ala" %in% names(out) && nm %in% alum_names)
      out$ALU_ala <- ifelse(out$HYD_flow > 0, out$ALU_ala / out$HYD_flow, 0)
    out
  })
}
