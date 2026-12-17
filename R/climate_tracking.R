# Annual climate anomalies at the lake: observed forcing vs CMIP6 ----
#
# Which scenario is the recent climate tracking? Both series are expressed as
# hydrological-year (July-June) anomalies from their own HY1985-2014 mean, the
# same reference the deltas use, so each GCM's absolute bias drops out.
# Temperature is additive (degC); rain and wind are ratios (%).
# Used by the tracking figure on website/climate-impact-strategy.qmd.

TRACKING_VARS <- c(MET_tmpair = "diff", MET_pprain = "ratio", MET_wndspd = "ratio")

#' Hydrological-year annual values from a daily or monthly series
#'
#' Rain (m/day) becomes an annual total in mm; other variables a day-weighted
#' annual mean. Only years with all 12 months are kept.
#' @param x data frame with `Date` and the `vars` columns
#' @param n_days days represented by each row (1 for daily; days in month for monthly)
annual_hy <- function(x, vars, start_month = 7L, n_days = 1) {
  x$n_days <- n_days
  x$hy <- map_year_label(x$Date, start_month)
  x$mon <- as.integer(format(x$Date, "%m"))
  lapply(vars, function(v) {
    k <- !is.na(x[[v]])
    w <- x$n_days[k]
    a <- data.frame(hy = x$hy[k], val = x[[v]][k] * w, w = w, mon = x$mon[k])
    out <- dplyr::summarise(dplyr::group_by(a, hy),
                            value = if (v == "MET_pprain") sum(val) * 1000 else sum(val) / sum(w),
                            n_mon = dplyr::n_distinct(mon), days = sum(w), .groups = "drop")
    out <- out[out$n_mon == 12 & out$days >= 365, ]
    data.frame(hy = out$hy, variable = v, value = out$value)
  }) |> dplyr::bind_rows()
}

#' Anomaly of annual values from their mean over `ref_years`
add_anomaly <- function(a, ref_years, group = character()) {
  a |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group, "variable")))) |>
    dplyr::mutate(ref = mean(value[hy %in% ref_years]),
                  anomaly = ifelse(TRACKING_VARS[variable] == "ratio",
                                   100 * (value / ref - 1), value - ref)) |>
    dplyr::ungroup()
}

#' CMIP6 annual anomalies at the lake point, one GCM, every SSP
#'
#' Same extraction as the deltas ([compute_gcm_transient_deltas()]): the
#' historical experiment to `hist_end`, the SSP after it.
gcm_tracking_annual <- function(gcm, cmip6_files, lon, lat, scenarios,
                                ref_years = 1985:2014, start_month = 7L,
                                hist_end = 2014, vars = names(TRACKING_VARS)) {
  gcm_files <- cmip6_files[grepl(paste0("_", gcm, "_"), cmip6_files)]
  pt <- metscale::extract_climate_point(gcm_files, lon = lon, lat = lat, vars = vars,
                                        experiments = c("historical", scenarios),
                                        verbose = FALSE)
  pt$year  <- as.integer(format(pt$Date, "%Y"))
  pt$month <- as.integer(format(pt$Date, "%m"))
  mon <- pt |>
    dplyr::group_by(experiment, year, month) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(vars), \(z) mean(z, na.rm = TRUE)),
                     .groups = "drop")
  lapply(intersect(scenarios, unique(mon$experiment)), function(scn) {
    m <- mon[(mon$experiment == "historical" & mon$year <= hist_end) |
               (mon$experiment == scn & mon$year > hist_end), ]
    m$Date <- as.Date(sprintf("%d-%02d-01", m$year, m$month))
    nxt <- as.Date(sprintf("%d-%02d-01", m$year + (m$month == 12), m$month %% 12 + 1))
    nd <- as.integer(nxt - m$Date)   # days in month
    a <- annual_hy(as.data.frame(m), vars, start_month, n_days = nd)
    a$gcm <- gcm
    a$scenario <- scn
    a
  }) |>
    dplyr::bind_rows() |>
    add_anomaly(ref_years, group = c("gcm", "scenario"))
}

#' Observed (lake forcing) annual anomalies: corrected ERA5, VCSN rain
obs_tracking_annual <- function(baseline, ref_years = 1985:2014, start_month = 7L,
                                first_hy = 1980L, vars = names(TRACKING_VARS)) {
  b <- as.data.frame(baseline)
  b$Date <- as.Date(b$Date)
  a <- annual_hy(b, vars, start_month)
  add_anomaly(a[a$hy >= first_hy, ], ref_years)
}

#' Level of the held controls on the tracking plot's reference (anomaly from HY1985-2014)
#'
#' A held control carries one year's delta: the 30-year window y-14 .. y+15
#' (2011: 1997-2026; 2026: 2012-2041). Its level on this plot is each branch's
#' mean annual anomaly over that window, then the median over branches. Read
#' from the annual series, so it does not depend on the reference the deltas
#' are measured from (the pool years since Dec 17 2026).
#' @param annual `climate_tracking_annual` (CMIP6 rows used)
control_tracking_levels <- function(annual, years = c(control = 2011L, control2026 = 2026L),
                                    window_length = 30) {
  a <- annual[annual$source == "CMIP6", ]
  dplyr::bind_rows(lapply(names(years), function(nm) {
    y <- years[[nm]]; win <- (y - window_length %/% 2 + 1):(y + window_length %/% 2)
    a[a$hy %in% win, ] |>
      dplyr::group_by(gcm, scenario, variable) |>
      dplyr::summarise(anomaly = mean(anomaly), .groups = "drop") |>
      dplyr::group_by(variable) |>
      dplyr::summarise(anomaly = stats::median(anomaly), .groups = "drop") |>
      dplyr::mutate(year = y, control = nm)
  })) |> as.data.frame()
}

