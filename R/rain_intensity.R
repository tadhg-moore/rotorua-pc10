# Heavy-rain intensification for the sliding-window delta change (SW)
#
# SW scales every day of a month by the same monthly rain ratio, so heavy days
# change only as much as the mean, and the GCMs' projected intensification of
# heavy rain is lost (website/forcing-method-comparison.qmd: annual maximum
# 1-day rain +1 % under SW vs +15 % in the GCMs, 2070-99).
#
# The rain factor keeps the shuffled ERA5 days (sequence, wet days and the
# met-inflow pairing) and redistributes the monthly change across them by rain
# intensity:
#
#   1. Quantile change curve, per GCM x SSP, season and target year y:
#        f_y,s(tau) = Q_window(tau) / Q_ref(tau)
#      on the GCM's wet days, in the same 30-yr window as the SW delta
#      (y-14 .. y+15) against the reference (pool years 1980-2025). GCM wet days are frequency-matched:
#      the GCM threshold is set so its reference wet-day share equals ERA5's
#      (>= 1 mm), which removes the GCMs' drizzle bias.
#   2. Each ERA5 wet day gets tau from the ERA5 reference wet-day distribution
#      of its season, and the factor f_y,s(tau).
#   3. A normalising constant per year and month makes the expected monthly
#      change equal the SW monthly ratio r_SW(y, m), evaluated on the ERA5
#      reference days of that month:
#        multiplier = r_SW(y, m) * f(tau) / g(y, m),
#        g(y, m)    = sum(rain * f(tau)) / sum(rain)   over ERA5 ref days of month m
#      Days below the wet threshold get f = 1.
#
# So the monthly mean change is the SW change, unchanged, and only its split
# between light and heavy days follows the GCM. The factor is applied to the
# daily total; sub-daily hours of a day are scaled together.

RAIN_TAUS <- c(seq(0.05, 0.95, by = 0.05), 0.975, 0.99)
RAIN_SEASON <- c("DJF", "DJF", "MAM", "MAM", "MAM", "JJA", "JJA", "JJA", "SON", "SON", "SON", "DJF")

.rain_season <- function(month) RAIN_SEASON[month]

#' ERA5 reference for the rain factor: wet-day distributions and the reference days
#'
#' @param date,rain_mm daily ERA5 (bias-corrected) rain, mm/day
#' @param ref_years reference years (as the deltas: the pool years 1980-2025)
#' @param wet_mm wet-day threshold, mm
rain_obs_reference <- function(date, rain_mm, ref_years, wet_mm = 1) {
  date <- as.Date(date)
  yr <- as.integer(format(date, "%Y")); mo <- as.integer(format(date, "%m"))
  ok <- yr %in% ref_years & is.finite(rain_mm)
  r <- rain_mm[ok]; m <- mo[ok]; s <- .rain_season(m)
  wet <- lapply(split(r[r >= wet_mm], s[r >= wet_mm]), sort)
  wet_frac <- tapply(r >= wet_mm, s, mean)
  ref <- list(wet = wet, wet_frac = wet_frac, wet_mm = wet_mm, ref_years = ref_years)
  ref$days <- data.frame(month = m, season = s, rain = r, tau = rain_tau(ref, s, r))
  ref
}

#' Quantile (tau) of each day within the ERA5 reference wet-day distribution of its season; NA below wet_mm
rain_tau <- function(ref, season, rain_mm) {
  tau <- rep(NA_real_, length(rain_mm))
  for (s in names(ref$wet)) {
    i <- which(season == s & rain_mm >= ref$wet_mm)
    if (!length(i)) next
    w <- ref$wet[[s]]
    tau[i] <- (findInterval(rain_mm[i], w) - 0.5) / length(w)
  }
  pmin(pmax(tau, 0), 1)
}

#' Quantile change curves of a GCM's wet-day rain, per season and target year
#'
#' @param date,pr_mm the GCM's daily rain (historical joined to one SSP), mm/day
#' @param ref output of [rain_obs_reference()] (for the frequency-matched threshold)
#' @param target_years years to produce curves for; only years with a full window are returned
#' @param window_length sliding window, years (as the deltas)
#' @param cap limits on each quantile ratio
#' @param tail_from quantile above which the factor is the ratio of mean rain above it (robust tail)
#' @return data frame: year, season, tau, factor, n_wet (GCM wet days in the window)
compute_rain_quantile_factors <- function(date, pr_mm, ref, target_years, window_length = 30,
                                          taus = RAIN_TAUS, cap = c(1 / 3, 3), tail_from = 0.95) {
  date <- as.Date(date)
  ok <- is.finite(pr_mm)
  date <- date[ok]; pr_mm <- pr_mm[ok]
  yr <- as.integer(format(date, "%Y")); s <- .rain_season(as.integer(format(date, "%m")))
  full_years <- as.integer(names(which(table(yr) >= 360)))
  in_ref <- yr %in% ref$ref_years
  out <- list()
  for (ss in names(ref$wet)) {
    sel <- s == ss
    thr <- unname(stats::quantile(pr_mm[sel & in_ref], 1 - ref$wet_frac[[ss]], type = 8))
    v_ref <- pr_mm[sel & in_ref & pr_mm > thr]
    q_ref <- stats::quantile(v_ref, taus, type = 8, names = FALSE)
    tail_ref <- mean(v_ref[v_ref > stats::quantile(v_ref, tail_from, type = 8)])
    for (y in target_years) {
      win <- (y - window_length %/% 2 + 1):(y + window_length %/% 2)
      if (!all(win %in% full_years)) next
      v <- pr_mm[sel & yr %in% win & pr_mm > thr]
      fac <- stats::quantile(v, taus, type = 8, names = FALSE) / q_ref
      # above tail_from a 30-yr season has too few wet days for single quantiles: use the
      # ratio of mean rain on days above the tail_from quantile instead
      fac[taus > tail_from] <- mean(v[v > stats::quantile(v, tail_from, type = 8)]) / tail_ref
      out[[length(out) + 1]] <- data.frame(year = y, season = ss, tau = taus,
                                           factor = pmin(pmax(fac, cap[1]), cap[2]), n_wet = length(v))
    }
  }
  do.call(rbind, out)
}

.factor_at <- function(factors, year, season, tau) {
  f <- rep(1, length(tau))
  key <- paste(year, season)
  fk <- paste(factors$year, factors$season)
  for (k in unique(key[!is.na(tau)])) {
    i <- which(key == k & !is.na(tau)); j <- which(fk == k)
    if (!length(j)) next
    f[i] <- stats::approx(factors$tau[j], factors$factor[j], tau[i], rule = 2)$y
  }
  f
}

#' Daily rain multiplier: the SW monthly ratio redistributed by rain intensity
#'
#' @param date,rain_mm the shuffled daily ERA5 rain the multiplier will be applied to
#' @param rain_delta data frame year, month, delta (the SW monthly rain ratio)
#' @param factors output of [compute_rain_quantile_factors()] for the branch, or NULL
#'   (plain SW: every day gets the monthly ratio)
#' @param ref output of [rain_obs_reference()]
#' @return numeric multiplier per day
rain_intensity_multiplier <- function(date, rain_mm, rain_delta, factors, ref) {
  date <- as.Date(date)
  yr <- as.integer(format(date, "%Y")); mo <- as.integer(format(date, "%m"))
  r_sw <- rain_delta$delta[match(paste(yr, mo), paste(rain_delta$year, rain_delta$month))]
  if (anyNA(r_sw)) stop("missing SW rain delta for ", sum(is.na(r_sw)), " days", call. = FALSE)
  if (is.null(factors) || !nrow(factors)) return(r_sw)
  if (!all(unique(yr) %in% factors$year))
    stop("no rain factors for years ", paste(setdiff(unique(yr), factors$year), collapse = ", "), call. = FALSE)
  s <- .rain_season(mo)
  f <- .factor_at(factors, yr, s, rain_tau(ref, s, rain_mm))
  # normalisation g(y, m) on the ERA5 reference days of each month
  ym <- unique(data.frame(year = yr, month = mo))
  g <- vapply(seq_len(nrow(ym)), function(k) {
    d <- ref$days[ref$days$month == ym$month[k], ]
    fd <- .factor_at(factors, rep(ym$year[k], nrow(d)), d$season, d$tau)
    sum(d$rain * fd) / sum(d$rain)
  }, numeric(1))
  r_sw * f / g[match(paste(yr, mo), paste(ym$year, ym$month))]
}

#' GCMs without a rain factor: NZESM's 360-day calendar is stretched to 365/366 days by
#' interpolation, which smooths its daily rain (see QDM_EXCLUDED_GCMS in R/qdm_gcm_direct.R),
#' so its daily quantiles are not usable. Its branches keep the plain monthly rain ratio.
RAIN_FACTOR_EXCLUDED_GCMS <- "NZESM"

#' Rain quantile factors for every GCM x SSP
#'
#' @param gcm_std_df `gcm_point_data_std_df` (date, pr in mm/day, gcm, scenario)
#' @param ref [rain_obs_reference()] of the ERA5 baseline
#' @param scenarios SSPs
#' @inheritParams compute_rain_quantile_factors
#' @return data frame: gcm, scenario, year, season, tau, factor, n_wet
compute_rain_factors_all <- function(gcm_std_df, ref, scenarios, target_years, window_length = 30,
                                     excluded = RAIN_FACTOR_EXCLUDED_GCMS) {
  gcms <- setdiff(unique(gcm_std_df$gcm), excluded)
  out <- list()
  for (gc in gcms) for (s in scenarios) {
    d <- gcm_std_df[gcm_std_df$gcm == gc & gcm_std_df$scenario %in% c("historical", s), ]
    if (!any(d$scenario == s)) next
    d <- d[order(d$date), ]; d <- d[!duplicated(d$date), ]
    f <- compute_rain_quantile_factors(d$date, d$pr, ref, target_years, window_length)
    if (!is.null(f) && nrow(f)) out[[paste(gc, s)]] <- cbind(gcm = gc, scenario = s, f)
  }
  do.call(rbind, unname(out))
}
