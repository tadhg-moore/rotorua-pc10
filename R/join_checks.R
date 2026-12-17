#' Checks at the join (climate-impact-strategy.qmd, "Timeline", checks 1-3)
#'
#' Formal pass/fail tests for the branch point (1 July 2026). Each function
#' returns a tidy data frame with one row per variable and at least the columns
#' `check`, `variable`, `statistic`, `threshold` and `pass`. Years are
#' hydrological (July-June, labelled by the June year: HY2027 = Jul 2026 -
#' Jun 2027), via map_year_label() in R/scenario_climate_workflow.R.
#' Check 4 (control adjustment) is not a pass/fail test and is not here.

# Annual (hydrological-year) aggregate of daily columns. `sum_vars` are summed
# (totals, e.g. rain), the rest averaged. Only complete years are kept.
join_annual <- function(df, vars, sum_vars = character(), start_month = 7L,
                        date_col = "Date") {
  d <- as.Date(df[[date_col]])
  hy <- map_year_label(d, start_month)
  n <- table(hy)
  yrs <- as.integer(names(n))
  full <- yrs[n >= 365L]
  keep <- hy %in% full
  out <- data.frame(year = sort(full))
  for (v in vars) {
    f <- if (v %in% sum_vars) sum else mean
    a <- tapply(df[[v]][keep], hy[keep], f, na.rm = TRUE)
    out[[v]] <- as.numeric(a[as.character(out$year)])
  }
  out
}

#' Check 1: forcing level of control2026
#'
#' Does `control2026` (pool weather + the 2026 ensemble-median delta held)
#' reproduce the level of the real weather today?
#'
#' `control2026` holds the 2026 delta, the GCM change over the 30-year window
#' 2012-2041 (calendar years), whose centre is 1 January 2027. A hydrological
#' year label is centred on 1 January of that year, so the matching real level
#' is the trend read at label 2027.
#' Real weather has a trend (air temperature +0.023 C/yr over HY1980-2026), so
#' a recent window mean centred earlier than 2026 is not like for like.
#'
#' Two methods (`method`):
#'
#' **"trend" (default).** Real level = a linear trend fitted to the real
#' annual values over the pool years (default HY1980-HY2026), read off at
#' `level_year` (2027, see above).
#' * statistic: gap = mean of `control2026` over the scenario years (default
#'   HY2027-HY2084) minus the fitted real level.
#' * threshold: half-width of the 95 % confidence interval of the fitted level
#'   (lm, t quantile), i.e. how well the real record pins down today's level.
#'   The line is fitted to every variable, trend or not, for a uniform rule;
#'   for trendless variables this is a little wider than a window test.
#' * pass: |gap| <= threshold.
#'
#' **"window".** Real level = mean of the real annual values over
#' `real_years` (default HY2012-HY2026, centred about 2019, so it carries ~7
#' years of trend against 2026 and is not like for like for `control2026`).
#' * threshold: the 95 % quantile of |mN - pool mean|, where mN is the mean of
#'   N = `n_years` (default `length(real_years)`) pool years drawn at random
#'   without replacement (`n_draw` draws, fixed `seed`), the spread an N-year
#'   record has around its own climate mean.
#' * pass: |gap| <= threshold.
#' * Like-for-like use (option 3): `branch = "control"` (2011 delta held, the
#'   1997-2026 climate) against `real_years = 1997:2026`, both centred on
#'   2011.5, so no trend correction is needed. This tests the pool + delta
#'   machinery at the delta's own centre year. The branch is built from the
#'   same pool years, so its mean is the pool mean + delta, and the spread of
#'   30-of-47 pool-year means (drawn without replacement) is the right noise; [join_check_forcing_all()]
#'   runs it next to the `control2026` trend test.
#'
#' Both methods: temperature, wind and shortwave radiation are annual means;
#' rain is the annual total (mm/yr; the daily met carries rain in m/day). The
#' 58-year control2026 mean has much less sampling noise than the real level,
#' so its own error is ignored. A fail means the held 2026 delta plus the pool
#' does not give today's climate: consider detrending the pool years before
#' adding the deltas.
#'
#' @param met_list `scenario_transient_daily_met` (list, one per branch)
#' @param grid `transient_delta_grid` (same order as `met_list`)
#' @param baseline `era5_corrected_daily_baseline` (real daily weather)
#' @param pool_years `transient_pool_years`
#' @param branch scenario name of the branch to test
#' @param method "trend" or "window" (see above)
#' @param level_year year label at which the trend is read ("trend")
#' @param real_years real hydrological years averaged ("window")
#' @param scen_years hydrological years of the branch averaged
#' @param vars named vector of met columns; names are the reported labels
#' @return tidy data frame, one row per variable
check_join_forcing <- function(met_list, grid, baseline, pool_years,
                               branch = "control2026",
                               method = c("trend", "window"),
                               level_year = 2027,
                               real_years = 2012:2026, scen_years = 2027:2084,
                               vars = c(air_temp_C = "MET_tmpair",
                                        rain_mm_yr = "MET_pprain",
                                        wind_m_s = "MET_wndspd",
                                        sw_rad_W_m2 = "MET_radswd"),
                               n_years = length(real_years), n_draw = 10000L, seed = 2026L,
                               start_month = 7L) {
  method <- match.arg(method)
  i <- which(grid$scenario == branch)
  if (length(i) != 1L) stop("branch '", branch, "' not found once in grid", call. = FALSE)
  if (length(met_list) != nrow(grid)) stop("met_list and grid differ in length", call. = FALSE)
  rain <- unname(vars[grepl("pprain", vars)])

  to_mm <- function(a) { for (r in rain) a[[r]] <- a[[r]] * 1000; a }
  ctl <- to_mm(join_annual(met_list[[i]], vars, rain, start_month))
  obs <- to_mm(join_annual(baseline, vars, rain, start_month))
  miss <- setdiff(c(if (method == "window") real_years, pool_years), obs$year)
  if (length(miss)) stop("baseline lacks complete years: ", paste(miss, collapse = ", "), call. = FALSE)
  miss <- setdiff(scen_years, ctl$year)
  if (length(miss)) stop(branch, " lacks complete years: ", paste(miss, collapse = ", "), call. = FALSE)

  pool <- obs[obs$year %in% pool_years, , drop = FALSE]
  if (method == "window") {
    set.seed(seed)
    idx <- replicate(n_draw, sample.int(nrow(pool), n_years))
  }

  rows <- lapply(names(vars), function(lab) {
    v <- vars[[lab]]
    pv <- pool[[v]]
    c_mean <- mean(ctl[[v]][ctl$year %in% scen_years])
    if (method == "trend") {
      fit <- stats::lm(y ~ year, data.frame(year = pool$year, y = pv))
      ci <- stats::predict(fit, data.frame(year = level_year),
                           interval = "confidence", level = 0.95)
      r_level <- unname(ci[1, "fit"])
      thr <- unname(ci[1, "upr"] - ci[1, "fit"])
      trend <- unname(stats::coef(fit)[2])
      det <- sprintf("%s HY%d-%d mean - real level at %.1f (linear trend HY%d-%d); threshold = 95%% CI half-width",
                     branch, min(scen_years), max(scen_years), level_year,
                     min(pool$year), max(pool$year))
    } else {
      mN <- colMeans(matrix(pv[idx], nrow = n_years))
      thr <- unname(stats::quantile(abs(mN - mean(pv)), 0.95))
      r_level <- mean(obs[[v]][obs$year %in% real_years])
      trend <- NA_real_
      det <- sprintf("%s HY%d-%d mean - real HY%d-%d mean; threshold = 95%% of |%d-yr pool mean - pool mean|",
                     branch, min(scen_years), max(scen_years),
                     min(real_years), max(real_years), n_years)
    }
    gap <- c_mean - r_level
    data.frame(check = "1_forcing_level", variable = lab, statistic = gap,
               threshold = thr, pass = abs(gap) <= thr,
               branch = branch, method = method,
               branch_mean = c_mean, real_level = r_level,
               real_trend_per_yr = trend,
               pool_mean = mean(pv), pool_sd_annual = stats::sd(pv),
               detail = det)
  })
  do.call(rbind, rows)
}

#' Check 1, both comparisons (target `join_check_forcing`)
#'
#' Row-binds (a) `control2026` against the real level fitted at HY2027
#' (`method = "trend"`) and (b) `control` against the real HY1997-2026 mean
#' (`method = "window"`, 30-year pool draws). Check 1 passes only if every
#' row passes.
#'
#' @inheritParams check_join_forcing
#' @return tidy data frame, one row per branch and variable
join_check_forcing_all <- function(met_list, grid, baseline, pool_years,
                                   start_month = 7L) {
  rbind(
    check_join_forcing(met_list, grid, baseline, pool_years,
                       branch = "control2026", method = "trend",
                       start_month = start_month),
    check_join_forcing(met_list, grid, baseline, pool_years,
                       branch = "control", method = "window",
                       real_years = 1997:2026, start_month = start_month)
  )
}

#' Check 2: restart fidelity
#'
#' Compares the historical lake model run on through HY2027 without a restart
#' (on the `control2026` forcing) with the `control2026` run restarted from the
#' saved 2026 state, day by day over their overlap.
#'
#' * statistic: 95th percentile of |restarted - continuous| over the overlap
#'   days (the restart noise floor, robust to a few spike days). The RMS
#'   difference and the HY-mean difference are reported too.
#' * threshold: `frac` (default 0.2) x the interannual SD of hydrological-year
#'   means of the same variable in the historical run (`historical`, default
#'   the last 20 complete years before the branch).
#' * pass: statistic <= threshold, per variable: on its worst days the restart
#'   moves the lake by less than a fifth of one normal year-to-year swing, so
#'   restart noise cannot be mistaken for a climate signal.
#'
#' @param continuous,restarted daily data frames (`Date` + `vars`)
#' @param historical daily historical run (`Date` + `vars`), for the SD
#' @param vars columns to test (e.g. surface temperature, bottom O2, TP, TLI4)
#' @param hist_years hydrological years used for the interannual SD
#' @return tidy data frame, one row per variable
check_join_restart <- function(continuous, restarted, historical,
                               vars = c("temp_surf", "o2_bottom", "tp", "tli4"),
                               hist_years = 2007:2026, frac = 0.2,
                               start_month = 7L) {
  m <- merge(continuous[c("Date", vars)], restarted[c("Date", vars)],
             by = "Date", suffixes = c(".cont", ".rest"))
  if (!nrow(m)) stop("continuous and restarted runs do not overlap", call. = FALSE)
  ann <- join_annual(historical, vars, start_month = start_month)
  ann <- ann[ann$year %in% hist_years, , drop = FALSE]
  if (nrow(ann) < 5L) stop("need >= 5 complete historical years for the SD", call. = FALSE)

  rows <- lapply(vars, function(v) {
    d <- m[[paste0(v, ".rest")]] - m[[paste0(v, ".cont")]]
    stat <- unname(stats::quantile(abs(d), 0.95, na.rm = TRUE))
    sd_iav <- stats::sd(ann[[v]], na.rm = TRUE)
    data.frame(check = "2_restart_fidelity", variable = v, statistic = stat,
               threshold = frac * sd_iav, pass = stat <= frac * sd_iav,
               rms_diff = sqrt(mean(d^2, na.rm = TRUE)),
               mean_diff = mean(d, na.rm = TRUE), sd_interannual = sd_iav,
               n_days = sum(!is.na(d)),
               detail = sprintf("p95 |restarted - continuous|, %d days; threshold = %.2f x SD of HY means HY%d-%d",
                                sum(!is.na(d)), frac, min(ann$year), max(ann$year)))
  })
  do.call(rbind, rows)
}

#' Check 3: no step at the join
#'
#' Compares the first scenario years with the last historical years, for the
#' lake model (temperature, level, nutrients) or the catchment model
#' (delivered flow and loads): call it once per model and per branch.
#'
#' * statistic: z = (mean of the first `n_scen` scenario HY means - mean of
#'   the last `n_hist` historical HY means) / (SD x sqrt(1/n_scen + 1/n_hist)),
#'   with SD the interannual SD of HY means over the historical window.
#'   Defaults: HY2027-HY2031 against HY2017-HY2026.
#' * threshold: 3. A two-sample z of 3 is a level shift of about 1.6
#'   interannual SDs between the windows (3 x sqrt(1/5 + 1/10)), about a
#'   two-sided 0.3 % test per variable. Not 2: with 4 lake + 3 catchment
#'   variables per branch, z = 2 flags a spurious step in roughly one branch
#'   in three (the synthetic no-step test hit z = 2.5 on TP by chance).
#' * pass: |z| <= 3, per variable. Notes: HY2027 is fixed to the 1982-83 El
#'   Nino on purpose, so a dry first year is expected and is diluted by the
#'   five-year window; positive autocorrelation (lake TP memory) makes the
#'   test a little strict, so a marginal fail is a prompt to look at the
#'   daily series, not proof of a step.
#'
#' @param historical daily historical run (`Date` + `vars`), ends 30 Jun 2026
#' @param scenario daily scenario run (`Date` + `vars`), starts 1 Jul 2026
#' @param vars columns to test; `sum_vars` are annual totals (e.g. loads)
#' @return tidy data frame, one row per variable
check_join_step <- function(historical, scenario,
                            vars = c("temp_surf", "lake_level", "tp", "tn"),
                            sum_vars = character(), n_hist = 10L, n_scen = 5L,
                            branch_year = 2027L, z_max = 3, start_month = 7L) {
  h <- join_annual(historical, vars, sum_vars, start_month)
  s <- join_annual(scenario, vars, sum_vars, start_month)
  h <- h[h$year < branch_year, , drop = FALSE]
  s <- s[s$year >= branch_year, , drop = FALSE]
  h <- utils::tail(h[order(h$year), , drop = FALSE], n_hist)
  s <- utils::head(s[order(s$year), , drop = FALSE], n_scen)
  if (nrow(h) < n_hist || nrow(s) < n_scen)
    stop("need ", n_hist, " historical and ", n_scen, " scenario complete years", call. = FALSE)

  rows <- lapply(vars, function(v) {
    sd_iav <- stats::sd(h[[v]], na.rm = TRUE)
    diff <- mean(s[[v]], na.rm = TRUE) - mean(h[[v]], na.rm = TRUE)
    z <- diff / (sd_iav * sqrt(1 / n_scen + 1 / n_hist))
    data.frame(check = "3_no_step", variable = v, statistic = z,
               threshold = z_max, pass = abs(z) <= z_max,
               diff = diff, sd_interannual = sd_iav,
               detail = sprintf("z of HY%d-%d mean - HY%d-%d mean (SD of HY means x sqrt(1/%d + 1/%d))",
                                min(s$year), max(s$year), min(h$year), max(h$year),
                                n_scen, n_hist))
  })
  do.call(rbind, rows)
}
