#' Export historical model performance for the lake viewer's model performance page
#'
#' Pairs the 10-member historical ensemble (1988-2026) with the lake observations and writes, next to the lake viewer's bundle
#' (website/lake-viewer/data/, never committed):
#'  - performance.js  window.__PERF: monthly (and, for TLI, yearly) observed and modelled values, read by performance.html
#'  - trust.js        window.__TRUST: trust grade, 2023-26 check and use notes per lake viewer measure, read by both pages
#'
#' Pairing: the model is averaged over the depths that were sampled (calibration/climate_alum/13_hist_obs_match.R) and only on the days
#' that were sampled; both are then averaged by calendar month. Skill is computed on the page, from these pairs.
#'  - buoy (Jul 2007 on, daily, months with 10 or more days): surface 0-1.5 m, bottom 18-20.5 m
#'  - lake samples (Sites 2 and 5 averaged per date): 0-6 m integrated, and bottom samples at 20-22 m
#'  - TLI: hydrological-year means of chl-a, TP, TN and Secchi on dates in 6 or more months, then Burns' equations
#' TP: observed TP is a digest of the whole sample, so it is compared with model TP plus the suspended alum-bound P, as the calibration
#' scored it (ST_TP_ALP = 1). The lake viewer's TP is defined the same way since 30 Dec 2026; `surf_tp_nofloc` leaves the floc out.
#'
#' Trust grades: calibration/climate_alum/output_ens/variable_trust.csv where the measure is graded there; other measures take the lowest
#' grade of the calibration targets listed in TR below (same rule, 06_summarise.R). `recent` is the lowest grade of the held-out HY2023-26
#' targets behind the measure. It is shown beside the grade and does not change it, except that
#' TP measures are capped at Low (TRUST_CAP in 06_summarise.R; user decision, 30 Dec 2026).
#'
#' Usage: Rscript -e 'source("R/export_lake_performance.R"); export_lake_performance()'     (push = TRUE uploads both files to OneDrive)
export_lake_performance <- function(out_dir = "calibration/climate_alum/output_ens", viewer_dir = file.path("website", "lake-viewer"),
                                    trust_file = "calibration/rebuild_m29/target_trust_s4l.csv",
                                    obs_file = "calibration/rebuild_m29/obs/obs_inputs.rds", push = FALSE) {
  stopifnot(requireNamespace("arrow", quietly = TRUE), requireNamespace("jsonlite", quietly = TRUE))
  library(data.table)
  hy_of <- function(d) as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7L)
  mi_of <- function(d) as.integer(format(d, "%Y")) * 12L + as.integer(format(d, "%m")) - 1L      # month index: year * 12 + (month - 1)

  # ---- measures: key, tab, label, unit, decimals, model column, source, step, lake viewer key ----
  M <- rbindlist(list(
    list("surf_temp", "temp", "Surface temperature (0–1.5 m)", "°C", 2, "t_surf", "buoy", "month"),
    list("bot_temp", "temp", "Bottom temperature (18–20.5 m)", "°C", 2, "t_bot", "buoy", "month"),
    list("strat_days", "strat", "Stratified days (share of days, Δρ > 0.2 kg/m³)", "% of days", 1, "strat", "buoy", "month"),
    list("bot_o2", "oxy", "Bottom dissolved oxygen (18–20.5 m)", "g/m³", 2, "do_bot", "buoy", "month"),
    list("hypox_days", "oxy", "Low-oxygen days (share of days, bottom DO < 2 g/m³)", "% of days", 1, "hypox", "buoy", "month"),
    list("surf_tp", "p", "Surface TP", "mg/m³", 1, "int_tp_floc", "int:tp", "month"),
    list("surf_tp_nofloc", "p", "Surface TP without alum floc", "mg/m³", 1, "int_tp", "int:tp", "month"),
    list("surf_frp", "p", "Surface FRP (DRP)", "mg/m³", 2, "int_frp", "int:drp", "month"),
    list("bot_frp", "p", "Bottom FRP (DRP), 20–22 m", "mg/m³", 1, "bot_frp", "bot:drp", "month"),
    list("surf_tn", "n", "Surface TN", "mg/m³", 0, "int_tn", "int:tn", "month"),
    list("surf_nox", "n", "Surface nitrate (NOx-N)", "mg/m³", 1, "int_nox", "int:nnn", "month"),
    list("surf_nh4", "n", "Surface ammonium (NH4-N)", "mg/m³", 1, "int_nh4", "int:nh4", "month"),
    list("bot_nh4", "n", "Bottom ammonium (NH4-N), 20–22 m", "mg/m³", 0, "bot_nh4", "bot:nh4", "month"),
    list("surf_chl", "tli", "Surface chlorophyll a", "mg/m³", 1, "int_chl", "int:chla", "month"),
    list("secchi", "tli", "Secchi depth", "m", 2, "secchi", "int:secchi", "month"),
    list("tli4", "tli", "TLI4 (trophic level index)", "TLI units", 2, "", "tli", "year"),
    list("tl_c", "tli", "TLI term: chlorophyll (TLc)", "TLI units", 2, "", "tli", "year"),
    list("tl_p", "tli", "TLI term: TP (TLp)", "TLI units", 2, "", "tli", "year"),
    list("tl_n", "tli", "TLI term: TN (TLn)", "TLI units", 2, "", "tli", "year"),
    list("tl_s", "tli", "TLI term: Secchi (TLs)", "TLI units", 2, "", "tli", "year")))
  setnames(M, c("key", "group", "label", "unit", "dp", "col", "src", "step"))

  # ---- model ----
  fs <- list.files(file.path(out_dir, "members"), "_matched_daily[.]parquet$", full.names = TRUE)
  stopifnot("run calibration/climate_alum/13_hist_obs_match.R for every member first" = length(fs) == 10)
  mem <- sub("_matched_daily.parquet", "", basename(fs), fixed = TRUE)
  D <- lapply(fs, function(f) { d <- as.data.table(arrow::read_parquet(f)); d[, date := as.Date(date)]
    d[, `:=`(strat = 100 * (d_rho > 0.2), hypox = 100 * (do_bot < 2))]; d[date >= as.Date("1988-08-01") & date <= as.Date("2026-06-30")] })
  stopifnot(all(vapply(D, function(d) identical(d$date, D[[1]]$date), TRUE)))
  dates <- D[[1]]$date; mat <- function(col) do.call(cbind, lapply(D, `[[`, col))                # days x members

  # ---- observations, one value per day ----
  b <- as.data.table(readRDS(file.path("_targets", "objects", "buoy_daily_metrics"))); b[, date := as.Date(date)]
  b <- b[max_depth >= 19]                                                                     # days when the chain reached the bottom
  buoy <- list(t_surf = b[, .(date, obs = t_surf)], t_bot = b[, .(date, obs = t_bot)], do_bot = b[, .(date, obs = do_bot)],
               strat = b[, .(date, obs = 100 * (d_rho > 0.2))], hypox = b[, .(date, obs = 100 * (do_bot < 2))])
  ch <- as.data.table(readRDS(obs_file)$chem)[is.finite(value)]
  chem <- function(layer_, v) ch[layer == layer_ & variable == v, .(obs = mean(value)), by = date]    # mean of sites
  obs_of <- function(src, col) { if (src == "buoy") return(buoy[[col]]); p <- strsplit(src, ":")[[1]]; chem(toupper(p[1]), p[2]) }

  num <- function(x, d) round(unname(x), d)
  series <- list()
  for (i in which(M$step == "month")) { m <- M[i]
    o <- obs_of(m$src, m$col)[is.finite(obs)]; o <- o[date %in% dates]; S <- mat(m$col); k <- match(o$date, dates)
    x <- data.table(mi = mi_of(o$date), obs = o$obs, S[k, , drop = FALSE])
    n <- x[, .N, by = mi]; if (m$src == "buoy") n <- n[N >= 10]
    a <- x[mi %in% n$mi, lapply(.SD, mean), by = mi][order(mi)]; V <- as.matrix(a[, -(1:2)]); stopifnot(!anyNA(V))
    z <- as.data.table(S)[, mi := mi_of(dates)][, lapply(.SD, mean, na.rm = TRUE), by = mi][order(mi)]; Z <- as.matrix(z[, -1])
    series[[m$key]] <- list(t = a$mi, obs = num(a$obs, m$dp + 1), n = n$N[match(a$mi, n$mi)], mod = lapply(seq_along(mem), function(j) num(V[, j], m$dp + 1)),
      band = list(t0 = z$mi[1], med = num(apply(Z, 1, median), m$dp + 1), lo = num(apply(Z, 1, min), m$dp + 1), hi = num(apply(Z, 1, max), m$dp + 1)))
    stopifnot(all(diff(z$mi) == 1)) }

  # ---- TLI: hydrological years with all four variables sampled in 6 or more months ----
  tl <- function(c, p, n, s) { x <- list(tl_c = 2.22 + 2.54 * log10(c), tl_p = 0.218 + 2.92 * log10(p), tl_n = -3.61 + 3.01 * log10(n), tl_s = 5.10 + 2.27 * log10(1 / s - 1 / 40))
    x$tli4 <- (x$tl_c + x$tl_p + x$tl_n + x$tl_s) / 4; x }
  tv <- list(chla = "int_chl", tp = "int_tp_floc", tn = "int_tn", secchi = "secchi")
  yr <- lapply(names(tv), function(v) { o <- chem("INT", v)[date %in% dates]; S <- mat(tv[[v]])
    a <- data.table(hy = hy_of(o$date), mi = mi_of(o$date), obs = o$obs, S[match(o$date, dates), , drop = FALSE])
    ok <- a[, .(nm = uniqueN(mi)), by = hy][nm >= 6]$hy; a[hy %in% ok, lapply(.SD, mean), by = hy, .SDcols = -c("hy", "mi")][order(hy)] })
  names(yr) <- names(tv); hs <- Reduce(intersect, lapply(yr, `[[`, "hy")); g <- function(v, j) yr[[v]][match(hs, hy)][[j]]
  ot <- tl(g("chla", 2), g("tp", 2), g("tn", 2), g("secchi", 2)); mt <- lapply(seq_along(mem), function(j) tl(g("chla", j + 2), g("tp", j + 2), g("tn", j + 2), g("secchi", j + 2)))
  full <- function(col) { h <- hy_of(dates); a <- as.data.table(mat(col))[, hy := h][, lapply(.SD, mean, na.rm = TRUE), by = hy][hy %in% 1990:2026][order(hy)]; as.matrix(a[, -1]) }
  FB <- tl(full("int_chl"), full("int_tp_floc"), full("int_tn"), full("secchi"))
  for (k in names(ot)) series[[k]] <- list(t = hs, obs = num(ot[[k]], 3), mod = lapply(mt, function(z) num(z[[k]], 3)),
    band = list(t0 = 1990L, med = num(apply(FB[[k]], 1, median), 3), lo = num(apply(FB[[k]], 1, min), 3), hi = num(apply(FB[[k]], 1, max), 3)))

  # ---- periods and what each was used for (calibration/rebuild_m29/lib: stage 2 HY1997-2006, HY1991-96 held out; buoy oxygen HY2008-18,
  #      HY2019-22 held out; stage 3b/4 HY2007-22, HY2023-26 held out; stage 1 physics 2001-26) ----
  P <- list(chem = list(c(1991, 1996), c(1997, 2006), c(2007, 2022), c(2023, 2026)), buoy = list(c(2008, 2018), c(2019, 2022), c(2023, 2026)))
  F_ <- "fitted"; H_ <- "held out"; N_ <- "not used"
  role <- list(surf_temp = c(F_, F_, F_), bot_temp = c(F_, F_, F_), strat_days = c(F_, F_, F_), bot_o2 = c(F_, H_, N_), hypox_days = c(F_, H_, N_),
    surf_tp = c(H_, F_, F_, H_), surf_tp_nofloc = c(H_, F_, F_, H_), surf_frp = c(H_, F_, F_, H_), bot_frp = c(N_, "fitted (2004–06)", F_, N_),
    surf_tn = c(H_, F_, F_, H_), surf_nox = c(H_, F_, N_, N_), surf_nh4 = c(H_, F_, N_, N_), bot_nh4 = c(N_, "fitted (2004–06)", "fitted (to 2018)", N_),
    surf_chl = c(H_, F_, F_, H_), secchi = c(N_, F_, F_, N_), tli4 = c(H_, F_, F_, H_), tl_c = c(H_, F_, F_, H_), tl_p = c(H_, F_, F_, H_),
    tl_n = c(H_, F_, F_, H_), tl_s = c(N_, F_, F_, N_))
  M[, periods := lapply(key, function(k) { p <- if (src[key == k] == "buoy") P$buoy else P$chem; stopifnot(length(p) == length(role[[k]]))
    lapply(seq_along(p), function(i) list(from = p[[i]][1], to = p[[i]][2], role = role[[k]][i])) })]

  # ---- trust per lake viewer measure ----
  tt <- fread(trust_file); vt <- fread(file.path(out_dir, "variable_trust.csv")); LV <- c("None", "Low", "Medium", "High")
  low <- function(k) { g <- vapply(k, function(x) { if (x == "physics") return("High"); r <- tt$trust[tt$target == x]; stopifnot(length(r) == 1); r }, ""); LV[min(match(g, LV))] }
  R <- c(tp = "Annual TP HY2023-26 (held out)", tn = "Annual TN HY2023-26 (held out)", drp = "Annual DRP HY2023-26 (held out)", chl = "Annual chl-a HY2023-26 (held out)")
  T_ <- function(key, targets, recent = NULL, perf = key, good, bad, vkey = key, problem = NULL) {
    off <- vkey %in% vt$variable; if (off) targets <- strsplit(vt$targets[vt$variable == vkey], ";")[[1]]
    list(key = key, capped = grepl("capped at Low", if (off) vt$note[vt$variable == vkey] else ""), trust = if (off) vt$trust[vt$variable == vkey] else low(targets), table = off, targets = I(targets), recent = if (length(recent)) low(R[recent]) else NULL,
         perf = perf, good = good, bad = bad, problem = problem) }
  # known problems, in plain words (from the `issue` column of the trust table and the pairs exported here)
  pTP <- "Modelled TP (with floc) is about a third too low in 2012–17, and less than half of measured TP since 2021"
  pTN <- "Modelled TN is too high in most dosed years, because too much of it stays as ammonium"
  bed <- " The lake viewer reads the model’s bed (down to 28 m); this check is at the buoy’s 18–20.5 m."
  TR <- list(
    T_("surf_temp", "physics", good = "Warming and its seasonal timing", bad = "Daily extremes"),
    T_("bot_temp", "physics", good = "Bottom warming", bad = "Conditions below 20.5 m, which are not measured"),
    T_("vol_temp", "physics", perf = "surf_temp", good = "Whole-lake warming", bad = "Conditions below 20.5 m, which are not measured"),
    T_("surf_temp_max", "physics", perf = "surf_temp", good = "Direction of change in the warmest day", bad = "Exact peak temperatures"),
    T_("strat_days", "physics", good = "Change in the number of stratified days", bad = paste0("Exact day counts.", bed)),
    T_("strat_run", "physics", perf = "strat_days", good = "Whether spells get longer", bad = paste0("Exact spell lengths.", bed)),
    T_("drho", "physics", perf = "strat_days", good = "Whether stratification strengthens", bad = "Exact values at the bed"),
    T_("hypox_days", NULL, vkey = "anoxic_days", good = "Change in low-oxygen days", bad = paste0("Exact day counts.", bed)),
    T_("anox_days", c("Minimum bottom DO (CTD)", "Summer anoxia fraction"), perf = "hypox_days", good = "Direction of change", bad = paste0("Exact day counts.", bed)),
    T_("bot_o2", NULL, good = "Average change in bottom oxygen", bad = "Exact values at the bed"),
    T_("bot_o2_min", "Minimum bottom DO (CTD)", perf = "bot_o2", good = "Direction of change", bad = "Exact minimum values"),
    T_("surf_tp", NULL, "tp", good = "Long-run change between runs with steady dosing", bad = "Today’s level, the recent trend, or the first years after a change in dose", problem = pTP),
    T_("vol_tp", NULL, "tp", vkey = "surf_tp", perf = "surf_tp", good = "As surface TP", bad = "As surface TP", problem = pTP),
    T_("surf_frp", NULL, "drp", good = "Direction of change in annual means", bad = "Seasonal patterns, or exact levels (most samples are near the detection limit)"),
    T_("bot_frp", NULL, good = "Whether build-up during stratification gets stronger", bad = "Average levels, which are too high, or exact values at the bed"),
    T_("sed_frp", NULL, vkey = "sed_frp_flux", perf = "bot_frp", good = "Change in release between runs", bad = "A measured release rate: few direct observations exist"),
    T_("p_export", NULL, "tp", vkey = "p_export_t", perf = "surf_tp", good = "Relative change between runs", bad = "Tonnes per year today: it carries the same error as TP", problem = pTP),
    T_("surf_tn", NULL, "tn", good = "Direction of change", bad = "The effect of alum on TN", problem = pTN),
    T_("vol_tn", "Annual TN", "tn", perf = "surf_tn", good = "Direction of change", bad = "The effect of alum on TN", problem = pTN),
    T_("surf_nox", c("Annual NO3", "Seasonal NO3"), good = "Little: annual level only", bad = "Seasonal patterns, or the effect of alum"),
    T_("surf_nh4", c("Annual NH4", "Seasonal NH4"), good = "Not supported", bad = "Any conclusion", problem = "Modelled ammonium is several times too high in the dosed years"),
    T_("bot_nh4", NULL, good = "Whether build-up during stratification gets stronger", bad = "Average levels, which are far too high, or ammonium in the lake as a whole"),
    T_("tli4", NULL, c("tp", "tn", "chl"), good = "Direction of the climate effect", bad = "Today’s level, or the exact benefit of alum"),
    T_("tli3", NULL, c("tp", "tn", "chl"), perf = "tli4", good = "Direction of the climate effect", bad = "Today’s level, or the exact benefit of alum"),
    T_("tl_c", NULL, "chl", good = "Change in long-run averages", bad = "Recent levels or seasonal patterns"),
    T_("tl_p", NULL, "tp", good = "Long-run change between runs with steady dosing", bad = "Today’s level, or the first years after a change in dose", problem = pTP),
    T_("tl_n", NULL, "tn", good = "Direction of change", bad = "The effect of alum on TN", problem = pTN),
    T_("tl_s", NULL, good = "Average clarity and its change", bad = "Single years"),
    T_("surf_chl", NULL, "chl", good = "Change in long-run averages", bad = "Blooms, seasonal patterns or recent levels"),
    T_("secchi", NULL, good = "Average clarity and its change", bad = "Single years"))
  extra <- list(list(label = "Cyanobacteria and blooms", trust = vt$trust[vt$variable == "cyanobacteria"], why = "The model grows too few cyanobacteria (1–8% of summer algae across the ten parameter sets, against about 23% in samples), so it cannot be used for bloom risk. Stratification, low oxygen and warm water can be read as conditions that favour blooms."),
                list(label = "Years just after a change in alum dose", trust = vt$trust[vt$variable == "dose_transition"], why = "Puarenga dosing paused from September 2018 to November 2020. Modelled TP rose too early: it had already risen in the wet year 2017/18, peaked in 2018/19, and was falling before dosing resumed. Observed TP rose later, in 2021–22."))

  f5 <- fread("calibration/rebuild_m29/ensemble_members.csv")$fit
  js <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  dir.create(file.path(viewer_dir, "data"), FALSE, TRUE); out <- file.path(viewer_dir, "data", c("performance.js", "trust.js"))
  M2 <- lapply(seq_len(nrow(M)), function(i) list(key = M$key[i], group = M$group[i], label = M$label[i], unit = M$unit[i], dp = M$dp[i], src = sub(":.*", "", M$src[i]), step = M$step[i], periods = M$periods[[i]]))
  writeLines(paste0("window.__PERF=", js(list(meta = list(written = format(Sys.time(), "%Y-%m-%d %H:%M"), members = mem, phi = round(median(f5), 1), measures = M2,
    pause = c(2018 * 12 + 8, 2020 * 12 + 11), alum = 2006 * 12 + 5), series = series)), ";"), out[1], useBytes = TRUE)
  writeLines(paste0("window.__TRUST=", js(list(source = basename(trust_file), measures = setNames(TR, vapply(TR, `[[`, "", "key")), extra = extra)), ";"), out[2], useBytes = TRUE)
  message(sprintf("wrote %s (%.0f kB)", out, file.size(out) / 1e3), appendLF = TRUE)
  if (push) { if (!exists("upload_onedrive_file", mode = "function")) source(file.path("R", "sync_aeme_onedrive.R"))
    for (f in out) upload_onedrive_file(f, paste0("rotorua-pc10/website_assets/lake-viewer/", basename(f))) }
  invisible(out)
}
