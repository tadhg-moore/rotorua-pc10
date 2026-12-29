#' Export the climate x alum lake-model runs for the lake viewer
#'
#' Reads the per-run daily and monthly-profile parquet files written by calibration/climate_alum/04_worker.R
#' (calibration/climate_alum/output/runs/) and the historical run (output/hist_*.parquet), and writes one small
#' bundle, `website/lake-viewer/data/bundle.js` (window.__LAKE = {...}), read by `website/lake-viewer/js/app.js`.
#' The page works opened straight from disk.
#'
#' Contents (all values rounded):
#'  - annual: per run, per measure, one value per hydrological year (HY2027-2084)
#'  - monthly: per run x reporting period, per measure, 12 calendar-month climatologies (mean, or days per month)
#'  - hist: the same for the historical run (annual HY1989-2026, monthly 2007-26), plus observed TLI4 and its four terms
#'  - profiles: 2 m x month climatologies for temperature, oxygen, TP, FRP and NH4: the ensemble median per SSP,
#'    plus control, control2026, nodelta and the historical run (2007-26)
#'
#' TP, TLI and P export include phosphorus bound to suspended alum floc (since 30 Dec 2026). The TP profiles do not: the monthly profile
#' files hold no floc.
#'
#' The bundle is never committed (website/.gitignore). With push = TRUE it is uploaded to OneDrive
#' (rotorua-pc10/website_assets/lake-viewer/bundle.js); the target website_assets_lake_viewer_dir in _targets.R
#' downloads it for the site build (CI).
#'
#' Parameter ensemble (calibration/climate_alum/10_-12_): when the queue has a `member` column, each branch x dose is exported as
#' the median across members (so the page reads the same), and `unc` adds every member's whole-year value per branch x dose x
#' 20-year period x measure (the page pairs contrasts within a member and separates climate-model from parameter spread), plus
#' the parameter band of the time series and seasonal cycle.
#'
#' Usage: Rscript -e 'source("R/export_lake_viewer.R"); export_lake_viewer(push = TRUE)'
#'   ensemble: export_lake_viewer("calibration/climate_alum/output_ens", queue = "calibration/climate_alum/work_ens/queue.csv", push = TRUE)
export_lake_viewer <- function(out_dir = "calibration/climate_alum/output", viewer_dir = file.path("website", "lake-viewer"),
                               queue = "calibration/climate_alum/work/queue.csv", push = FALSE) {
  stopifnot(requireNamespace("arrow", quietly = TRUE), requireNamespace("data.table", quietly = TRUE),
            requireNamespace("jsonlite", quietly = TRUE))
  library(data.table)
  hy_of <- function(d) { d <- as.Date(d); as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7L) }
  periods <- list(`2027-56` = 2027:2056, `2041-70` = 2041:2070, `2055-84` = 2055:2084)
  # measure table: key, group, label, unit, kind (mean | days | annual = annual-only statistic), decimals
  M <- data.table::rbindlist(list(
    list("surf_temp", "temp", "Surface temperature (0–5 m)", "°C", "mean", 2),
    list("bot_temp", "temp", "Bottom temperature", "°C", "mean", 2),
    list("vol_temp", "temp", "Whole-lake temperature", "°C", "mean", 2),
    list("surf_temp_max", "temp", "Warmest day, surface", "°C", "annual", 2),
    list("strat_days", "strat", "Stratified days (Δρ > 0.2 kg/m³)", "days", "days", 1),
    list("strat_run", "strat", "Longest stratified spell", "days", "annual", 1),
    list("drho", "strat", "Top–bottom density difference", "kg/m³", "mean", 3),
    list("hypox_days", "oxy", "Low-oxygen days (bottom DO < 2 g/m³)", "days", "days", 1),
    list("anox_days", "oxy", "Anoxic days (bottom DO < 0.5 g/m³)", "days", "days", 1),
    list("bot_o2", "oxy", "Bottom dissolved oxygen", "g/m³", "mean", 2),
    list("bot_o2_min", "oxy", "Lowest bottom oxygen", "g/m³", "annual", 2),
    list("surf_tp", "p", "Surface TP", "mg/m³", "mean", 2),
    list("surf_frp", "p", "Surface FRP (DRP)", "mg/m³", "mean", 2),
    list("bot_frp", "p", "Bottom FRP (DRP)", "mg/m³", "mean", 2),
    list("vol_tp", "p", "Whole-lake TP", "mg/m³", "mean", 2),
    list("sed_frp", "p", "Sediment FRP release (lake-wide mean)", "mg P/m²/d", "mean", 3),
    list("p_export", "p", "P export to Ōhau Channel", "t/yr", "annual", 2),
    list("surf_tn", "n", "Surface TN", "mg/m³", "mean", 1),
    list("surf_nox", "n", "Surface nitrate (NOx-N)", "mg/m³", "mean", 2),
    list("surf_nh4", "n", "Surface ammonium (NH4-N)", "mg/m³", "mean", 2),
    list("bot_nh4", "n", "Bottom ammonium (NH4-N)", "mg/m³", "mean", 2),
    list("vol_tn", "n", "Whole-lake TN", "mg/m³", "mean", 1),
    list("tli4", "tli", "TLI4 (trophic level index)", "TLI units", "annual", 3),
    list("tli3", "tli", "TLI3 (no Secchi)", "TLI units", "annual", 3),
    list("tl_c", "tli", "TLI term: chlorophyll (TLc)", "TLI units", "annual", 3),
    list("tl_p", "tli", "TLI term: TP (TLp)", "TLI units", "annual", 3),
    list("tl_n", "tli", "TLI term: TN (TLn)", "TLI units", "annual", 3),
    list("tl_s", "tli", "TLI term: Secchi (TLs)", "TLI units", "annual", 3),
    list("surf_chl", "tli", "Surface chlorophyll a", "mg/m³", "mean", 2),
    list("secchi", "tli", "Secchi depth", "m", "mean", 3)), use.names = FALSE)
  setnames(M, c("key", "group", "label", "unit", "kind", "dp"))

  need <- c("date", "surf_temp", "bot_temp", "vol_temp", "drho", "bot_o2", "surf_tp", "surf_frp", "bot_frp", "vol_tp", "surf_tn",
            "surf_nox", "surf_nh4", "bot_nh4", "vol_tn", "surf_chl", "secchi", "overflow_vol", "top_tp", "PHS_frp_dsf",
            "surf_ALU_alp", "vol_ALU_alp", "top_ALU_alp")
  daily <- function(f) {
    D <- as.data.table(arrow::read_parquet(f))
    stopifnot(all(need %in% names(D))); D <- D[, need, with = FALSE]
    # TP includes P bound to suspended alum floc, as cc_annual() (calibration/climate_alum/cc_common.R); the daily files hold TP without it
    D[, `:=`(surf_tp = surf_tp + surf_ALU_alp * 30.974, vol_tp = vol_tp + vol_ALU_alp * 30.974, top_tp = top_tp + top_ALU_alp * 30.974)]
    D[, date := as.Date(date)][, `:=`(hy = hy_of(date), mon = as.integer(format(date, "%m")))]
    D[, `:=`(strat = as.numeric(drho > 0.2), hypox = as.numeric(bot_o2 < 2), anox = as.numeric(bot_o2 < 0.5),
             sed_frp = PHS_frp_dsf * 30.97, pexp = overflow_vol * top_tp / 1e9)]  # sediment-water FRP flux (lake mean), mmol/m2/d -> mg P; m3 x mg/m3 -> t
    # (SDF_Fsed_frp is the zone base rate, nearly constant: not the realised flux)
    D }
  run_len <- function(x) { r <- rle(x > 0.5); as.numeric(if (any(r$values, na.rm = TRUE)) max(r$lengths[r$values %in% TRUE]) else 0) }
  mean_keys <- M$key[M$kind == "mean"]
  annual_of <- function(D, years) {
    A <- D[, c(lapply(.SD, mean, na.rm = TRUE), .N), by = hy, .SDcols = mean_keys]
    B <- D[, .(strat_days = sum(strat, na.rm = TRUE), hypox_days = sum(hypox, na.rm = TRUE), anox_days = sum(anox, na.rm = TRUE),
               strat_run = run_len(strat), surf_temp_max = max(surf_temp, na.rm = TRUE), bot_o2_min = min(bot_o2, na.rm = TRUE),
               p_export = sum(pexp, na.rm = TRUE)), by = hy]
    A <- merge(A, B, by = "hy"); A <- A[N >= 360]
    tc <- 2.22 + 2.54 * log10(A$surf_chl); tp <- 0.218 + 2.92 * log10(A$surf_tp); tn <- -3.61 + 3.01 * log10(A$surf_tn)
    ts <- 5.10 + 2.27 * log10(1 / A$secchi - 1 / 40)
    A[, `:=`(tli3 = (tc + tp + tn) / 3, tli4 = (tc + tp + tn + ts) / 4, tl_c = tc, tl_p = tp, tl_n = tn, tl_s = ts)]
    A <- A[match(years, A$hy)]
    setNames(lapply(M$key, function(k) round(A[[k]], M$dp[M$key == k] + 1)), M$key)
  }
  monthly_of <- function(D, yrs) {
    d <- D[hy %in% yrs]; ny <- length(unique(d$hy))
    mm <- d[, lapply(.SD, mean, na.rm = TRUE), by = mon, .SDcols = mean_keys][order(mon)]
    dd <- d[, .(strat_days = sum(strat, na.rm = TRUE) / ny, hypox_days = sum(hypox, na.rm = TRUE) / ny,
                anox_days = sum(anox, na.rm = TRUE) / ny), by = mon][order(mon)]
    out <- c(lapply(mean_keys, function(k) round(mm[[k]], M$dp[M$key == k] + 1)),
             lapply(c("strat_days", "hypox_days", "anox_days"), function(k) round(dd[[k]], 2)))
    setNames(out, c(mean_keys, "strat_days", "hypox_days", "anox_days"))
  }
  # profiles: 2 m bins; mmol -> mg/m3 (P x 30.97, N x 14.01) and g/m3 (O2 x 32/1000)
  PV <- c(temp = 1, OXY_oxy = 0.032, TOT_tp = 30.97, PHS_frp = 30.97, NIT_amm = 14.01)
  prof_read <- function(f) {
    P <- as.data.table(arrow::read_parquet(f))[var %in% names(PV)]
    P[, month := as.Date(month)][, `:=`(hy = hy_of(month), mon = as.integer(format(month, "%m")), bin = floor(depth / 2))]
    P[, value := value * PV[var]]
    P }
  prof_of <- function(P, yrs) P[hy %in% yrs, .(value = mean(value, na.rm = TRUE)), by = .(var, mon, bin)]

  RD <- file.path(out_dir, "runs")
  ids <- sub("\\.done$", "", list.files(RD, "\\.done$")); ids <- ids[!grepl("_onechunk$", ids)]
  Q <- data.table::fread(queue)[id %in% ids]
  ens <- "member" %in% names(Q)
  if (ens) {   # only branch x dose combinations that every member present has run, so medians are over the same members
    nm <- uniqueN(Q$member); full <- Q[, .(n = uniqueN(member)), by = .(branch, scen)][n == nm]; Q <- Q[full, on = .(branch, scen), nomatch = NULL]
    stopifnot(nrow(Q) > 0); message(sprintf("ensemble: %d members, %d branch x dose combinations complete", nm, nrow(full))) }
  years <- 2027:2084
  ann <- list(); mon <- list(); prof <- list(); t0 <- Sys.time()
  for (i in seq_len(nrow(Q))) { id <- Q$id[i]
    D <- daily(file.path(RD, paste0(id, "_daily.parquet")))
    ann[[id]] <- annual_of(D, years)
    mon[[id]] <- lapply(periods, function(y) monthly_of(D, y))
    pf <- file.path(RD, paste0(id, "_profiles.parquet"))
    if (file.exists(pf)) { PP <- prof_read(pf)
      for (pn in names(periods)) { p <- prof_of(PP, periods[[pn]]); p[, `:=`(id = id, period = pn)]; prof[[length(prof) + 1]] <- p } }
    message(sprintf("%2d/%d %s (%.0f s)", i, nrow(Q), id, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  PR <- rbindlist(prof); PR <- merge(PR, Q[, .(id, branch, ssp, scen)], by = "id")
  unc <- NULL
  if (ens) {
    key <- paste0(Q$branch, "_", Q$scen)
    med <- function(vs) { m <- do.call(rbind, vs); apply(m, 2, function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE)) }
    members <- sort(unique(Q$member)); sig <- function(x) signif(x, 5)
    ids_of <- function(x) paste0(members, "__", x)
    # per branch x dose x period x measure: the whole-year value of EVERY member (in `members` order), so the page can pair contrasts
    # within a member and separate climate-model from parameter spread
    mem <- setNames(lapply(unique(key), function(x) { i <- ids_of(x); setNames(lapply(names(periods), function(p) {
      yy <- years %in% periods[[p]]
      setNames(lapply(M$key, function(k) sig(vapply(i, function(z) mean(ann[[z]][[k]][yy], na.rm = TRUE), 1, USE.NAMES = FALSE))), M$key) }),
      names(periods)) }), unique(key))
    # parameter bands for the time series and seasonal cycle: each member's median over climate models, then lowest and highest member
    band <- function(ids_by_member) { n <- length(ids_by_member[[1]]); m <- do.call(rbind, ids_by_member)
      list(lo = sig(apply(m, 2, function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE))),
           hi = sig(apply(m, 2, function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)))) }
    grp <- ifelse(Q$ssp %in% c("ssp126", "ssp245", "ssp370"), Q$ssp, Q$branch)
    keys_g <- unique(paste(grp, Q$scen, sep = "_"))
    ann_band <- setNames(lapply(keys_g, function(g) { br <- unique(key[paste(grp, Q$scen, sep = "_") == g])
      setNames(lapply(M$key, function(k) band(lapply(members, function(mm) med(lapply(paste0(mm, "__", br), function(z) ann[[z]][[k]]))))), M$key) }), keys_g)
    mon_band <- setNames(lapply(keys_g, function(g) { br <- unique(key[paste(grp, Q$scen, sep = "_") == g])
      setNames(lapply(names(periods), function(p) { ks <- names(mon[[paste0(members[1], "__", br[1])]][[p]])
        setNames(lapply(ks, function(k) band(lapply(members, function(mm) med(lapply(paste0(mm, "__", br), function(z) mon[[z]][[p]][[k]]))))), ks) }),
        names(periods)) }), keys_g)
    unc <- list(members = members, mem = mem, ann_band = ann_band, mon_band = mon_band)
    ids2 <- unique(key)
    ann <- setNames(lapply(ids2, function(x) { i <- Q$id[key == x]; setNames(lapply(M$key, function(k) round(med(lapply(ann[i], `[[`, k)), M$dp[M$key == k] + 1)), M$key) }), ids2)
    mon <- setNames(lapply(ids2, function(x) { i <- Q$id[key == x]; setNames(lapply(names(periods), function(p) {
      ks <- names(mon[[i[1]]][[p]]); setNames(lapply(ks, function(k) round(med(lapply(mon[i], function(z) z[[p]][[k]])), if (k %in% M$key) M$dp[M$key == k] + 1 else 2)), ks) }), names(periods)) }), ids2)
    Q <- Q[!duplicated(key)]; Q[, id := paste0(branch, "_", scen)]
  }
  PR[, grp := fifelse(ssp %in% c("ssp126", "ssp245", "ssp370"), ssp, branch)]
  PR <- PR[, .(value = median(value)), by = .(grp, scen, period, var, mon, bin)]
  nb <- max(PR$bin) + 1
  pack <- function(d) { m <- matrix(NA_real_, 12, nb); m[cbind(d$mon, d$bin + 1)] <- d$value; signif(as.vector(t(m)), 4) }  # month-major
  profiles <- list()
  for (key in unique(PR[, paste(grp, scen, period, sep = "|")])) {
    d <- PR[paste(grp, scen, period, sep = "|") == key]
    profiles[[key]] <- lapply(split(d, d$var), pack) }
  # historical run (ensemble: median of the members' historical runs)
  hyears <- 1989:2026
  hf <- if (ens) list.files(file.path(out_dir, "members"), "_hist_daily[.]parquet$", full.names = TRUE) else file.path(out_dir, "hist_daily.parquet")
  hpf <- if (ens) list.files(file.path(out_dir, "members"), "_hist_profiles[.]parquet$", full.names = TRUE) else file.path(out_dir, "hist_profiles.parquet")
  hd <- lapply(hf, daily)
  med_list <- function(L) { if (length(L) == 1) return(L[[1]]); setNames(lapply(names(L[[1]]), function(k)
    round(apply(do.call(rbind, lapply(L, `[[`, k)), 2, stats::median, na.rm = TRUE), 4)), names(L[[1]])) }
  hp <- rbindlist(lapply(hpf, function(f) prof_of(prof_read(f), 2007:2026)))[, .(value = median(value)), by = .(var, mon, bin)]
  profiles[["hist|hist|2007-26"]] <- lapply(split(hp, hp$var), pack)
  ob <- data.table::fread(file.path(out_dir, "obs_tli_annual.csv"))[hy %in% hyears & grepl("mean of sites", site)]
  if (ens) {   # historical run: each member's 2007-26 whole-year value (baseline for paired changes)
    hm <- lapply(hd, annual_of, years = 2007:2026)
    unc$hist <- setNames(lapply(M$key, function(k) signif(vapply(hm, function(z) mean(z[[k]], na.rm = TRUE), 1), 5)), M$key) }
  hist <- list(years = hyears, annual = med_list(lapply(hd, annual_of, years = hyears)), monthly = med_list(lapply(hd, monthly_of, yrs = 2007:2026)),
               obs_tli4 = round(ob$tli4[match(hyears, ob$hy)], 3),
               obs = setNames(lapply(c("tli4", "tl_c", "tl_p", "tl_n", "tl_s"), function(k) round(ob[[k]][match(hyears, ob$hy)], 3)),
                              c("tli4", "tl_c", "tl_p", "tl_n", "tl_s")))
  phi <- if (ens) stats::median(data.table::fread("calibration/rebuild_m29/ensemble_members.csv")$fit) else
    data.table::fread(file.path(out_dir, "best_member.csv"))$fit
  runs <- Q[, .(id, branch, gcm, ssp, scen, mult, tier)]
  B <- list(
    meta = list(written = format(Sys.time(), "%Y-%m-%d %H:%M"), years = years, periods = names(periods),
                ssps = c("ssp126", "ssp245", "ssp370"), gcms = sort(unique(Q$gcm[Q$ssp %in% c("ssp126", "ssp245", "ssp370")])),
                doses = list(D0 = 0, D2 = 0.5, D1 = 1), depth_bins = (seq_len(nb) - 1) * 2, model_phi = round(phi, 2), n_members = if (ens) length(unc$members) else 1L,
                n_runs = nrow(Q), measures = M, profile_vars = names(PV)),
    runs = runs, annual = ann, monthly = mon, hist = hist, profiles = profiles, unc = unc)
  dir.create(file.path(viewer_dir, "data"), recursive = TRUE, showWarnings = FALSE)
  js <- paste0("window.__LAKE=", jsonlite::toJSON(B, auto_unbox = TRUE, na = "null", digits = NA, dataframe = "rows"), ";\n")
  f <- file.path(viewer_dir, "data", "bundle.js"); writeLines(js, f, useBytes = TRUE)
  message(sprintf("wrote %s (%.2f MB)", f, file.size(f) / 1e6))
  if (push) push_lake_viewer(f)
  invisible(f)
}

#' Upload the lake viewer bundle to OneDrive (rotorua-pc10/website_assets/lake-viewer/), where the site build
#' picks it up (target website_assets_lake_viewer_dir). Uses the OneDrive session of R/sync_aeme_onedrive.R.
push_lake_viewer <- function(f = file.path("website", "lake-viewer", "data", "bundle.js")) {
  stopifnot(file.exists(f))
  if (!exists("upload_onedrive_file", mode = "function")) source(file.path("R", "sync_aeme_onedrive.R"))
  upload_onedrive_file(f, "rotorua-pc10/website_assets/lake-viewer/bundle.js")
  message("uploaded ", f, " to OneDrive rotorua-pc10/website_assets/lake-viewer/")
  invisible(f)
}
