# Functions of the transient climate runner (calibration/transient/README.md). Base R + ncdf4; sourced from the repository root.
#
# Every run is one uninterrupted simulation: the calibrated GLM folder as built (its own start to BRANCH - 1), then the
# scenario (BRANCH to the end of the year map). The files up to BRANCH are the same in every run, so no restart is needed.

for (f in c("scenario_climate_workflow", "stream_temperature", "calc_alum_inflow", "build_alum_scenarios", "transient_metrics",
            "zoop_theta")) source(file.path("R", paste0(f, ".R")))

BRANCH <- as.Date("2026-07-01")
DOSED  <- c(Puarenga = "puarenga_alum_l_per_day", Utuhina = "utuhina_alum_l_per_day")
MET_SCALE <- c(MET_radswd = 10, MET_radlwd = 10, MET_tmpair = 100, MET_humrel = 100, MET_wndspd = 1000, MET_pprain = 1e7, MET_prsttn = 0.1)

`%||%` <- function(a, b) if (is.null(a)) b else a

branch_id <- function(gcm, scenario)
  ifelse(scenario %in% c("control", "control2026", "nodelta"), scenario, paste(gcm, scenario, sep = "_"))

# ---- Hourly met, stored as scaled integers (small files) -------------------------------------------------------------------------

#' Hourly AEME met -> list(start, n, values as integers). `start` is the local wall-clock time, labelled UTC.
encode_met <- function(met) {
  miss <- setdiff(names(MET_SCALE), names(met)); if (length(miss)) stop("hourly met lacks ", paste(miss, collapse = ", "))
  tz <- attr(met$Date, "tzone"); if (is.null(tz) || !nzchar(tz[1])) stop("hourly met has no time zone")
  t <- as.POSIXct(format(met$Date, "%Y-%m-%d %H:%M:%S", tz = tz[1]), tz = "UTC")
  if (any(diff(as.numeric(t)) != 3600)) stop("hourly met is not a regular hourly series")
  v <- lapply(names(MET_SCALE), function(k) as.integer(round(met[[k]] * MET_SCALE[[k]]))); names(v) <- names(MET_SCALE)
  if (anyNA(unlist(v))) stop("hourly met has missing values")
  c(list(start = t[1], n = length(t), tz = tz[1]), v)
}

#' ... -> data frame in GLM columns and units (W/m2, degC, %, m/s, m/day, hPa)
decode_met <- function(e) data.frame(time = e$start + 3600 * (seq_len(e$n) - 1), ShortWave = e$MET_radswd / 10, LongWave = e$MET_radlwd / 10,
  AirTemp = e$MET_tmpair / 100, RelHum = e$MET_humrel / 100, WindSpeed = e$MET_wndspd / 1000,
  Rain = e$MET_pprain / 1e7 * 24, Snow = 0, AirPres = e$MET_prsttn * 10 / 100)

read_glm_met <- function(file) {
  d <- utils::read.csv(file, strip.white = TRUE, check.names = FALSE, colClasses = c("character", rep("numeric", 8)))
  names(d) <- trimws(names(d)); d$time <- as.POSIXct(d$time, format = "%Y-%m-%d %H:%M:%S", tz = "UTC"); d
}

# Mean hour of the day of shortwave: tells a shifted clock (UTC against local time) apart
sun_hour <- function(d) { h <- as.POSIXlt(d$time)$hour; a <- 2 * pi * h / 24; (atan2(sum(d$ShortWave * sin(a)), sum(d$ShortWave * cos(a))) %% (2 * pi)) * 24 / (2 * pi) }

# ---- Alum ------------------------------------------------------------------------------------------------------------------------

#' Dose (L/day) and the in-stream reaction (rule V1, calibration/alum/stream_variant.R) on an untreated inflow in GLM units
apply_alum <- function(d, stream, litres) {
  dose <- ifelse(d$flow > 0, calc_alum_inflow(litres, d$flow), 0); frp <- d$PHS_frp
  R <- ifelse(frp > 0, dose / frp, 0)
  f <- if (stream == "Utuhina") rep(0.45, length(R)) else 0.9 * pmin(1, R / 23)
  B <- ifelse(dose > 0 & frp > 0, pmin(f * frp, dose), 0)
  d$PHS_frp <- frp - B; d$ALU_ala <- dose - B; d$ALU_alp <- B
  d
}

# ---- Inputs ----------------------------------------------------------------------------------------------------------------------

glm_dir <- function(inputs, which) file.path(inputs, which)

nml_get <- function(L, key) { i <- grep(paste0("^\\s*", key, "\\s*="), L); if (length(i) != 1) stop("glm4.nml: expected one '", key, "', found ", length(i)); trimws(sub("^[^=]*=", "", L[i])) }
nml_set <- function(L, key, value) { nml_get(L, key); i <- grep(paste0("^\\s*", key, "\\s*="), L); L[i] <- paste0("   ", key, " = ", value); L }

inflow_names <- function(inputs) sub("^inflow_(.*)[.]csv$", "\\1", list.files(file.path(inputs, "model/bcs"), "^inflow_.*[.]csv$"))
is_rain <- function(nm) grepl("rain", nm, ignore.case = TRUE)
read_inflow <- function(file) { d <- utils::read.csv(file, check.names = FALSE); d$time <- as.Date(d$time); d }

#' Read what pack_inputs.R wrote. `branches`: the ones whose hourly met is needed (control is always read: it fills the days
#' between the end of the calibrated folder's forcing and BRANCH, in every run alike).
load_inputs <- function(inputs, branches = character()) {
  meta <- readRDS(file.path(inputs, "meta.rds"))
  need <- unique(c("control", branches)); f <- file.path(inputs, "met", paste0(need, ".rds"))
  if (any(!file.exists(f))) stop("no hourly met for ", paste(need[!file.exists(f)], collapse = ", "), " in ", inputs)
  miss <- setdiff(c(need, "nodelta"), names(meta$daily)); if (length(miss)) stop("no daily met for ", paste(miss, collapse = ", "))
  nms <- inflow_names(inputs); k <- setdiff(nms[!is_rain(nms)], names(stream_temp_k()))
  if (length(k)) stop("stream_temp_k() has no value for ", paste(k, collapse = ", "))
  on <- lapply(stats::setNames(nms, nms), function(n) read_inflow(file.path(inputs, "model/bcs", paste0("inflow_", n, ".csv"))))
  off <- on; for (s in names(DOSED)) off[[s]] <- read_inflow(file.path(inputs, "untreated", paste0("inflow_", s, ".csv")))
  c(meta, list(dir = inputs, on = on, off = off, nml = readLines(file.path(inputs, "model/glm4.nml"), warn = FALSE)))
}

#' Checks that must pass before anything runs. Returns a table; stops on a failure.
check_inputs <- function(x, tol = 0.01) {
  rows <- list(); add <- function(check, value, ok) rows[[length(rows) + 1]] <<- data.frame(check = check, value = value, ok = ok)
  # 1. untreated inflow + dose record + rule V1 = the calibrated folder's dosed inflow
  rec <- as.data.frame(x$dosing); rec$Date <- as.Date(rec$Date); rec <- rec[!is.na(rec$Date), ]
  for (s in names(DOSED)) {
    a <- x$on[[s]]; o <- x$off[[s]][match(a$time, x$off[[s]]$time), ]; L <- rec[[DOSED[[s]]]][match(a$time, rec$Date)]
    k <- !is.na(L) & L > 0 & a$time < BRANCH & !is.na(o$flow); m <- apply_alum(o[k, ], s, L[k]); a <- a[k, ]
    for (v in c("ALU_ala", "ALU_alp", "PHS_frp")) { e <- mean(abs(m[[v]] - a[[v]])) / mean(a[[v]])
      add(paste(s, v, "rebuilt from the dose record: mean abs. difference"), sprintf("%.2f %%", 100 * e), is.finite(e) && e < tol) }
    if (any(x$off[[s]]$ALU_ala > 0)) stop("untreated ", s, " inflow carries alum")
  }
  # 2. the clock and level of the scenario met against the calibrated folder's met, whole periods
  h <- read_glm_met(file.path(x$dir, "model/bcs/meteo_glm.csv")); h <- h[h$time < as.POSIXct(BRANCH, tz = "UTC") & h$time >= as.POSIXct("1979-07-01", tz = "UTC"), ]
  s <- decode_met(readRDS(file.path(x$dir, "met/control.rds"))); w <- s[s$time >= as.POSIXct(BRANCH, tz = "UTC"), ]
  for (m in c("01", "07")) { a <- sun_hour(h[format(h$time, "%m") == m, ]); b <- sun_hour(w[format(w$time, "%m") == m, ]); d <- (b - a + 12) %% 24 - 12
    add(paste0("clock of the scenario met, month ", m, ": hours later than the folder's"), sprintf("%.2f", d), abs(d) < 0.6) }
  lim <- c(ShortWave = 12, LongWave = 6, AirTemp = 0.8, RelHum = 4, WindSpeed = 0.4, AirPres = 3)
  for (v in names(lim)) { d <- mean(w[[v]]) - mean(h[[v]]); add(paste("control minus folder, mean", v), sprintf("%.2f (limit %.1f)", d, lim[[v]]), abs(d) < lim[[v]]) }
  # 3. rain reaches the lake once
  if (any(is_rain(names(x$on))) && max(h$Rain) > 0) stop("rain is both an inflow and in the met file")
  add("rain enters as", if (any(is_rain(names(x$on)))) "inflow" else "met", TRUE)
  # 4. outlet: only a weir, or a constant prescribed outflow, can be carried forward
  no <- as.integer(nml_get(x$nml, "num_outlet"))
  if (no > 0) { q <- utils::read.csv(file.path(x$dir, "model/bcs/outflow_wbal.csv"))[[2]]; q <- utils::tail(q, 365)
    add("prescribed outflow is constant over its last year", sprintf("%.3f-%.3f", min(q), max(q)), no == 1 && diff(range(q)) < 1e-6) }
  out <- do.call(rbind, rows)
  if (!all(out$ok)) { print(out[!out$ok, ], row.names = FALSE); stop("the inputs failed ", sum(!out$ok), " check(s)") }
  out
}

# ---- Build one run ---------------------------------------------------------------------------------------------------------------

#' Inflow files of one run. Delivery tier T1: the source year's untreated flows and loads; stream temperature follows the branch
#' (k per stream) with oxygen; rain on the lake follows the branch's rain; alum is dosed last, as a load.
build_inflows <- function(x, branch, alum, stop) {
  dates <- seq(BRANCH, stop, by = "day"); day <- function(b, v, t) { d <- x$daily[[b]]; d[[v]][match(t, d$Date)] }
  src <- transient_source_dates(dates, x$year_map)
  d_air <- day(branch, "MET_tmpair", dates) - day("nodelta", "MET_tmpair", dates)
  r0 <- day("nodelta", "MET_pprain", dates); ratio <- ifelse(r0 > 0, day(branch, "MET_pprain", dates) / r0, 1)
  if (anyNA(d_air) || anyNA(ratio)) stop("daily met of ", branch, " does not cover ", BRANCH, " to ", stop)
  rec_end <- max(as.Date(x$dosing$Date), na.rm = TRUE)
  k <- c(stream_temp_k())

  take <- function(o, d, nm) {                         # rows of the untreated record on source dates d
    last <- max(o$time); late <- d > last
    if (any(late)) { if (max(d) - last > 7) stop(nm, ": the inflow record ends ", last, " but source dates run to ", max(d)); d[late] <- last }
    i <- match(d, o$time); if (anyNA(i)) stop(nm, ": no inflow record on ", d[is.na(i)][1]); o[i, ]
  }
  out <- lapply(stats::setNames(names(x$on), names(x$on)), function(nm) {
    h <- x$on[[nm]]; h <- h[h$time < BRANCH, ]; o <- x$off[[nm]]
    gap <- if (max(h$time) < BRANCH - 1) seq(max(h$time) + 1, BRANCH - 1, by = "day") else as.Date(character())
    if (length(gap) > 366) stop(nm, ": inflows end ", max(h$time), ", more than a year before ", BRANCH)
    if (length(gap)) { g <- take(o, transient_source_dates(gap, x$year_map), nm); g$time <- gap; h <- rbind(h, g) }
    f <- take(o, src, nm); f$time <- dates
    if (is_rain(nm)) { f$flow <- f$flow * ratio; f$temp <- f$temp + d_air } else {
      names(f)[match(c("temp", "OXY_oxy"), names(f))] <- c("HYD_temp", "CHM_oxy")
      f <- adjust_stream_temperature(f, d_air, k[[nm]])
      names(f)[match(c("HYD_temp", "CHM_oxy"), names(f))] <- c("temp", "OXY_oxy") }
    if (nm %in% names(DOSED)) {
      L <- alum_scenario_dose(c(h$time, dates), x$dosing, code = alum, from = BRANCH)[[nm]]; n <- nrow(h)
      z <- h$time > rec_end                             # after the dose record: business as usual to the branch point
      if (any(z)) { u <- if (length(gap)) rbind(o[o$time < min(gap), ], h[h$time %in% gap, ]) else o
        h[z, ] <- apply_alum(u[match(h$time[z], u$time), ], nm, L[seq_len(n)][z]) }
      f <- apply_alum(f, nm, L[-seq_len(n)]) }
    y <- rbind(h, f); if (anyNA(y) || any(diff(as.integer(y$time)) != 1)) stop(nm, ": gaps or missing values in the built inflow")
    y })
  attr(out, "gap_days") <- as.integer(BRANCH - 1 - max(x$on[[1]]$time[x$on[[1]]$time < BRANCH]))
  out
}

#' Hourly GLM met of one run: the folder's file to BRANCH, then the branch (rain zeroed when rain is an inflow)
write_run_met <- function(x, branch, file, stop) {
  src <- file.path(x$dir, "model/bcs/meteo_glm.csv"); L <- readLines(src); t <- substr(L[-1], 1, 10); keep <- t < format(BRANCH)
  old <- L[-1][keep]; last <- as.POSIXct(substr(old[length(old)], 1, 19), tz = "UTC"); t0 <- as.POSIXct(BRANCH, tz = "UTC")
  cols <- trimws(strsplit(L[1], ",")[[1]]); rain_in <- any(is_rain(names(x$on)))
  fmt <- function(d) { if (rain_in) d$Rain <- 0
    do.call(paste, c(list(format(d$time, "%Y-%m-%d %H:%M:%S")), lapply(cols[-1], function(v) sprintf(if (v %in% c("Rain", "Snow")) "%.8f" else "%.3f", d[[v]])), sep = ",")) }
  g <- NULL
  if (last < t0 - 3600) { if (t0 - last > as.difftime(367, units = "days")) stop("met ends ", last, ", more than a year before ", BRANCH)
    g <- decode_met(readRDS(file.path(x$dir, "met/control.rds"))); g <- g[g$time > last & g$time < t0, ]
    if (nrow(g) != as.numeric(t0 - last, units = "hours") - 1) stop("the control met does not fill ", last, " to ", BRANCH) }
  s <- decode_met(readRDS(file.path(x$dir, "met", paste0(branch, ".rds")))); end <- as.POSIXct(stop + 1, tz = "UTC")
  s <- s[s$time >= t0 & s$time < end, ]
  if (nrow(s) != as.numeric(end - t0, units = "hours")) stop("the hourly met of ", branch, " does not cover ", BRANCH, " to ", stop)
  writeLines(c(L[1], old, if (!is.null(g)) fmt(g), fmt(s)), file)
}

#' Write the GLM folder of one run
build_run <- function(x, branch, alum, dir, stop, start = NULL, max_layers = NULL) {
  dir.create(file.path(dir, "bcs"), recursive = TRUE); dir.create(file.path(dir, "output"))
  file.copy(setdiff(list.files(file.path(x$dir, "model"), full.names = TRUE), file.path(x$dir, "model", c("bcs", "output"))), dir, recursive = TRUE)
  aed <- list.files(file.path(x$dir, "model/aed"), all.files = TRUE, no.. = TRUE, full.names = TRUE); file.copy(aed, file.path(dir, "aed"))
  inf <- build_inflows(x, branch, alum, stop)
  for (nm in names(inf)) { d <- inf[[nm]]; d$time <- format(d$time); d[-1] <- lapply(d[-1], round, 7)
    utils::write.csv(d, file.path(dir, "bcs", paste0("inflow_", nm, ".csv")), row.names = FALSE, quote = FALSE) }
  write_run_met(x, branch, file.path(dir, "bcs/meteo_glm.csv"), stop)
  of <- file.path(x$dir, "model/bcs/outflow_wbal.csv")
  if (file.exists(of)) { o <- utils::read.csv(of); o$time <- as.Date(o$time); o <- o[o$time < BRANCH, ]
    o <- rbind(o, data.frame(time = seq(max(o$time) + 1, stop, by = "day"), flow = utils::tail(o$flow, 1))); o$time <- format(o$time)
    utils::write.csv(o, file.path(dir, "bcs/outflow_wbal.csv"), row.names = FALSE, quote = FALSE) }
  L <- nml_set(x$nml, "stop", paste0("'", stop, " 00:00:00'")); if (!is.null(start)) L <- nml_set(L, "start", paste0("'", start, " 00:00:00'"))
  if (!is.null(max_layers)) L <- nml_set(L, "max_layers", max_layers)
  writeLines(L, file.path(dir, "glm4.nml"))
  invisible(attr(inf, "gap_days"))
}

# ---- Summaries -------------------------------------------------------------------------------------------------------------------

water_density <- function(t) 1000 * (1 - (t + 288.9414) * (t - 3.9863)^2 / (508929.2 * (t + 68.12963)))

#' Daily lake summary. Definitions as calibration/rebuild_m29/60_status_figures.R: 0-6 m thickness-weighted means, TP with the
#' refractory pool and suspended alum floc, TN with the refractory pool. Bottom values: layers centred at 17 m or deeper
#' (R/transient_metrics.R), and _bed the lowest layer. Units mg/m3 (nutrients, chl-a), mg/L (oxygen), degC, 1/m.
daily_summary <- function(nc_file, max_layers = Inf) {
  nc <- ncdf4::nc_open(nc_file); on.exit(ncdf4::nc_close(nc)); vn <- names(nc$var)
  tu <- ncdf4::ncatt_get(nc, "time", "units")$value; tm <- as.vector(ncdf4::ncvar_get(nc, "time")); n <- length(tm)
  date <- as.Date(as.POSIXct(sub("^hours since ", "", tu), tz = "UTC") + tm * 3600 - 1)      # value written at the end of its day
  rd <- function(v) { a <- ncdf4::ncvar_get(nc, v); a[!is.finite(a) | abs(a) > 1e30] <- NA; a }
  ns <- as.vector(ncdf4::ncvar_get(nc, "NS"))
  if (anyNA(ns) || any(ns < 1) || any(diff(tm) != 24)) stop("output.nc is damaged (missing days or layer counts)")
  if (max(ns) >= max_layers - 1) stop("the lake reached the limit of ", max_layers, " layers: raise --max-layers")
  z <- rd("z"); z <- z[seq_len(max(ns)), ]; nl <- nrow(z)
  valid <- row(z) <= rep(ns, each = nl); z[!valid] <- NA; bot <- rbind(0, z[-nl, ]); surf <- rep(z[cbind(ns, seq_len(n))], each = nl)
  W <- function(from, to) { w <- pmin(z, surf - from) - pmax(bot, surf - to); w[!is.finite(w) | w < 0] <- 0; w }
  w6 <- W(0, 6); w2 <- W(0, 2); wb <- W(17, 1e3)
  lay <- function(v) rd(v)[seq_len(nl), ]; avg <- function(a, w) { k <- is.finite(a); a[!k] <- 0; colSums(a * w) / colSums(w * k) }
  opt <- function(v) if (v %in% vn) lay(v) else 0
  te <- lay("temp"); ox <- lay("OXY_oxy") * 31.998 / 1000; frp <- lay("PHS_frp") * 30.974; nh <- lay("NIT_amm") * 14.007
  tp <- (lay("TOT_tp") + opt("OGM_dopr") + opt("ALU_alp")) * 30.974; tn <- (lay("TOT_tn") + opt("OGM_donr")) * 14.007
  out <- data.frame(Date = date, level = surf[seq(1, by = nl, length.out = n)], temp_surf = avg(te, w2), temp_bot = avg(te, wb),
    oxy_surf = avg(ox, w2), oxy_bot = avg(ox, wb), oxy_bed = ox[1, ], tp = avg(tp, w6), tn = avg(tn, w6), drp = avg(frp, w6), nh4 = avg(nh, w6),
    no3 = avg(lay("NIT_nit") * 14.007, w6), tp_bot = avg(tp, wb), drp_bot = avg(frp, wb), nh4_bot = avg(nh, wb), chla = avg(lay("PHY_tchla"), w6), kd = avg(lay("extc"), w6))
  for (g in intersect(c("PHY_cyano", "PHY_green", "PHY_diatom"), vn)) out[[paste0(tolower(sub("PHY_", "", g)), "_c")]] <- avg(lay(g), w6)
  if ("ALU_alp" %in% vn) out$alum_floc_p <- avg(lay("ALU_alp") * 30.974, w6)
  # lake-wide sediment and alum pools and fluxes (time-only variables), in model units
  for (v in grep("^(ALU|SDF|PHS|NIT|OXY|OGM)_", vn, value = TRUE)) {
    len <- vapply(nc$var[[v]]$dim, function(d) d$len, numeric(1)); if (prod(len) == n) out[[v]] <- as.vector(rd(v)) }
  out$drho <- water_density(out$temp_bot) - water_density(out$temp_surf)
  out <- add_strat_anoxia(out); out$strat <- out$drho > 0.2                                   # density threshold of the strategy page
  if (anyDuplicated(out$Date)) stop("daily output has duplicate dates")
  out
}

#' Hydrological-year table: Burns TLI (annual means; Secchi = 1.94 / Kd), day counts and longest spells
annual_summary <- function(d, min_days = 360) {
  longest <- function(v) { v <- v[!is.na(v)]; if (!any(v)) 0L else max(rle(v)$lengths[rle(v)$values]) }
  v <- c("level", "temp_surf", "temp_bot", "oxy_bot", "tp", "tn", "drp", "nh4", "no3", "chla", intersect(c("cyano_c", "green_c", "diatom_c", "alum_floc_p"), names(d)))
  a <- do.call(rbind, lapply(split(d, d$wy), function(g) data.frame(hy = g$wy[1], n_days = nrow(g), as.list(colMeans(g[v])), secchi = mean(1.94 / g$kd),
    strat_days = sum(g$strat), anoxic_days = sum(g$anoxic), longest_strat = longest(g$strat), longest_anoxic = longest(g$anoxic))))
  a <- a[a$n_days >= min_days, ]; rownames(a) <- NULL
  a$tl_c <- 2.22 + 2.54 * log10(a$chla); a$tl_p <- 0.218 + 2.92 * log10(a$tp); a$tl_n <- -3.61 + 3.01 * log10(a$tn); a$tl_s <- 5.10 + 2.27 * log10(1 / a$secchi - 1 / 40)
  a$tli3 <- (a$tl_c + a$tl_p + a$tl_n) / 3; a$tli4 <- (a$tl_c + a$tl_p + a$tl_n + a$tl_s) / 4
  a
}

#' Scenario minus control (same alum code) by reporting period, from annual_<run>.csv `files`
scenario_minus_control <- function(files, periods = list(`2027-46` = 2027:2046, `2041-60` = 2041:2060, `2065-84` = 2065:2084), control = "control") {
  A <- do.call(rbind, lapply(files, utils::read.csv))
  if (is.null(A)) return(NULL)
  v <- setdiff(names(A), c("branch", "alum", "hy", "n_days")); rows <- list()
  for (p in names(periods)) for (al in unique(A$alum)) {
    y <- periods[[p]]; m <- function(b) { k <- A$branch == b & A$alum == al & A$hy %in% y; if (sum(k) == length(y)) colMeans(A[k, v]) }
    c0 <- m(control); if (is.null(c0)) next
    for (b in setdiff(unique(A$branch), control)) { s <- m(b); if (!is.null(s)) rows[[length(rows) + 1]] <- data.frame(branch = b, alum = al, period = p, variable = v, control = c0, scenario = s, difference = s - c0) } }
  r <- do.call(rbind, rows); if (!is.null(r)) rownames(r) <- NULL; r
}
