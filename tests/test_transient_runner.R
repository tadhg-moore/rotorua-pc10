# Tests for the input side of the transient climate runner (calibration/transient/transient_lib.R) on a small made-up bundle; no GLM needed.
# Run from the repo root: Rscript --vanilla tests/test_transient_runner.R
source("calibration/transient/transient_lib.R")
.fails <- 0L
test <- function(desc, code) { r <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e))
  cat(if (is.null(r)) "PASS" else "FAIL", "-", desc, if (!is.null(r)) paste0(": ", r), "\n"); if (!is.null(r)) .fails <<- .fails + 1L }
expect_error <- function(code, pattern) { m <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e)); if (is.null(m) || !grepl(pattern, m)) stop("expected an error matching '", pattern, "', got: ", m) }
near <- function(a, b, tol = 1e-8) stopifnot(length(a) == length(b), max(abs(a - b)) < tol)

set.seed(1); root <- tempfile("transient_"); for (d in c("model/bcs", "model/aed", "untreated", "met")) dir.create(file.path(root, d), recursive = TRUE)
days <- seq(as.Date("2018-07-01"), as.Date("2026-06-28"), "day"); n <- length(days); rec_end <- as.Date("2026-02-28")
ym <- data.frame(target_year = 2026:2029, source_year = c(2019L, 2021L, 2020L, 2026L), start_month = 7L)     # HY2028 is a leap year, as HY2020
dosing <- data.frame(Date = days[days <= rec_end]); dosing$puarenga_alum_l_per_day <- 2000; dosing$utuhina_alum_l_per_day <- 1000
season <- 15 + 5 * cos(2 * pi * (as.POSIXlt(days)$yday - 30) / 365)
inflow <- function(q) data.frame(time = days, flow = q * exp(rnorm(n, 0, 0.2)), ALU_ala = 0, OXY_oxy = 300, temp = season, PHS_frp = runif(n, 1, 3), ALU_alp = 0)
put <- function(d, dir, nm) { d$time <- format(d$time); write.csv(d, file.path(root, dir, paste0("inflow_", nm, ".csv")), row.names = FALSE, quote = FALSE) }
raw <- list(Puarenga = inflow(1.7), Utuhina = inflow(1.8), Hamurana = inflow(2.5), Rain = transform(inflow(3), flow = flow * rbinom(n, 1, 0.5)))
for (nm in names(raw)) { d <- raw[[nm]]
  if (nm %in% names(DOSED)) { put(d, "untreated", nm); L <- dosing[[DOSED[[nm]]]][match(d$time, dosing$Date)]; L[is.na(L)] <- 0; d <- apply_alum(d, nm, L) }
  put(d, "model/bcs", nm) }
writeLines(c("&time", "   start = '2018-07-01 00:00:00'", "   stop = '2026-06-28 00:00:00'", "/", "&outflow", "   num_outlet = 0", "/"), file.path(root, "model/glm4.nml"))
hourly <- function(dd, dt = 0, tz = "Etc/GMT-12", shift = 0) { t <- as.POSIXct(paste(dd[1], "00:00:00"), tz = tz) + 3600 * (seq_len(24 * length(dd)) - 1); h <- as.POSIXlt(t)$hour
  data.frame(Date = t, MET_radswd = pmax(0, 600 * sin(pi * ((h - shift) %% 24 - 6) / 12)), MET_radlwd = 320 + 5 * dt, MET_tmpair = 13 + dt, MET_humrel = 80, MET_wndspd = 3, MET_pprain = 1e-4, MET_prsttn = 98000) }
hist <- decode_met(encode_met(hourly(days))); hist$Rain <- 0
writeLines(c("time      ,   ShortWave,    LongWave,     AirTemp,      RelHum,   WindSpeed,        Rain,        Snow,     AirPres",
  do.call(paste, c(list(format(hist$time, "%Y-%m-%d %H:%M:%S")), lapply(hist[-1], sprintf, fmt = "%.3f"), sep = ","))), file.path(root, "model/bcs/meteo_glm.csv"))
fut <- transient_map_dates(ym); end <- max(fut); DT <- c(control = 0.3, warm = 3, nodelta = 0)
for (b in c("control", "warm")) saveRDS(encode_met(hourly(fut, DT[[b]])), file.path(root, "met", paste0(b, ".rds")))
saveRDS(list(year_map = ym, dosing = dosing, daily = lapply(DT, function(dt) data.frame(Date = fut, MET_tmpair = 13 + dt, MET_pprain = 0.0024 * (1 + dt / 10)))), file.path(root, "meta.rds"))
x <- load_inputs(root, "warm"); D0 <- build_inflows(x, "warm", "D0", end); D1 <- build_inflows(x, "warm", "D1", end); C1 <- build_inflows(x, "control", "D1", end)
F <- function(d) d[d$time >= BRANCH, ]; H <- function(d) d[d$time < BRANCH, ]; src <- transient_source_dates(seq(BRANCH, end, "day"), ym)
src2 <- pmin(src, max(days))

test("a sound bundle passes the checks", check_inputs(x))
test("the met survives packing", { h <- hourly(fut, 3); d <- decode_met(encode_met(h)); near(d$AirTemp, h$MET_tmpair, 0.006); near(d$Rain, h$MET_pprain * 24, 2e-6); near(d$AirPres, rep(980, nrow(h)), 0.06); stopifnot(format(d$time[1]) == format(h$Date[1])) })
test("a met clock 12 h out is caught", { y <- x; y$dir <- file.path(tempdir(), "clock"); dir.create(y$dir); file.copy(file.path(root, c("model", "met")), y$dir, recursive = TRUE)
  saveRDS(encode_met(hourly(fut, 0.3, shift = 12)), file.path(y$dir, "met/control.rds")); capture.output(expect_error(check_inputs(y), "failed 2 check")) })
test("a dose record that does not match the model folder is caught", { y <- x; y$dosing$puarenga_alum_l_per_day <- 1500; capture.output(expect_error(check_inputs(y), "failed")) })
test("every run has the same inflows before the branch point", for (nm in names(D0)) { stopifnot(identical(H(D0[[nm]]), H(D1[[nm]])), identical(H(D0[[nm]]), H(C1[[nm]]))) })
test("the calibrated folder's inflows are untouched up to the end of the dose record", for (nm in names(D0)) { a <- x$on[[nm]]; a <- a[a$time <= rec_end, ]; b <- D0[[nm]]; b <- b[b$time <= rec_end, ]; near(as.matrix(a[-1]), as.matrix(b[-1])) })
test("flows are the source year's, in every branch and dose (T1)", for (nm in c("Puarenga", "Hamurana")) near(F(D1[[nm]])$flow, raw[[nm]]$flow[match(src2, days)], 1e-9))
test("D0 has no alum from the branch point and D1 a constant load", for (s in names(DOSED)) { a <- F(D0[[s]]); stopifnot(all(a$ALU_ala == 0), all(a$ALU_alp == 0))
  b <- F(D1[[s]]); near(((b$ALU_ala + b$ALU_alp) * b$flow * 86400 * 26.981539 / 1e6 / (1.323 * 0.04263)), rep(c(Puarenga = 2000, Utuhina = 1000)[[s]], nrow(b)), 1e-6) })
test("business-as-usual dosing fills the months after the dose record", { b <- H(D0$Utuhina); b <- b[b$time > rec_end, ]; stopifnot(nrow(b) == 122); near((b$ALU_ala + b$ALU_alp) * b$flow * 86400 * 26.981539 / 1e6 / (1.323 * 0.04263), rep(1000, nrow(b)), 1e-6) })
test("in-stream binding conserves P", for (s in names(DOSED)) near(F(D1[[s]])$PHS_frp + F(D1[[s]])$ALU_alp, F(D0[[s]])$PHS_frp))
test("streams warm by k and lose oxygen", { near(F(D1$Puarenga)$temp - raw$Puarenga$temp[match(src2, days)], rep(0.6 * 3, length(src))); near(F(D1$Hamurana)$temp - raw$Hamurana$temp[match(src2, days)], rep(0.1 * 3, length(src))); stopifnot(all(F(D1$Puarenga)$OXY_oxy < 300)) })
test("rain on the lake follows the branch", near(F(D1$Rain)$flow, raw$Rain$flow[match(src2, days)] * 1.3, 1e-9))
test("a missing inflow year stops the run instead of being substituted", { y <- x; for (l in c("on", "off")) for (nm in names(y[[l]])) y[[l]][[nm]] <- y[[l]][[nm]][y[[l]][[nm]]$time >= "2020-07-01", ]; expect_error(build_inflows(y, "warm", "D0", end), "no inflow record") })
test("the built folder is complete: hourly met without gaps, rain not counted twice, stop date set", {
  d <- file.path(tempdir(), "run"); dir.create(d); build_run(x, "warm", "D1", d, end); m <- read_glm_met(file.path(d, "bcs/meteo_glm.csv")); stopifnot(all(diff(as.numeric(m$time)) == 3600), all(m$Rain == 0))
  near(m$AirTemp[m$time >= as.POSIXct(BRANCH, tz = "UTC")], rep(16, 24 * length(src)), 0.006); stopifnot(as.Date(max(m$time)) == end, any(grepl(format(end), readLines(file.path(d, "glm4.nml")))))
  stopifnot(nrow(read_inflow(file.path(d, "bcs/inflow_Rain.csv"))) == as.integer(end - days[1]) + 1) })
test("annual table and scenario minus control", { dd <- seq(as.Date("2026-07-01"), as.Date("2030-06-30"), "day"); mk <- function(b, t) { d <- data.frame(Date = dd, level = 28, temp_surf = 15 + t, temp_bot = 14, oxy_bot = 5 - t, tp = 20, tn = 300, drp = 2, nh4 = 5, no3 = 5, chla = 10, kd = 0.6)
    d$drho <- 0; d <- add_strat_anoxia(d); f <- file.path(tempdir(), paste0("annual_", b, ".csv")); write.csv(cbind(branch = b, alum = "D0", annual_summary(d)), f, row.names = FALSE); f }
  s <- scenario_minus_control(c(mk("control", 0), mk("warm", 1)), periods = list(p = 2027:2030, q = 2027:2031)); stopifnot(unique(s$period) == "p"); near(s$difference[s$variable == "temp_surf"], 1)
  near(s$control[s$variable == "tl_c"], 2.22 + 2.54 * log10(10)) })
unlink(root, recursive = TRUE); cat(if (.fails) paste(.fails, "failed\n") else "All passed\n"); quit(status = as.integer(.fails > 0))
