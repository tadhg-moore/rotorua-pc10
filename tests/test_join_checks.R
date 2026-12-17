# Synthetic tests for R/join_checks.R (checks at the join, 1-3).
# Run from the repo root: Rscript tests/test_join_checks.R
# testthat is not installed here: minimal base-R shims with the same names.
if (!requireNamespace("testthat", quietly = TRUE)) {
  test_that <- function(desc, code) {
    r <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e))
    cat(if (is.null(r)) "PASS" else "FAIL", "-", desc, if (!is.null(r)) paste0(": ", r), "\n")
    if (!is.null(r)) .fails <<- .fails + 1L
  }
  expect_true <- function(x) if (!isTRUE(all(x))) stop("expected TRUE: ", deparse(substitute(x)))
  expect_false <- function(x) if (!isTRUE(all(!x))) stop("expected FALSE: ", deparse(substitute(x)))
  expect_named <- function(x, nm) if (!identical(names(x), nm)) stop("names differ")
} else library(testthat)
.fails <- 0L
source("R/scenario_climate_workflow.R")  # map_year_label()
source("R/join_checks.R")

set.seed(1)
hy_days <- function(y1, y2) seq(as.Date(sprintf("%d-07-01", y1 - 1)),
                               as.Date(sprintf("%d-06-30", y2)), by = "day")
# Seasonal cycle + year-to-year anomaly + daily noise
synth <- function(dates, base, amp, iav, noise, anom = NULL) {
  hy <- map_year_label(dates, 7L)
  if (is.null(anom)) anom <- setNames(rnorm(length(unique(hy)), 0, iav), unique(hy))
  doy <- as.integer(format(dates, "%j"))
  base + amp * cos(2 * pi * (doy - 30) / 365) + anom[as.character(hy)] +
    rnorm(length(dates), 0, noise)
}
lake <- function(dates, anom = list()) {
  data.frame(Date = dates,
             temp_surf = synth(dates, 15, 4, 0.4, 0.3, anom$temp_surf),
             o2_bottom = synth(dates, 6, 3, 0.8, 0.5, anom$o2_bottom),
             tp = synth(dates, 0.04, 0.01, 0.006, 0.003, anom$tp),
             tli4 = synth(dates, 4.1, 0.2, 0.15, 0.05, anom$tli4),
             lake_level = synth(dates, 280, 0.1, 0.08, 0.02, anom$lake_level),
             tn = synth(dates, 0.35, 0.05, 0.04, 0.02, anom$tn))
}

test_that("check 1: pass when control matches real level, fail with offset", {
  base_d <- hy_days(1980, 2026)
  mk <- function(d, off = 0) data.frame(
    Date = d, MET_tmpair = synth(d, 13 + off, 4, 0.4, 2),
    MET_pprain = pmax(0, synth(d, 0.0040, 0.0005, 0.0006, 0.004)),
    MET_wndspd = synth(d, 4, 0.3, 0.15, 1.5), MET_radswd = synth(d, 180, 90, 5, 40))
  baseline <- mk(base_d)
  scen_d <- hy_days(2006, 2084)
  grid <- data.frame(gcm = c("ensemble-median", "x"), scenario = c("control2026", "ssp245"))
  ok <- check_join_forcing(list(mk(scen_d), mk(scen_d)), grid, baseline, 1980:2026)
  expect_true(all(ok$pass))
  expect_named(ok[1:5], c("check", "variable", "statistic", "threshold", "pass"))
  bad <- check_join_forcing(list(mk(scen_d, off = 1.5), mk(scen_d)), grid, baseline, 1980:2026)
  expect_false(bad$pass[bad$variable == "air_temp_C"])
  expect_true(all(bad$pass[bad$variable != "air_temp_C"]))
})

test_that("check 1: trend method passes a warming record that the window fails", {
  base_d <- hy_days(1980, 2026)
  hy <- map_year_label(base_d, 7L)
  warm <- 0.05   # C per year, stronger than the real 0.023 to make the window fail
  mk <- function(d, tmp) data.frame(
    Date = d, MET_tmpair = tmp,
    MET_pprain = pmax(0, synth(d, 0.0040, 0.0005, 0.0006, 0.004)),
    MET_wndspd = synth(d, 4, 0.3, 0.15, 1.5), MET_radswd = synth(d, 180, 90, 5, 40))
  baseline <- mk(base_d, synth(base_d, 13, 4, 0.1, 1) + warm * (hy - 2003))
  scen_d <- hy_days(2006, 2084)
  # control at the 2027 level of that trend, no trend of its own
  ctl <- mk(scen_d, synth(scen_d, 13 + warm * (2027 - 2003), 4, 0.1, 1))
  grid <- data.frame(gcm = "ensemble-median", scenario = "control2026")
  tr <- check_join_forcing(list(ctl), grid, baseline, 1980:2026, method = "trend")
  wi <- check_join_forcing(list(ctl), grid, baseline, 1980:2026, method = "window")
  expect_true(all(tr$pass))
  expect_false(wi$pass[wi$variable == "air_temp_C"])
})

test_that("check 1, option 3: control vs real HY1997-2026, and both rows together", {
  base_d <- hy_days(1980, 2026)
  hy <- map_year_label(base_d, 7L)
  warm <- 0.03
  mk <- function(d, tmp) data.frame(
    Date = d, MET_tmpair = tmp,
    MET_pprain = pmax(0, synth(d, 0.0040, 0.0005, 0.0006, 0.004)),
    MET_wndspd = synth(d, 4, 0.3, 0.15, 1.5), MET_radswd = synth(d, 180, 90, 5, 40))
  baseline <- mk(base_d, synth(base_d, 13, 4, 0.2, 1) + warm * (hy - 2003))
  scen_d <- hy_days(2006, 2084)
  # Like the real branches: shuffled pool years (each used ~1.7 times) plus a
  # held temperature delta that lifts the pool (centred 2003) to year y.
  set.seed(7)
  src_year <- sample(rep(1980:2026, 2))[seq_along(2006:2084)]
  lab <- map_year_label(scen_d, 7L)
  sy <- as.integer(format(scen_d, "%Y")) + src_year[lab - 2005L] - lab
  md <- format(scen_d, "-%m-%d")
  leap <- (sy %% 4 == 0 & sy %% 100 != 0) | sy %% 400 == 0
  md[md == "-02-29" & !leap] <- "-02-28"
  shuffled <- baseline[match(as.Date(paste0(sy, md)), baseline$Date), ]
  shuffled$Date <- scen_d
  lvl <- function(y, off = 0) {
    x <- shuffled
    x$MET_tmpair <- x$MET_tmpair + warm * (y - 2003) + off
    x
  }
  grid <- data.frame(gcm = "ensemble-median", scenario = c("control", "control2026"))
  ok <- join_check_forcing_all(list(lvl(2011.5), lvl(2027)), grid, baseline, 1980:2026)
  expect_true(nrow(ok) == 8L && all(ok$pass))
  expect_true(setequal(ok$branch, c("control", "control2026")))
  bad <- join_check_forcing_all(list(lvl(2011.5, off = 0.6), lvl(2027)), grid, baseline, 1980:2026)
  expect_false(bad$pass[bad$branch == "control" & bad$variable == "air_temp_C"])
  expect_true(all(bad$pass[bad$branch == "control2026"]))
})

test_that("check 2: pass with small restart noise, fail with a drift", {
  hist <- lake(hy_days(1990, 2026))
  d27 <- hy_days(2027, 2027)
  cont <- lake(d27)
  rest <- cont
  for (v in c("temp_surf", "o2_bottom", "tp", "tli4"))
    rest[[v]] <- rest[[v]] + rnorm(nrow(rest), 0, 0.01 * sd(cont[[v]]))
  ok <- check_join_restart(cont, rest, hist)
  expect_true(all(ok$pass))
  bad_rest <- rest
  bad_rest$o2_bottom <- bad_rest$o2_bottom + 1.5 * exp(-seq_len(nrow(rest)) / 120)
  bad <- check_join_restart(cont, bad_rest, hist)
  expect_false(bad$pass[bad$variable == "o2_bottom"])
  expect_true(all(bad$pass[bad$variable != "o2_bottom"]))
})

test_that("check 3: pass without step, fail with an injected step", {
  hist <- lake(hy_days(2000, 2026))
  scen <- lake(hy_days(2027, 2040))
  vars <- c("temp_surf", "lake_level", "tp", "tn")
  ok <- check_join_step(hist, scen, vars); print(ok[1:6])
  expect_true(all(ok$pass))
  stepped <- scen
  stepped$tp <- stepped$tp + 0.02   # ~3 SD of year-to-year variation
  bad <- check_join_step(hist, stepped, vars)
  expect_false(bad$pass[bad$variable == "tp"])
  expect_true(all(bad$pass[bad$variable != "tp"]))
  # Catchment use: loads as annual totals
  cat_h <- data.frame(Date = hist$Date, flow = hist$tn * 100, tp_load = hist$tp * 10)
  cat_s <- data.frame(Date = scen$Date, flow = scen$tn * 100, tp_load = scen$tp * 10)
  cc <- check_join_step(cat_h, cat_s, c("flow", "tp_load"), sum_vars = "tp_load")
  expect_true(all(cc$pass))
})

if (.fails > 0L) quit(status = 1L)
