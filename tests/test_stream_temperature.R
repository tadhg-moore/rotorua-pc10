# Tests for the per-stream temperature change (R/stream_temperature.R) and its use in build_transient_inflows().
# Run from the repo root: Rscript tests/test_stream_temperature.R
if (!requireNamespace("testthat", quietly = TRUE)) {
  test_that <- function(desc, code) {
    r <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e))
    cat(if (is.null(r)) "PASS" else "FAIL", "-", desc, if (!is.null(r)) paste0(": ", r), "\n")
    if (!is.null(r)) .fails <<- .fails + 1L
  }
  expect_true <- function(x) if (!isTRUE(all(x))) stop("expected TRUE: ", deparse(substitute(x)))
} else library(testthat)
.fails <- 0L
suppressMessages({
  source("R/scenario_climate_workflow.R")
  source("R/transient_inflows.R")
  source("R/stream_temperature.R")
})

test_that("oxygen saturation matches the APHA table (10.084 mg/L at 15 C, 8.263 at 25 C)", {
  expect_true(abs(o2_sat_mgl(15) - 10.084) < 0.005)
  expect_true(abs(o2_sat_mgl(25) - 8.263) < 0.005)
})

test_that("formulas reproduce the PC10 oxygen (constant ratio) and DIC (within 0.2 %)", {
  f <- "data/raw/pc10_loads_2026/noalum_storm_central/inflow_02_Puarenga.csv"
  if (!file.exists(f)) { cat("  (PC10 file not found, skipped)\n"); return(invisible()) }
  p <- read.csv(f)
  r_o2 <- p$OXY_oxy / (o2_sat_mgl(p$TEMP) * 1000 / 31.998)
  expect_true(sd(r_o2) < 0.001)                      # same formula, a constant offset
  r_dic <- p$CAR_dic / dic_from_alkalinity(p$TEMP, p$CAR_pH)
  expect_true(all(abs(r_dic - 1) < 0.002))
})

df <- data.frame(HYD_flow = 1, HYD_temp = c(10, 15, 20), CHM_oxy = c(11, 10, 9), CAR_dic = 6, CHM_ph = 6.9)

test_that("no change when the air change is zero or k is zero", {
  expect_true(isTRUE(all.equal(adjust_stream_temperature(df, 0, 0.5), df)))
  expect_true(isTRUE(all.equal(adjust_stream_temperature(df, 2, 0), df)))
})

test_that("temperature rises by k x the air change; oxygen and DIC follow their formulas", {
  a <- adjust_stream_temperature(df, 2, 0.5)
  expect_true(all(abs(a$HYD_temp - (df$HYD_temp + 1)) < 1e-12))
  expect_true(all(abs(a$CHM_oxy / df$CHM_oxy - o2_sat_mgl(df$HYD_temp + 1) / o2_sat_mgl(df$HYD_temp)) < 1e-12))
  expect_true(all(a$CHM_oxy < df$CHM_oxy) && all(a$CAR_dic < df$CAR_dic))
  expect_true(all(a$HYD_flow == df$HYD_flow))
})

test_that("zero oxygen (WWTP) and pH 3 DIC (geothermal) are left alone", {
  g <- data.frame(HYD_temp = 25, CHM_oxy = 0, CAR_dic = 10000, CHM_ph = 3)
  a <- adjust_stream_temperature(g, 2, 0.5)
  expect_true(a$CHM_oxy == 0 && a$CAR_dic == 10000)
})

# Synthetic inflows on hydrological years HY2000 (leap, Jul 1999-Jun 2000) and HY2001, mapped to HY2032 (leap) and HY2033.
src_dates <- seq(as.Date("1999-07-01"), as.Date("2001-06-30"), by = "day")
mk <- function(t) data.frame(Date = src_dates, HYD_flow = 86400, HYD_temp = t, CHM_oxy = 10, CAR_dic = 6, CHM_ph = 6.9)
infl <- list(Puarenga = mk(15), Hamurana = mk(12), Geothermal = transform(mk(25), CHM_ph = 3))
ym <- data.frame(target_year = c(2032L, 2033L), source_year = c(2000L, 2001L), start_month = 7L)
dl <- expand.grid(year = 2031:2033, month = 1:12, variable = c("MET_tmpair", "MET_pprain"), stringsAsFactors = FALSE)
dl$delta <- ifelse(dl$variable == "MET_tmpair", 2, 1.1)
k <- c(Puarenga = 0.6, Hamurana = 0.1)

test_that("build_transient_inflows: per-stream warming, flows kept with scale_flow = FALSE", {
  out <- build_transient_inflows(infl, ym, dl, "2031-07-01", "2033-06-30", alum_names = character(0),
                                 stream_k = k, scale_flow = FALSE)
  expect_true(all(abs(out$Puarenga$HYD_temp - 16.2) < 1e-9))
  expect_true(all(abs(out$Hamurana$HYD_temp - 12.2) < 1e-9))
  expect_true(all(out$Geothermal$HYD_temp == 25))
  expect_true(all(out$Puarenga$HYD_flow == 86400))
  expect_true(all(out$Puarenga$CHM_oxy < 10) && all(out$Hamurana$CHM_oxy > out$Puarenga$CHM_oxy))
})

test_that("build_transient_inflows: default (pilot) behaviour unchanged", {
  out <- build_transient_inflows(infl, ym, dl, "2031-07-01", "2033-06-30", alum_names = character(0))
  expect_true(all(abs(out$Puarenga$HYD_temp - 16) < 1e-9))
  expect_true(all(abs(out$Puarenga$HYD_flow - 86400 * 1.1) < 1e-6))
  expect_true(all(out$Puarenga$CHM_oxy == 10))
})

test_that("build_transient_inflows: a stream missing from stream_k is an error", {
  r <- tryCatch(build_transient_inflows(infl, ym, dl, "2031-07-01", "2033-06-30", alum_names = character(0),
                                        stream_k = c(Puarenga = 0.6)), error = function(e) "err")
  expect_true(identical(r, "err"))
})

if (.fails > 0) quit(status = 1)
