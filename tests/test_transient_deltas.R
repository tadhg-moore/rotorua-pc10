# Synthetic tests for transient_deltas_from_point() with the aligned reference (pool years 1980-2025, decision Dec 17 2026).
# Run from the repo root: Rscript tests/test_transient_deltas.R
if (!requireNamespace("testthat", quietly = TRUE)) {
  test_that <- function(desc, code) {
    r <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e))
    cat(if (is.null(r)) "PASS" else "FAIL", "-", desc, if (!is.null(r)) paste0(": ", r), "\n")
    if (!is.null(r)) .fails <<- .fails + 1L
  }
  expect_true <- function(x) if (!isTRUE(all(x))) stop("expected TRUE: ", deparse(substitute(x)))
} else library(testthat)
.fails <- 0L
suppressMessages(source("R/scenario_climate_workflow.R"))

# Monthly-constant series with a linear trend: historical to 2014, two SSPs that diverge after 2014.
days <- seq(as.Date("1950-01-01"), as.Date("2100-12-31"), by = "day")
yr <- as.integer(format(days, "%Y")) + (as.integer(format(days, "%j")) - 0.5) / 366
mk <- function(exp, slope_after) {
  t <- 15 + 0.02 * (pmin(yr, 2015) - 2000) + slope_after * pmax(yr - 2015, 0)
  data.frame(Date = days, experiment = exp, MET_tmpair = t, MET_radswd = 200, MET_pprain = 3 * (1 + 0.004 * (yr - 2000)),
             MET_wndspd = 4, MET_humrel = 80)
}
pt <- rbind(mk("historical", 0.02)[yr < 2015, ], mk("ssp245", 0.02)[yr >= 2015, ], mk("ssp370", 0.05)[yr >= 2015, ])
d <- transient_deltas_from_point(pt, "SYN", c("ssp245", "ssp370"), ref_years = 1980:2025, target_years = 2000:2090, window_length = 30)
tas <- d[d$variable == "MET_tmpair" & d$month == 1, ]

test_that("delta is zero where the 30-year window has the reference centre (2002: window 1988-2017, ref 1980-2025)", {
  expect_true(abs(tas$delta[tas$scenario == "ssp245" & tas$year == 2002]) < 0.002)
})
test_that("each SSP takes its own 2015-2025 years in the reference (ssp370 ref warmer than ssp245)", {
  r <- tapply(tas$hist_value, tas$scenario, unique)
  expect_true(r[["ssp370"]] - r[["ssp245"]] > 0.005)
  # expected (January, mid-month ~16/366 into the year): 11 years with 0.03 C/yr extra slope, averaged over the 46 reference years
  expect_true(abs((r[["ssp370"]] - r[["ssp245"]]) - 0.03 * sum((2015:2025 - 2015) + 16 / 366) / 46) < 0.001)
})
test_that("additive delta follows the trend: ssp245 delta at 2052 = 0.02 x 50 = 1.0 C", {
  expect_true(abs(tas$delta[tas$scenario == "ssp245" & tas$year == 2052] - 1.0) < 0.01)
})
test_that("ratio variables: constant series gives 1, trending rain gives the expected ratio", {
  w <- d[d$variable == "MET_wndspd", ]; expect_true(all(abs(w$delta - 1) < 1e-9))
  p <- d[d$variable == "MET_pprain" & d$scenario == "ssp245" & d$year == 2052 & d$month == 1, ]
  expect_true(abs(p$delta - (1 + 0.004 * 52.5) / (1 + 0.004 * 2.5)) < 0.002)
})
test_that("only full windows are kept: last year 2085 (window 2071-2100)", {
  expect_true(max(d$year) == 2085 && all(d$n_years == 30))
})
test_that("a reference inside the historical experiment ignores the SSP (old 1985-2014 behaviour)", {
  d0 <- transient_deltas_from_point(pt, "SYN", c("ssp245", "ssp370"), ref_years = 1985:2014, target_years = 2030, window_length = 30)
  h <- tapply(d0$hist_value[d0$variable == "MET_tmpair"], d0$scenario[d0$variable == "MET_tmpair"], mean)
  expect_true(abs(h[["ssp245"]] - h[["ssp370"]]) < 1e-9)
})
cat(if (.fails == 0) "All tests passed\n" else sprintf("%d test(s) failed\n", .fails))
if (.fails > 0) quit(status = 1)
