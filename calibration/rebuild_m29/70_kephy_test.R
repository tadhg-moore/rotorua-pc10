# Forward test of the proposed stage 4 KePHY start values on 2k member 243 (Dec 23; user: "Run the test", after 69_light_chl_check.R).
# Runs (built by copying runs/s2k_log243 and runs/s3k_log243 without output, then KePHY cyano 0.0045, green 0.0020, diatom 0.0025; nothing else):
#   s2k_t243ke  alum off, to 2022-06 (as s2k_log243)      s3k_t243ke  alum on, to 2026-06 (as s3k_log243)
#   bash calibration/rebuild_m29/05_run.sh s2k_t243ke s3k_t243ke
#   KEEP_NC=1 S2SET=s2k Rscript calibration/rebuild_m29/42_s2f_results.R score s2k_t243ke s3k_t243ke     (2k objective -> s2k_results_terms.csv)
#   EVAL_OUT=calibration/rebuild_m29/forward_tests_eval_kephy.csv Rscript calibration/rebuild_m29/55_forward_tests_eval.R s2k_log243:s3k_log243 s2k_t243ke:s3k_t243ke
#   Rscript calibration/rebuild_m29/70_kephy_test.R        -> kephy_test_light.csv (clarity vs chl-a, alum off, HY1997-2006, 0-6 m daily)
.libPaths(c("C:/Users/tadhg/AppData/Local/R/win-library/4.6", .libPaths()))
RB <- "calibration/rebuild_m29"
Sys.setenv(ST_STAGE = "2", ALL_START = "1990-01-01", ALL_STOP = "2026-06-29"); env <- new.env()
for (f in c("lib_staged", "lib_staged2", "lib_staged2b", "lib_staged2d", "lib_staged2f", "lib_staged2e", "lib_stage2f_zoff")) sys.source(file.path(RB, "lib", paste0(f, ".R")), envir = env)
hyf <- function(d) as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7)
dd <- seq(as.Date("1996-07-01"), as.Date("2006-06-30"), by = "day")
one <- function(tag) {
  f <- file.path(RB, "runs", tag, "LID11133_rotorua/glm_aed/output/output.nc")
  d <- data.frame(date = dd, kd = env$glm_var06(f, dd, "extc"), chla = env$glm_var06(f, dd, "PHY_tchla"))
  d <- d[is.finite(d$kd) & is.finite(d$chla), ]; m <- lm(kd ~ chla, d); mo <- tapply(d$kd, format(d$date, "%m"), mean)
  data.frame(run = tag, n = nrow(d), kd_mean = mean(d$kd), kd_month_min = min(mo), kd_month_max = max(mo), chl_mean = mean(d$chla),
             secchi_mean = mean(1.94 / d$kd), slope = coef(m)[[2]], r2 = summary(m)$r.squared,
             secchi_JFMA = mean(1.94 / d$kd[format(d$date, "%m") %in% c("01", "02", "03", "04")]),
             secchi_JASO = mean(1.94 / d$kd[format(d$date, "%m") %in% c("07", "08", "09", "10")]))
}
R <- do.call(rbind, lapply(c("s2k_log243_to2026", "s2k_t243ke"), one))
# Observed, same years (Site 2 INT, 1.94 / Secchi): kd 0.80, monthly 0.66-0.92, slope 0.010 (chl only), chl 19.3 (69_light_chl_check.R)
R[, -1] <- signif(R[, -1], 3); write.csv(R, file.path(RB, "kephy_test_light.csv"), row.names = FALSE); print(R, row.names = FALSE)
