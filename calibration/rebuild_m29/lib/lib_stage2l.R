# Stage 2l objective (Dec 23; user: "stop 3b and go to 2l"): stage 2k (lib_stage2k.R stage2k_eval) plus one clarity term.
#   kd_chl_slope  how strongly light attenuation follows chlorophyll-a: slope of Kd on chl-a over the Secchi sampling dates of the
#                 calibration years (HY1997-2006), model (Kd = 0-6 m extc, chl-a = 0-6 m PHY_tchla, both on those dates) against observed
#                 (Kd = 1.94 / Secchi, chl-a = INT sample, same dates where both were measured). z = log(sim / obs) / log(1.3).
# Why (69_light_chl_check.R, 70_kephy_test.R): observed dKd/dchl is 0.010-0.015 m-1 per mg/m3 (pre-alum 1.94/Secchi 0.0104, CTD PAR 0.0147),
#   2k member 243 gives 0.003 with KePHY at or near its lower bound. secchi_mean and secchi_seas did not hold KePHY up: shading costs
#   chlorophyll and nutrient terms, so the optimiser drove KePHY down. This term scores the response directly (it is independent of Xcc,
#   which can otherwise undo a KePHY bound). Tolerance 1.3 (30 %): CI of the pre-alum slope 0.0079-0.0128.
# The observed slope uses chl-a measured with error, which biases it low (regression dilution); the model slope uses model chl-a without
#   that error, so matching them is conservative (the model's true response is held to at least the observed one).
# Sourced after lib_stage2k.R (needs lib_staged2e.R glm_kd06, lib_stage2f_zoff.R glm_var06, S2E_SECCHI).
S2L_OBS <- local({
  o <- readRDS("calibration/rebuild_m29/obs/obs_inputs.rds")$chem; o <- o[o$layer == "INT" & o$site == "Site 2" & o$variable %in% c("secchi", "chla"), ]
  o <- stats::aggregate(value ~ date + variable, o, mean); w <- reshape(o, idvar = "date", timevar = "variable", direction = "wide")
  names(w) <- sub("value\\.", "", names(w)); w <- w[is.finite(w$secchi) & is.finite(w$chla) & w$secchi > 0, ]
  m <- as.integer(format(w$date, "%m")); w$hy <- as.integer(format(w$date, "%Y")) + (m >= 7); w$kd <- S2E_KD_SECCHI / w$secchi; w })
S2L_HY <- 1997:2006
S2L_SLOPE_OBS <- with(S2L_OBS[S2L_OBS$hy %in% S2L_HY, ], unname(coef(lm(kd ~ chla))[2]))
S2L_TOL <- 1.3
s2l_kd_chl <- function(nc_file) {
  d <- S2L_OBS$date[S2L_OBS$hy %in% S2L_HY]
  x <- data.frame(kd = glm_kd06(nc_file, d), chl = glm_var06(nc_file, d, "PHY_tchla")); x <- x[is.finite(x$kd) & is.finite(x$chl), ]
  if (nrow(x) < 30 || sd(x$chl) <= 0) return(c(kd_chl_slope = NA_real_, slope = NA_real_))
  s <- unname(coef(lm(kd ~ chl, x))[2])
  c(kd_chl_slope = if (s > 0) log(s / S2L_SLOPE_OBS) / log(S2L_TOL) else -10, slope = s) }
stage2l_eval <- function(nc_file, param = NULL) {
  e <- stage2k_eval(nc_file, param)
  z <- tryCatch(s2l_kd_chl(nc_file), error = function(err) c(kd_chl_slope = NA_real_, slope = NA_real_))
  e$terms <- c(e$terms, cap(z["kd_chl_slope"])); e$kd_chl_slope <- z[["slope"]]; e }
S2L_TERMS <- c(S2K_TERMS, "kd_chl_slope")
