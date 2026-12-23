# Why does model TN rise with alum ON (Dec 23 finding on 2k member 243: HY2012-17 TN about 470 with alum on vs 380 off; observed TN fell
# from ~450 to ~320)? Whole-lake N pools and process rates, alum on minus alum off, from existing runs (no model runs).
#   Rscript calibration/rebuild_m29/72_alum_n_budget.R [off=s2k_log243_to2026] [on=s3k_log243]   -> alum_n_budget.csv
# Pools: lake mass (t N) = sum(conc x V), mean over HY2012-17 (every 3rd day). Rates (t N/yr): AED volumetric rates (mmol/m3/d) x V, summed.
# Names checked against output.nc (aed_nitrogen / aed_organic_matter / aed_phytoplankton diagnostics); units per AED diag defaults (mmol/m3/d).
.libPaths(c(.libPaths(), "C:/Users/tadhg/AppData/Local/R/win-library/4.6"))
RB <- "calibration/rebuild_m29"; a <- commandArgs(TRUE)
tags <- c(off = if (length(a) >= 1) a[1] else "s2k_log243_to2026", on = if (length(a) >= 2) a[2] else "s3k_log243")
HY <- 2012:2017; N <- 14.007e-9   # mmol -> t
pools <- c("NIT_amm", "NIT_nit", "OGM_don", "OGM_donr", "OGM_pon", "PHY_cyano_IN", "PHY_green_IN", "PHY_diatom_IN")
rates <- c("PHY_upt_nh4", "PHY_upt_no3", "PHY_upt_n2", "NIT_nitrif", "NIT_denit", "NIT_anammox", "NIT_dnra", "OGM_don_min", "OGM_donr_min", "OGM_pon_hyd", "OGM_pon_set")
one <- function(tag) {
  nc <- ncdf4::nc_open(file.path(RB, "runs", tag, "LID11133_rotorua/glm_aed/output/output.nc")); on.exit(ncdf4::nc_close(nc))
  tm <- ncdf4::ncvar_get(nc, "time"); tu <- ncdf4::ncatt_get(nc, "time", "units")$value
  d <- as.Date(as.POSIXct(sub("hours since ", "", tu), tz = "UTC") + tm * 3600); hy <- as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7)
  k <- which(hy %in% HY); k <- k[!duplicated(d[k])]; k <- k[seq(1, length(k), 3)]
  rd <- function(v, j) { x <- ncdf4::ncvar_get(nc, v, start = c(1, 1, 1, j), count = c(1, 1, -1, 1)); x[!is.finite(x) | abs(x) > 1e30] <- NA; x }
  has <- names(nc$var)
  out <- sapply(c(pools, rates), function(v) if (!v %in% has) NA_real_ else mean(sapply(k, function(j) sum(rd(v, j) * rd("V", j), na.rm = TRUE))) * N)
  out[rates] <- out[rates] * 365   # per day -> per year
  out
}
R <- sapply(tags, one)
D <- data.frame(item = rownames(R), kind = ifelse(rownames(R) %in% pools, "pool (t N)", "rate (t N/yr)"), off = R[, "off"], on = R[, "on"])
D$on_minus_off <- D$on - D$off; D[, 3:5] <- signif(D[, 3:5], 3)
D <- rbind(D, data.frame(item = "TN pools total", kind = "pool (t N)", off = sum(D$off[D$kind == "pool (t N)"]), on = sum(D$on[D$kind == "pool (t N)"]),
                         on_minus_off = sum(D$on_minus_off[D$kind == "pool (t N)"])))
write.csv(D, file.path(RB, "alum_n_budget.csv"), row.names = FALSE); print(D, row.names = FALSE)
