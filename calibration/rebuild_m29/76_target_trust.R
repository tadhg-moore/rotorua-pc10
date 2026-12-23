# 76_target_trust.R (Dec 23): how far each calibration target can be trusted, from the chosen member's fit.
#
# For each target (grouped into the quantities managers ask about), it collects:
#   z_cal  : the calibration-period term (z = misfit in units of the term's tolerance; |z| <= 1 = within tolerance)
#   z_val  : the matching validation term (held-out years: pre-alum HY 1991-96 or buoy HY 2019-22; HY 2023-26 rows are separate), if any
#   z_alum : the alum-era (2006-22 dosed) term, if any
#   sd_ens : spread of z_cal over the 10 best logged members (how firmly the fit is pinned; large = fragile)
# and grades it:
#   High   : |z_cal| <= 1, |z_val| <= 1.5 (or none), sd_ens < 1, and no known structural issue
#   Medium : |z_cal| <= 2 and |z_val| <= 2.5, or High with a structural caveat
#   Low    : |z_cal| or |z_val| above that, or a known compensating error
#   None   : |z| >= 4 in any period, or the model cannot reach it with any tested setting
# The structural notes (column `issue`) come from the diagnosis in NOTE.md and calibration-rebuild-history.qmd; an issue caps the grade
# at Medium (or Low where flagged `cap = "Low"`).
#
# Usage (from repo root):
#   TRUST_DIR=calib_s4l_pest TRUST_TERMS=pest_s4l/obs_terms.csv [TRUST_ROW=best|<row>] Rscript calibration/rebuild_m29/76_target_trust.R
#   -> calibration/rebuild_m29/target_trust_<TRUST_TAG>.csv  (TRUST_TAG default from TRUST_DIR)

OUT <- "calibration/rebuild_m29"
dir <- file.path(OUT, Sys.getenv("TRUST_DIR", "calib_s4l_pest"), "pest/glm_aed")
W <- read.csv(file.path(OUT, Sys.getenv("TRUST_TERMS", "pest_s4l/obs_terms.csv")))
row <- Sys.getenv("TRUST_ROW", "best"); tag <- Sys.getenv("TRUST_TAG", sub("^calib_|_pest$", "", basename(dirname(dirname(dir)))))

X <- do.call(rbind, lapply(list.files(file.path(dir, "runlog"), full.names = TRUE), read.csv, check.names = FALSE))
miss <- setdiff(W$obsnme, names(X)); if (length(miss)) { cat("terms not in the run log (set NA):", miss, "\n"); X[miss] <- NA_real_ }
Z <- as.matrix(X[, W$obsnme]); Z[!is.finite(Z) & !is.na(Z)] <- 10; cal <- W$weight > 0
Zc <- Z[, cal]; Zc[is.na(Zc)] <- 0
X$phi <- drop(Zc^2 %*% W$weight[cal]^2); X <- X[X$fit < 900, ]; X <- X[order(X$phi), ]; rownames(X) <- NULL
m <- if (row == "best") X[1, ] else X[as.integer(row), ]
top <- head(X, 10)
# Dec 24: TRUST_ENSEMBLE = csv of the chosen members' terms (78_ensemble_select.R -> ensemble_members.csv): grade the ensemble median z,
#   spread = sd over those members (instead of one member and the 10 lowest logged fits)
ens <- Sys.getenv("TRUST_ENSEMBLE", "")
if (nzchar(ens)) { top <- read.csv(ens, check.names = FALSE); m <- as.data.frame(lapply(top[intersect(W$obsnme, names(top))], median, na.rm = TRUE))
  m$phi <- median(top$fit); cat("ensemble of", nrow(top), "members from", ens, "\n") }
cat(sprintf("%s: member (or ensemble median) phi %.1f; %d logged runs\n", tag, m$phi, nrow(X)))

# ---- targets: term names per period, the question it answers, and known structural issues ----
T <- read.csv(text = '
target,quantity,cal,val,alum,issue,cap
Annual TP,Total phosphorus,ann_tp,val_ann_tp,a3_seas_tp,,
Annual TP HY2023-26 (held out),Total phosphorus,,v3_ann_tp,,model keeps stripping P after the dosing pause (slow floc reservoir),Low
Seasonal TP,Total phosphorus,seas_tp,,a3_seas_tp,,
TP response to alum (dosed/undosed ratio),Alum effect,tp_alum_ratio,,tp_int_alum,alum parameters weakly identified (posterior barely narrower than prior),Medium
TP rise during the 2018-20 dosing pause,Alum effect,tp_pause_response,,,model TP does not rise when Puarenga dosing pauses under any tested alum setting,None
Annual TN HY2023-26 (held out),Total nitrogen,,v3_tn_int_recent,,,
Annual TN,Total nitrogen,ann_tn,val_ann_tn,tn_int_alum,TN under alum too high: alum-on run holds 53 t more N (NH4) via lower uptake by greens,Low
N form under alum (DIN:TN HY2008-22),Total nitrogen,,,din_tn,unweighted diagnostic; dosed-era DIN about 3 times observed (187 vs 63 mg/m3) while TN is close: organic N too low,Low
Annual DRP,Dissolved reactive P,ann_drp,val_ann_drp,a3_ann_drp,,
Annual DRP HY2023-26 (held out),Dissolved reactive P,,v3_ann_drp,,,
Seasonal DRP,Dissolved reactive P,seas_drp,,a3_seas_drp,,
Autumn DRP,Dissolved reactive P,aut_drp,,,,
Annual NH4,Ammonium,ann_nh4,val_ann_nh4,,,
Seasonal NH4,Ammonium,seas_nh4,,,,
Annual NO3,Nitrate,ann_nnn,val_ann_nnn,,DIN in excess (model 65 vs obs 95 mg/m3 in the shares test); N cycle compensates,Medium
Seasonal NO3,Nitrate,seas_nnn,,,,
Annual chl-a,Chlorophyll-a,ann_chla,val_ann_chla,,,
Annual chl-a HY2023-26 (held out),Chlorophyll-a,,v3_ann_chla,,,
Seasonal chl-a,Chlorophyll-a,seas_chla,,a3_seas_chla,,
Seasonal chl-a amplitude,Chlorophyll-a,seas_chla_amp,,,,
Summer-autumn chl-a,Chlorophyll-a,chl_jfma,,,,
Winter chl-a,Chlorophyll-a,chl_jja,,,,
Low chl-a (10th percentile),Chlorophyll-a,chl_p10,,a3_chl_p10,,
Dosed-era chl-a level (HY2012-20),Alum effect,chl_int_alum,,,the drop from pre-alum is too small because pre-alum chl-a is too low (see Annual chl-a),
Secchi mean,Water clarity,secchi_mean,,a3_secchi,,
Secchi seasonality,Water clarity,secchi_seas,,,,
Secchi per unit chl-a,Water clarity,kd_chl_slope,,,,
Cyanobacteria share by season,Phytoplankton groups,phy_DJF_cyano;phy_MAM_cyano;phy_JJA_cyano;phy_SON_cyano,,,cyanobacteria near zero (summer share 0.01 vs 0.23); bloom risk cannot be read from the model,None
Green share by season,Phytoplankton groups,phy_DJF_green;phy_MAM_green;phy_JJA_green;phy_SON_green,,,,
Diatom share by season,Phytoplankton groups,phy_DJF_diatom;phy_MAM_diatom;phy_JJA_diatom;phy_SON_diatom,,,,
Minimum bottom DO (CTD),Oxygen,ctd_do_min;wq_do_bot_min,val_wq_do_bot_min,,,
DO bias (CTD),Oxygen,ctd_do_bias,,,,
Summer anoxia fraction,Oxygen,wq_anox_frac_summer,val_wq_anox_frac_summer,,,
DO decline rate in stratification,Oxygen,wq_do_decline_rate,val_wq_do_decline_rate,,,
Areal hypolimnetic O2 demand,Oxygen,wq_ahod,val_wq_ahod,,model SOD 3-9x the 2026 chamber estimates; fit relies on sediment demand above measured,Medium
Surface DO,Oxygen,surf_do_bias;surf_do_win,,,,
Bottom NH4 peak,Internal load,pre_bot_nh4_max;wq_bot_nh4_max,val_wq_bot_nh4_max,,,
Excess NH4 in stratification,Internal load,pre_exc_nh4_jf;wq_excess_nh4_jf,val_wq_excess_nh4_jf,,,
Hypolimnetic NH4 release rate,Internal load,wq_hyp_flux_nh4,val_wq_hyp_flux_nh4,,validation term rests on 2 obs pairs (HY2019-22) and floors at z -7.5 when the model gain is zero,Medium
Bottom DRP peak,Internal load,pre_bot_drp_max,,bot_drp_max,,
Excess DRP in stratification,Internal load,pre_exc_drp_jf,,excess_drp_jf,,
Hypolimnetic DRP release rate,Internal load,,,hyp_flux_drp,,
TN:TP and DRP:TP under alum,Alum effect,,,tn_tp_alum;drp_tp_alum,,
Bottom silica,Nutrients (other),si_bot,,,,
N fixation guard,Phytoplankton groups,nfix_guard,,,,
')
T[is.na(T)] <- ""
pick <- function(r, s) { if (!nzchar(s)) return(NA_real_); k <- strsplit(s, ";")[[1]]; k <- k[k %in% names(r)]; if (!length(k)) return(NA_real_)
  v <- unlist(r[k]); v[which.max(abs(v))] }     # worst of the listed terms
sdens <- function(s) { if (!nzchar(s)) return(NA_real_); k <- strsplit(s, ";")[[1]]; k <- k[k %in% names(top)]; if (!length(k)) return(NA_real_)
  max(apply(as.matrix(top[, k, drop = FALSE]), 2, sd, na.rm = TRUE)) }
R <- data.frame(target = T$target, quantity = T$quantity,
  z_cal = sapply(T$cal, pick, r = m), z_val = sapply(T$val, pick, r = m), z_alum = sapply(T$alum, pick, r = m),
  sd_ens = sapply(T$cal, sdens), issue = T$issue, cap = T$cap, stringsAsFactors = FALSE)
lv <- c("None", "Low", "Medium", "High")
grade <- function(i) {
  zc <- abs(R$z_cal[i]); zv <- abs(R$z_val[i]); za <- abs(R$z_alum[i]); s <- R$sd_ens[i]
  zs <- c(zc, zv, za); zs <- zs[is.finite(zs)]; if (!length(zs)) return("not scored")
  g <- if (max(zs) >= 4) "None"
       else if ((is.na(zc) || zc <= 1) && (is.na(zv) || zv <= 1.5) && (is.na(za) || za <= 1.5) && (is.na(s) || s < 1)) "High"
       else if ((is.na(zc) || zc <= 2) && (is.na(zv) || zv <= 2.5) && (is.na(za) || za <= 2.5)) "Medium" else "Low"
  if (nzchar(R$issue[i])) g <- lv[min(match(g, lv), match(if (nzchar(R$cap[i])) R$cap[i] else "Medium", lv))]
  g }
R$trust <- vapply(seq_len(nrow(R)), grade, "")
R$cap <- NULL
f <- file.path(OUT, paste0("target_trust_", tag, ".csv")); write.csv(R, f, row.names = FALSE)
print(within(R, { issue <- substr(issue, 1, 40); z_cal <- round(z_cal, 2); z_val <- round(z_val, 2); z_alum <- round(z_alum, 2); sd_ens <- round(sd_ens, 2) }), right = FALSE)
cat("->", f, "\n"); print(table(factor(R$trust, c(lv, "not scored"))))
