# Figures for the status summary at the top of website/calibration-rebuild-history.qmd (Dec 22; for a colleague and the GLM-AED developers).
# Reads two existing forward runs (no model runs):
#   Dec 23 pm: page drawn with STATUS_OFF=s2l_log224_to2026 STATUS_ON=s3l_log224 STATUS_LAB="2l member 224" (stage 3b base).
#   off = s2k_log243_to2026  2k member 243 (stage 3b base, Dec 23), alum OFF, 1988-07 to 2026-06 (as the stage 2 run s2k_log243, which
#                            stops 2022-06; built by 61_alum_off_to2026.R)
#   on  = s3k_log243      same biology, alum ON with the alum values carried in the stage 2 table (earlier calibration: w_ala 0.30, K_P 1.45;
#                         not refitted), 1988-07 to 2026-06. No 243 forward run with the stage 3b start alum values exists yet.
#   Earlier version (Dec 22): 2j member 232, runs s2j_log232 / s3j_s3b_start. Override: STATUS_OFF=<run> STATUS_ON=<run> STATUS_LAB="<label>"
#   Rscript calibration/rebuild_m29/60_status_figures.R          (from the repository root)
#   -> website/figures/calib_status/{timeseries,climatology,annual,phyto_groups,limitation}.png (git-ignored: push to OneDrive with
#      Rscript website/scripts/push_assets.R; the site build downloads them via the website_assets_figures_dir target)
#      calibration/rebuild_m29/figures/.status_<tag>.rds (daily cache), calibration/rebuild_m29/status_summary.csv (numbers quoted on the page)
# Model values: 0-6 m thickness-weighted means of the daily output (the INT tube, as the scored terms), group shares 0-8 m (as phy_* terms),
#   bottom = the bed layer. TP = TOT_tp + OGM_dopr (+ ALU_alp, the suspended alum floc P, in the alum-on run: counted as stage 3b scores it);
#   TN = TOT_tn + OGM_donr. Secchi = 1.94 / Kd (Kd = 0-6 m mean extc; website/light-data.qmd). Group chl-equivalent = C x 12 / Xcc.
.libPaths(c(.libPaths(), "C:/Users/tadhg/AppData/Local/R/win-library/4.6"))
suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })
RB <- "calibration/rebuild_m29"; OUT <- "website/figures/calib_status"; dir.create(OUT, showWarnings = FALSE)
# Model files shown (collapsed) and offered for download on the page: the stage 3b template = 2k member 243 + stage 3b start alum values
MF <- file.path(OUT, "model_files"); dir.create(MF, showWarnings = FALSE)
TPL <- file.path(RB, "pest_s3/template/LID11133_rotorua/glm_aed")
file.copy(file.path(TPL, c("glm4.nml", "aed/aed.nml", "aed/aed_phyto_pars.csv")), MF, overwrite = TRUE)
TAGS <- c(off = Sys.getenv("STATUS_OFF", "s2k_log243_to2026"), on = Sys.getenv("STATUS_ON", "s3k_log243"))
LAB <- Sys.getenv("STATUS_LAB", "2k member 243")
RUNLAB <- c(off = paste0(LAB, ", alum off"), on = paste0(LAB, ", alum on (alum values not yet calibrated)"))
G <- c(cyano = "Cyanobacteria", green = "Greens", diatom = "Diatoms")
COLR <- setNames(c("#D55E00", "#0072B2"), RUNLAB)
th <- theme_bw(base_size = 16) + theme(panel.grid.minor = element_blank(), strip.background = element_blank(),
                                       strip.text = element_text(face = "bold", hjust = 0), legend.position = "top", plot.title.position = "plot")
hyf <- function(d) as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7)
seasf <- function(m) factor(c("DJF", "DJF", "MAM", "MAM", "MAM", "JJA", "JJA", "JJA", "SON", "SON", "SON", "DJF")[m], c("DJF", "MAM", "JJA", "SON"))

# ---- 1. daily extraction (cached) --------------------------------------------------------------------------------------------------
read_run <- function(tag) {
  d <- file.path(RB, "runs", tag, "LID11133_rotorua/glm_aed")
  pp <- read.csv(file.path(d, "aed/aed_phyto_pars.csv"), header = FALSE, quote = "'", stringsAsFactors = FALSE)
  ppar <- function(name, g) as.numeric(pp[pp[, 1] == name, match(g, pp[1, ])])
  nc <- ncdf4::nc_open(file.path(d, "output/output.nc")); on.exit(ncdf4::nc_close(nc))
  tm <- ncdf4::ncvar_get(nc, "time"); tu <- ncdf4::ncatt_get(nc, "time", "units")$value
  date <- as.Date(as.POSIXct(sub("hours since ", "", tu), tz = "UTC") + tm * 3600)
  n <- length(tm); ns <- ncdf4::ncvar_get(nc, "NS"); z <- ncdf4::ncvar_get(nc, "z", start = c(1, 1, 1, 1), count = c(1, 1, -1, -1))
  zs <- z[cbind(ns, seq_len(n))]
  wts <- function(ztop) { W <- matrix(0, nrow(z), n)
    for (j in seq_len(n)) { k <- seq_len(ns[j]); top <- z[k, j]; bot <- c(0, top[-length(top)])
      W[k, j] <- pmax(0, pmin(top, zs[j]) - pmax(bot, zs[j] - ztop)) }
    W }
  W6 <- wts(6); W8 <- wts(8)
  has <- function(v) v %in% names(nc$var)
  rd <- function(v) { x <- ncdf4::ncvar_get(nc, v, start = c(1, 1, 1, 1), count = c(1, 1, -1, -1)); x[!is.finite(x) | abs(x) > 1e30] <- NA; x }
  avg <- function(x, W) colSums(x * W, na.rm = TRUE) / pmax(colSums(W * is.finite(x)), 1e-9)
  bed <- function(x) x[1, ]
  top1 <- function(x) x[cbind(ns, seq_len(n))]
  alp <- if (has("ALU_alp")) rd("ALU_alp") else 0
  tp <- rd("TOT_tp") + rd("OGM_dopr") + alp; tn <- rd("TOT_tn") + rd("OGM_donr")
  frp <- rd("PHS_frp"); amm <- rd("NIT_amm"); nit <- rd("NIT_nit"); oxy <- rd("OXY_oxy"); tmp <- rd("temp")
  D <- data.frame(date = date,
                  tp = avg(tp, W6) * 30.974, tn = avg(tn, W6) * 14.007, drp = avg(frp, W6) * 30.974, nh4 = avg(amm, W6) * 14.007,
                  nnn = avg(nit, W6) * 14.007, chla = avg(rd("PHY_tchla"), W6), kd = avg(rd("extc"), W6),
                  alp = if (is.matrix(alp)) avg(alp, W6) * 30.974 else 0,
                  t_surf = top1(tmp), t_bot = bed(tmp), do_bot = bed(oxy) * 32 / 1000,
                  drp_bot = bed(frp) * 30.974, nh4_bot = bed(amm) * 14.007)
  rm(tp, tn, frp, amm, nit, oxy, tmp); gc()
  for (g in names(G)) { p <- paste0("PHY_", g); B <- rd(p)
    D[[paste0(g, "_c6")]] <- avg(B, W6); D[[paste0(g, "_c8")]] <- avg(B, W8)
    D[[paste0(g, "_chl")]] <- D[[paste0(g, "_c6")]] * 12 / ppar("Xcc", g)
    for (f in c("fI", "fT", "fPho", "fNit", "fSil")) D[[paste0(g, "_", f)]] <- if (has(paste0(p, "_", f))) avg(rd(paste0(p, "_", f)), W6) else 1
    if (isTRUE(ppar("simNFixation", g) != 0)) {        # N fixer: AED sets fNit = 1; rebuild the N cost factor from the internal N quota (as 45_)
      q <- rd(paste0(p, "_IN")) / B; xmx <- ppar("X_nmax", g); xmn <- ppar("X_nmin", g); k <- ppar("k_nfix", g)
      fN <- pmin(pmax(xmx * (1 - xmn / q) / (xmx - xmn), 0), 1); D[[paste0(g, "_fNit")]] <- k + avg(fN, W6) * (1 - k) }
    if (g != "diatom") D[[paste0(g, "_fSil")]] <- 1
    rm(B); gc() }
  D$secchi <- 1.94 / D$kd
  D[!duplicated(D$date), ]
}
X <- lapply(names(TAGS), function(k) { cf <- file.path(RB, "figures", paste0(".status_", TAGS[k], ".rds"))
  x <- if (file.exists(cf)) readRDS(cf) else { y <- read_run(TAGS[k]); saveRDS(y, cf); y }
  x$run <- RUNLAB[k]; x$key <- k; x })
X <- do.call(rbind, X); X$hy <- hyf(X$date); X$month <- as.integer(format(X$date, "%m"))
message("extracted: ", paste(range(X$date), collapse = " to "))

# ---- 2. observations -----------------------------------------------------------------------------------------------------------------
W <- readRDS(file.path(RB, "obs/obs_inputs.rds")); O1 <- readRDS(file.path(RB, "obs/obs_s1.rds")); O2 <- readRDS(file.path(RB, "obs/obs_s2.rds"))
PH <- readRDS(file.path(RB, "obs/obs_phyto.rds"))
ch <- as.data.frame(W$chem); ch <- ch[ch$site == "Site 2", ]
oi <- stats::aggregate(value ~ date + variable, ch[ch$layer == "INT", ], mean)
ob <- stats::aggregate(value ~ date + variable, ch[ch$layer == "BOT" & ch$variable %in% c("drp", "nh4"), ], mean); ob$variable <- paste0(ob$variable, "_bot")
OBS <- rbind(oi[oi$variable %in% c("tp", "tn", "drp", "nh4", "nnn", "chla", "secchi", "din"), ], ob,
             data.frame(date = O1$thermo$date, variable = "t_surf", value = O1$thermo$t_top),
             data.frame(date = O1$thermo$date, variable = "t_bot", value = O1$thermo$t_bot),
             data.frame(date = O2$ctd_do$date, variable = "do_bot", value = O2$ctd_do$do_bot))
OBS <- OBS[is.finite(OBS$value), ]; OBS$hy <- hyf(OBS$date); OBS$month <- as.integer(format(OBS$date, "%m"))
X$din <- X$nh4 + X$nnn

PAN <- c(tp = "TP, 0-6 m (mg/m³)", tn = "TN, 0-6 m (mg/m³)", drp = "DRP, 0-6 m (mg/m³)", nh4 = "NH₄-N, 0-6 m (mg/m³)",
         nnn = "NOx-N, 0-6 m (mg/m³)", chla = "Chl-a, 0-6 m (µg/L)", secchi = "Secchi depth (m)", t_surf = "Temperature, surface (°C)",
         t_bot = "Temperature, bottom (°C)", do_bot = "DO, bottom (g/m³)")
long <- function(d, vars) do.call(rbind, lapply(vars, function(v) data.frame(date = d$date, hy = d$hy, month = d$month, run = d$run, variable = v, value = d[[v]])))

# ---- 3. time series ------------------------------------------------------------------------------------------------------------------
FROM <- as.Date("1990-07-01"); TO <- as.Date("2026-06-30")
S <- long(X[X$date >= FROM, ], names(PAN)); S$mon <- as.Date(format(S$date, "%Y-%m-15"))
S <- stats::aggregate(value ~ mon + variable + run, S, mean)
Ot <- OBS[OBS$variable %in% names(PAN) & OBS$date >= FROM, ]
S$panel <- factor(PAN[S$variable], PAN); Ot$panel <- factor(PAN[Ot$variable], PAN)
bands <- data.frame(xmin = as.Date(c("1990-07-01", "1996-07-01", "2006-07-01", "2018-07-01")), xmax = as.Date(c("1996-06-30", "2006-06-30", "2026-06-30", "2020-06-30")),
                    fill = c("#F0E6F5", "#E3EEF7", "#F7F7F7", "#E6E6E6"))
g1 <- ggplot() + geom_rect(data = bands, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = fill)) + scale_fill_identity() +
  geom_point(data = Ot, aes(date, value), size = 0.9, colour = "grey15", alpha = 0.55) +
  geom_line(data = S, aes(mon, value, colour = run), linewidth = 0.55) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") + scale_colour_manual(values = COLR, name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0.005, 0)) +
  labs(x = NULL, y = NULL, title = "Observed (points, Site 2) vs simulated (monthly means), 1990-2026",
       subtitle = "Bands: validation HY1991-96 (lilac), stage 2 calibration HY1997-2006 (blue), alum era from HY2007, Puarenga dosing pause HY2019-20 (grey).\nAlum-on TP includes suspended alum-floc P. Temperature obs: CTD/buoy; bottom DO obs: CTD.") + th
ggsave(file.path(OUT, "timeseries.png"), g1, width = 15, height = 25, dpi = 100, bg = "white")

# ---- 4. monthly climatology on observation dates, pre-alum (alum off) and dosed era (alum on) -------------------------------------------
CV <- c(tp = "TP", tn = "TN", drp = "DRP", nh4 = "NH₄-N", nnn = "NOx-N", chla = "Chl-a", secchi = "Secchi", drp_bot = "DRP bottom", nh4_bot = "NH₄-N bottom")
per <- function(hy) ifelse(hy %in% 1997:2006, "Pre-alum HY1997-2006 (alum-off run)", ifelse(hy %in% 2008:2022, "Dosed era HY2008-22 (alum-on run)", NA))
Oc <- OBS[OBS$variable %in% names(CV), ]; Oc$period <- per(Oc$hy); Oc <- Oc[!is.na(Oc$period), ]
Mc <- long(X, names(CV)); Mc$period <- per(Mc$hy)
Mc <- Mc[(Mc$period == "Pre-alum HY1997-2006 (alum-off run)" & Mc$run == RUNLAB["off"]) | (Mc$period == "Dosed era HY2008-22 (alum-on run)" & Mc$run == RUNLAB["on"]), ]
Mc <- merge(Mc, unique(Oc[, c("date", "variable")]), by = c("date", "variable"))            # model on the observed dates
om <- do.call(data.frame, stats::aggregate(value ~ month + variable + period, Oc, function(x) c(m = mean(x), se = sd(x) / sqrt(length(x)))))
names(om)[4:5] <- c("mean", "se"); cm <- stats::aggregate(value ~ month + variable + period, Mc, mean)
mm <- factor(month.abb, month.abb[c(7:12, 1:6)]); om$mon <- mm[om$month]; cm$mon <- mm[cm$month]
om$v <- factor(CV[om$variable], CV); cm$v <- factor(CV[cm$variable], CV)
PL1 <- c("Pre-alum HY1997-2006 (alum-off run)", "Dosed era HY2008-22 (alum-on run)"); om$period <- factor(om$period, PL1); cm$period <- factor(cm$period, PL1)
g2 <- ggplot() + geom_errorbar(data = om, aes(mon, ymin = mean - 2 * se, ymax = mean + 2 * se), width = 0.3, colour = "grey30") +
  geom_point(data = om, aes(mon, mean), size = 2.2) +
  geom_line(data = cm, aes(mon, value, group = 1), colour = "#0072B2", linewidth = 1.1) +
  facet_grid(v ~ period, scales = "free_y", switch = "y") +
  labs(x = NULL, y = NULL, title = "Monthly climatology, Site 2: observed mean ± 2 SE (points) vs model on the observed dates (line)",
       subtitle = "Units as in the time-series figure (mg/m³, µg/L chl-a, m Secchi). Seasonal shape terms (seas_*) score these curves. Model bottom = the GLM bed layer.") +
  th + theme(strip.placement = "outside", axis.text.x = element_text(size = 11))
ggsave(file.path(OUT, "climatology.png"), g2, width = 14, height = 20, dpi = 100, bg = "white")

# ---- 5. annual (hydrological-year) means on observed dates -----------------------------------------------------------------------------
AV <- c(tp = "TP (mg/m³)", tn = "TN (mg/m³)", drp = "DRP (mg/m³)", din = "DIN (mg/m³)", chla = "Chl-a (µg/L)", secchi = "Secchi (m)")
Oa <- OBS[OBS$variable %in% names(AV) & OBS$hy >= 1991, ]
Ma <- merge(long(X, names(AV)), unique(Oa[, c("date", "variable")]), by = c("date", "variable"))
oa <- stats::aggregate(value ~ hy + variable, Oa, mean); ma <- stats::aggregate(value ~ hy + variable + run, Ma, mean)
oa$v <- factor(AV[oa$variable], AV); ma$v <- factor(AV[ma$variable], AV)
g3 <- ggplot() + annotate("rect", xmin = 1996.5, xmax = 2006.5, ymin = -Inf, ymax = Inf, fill = "#E3EEF7") +
  annotate("rect", xmin = 2018.5, xmax = 2020.5, ymin = -Inf, ymax = Inf, fill = "#E6E6E6") +
  geom_line(data = ma, aes(hy, value, colour = run), linewidth = 1) + geom_point(data = ma, aes(hy, value, colour = run), size = 1.6) +
  geom_point(data = oa, aes(hy, value), size = 2.4, shape = 21, fill = "white", colour = "black", stroke = 1) +
  facet_wrap(~v, ncol = 2, scales = "free_y") + scale_colour_manual(values = COLR, name = NULL) +
  scale_x_continuous(breaks = seq(1992, 2026, 4)) +
  labs(x = "Hydrological year (July-June, labelled by end year)", y = NULL,
       title = "Annual means, 0-6 m, on the observed dates: observed (open circles) vs model",
       subtitle = "Blue band: stage 2 calibration years. Grey: Puarenga dosing pause. Alum-on TP includes suspended alum-floc P.") + th
ggsave(file.path(OUT, "annual.png"), g3, width = 15, height = 12, dpi = 100, bg = "white")

# ---- 6. phytoplankton groups -----------------------------------------------------------------------------------------------------------
# A. seasonal share, model carbon share 0-8 m on the BOPRC sampling dates (alum-off run; samples 2003-10 to 2011-01) vs observed biovolume share
sd_ <- unique(as.Date(PH$shares$date))
Mo <- X[X$key == "off" & X$date %in% sd_, ]
tot <- Mo$cyano_c8 + Mo$green_c8 + Mo$diatom_c8
Msh <- do.call(rbind, lapply(names(G), function(g) data.frame(date = Mo$date, group = G[g], share = Mo[[paste0(g, "_c8")]] / tot)))
Msh$season <- seasf(as.integer(format(Msh$date, "%m"))); msh <- stats::aggregate(share ~ group + season, Msh, mean)
osh <- as.data.frame(PH$seasonal); osh$group <- G[sub("PHY_", "", osh$var_aeme)]; osh$season <- factor(osh$season, levels(msh$season))
sh <- rbind(data.frame(src = "Observed (biovolume)", group = osh$group, season = osh$season, share = osh$share_mean, se = osh$share_se),
            data.frame(src = "Model (carbon), alum off", group = msh$group, season = msh$season, share = msh$share, se = NA))
sh$group <- factor(sh$group, G)
COLG <- c(Cyanobacteria = "#009E73", Greens = "#E69F00", Diatoms = "#56B4E9")
pA <- ggplot(sh, aes(season, share, fill = src)) + geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_errorbar(aes(ymin = share - 2 * se, ymax = share + 2 * se), position = position_dodge(0.8), width = 0.25, na.rm = TRUE) +
  facet_wrap(~group) + scale_fill_manual(values = c("Observed (biovolume)" = "grey45", "Model (carbon), alum off" = "#0072B2"), name = NULL) +
  scale_y_continuous(labels = scales::percent) + labs(x = NULL, y = "Share of community",
  title = "A. Seasonal group shares on the 31 BOPRC sampling dates (2003-11), error bars ± 2 SE") + th
# B. monthly climatology of chl-equivalent by group (stacked) with observed chl-a
per2 <- function(hy, key) ifelse(hy %in% 1997:2006 & key == "off", "Pre-alum HY1997-2006, alum off", ifelse(hy %in% 2008:2022 & key == "on", "Dosed era HY2008-22, alum on", NA))
X$period2 <- per2(X$hy, X$key)
Cg <- do.call(rbind, lapply(names(G), function(g) data.frame(period = X$period2, month = X$month, group = G[g], chl = X[[paste0(g, "_chl")]])))
Cg <- stats::aggregate(chl ~ period + month + group, Cg[!is.na(Cg$period), ], mean); Cg$mon <- mm[Cg$month]; Cg$group <- factor(Cg$group, G)
PL2 <- c("Pre-alum HY1997-2006, alum off", "Dosed era HY2008-22, alum on"); Cg$period <- factor(Cg$period, PL2)
oc <- OBS[OBS$variable == "chla", ]; oc$period <- ifelse(oc$hy %in% 1997:2006, "Pre-alum HY1997-2006, alum off", ifelse(oc$hy %in% 2008:2022, "Dosed era HY2008-22, alum on", NA))
oc <- stats::aggregate(value ~ period + month, oc[!is.na(oc$period), ], mean); oc$mon <- mm[oc$month]; oc$period <- factor(oc$period, PL2)
pB <- ggplot() + geom_area(data = Cg, aes(as.integer(mon), chl, fill = group), alpha = 0.9) +
  geom_point(data = oc, aes(as.integer(mon), value), size = 2.6) + geom_line(data = oc, aes(as.integer(mon), value), linetype = "22") +
  facet_wrap(~period) + scale_fill_manual(values = COLG, name = NULL) +
  scale_x_continuous(breaks = 1:12, labels = levels(mm)) +
  labs(x = NULL, y = "Chl-a (µg/L)", title = "B. Model chl-a by group (C × 12 / Xcc, 0-6 m daily, monthly mean) and observed chl-a (points)") + th +
  theme(axis.text.x = element_text(size = 11))
# C. summer (DJF) composition by hydrological year, alum-on run (to 2026)
Dj <- X[X$key == "on" & X$month %in% c(12, 1, 2) & X$hy >= 1991, ]
Cy <- do.call(rbind, lapply(names(G), function(g) data.frame(hy = Dj$hy, group = G[g], chl = Dj[[paste0(g, "_chl")]])))
Cy <- stats::aggregate(chl ~ hy + group, Cy, mean); Cy$group <- factor(Cy$group, G)
pC <- ggplot(Cy, aes(hy, chl, fill = group)) + geom_col(width = 0.85) + scale_fill_manual(values = COLG, name = NULL) +
  scale_x_continuous(breaks = seq(1992, 2026, 2)) + labs(x = "Hydrological year", y = "Chl-a (µg/L)",
  title = "C. Summer (Dec-Feb) model chl-a by group, alum-on run") + th
g4 <- (pA / pB / pC) + plot_layout(heights = c(1, 1, 1))
ggsave(file.path(OUT, "phyto_groups.png"), g4, width = 15, height = 18, dpi = 100, bg = "white")

# ---- 7. limitation factors -------------------------------------------------------------------------------------------------------------
L <- do.call(rbind, lapply(names(G), function(g) data.frame(period = X$period2, month = X$month, group = G[g],
  Light = X[[paste0(g, "_fI")]], Nitrogen = X[[paste0(g, "_fNit")]], Phosphorus = X[[paste0(g, "_fPho")]], Silica = X[[paste0(g, "_fSil")]],
  Temperature = X[[paste0(g, "_fT")]])))
L <- L[!is.na(L$period), ]; L$group <- factor(L$group, G); L$period <- factor(L$period, PL2)
F4 <- c("Light", "Nitrogen", "Phosphorus", "Silica")
L$limiting <- factor(F4[max.col(-as.matrix(L[, F4]), ties.method = "first")], F4); L$season <- seasf(L$month)
COLF <- c(Light = "#E69F00", Nitrogen = "#0072B2", Phosphorus = "#009E73", Silica = "#999999", Temperature = "#CC79A7")
Sl <- as.data.frame(prop.table(table(L$group, L$season, L$period, L$limiting), 1:3)); names(Sl) <- c("group", "season", "period", "limiting", "share")
pL1 <- ggplot(Sl, aes(season, share, fill = limiting)) + geom_col(width = 0.75, colour = "white", linewidth = 0.3) + facet_grid(group ~ period) +
  scale_fill_manual(values = COLF, name = "Most limiting resource factor (smallest of light, N, P, Si)") +
  scale_y_continuous(labels = scales::percent, breaks = c(0, 0.5, 1)) + labs(x = NULL, y = "Share of days", title = "A. What limits growth, 0-6 m") + th
Lm <- stats::aggregate(cbind(Light, Nitrogen, Phosphorus, Silica, Temperature) ~ period + month + group, L, mean)
Lm <- do.call(rbind, lapply(c(F4, "Temperature"), function(f) data.frame(Lm[, 1:3], factor = f, value = Lm[[f]])))
Lm <- Lm[!(Lm$factor == "Silica" & Lm$group != "Diatoms"), ]; Lm$mon <- mm[Lm$month]
pL2 <- ggplot(Lm, aes(as.integer(mon), value, colour = factor)) + geom_line(linewidth = 1.1) + facet_grid(group ~ period) +
  scale_colour_manual(values = COLF, name = NULL) + scale_x_continuous(breaks = c(1, 4, 7, 10), labels = levels(mm)[c(1, 4, 7, 10)]) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "Factor (1 = not limiting)", title = "B. Monthly mean limitation factors (AED fI, fNit, fPho, fSil, fT; N fixer's N factor from its quota)") + th
g5 <- (pL1 / pL2) + plot_layout(heights = c(1, 1.1))
ggsave(file.path(OUT, "limitation.png"), g5, width = 15, height = 18, dpi = 100, bg = "white")

# ---- 8. numbers for the page -----------------------------------------------------------------------------------------------------------
sm <- function(d, v) mean(d[[v]], na.rm = TRUE)
pre <- X[X$key == "off" & X$hy %in% 1997:2006, ]
num <- data.frame(item = c("cyano_share_c_pre_annual", "cyano_chl_pre_DJF", "total_chl_pre", "phyto_chl_sum_pre", "alp_dosed_on_HY2011_17", "secchi_pre"),
  value = c(mean(pre$cyano_c6 / (pre$cyano_c6 + pre$green_c6 + pre$diatom_c6), na.rm = TRUE), sm(pre[pre$month %in% c(12, 1, 2), ], "cyano_chl"),
            sm(pre, "chla"), mean(pre$cyano_chl + pre$green_chl + pre$diatom_chl, na.rm = TRUE),
            sm(X[X$key == "on" & X$hy %in% 2011:2017, ], "alp"), sm(pre, "secchi")))
lim <- as.data.frame.matrix(round(100 * prop.table(table(paste(L$group, L$period, sep = " | "), L$limiting), 1)))
write.csv(rbind(num, data.frame(item = paste0("shares_", msh$group, "_", msh$season), value = msh$share)), file.path(RB, "status_summary.csv"), row.names = FALSE)
print(num, digits = 3); print(lim); print(msh, digits = 2)
cat("wrote", file.path(OUT, paste0(c("timeseries", "climatology", "annual", "phyto_groups", "limitation"), ".png")), sep = "\n")
