# How much does water clarity change per unit chlorophyll-a? Observed vs 2k member 243, and the KePHY bounds that follow (Dec 23; user:
# "Check against the observations how much Secchi changes per unit of chlorophyll, and use that to set the KePHY bounds before stage 4").
# No model runs: reads the daily cache of 60_status_figures.R (figures/.status_s2k_log243_to2026.rds).
#   Rscript calibration/rebuild_m29/69_light_chl_check.R          (from the repository root)
#   -> calibration/rebuild_m29/light_chl_check.csv (fits), kephy_bounds_stage4.csv (proposed bounds), figures/light_chl_check.png
# AED light: extc = Kw + sum_g KePHY_g * PHY_g (mmol C/m3) + Ke_ss * SS (+ DOM/POM terms, 0 here). Group chl = C * 12 / Xcc, so the
# attenuation per mg chl-a of group g is a_g = KePHY_g * Xcc_g / 12  (m-1 per mg/m3), and KePHY_g = a * 12 / Xcc_g.
# Observed a: slope of Kd on chl-a. Two Kd records: CTD PAR profiles (targets light_data, 2003-25, dark-floor corrected) and
# 1.94 / Secchi (website/light-data.qmd: Kd = 1.94/Secchi, r 0.81), Site 2 INT samples 1990-2026 on the same date as chl-a.
# Two slopes: "partial" (chl-a with turbidity in the model: the pigment/cell part only) and "total" (chl-a alone: also carries the algal
# share of turbidity, which AED's inorganic SS cannot supply). The truth for KePHY lies between them.
.libPaths(c(.libPaths(), "C:/Users/tadhg/AppData/Local/R/win-library/4.6"))
suppressPackageStartupMessages(library(ggplot2))
RB <- "calibration/rebuild_m29"
hyf <- function(d) as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7)

# ---- observations ------------------------------------------------------------------------------------------------------------------
W <- readRDS(file.path(RB, "obs/obs_inputs.rds")); ch <- as.data.frame(W$chem)
ch <- ch[ch$site == "Site 2" & ch$layer == "INT" & ch$variable %in% c("secchi", "chla", "turb"), ]
ch <- stats::aggregate(value ~ date + variable, ch, mean)
S <- reshape(ch, idvar = "date", timevar = "variable", direction = "wide"); names(S) <- sub("value\\.", "", names(S))
S <- S[is.finite(S$secchi) & is.finite(S$chla) & S$secchi > 0 & S$chla > 0 & S$date >= as.Date("1990-07-01"), ]
S$kd <- 1.94 / S$secchi; S$hy <- hyf(S$date); S$era <- ifelse(S$hy <= 2006, "pre-alum HY1991-2006", "dosed HY2007-26")
L <- as.data.frame(targets::tar_read(light_data)); L$date <- as.Date(L$Date); L <- L[is.finite(L$Kd) & is.finite(L$chla), ]

fit <- function(d, y, f, src, set) {
  m <- lm(f, d); ci <- confint(m)["chla", ]
  data.frame(source = src, set = set, model = deparse(f[[3]]), n = nrow(d), slope = coef(m)[["chla"]], lo = ci[[1]], hi = ci[[2]],
             intercept = coef(m)[[1]], r2 = summary(m)$r.squared, mean_chl = mean(d$chla), mean_kd = mean(d[[y]]))
}
St <- S[is.finite(S$turb), ]
R <- rbind(
  fit(L, "Kd", Kd ~ chla, "CTD PAR Kd", "2003-25"),
  fit(L[is.finite(L$turbidity), ], "Kd", Kd ~ chla + turbidity, "CTD PAR Kd", "2003-25"),
  fit(S, "kd", kd ~ chla, "1.94/Secchi", "HY1991-2026"),
  fit(St, "kd", kd ~ chla + turb, "1.94/Secchi", "HY1991-2026"),
  fit(S[S$hy %in% 1997:2006, ], "kd", kd ~ chla, "1.94/Secchi", "HY1997-2006"),
  fit(St[St$hy %in% 1997:2006, ], "kd", kd ~ chla + turb, "1.94/Secchi", "HY1997-2006"),
  fit(S[S$hy >= 2007, ], "kd", kd ~ chla, "1.94/Secchi", "HY2007-26"),
  fit(St[St$hy >= 2007, ], "kd", kd ~ chla + turb, "1.94/Secchi", "HY2007-26"))
R$type <- ifelse(grepl("turb", R$model), "partial", "total")

# Secchi per unit chl-a (what the user asked): from Kd = k0 + a chl and Secchi = 1.94 / Kd, dSecchi/dchl = -1.94 a / Kd^2 at the mean
R$dsecchi_per_chl <- -1.94 * R$slope / R$mean_kd^2
# Direct check: Secchi ~ chl-a, pre-alum (cm per mg/m3)
msd <- lm(secchi ~ chla, S[S$hy %in% 1997:2006, ])

# ---- model, 2k member 243, alum off, HY1997-2006 --------------------------------------------------------------------------------------
X <- readRDS(file.path(RB, "figures/.status_s2k_log243_to2026.rds")); X$hy <- hyf(X$date); M <- X[X$hy %in% 1997:2006, ]
pp <- read.csv(file.path(RB, "runs/s2k_log243_to2026/LID11133_rotorua/glm_aed/aed/aed_phyto_pars.csv"), header = FALSE, quote = "'")
ppar <- function(name, g) as.numeric(pp[pp[, 1] == name, match(g, pp[1, ])])
G <- c("cyano", "green", "diatom"); KE <- sapply(G, ppar, name = "KePHY"); XCC <- sapply(G, ppar, name = "Xcc")
M$phy_ext <- as.matrix(M[, paste0(G, "_c6")]) %*% KE
mk <- lm(kd ~ chla, M); mp <- lm(phy_ext ~ chla, M)
a_g <- KE * XCC / 12
Mod <- data.frame(source = "Model 243 (0-6 m daily)", set = "HY1997-2006", model = c("kd ~ chla", "phyto part ~ chla"), n = nrow(M),
                  slope = c(coef(mk)[2], coef(mp)[2]), lo = NA, hi = NA, intercept = c(coef(mk)[1], coef(mp)[1]),
                  r2 = c(summary(mk)$r.squared, summary(mp)$r.squared), mean_chl = mean(M$chla), mean_kd = mean(M$kd),
                  type = "model", dsecchi_per_chl = NA)
Mod$dsecchi_per_chl <- -1.94 * Mod$slope / Mod$mean_kd^2
out <- rbind(R, Mod); out[, sapply(out, is.numeric)] <- lapply(out[, sapply(out, is.numeric)], signif, 3)
write.csv(out, file.path(RB, "light_chl_check.csv"), row.names = FALSE)
options(width = 200); print(out, row.names = FALSE)
cat("\nSecchi ~ chl-a, HY1997-2006:", round(coef(msd)[2] * 100, 1), "cm per mg/m3 (n", nobs(msd), ", r2", round(summary(msd)$r.squared, 2), ")\n")
cat("Model per-group a (m-1 per mg chl/m3):", paste(G, signif(a_g, 2), collapse = ", "), "\n")
cat("Model mean extc", round(mean(M$kd), 3), "phyto part", round(mean(M$phy_ext), 3), "Kw 0.350; seasonal extc range",
    paste(round(range(tapply(M$kd, format(M$date, "%m"), mean)), 2), collapse = "-"), "\n")
cat("Obs 1.94/Secchi monthly range HY1997-2006", paste(round(range(tapply(S$kd[S$hy %in% 1997:2006], format(S$date[S$hy %in% 1997:2006], "%m"), mean)), 2), collapse = "-"), "\n")

# ---- proposed KePHY bounds -----------------------------------------------------------------------------------------------------------
# a range: from the partial to the total point estimates across the records (0.0057-0.0147, rounded to 0.006-0.015), start 0.010
# (CTD partial and pre-alum Secchi total slopes; also the light-data page's value). The CIs (0.003-0.018) are wider; the smallest n (66,
# pre-alum with turbidity) sets the low CI, so the point estimates are used. 0.006 excludes the 243 values of cyano and greens (0.0026,
# 0.0041), which is the intent. KePHY = a * 12 / Xcc at 243's Xcc; if Xcc moves in stage 4, tie KePHY to Xcc (free a, not KePHY).
a_lo <- 0.006; a_hi <- 0.015; a_mid <- 0.010
stopifnot(a_lo <= min(R$slope) + 1e-3, a_hi >= max(R$slope) - 1e-3)
B <- data.frame(group = G, Xcc_243 = signif(XCC, 3), KePHY_243 = signif(KE, 3), a_243 = signif(a_g, 2),
                KePHY_lo = signif(a_lo * 12 / XCC, 2), KePHY_start = signif(a_mid * 12 / XCC, 2), KePHY_hi = signif(a_hi * 12 / XCC, 2),
                KePHY_lo_anyXcc = signif(a_lo * 12 / 80, 2), KePHY_hi_anyXcc = signif(a_hi * 12 / 20, 2), a_lo = signif(a_lo, 2),
                a_start = signif(a_mid, 2), a_hi = signif(a_hi, 2), current_lo = 0.0008, current_hi = 0.006)
write.csv(B, file.path(RB, "kephy_bounds_stage4.csv"), row.names = FALSE); cat("\n"); print(B, row.names = FALSE)

# ---- figure ----------------------------------------------------------------------------------------------------------------------------
P <- rbind(data.frame(chla = S$chla, kd = S$kd, what = paste("Observed 1.94/Secchi,", S$era)),
           data.frame(chla = L$chla, kd = L$Kd, what = "Observed CTD PAR Kd, 2003-25"),
           data.frame(chla = M$chla[seq(1, nrow(M), 5)], kd = M$kd[seq(1, nrow(M), 5)], what = "Model 243, HY1997-2006 (every 5th day)"))
g <- ggplot(P, aes(chla, kd, colour = what)) + geom_point(alpha = 0.45, size = 1.6) + geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
  scale_colour_manual(values = c("#E69F00", "#009E73", "#0072B2", "#D55E00"), name = NULL) + coord_cartesian(xlim = c(0, 60), ylim = c(0, 1.6)) +
  labs(x = "Chlorophyll-a (mg/m³)", y = "Light attenuation Kd (m⁻¹)",
       title = "Light attenuation against chlorophyll-a: observed vs model (2k member 243)",
       subtitle = "Model extc: 0-6 m mean. Observed Kd: CTD PAR profiles, and 1.94 / Secchi (Site 2, 0-6 m tube chl-a)") +
  theme_bw(base_size = 16) + theme(legend.position = "bottom", legend.direction = "vertical", plot.title.position = "plot")
ggsave(file.path(RB, "figures/light_chl_check.png"), g, width = 11, height = 8.5, dpi = 100, bg = "white")
