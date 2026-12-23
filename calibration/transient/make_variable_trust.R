# Trust grade of each variable the transient runner reports (annual_*.csv columns), from the calibration trust table of the members used.
#   Rscript --vanilla calibration/transient/make_variable_trust.R [target_trust.csv]   (default calibration/transient/target_trust_s4l.csv)
#   -> calibration/transient/variable_trust.csv: variable, label, trust (climate effect), trust_alum (alum effect), rests_on, note
# Grade of a variable = the lowest grade of the calibration targets it rests on ("physics" = High: stage 1, split-sample test passes).
# trust_alum adds the alum-era targets. Regrade whenever the parameter set changes (CLAUDE.md, scenario runs step 5).
# Reporting rules: None never in headline figures; Low only with its caveat, as a direction, not a size; cyanobacteria are never reported.
args <- commandArgs(TRUE); tf <- if (length(args)) args[1] else "calibration/transient/target_trust_s4l.csv"
T <- utils::read.csv(tf, stringsAsFactors = FALSE); LV <- c("None", "Low", "Medium", "High")
M <- utils::read.csv(stringsAsFactors = FALSE, text = '
variable,label,rests_on,alum_adds,note
level,Lake level,physics,,"outflow held at its last value; level follows rain on the lake and replayed stream flows"
temp_surf,Surface temperature (0-2 m),physics,,
temp_bot,Bottom temperature (below 17 m),physics,,
strat_days,Stratified days (density difference > 0.2 kg/m3),physics,,
longest_strat,Longest stratified spell,physics,,
oxy_bot,Bottom-water oxygen,Minimum bottom DO (CTD);Summer anoxia fraction,,
anoxic_days,Anoxic days,Summer anoxia fraction;DO decline rate in stratification,,
longest_anoxic,Longest anoxic spell,Summer anoxia fraction;DO decline rate in stratification,,
tp,TP (0-6 m; floc P included),Annual TP;Seasonal TP,TP response to alum (dosed/undosed ratio),"steady dosing only; not the years after a change of dose"
tl_p,TLI TP term,Annual TP;Seasonal TP,TP response to alum (dosed/undosed ratio),
drp,DRP (0-6 m),Annual DRP;Seasonal DRP,TN:TP and DRP:TP under alum,"annual means only"
tn,TN (0-6 m),Annual TN,TP response to alum (dosed/undosed ratio),"TN under alum too high"
tl_n,TLI TN term,Annual TN,TP response to alum (dosed/undosed ratio),"TN under alum too high"
nh4,NH4 (0-6 m),Annual NH4,N form under alum (DIN:TN HY2008-22),"lake NH4 not supported (floor 40-70 vs observed about 8)"
no3,NO3 (0-6 m),Annual NO3;Seasonal NO3,N form under alum (DIN:TN HY2008-22),"dosed-era DIN about 3 times observed"
chla,Chlorophyll-a (0-6 m),Annual chl-a,TP response to alum (dosed/undosed ratio);Dosed-era chl-a level (HY2012-20),"annual or period means only, not seasonal patterns; pre-alum level too low"
tl_c,TLI chlorophyll term,Annual chl-a,TP response to alum (dosed/undosed ratio);Dosed-era chl-a level (HY2012-20),
secchi,Secchi depth (1.94 / Kd),Secchi mean;Secchi per unit chl-a,TP response to alum (dosed/undosed ratio);Dosed-era chl-a level (HY2012-20),
tl_s,TLI Secchi term,Secchi mean;Secchi per unit chl-a,TP response to alum (dosed/undosed ratio);Dosed-era chl-a level (HY2012-20),
tli3,TLI3,Annual TP;Annual TN;Annual chl-a,TP response to alum (dosed/undosed ratio);Dosed-era chl-a level (HY2012-20),"limited by its TN term"
tli4,TLI4,Annual TP;Annual TN;Annual chl-a;Secchi mean,TP response to alum (dosed/undosed ratio);Dosed-era chl-a level (HY2012-20),"limited by its TN term; climate changes better supported than the alum benefit"
cyano_c,Cyanobacteria carbon,Cyanobacteria share by season,,"never report; use strat_days / anoxic_days / temp_surf as conditions that favour blooms"
green_c,Green algae carbon,Green share by season,,
diatom_c,Diatom carbon,Diatom share by season,,
alum_floc_p,Alum floc P,TP response to alum (dosed/undosed ratio),,"alum rates weakly identified"
')
grade <- function(tg) { tg <- strsplit(tg, ";")[[1]]; tg <- tg[nzchar(tg)]
  g <- vapply(tg, function(t) if (t == "physics") "High" else { k <- T$target == t; if (sum(k) != 1) stop("target '", t, "' not in ", tf); T$trust[k] }, "")
  g <- g[g %in% LV]; if (!length(g)) NA_character_ else LV[min(match(g, LV))] }
M$trust <- vapply(M$rests_on, grade, ""); M$trust_alum <- vapply(paste(M$rests_on, M$alum_adds, sep = ";"), grade, "")
M$source <- basename(tf)
M <- M[, c("variable", "label", "trust", "trust_alum", "rests_on", "alum_adds", "note", "source")]
utils::write.csv(M, "calibration/transient/variable_trust.csv", row.names = FALSE); print(M[, 1:4], row.names = FALSE)
