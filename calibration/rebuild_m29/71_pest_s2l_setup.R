# Stage 2l set-up (Dec 23; user: "stop 3b and go to 2l"). Builds on 2k: every parameter starts at 2k member 243 (pest_s2/par_s2k_log243.csv),
#   all 52 2k free parameters stay free with their 2k bounds except KePHY, and all 47 2k calibration terms (and 13 validation terms) keep their
#   2k weights. Stage 3b on 243 (calib_s3_pest) was stopped after iteration 0 (kept as calib_s3_pest_s2k243_stopped).
#   -> pest_s2l/template (copy of pest_s2k/template), free_spec.csv, par_start.csv, obs_terms.csv
#   Rscript calibration/rebuild_m29/71_pest_s2l_setup.R
#   then: CALIB_SET=s2l NAG=6 NREAL=32 Rscript calibration/rebuild_m29/15_calib_s2.R smoke | pest [n]
# Why (69_light_chl_check.R, 70_kephy_test.R): observed light attenuation rises 0.010-0.015 m-1 per mg/m3 chl-a; 243 gives 0.003 (green KePHY
#   at its 0.0008 lower bound). Raising KePHY alone (test s2k_t243ke) brings the response to 0.008-0.010 and Secchi 3.1 -> 2.9 m, but less light
#   means less uptake: TP 37 -> 47, DRP 6 -> 12, DIN 67 -> 95, chl 14.0 -> 12.2, phi 103 -> 173. So KePHY is refitted with the biology.
# Changes from 2k:
#   KePHY bounds  chlorophyll-based: 0.006-0.015 m-1 per mg/m3 chl-a, as KePHY = a x 12 / Xcc at 243's Xcc (log transform as before):
#                   cyano 0.0027-0.0067, green 0.0012-0.0030, diatom 0.0015-0.0037 (2k: 0.0008-0.006 for all three)
#                 start = the forward test values: cyano 0.0045, green 0.0020, diatom 0.0025 (a = 0.010)
#                 Xcc stays free (20-80); kd_chl_slope scores the response itself, so a drift in Xcc cannot undo it.
#   new term      kd_chl_slope (lib/lib_stage2l.R), weight 1: slope of Kd on chl-a on the HY1997-2006 Secchi dates vs observed (0.0104)
# Alum stays off (stage 2). Stage 3b is rebuilt on the chosen 2l member afterwards.
.libPaths(c(.libPaths(), "C:/Users/tadhg/AppData/Local/R/win-library/4.6"))
OUT <- "calibration/rebuild_m29"; P <- file.path(OUT, "pest_s2l"); G <- file.path(OUT, "pest_s2k")
dir.create(P, FALSE); unlink(file.path(P, "template"), recursive = TRUE)
stopifnot(file.copy(file.path(G, "template"), P, recursive = TRUE))
st <- read.csv(file.path(OUT, "pest_s2/par_s2k_log243.csv"), stringsAsFactors = FALSE)
S <- read.csv(file.path(G, "free_spec.csv"), stringsAsFactors = FALSE)
sel <- function(p, file, name, group, index) p$file == file & p$name == name & (if (is.na(group)) is.na(p$group) else p$group %in% group) &
  (if (is.na(index)) TRUE else p$index %in% index)
v0 <- function(file, name, group, index) { k <- sel(st, file, name, group, index); stopifnot(sum(k) == 1); st$value[k] }
S$start <- mapply(v0, S$file, S$name, S$group, S$index)                         # every 2k free parameter starts at member 243
KE <- data.frame(id = c("cy_KePHY", "gr_KePHY", "di_KePHY"), group = c("cyano", "green", "diatom"), start = c(0.0045, 0.0020, 0.0025))
A_LO <- 0.006; A_HI <- 0.015
for (i in seq_len(nrow(KE))) { k <- S$id == KE$id[i]; stopifnot(sum(k) == 1, S$trans[k] == "log")
  xcc <- S$start[S$id == sub("KePHY", "Xcc", KE$id[i])]; S$lo[k] <- signif(A_LO * 12 / xcc, 2); S$hi[k] <- signif(A_HI * 12 / xcc, 2); S$start[k] <- KE$start[i] }
for (i in seq_len(nrow(S))) { if (S$trans[i] == "log") S$start[i] <- min(max(S$start[i], S$lo[i] * 1.02), S$hi[i] / 1.02) else {
  e <- 0.02 * (S$hi[i] - S$lo[i]); S$start[i] <- min(max(S$start[i], S$lo[i] + e), S$hi[i] - e) } }
stopifnot(all(S$start >= S$lo & S$start <= S$hi), !anyDuplicated(S$id), nrow(S) == 52)
# report starts that the 2 % clipping moved away from 243 (243 sits on several bounds)
cl <- S[abs(S$start - mapply(v0, S$file, S$name, S$group, S$index)) > 1e-12 & !S$id %in% KE$id, c("id", "lo", "hi", "start")]
if (nrow(cl)) { cat("starts clipped 2 % inside the bounds (243 value on a bound):\n"); print(cl, row.names = FALSE) }
setp <- function(p, file, name, group, index, v) { k <- sel(p, file, name, group, index); stopifnot(sum(k) == 1); p$value[k] <- p$min[k] <- p$max[k] <- v; p }
for (i in seq_len(nrow(S))) st <- setp(st, S$file[i], S$name[i], S$group[i], S$index[i], S$start[i])
write.csv(S, file.path(P, "free_spec.csv"), row.names = FALSE); write.csv(st, file.path(P, "par_start.csv"), row.names = FALSE)
O <- read.csv(file.path(G, "obs_terms.csv")); n0 <- nrow(O)
O <- rbind(O[O$obgnme != "val", ], data.frame(obsnme = "kd_chl_slope", obsval = 0, weight = 1, obgnme = "cal"), O[O$obgnme == "val", ])
stopifnot(nrow(O) == n0 + 1)
write.csv(O, file.path(P, "obs_terms.csv"), row.names = FALSE)
a <- readLines(file.path(P, "template/LID11133_rotorua/glm_aed/aed/aed.nml"))
stopifnot(any(grepl("^\\s*silica_reactant_variable = ''", a)), !any(grepl("'aed_zooplankton'", grep("^\\s*models\\s*=", a, value = TRUE))))
cat(nrow(S), "free parameters,", sum(O$weight > 0), "calibration terms,", sum(O$weight == 0), "validation\n")
print(S[S$name %in% c("KePHY", "Xcc"), c("id", "lo", "hi", "start")], row.names = FALSE)

# apply test: the applied phyto table must equal the 243 run's, except KePHY (and any clipped starts)
tst <- file.path(tempdir(), "s2l_apply_test"); unlink(tst, recursive = TRUE); dir.create(tst)
file.copy(file.path(P, "template", "LID11133_rotorua"), tst, recursive = TRUE)
param <- data.frame(model = "glm_aed", file = S$file, name = S$name, value = S$start, min = S$lo, max = S$hi, group = S$group, index = S$index)
suppressWarnings(suppressMessages(AEME::input_model_parameters(aeme = readRDS(file.path(P, "template", "aeme_built.rds")), model = "glm_aed", param = param, path = tst)))
rd <- function(f) { x <- read.csv(f, check.names = FALSE, quote = "'", header = FALSE, stringsAsFactors = FALSE); x[] <- lapply(x, function(v) gsub("'", "", v)); x }
a1 <- rd(file.path(tst, "LID11133_rotorua/glm_aed/aed/aed_phyto_pars.csv")); b1 <- rd(file.path(OUT, "runs/s2k_log243/LID11133_rotorua/glm_aed/aed/aed_phyto_pars.csv"))
gi <- match(c("cyano", "green", "diatom"), unlist(a1[1, ])); stopifnot(identical(gi, match(c("cyano", "green", "diatom"), unlist(b1[1, ]))))
dif <- NULL
for (r in 2:nrow(a1)) for (j in gi) { x <- suppressWarnings(as.numeric(a1[r, j])); y <- suppressWarnings(as.numeric(b1[r, j]))
  if (is.finite(x) && is.finite(y) && abs(x - y) > 1e-6 * max(abs(y), 1e-12)) dif <- rbind(dif, data.frame(par = a1[r, 1], group = a1[1, j], applied = x, run243 = y)) }
print(dif, row.names = FALSE)
stopifnot(all(dif$par %in% c("KePHY", cl$id, S$name[S$id %in% cl$id])))
nl <- function(f) { L <- trimws(readLines(f)); L[nzchar(L) & !startsWith(L, "!")] }
d2 <- setdiff(nl(file.path(tst, "LID11133_rotorua/glm_aed/aed/aed.nml")), nl(file.path(OUT, "runs/s2k_log243/LID11133_rotorua/glm_aed/aed/aed.nml")))
cat("aed.nml lines differing from the 243 run:", length(d2), "\n"); if (length(d2)) print(d2)
unlink(tst, recursive = TRUE)
cat("apply test done\n")
