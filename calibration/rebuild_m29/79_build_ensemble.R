# Build the GLM folders of the stage 4 parameter ensemble (78_ensemble_select.R -> pest_s4l/par_s4l_ens01..10.csv) for the climate runs.
#   Rscript calibration/rebuild_m29/79_build_ensemble.R            -> runs/s4l_ens01 .. s4l_ens10 (alum on, 1988-07-10 to 2026-06-29)
# Same set-up as 77_s4l_tests.R build (04_build_runs.R, rain as inflow, deposition, measured stream Si, zooplankton off). GLM is not run:
# calibration/transient/pack_inputs.R packs each member's glm4.nml and aed/ (--members) beside one shared bcs/ (the inflows do not depend on
# the parameters; pack_inputs checks this). The untreated (alum-off) inflows come from runs/s4l_best_off (77_s4l_tests.R build).
.libPaths(c(.libPaths(), "C:/Users/tadhg/AppData/Local/R/win-library/4.6"))
OUT <- "calibration/rebuild_m29"; P <- file.path(OUT, "pest_s4l")
pf <- sort(list.files(P, "^par_s4l_ens[0-9]+[.]csv$")); stopifnot(length(pf) > 0)
tag <- paste0("s4l_", sub("^par_s4l_(ens[0-9]+)[.]csv$", "\\1", pf))
R <- data.frame(tag = tag, par = file.path("pest_s4l", pf), met = "era5_corrected_hourly", rain = "inflow", dep = TRUE, alum = TRUE,
                start = "1988-07-10", stop = "2026-06-29", subm = TRUE, clock = "local")
rf <- file.path(P, "runs_ensemble.csv"); write.csv(R, rf, row.names = FALSE)
for (t in R$tag) unlink(file.path(OUT, "runs", t), recursive = TRUE)
Sys.setenv(RB_RUNS = rf, RB_SAVE_AEME = "", RB_NSAVE = "", RB_SI_MEASURED = "1")
rc <- system2(file.path(R.home("bin"), "Rscript.exe"), c("--vanilla", file.path(OUT, "04_build_runs.R"), R$tag)); stopifnot(rc == 0)
for (i in seq_len(nrow(R))) {
  g <- file.path(OUT, "runs", R$tag[i], "LID11133_rotorua/glm_aed"); f <- file.path(g, "aed/aed.nml"); L <- readLines(f)
  j <- grep("^\\s*models\\s*=", L); stopifnot(length(j) == 1); L[j] <- sub(",?'aed_zooplankton'", "", L[j])
  k <- grep("^\\s*silica_reactant_variable\\s*=", L); stopifnot(length(k) == 1); L[k] <- "   silica_reactant_variable = ''"
  stopifnot(all(read.csv(file.path(g, "bcs/inflow_Puarenga.csv"))$SIL_rsi > 1000), grepl("aed_alum", L[j])); writeLines(L, f)
  writeLines("aed_zooplankton is off in stage 2f: thetas unused", file.path(g, "aed/.zoop_theta_new"))
  # check: the member's own values landed (one phytoplankton, one alum value)
  st <- read.csv(file.path(OUT, R$par[i]), stringsAsFactors = FALSE)
  ph <- read.csv(file.path(g, "aed/aed_phyto_pars.csv"), check.names = FALSE, quote = "'"); names(ph) <- gsub("'", "", names(ph)); ph[[1]] <- gsub("'", "", ph[[1]])
  want <- st$value[st$file == "aed_phyto_pars.csv" & st$name == "R_resp" & st$group %in% "cyano"]
  gv <- function(n) as.numeric(strsplit(sub(".*=\\s*", "", grep(paste0("^\\s*", n, "\\s*="), L, value = TRUE)[1]), ",")[[1]])
  kw <- st$value[st$name == "aed_alum/k_w"]
  stopifnot(abs(as.numeric(ph[ph[[1]] == "R_resp", "cyano"]) / want - 1) < 1e-6, length(kw) == 1, abs(gv("k_w")[1] / kw - 1) < 1e-6)
  cat(R$tag[i], "built; values checked\n")
}
