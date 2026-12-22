# Alum-off forward run of a stage 2 member to June 2026, the same length as its alum-on run (Dec 23; user: "Why does the alum-off
# simulation end in 2022? Can you run it ... until June 2026"). Stage 2 runs stop in June 2022 because the stage 2 objective does not use
# later years (42_s2f_results.R build). This builds the same run as 42_ (04_build_runs.R, alum off, rain as inflow, deposition, measured
# stream Si, zooplankton off) but stopping 2026-06-29. Only the build; run it with bash calibration/rebuild_m29/05_run.sh <tag>.
#   Rscript calibration/rebuild_m29/61_alum_off_to2026.R [par=pest_s2/par_s2k_log243.csv] [tag=s2k_log243_to2026]
.libPaths(c(.libPaths(), "C:/Users/tadhg/AppData/Local/R/win-library/4.6"))
OUT <- "calibration/rebuild_m29"
a <- commandArgs(TRUE); par <- if (length(a) >= 1) a[1] else "pest_s2/par_s2k_log243.csv"; tag <- if (length(a) >= 2) a[2] else "s2k_log243_to2026"
R <- data.frame(tag = tag, par = par, met = "era5_corrected_hourly", rain = "inflow", dep = TRUE, alum = FALSE,
                start = "1988-07-10", stop = "2026-06-29", subm = TRUE, clock = "local")
rf <- file.path(OUT, "runs", paste0(tag, "_runs.csv")); write.csv(R, rf, row.names = FALSE)
unlink(file.path(OUT, "runs", tag), recursive = TRUE)
Sys.setenv(RB_RUNS = rf, RB_SAVE_AEME = "", RB_NSAVE = "", RB_SI_MEASURED = "1")
rc <- system2(file.path(R.home("bin"), "Rscript.exe"), c("--vanilla", file.path(OUT, "04_build_runs.R"), tag)); stopifnot(rc == 0)
g <- file.path(OUT, "runs", tag, "LID11133_rotorua/glm_aed"); f <- file.path(g, "aed/aed.nml"); L <- readLines(f)
i <- grep("^\\s*models\\s*=", L); stopifnot(length(i) == 1); L[i] <- sub(",?'aed_zooplankton'", "", L[i])
j <- grep("^\\s*silica_reactant_variable\\s*=", L); stopifnot(length(j) == 1); L[j] <- "   silica_reactant_variable = ''"
stopifnot(all(read.csv(file.path(g, "bcs/inflow_Puarenga.csv"))$SIL_rsi > 1000))
writeLines(L, f)
writeLines("aed_zooplankton is off in stage 2f: thetas unused", file.path(g, "aed/.zoop_theta_new"))
cat(tag, "built:", trimws(L[i]), "\n")
