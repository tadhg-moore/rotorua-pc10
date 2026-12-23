# Is this platform's GLM the same model as the one calibrated? Compares the historical years (HY1990-2026, identical in every run) of a
# run made here with the same run made on Windows with the calibration's build (reference/annual_<run>.csv, shipped as
# transient_inputs_reference.zip: run_scenarios.R --members ens01 --branches control --alum D1 --stop 2027-06-30 on Windows).
#   Rscript --vanilla calibration/transient/compare_reference.R --inputs <dir> [--out calibration/transient/runs] [--run ens01_control_D1]
# Exit status 1 when a period mean differs by more than its tolerance.
#
# Tolerances: GLM-AED is chaotic in its bottom-water terms. Multiplying every parameter by 1 + 1e-9 (24 Dec 2026, stage 4 member) changed
# single years by up to 32 anoxic days, 17 stratified days and 3 mg/m3 TP, but the HY1990-2026 means by only: surface temperature
# 0.0003 degC, bottom 0.0004, stratified days 1.2, anoxic days 0.9, TP 0.18 %, TN 0.43 %, DRP 0.8 %, chl-a 0.27 %, Secchi 0.19 %, TLI4 0.005.
# A different compiler is a perturbation of that kind, so the period means are compared, with about 5 times that noise as the tolerance.
# Single years are not compared (and must never be interpreted in the scenarios either).
source("calibration/transient/transient_lib.R"); options(width = 200)
args <- commandArgs(TRUE); opt <- function(k, d) { i <- match(paste0("--", k), args); if (is.na(i)) d else args[i + 1] }
inputs <- opt("inputs", NULL); if (is.null(inputs)) stop("--inputs is needed")
out <- opt("out", "calibration/transient/runs"); run <- opt("run", "ens01_control_D1")
rf <- file.path(inputs, "reference", paste0("annual_", run, ".csv")); cf <- file.path(out, paste0("annual_", run, ".csv"))
for (f in c(rf, cf)) if (!file.exists(f)) stop("missing ", f)
a <- utils::read.csv(rf); b <- utils::read.csv(cf); yrs <- 1990:2026
if (!all(yrs %in% a$hy) || !all(yrs %in% b$hy)) stop("both runs must cover HY", min(yrs), "-", max(yrs))
a <- a[a$hy %in% yrs, ]; b <- b[match(a$hy, b$hy), ]
TOL <- utils::read.csv(stringsAsFactors = FALSE, text = '
variable,abs,rel
level,0.001,
temp_surf,0.01,
temp_bot,0.01,
strat_days,6,
anoxic_days,5,
oxy_bot,0.02,
tp,,0.01
tn,,0.02
drp,,0.04
chla,,0.015
secchi,,0.01
tli3,0.03,
tli4,0.025,
')
r <- data.frame(variable = TOL$variable, reference = colMeans(a[TOL$variable]), this_platform = colMeans(b[TOL$variable]))
r$difference <- r$this_platform - r$reference
r$tolerance <- ifelse(is.na(TOL$abs), TOL$rel * abs(r$reference), TOL$abs)
r$ok <- abs(r$difference) <= r$tolerance
r$max_single_year <- apply(abs(b[TOL$variable] - a[TOL$variable]), 2, max)
cat(sprintf("%s: HY%d-%d means, this platform minus the Windows reference (%s)\n", run, min(yrs), max(yrs), rf))
print(r, digits = 4, row.names = FALSE)
cat(if (all(r$ok)) "PASS: within the noise of the model; results are comparable with the calibration\n" else
  paste("FAIL:", sum(!r$ok), "period mean(s) outside tolerance; stop and report (the build or the inputs differ)\n"))
quit(status = as.integer(!all(r$ok)))
