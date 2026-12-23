# Pack the inputs of the transient climate runs into zip files (run on the computer with the targets store and the model runs).
#   Rscript calibration/transient/pack_inputs.R [--branches control,ACCESS-CM2_ssp370 | all] [--on s4l_ens01] [--off s4l_best_off]
#           [--members ensemble | none | s4l_ens01,s4l_ens02] [--glm-version 2026-12-18_zoop-fix] [--out calibration/transient/inputs]
# --on   calibrated run with alum on: its GLM folder is the model (namelists, parameters and forcing to June 2026)
# --off  the same set-up with alum off: its Puarenga and Utuhina inflows are the untreated ones the scenario dose is applied to
# --members  the parameter ensemble (default "ensemble" = every runs/s4l_ens<k>, built by calibration/rebuild_m29/79_build_ensemble.R from the
#        10 members chosen by 78_ensemble_select.R). Each member's glm4.nml and aed/ go to members/ens<k>/; its bcs/ must equal --on's.
#        "none" packs the --on folder alone (member "base").
# Reads only; nothing is rebuilt. Writes <out>/ (the bundle run_scenarios.R reads) and transient_inputs_*.zip next to it.
stopifnot(file.exists("calibration/transient/transient_lib.R")); source("calibration/transient/transient_lib.R"); options(width = 200)
for (p in c("targets", "zip")) if (!requireNamespace(p, quietly = TRUE)) stop("package ", p, " is needed")
args <- commandArgs(TRUE); opt <- function(k, d) { i <- match(paste0("--", k), args); if (is.na(i)) d else args[i + 1] }
runs <- "calibration/rebuild_m29/runs"; on <- opt("on", "s4l_ens01"); off <- opt("off", "s4l_best_off")
gd <- function(tag) { d <- if (dir.exists(tag)) tag else file.path(runs, tag, "LID11133_rotorua/glm_aed"); if (!file.exists(file.path(d, "glm4.nml"))) stop("no glm4.nml in ", d, ". If the runs are on another computer, copy this folder (output/ is not needed) or run this script there.", call. = FALSE); d }
A <- gd(on); B <- gd(off); out <- opt("out", "calibration/transient/inputs")
grid <- as.data.frame(targets::tar_read(transient_delta_grid)); id <- branch_id(grid$gcm, grid$scenario)
want <- opt("branches", "control,ACCESS-CM2_ssp370"); want <- if (want == "all") id else unique(c("control", strsplit(want, ",")[[1]]))
if (any(!want %in% id)) stop("unknown branch; known: ", paste(id, collapse = ", "))

# ---- the two model folders must differ in the dosed streams only
fa <- list.files(file.path(A, "bcs"), "[.]csv$"); fb <- list.files(file.path(B, "bcs"), "[.]csv$"); dosed <- paste0("inflow_", names(DOSED), ".csv")
if (!setequal(fa, fb)) stop("bcs/ of ", on, " and ", off, " hold different files: ", paste(union(setdiff(fa, fb), setdiff(fb, fa)), collapse = ", "))
md <- function(d, f) unname(tools::md5sum(file.path(d, "bcs", f))); inflows <- setdiff(grep("^inflow_", fa, value = TRUE), dosed)
dif <- inflows[md(A, inflows) != md(B, inflows)]
for (f in dif) { a <- read_inflow(file.path(A, "bcs", f)); b <- read_inflow(file.path(B, "bcs", f)); v <- setdiff(intersect(names(a), names(b)), "time"); i <- match(a$time, b$time); k <- !is.na(i) & a$time < BRANCH
  if (!all(k | a$time >= BRANCH) || max(abs(as.matrix(a[k, v]) - as.matrix(b[i[k], v]))) > 1e-4) stop(f, " differs between ", on, " and ", off, ": they are not the same set-up") }

# ---- ensemble members: same inflows and met as --on, own parameters (glm4.nml, aed/)
mem <- opt("members", "ensemble")
mem <- if (mem == "none") character() else if (mem == "ensemble") sort(grep("^s4l_ens[0-9]+$", list.dirs(runs, recursive = FALSE, full.names = FALSE), value = TRUE)) else strsplit(mem, ",")[[1]]
if (opt("members", "ensemble") == "ensemble" && !length(mem)) stop("no runs/s4l_ens<k> folders: run calibration/rebuild_m29/79_build_ensemble.R first")
MD <- stats::setNames(lapply(mem, gd), sub("^s4l_", "", mem))
keys <- function(d) { L <- readLines(file.path(d, "glm4.nml"), warn = FALSE); L[grepl("^\\s*(start|stop|dt|out_dir|max_layers|num_inflows|num_outlet|meteo_fl|inflow_fl|outflow_fl|nsave)\\s*=", L)] }
for (m in names(MD)) { d <- MD[[m]]
  if (!setequal(list.files(file.path(d, "bcs")), fa) || any(md(d, fa) != md(A, fa))) stop("member ", m, ": bcs/ differs from ", on, "; the ensemble must share its inflows and met")
  if (!identical(keys(d), keys(A))) stop("member ", m, ": glm4.nml differs from ", on, " in its set-up (dates, files or layers), not only its parameters") }
if (length(MD)) cat(length(MD), "member(s):", paste(names(MD), collapse = ", "), "\n")

# ---- calibrated MET_* factors (parameter table, file "met"): the folder's met carries them, so the scenario met must get them too;
# every member must have the same (they are not free in stage 4)
pa <- function(tag) { f <- file.path(runs, tag, "parameters_applied.csv"); if (!file.exists(f)) stop("no ", f, ": the met factors of ", tag, " are unknown")
  p <- utils::read.csv(f, stringsAsFactors = FALSE); p <- p[p$file == "met", ]; stats::setNames(p$value, p$name) }
met_factors <- pa(on); for (m in mem) if (!isTRUE(all.equal(pa(m)[names(met_factors)], met_factors))) stop("member ", m, " has other MET factors than ", on)
cat("MET factors:", paste(names(met_factors), signif(met_factors, 6), collapse = ", "), "\n")
# check: the factors reproduce the folder's met from the met target it was built from (era5_corrected_hourly, one year)
e <- as.data.frame(targets::tar_read(era5_corrected_hourly)); e <- e[format(e$Date, "%Y") == "2015", ]
x15 <- decode_met(encode_met(e)); for (k in names(met_factors)) x15[[MET_FACTOR_COL[[k]]]] <- x15[[MET_FACTOR_COL[[k]]]] * met_factors[[k]]
h15 <- read_glm_met(file.path(A, "bcs/meteo_glm.csv")); j <- match(x15$time, h15$time); if (mean(!is.na(j)) < 0.99) stop("the met target and the folder's met are not on the same clock")
dmax <- vapply(c("ShortWave", "LongWave", "AirTemp", "WindSpeed"), function(v) max(abs(x15[[v]] - h15[[v]][j]), na.rm = TRUE), 1)
cat("2015: met target x factors minus the folder's met, max abs.:", paste(names(dmax), signif(dmax, 3), collapse = ", "), "\n")
if (any(dmax > c(0.2, 0.2, 0.02, 0.01))) stop("the MET factors do not reproduce the folder's met file")

# ---- is the scenario met current? (scenario_transient_hourly_met never rebuilds by itself)
# 22 Dec 2026: longwave of the scenario series fixed (R/scenario_climate_workflow.R, .finalise_delta_met()); series built before it ran ~7 W/m2 low.
one <- function(v) if (is.data.frame(v)) v else v[[1]]
daily <- lapply(stats::setNames(match(unique(c(want, "nodelta")), id), unique(c(want, "nodelta"))), function(i) as.data.frame(one(targets::tar_read(scenario_transient_daily_met, branches = i))))
ym <- as.data.frame(targets::tar_read(transient_year_map)); base <- as.data.frame(targets::tar_read(era5_corrected_daily_baseline))
nd <- daily$nodelta; ref <- base[match(transient_source_dates(as.Date(format(nd$Date)), ym), as.Date(format(base$Date))), ]
lw <- mean(nd$MET_radlwd - ref$MET_radlwd); cat(sprintf("longwave of the no-change daily series minus ERA5: %.2f W/m2\n", lw))
fix_h <- c('targets::tar_invalidate("scenario_transient_hourly_met")', 'targets::tar_make(names = "scenario_transient_hourly_met")')
stale <- if (!is.finite(lw) || abs(lw) > 0.5) c('targets::tar_make(names = "scenario_transient_daily_met")', fix_h)   # the hourly series is built from the daily one

dir.create(out, recursive = TRUE, showWarnings = FALSE); if (length(list.files(out))) { if (!file.exists(file.path(out, "meta.rds"))) stop(out, " is not empty and is not an earlier bundle"); unlink(out, recursive = TRUE) }
dir.create(file.path(out, "met"), recursive = TRUE); dir.create(file.path(out, "model/bcs"), recursive = TRUE); dir.create(file.path(out, "untreated"))
for (b in want) {
  h <- as.data.frame(one(targets::tar_read(scenario_transient_hourly_met, branches = match(b, id)))); d <- daily[[b]]
  hd <- format(h$Date, "%Y-%m-%d"); dl <- mean(h$MET_radlwd) - mean(d$MET_radlwd); dt <- mean(h$MET_tmpair) - mean(d$MET_tmpair); rr <- sum(h$MET_pprain) / sum(d$MET_pprain)
  cat(sprintf("%s: hourly minus daily: longwave %.2f W/m2, air temperature %.2f degC; rain ratio %.3f\n", b, dl, dt, rr))
  if (abs(dl) > 1 || abs(dt) > 0.1 || abs(rr - 1) > 0.02) stale <- c(stale, fix_h)
  if (!setequal(unique(hd), format(d$Date, "%Y-%m-%d"))) stop(b, ": the hourly and daily series cover different days")
  saveRDS(encode_met(h), file.path(out, "met", paste0(b, ".rds")), compress = "xz")
}
if (length(stale)) { unlink(out, recursive = TRUE); stop("the scenario met in the targets store is out of date. Rebuild it, then run this script again:\n  ", paste(unique(stale), collapse = "\n  "), call. = FALSE) }

slim <- function(d) data.frame(Date = as.Date(format(d$Date)), MET_tmpair = d$MET_tmpair, MET_pprain = d$MET_pprain)
saveRDS(list(model_tag = on, untreated_tag = off, members = names(MD), member_runs = unname(mem), met_factors = met_factors, glm_version = opt("glm-version", "2026-12-18_zoop-fix"), packed = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
             year_map = ym, dosing = as.data.frame(targets::tar_read(alum_dosing)), daily = lapply(daily, slim)), file.path(out, "meta.rds"))
ok <- c(file.copy(setdiff(list.files(A, "[.]nml$", full.names = TRUE), character()), file.path(out, "model")),
        file.copy(file.path(A, "aed"), file.path(out, "model"), recursive = TRUE), file.copy(file.path(A, "bcs", fa), file.path(out, "model/bcs")),
        file.copy(file.path(B, "bcs", dosed), file.path(out, "untreated")))
mk <- list.files(file.path(A, "aed"), "^[.]zoop", all.files = TRUE); invisible(file.copy(file.path(A, "aed", mk), file.path(out, "model/aed"), overwrite = TRUE)); stopifnot(all(ok))
for (m in names(MD)) { dm <- file.path(out, "members", m, "aed"); dir.create(dm, recursive = TRUE)
  af <- list.files(file.path(MD[[m]], "aed"), all.files = TRUE, no.. = TRUE)
  stopifnot(file.copy(file.path(MD[[m]], "glm4.nml"), file.path(out, "members", m)), all(file.copy(file.path(MD[[m]], "aed", af), dm))) }

# ---- the runner's own checks, on this computer, before anything is uploaded
print(check_inputs(load_inputs(out, want)), row.names = FALSE, right = FALSE)
z <- function(name, files) { f <- file.path(normalizePath(dirname(out)), paste0("transient_inputs_", name, ".zip")); unlink(f); zip::zip(f, files, root = out, mode = "mirror", include_directories = FALSE); cat(sprintf("%s  %.1f MB\n", f, file.size(f) / 1e6)) }
z("model", c("meta.rds", "model", "untreated", if (length(MD)) "members")); for (b in want) z(paste0("met_", b), file.path("met", paste0(b, ".rds")))
