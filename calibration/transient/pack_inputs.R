# Pack the inputs of the transient climate runs into zip files (run on the computer with the targets store and the model runs).
#   Rscript calibration/transient/pack_inputs.R [--branches control,ACCESS-CM2_ssp370 | all] [--on s3l_log224] [--off s2l_log224_to2026]
#           [--glm-version 2026-12-18_zoop-fix] [--out calibration/transient/inputs]
# --on   calibrated run with alum on: its GLM folder is the model (namelists, parameters and forcing to June 2026)
# --off  the same member with alum off: its Puarenga and Utuhina inflows are the untreated ones the scenario dose is applied to
# Reads only; nothing is rebuilt. Writes <out>/ (the bundle run_scenarios.R reads) and transient_inputs_*.zip next to it.
stopifnot(file.exists("calibration/transient/transient_lib.R")); source("calibration/transient/transient_lib.R"); options(width = 200)
for (p in c("targets", "zip")) if (!requireNamespace(p, quietly = TRUE)) stop("package ", p, " is needed")
args <- commandArgs(TRUE); opt <- function(k, d) { i <- match(paste0("--", k), args); if (is.na(i)) d else args[i + 1] }
runs <- "calibration/rebuild_m29/runs"; on <- opt("on", "s3l_log224"); off <- opt("off", "s2l_log224_to2026")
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
saveRDS(list(model_tag = on, untreated_tag = off, glm_version = opt("glm-version", "2026-12-18_zoop-fix"), packed = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
             year_map = ym, dosing = as.data.frame(targets::tar_read(alum_dosing)), daily = lapply(daily, slim)), file.path(out, "meta.rds"))
ok <- c(file.copy(setdiff(list.files(A, "[.]nml$", full.names = TRUE), character()), file.path(out, "model")),
        file.copy(file.path(A, "aed"), file.path(out, "model"), recursive = TRUE), file.copy(file.path(A, "bcs", fa), file.path(out, "model/bcs")),
        file.copy(file.path(B, "bcs", dosed), file.path(out, "untreated")))
mk <- list.files(file.path(A, "aed"), "^[.]zoop", all.files = TRUE); invisible(file.copy(file.path(A, "aed", mk), file.path(out, "model/aed"), overwrite = TRUE)); stopifnot(all(ok))

# ---- the runner's own checks, on this computer, before anything is uploaded
print(check_inputs(load_inputs(out, want)), row.names = FALSE, right = FALSE)
z <- function(name, files) { f <- file.path(normalizePath(dirname(out)), paste0("transient_inputs_", name, ".zip")); unlink(f); zip::zip(f, files, root = out, mode = "mirror", include_directories = FALSE); cat(sprintf("%s  %.1f MB\n", f, file.size(f) / 1e6)) }
z("model", c("meta.rds", "model", "untreated")); for (b in want) z(paste0("met_", b), file.path("met", paste0(b, ".rds")))
