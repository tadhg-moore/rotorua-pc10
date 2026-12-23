# Transient climate runs of the calibrated GLM-AED folder (see README.md in this folder).
#   Rscript --vanilla calibration/transient/run_scenarios.R --inputs <dir> [--branches control,ACCESS-CM2_ssp370 | all] [--alum D0,D1]
#           [--members all | ens01,ens02 | base] [--loads present | source]
#           [--out calibration/transient/runs] [--jobs 3] [--stop 2084-06-30] [--exe <glm>] [--max-layers 100] [--check-only] [--keep-nc]
# Without --exe the build comes from R/glm_exe.R (OneDrive), using the version named in the inputs.
# GLM_LIB_PATH: folder of shared libraries for GLM only (setup_linux.sh prints it).
# Finished runs are skipped, so the command can simply be repeated. Results: daily_<run>.rds, annual_<run>.csv, lake_<run>.csv.gz,
# mass_balance_<run>.csv.gz and info_<run>.json per run, and scenario_minus_control.csv.
stopifnot(file.exists("calibration/transient/transient_lib.R")); source("calibration/transient/transient_lib.R"); options(width = 200)
args <- commandArgs(TRUE)
opt <- function(k, default = NULL) { i <- match(paste0("--", k), args); if (is.na(i)) default else { if (i == length(args)) stop("--", k, " needs a value"); args[i + 1] } }
flag <- function(k) paste0("--", k) %in% args
known <- paste0("--", c("inputs", "branches", "alum", "out", "jobs", "stop", "start", "exe", "max-layers", "check-only", "keep-nc", "members", "loads")); bad <- setdiff(grep("^--", args, value = TRUE), known)
if (length(bad)) stop("unknown option ", paste(bad, collapse = ", "))
inputs <- normalizePath(opt("inputs") %||% stop("--inputs is needed"), mustWork = TRUE); out <- opt("out", "calibration/transient/runs")
dir.create(file.path(out, "work"), recursive = TRUE, showWarnings = FALSE); out <- normalizePath(out)
branches <- opt("branches", "control,ACCESS-CM2_ssp370")
branches <- if (branches == "all") sub("[.]rds$", "", list.files(file.path(inputs, "met"), "[.]rds$")) else strsplit(branches, ",")[[1]]
alum <- strsplit(opt("alum", "D0,D1"), ",")[[1]]; stopifnot(alum %in% names(ALUM_FUTURE_SCENARIOS))
x <- load_inputs(inputs, branches)
# parameter ensemble (members/ in the bundle, pack_inputs.R --members): every member runs every branch and alum scenario
members <- opt("members", "all"); have <- bundle_members(inputs)
members <- if (members == "all") have else strsplit(members, ",")[[1]]
if (any(!members %in% c(have, "base"))) stop("unknown member(s) ", paste(setdiff(members, c(have, "base")), collapse = ", "), "; the bundle has ", paste(have, collapse = ", "))
loads <- match.arg(opt("loads", "present"), LOADS)
cat(sprintf("%d member(s): %s; loads: %s\n", length(members), paste(members, collapse = ", "), loads))
# output.nc stores max_layers values per variable and day whatever the lake uses (at most 44 of 300 in the calibrated set-up). 100 gave byte-identical
# lake.csv, mass_balance.csv and WQ csv files over 1976-2025 in a third of the disk and two thirds of the time (23 Dec 2026).
layers <- min(as.integer(opt("max-layers", "100")), as.integer(nml_get(x$nml, "max_layers")))
end <- as.Date(opt("stop", format(max(transient_map_dates(x$year_map)))))
chk <- check_inputs(x); print(chk, row.names = FALSE, right = FALSE)
if (flag("check-only")) quit(status = 0)

exe <- opt("exe"); if (is.null(exe)) { source("R/glm_exe.R"); exe <- as.character(glm_exe(x$glm_version)) }
exe <- normalizePath(exe, mustWork = TRUE); sha <- digest::digest(exe, algo = "sha256", file = TRUE)
env <- if (nzchar(Sys.getenv("GLM_LIB_PATH"))) paste0("LD_LIBRARY_PATH=", Sys.getenv("GLM_LIB_PATH"))
md5 <- function(f) digest::digest(unname(tools::md5sum(f)))
# what every run of a comparison must share, then what is particular to one run: a run is repeated when either changes
common <- list(stop = format(end), max_layers = layers, start = opt("start", ""), exe_sha256 = sha, loads = loads,
  model = md5(c(file.path(inputs, c("meta.rds", "model/glm4.nml", "met/control.rds")), list.files(file.path(inputs, c("model/aed", "model/bcs", "untreated")), full.names = TRUE))),
  code = md5(c("calibration/transient/transient_lib.R", file.path("R", c("build_alum_scenarios.R", "stream_temperature.R", "calc_alum_inflow.R", "transient_metrics.R")))))
mfiles <- function(m) if (identical(m, "base")) character() else list.files(member_dir(inputs, m), recursive = TRUE, all.files = TRUE, full.names = TRUE)
key <- function(m, b, al) c(list(member = m, member_files = if (identical(m, "base")) "" else md5(mfiles(m)), branch = b, alum = al,
                               met = md5(file.path(inputs, "met", paste0(b, ".rds")))), common)
json <- function(l) paste0("{\n", paste0('  "', names(l), '": "', unlist(l), '"', collapse = ",\n"), "\n}")

G <- expand.grid(alum = alum, branch = branches, member = members, stringsAsFactors = FALSE); G$id <- paste(G$member, G$branch, G$alum, sep = "_")
G$done <- vapply(seq_len(nrow(G)), function(i) { f <- file.path(out, paste0("key_", G$id[i], ".rds")); file.exists(f) && identical(readRDS(f), key(G$member[i], G$branch[i], G$alum[i])) }, NA)
if (any(G$done)) cat("already finished:", paste(G$id[G$done], collapse = ", "), "\n")
Q <- G[!G$done, ]

# Concurrency: output.nc is about 1.4 kB per layer and simulated day, and is deleted after the summary. Only 60 % of what df reports is used:
# cloud containers can stop writing well before df reaches zero.
sim_days <- as.numeric(end - as.Date(gsub("'", "", substr(opt("start", nml_get(x$nml, "start")), 1, 11)))); gb <- 1.45e-6 * layers * sim_days + 0.3
free <- as.numeric(strsplit(trimws(utils::tail(system2("df", c("-Pk", shQuote(out)), stdout = TRUE), 1)), "\\s+")[[1]][4]) / 1024^2 * 0.6
jobs <- min(as.integer(opt("jobs", "3")), floor(free / gb))
if (flag("keep-nc") && nrow(Q) * gb > free) stop(sprintf("--keep-nc needs %.0f GB for these runs; %.0f GB can be used", nrow(Q) * gb, free))
if (nrow(Q) && jobs < 1) stop(sprintf("a run needs about %.0f GB of disk; %.0f GB can be used", gb, free))
cat(sprintf("%d run(s), %d at a time (%.0f GB each, %.0f GB can be used)\n", nrow(Q), jobs, gb, free))

one <- function(i) {
  id <- Q$id[i]; b <- Q$branch[i]; al <- Q$alum[i]; mem <- Q$member[i]; dir <- file.path(out, "work", id); t0 <- Sys.time()
  pidf <- file.path(dir, "pid")                                  # a run must never be started twice at once
  if (file.exists(pidf) && dir.exists(file.path("/proc", readLines(pidf)))) stop(id, " is already running (pid ", readLines(pidf), ")")
  unlink(dir, recursive = TRUE); dir.create(dir); writeLines(as.character(Sys.getpid()), pidf)
  on.exit(unlink(file.path(dir, "output"), recursive = TRUE))   # a failed run keeps its log, not its output
  gap <- build_run(x, b, al, dir, end, opt("start"), layers, member = mem, loads = loads)
  theta <- prepare_zoop_theta(dir, exe)
  wd <- setwd(dir); on.exit(setwd(wd), add = TRUE, after = FALSE); t1 <- Sys.time()
  rc <- suppressWarnings(system2(exe, "glm4.nml", stdout = "glm.log", stderr = "glm.log", env = env)); t2 <- Sys.time()
  log <- readLines("glm.log", warn = FALSE); bad <- grep("^ *Error|No space left", log, value = TRUE, useBytes = TRUE)
  if (length(bad)) stop("GLM reported '", trimws(bad[1]), "' (", length(bad), " such lines), see ", file.path(dir, "glm.log"))   # GLM goes on after a write error and exits 0
  if (rc != 0 || !any(grepl("Model Run Complete", log, useBytes = TRUE))) stop("GLM failed (exit ", rc, if (rc == 127) "; a library is missing: set GLM_LIB_PATH, see setup_linux.sh", "), see ", file.path(dir, "glm.log"))
  d <- daily_summary("output/output.nc", layers, light_coefs("."))
  if (max(d$Date) < end - 1) stop(id, ": output ends ", max(d$Date), ", expected ", end)
  a <- cbind(member = mem, branch = b, alum = al, annual_summary(d))
  saveRDS(d, file.path(out, paste0("daily_", id, ".rds"))); utils::write.csv(a, file.path(out, paste0("annual_", id, ".csv")), row.names = FALSE)
  for (f in c("lake", "mass_balance")) if (file.exists(file.path("output", paste0(f, ".csv")))) { g <- gzfile(file.path(out, paste0(f, "_", id, ".csv.gz")), "w"); writeLines(readLines(file.path("output", paste0(f, ".csv"))), g); close(g) }
  k <- key(mem, b, al)
  writeLines(json(c(k, list(model_run = x$model_tag, glm_version = x$glm_version, delivery = paste0("T1 (source-year flows; loads ", loads, "; in-lake climate effect only)"), gap_days_filled = gap, theta = theta,
                            glm_minutes = round(as.numeric(t2 - t1, units = "mins"), 1), total_minutes = round(as.numeric(Sys.time() - t0, units = "mins"), 1), finished = format(Sys.time(), "%Y-%m-%d %H:%M %Z")))), file.path(out, paste0("info_", id, ".json")))
  setwd(wd); on.exit(); if (!flag("keep-nc")) unlink(dir, recursive = TRUE)
  saveRDS(k, file.path(out, paste0("key_", id, ".rds")))          # last: marks the run as finished
  cat(sprintf("%s done: GLM %.1f min, total %.1f min\n", id, as.numeric(t2 - t1, units = "mins"), as.numeric(Sys.time() - t0, units = "mins"))); TRUE
}
r <- if (nrow(Q)) parallel::mclapply(seq_len(nrow(Q)), function(i) tryCatch(one(i), error = function(e) { m <- conditionMessage(e); cat("FAILED", Q$id[i], "-", m, "\n"); m }), mc.cores = jobs, mc.preschedule = FALSE)
ok <- vapply(r, isTRUE, NA); if (any(!ok)) cat(sum(!ok), "run(s) not finished:", paste(Q$id[!ok], collapse = ", "), "- run the command again to repeat them\n")
same <- Filter(function(f) identical(readRDS(f)[names(common)], common), list.files(out, "^key_.*[.]rds$", full.names = TRUE))
fa <- sub("[.]rds$", ".csv", file.path(out, sub("^key_", "annual_", basename(same)))); fm <- vapply(same, function(f) readRDS(f)$member, "")
s <- do.call(rbind, lapply(unique(fm), function(m) { r <- scenario_minus_control(fa[fm == m]); if (!is.null(r)) cbind(member = m, r) }))
if (!is.null(s)) { utils::write.csv(s, file.path(out, "scenario_minus_control.csv"), row.names = FALSE); cat("wrote scenario_minus_control.csv\n")
  e <- ensemble_summary(out); if (!is.null(e)) cat("wrote", paste(names(e), collapse = ", "), "\n") }
quit(status = as.integer(any(!ok)))
