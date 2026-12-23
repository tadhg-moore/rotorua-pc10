# Package finished transient runs for storage: open formats, checksums and a record of what made them.
#   Rscript --vanilla calibration/transient/collect_runs.R --inputs <dir> --out <runs> --to <archive dir> --name <run set, e.g. s4l_pilot_20261224>
#           --commit <git commit the runs were made from> [--with-glm-tables]
# Writes <to>/<name>/:
#   MANIFEST.json   code commit (checked against the hash stored with every run), GLM build and its source commits, package lock, R version, runs
#   SHA256SUMS      every file of the archive (check with: sha256sum -c SHA256SUMS)
#   inputs.csv      SHA-256 of every input file
#   annual.csv.gz   all runs, one row per hydrological year
#   *.csv           scenario_minus_control and the ensemble tables
#   daily_<member>_<alum>.tar  one CSV (gzip) per run, 6 significant digits, and its info_<run>.json
#   glm_tables_<member>_<alum>.tar  only with --with-glm-tables: GLM's own lake and mass-balance tables (three quarters of the size; a rerun makes them again)
stopifnot(file.exists("calibration/transient/transient_lib.R")); a <- commandArgs(TRUE)
opt <- function(k, d = NULL) { i <- match(paste0("--", k), a); if (!is.na(i)) a[i + 1] else if (is.null(d)) stop("--", k, " is needed") else d }
inputs <- opt("inputs"); out <- opt("out"); name <- opt("name"); commit <- opt("commit"); to <- file.path(opt("to"), name)
if (dir.exists(to)) stop(to, " exists: an archive is never overwritten; use another --name")
sha <- function(f) vapply(f, function(g) digest::digest(g, algo = "sha256", file = TRUE), "", USE.NAMES = FALSE)
git <- function(...) { r <- system2("git", c(...), stdout = TRUE); if (length(attr(r, "status"))) stop("git ", paste(..., collapse = " "), " failed"); r }

# ---- the runs must be one set, made by the code of `commit`
kf <- list.files(out, "^key_.*[.]rds$", full.names = TRUE); if (!length(kf)) stop("no finished runs in ", out)
K <- lapply(kf, readRDS); id <- sub("^key_(.*)[.]rds$", "\\1", basename(kf)); shared <- c("stop", "max_layers", "start", "exe_sha256", "loads", "model", "code")
if (length(unique(lapply(K, `[`, shared))) != 1) stop("the runs in ", out, " differ in code, inputs, GLM build or settings: not one set")
code <- c("calibration/transient/transient_lib.R", file.path("R", c("build_alum_scenarios.R", "stream_temperature.R", "calc_alum_inflow.R", "transient_metrics.R")))   # as in run_scenarios.R
commit <- git("rev-parse", commit); tmp <- tempfile(fileext = rep(".R", length(code))); for (i in seq_along(code)) system2("git", c("show", paste0(commit, ":", code[i])), stdout = tmp[i])
if (!identical(digest::digest(unname(tools::md5sum(tmp))), K[[1]]$code)) stop("the code of commit ", commit, " is not the code these runs were made with")

dir.create(to, recursive = TRUE); meta <- readRDS(file.path(inputs, "meta.rds"))
fi <- list.files(inputs, recursive = TRUE, all.files = TRUE); utils::write.csv(data.frame(file = fi, bytes = file.size(file.path(inputs, fi)), sha256 = sha(file.path(inputs, fi))), file.path(to, "inputs.csv"), row.names = FALSE)
A <- do.call(rbind, lapply(file.path(out, paste0("annual_", id, ".csv")), utils::read.csv)); g <- gzfile(file.path(to, "annual.csv.gz"), "w"); utils::write.csv(A, g, row.names = FALSE); close(g)
tb <- list.files(out, "^(scenario_minus_control|ensemble_.*)[.]csv$", full.names = TRUE); stopifnot(file.copy(tb, to))

mem <- vapply(K, `[[`, "", "member"); dose <- vapply(K, `[[`, "", "alum"); w <- tempfile("collect_"); dir.create(w); top <- normalizePath(to)
tarball <- function(nm, dir) { wd <- setwd(dir); on.exit(setwd(wd)); if (system2("tar", c("--sort=name", "--mtime=2026-01-01", "--owner=0", "--group=0", "--numeric-owner", "-cf", shQuote(file.path(top, nm)), "."))) stop("tar failed") }
for (m in unique(mem)) for (al in sort(unique(dose[mem == m]))) { ma <- paste0(m, "_", al); d <- file.path(w, ma); dir.create(d); ids <- id[mem == m & dose == al]
  ok <- parallel::mclapply(ids, function(i) { x <- readRDS(file.path(out, paste0("daily_", i, ".rds"))); n <- vapply(x, is.numeric, NA) & names(x) != "wy"; x[n] <- lapply(x[n], signif, 6)
    f <- file.path(d, paste0("daily_", i, ".csv")); utils::write.csv(x, f, row.names = FALSE, quote = FALSE); system2("gzip", c("-n", shQuote(f))) == 0 }, mc.cores = as.integer(opt("jobs", "2")))
  stopifnot(vapply(ok, isTRUE, NA), file.copy(file.path(out, paste0("info_", ids, ".json")), d)); tarball(paste0("daily_", ma, ".tar"), d)
  if ("--with-glm-tables" %in% a) { e <- file.path(w, paste0(ma, "_glm")); dir.create(e); stopifnot(file.copy(file.path(out, c(paste0("lake_", ids, ".csv.gz"), paste0("mass_balance_", ids, ".csv.gz"))), e)); tarball(paste0("glm_tables_", ma, ".tar"), e) } }
unlink(w, recursive = TRUE)

q <- function(x) paste0('"', gsub('(["\\\\])', "\\\\\\1", x), '"'); arr <- function(x) paste0("[", paste(q(x), collapse = ", "), "]")
src <- utils::read.csv("calibration/transient/glm_sources.csv", stringsAsFactors = FALSE); src <- src[src$glm_version == meta$glm_version, ]; if (!nrow(src)) stop("glm_sources.csv has no entry for GLM build ", meta$glm_version)
M <- c(run_set = q(name), made = q(format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")), repository = q("https://github.com/tadhg-moore/rotorua-pc10"), code_commit = q(commit),
  code_commit_verified = "true", glm_version = q(meta$glm_version), glm_exe_sha256 = q(K[[1]]$exe_sha256),
  glm_sources = paste0("[\n", paste0("    {", vapply(seq_len(nrow(src)), function(i) paste0(q(names(src)[-1]), ": ", q(unlist(src[i, -1])), collapse = ", "), ""), "}", collapse = ",\n"), "\n  ]"),
  r_version = q(R.version.string), package_lock_sha256 = q(sha("calibration/transient/environment-linux-64.lock")), inputs_packed = q(meta$packed),
  settings = paste0("{", paste0(q(c("stop", "max_layers", "loads")), ": ", q(unlist(K[[1]][c("stop", "max_layers", "loads")])), collapse = ", "), "}"),
  members = arr(unique(mem)), branches = arr(unique(vapply(K, `[[`, "", "branch"))), alum = arr(unique(vapply(K, `[[`, "", "alum"))), n_runs = length(id), runs = arr(id))
writeLines(paste0("{\n", paste0("  ", q(names(M)), ": ", M, collapse = ",\n"), "\n}"), file.path(to, "MANIFEST.json"))
f <- list.files(to); writeLines(paste0(sha(file.path(to, f)), "  ", f), file.path(to, "SHA256SUMS"))
cat(sprintf("%s: %d runs, %.0f MB\n", to, length(id), sum(file.size(list.files(to, full.names = TRUE))) / 1e6))
