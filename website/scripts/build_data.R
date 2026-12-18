Sys.setenv(RENV_PROJECT = normalizePath(".."))
source("../renv/activate.R")

# Store and script are passed explicitly so CI never depends on _targets.yaml (on Dec 16
# 2026 it was rewritten with an absolute Windows store path, which on Linux created a new
# empty store under website/ and rebuilt every target on every run).
store <- "../_targets"
script <- "../_targets.R"

# GLM_VERSION is pinned in .github/workflows/publish.yaml ("latest" when run locally)
glm_version <- Sys.getenv("GLM_VERSION", "latest")
AEME::install_glm_aed(version = glm_version)

# Diagnostics for the log: hardware, workers and the restored targets store.
# (_targets.R prints the crew worker count itself when the pipeline starts.)
mem_gb <- tryCatch(as.numeric(system("awk '/MemTotal/ {print $2}' /proc/meminfo", intern = TRUE)) / 1024^2,
                   error = function(e) NA_real_)
message(sprintf("CI diagnostics: %d logical / %d physical cores, %.1f GB RAM",
                parallel::detectCores(logical = TRUE), parallel::detectCores(logical = FALSE), mem_gb))

# Run the pipeline and record whether it produced any new data, so the workflow only saves a
# new targets cache when something changed (the store is large).
store_hash <- function() {
  m <- tryCatch(targets::tar_meta(fields = "data", store = store), error = function(e) NULL)
  if (is.null(m) || !nrow(m)) return(stats::setNames(character(), character()))
  stats::setNames(m$data, m$name)
}
before <- store_hash()
message(sprintf("CI diagnostics: restored targets store %s has %d entries",
                normalizePath(store, mustWork = FALSE), length(before)))
# sync_onedrive_*() appends a line here for every folder/file it actually downloads (skips are
# logged too, but as "unchanged"), so we know whether the OneDrive data cache needs re-saving.
sync_log <- tempfile("onedrive_sync_", fileext = ".log")
Sys.setenv(ONEDRIVE_SYNC_LOG = sync_log)
# In CI, build only what the website uses (site_targets.R works it out from the pages) and drop
# everything else from the store, which keeps the cached store small and the run short. The CI store
# is CI's own, so nothing local is lost. SITE_TARGETS_ONLY=false builds the whole pipeline instead.
in_ci <- identical(Sys.getenv("CI"), "true")
site_only <- in_ci && !identical(tolower(Sys.getenv("SITE_TARGETS_ONLY")), "false")
site <- NULL
if (site_only) {
  source("scripts/site_targets.R")
  site <- tryCatch(site_targets(script, "."), error = function(e) e)
  if (inherits(site, "error")) {
    message("CI diagnostics: could not work out the site's targets, building everything: ",
            conditionMessage(site))
    site <- NULL
  } else {
    message(sprintf("CI diagnostics: website uses %d targets (%d read or written by pages); %d others are skipped",
                    length(site$need), length(site$roots), length(site$unneeded)))
  }
}
t0 <- Sys.time()
res <- tryCatch(
  if (is.null(site)) targets::tar_make(script = script, store = store)
  else targets::tar_make(names = tidyselect::any_of(!!site$need), script = script, store = store),
  error = function(e) e)
if (in_ci && !inherits(res, "error")) {
  # Objects of targets no longer in the CI pipeline (e.g. the local-only hourly scenario met) ...
  pr <- tryCatch(targets::tar_prune(script = script, store = store), error = function(e) e)
  if (inherits(pr, "error")) message("CI diagnostics: tar_prune failed: ", conditionMessage(pr))
  # ... and of targets the site does not use.
  if (!is.null(site) && length(site$unneeded)) {
    dl <- tryCatch(targets::tar_delete(names = tidyselect::any_of(!!site$unneeded), store = store),
                   error = function(e) e)
    if (inherits(dl, "error")) message("CI diagnostics: tar_delete failed: ", conditionMessage(dl))
  }
}
after <- store_hash()
changed <- !identical(before[sort(names(before))], after[sort(names(after))])
prog <- tryCatch(targets::tar_progress(store = store), error = function(e) NULL)
if (!is.null(prog)) {
  message("CI diagnostics: target outcomes this run: ",
          paste(names(table(prog$progress)), table(prog$progress), sep = " = ", collapse = ", "))
}
log_lines <- if (file.exists(sync_log)) readLines(sync_log, warn = FALSE) else character()
downloaded <- any(grepl("downloading", log_lines, fixed = TRUE))
message(sprintf("targets pipeline: %.1f min, store %s, OneDrive: %d downloaded / %d unchanged",
                as.numeric(difftime(Sys.time(), t0, units = "mins")),
                if (changed) "changed" else "unchanged",
                sum(grepl("downloading", log_lines, fixed = TRUE)),
                sum(grepl("unchanged", log_lines, fixed = TRUE))))
out <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(out)) {
  cat(sprintf("changed=%s\nonedrive_downloaded=%s\n", tolower(changed), tolower(downloaded)),
      file = out, append = TRUE)
}
# Outputs are written first so a failed run still saves what it built.
if (inherits(res, "error")) stop(res)
