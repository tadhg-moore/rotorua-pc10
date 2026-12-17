# Versioned GLM-AED executables.
#
# OneDrive layout (rotorua-pc10/exe/):
#   <YYYY-MM-DD>_<label>/   one build: glm.exe + DLLs + BUILD_INFO.txt (source commits, sha256, notes). Never changed once uploaded.
#   builds.csv              the log: one row per build (version, date, glm_commit, libaed_water, libaed_dev, sha256, changes_results, notes)
#
# Which build a run uses (first match wins):
#   1. glm_exe(version = "2026-12-03_alum-diag")
#   2. env var GLM_EXE_VERSION (session override, e.g. to test a new build on a pinned job)
#   3. glm_exe(pin = "<dir>/GLM_EXE"): first line of a pin file kept next to a long job (calibration stage, scenario suite)
#   4. the newest build (folder names sort by date)
# Builds are cached in GLM_EXE_DIR (default: tools::R_user_dir("rotorua-pc10", "cache")/exe) and checked against their sha256.
# The newest build is taken from OneDrive when it can be reached, else from the cache (with a warning).
#
# Shell scripts:  EXE=$("$RS" -e 'source("R/glm_exe.R"); cat(glm_exe(pin = "calibration/dsst/GLM_EXE"))')
# New build:      add_glm_build("path/to/build", "zoop-fix", notes = "...", changes_results = TRUE)

glm_exe_od_root <- "rotorua-pc10/exe"

glm_exe_dir <- function() {
  d <- Sys.getenv("GLM_EXE_DIR", file.path(tools::R_user_dir("rotorua-pc10", "cache"), "exe"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  normalizePath(d, winslash = "/")
}

glm_exe_sha256 <- function(file) digest::digest(file, algo = "sha256", file = TRUE)

glm_exe_od <- function() {
  if (!exists("get_onedrive_session", mode = "function")) source(here::here("R", "sync_aeme_onedrive.R"))
  get_onedrive_session()
}

#' The build log (builds.csv) from OneDrive, refreshed into the cache; falls back to the cached copy offline.
glm_builds <- function(refresh = TRUE) {
  local <- file.path(glm_exe_dir(), "builds.csv")
  if (refresh) {
    err <- tryCatch({ glm_exe_od()$download_file(paste0(glm_exe_od_root, "/builds.csv"), dest = local, overwrite = TRUE); NULL },
                    error = function(e) conditionMessage(e))
    if (!is.null(err)) {
      if (!file.exists(local)) stop("Cannot get ", glm_exe_od_root, "/builds.csv from OneDrive (", err, ") and no cached copy in ", glm_exe_dir())
      warning("Could not refresh builds.csv from OneDrive (", err, "): using the cached copy ", local, call. = FALSE)
    }
  }
  utils::read.csv(local, stringsAsFactors = FALSE, colClasses = "character")
}

#' Resolve, fetch and verify a GLM-AED build; sets options(AEME.glm_exec) and returns the glm.exe path
#' (attributes: version, sha256). See the header for the order in which the build is chosen.
glm_exe <- function(version = NULL, pin = NULL, set_option = TRUE, quiet = FALSE) {
  src <- "argument"
  if (is.null(version) && nzchar(Sys.getenv("GLM_EXE_VERSION"))) { version <- Sys.getenv("GLM_EXE_VERSION"); src <- "GLM_EXE_VERSION" }
  if (is.null(version) && !is.null(pin) && file.exists(pin)) { version <- trimws(readLines(pin, n = 1, warn = FALSE)); src <- paste("pin", pin) }
  b <- glm_builds()
  if (is.null(version)) { version <- max(b$version); src <- "newest" }
  row <- b[b$version == version, , drop = FALSE]
  if (nrow(row) != 1) stop("GLM build '", version, "' is not in builds.csv. Known: ", paste(b$version, collapse = ", "))

  dest <- file.path(glm_exe_dir(), version); exe <- file.path(dest, "glm.exe")
  if (!file.exists(exe) || glm_exe_sha256(exe) != row$sha256) {
    if (!quiet) message("Downloading GLM build ", version)
    unlink(dest, recursive = TRUE)
    glm_exe_od()$download_folder(paste0(glm_exe_od_root, "/", version), dest = dest, overwrite = TRUE, recursive = TRUE, parallel = FALSE)
  }
  sha <- glm_exe_sha256(exe)
  if (sha != row$sha256) stop("sha256 of ", exe, " (", sha, ") does not match builds.csv (", row$sha256, ")")
  if (set_option) options(AEME.glm_exec = exe)
  if (!quiet) message("GLM build ", version, " (", src, "): ", exe)
  structure(exe, version = version, sha256 = sha)
}

#' One-line description of a resolved build, for run metadata / logs.
glm_exe_info <- function(exe = glm_exe(quiet = TRUE, set_option = FALSE)) {
  list(version = attr(exe, "version"), sha256 = attr(exe, "sha256"), path = as.character(exe))
}

#' Add a new build to the log: copies `src_dir` (glm.exe + DLLs, optional BUILD_INFO.txt) to OneDrive as
#' rotorua-pc10/exe/<date>_<label>/, adds the sha256 to BUILD_INFO.txt and appends a row to builds.csv.
#' Refuses to overwrite an existing version.
add_glm_build <- function(src_dir, label, notes, changes_results = NA, date = Sys.Date(),
                          glm_commit = "", libaed_water = "", libaed_dev = "") {
  exe <- file.path(src_dir, "glm.exe"); stopifnot(file.exists(exe), grepl("^[A-Za-z0-9.+-]+$", label))
  version <- paste0(format(as.Date(date)), "_", label)
  b <- tryCatch(glm_builds(), error = function(e) {   # first build: no log yet
    data.frame(version = character(), date = character(), glm_commit = character(), libaed_water = character(),
               libaed_dev = character(), sha256 = character(), changes_results = character(), notes = character())
  })
  if (version %in% b$version) stop(version, " already exists; builds are never replaced: use a new label")
  sha <- glm_exe_sha256(exe)
  if (sha %in% b$sha256) stop("this glm.exe is already logged as ", b$version[b$sha256 == sha])

  stage <- file.path(tempdir(), version); unlink(stage, recursive = TRUE); dir.create(stage)
  file.copy(list.files(src_dir, full.names = TRUE), stage, recursive = TRUE)
  info <- file.path(stage, "BUILD_INFO.txt"); old <- if (file.exists(info)) readLines(info) else character()
  writeLines(c(old, paste0("version:      ", version), paste0("sha256:       ", sha), paste0("notes:        ", notes)), info)

  od <- glm_exe_od()
  for (f in list.files(stage, recursive = TRUE)) od$upload_file(file.path(stage, f), dest = paste0(glm_exe_od_root, "/", version, "/", f))
  b <- rbind(b, data.frame(version = version, date = format(as.Date(date)), glm_commit = glm_commit, libaed_water = libaed_water,
                           libaed_dev = libaed_dev, sha256 = sha, changes_results = as.character(changes_results), notes = notes))
  local <- file.path(glm_exe_dir(), "builds.csv")
  utils::write.csv(b, local, row.names = FALSE)
  od$upload_file(local, dest = paste0(glm_exe_od_root, "/builds.csv"))
  message("Added GLM build ", version)
  invisible(version)
}
