# Versioned GLM-AED executables.
#
# OneDrive layout (rotorua-pc10/exe/):
#   <YYYY-MM-DD>_<label>/   one build: glm.exe + DLLs + BUILD_INFO.txt (source commits, sha256, notes). Never changed once uploaded.
#   builds.csv              the log: one row per build (version, date, glm_commit, libaed_water, libaed_dev, sha256, changes_results, notes)
#
# Linux builds have the same layout one level down, with their own log:
#   linux/<version>/        glm (+ any bundled .so files) + BUILD_INFO.txt
#   linux/builds.csv
# A Linux build of the same source commits takes the SAME version name as the Windows build, so one pin (GLM_EXE file,
# metadata.json glm_exe_version) works on both. The platform is detected; the Windows files and log are untouched by Linux builds.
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
# Linux build of an existing version (can be uploaded from either platform; use the Windows build's date and label, and give the commits):
#   add_glm_build("path/to/linux/build", "zoop-fix", date = "2026-12-18", notes = "...", glm_commit = "2b2ee31",
#                 libaed_water = "6d5d297", libaed_dev = "efcf1ff")

glm_exe_platform <- function() {
  switch(Sys.info()[["sysname"]], Windows = "windows", Linux = "linux",
         stop("No GLM builds are logged for ", Sys.info()[["sysname"]]))
}

glm_exe_name <- function(platform = glm_exe_platform()) if (platform == "windows") "glm.exe" else "glm"

glm_exe_od_root <- function(platform = glm_exe_platform()) {
  if (platform == "windows") "rotorua-pc10/exe" else paste0("rotorua-pc10/exe/", platform)
}

glm_exe_dir <- function(platform = glm_exe_platform()) {
  d <- Sys.getenv("GLM_EXE_DIR", file.path(tools::R_user_dir("rotorua-pc10", "cache"), "exe"))
  if (platform != "windows") d <- file.path(d, platform)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  normalizePath(d, winslash = "/")
}

glm_exe_sha256 <- function(file) digest::digest(file, algo = "sha256", file = TRUE)

glm_exe_od <- function() {
  if (!exists("get_onedrive_session", mode = "function")) source(here::here("R", "sync_aeme_onedrive.R"))
  get_onedrive_session()
}

#' The build log (builds.csv) from OneDrive, refreshed into the cache; falls back to the cached copy offline.
glm_builds <- function(refresh = TRUE, platform = glm_exe_platform()) {
  local <- file.path(glm_exe_dir(platform), "builds.csv"); remote <- paste0(glm_exe_od_root(platform), "/builds.csv")
  if (refresh) {
    err <- tryCatch({ glm_exe_od()$download_file(remote, dest = local, overwrite = TRUE); NULL },
                    error = function(e) conditionMessage(e))
    if (!is.null(err)) {
      if (!file.exists(local)) stop("Cannot get ", remote, " from OneDrive (", err, ") and no cached copy in ", dirname(local))
      warning("Could not refresh builds.csv from OneDrive (", err, "): using the cached copy ", local, call. = FALSE)
    }
  }
  utils::read.csv(local, stringsAsFactors = FALSE, colClasses = "character")
}

#' Resolve, fetch and verify a GLM-AED build; sets options(AEME.glm_exec) and returns the path of the executable
#' (attributes: version, sha256). See the header for the order in which the build is chosen.
#' On Linux it also marks the file executable and, if the build bundles .so files, puts its folder on LD_LIBRARY_PATH.
glm_exe <- function(version = NULL, pin = NULL, set_option = TRUE, quiet = FALSE) {
  src <- "argument"
  if (is.null(version) && nzchar(Sys.getenv("GLM_EXE_VERSION"))) { version <- Sys.getenv("GLM_EXE_VERSION"); src <- "GLM_EXE_VERSION" }
  if (is.null(version) && !is.null(pin) && file.exists(pin)) { version <- trimws(readLines(pin, n = 1, warn = FALSE)); src <- paste("pin", pin) }
  b <- glm_builds()
  if (is.null(version)) { version <- max(b$version); src <- "newest" }
  row <- b[b$version == version, , drop = FALSE]
  if (nrow(row) != 1) stop("GLM build '", version, "' is not in the ", glm_exe_platform(), " builds.csv. Known: ", paste(b$version, collapse = ", "))

  dest <- file.path(glm_exe_dir(), version); exe <- file.path(dest, glm_exe_name())
  if (!file.exists(exe) || glm_exe_sha256(exe) != row$sha256) {
    if (!quiet) message("Downloading GLM build ", version)
    unlink(dest, recursive = TRUE)
    glm_exe_od()$download_folder(paste0(glm_exe_od_root(), "/", version), dest = dest, overwrite = TRUE, recursive = TRUE, parallel = FALSE)
  }
  sha <- glm_exe_sha256(exe)
  if (sha != row$sha256) stop("sha256 of ", exe, " (", sha, ") does not match builds.csv (", row$sha256, ")")
  if (glm_exe_platform() == "linux") {
    Sys.chmod(exe, "0755")   # OneDrive does not keep the executable bit
    libs <- strsplit(Sys.getenv("LD_LIBRARY_PATH"), ":", fixed = TRUE)[[1]]
    if (set_option && length(list.files(dest, "\\.so(\\.[0-9]+)*$")) && !dest %in% libs) {
      Sys.setenv(LD_LIBRARY_PATH = paste(c(dest, libs[nzchar(libs)]), collapse = ":"))
    }
  }
  if (set_option) options(AEME.glm_exec = exe)
  if (!quiet) message("GLM build ", version, " (", src, "): ", exe)
  structure(exe, version = version, sha256 = sha)
}

#' One-line description of a resolved build, for run metadata / logs.
glm_exe_info <- function(exe = glm_exe(quiet = TRUE, set_option = FALSE)) {
  list(version = attr(exe, "version"), sha256 = attr(exe, "sha256"), path = as.character(exe))
}

#' Add a new build to the log: copies `src_dir` (glm.exe + DLLs, or glm + .so files; optional BUILD_INFO.txt) to OneDrive as
#' <date>_<label>/ under the platform's folder (see the header; the platform is taken from the executable), adds the sha256 to BUILD_INFO.txt and appends a row to builds.csv.
#' Refuses to overwrite an existing version, or to reuse the other platform's version name for different source commits.
add_glm_build <- function(src_dir, label, notes, changes_results = NA, date = Sys.Date(),
                          glm_commit = "", libaed_water = "", libaed_dev = "") {
  platform <- c("windows", "linux")[file.exists(file.path(src_dir, c("glm.exe", "glm")))]
  if (length(platform) != 1) stop(src_dir, " must hold either glm.exe (Windows) or glm (Linux)")
  exe <- file.path(src_dir, glm_exe_name(platform)); stopifnot(grepl("^[A-Za-z0-9.+-]+$", label))
  if (platform == "linux" && !identical(readBin(exe, "raw", 4), as.raw(c(0x7f, 0x45, 0x4c, 0x46)))) stop(exe, " is not a Linux (ELF) executable")
  version <- paste0(format(as.Date(date)), "_", label)
  b <- tryCatch(glm_builds(platform = platform), error = function(e) {   # first build: no log yet
    data.frame(version = character(), date = character(), glm_commit = character(), libaed_water = character(),
               libaed_dev = character(), sha256 = character(), changes_results = character(), notes = character())
  })
  if (version %in% b$version) stop(version, " already exists; builds are never replaced: use a new label")
  sha <- glm_exe_sha256(exe)
  if (sha %in% b$sha256) stop("this glm.exe is already logged as ", b$version[b$sha256 == sha])

  check_same_commits(version, setdiff(c("windows", "linux"), platform),
                     c(glm_commit = glm_commit, libaed_water = libaed_water, libaed_dev = libaed_dev))

  stage <- file.path(tempdir(), version); unlink(stage, recursive = TRUE); dir.create(stage)
  file.copy(list.files(src_dir, full.names = TRUE), stage, recursive = TRUE)
  info <- file.path(stage, "BUILD_INFO.txt"); old <- if (file.exists(info)) readLines(info) else character()
  writeLines(c(old, paste0("version:      ", version), paste0("sha256:       ", sha), paste0("notes:        ", notes)), info)

  od <- glm_exe_od()
  for (f in list.files(stage, recursive = TRUE)) od$upload_file(file.path(stage, f), dest = paste0(glm_exe_od_root(platform), "/", version, "/", f))
  b <- rbind(b, data.frame(version = version, date = format(as.Date(date)), glm_commit = glm_commit, libaed_water = libaed_water,
                           libaed_dev = libaed_dev, sha256 = sha, changes_results = as.character(changes_results), notes = notes))
  local <- file.path(glm_exe_dir(platform), "builds.csv")
  utils::write.csv(b, local, row.names = FALSE)
  od$upload_file(local, dest = paste0(glm_exe_od_root(platform), "/builds.csv"))
  message("Added ", platform, " GLM build ", version)
  invisible(version)
}

#' A version name shared by both platforms must mean the same source: compare the commits with the other platform's log.
#' Short and full hashes of the same commit match. Stops on a difference; warns when there is nothing to compare.
check_same_commits <- function(version, other, commits) {
  b <- tryCatch(suppressWarnings(glm_builds(platform = other)), error = function(e) NULL)
  if (is.null(b)) {
    warning("No ", other, " build log could be read: ", version, " was not checked against it", call. = FALSE)
    return(invisible(NULL))
  }
  row <- b[b$version == version, , drop = FALSE]
  if (!nrow(row)) return(invisible(NULL))   # name not used on the other platform
  for (k in names(commits)) {
    new <- commits[[k]]; old <- row[[k]][1]
    if (is.na(old) || !nzchar(old)) {
      warning("The ", other, " build ", version, " has no ", k, " logged: not checked", call. = FALSE); next
    }
    if (!nzchar(new)) stop(version, " is also a ", other, " build: give ", k, " so the two can be compared (", other, ": ", old, ")")
    if (!startsWith(new, old) && !startsWith(old, new))
      stop(k, " ", new, " differs from the ", other, " build ", version, " (", old, "): use a new label")
  }
  invisible(NULL)
}
