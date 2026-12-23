# theta_grz_zoo / theta_resp_zoo swap meaning in GLM builds with the aed_zooplankton fixes (libaed-water 6d5d297 on, build
# 2026-12-18_zoop-fix and later). Parameter sets calibrated on an old build must have the two rows exchanged before they run on a new
# build (Rule 1 in calibration/GLM_BUILD_zoop-fix.md), or GLM stops with "Cannot solve for fT for: rotifer".
#
# prepare_zoop_theta(glm_dir, exe) is the one call to make before a run: it exchanges the rows once, only when `exe` is a new build.
# Markers in <glm_dir>/aed/:
#   .zoop_theta_exchanged  written by the exchange (with the csv's md5 afterwards): skip next time; stop if the csv was changed since
#   .zoop_theta_new        put there by hand (or a set-up script) for a parameter set already in the new meaning (Rule 2): never exchange

# "new" if the GLM build at `exe` has the swapped theta meanings, else "old" (new builds carry the new aed_zooplankton options).
# Shared libraries next to a Linux build are searched too: AED may be in a libaed*.so instead of the executable.
zoop_theta_meaning <- function(exe) {
  files <- c(exe, list.files(dirname(exe), "\\.so(\\.[0-9]+)*$", full.names = TRUE))
  new <- vapply(files, function(f) length(grepRaw("fexcr_inorg", readBin(f, "raw", file.size(f)), fixed = TRUE)) > 0, NA)
  if (any(new)) "new" else "old"
}

zoop_theta_csv <- function(glm_dir) file.path(glm_dir, "aed", "aed_zoop_pars.csv")

# Exchange theta_grz_zoo and theta_resp_zoo (all groups) in <glm_dir>/aed/aed_zoop_pars.csv. Once per folder.
exchange_zoop_theta <- function(glm_dir) {
  csv <- zoop_theta_csv(glm_dir); mark <- file.path(dirname(csv), ".zoop_theta_exchanged")
  if (file.exists(mark)) {
    if (!identical(readLines(mark, warn = FALSE)[1], unname(tools::md5sum(csv))))
      stop(csv, " changed after its thetas were exchanged (", mark, "): rebuild the folder, or check the theta rows and delete the marker")
    return(invisible(FALSE))
  }
  L <- readLines(csv, warn = FALSE)
  ig <- grep("^\\s*'?theta_grz_zoo'?\\s*,", L); ir <- grep("^\\s*'?theta_resp_zoo'?\\s*,", L)
  stopifnot(length(ig) == 1, length(ir) == 1)
  key <- function(l) sub(",.*$", "", l); vals <- function(l) sub("^[^,]*,", "", l)
  g <- vals(L[ig]); r <- vals(L[ir])
  L[ig] <- paste0(key(L[ig]), ",", r); L[ir] <- paste0(key(L[ir]), ",", g)
  writeLines(L, csv)
  writeLines(c(unname(tools::md5sum(csv)), format(Sys.time()), "theta_grz_zoo <-> theta_resp_zoo exchanged for a new-meaning GLM build",
               "see calibration/GLM_BUILD_zoop-fix.md"), mark)
  invisible(TRUE)
}

# Before a run: exchange the thetas if `exe` is a new build and the folder holds an old-meaning parameter set. Returns what was done.
prepare_zoop_theta <- function(glm_dir, exe = getOption("AEME.glm_exec")) {
  if (!file.exists(zoop_theta_csv(glm_dir))) return(invisible("no zooplankton"))
  if (zoop_theta_meaning(exe) == "old") {
    if (file.exists(file.path(glm_dir, "aed", ".zoop_theta_exchanged")))
      stop(glm_dir, " has exchanged thetas but ", exe, " is an old build: rebuild the folder")
    return(invisible("old build"))
  }
  if (file.exists(file.path(glm_dir, "aed", ".zoop_theta_new"))) return(invisible("new-meaning set"))
  invisible(if (exchange_zoop_theta(glm_dir)) "exchanged" else "already exchanged")
}
