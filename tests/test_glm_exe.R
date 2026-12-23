# Tests for R/glm_exe.R (versioned GLM builds, Windows and Linux) against a fake OneDrive in a temp folder.
# Run from the repo root on Linux: Rscript tests/test_glm_exe.R      (needs digest and a C compiler; no OneDrive login)
stopifnot(Sys.info()[["sysname"]] == "Linux", nzchar(Sys.which("cc")))
.fails <- 0L
test <- function(desc, code) {
  r <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e))
  cat(if (is.null(r)) "PASS" else "FAIL", "-", desc, if (!is.null(r)) paste0(": ", r), "\n")
  if (!is.null(r)) .fails <<- .fails + 1L
}
expect_error <- function(code, pattern) {
  m <- tryCatch({ code; NULL }, error = function(e) conditionMessage(e))
  if (is.null(m)) stop("no error; expected: ", pattern)
  if (!grepl(pattern, m)) stop("wrong error: ", m)
}

root <- tempfile("glmexe_"); od <- file.path(root, "od"); dir.create(od, recursive = TRUE)
Sys.setenv(GLM_EXE_DIR = file.path(root, "cache")); Sys.unsetenv(c("GLM_EXE_VERSION", "LD_LIBRARY_PATH"))
online <- TRUE
get_onedrive_session <- function() {
  if (!online) stop("offline")
  list(download_file = function(src, dest, overwrite) if (!file.copy(file.path(od, src), dest, overwrite = overwrite)) stop("404 ", src),
       download_folder = function(src, dest, ...) {
         dir.create(dest, recursive = TRUE); file.copy(list.files(file.path(od, src), full.names = TRUE), dest, copy.mode = FALSE)
       },
       upload_file = function(src, dest) {
         dir.create(dirname(file.path(od, dest)), recursive = TRUE, showWarnings = FALSE)
         stopifnot(file.copy(src, file.path(od, dest), overwrite = TRUE))
       })
}
source("R/glm_exe.R"); source("R/zoop_theta.R")

# A Linux "build" with AED in a bundled shared library (no RPATH), and a stand-in Windows build
lin <- file.path(root, "lin"); win <- file.path(root, "win"); dir.create(lin); dir.create(win)
writeLines('const char *aed(void) { return "fexcr_inorg"; }', file.path(root, "a.c"))
writeLines('#include <stdio.h>\nconst char *aed(void); int main(void) { puts(aed()); return 0; }', file.path(root, "g.c"))
stopifnot(system2("cc", c("-shared", "-fPIC", "-o", file.path(lin, "libaed.so.3"), file.path(root, "a.c"))) == 0,
          system2("cc", c("-o", file.path(lin, "glm"), file.path(root, "g.c"), file.path(lin, "libaed.so.3"))) == 0)
writeLines("MZ stand-in", file.path(win, "glm.exe"))
add <- function(dir, label = "zoop-fix", glm = "2b2ee31", ...)
  suppressWarnings(add_glm_build(dir, label, notes = "n", date = "2026-12-18", glm_commit = glm, libaed_water = "6d5d297", libaed_dev = "efcf1ff", ...))
v <- "2026-12-18_zoop-fix"; exe_od <- file.path(od, "rotorua-pc10", "exe")

test("a Windows build uploaded from Linux keeps the original layout", {
  add(win); stopifnot(file.exists(file.path(exe_od, v, "glm.exe")), !dir.exists(file.path(exe_od, "linux")))
})
win_log <- readLines(file.path(exe_od, "builds.csv"))
test("same version name with other commits, or none, is refused", {
  expect_error(add(lin, glm = "aaaaaaa"), "glm_commit aaaaaaa differs")
  expect_error(add(lin, glm = ""), "give glm_commit")
  stopifnot(!dir.exists(file.path(exe_od, "linux")))
})
test("a Linux build shares the version name (full hash matches short) and leaves the Windows log alone", {
  add(lin, glm = "2b2ee31aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
  stopifnot(file.exists(file.path(exe_od, "linux", v, "glm")), identical(readLines(file.path(exe_od, "builds.csv")), win_log))
})
test("an existing version is not replaced", expect_error(add(lin), "already exists"))
test("a folder with neither or a non-Linux 'glm' is refused", {
  bad <- file.path(root, "bad"); dir.create(bad); expect_error(add(bad), "must hold either")
  writeLines("x", file.path(bad, "glm")); expect_error(add(bad), "not a Linux")
})
pin <- file.path(root, "GLM_EXE"); writeLines(v, pin)
test("a pin resolves to the Linux build, which runs with its bundled library", {
  exe <- glm_exe(pin = pin, quiet = TRUE)
  stopifnot(basename(exe) == "glm", attr(exe, "version") == v, identical(as.character(getOption("AEME.glm_exec")), as.character(exe)))
  stopifnot(identical(system2(exe, stdout = TRUE), "fexcr_inorg"))
  glm_exe(pin = pin, quiet = TRUE)   # a second call must not add the folder again
  stopifnot(Sys.getenv("LD_LIBRARY_PATH") == dirname(exe))
})
test("new theta meaning is found when AED is in the shared library", {
  stopifnot(zoop_theta_meaning(glm_exe(quiet = TRUE)) == "new")
  plain <- file.path(root, "plain"); dir.create(plain); file.copy(file.path(lin, "glm"), plain)
  stopifnot(zoop_theta_meaning(file.path(plain, "glm")) == "old")
})
test("a corrupted cached executable is fetched again", {
  exe <- glm_exe(quiet = TRUE); cat("x", file = exe, append = TRUE)
  stopifnot(glm_exe_sha256(suppressMessages(glm_exe())) == attr(exe, "sha256"))
})
test("a version with no Linux build stops with a clear message", expect_error(glm_exe("2026-12-03_alum-diag"), "not in the linux builds.csv"))
test("offline, the cached build is used", {
  online <<- FALSE; exe <- suppressWarnings(glm_exe(v, quiet = TRUE)); online <<- TRUE; stopifnot(file.exists(exe))
})
unlink(root, recursive = TRUE)
cat(if (.fails) paste(.fails, "failed\n") else "All passed\n"); quit(status = as.integer(.fails > 0))
