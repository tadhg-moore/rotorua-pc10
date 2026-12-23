# Store and read archived transient climate x alum runs (made by calibration/transient/collect_runs.R) on OneDrive:
#   rotorua-pc10/transient_runs/<run set>/   MANIFEST.json, SHA256SUMS, inputs.csv, annual.csv.gz, summary tables, daily_<member>_<alum>.tar (the first pilot: daily_<member>.tar)
# Run sets are never overwritten: a rerun gets a new name. Uses the OneDrive helpers of R/sync_aeme_onedrive.R.
#   source("R/transient_runs.R")
#   store_transient_runs("~/Downloads/s4l_pilot_20261224")          # check, upload, check again
#   d <- get_transient_runs("s4l_pilot_20261224")                   # tables only; daily = TRUE or c("ens01", ...) adds daily files
#   read_transient_daily(d, "ens01", "ACCESS-CM2_ssp370", "D1")
TRANSIENT_OD_ROOT <- "rotorua-pc10/transient_runs"
if (!exists("get_onedrive_session", mode = "function")) source(here::here("R", "sync_aeme_onedrive.R"))

.sha256_file <- function(f) { con <- file(f, "rb"); on.exit(close(con)); paste(as.character(openssl::sha256(con)), collapse = "") }

#' Check the files of a run set against its SHA256SUMS. `files`: only these (default all). Stops on a missing or changed file.
check_run_set <- function(dir, files = NULL) {
  f <- file.path(dir, "SHA256SUMS"); if (!file.exists(f)) stop("no SHA256SUMS in ", dir)
  L <- readLines(f); s <- data.frame(sha = substr(L, 1, 64), file = substring(L, 67)); if (!is.null(files)) s <- s[s$file %in% files, ]
  miss <- s$file[!file.exists(file.path(dir, s$file))]; if (length(miss)) stop("missing from ", dir, ": ", paste(miss, collapse = ", "))
  bad <- s$file[vapply(file.path(dir, s$file), .sha256_file, "") != s$sha]; if (length(bad)) stop("damaged or changed: ", paste(bad, collapse = ", "))
  invisible(s$file)
}

#' Upload a run set folder. Refuses a name already complete on OneDrive; an interrupted upload is continued.
#' SHA256SUMS goes last, so a set without it is incomplete.
store_transient_runs <- function(dir, od = get_onedrive_session(), root = TRANSIENT_OD_ROOT) {
  dir <- normalizePath(dir, mustWork = TRUE); files <- check_run_set(dir)
  name <- jsonlite::read_json(file.path(dir, "MANIFEST.json"))$run_set; dest <- paste(root, name, sep = "/")
  there <- tryCatch(onedrive_manifest(dest, od = od), error = function(e) { if (!grepl("404|not found|itemNotFound", conditionMessage(e), ignore.case = TRUE)) stop(e); NULL })
  if ("SHA256SUMS" %in% there$path) stop(dest, " is already stored; run sets are never overwritten")
  size <- function(f) file.size(file.path(dir, f))
  for (f in c(files, "SHA256SUMS")) { if (!is.null(there) && isTRUE(there$size[match(f, there$path)] == size(f))) next
    message("uploading ", f); od$upload_file(file.path(dir, f), dest = paste(dest, f, sep = "/")) }
  m <- onedrive_manifest(dest, od = od); all <- c(files, "SHA256SUMS")
  if (any(!all %in% m$path) || any(m$size[match(all, m$path)] != size(all))) stop("the copy on OneDrive is incomplete: run this again")
  message("stored ", length(all), " files in ", dest); invisible(dest)
}

#' Download a run set (tables; daily files on request) and check it. Files already there and intact are kept. Returns the folder.
get_transient_runs <- function(name, daily = FALSE, dest = here::here("data", "processed", "transient_runs", name), od = get_onedrive_session(), root = TRANSIENT_OD_ROOT) {
  src <- paste(root, name, sep = "/"); m <- onedrive_manifest(src, od = od); if (!"SHA256SUMS" %in% m$path) stop(src, " is not a complete run set")
  tars <- grep("[.]tar$", m$path, value = TRUE); want <- setdiff(m$path, tars)
  if (isTRUE(daily)) want <- c(want, grep("^daily_", tars, value = TRUE)) else if (is.character(daily)) { d <- lapply(daily, function(x) grep(paste0("^daily_", x, "(_D[0-9]+)?[.]tar$"), tars, value = TRUE))   # "ens01" (all doses) or "ens01_D1"
    if (any(!lengths(d))) stop("not in ", src, ": ", paste0("daily_", daily[!lengths(d)], collapse = ", ")); want <- c(want, unique(unlist(d))) }
  dir.create(dest, recursive = TRUE, showWarnings = FALSE); get <- function(f) od$download_file(src = paste(src, f, sep = "/"), dest = file.path(dest, f), overwrite = TRUE)
  get("SHA256SUMS"); for (f in setdiff(want, "SHA256SUMS")) if (inherits(try(check_run_set(dest, f), silent = TRUE), "try-error")) get(f)
  check_run_set(dest, want); dest
}

#' Daily results of one run from a downloaded (or not yet uploaded) run set
read_transient_daily <- function(dir, member, branch, alum) {
  f <- paste0("./daily_", member, "_", branch, "_", alum, ".csv.gz"); t <- tempfile(); on.exit(unlink(t, recursive = TRUE))
  tar <- file.path(dir, paste0("daily_", member, c(paste0("_", alum), ""), ".tar")); if (!any(file.exists(tar))) stop("no ", tar[1], ": get_transient_runs(daily = \"", member, "\")"); tar <- tar[file.exists(tar)][1]
  utils::untar(tar, files = f, exdir = t, tar = "internal"); g <- file.path(t, f); if (!file.exists(g)) stop("no run ", member, " ", branch, " ", alum, " in ", tar)
  x <- utils::read.csv(g); x$Date <- as.Date(x$Date); x
}
