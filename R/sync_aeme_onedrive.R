# One OneDrive session per R process. Building a session loads the token and,
# once it has expired, refreshes it against login.microsoftonline.com; doing that
# for every target made one login request per target in CI, and one of them
# stalled for curl's full 600 s.
.od_state <- new.env(parent = emptyenv())

# Network limits for AzureAuth/AzureGraph (both use httr; set per process). A
# stalled connection (< 1 byte/s for 60 s) or a connection that takes > 30 s to
# open fails fast and is retried by od_retry(), instead of hanging for 600 s.
# Large downloads are unaffected: there is no limit on total time.
od_set_http_limits <- function() {
  httr::set_config(httr::config(connecttimeout = 30, low_speed_limit = 1,
                                low_speed_time = 60))
}

#' Run `expr` up to `tries` times, waiting 5, 15, 45 s between attempts. Each
#' retry drops the cached session so a broken connection or token is rebuilt.
od_retry <- function(expr, what, tries = 3) {
  expr <- substitute(expr)
  env <- parent.frame()
  for (i in seq_len(tries)) {
    res <- tryCatch(eval(expr, env), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    if (i == tries) stop(res)
    wait <- 5 * 3^(i - 1)
    od_log("OneDrive retry ", i, "/", tries - 1, " in ", wait, " s (", what, "): ",
           conditionMessage(res))
    reset_onedrive_session()
    Sys.sleep(wait)
  }
}

#' Forget the cached session; the next get_onedrive_session() builds a new one.
reset_onedrive_session <- function() {
  rm(list = ls(.od_state), envir = .od_state)
  invisible(NULL)
}

#' Open a Microsoft365R business OneDrive session using the encrypted
#' Azure token stored in ONEDRIVE_TOKEN_ENCRYPTED / ONEDRIVE_TOKEN_PASSWORD /
#' ONEDRIVE_TOKEN_HASH env vars (see create_onedrive_token.R for how the
#' token is produced). The session is cached for the rest of the R process;
#' AzureGraph refreshes its token by itself when it expires.
get_onedrive_session <- function() {
  if (!is.null(.od_state$od)) return(.od_state$od)
  od_set_http_limits()
  .od_state$od <- od_new_session()
  .od_state$od
}

od_new_session <- function() {
  # Local sessions (no ONEDRIVE_TOKEN_ENCRYPTED): use the cached Microsoft365R login in the AzureR token
  # cache (created once with Microsoft365R::get_business_onedrive(); see create_onedrive_token.R).
  # ONEDRIVE_TOKEN_HASH picks the cached token if several exist.
  if (!nzchar(Sys.getenv("ONEDRIVE_TOKEN_ENCRYPTED"))) {
    hash <- Sys.getenv("ONEDRIVE_TOKEN_HASH")
    if (!nzchar(hash)) {
      toks <- AzureAuth::list_azure_tokens()
      if (!length(toks)) stop("No OneDrive token: set ONEDRIVE_TOKEN_* or log in once with Microsoft365R::get_business_onedrive()")
      hash <- names(toks)[1]
    }
    return(Microsoft365R::get_business_onedrive(token = AzureAuth::load_azure_token(hash)))
  }
  bundle    <- openssl::base64_decode(Sys.getenv("ONEDRIVE_TOKEN_ENCRYPTED"))
  iv        <- bundle[1:16]
  encrypted <- bundle[17:length(bundle)]
  key       <- openssl::sha256(charToRaw(Sys.getenv("ONEDRIVE_TOKEN_PASSWORD")))
  token_raw <- openssl::aes_cbc_decrypt(encrypted, key = key, iv = iv)

  # Write the secret's token only when there is no cached copy yet. Once it has
  # been refreshed, AzureAuth saves the new one under the same hash; overwriting
  # it with the (expired) secret again would force another refresh in every new
  # process.
  cache_dir <- AzureAuth::AzureR_dir()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_file <- file.path(cache_dir, Sys.getenv("ONEDRIVE_TOKEN_HASH"))
  if (!file.exists(cache_file)) writeBin(token_raw, cache_file)

  token <- AzureAuth::load_azure_token(hash = Sys.getenv("ONEDRIVE_TOKEN_HASH"))
  Microsoft365R::get_business_onedrive(token = token)
}

#' Content fingerprint for row `i` of a `list_items(info = "all")` data frame.
#' Uses every content hash Graph supplies (quickXorHash on OneDrive for
#' Business, sha1/sha256 elsewhere) and only falls back to eTag when there is
#' none, so metadata-only edits don't count as changes.
od_row_fingerprint <- function(x, i) {
  f <- x[["file"]]
  if (is.data.frame(f) && is.data.frame(f[["hashes"]])) {
    h <- unlist(f[["hashes"]][i, , drop = FALSE])
    h <- h[!is.na(h)]
    if (length(h)) return(paste(sort(paste(names(h), h, sep = "=")), collapse = ";"))
  }
  if (!is.null(x[["eTag"]])) x[["eTag"]][i] else NA_character_
}

#' Remote manifest of a OneDrive file or folder (recursive): one row per file
#' with its relative path, size and content fingerprint. Cheap (metadata only,
#' no downloads). `od` is injectable for testing.
onedrive_manifest <- function(src, od = get_onedrive_session()) {
  empty <- data.frame(path = character(), size = numeric(), hash = character(),
                      stringsAsFactors = FALSE)
  walk <- function(path, prefix) {
    x <- od$get_item(path)$list_items(info = "all")
    out <- list(empty)
    for (i in seq_len(nrow(x))) {
      rel <- if (nzchar(prefix)) paste(prefix, x$name[i], sep = "/") else x$name[i]
      if (isTRUE(x$isdir[i])) {
        out[[length(out) + 1]] <- walk(paste(path, x$name[i], sep = "/"), rel)
      } else {
        out[[length(out) + 1]] <- data.frame(
          path = rel, size = as.numeric(x$size[i]),
          hash = od_row_fingerprint(x, i), stringsAsFactors = FALSE)
      }
    }
    do.call(rbind, out)
  }
  item <- od$get_item(src)
  m <- if (is.null(item$properties$folder)) {
    # single file: take its own properties
    p <- item$properties
    h <- unlist(p$file$hashes)
    data.frame(path = p$name, size = as.numeric(p$size),
               hash = if (length(h)) paste(sort(paste(names(h), h, sep = "=")), collapse = ";")
                      else if (!is.null(p$eTag)) p$eTag else NA_character_,
               stringsAsFactors = FALSE)
  } else {
    walk(src, "")
  }
  m <- m[order(m$path), , drop = FALSE]
  rownames(m) <- NULL
  m
}

#' Single SHA-256 key for a manifest; changes iff any file is added, removed,
#' renamed or has different content.
onedrive_manifest_key <- function(manifest) {
  txt <- paste(manifest$path, manifest$size, manifest$hash, sep = "\t",
               collapse = "\n")
  paste(unclass(openssl::sha256(charToRaw(txt))), collapse = "")
}

# Stamps record the manifest key last downloaded to a destination. They live in
# a separate (git-ignored, CI-cached) dir rather than inside `dest`, so synced
# folders stay clean. A stale or missing stamp just means "download again".
od_stamp_path <- function(src, dest) {
  slug <- gsub("[^A-Za-z0-9]+", "_", src)
  root <- Sys.getenv("ONEDRIVE_STAMP_DIR", here::here(".onedrive_stamps"))
  file.path(root, paste0(slug, ".sha256"))
}

od_log <- function(...) {
  msg <- paste0(...)
  message(msg)
  log_file <- Sys.getenv("ONEDRIVE_SYNC_LOG")
  if (nzchar(log_file)) cat(msg, "\n", file = log_file, append = TRUE, sep = "")
}

# TRUE when `dest` is already current for `key`: stamp matches and the local
# copy exists. ONEDRIVE_FORCE_SYNC=true bypasses the check.
od_is_current <- function(src, dest, key, manifest = NULL) {
  if (identical(tolower(Sys.getenv("ONEDRIVE_FORCE_SYNC")), "true")) return(FALSE)
  stamp <- od_stamp_path(src, dest)
  ok <- file.exists(stamp) && file.exists(dest) &&
    identical(trimws(readLines(stamp, warn = FALSE)[1]), key)
  # For a folder, the folder existing is not enough: it may hold only git-tracked files
  # (website/figures) or be a partial cache restore. Every remote file must be there with
  # the same size.
  if (ok && !is.null(manifest) && nrow(manifest)) {
    local <- file.path(dest, manifest$path)
    ok <- all(file.exists(local)) && all(file.size(local) == manifest$size)
  }
  ok
}

od_write_stamp <- function(src, dest, key, manifest = NULL) {
  stamp <- od_stamp_path(src, dest)
  dir.create(dirname(stamp), recursive = TRUE, showWarnings = FALSE)
  writeLines(key, stamp)
  # For folders, also keep the file list, so od_trust_local() can check the local copy is
  # complete without asking OneDrive.
  if (!is.null(manifest)) {
    utils::write.csv(manifest[, c("path", "size")], od_files_path(src, dest), row.names = FALSE)
  }
}

od_files_path <- function(src, dest) sub("\\.sha256$", ".files.csv", od_stamp_path(src, dest))

# ONEDRIVE_TRUST_LOCAL=true (set by CI for pushes that only change website files): skip the OneDrive
# check altogether when an earlier download is complete on disk. No login, no listing. A folder
# without a saved file list, or with a file missing or of another size, is checked as usual.
od_trust_local <- function(src, dest, folder = FALSE) {
  if (!identical(tolower(Sys.getenv("ONEDRIVE_TRUST_LOCAL")), "true")) return(FALSE)
  if (identical(tolower(Sys.getenv("ONEDRIVE_FORCE_SYNC")), "true")) return(FALSE)
  if (!file.exists(od_stamp_path(src, dest)) || !file.exists(dest)) return(FALSE)
  if (!folder) return(TRUE)
  fl <- od_files_path(src, dest)
  if (!file.exists(fl)) return(FALSE)
  m <- utils::read.csv(fl, stringsAsFactors = FALSE)
  if (!nrow(m)) return(TRUE)
  local <- file.path(dest, m$path)
  all(file.exists(local)) && all(file.size(local) == m$size)
}

#' Download a single file from OneDrive to `dest`, skipping the download when
#' the remote content hash matches the last download and `dest` still exists.
#' Returns `dest`.
sync_onedrive_file <- function(src, dest) {
  if (od_trust_local(src, dest)) {
    od_log("OneDrive not checked (site-only build), local copy assumed unchanged: ", src)
    return(dest)
  }
  key <- od_retry(onedrive_manifest_key(onedrive_manifest(src)), paste("check", src))
  if (od_is_current(src, dest, key)) {
    od_log("OneDrive unchanged, skipping download: ", src)
    return(dest)
  }
  od_log("OneDrive downloading: ", src)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  od_retry(get_onedrive_session()$download_file(src = src, dest = dest, overwrite = TRUE),
           paste("download", src))
  od_write_stamp(src, dest, key)
  dest
}

#' Download a folder (recursively) from OneDrive to `dest`, skipping the
#' download when the remote manifest hash matches the last download and `dest`
#' still exists. Returns `dest`.
sync_onedrive_folder <- function(src, dest) {
  if (od_trust_local(src, dest, folder = TRUE)) {
    od_log("OneDrive not checked (site-only build), local copy assumed unchanged: ", src)
    return(dest)
  }
  manifest <- od_retry(onedrive_manifest(src), paste("check", src))
  key <- onedrive_manifest_key(manifest)
  if (od_is_current(src, dest, key, manifest)) {
    od_log("OneDrive unchanged, skipping download: ", src)
    if (!file.exists(od_files_path(src, dest))) od_write_stamp(src, dest, key, manifest)
    return(dest)
  }
  od_log("OneDrive downloading: ", src)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  od_retry(get_onedrive_session()$download_folder(src = src, dest = dest, overwrite = TRUE,
                                                  recursive = TRUE, parallel = FALSE),
           paste("download", src))
  od_write_stamp(src, dest, key, manifest)
  dest
}

#' Targets for a BOPRC snapshot: `<name>_file` downloads
#' data/processed/bop_stash/<name>.rds from OneDrive (always in CI, once
#' locally) and `<name>` reads it. Snapshots are made, and refreshed from
#' BOPRC, by R/stash_bop_onedrive.R, which records each original reader call.
bop_snapshot_targets <- function(name) {
  file_name <- paste0(name, "_file")
  in_ci <- identical(Sys.getenv("CI"), "true")
  list(
    targets::tar_target_raw(
      file_name,
      substitute(
        sync_onedrive_file(SRC, here::here("data", "processed", "bop_stash", FILE)),
        list(SRC = paste0("rotorua-pc10/data/processed/bop_stash/", name, ".rds"),
             FILE = paste0(name, ".rds"))
      ),
      format = "file",
      cue = targets::tar_cue(mode = if (in_ci) "always" else "never"),
      deployment = "main"
    ),
    targets::tar_target_raw(name, substitute(readRDS(F), list(F = as.symbol(file_name))))
  )
}

#' Upload a single local file to OneDrive at `dest`. Used to push up
#' expensive-to-compute outputs (e.g. CMIP6 processing) so CI can download
#' already-computed results instead of recomputing them.
upload_onedrive_file <- function(src, dest) {
  od <- get_onedrive_session()
  od$upload_file(src, dest = dest)
  invisible(dest)
}

#' Upload a local folder (recursively) to OneDrive at `dest`. Used to push
#' up expensive-to-compute outputs (e.g. CMIP6 processing) so CI can
#' download already-computed results instead of recomputing them.
upload_onedrive_folder <- function(src, dest) {
  od <- get_onedrive_session()
  files <- list.files(src, full.names = TRUE, recursive = TRUE)
  rel_paths <- substring(files, nchar(src) + 2)
  for (i in seq_along(files)) {
    message("Uploading file: ", rel_paths[i])
    od$upload_file(files[i], dest = paste0(dest, "/", rel_paths[i]))
  }
  invisible(dest)
}
