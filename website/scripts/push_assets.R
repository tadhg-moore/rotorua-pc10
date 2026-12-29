# Push website/images, website/data, website/figures and website/lake-viewer/data to OneDrive (rotorua-pc10/website_assets) so the
# {targets} pipeline can sync them for the site build. Run after regenerating report
# outputs (e.g. calibration/07_export_report_data.R), from the repository root:
#   Rscript website/scripts/push_assets.R
# If the locally synced OneDrive folder exists (override with ROTORUA_ONEDRIVE) files are copied there.
# Otherwise they are uploaded with Microsoft365R/AzureAuth (cached login or ONEDRIVE_TOKEN_* env vars,
# see R/sync_aeme_onedrive.R and setup_onedrive_token.R). Force the upload route with ROTORUA_FORCE_UPLOAD=1.
od <- Sys.getenv("ROTORUA_ONEDRIVE",
                 "C:/Users/mooret/OneDrive - The University of Waikato/rotorua-pc10")
use_local <- dir.exists(od) && !nzchar(Sys.getenv("ROTORUA_FORCE_UPLOAD"))
remote_root <- "rotorua-pc10/website_assets"

if (!use_local) {
  message("Local OneDrive folder not found (", od, "); uploading via Microsoft365R")
  stopifnot(file.exists("R/sync_aeme_onedrive.R"))   # run from the repository root
  source("R/sync_aeme_onedrive.R")
  odb <- get_onedrive_session()
}

# Lake viewer data, read by index.html and performance.html, which need all three from the same set of runs:
# bundle.js (R/export_lake_viewer.R), performance.js and trust.js (R/export_lake_performance.R)
viewer_files <- c("bundle.js", "performance.js", "trust.js")
viewer_missing <- viewer_files[!file.exists(file.path("website", "lake-viewer", "data", viewer_files))]
if (length(viewer_missing)) stop("Lake viewer data missing: ", paste(viewer_missing, collapse = ", "),
                                  ". Run export_lake_viewer() and export_lake_performance() first.")

for (d in c("images", "data", "figures", "lake-viewer")) {
  # lake-viewer: website/lake-viewer/data -> website_assets/lake-viewer
  from <- if (d == "lake-viewer") file.path("website", "lake-viewer", "data") else file.path("website", d)
  # data/processed is produced by the pipeline itself, not an asset
  files <- if (d == "lake-viewer") viewer_files else list.files(from, recursive = TRUE, all.files = FALSE)
  if (d == "data") files <- files[!startsWith(files, "processed/")]
  if (d == "figures") files <- files[!grepl("[.](html|qmd|R)$", files)]   # figures are images; the map html stays in git

  if (use_local) {
    to <- file.path(od, "website_assets", d)
    dir.create(to, recursive = TRUE, showWarnings = FALSE)
    for (f in files) {
      dir.create(dirname(file.path(to, f)), recursive = TRUE, showWarnings = FALSE)
      if (!file.exists(file.path(to, f)) ||
          file.mtime(file.path(from, f)) > file.mtime(file.path(to, f)))
        file.copy(file.path(from, f), file.path(to, f), overwrite = TRUE)
    }
    message(d, ": ", length(files), " files checked")
  } else {
    remote_dir <- paste(remote_root, d, sep = "/")
    # Remote manifest (metadata only) so unchanged files are skipped; a missing folder means upload all.
    # Files are compared by size, so a same-size edit is not re-uploaded.
    # The lake viewer files are always uploaded: a changed trust grade can leave the size the same.
    remote <- tryCatch(onedrive_manifest(remote_dir, odb),
                       error = function(e) data.frame(path = character(), size = numeric()))
    n_up <- 0L
    for (f in files) {
      lf <- file.path(from, f)
      i <- match(f, remote$path)
      if (d != "lake-viewer" && !is.na(i) && isTRUE(remote$size[i] == file.size(lf))) next
      # Graph creates missing parent folders when the item is addressed by path
      odb$upload_file(lf, paste(remote_dir, f, sep = "/"))
      n_up <- n_up + 1L
    }
    message(d, ": ", length(files), " files checked, ", n_up, " uploaded")
  }
}
