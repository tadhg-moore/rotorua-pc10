process_cmip6_shp <- function(x, variable = NULL, vcsn_grid_points, metadata, 
                              out_dir, overwrite = FALSE) {
  # x <- mapedit::drawFeatures()
  # saveRDS(x, here::here("data", "processed", "rotorua_area.rds"))
  
  # out_dir <- here::here("data", "processed", "rotorua_cmip6")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  metadata <- metadata |> 
    dplyr::arrange(gcm, scenario)
  if (!is.null(variable)) {
    metadata <- metadata |> 
      dplyr::filter(variable %in% !!variable)
  }
  # results <- vector("list", nrow(metadata))
  # max_files <- nrow(metadata)
  outfile <- here::here(out_dir, metadata$filename)
  if (file.exists(outfile) & !overwrite) {
    cli::cli_alert_info("File {outfile} exists, skipping")
    return(outfile)
  }
  cli::cli_alert_info("Processing {metadata$filename}")
  
  file <- file.path("Z:", metadata$filename)
  # Machines without the CMIP6 share (Z: = \\resource.waikato.ac.nz\filer\acad\
  # CMIP6NZClimateProjections): pull the already-processed output from OneDrive
  # (rotorua-pc10/data/processed/<out_dir name>/) instead of recomputing.
  if (!file.exists(file)) {
    src <- paste("rotorua-pc10/data/processed", basename(out_dir),
                 metadata$filename, sep = "/")
    cli::cli_alert_info("{file} not found; downloading processed output from OneDrive: {src}")
    return(sync_onedrive_file(src, outfile))
  }

  new_outfile <- process_cmip6(x = x, vcsn_grid_points = vcsn_grid_points,
                               file = file, outfile = outfile)
  return(new_outfile)
  
  # tst <- stars::read_ncdf(new_outfile)

}
