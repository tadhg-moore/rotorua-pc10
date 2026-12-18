# Run manually, locally, after tar_make() has finished computing the CMIP6
# targets (cmip6_files, tutira_cmip6_files, gcm_ts_summary/gcm_ts_df) — this
# pushes the results to OneDrive so GitHub Actions can download them instead
# of recomputing (see _targets.R: these targets are conditional on
# Sys.getenv("CI") and download from OneDrive rather than running the real
# computation when running in CI).
#
# Re-run this any time the CMIP6 outputs or gcm_ts_df change locally.

source(here::here("R", "sync_aeme_onedrive.R"))

upload_onedrive_folder(
  here::here("data", "processed", "rotorua_lakes_cmip6"),
  "rotorua-pc10/data/processed/rotorua_lakes_cmip6"
)

upload_onedrive_folder(
  here::here("data", "processed", "tutira_cmip6"),
  "rotorua-pc10/data/processed/tutira_cmip6"
)

# gcm_ts_summary (>1 day to compute — summarise_gcm_ts() over every
# variable x GCM combination) has no on-disk output of its own; export its
# downstream gcm_ts_df to a file so it can be synced the same way.
gcm_ts_df_file <- here::here("data", "processed", "gcm_ts_df.rds")
saveRDS(targets::tar_read(gcm_ts_df), gcm_ts_df_file)
upload_onedrive_file(
  gcm_ts_df_file,
  "rotorua-pc10/data/processed/gcm_ts_df.rds"
)

# Extreme-event indices per GCM x SSP x window (scenario_extreme_indices_file). CI does not build
# scenario_hourly_met (~3.6 GB, ~7 h), so it downloads this table instead. Re-push after the
# hourly scenario met or the extreme thresholds change.
upload_onedrive_file(
  targets::tar_read(scenario_extreme_indices_file),
  "rotorua-pc10/data/processed/scenario_extreme_indices.csv"
)

# Results derived from the CMIP6 grids that the website needs. CI reads these (target cmip6_derived)
# instead of downloading the ~3 GB of grids. Re-push after any of them changes locally.
cmip6_derived_file <- here::here("data", "processed", "cmip6_derived.rds")
saveRDS(list(
  gcm_point_data_df        = targets::tar_read(gcm_point_data_df),
  gcm_monthly_deltas       = targets::tar_read(gcm_monthly_deltas),
  gcm_transient_deltas     = targets::tar_read(gcm_transient_deltas),
  gcm_tracking_annual_list = targets::tar_read(gcm_tracking_annual_list)
), cmip6_derived_file)
upload_onedrive_file(cmip6_derived_file, "rotorua-pc10/data/processed/cmip6_derived.rds")
