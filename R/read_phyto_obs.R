# Phytoplankton group observations for the GLM-AED phytoplankton calibration.
#
# Source: data/raw/phytoplankton/ (BOPRC counts 2003-2011, Lake Rotorua sites 2 and 5), processed by
# rotorua_phyto_report.qmd into rotorua_phyto_groups_by_sample.csv. Counts are biovolume (mm3/L); the
# calibration target is each group's SHARE of total biovolume, which needs no biovolume-to-carbon factor.
#
# Group map (3-group scheme -> AED phytoplankton groups in the model):
#   cyanobacteria      -> PHY_cyano
#   chlorophytes_other -> PHY_green   (all non-diatom, non-cyanobacteria taxa, so includes cryptophytes etc.)
#   diatoms            -> PHY_diatom
#
# Model side: share_g = PHY_g / (PHY_cyano + PHY_green + PHY_diatom), all in mg/m3 chl-a. Biovolume share is
# not carbon or chl-a share (chl-a per unit biovolume differs by group), so compare on the same footing only
# as a first-order target.

phyto_group_map <- c(cyanobacteria = "PHY_cyano",
                     chlorophytes_other = "PHY_green",
                     diatoms = "PHY_diatom")

#' Read biovolume shares by group and sample
#'
#' @param file path to rotorua_phyto_groups_by_sample.csv
#' @return tibble, one row per sample x group: date, site, var_aeme, share, biovolume_mm3_l,
#'   chla_mgm3 (measured integrated chl-a matched to the sample date, NA if none) and
#'   n_zero_flag (TRUE when the group is absent from the count).
read_phyto_shares <- function(file = here::here("data", "raw", "phytoplankton",
                                               "rotorua_phyto_groups_by_sample.csv")) {
  readr::read_csv(file, show_col_types = FALSE) |>
    dplyr::filter(scheme == "group3") |>
    dplyr::transmute(
      sample_id,
      date = as.Date(date),
      site = c(lake_rotorua_site_2 = "Site 2", lake_rotorua_site_5 = "Site 5")[site_id] |>
        unname() |> (\(x) dplyr::coalesce(x, "Unstated"))(),
      var_aeme = unname(phyto_group_map[group]),
      share,
      biovolume_mm3_l,
      chla_mgm3,
      absent = biovolume_mm3_l == 0
    )
}

#' Seasonal observed shares (calibration targets)
#'
#' Mean share per group and season over samples, with the number of samples and the SD between samples.
#' Season by month: DJF, MAM, JJA, SON (southern hemisphere). Each sample counts once.
phyto_share_targets <- function(shares) {
  season <- function(d) {
    m <- as.integer(format(d, "%m"))
    c("DJF", "DJF", "MAM", "MAM", "MAM", "JJA", "JJA", "JJA", "SON", "SON", "SON", "DJF")[m]
  }
  shares |>
    dplyr::mutate(season = season(date)) |>
    dplyr::group_by(season, var_aeme) |>
    dplyr::summarise(n = dplyr::n_distinct(sample_id),
                     share_mean = mean(share), share_sd = stats::sd(share),
                     share_se = share_sd / sqrt(n), .groups = "drop")
}

#' Phytoplankton shares as AEME observations (daily, monthly and seasonal)
#'
#' Calls AEME::phyto_share_obs(), which builds the observations of the derived variables PHY_<group>_shr (daily),
#' PHY_<group>_shrm (monthly) and PHY_<group>_shrs (seasonal), with an uncertainty (sd) for weighting. Add them to an Aeme object with
#' AEME::add_obs(aeme, lake = obs); the model side is computed by AEME (R/calc_phyto_share.R in AEME). Set
#' options(AEME.phyto_share_depth = 8) so the model share is taken over the same 0-8 m as the integrated sample.
#' Needs the AEME version with phyto_share_obs().
format_phyto_for_aeme <- function(shares, resolution = c("day", "month", "season"), min_sd = 0.05) {
  AEME::phyto_share_obs(data.frame(date = shares$date, group = shares$var_aeme, share = shares$share),
                        resolution = resolution, min_sd = min_sd)
}

#' Group chl-a as AEME observations (derived: share x measured integrated chl-a)
#'
#' Assumes equal chl-a per unit biovolume in every group, so it is a first-order guide, not a measurement.
#' For plotting against PHY_cyano / PHY_green / PHY_diatom; the calibration should score shares instead.
#' Depth 0 and the site's "INT" code follow format_chem_for_aeme() for the integrated chl-a.
format_phyto_chla_for_aeme <- function(shares) {
  df <- shares |>
    dplyr::filter(!is.na(chla_mgm3)) |>
    dplyr::transmute(lake_id = "LID11133", Date = date, DepthFrom = 0,
                     variable = var_aeme, value = share * chla_mgm3)
  var_map <- tibble::tibble(var_aeme = unname(phyto_group_map),
                            name = unname(phyto_group_map),
                            unit = "mg/m^3")
  AEME::lake_obs_to_aeme(data = df,
                         datetime_col_name = "Date",
                         lake_id_col = "lake_id",
                         depth_col_name = "DepthFrom",
                         var_col_name = "variable",
                         value_col_name = "value",
                         var_map = var_map)
}

#' Model biovolume-share equivalents from simulated group chl-a
#'
#' @param sim data frame with columns date and the three group columns PHY_cyano, PHY_green, PHY_diatom
#'   (mg/m3, surface or 0-N m mean, matching the observation depth).
#' @return long tibble: date, var_aeme, share (NA when total is zero).
phyto_model_shares <- function(sim) {
  g <- unname(phyto_group_map)
  tot <- rowSums(sim[, g])
  tidyr::pivot_longer(
    dplyr::mutate(sim[, c("date", g)], total = tot),
    cols = dplyr::all_of(g), names_to = "var_aeme", values_to = "chl"
  ) |>
    dplyr::mutate(share = dplyr::if_else(total > 0, chl / total, NA_real_)) |>
    dplyr::select(date, var_aeme, share)
}

#' Score simulated shares against observed shares
#'
#' Sample-level (sim share on the sampling date vs observed) and seasonal (mean share per season).
#' Returns RMSE of share (0-1 scale; 0.33 is no skill vs a flat guess for 3 groups) and seasonal bias.
score_phyto_shares <- function(sim_shares, obs_shares) {
  obs <- obs_shares |> dplyr::group_by(date, var_aeme) |> dplyr::summarise(obs = mean(share), .groups = "drop")
  j <- dplyr::inner_join(obs, sim_shares, by = c("date", "var_aeme"), relationship = "one-to-one") |>
    dplyr::filter(is.finite(share))
  rmse <- j |> dplyr::group_by(var_aeme) |>
    dplyr::summarise(n = dplyr::n(), rmse = sqrt(mean((share - obs)^2)), bias = mean(share - obs), .groups = "drop")
  list(by_sample = j, by_group = rmse)
}
