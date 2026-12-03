# Historical Lake Rotorua chemistry, 1965-2022 (data/raw/bop_wq/LakeRotorua_chemistry_1965-2022.csv)
# and its reconciliation with the BOPRC S2 & S5 workbook (read_lake_chem_2026(), R/read_river_wq.R).
#
# The CSV combines NIWA (1967-1994: the long-term station BCT21, the 1975-77 30-site survey,
# the 1992-94 A-sites), BOPRC LakeWatch / LabStar (Sites 2 and 5, 1982-2017) and the BOPRC
# export (2016-2022) in one long table. Units are mg/m^3 (Secchi m, turbidity NTU, TSS g/m^3).

hist_var_codes <- c(TP = "tp", TN = "tn", DRP = "drp", NH4 = "nh4", NO3 = "nnn", TKN = "tkn",
                    Chla = "chla", Secchi = "secchi", Turb = "turb", pH = "ph", Al = "al",
                    TDP = "tdp", TDN = "tdn", DON = "don", DOP = "dop", PN = "pn", PP = "pp_meas",
                    PC = "pc", PHE = "phaeo", TSS = "tss", DOC = "doc")

#' Read the historical lake chemistry file (long)
#'
#' One row per measurement. `variable` uses the short codes of `lake_chem_long()`
#' (NO3 is the NOx-N of the BOPRC records, coded `nnn`). `layer` follows the workbook:
#' Tube / Surface samples and Secchi are INT, Shallow / Mid are HYP, Deep / Bottom are BOT.
#' `value_use` sets values below detection (Flag_detection "<") to half the reported limit.
#' Quarantined values (column Quarantine = "Y", which includes the suspect flags) are kept
#' but marked `quarantine = TRUE`.
read_lake_chem_hist <- function(file) {
  readr::read_csv(file, show_col_types = FALSE, guess_max = 50000) |>
    dplyr::transmute(
      site = as.character(Site), dataset = Dataset, collected_by = Collected_by, lab = Lab,
      lab_method = Lab_method, sample_type = Sample_type,
      depth_from = Depth_from, depth_to = Depth_to, date = as.Date(Date),
      var = Var, variable = unname(hist_var_codes[Var]), units = Units, value = Value,
      below_dl = !is.na(Flag_detection) & Flag_detection == "<",
      value_use = ifelse(below_dl, Value / 2, Value),
      flag_other = Flag_other, comment = Comment,
      quarantine = !is.na(Quarantine) & Quarantine == "Y",
      layer = dplyr::case_when(sample_type %in% c("Tube", "Surface", "Secchi") ~ "INT",
                               sample_type %in% c("Shallow", "Mid") ~ "HYP",
                               sample_type %in% c("Deep", "Bottom") ~ "BOT")) |>
    dplyr::filter(!is.na(date), is.finite(value))
}

lake_chem_cols <- c("tp", "tn", "chla", "nnn", "nh4", "drp", "tkn", "turb", "ph", "secchi", "al")

#' Merge the historical file into the S2 & S5 workbook record
#'
#' The workbook (`chem26`) is the master: it is BOPRC's current release, its TP carries the
#' 2010-2019 correction, and its layers are assigned by BOPRC. From the historical file,
#' Site 2 and Site 5 values are added only where the workbook has no value of that variable at that
#' site in the same calendar month (any layer). That avoids counting a sample twice when the two sources
#' give it different layers or dates a few days apart, and keeps campaigns that BOPRC left out of the
#' workbook (e.g. weekly sampling in Feb-May 2019) from re-weighting months that are already sampled. Added values: quarantined values dropped, below-detection
#' values at half the limit, several depths within a layer averaged, TP corrected with
#' `correct_lake_tp()` (the historical file holds the uncorrected 2010-2019 TP).
#' @return the workbook columns plus `source` ("workbook" or "historical file: <datasets>").
reconcile_lake_chem <- function(chem26, hist) {
  key <- c("site", "ym", "variable")
  master <- chem26 |>
    dplyr::select(site, date, dplyr::all_of(lake_chem_cols)) |>
    tidyr::pivot_longer(dplyr::all_of(lake_chem_cols), names_to = "variable", values_to = "v", values_drop_na = TRUE) |>
    dplyr::mutate(ym = format(date, "%Y-%m")) |>
    dplyr::distinct(site, ym, variable)
  add <- hist |>
    dplyr::filter(site %in% c("Site 2", "Site 5"), !quarantine, variable %in% lake_chem_cols) |>
    dplyr::mutate(ym = format(date, "%Y-%m")) |>
    dplyr::anti_join(master, by = key) |>
    dplyr::group_by(site, date, layer, variable) |>
    dplyr::summarise(value = mean(value_use), depth_from = min(depth_from, na.rm = TRUE),
                     depth_to = suppressWarnings(max(depth_to, na.rm = TRUE)),
                     source = paste("historical file:", paste(sort(unique(dataset)), collapse = "+")), .groups = "drop") |>
    dplyr::mutate(depth_from = ifelse(is.finite(depth_from), depth_from, NA_real_),
                  depth_to = ifelse(is.finite(depth_to), depth_to, NA_real_)) |>
    dplyr::group_by(site, date, layer) |>
    dplyr::mutate(source = paste(sort(unique(source)), collapse = "; "), depth_from = min(depth_from), depth_to = max(depth_to)) |>
    dplyr::ungroup() |>
    tidyr::pivot_wider(names_from = variable, values_from = value)
  for (v in setdiff(lake_chem_cols, names(add))) add[[v]] <- NA_real_
  tpc <- correct_lake_tp(add$date, add$tp)
  # the historical file is unadjusted throughout, so adjust DRP over the whole TP correction period
  in_win <- (add$date >= as.Date("2010-08-20") & add$date <= as.Date("2018-09-30")) |
    (add$date >= as.Date("2019-07-01") & add$date <= as.Date("2019-09-30"))
  add <- add |>
    dplyr::mutate(site_id = NA_character_, tp_supplied = tp, tp_correction = tpc$status, tp = tpc$tp,
                  drp_supplied = drp, drp = correct_lake_drp(drp, in_win))
  dplyr::bind_rows(chem26 |> dplyr::mutate(source = "workbook"), add) |>
    dplyr::arrange(site, layer, date)
}

#' NIWA long-term station BCT21 (1967-1993), surface samples and Secchi, one row per date
#'
#' Same columns as the workbook (layer INT; surface grab samples, not integrated tubes).
bct21_chem <- function(hist) {
  hist |>
    dplyr::filter(site == "BCT21", !quarantine, variable %in% lake_chem_cols) |>
    dplyr::group_by(date, variable) |>
    dplyr::summarise(value = mean(value_use), .groups = "drop") |>
    tidyr::pivot_wider(names_from = variable, values_from = value) |>
    (\(d) { for (v in setdiff(lake_chem_cols, names(d))) d[[v]] <- NA_real_; d })() |>
    dplyr::mutate(site = "BCT21 (NIWA)", site_id = "BCT21", layer = "INT", source = "historical file: NIWA BCT21",
                  tp_supplied = tp, tp_correction = "not in correction period") |>
    dplyr::arrange(date)
}

#' Workbook vs historical file on the samples both hold (Sites 2 and 5)
#'
#' Matched by site, date, layer and variable. The workbook TP is compared as supplied, so the
#' 2015-2019 BOPRC-corrected values show up as differences (TP, and DRP of the same samples).
compare_lake_chem_sources <- function(chem26, hist) {
  h <- hist |> dplyr::filter(site %in% c("Site 2", "Site 5"), !quarantine, variable %in% lake_chem_cols) |>
    dplyr::group_by(site, date, layer, variable) |>
    dplyr::summarise(hist = mean(value), below_dl = any(below_dl), .groups = "drop")
  w <- chem26 |> dplyr::mutate(tp = tp_supplied, drp = drp_supplied) |>
    dplyr::select(site, date, layer, dplyr::all_of(lake_chem_cols)) |>
    tidyr::pivot_longer(dplyr::all_of(lake_chem_cols), names_to = "variable", values_to = "workbook", values_drop_na = TRUE) |>
    dplyr::group_by(site, date, layer, variable) |> dplyr::summarise(workbook = mean(workbook), .groups = "drop")
  # BOPRC corrected the 2015-2018 and Jul-Sep 2019 TP in the workbook (correct_lake_tp()); the DRP of the same
  # samples is also lower in the workbook than in the file (by 1-2 mg/m3, floored at 0).
  boprc_win <- function(d) (d >= as.Date("2015-07-01") & d <= as.Date("2018-09-30")) | (d >= as.Date("2019-07-01") & d <= as.Date("2019-09-30"))
  dplyr::inner_join(h, w, by = c("site", "date", "layer", "variable")) |>
    dplyr::mutate(boprc_corr = boprc_win(date), diff = hist - workbook,
                  match = dplyr::case_when(abs(diff) < 1e-6 ~ "identical",
                                           abs(diff) <= 0.05 * pmax(abs(workbook), 1) ~ "within 5%",
                                           below_dl & workbook == 0 ~ "below detection (workbook 0)",
                                           variable %in% c("tp", "drp") & boprc_corr ~ paste(toupper(variable), "corrected in workbook only"),
                                           TRUE ~ "different"))
}
