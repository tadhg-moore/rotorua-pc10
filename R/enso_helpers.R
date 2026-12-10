# ENSO helpers: fetch climate indices, compute 3-month SOI, classify phases.
# Convention follows Stats NZ "El Nino Southern Oscillation: Data to 2025":
#   3-month rolling mean SOI; >= +1 La Nina, <= -1 El Nino, otherwise neutral.

#' Read a whitespace "year + 12 months" table (CPC SOI, PSL TPI style)
#' into long monthly format.
.read_year_month_table <- function(url, na_values = c(-99, -99.9, -99.99, -999, -999.9, -9999,
                                                      99.9, 99.99, 999, 999.9)) {
  txt <- readLines(url, warn = FALSE)
  rows <- strsplit(trimws(txt), "\\s+")
  rows <- Filter(function(x) length(x) >= 13 && grepl("^[0-9]{4}$", x[1]), rows)
  mat <- do.call(rbind, lapply(rows, function(x) as.numeric(x[1:13])))
  out <- tibble::tibble(
    year  = rep(mat[, 1], each = 12),
    month = rep(1:12, times = nrow(mat)),
    value = as.vector(t(mat[, 2:13]))
  )
  out$value[out$value %in% na_values] <- NA_real_
  out |>
    dplyr::mutate(date = as.Date(sprintf("%d-%02d-01", year, month))) |>
    dplyr::select(date, value)
}

#' Download ENSO-related monthly indices (and cache them unless cache_dir = NULL).
#' @return tibble: date, index (SOI, ONI, IPO_TPI, SAM), value
get_enso_indices <- function(cache_dir = here::here("data", "raw", "enso"),
                             refresh = FALSE) {
  # cache_dir = NULL: always download, nothing written (used by the targets
  # pipeline, target `enso_indices`)
  if (!is.null(cache_dir)) {
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    cache <- file.path(cache_dir, "enso_indices_monthly.csv")
    if (file.exists(cache) && !refresh) {
      return(readr::read_csv(cache, show_col_types = FALSE))
    }
  }

  # Southern Oscillation Index (standardised Tahiti - Darwin), NOAA CPC
  soi_txt <- readLines("https://www.cpc.ncep.noaa.gov/data/indices/soi", warn = FALSE)
  i0 <- grep("STANDARDIZED", soi_txt, ignore.case = TRUE)
  soi <- .read_soi_fixed_width(soi_txt[(i0[1] + 1):length(soi_txt)])

  # Oceanic Nino Index (ONI, Nino3.4 3-month running mean), NOAA CPC
  oni <- readr::read_table("https://www.cpc.ncep.noaa.gov/data/indices/oni.ascii.txt",
                           show_col_types = FALSE) |>
    dplyr::mutate(
      # SEAS is a 3-month label (e.g. DJF); date = centre month
      month = c(DJF = 1, JFM = 2, FMA = 3, MAM = 4, AMJ = 5, MJJ = 6, JJA = 7,
                JAS = 8, ASO = 9, SON = 10, OND = 11, NDJ = 12)[SEAS],
      date = as.Date(sprintf("%d-%02d-01", YR, month))
    ) |>
    dplyr::transmute(date, value = ANOM)

  # Interdecadal Pacific Oscillation tripole index (ERSSTv5), NOAA PSL
  ipo <- .read_year_month_table(
    "https://psl.noaa.gov/data/timeseries/IPOTPI/tpi.timeseries.ersstv5.data")

  # Southern Annular Mode (AAO index, NOAA CPC) - SAM proxy
  sam_txt <- readLines(
    "https://www.cpc.ncep.noaa.gov/products/precip/CWlink/daily_ao_index/aao/monthly.aao.index.b79.current.ascii",
    warn = FALSE)
  sam <- readr::read_table(I(sam_txt), col_names = c("year", "month", "value"),
                           show_col_types = FALSE) |>
    dplyr::mutate(date = as.Date(sprintf("%d-%02d-01", year, month))) |>
    dplyr::select(date, value)

  out <- dplyr::bind_rows(
    dplyr::mutate(soi, index = "SOI"),
    dplyr::mutate(oni, index = "ONI"),
    dplyr::mutate(ipo, index = "IPO_TPI"),
    dplyr::mutate(sam, index = "SAM")
  ) |>
    dplyr::filter(!is.na(value)) |>
    dplyr::arrange(index, date)
  if (!is.null(cache_dir)) readr::write_csv(out, cache)
  out
}

# CPC SOI file is fixed width: year (4 chars) then 12 values of 6 chars ("%4d%6.1f"). Values run
# together when large or missing (e.g. "-1.1-999.9"), so it cannot be split on whitespace.
.read_soi_fixed_width <- function(lines, na_value = -999.9) {
  lines <- lines[grepl("^[0-9]{4}", lines)]
  yr <- as.integer(substr(lines, 1, 4))
  vals <- vapply(lines, function(l) as.numeric(substring(l, 5 + 6 * (0:11), 4 + 6 * (1:12))), numeric(12))
  tibble::tibble(year = rep(yr, each = 12), month = rep(1:12, times = length(yr)), value = as.vector(vals)) |>
    dplyr::mutate(value = ifelse(value <= na_value + 0.05, NA_real_, value),
                  date = as.Date(sprintf("%d-%02d-01", year, month))) |>
    dplyr::select(date, value)
}

#' Classify ENSO phase from a monthly SOI series (Stats NZ convention).
#' @param soi tibble with columns date, value (monthly SOI)
#' @param threshold +/- threshold on the 3-month mean
classify_soi <- function(soi, threshold = 1) {
  soi |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      # trailing 3-month mean (month t-2..t), as in a rolling average
      soi3 = as.numeric(stats::filter(value, rep(1 / 3, 3), sides = 1)),
      phase = dplyr::case_when(
        is.na(soi3)          ~ NA_character_,
        soi3 >= threshold    ~ "La Nina",
        soi3 <= -threshold   ~ "El Nino",
        TRUE                 ~ "Neutral"
      ),
      phase = factor(phase, levels = c("El Nino", "Neutral", "La Nina"))
    )
}

#' Classify ENSO phase from ONI (+/- 0.5 C, no persistence requirement here).
classify_oni <- function(oni, threshold = 0.5) {
  oni |>
    dplyr::arrange(date) |>
    dplyr::mutate(phase_oni = dplyr::case_when(
      value >= threshold  ~ "El Nino",
      value <= -threshold ~ "La Nina",
      TRUE                ~ "Neutral"))
}

#' Summarise contiguous runs of a phase (start, end, length in months).
phase_events <- function(x, phase_col = "phase") {
  x <- x[!is.na(x[[phase_col]]), ]
  r <- rle(as.character(x[[phase_col]]))
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  tibble::tibble(phase = r$values, start = x$date[starts], end = x$date[ends],
                 months = r$lengths) |>
    dplyr::filter(phase != "Neutral")
}

#' Stats NZ / Earth Sciences NZ SOI (3-month mean, official phases), 1990-2025.
#' Primary index for 1990+; NOAA CPC SOI (get_enso_indices) is used before 1990.
read_statsnz_soi <- function(path = here::here("data", "raw", "enso",
                                               "soi_statsnz_1990_2025.csv")) {
  # `path` can be a local file or the Stats NZ download URL (target `statsnz_soi_url`)
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::transmute(
      date = as.Date(sprintf("%d-%02d-01", year, month)),
      soi3 = soi_3mth_mean,
      temp_anom = de_trended_temp_anomaly,
      phase = factor(dplyr::recode(soi_phase, "El Ni\u00f1o" = "El Nino",
                                   "La Ni\u00f1a" = "La Nina"),
                     levels = c("El Nino", "Neutral", "La Nina")))
}

#' Long SOI series with phases: Stats NZ 3-month SOI where available (1990 to the
#' end of the Stats NZ release), and the NOAA CPC SOI (3-month trailing mean)
#' rescaled to it before 1990 and after the Stats NZ series ends (2026), using a
#' linear fit over the overlap.
#' @param indices output of get_enso_indices() (needs index == "SOI")
#' @param statsnz output of read_statsnz_soi()
#' @return tibble: date, soi3, phase (El Nino / Neutral / La Nina), source
splice_soi <- function(indices, statsnz) {
  noaa <- classify_soi(indices |> dplyr::filter(index == "SOI") |>
                         dplyr::select(date, value)) |>
    dplyr::select(date, soi3_noaa = soi3)
  snz <- dplyr::select(statsnz, date, soi3_snz = soi3, phase_snz = phase)
  cf <- stats::coef(stats::lm(soi3_snz ~ soi3_noaa, dplyr::inner_join(snz, noaa, by = "date")))
  noaa |>
    dplyr::left_join(snz, by = "date") |>
    dplyr::mutate(
      source = ifelse(is.na(soi3_snz), "NOAA (rescaled)", "Stats NZ"),
      soi3 = ifelse(is.na(soi3_snz), cf[1] + cf[2] * soi3_noaa, soi3_snz),
      phase = dplyr::case_when(!is.na(phase_snz) ~ as.character(phase_snz),
                               soi3 >= 1 ~ "La Nina", soi3 <= -1 ~ "El Nino",
                               TRUE ~ "Neutral"),
      phase = factor(phase, levels = c("El Nino", "Neutral", "La Nina"))) |>
    dplyr::filter(!is.na(soi3)) |>
    dplyr::select(date, soi3, phase, source)
}


# ---- Year-map balancing (climate scenarios; climate-impact-strategy.qmd #sec-enso) ----

#' ENSO phase of each year from the October-March mean SOI
#'
#' Same rule as the AEME counterfactual hindcast on the ENSO page
#' (website/enso-lake-rotorua.qmd, section 4): the October-March mean of the
#' 3-month SOI at or below `-thr` is El Niño, at or above `thr` La Niña. Year
#' `y` is October y-1 to March y, which falls in both calendar year `y` and
#' hydrological year `y` (Jul y-1 to Jun y), so the label serves either year
#' convention.
#'
#' @param soi_long target `soi_long` (date, soi3, phase, source)
#' @param thr threshold on the October-March mean SOI
#' @return data frame: year, soi_octmar, phase ("El Nino", "La Nina", "Neutral")
soi_year_phase <- function(soi_long, thr = 0.75) {
  d <- as.Date(soi_long$date)
  m <- as.integer(format(d, "%m")); y <- as.integer(format(d, "%Y"))
  sel <- m %in% c(10:12, 1:3) & !is.na(soi_long$soi3)
  yr <- ifelse(m >= 10, y + 1L, y)[sel]
  s <- tapply(soi_long$soi3[sel], yr, mean); n <- tapply(soi_long$soi3[sel], yr, length)
  s <- s[n == 6]
  data.frame(year = as.integer(names(s)), soi_octmar = round(as.numeric(s), 2),
             phase = ifelse(s <= -thr, "El Nino", ifelse(s >= thr, "La Nina", "Neutral")))
}

#' Annual VCSN rain (mean of a set of cells) per calendar or hydrological year
#'
#' @param vcsn_daily long VCSN table (agent, date, var, value) from `vcsn_daily`
#' @param vcsn_agents agent table from `vcsn_agents`
#' @param cells "catchment" (agents with `in_catchment`) or "lake" (within `lake_km`)
#' @param start_month 1 = calendar year; 7 = hydrological year labelled by its end year
#' @return data frame: year, rain_mm (only years with at least 360 days)
vcsn_annual_rain <- function(vcsn_daily, vcsn_agents, cells = c("catchment", "lake"),
                             start_month = 1L, lake_km = 6.5) {
  cells <- match.arg(cells)
  ag <- sf::st_drop_geometry(vcsn_agents)
  ids <- if (cells == "catchment") ag$agent[ag$in_catchment] else ag$agent[ag$dist_lake_km <= lake_km]
  r <- vcsn_daily[vcsn_daily$var == "rain" & vcsn_daily$agent %in% ids, c("date", "value")]
  r <- stats::aggregate(value ~ date, r, mean)
  d <- as.Date(r$date)
  y <- as.integer(format(d, "%Y")); m <- as.integer(format(d, "%m"))
  yr <- if (start_month == 1L) y else ifelse(m >= start_month, y + 1L, y)
  tot <- tapply(r$value, yr, sum); n <- tapply(r$value, yr, length)
  keep <- n >= 360
  data.frame(year = as.integer(names(tot))[keep], rain_mm = as.numeric(tot)[keep])
}
