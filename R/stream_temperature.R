# Stream temperature under climate change, and the inflow columns that depend on it.
#
# The PC10 2026 loads model stream temperature from air temperature with a logistic curve fitted to
# each stream (Mohseni et al. 1998; Hamurana a seasonal cosine), set oxygen at saturation and DIC
# from alkalinity, pH and temperature (data/raw/pc10_loads_2026/README.md). A scenario therefore
# shifts each stream's temperature by its own share of the air-temperature change and recomputes
# oxygen and DIC at the new temperature. Oxygen and DIC are scaled by the ratio of the formula at
# the new and old temperature, so the PC10 conventions (their oxygen sits a constant 1.5 % above
# Benson & Krause) carry through unchanged.

#' Stream share of the air-temperature change (k, degC per degC), by project inflow name
#'
#' Seasonal slope of measured BOPRC stream temperature (monthly spot samples, 1992-2025, data target
#' `river_wq_data`) against the 7-day mean corrected ERA5 air temperature, rounded. The slopes agree
#' with the PC10 modelled TEMP (within about 0.05) and, for most streams, with the ratio of the
#' 1992-2025 stream and air trends: spring-fed streams (Hamurana, Awahou) barely respond, storm-fed
#' streams (Puarenga, Ngongotaha) take half or more. Ungauged quick flow follows the Ngongotaha and
#' slow flow the Hamurana, as in PC10. Geothermal water (25 degC) and the WWTP do not respond.
#' Analysis 18 Dec 2026 (scratchpad st1.R, st2.R). Flow-weighted mean about 0.33.
stream_temp_k <- function() {
  c(Puarenga = 0.60, Ngongotaha = 0.50, Waiohewa = 0.40, Waiteti = 0.40, Utuhina = 0.35,
    Waiowhiro = 0.30, Waingaehe = 0.20, Hamurana = 0.10, Awahou = 0.10,
    `Ungauged-Quick` = 0.50, `Ungauged-Slow` = 0.10, Geothermal = 0, WWTP = 0)
}

#' Oxygen saturation in fresh water at 1 atm (mg O2/L), Benson & Krause (1984) as in APHA 4500-O
o2_sat_mgl <- function(temp_c) {
  tk <- temp_c + 273.15
  exp(-139.34411 + 1.575701e5 / tk - 6.642308e7 / tk^2 + 1.243800e10 / tk^3 - 8.621949e11 / tk^4)
}

#' Dissolved inorganic carbon from alkalinity, pH and temperature (mmol C/m3 = umol/L)
#'
#' Fresh-water carbonate equilibria: K1 and K2 from Plummer & Busenberg (1982), Kw from Harned &
#' Owen. Alk = HCO3 + 2 CO3 + OH - H. Reproduces the PC10 `CAR_dic` within 0.1 % with the README's
#' alkalinity, 19.3 g CaCO3/m3 (386 ueq/L).
#' @param alk_ueq alkalinity, ueq/L
dic_from_alkalinity <- function(temp_c, ph, alk_ueq = 19.3 / 50.04 * 1000) {
  tk <- temp_c + 273.15
  k1 <- 10^(-356.3094 - 0.06091964 * tk + 21834.37 / tk + 126.8339 * log10(tk) - 1684915 / tk^2)
  k2 <- 10^(-107.8871 - 0.03252849 * tk + 5151.79 / tk + 38.92561 * log10(tk) - 563713.9 / tk^2)
  kw <- 10^-(4470.99 / tk - 6.0875 + 0.01706 * tk)
  h <- 10^-ph
  den <- h^2 + k1 * h + k1 * k2
  (alk_ueq * 1e-6 - kw / h + h) / (k1 * h / den + 2 * k1 * k2 / den) * 1e6
}

#' Shift one inflow's temperature by k x the air-temperature change and update oxygen and DIC
#'
#' @param df inflow data frame in project units (HYD_temp degC, CHM_oxy mg/L, CAR_dic mg C/L, CHM_ph)
#' @param d_air air-temperature change (degC), length 1 or nrow(df)
#' @param k the stream's share of the air change (stream_temp_k())
#' @return df with HYD_temp, CHM_oxy and CAR_dic updated. Oxygen is scaled only where it is above
#'   zero (the WWTP carries 0); DIC only where pH > 4 (geothermal water, pH 3, is left as is).
adjust_stream_temperature <- function(df, d_air, k) {
  if (length(k) != 1 || is.na(k)) stop("k must be one number", call. = FALSE)
  if (k == 0) return(df)
  t_old <- df$HYD_temp
  t_new <- t_old + k * d_air
  df$HYD_temp <- t_new
  if ("CHM_oxy" %in% names(df)) {
    ok <- df$CHM_oxy > 0
    df$CHM_oxy[ok] <- df$CHM_oxy[ok] * o2_sat_mgl(t_new[ok]) / o2_sat_mgl(t_old[ok])
  }
  if (all(c("CAR_dic", "CHM_ph") %in% names(df))) {
    ok <- df$CHM_ph > 4 & df$CAR_dic > 0
    df$CAR_dic[ok] <- df$CAR_dic[ok] * dic_from_alkalinity(t_new[ok], df$CHM_ph[ok]) /
      dic_from_alkalinity(t_old[ok], df$CHM_ph[ok])
  }
  df
}
