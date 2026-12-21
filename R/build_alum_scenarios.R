# Helpers to run alum scenarios on the calibrated Rotorua GLM-AED model.
# Requires calibration/00_config.R to have been sourced (provides pest_funs.R:
# fix_mixing(), fix_noncohesive(), apply_switches(), SWITCHES, MODEL, PCOLS).

ALUM_VARS <- c("ALU_ala", "ALU_alap")
# Same module set as build_calib_base_aeme() (aed_alum last, no aed_oasim) and
# the &aed_alum defaults it was built with.
ALUM_AED_MODELS <- c("aed_sedflux", "aed_noncohesive", "aed_oxygen", "aed_silica",
                     "aed_nitrogen", "aed_phosphorus", "aed_organic_matter",
                     "aed_phytoplankton", "aed_totals", "aed_alum")
ALUM_NML_FILE <- file.path("calibration", "base_build", "LID11133_rotorua",
                           "glm_aed", "aed", "aed.nml")
ALUM_DEFAULTS <- c(k_w = 0.5, k_s = 0.1, K_P = 0.3, w_ala = 0.5,
                   k_age_w = 0.0998, k_age_s = 0.0998, k_bur = 0.01,
                   k_res = 0, sigma_pH = 1, pH_opt = 6, S_ala = 0)

#' Calibrated (stage 1-3) parameter set, optionally with alum overrides.
#' @param alum named numeric of aed_alum parameters to override.
alum_param_table <- function(alum = NULL,
                             bgc_csv = "calibration/checkpoints/final/bgc_params.csv") {
  p <- utils::read.csv(bgc_csv, stringsAsFactors = FALSE)[, PCOLS]
  if (length(alum)) {
    a <- data.frame(model = MODEL, file = "aed.nml",
                    name = paste0("aed_alum/", names(alum)), value = unname(alum),
                    min = unname(alum), max = unname(alum),
                    group = NA_character_, index = NA_integer_)
    p <- rbind(p, a)
  }
  p
}

#' Scale / switch off dosing in the alum-dosed inflows.
#' @param inflows named list of inflow data frames (ALU_ala in mmol/m3).
#' @param scale multiplier on ALU_ala (0 = no alum).
#' @param streams which streams are dosed (others set to 0).
#' @param stop_date dosing set to 0 after this date (NULL = never).
#' @param start_date dosing set to 0 before this date (NULL = never).
scale_alum_inflows <- function(inflows, scale = 1,
                               streams = c("Puarenga", "Utuhina"),
                               stop_date = NULL, start_date = NULL) {
  inflows$Rainfall <- NULL
  for (nm in names(inflows)) {
    k <- if (nm %in% streams) scale else 0
    d <- inflows[[nm]]
    d$ALU_ala <- d$ALU_ala * k
    if (!is.null(stop_date))  d$ALU_ala[d$Date > as.Date(stop_date)]  <- 0
    if (!is.null(start_date)) d$ALU_ala[d$Date < as.Date(start_date)] <- 0
    inflows[[nm]] <- d
  }
  inflows
}

# ---- Future dosing scenarios (climate runs) ----------------------------------
# Documented in website/alum-future-scenarios.qmd. Every scenario is a daily
# multiplier per stream on the business-as-usual (BAU) dose, which is the mean
# daily liquid-alum volume over hydrological years 2022-2025 (2021-07-01 to
# 2025-06-30, zero-dose days included, so plant downtime is kept), applied as
# the same volume every day (since 22 Dec 2026; before that it was the mean by
# day of year, which repeated single-year outages on the same dates forever). The dose is held as a LOAD (L/day), so the annual tonnes of Al, and so
# the dose multiple, do not depend on the climate branch's flow.

#' kg Al per litre of liquid alum (density 1.323 kg/L x 4.263 % Al), as in calc_alum_inflow().
ALUM_KG_AL_PER_L <- 1.323 * 4.263 / 100

#' Scenario definitions. scale_*: multiplier on BAU for each stream. months:
#' months dosed. ramp_to: date at which a linear ramp from BAU reaches 0.
#' on_off: c(years on, years off) cycle, counted in hydrological years from
#' `from`. scale_from: date the scale applies from (BAU before it).
#' trigger: dose only in hydrological years flagged on (see alum_trigger_years()).
#' phase: 1 = initial runs (18 Dec 2026: the D0/D2/D1 dose-response set only);
#' 2 = potential future work, run only if the managers ask after seeing phase 1.
ALUM_FUTURE_SCENARIOS <- list(
  D0 = list(label = "Stop dosing",                 phase = 1, scale_Puarenga = 0,   scale_Utuhina = 0),
  D1 = list(label = "Business as usual",           phase = 1, scale_Puarenga = 1,   scale_Utuhina = 1),
  D2 = list(label = "Half dose, both streams",     phase = 1, scale_Puarenga = 0.5, scale_Utuhina = 0.5),
  D3 = list(label = "Utuhina only",                phase = 2, scale_Puarenga = 0,   scale_Utuhina = 1),
  D6 = list(label = "Phase-out by 2032 (PC10)",    phase = 2, scale_Puarenga = 1,   scale_Utuhina = 1,
            ramp_to = "2032-06-30"),
  D8 = list(label = "Trigger: dose when TLI4 > 4.2", phase = 2, scale_Puarenga = 1, scale_Utuhina = 1,
            trigger = TRUE),
  D4 = list(label = "Puarenga only",               phase = 2, scale_Puarenga = 1,   scale_Utuhina = 0),
  D5 = list(label = "Seasonal, Sep-Mar only",      phase = 2, scale_Puarenga = 1,   scale_Utuhina = 1,
            months = c(9:12, 1:3)),
  D7 = list(label = "Pulsed, 2 years on / 2 off",  phase = 2, scale_Puarenga = 1,   scale_Utuhina = 1,
            on_off = c(2, 2)),
  D9 = list(label = "Climate-compensating x1.5 from 2040", phase = 2, scale_Puarenga = 1.5,
            scale_Utuhina = 1.5, scale_from = "2040-07-01")
)

#' Hydrological year (Jul-Jun) labelled by its ending calendar year.
alum_hy <- function(dates) {
  dates <- as.Date(dates)
  as.integer(format(dates, "%Y")) + (as.integer(format(dates, "%m")) >= 7)
}

#' BAU dose: mean liquid-alum volume (L/day) for each stream, by day of year.
#' @param dosing output of read_alum_dosing() (target `alum_dosing`)
#' @param ref length-2 dates of the reference period
#' @param shape "doy" = mean of each calendar day; "constant" = the same annual
#'   amount spread evenly (the scenario default, see alum_scenario_dose())
#' @return data frame md ("%m-%d", 366 rows), Puarenga, Utuhina (L/day)
alum_bau_climatology <- function(dosing, ref = as.Date(c("2021-07-01", "2025-06-30")),
                                 shape = c("doy", "constant")) {
  shape <- match.arg(shape)
  d <- as.data.frame(dosing)
  d$Date <- as.Date(d$Date)
  d <- d[!is.na(d$Date) & d$Date >= ref[1] & d$Date <= ref[2], ]
  md <- format(d$Date, "%m-%d")
  clim <- function(x) {
    v <- tapply(x, md, mean, na.rm = TRUE)
    if (!"02-29" %in% names(v)) v <- c(v, "02-29" = unname(v["02-28"]))
    v
  }
  pu <- clim(d$puarenga_alum_l_per_day); ut <- clim(d$utuhina_alum_l_per_day)
  all_md <- format(seq(as.Date("2024-01-01"), as.Date("2024-12-31"), "day"), "%m-%d")
  out <- data.frame(md = all_md, Puarenga = unname(pu[all_md]), Utuhina = unname(ut[all_md]))
  if (shape == "constant") for (nm in c("Puarenga", "Utuhina")) out[[nm]] <- mean(out[[nm]][out$md != "02-29"])
  out
}

#' Annual model TLI3 (Burns) by hydrological year from a daily surface table.
#' Uses the 0-5 m daily means chl_surf (mg/m3), tp_surf and tn_surf (g/m3), as
#' written by run_one_transient.R. The refractory DOP/DON that the model totals
#' leave out are added back (DOPR_GM3 / DONR_GM3 in calibration/step3/step3_common.R).
#' @param min_days hydrological years with fewer days are dropped
alum_model_tli3 <- function(daily, dop_r = 0.15 * 30.974 / 1000, don_r = 9 * 14.0067 / 1000,
                            min_days = 300) {
  d <- daily[is.finite(daily$chl_surf) & is.finite(daily$tp_surf) & is.finite(daily$tn_surf), ]
  hy <- alum_hy(d$Date)
  m <- function(x) tapply(x, hy, mean)
  a <- data.frame(hy = as.integer(names(m(d$chl_surf))), n_days = as.integer(table(hy)),
                  chl = m(d$chl_surf), tp = (m(d$tp_surf) + dop_r) * 1000, tn = (m(d$tn_surf) + don_r) * 1000,
                  row.names = NULL)
  a$tl_c <- 2.22 + 2.54 * log10(a$chl); a$tl_p <- 0.218 + 2.92 * log10(a$tp); a$tl_n <- -3.61 + 3.01 * log10(a$tn)
  a$tli3 <- (a$tl_c + a$tl_p + a$tl_n) / 3
  # TLI4 when the daily table has the surface extinction coefficient: Secchi = 1.7 / Kd (as in
  # calibration/historical/tli_alum.R), annual mean Secchi, Burns TLs
  if ("extc_surf" %in% names(d)) {
    a$secchi <- m(1.7 / d$extc_surf)
    a$tl_s <- 5.10 + 2.27 * log10(1 / a$secchi - 1 / 40)
    a$tli4 <- (a$tl_c + a$tl_p + a$tl_n + a$tl_s) / 4
  }
  a[a$n_days >= min_days, ]
}

#' Trigger decision for one hydrological year: dose when the mean TLI3 of the
#' `window` years before it, plus `bias`, is above `threshold`. NA when none of
#' those years has a TLI.
#' @param tli data frame hy, tli3 (alum_model_tli3())
#' @param bias added to the model TLI3 before the comparison (e.g. to correct a known model bias)
alum_trigger_decide <- function(tli, hy_next, threshold = 4.2, window = 1, bias = 0, index = "tli3") {
  x <- tli[[index]][tli$hy %in% (hy_next - window):(hy_next - 1)]
  if (!length(x)) return(NA)
  mean(x) + bias > threshold
}

#' Hydrological years in which the trigger scenario (D8) doses, from a table of
#' annual TLI3 (one decision per year, as in run_trigger_transient.R). Years
#' with no earlier TLI take `first_on`. A run's real decisions come from the
#' chunked decision pass (GLM has no feedback), since each year's TLI depends on
#' the earlier decisions.
#' @param tli data frame hy, tli3
#' @param hy hydrological years to decide
#' @return named logical vector by hydrological year (names = hy)
alum_trigger_years <- function(tli, hy = tli$hy + 1L, threshold = 4.2, window = 1, bias = 0, index = "tli3",
                               first_on = TRUE) {
  on <- vapply(hy, function(y) alum_trigger_decide(tli, y, threshold, window, bias, index), logical(1))
  on[is.na(on)] <- first_on
  stats::setNames(on, hy)
}

#' Daily dose multiplier on BAU for each dosed stream under a future scenario.
#' Before `from` the multiplier is 1 (the caller uses the dose record there).
#' @param dates Date vector
#' @param code scenario code in ALUM_FUTURE_SCENARIOS
#' @param from first date of the scenario
#' @param trigger_on output of alum_trigger_years(), needed for trigger scenarios
#' @return data frame Date, Puarenga, Utuhina (multipliers)
alum_schedule <- function(dates, code, from = as.Date("2026-07-01"), trigger_on = NULL) {
  s <- ALUM_FUTURE_SCENARIOS[[code]]
  if (is.null(s)) stop("unknown alum scenario ", code, call. = FALSE)
  dates <- as.Date(dates); from <- as.Date(from)
  fut <- dates >= from
  hy <- alum_hy(dates)
  f <- rep(1, length(dates))                          # common time pattern
  if (!is.null(s$months))
    f[fut & !as.integer(format(dates, "%m")) %in% s$months] <- 0
  if (!is.null(s$ramp_to)) {
    end <- as.Date(s$ramp_to)
    r <- 1 - as.numeric(dates - from) / as.numeric(end - from)
    f[fut] <- f[fut] * pmax(0, pmin(1, r[fut]))
  }
  if (!is.null(s$on_off)) {
    k <- (hy - alum_hy(from)) %% sum(s$on_off)
    f[fut & k >= s$on_off[1]] <- 0
  }
  if (isTRUE(s$trigger)) {
    if (is.null(trigger_on)) stop("scenario ", code, " needs trigger_on (alum_trigger_years())", call. = FALSE)
    on <- trigger_on[as.character(hy)]
    if (anyNA(on[fut])) stop("trigger_on does not cover every hydrological year from ", from, call. = FALSE)
    f[fut & !on] <- 0
  }
  sfrom <- if (is.null(s$scale_from)) from else as.Date(s$scale_from)
  sc <- dates >= sfrom
  data.frame(Date = dates,
             Puarenga = ifelse(sc, s$scale_Puarenga, 1) * f * fut + !fut,
             Utuhina  = ifelse(sc, s$scale_Utuhina,  1) * f * fut + !fut)
}

#' Daily liquid-alum dose (L/day) for each stream: the dose record up to its
#' last date, then BAU x the scenario multiplier. Between the end of the record
#' and `from` the dose is BAU.
#' @param dates Date vector (the run's dates)
#' @param dosing output of read_alum_dosing()
#' @param code scenario code, or NULL for BAU after the record
#' @param shape daily shape of BAU, see alum_bau_climatology()
#' @return data frame Date, Puarenga, Utuhina (L/day)
alum_scenario_dose <- function(dates, dosing, code = NULL, from = as.Date("2026-07-01"),
                               ref = as.Date(c("2021-07-01", "2025-06-30")),
                               trigger_on = NULL, shape = "constant") {
  dates <- as.Date(dates)
  d <- as.data.frame(dosing); d$Date <- as.Date(d$Date); d <- d[!is.na(d$Date), ]
  clim <- alum_bau_climatology(d, ref, shape)
  i <- match(format(dates, "%m-%d"), clim$md)
  m <- if (is.null(code)) data.frame(Puarenga = 1, Utuhina = 1)[rep(1, length(dates)), ] else
    alum_schedule(dates, code, from = from, trigger_on = trigger_on)
  rec <- dates <= max(d$Date) & dates >= min(d$Date)
  j <- match(dates, d$Date)
  pick <- function(col_rec, col_clim, mult) {
    v <- clim[[col_clim]][i] * mult
    v[rec] <- d[[col_rec]][j[rec]]
    v[rec & is.na(v)] <- 0
    v
  }
  data.frame(Date = dates,
             Puarenga = pick("puarenga_alum_l_per_day", "Puarenga", m$Puarenga),
             Utuhina  = pick("utuhina_alum_l_per_day",  "Utuhina",  m$Utuhina))
}

#' Annual summary of a dose table: t Al and kL of product by hydrological year.
alum_dose_annual <- function(dose) {
  hy <- alum_hy(dose$Date)
  l <- rowsum(cbind(dose$Puarenga, dose$Utuhina), hy)
  data.frame(hy = as.integer(rownames(l)),
             t_al_Puarenga = l[, 1] * ALUM_KG_AL_PER_L / 1000,
             t_al_Utuhina  = l[, 2] * ALUM_KG_AL_PER_L / 1000,
             t_al = rowSums(l) * ALUM_KG_AL_PER_L / 1000,
             kL = rowSums(l) / 1000, row.names = NULL)
}

#' AEME's model_controls call the alum-bound P pool "ALU_alap", but libaed's
#' aed_alum names it "ALU_alp" (GLM aborts: Cannot find "ALU_alap"). Rename it
#' in the GLM namelist and inflow files of a built model.
fix_alum_var_names <- function(p) {
  fs <- list.files(p, "(glm4?\\.nml|inflow_.*\\.csv)$", recursive = TRUE, full.names = TRUE)
  for (f in fs) {
    x <- readLines(f, warn = FALSE)
    if (any(grepl("ALU_alap", x, fixed = TRUE)))
      writeLines(gsub("ALU_alap", "ALU_alp", x, fixed = TRUE), f)
  }
  invisible(fs)
}

#' Stop unless aed_alum is enabled in the namelists under `p`.
check_alum_active <- function(p, stage = "build") {
  glm <- list.files(p, "glm4?\\.nml$", recursive = TRUE, full.names = TRUE)[1]
  aed <- list.files(p, "^aed\\.nml$", recursive = TRUE, full.names = TRUE)[1]
  ok <- any(grepl("ALU_ala", readLines(glm))) && any(grepl("^&aed_alum", readLines(aed)))
  if (!ok) stop("aed_alum is not active in the ", stage, " namelists under ", p)
  invisible(TRUE)
}

#' Build + run one scenario in <root>/<tag> and return the Aeme object.
#' @param aeme_base Aeme read from aeme_base.rds (already holds alum variables).
#' @param inflows inflow list (see scale_alum_inflows()).
#' @param alum named numeric of aed_alum overrides.
#' @param alum_nml named list of non-numeric &aed_alum settings, e.g. list(simResuspension = TRUE).
#' @param start,stop,spin_up simulation window.
#' @param vars_extra additional AED variables to simulate/output.
run_alum_scenario <- function(tag, aeme_base, inflows, alum = NULL,
                              start = "2016-07-01", stop = "2021-06-30",
                              spin_up = 730, root = file.path("scripts", "alum", "runs"),
                              aed_model_sel = ALUM_AED_MODELS,
                              alum_nml_file = ALUM_NML_FILE,
                              alum_nml = NULL,
                              vars_extra = c("PHS_frp", "PHS_tp", "PHY_tchla",
                                             "CHM_oxy", "HYD_temp")) {
  p <- file.path(root, tag)
  unlink(p, recursive = TRUE); dir.create(p, recursive = TRUE, showWarnings = FALSE)

  a <- AEME::remove_inflow(aeme_base, all = TRUE)
  a <- AEME::add_inflows(a, inflows)
  a <- AEME::set_time(a, start = start, stop = stop, spin_up = spin_up)

  mc <- AEME::get_model_controls(a, use_bgc = TRUE) |>
    AEME::set_vars_sim(vars_sim = unique(c(vars_extra, ALUM_VARS)))
  idx <- mc$var_aeme %in% ALUM_VARS
  mc$inf_default[idx] <- 0; mc$initial_wc[idx] <- 0

  a <- AEME::build_aeme(path = p, aeme = a, model = MODEL, model_controls = mc,
                        ext_elev = 5, use_bgc = TRUE, mass_balance = F)
  a <- fix_mixing(a, p)
  a <- fix_noncohesive(a, p)
  n_zones <- AEME::configuration(a)[[MODEL]]$hydrodynamic$sediment$n_zones
  a <- apply_switches(aeme = a, path = p, switches = SWITCHES,
                      groups = PHYTO_GROUPS, n_zones = n_zones)$aeme

  # build_aeme(use_bgc = TRUE) writes an aed.nml without aed_alum, and GLM-AED
  # then drops the ALU_* inflows/initial conditions. apply_switches() rewrites
  # aed.nml, so re-enable the module afterwards (as build_calib_base_aeme()
  # does) and append its namelist block (must stay last).
  a <- AEME::set_glm_aed_models(a, path = p, aed_models = aed_model_sel)
  aed_file <- AEME::get_model_config_files(a, path = p)$glm_aed["aed"]
  nml <- AEME::read_nml(aed_file)
  nml[["aed_alum"]] <- AEME::read_nml(alum_nml_file)[["aed_alum"]]
  # logical/character &aed_alum settings that cannot go through the numeric
  # parameter table (e.g. simResuspension = TRUE)
  for (k in names(alum_nml)) nml[["aed_alum"]][[k]] <- alum_nml[[k]]
  AEME::write_nml(nml, aed_file)
  check_alum_active(p)
  fix_alum_var_names(p)
  
  # remove mass_balance from glm nml file
  glm_file <- AEME::get_model_config_files(a, path = p)$glm_aed["glm4"]
  nml <- AEME::read_nml(glm_file)
  nml[["mass_balance"]] <- NULL
  AEME::write_nml(nml, glm_file)

  # AEME::run_aeme(a)
  res <- aemetools::run_aeme_param(a, param = alum_param_table(alum), model = MODEL,
                                   path = p, return_aeme = TRUE)
  out <- load_output(aeme = a, path = p, keep_diag = TRUE, extra_vars = "all", 
                     zone_summary = TRUE)
  outp <- output(res)
  if (identical(res, 999)) stop("run failed: ", tag)
  # run_aeme_param() returns the Aeme object even when GLM aborted.
  if (!file.exists(file.path(p, "LID11133_rotorua", "glm_aed", "output", "output.nc")) ||
      is.null(AEME::output(res)[["ens_001"]][[MODEL]]))
    stop("GLM-AED produced no output for ", tag, " (see ", p, ")")
  out
}

#' Lake-mean (depth-averaged) daily series of simulated variables.
lake_mean_series <- function(aeme, vars, tag) {
  dplyr::bind_rows(lapply(vars, function(v) {
    d <- tryCatch(AEME::get_var(aeme, model = MODEL, var_sim = v, remove_spin_up = TRUE),
                  error = function(e) NULL)
    if (is.null(d)) return(NULL)
    d |> dplyr::group_by(Date) |>
      dplyr::summarise(value = mean(.data[[intersect(c("sim", "value"), names(d))[1]]],
                                    na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(var = v, scenario = tag)
  }))
}
