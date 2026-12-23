# Brief: climate x alum ensemble runs in the cloud (December 2026)

Read `CLAUDE.md` (repository root) and `calibration/transient/README.md` first. This brief says what to run, in what order, and what to
check before each step. Results inform downstream management decisions: state uncertainty honestly, never overstate.

## What is being run

- **Model:** GLM-AED build `2026-12-18_zoop-fix` (Linux), calibrated set-up of stage 4 (`s4l`, 24 December 2026). Zooplankton off.
- **Parameters:** the 10-member stage 4 ensemble (`members/ens01` to `ens10` in the input bundle), chosen by
  `calibration/rebuild_m29/78_ensemble_select.R` to span the posterior. **Run every member.** Do not pick a "best" member: the lowest
  logged score did not reproduce (it was a lucky draw within the score noise), and the members are equally supported.
- **Climate:** 21 branches (`--branches all`): 18 GCM x SSP, `control`, `control2026`, `nodelta`.
- **Alum:** `D0` none, `D2` half, `D1` current (`--alum D0,D2,D1`). The dose is a constant daily load (HY2022-25 mean with downtime;
  Puarenga 2,297 L/day, Utuhina 1,348 L/day), the same every day, year, branch and member.
- **Loads:** `--loads present` (the default): N and P concentrations scaled per stream and source year to the HY2017-26 flow-weighted mean;
  the WWTP is switched off. Do not use `source` unless asked.
- **Inflows:** tier T1: stream flows replay the source year; only stream temperature and O2 follow the branch. Rain on the lake follows
  the branch. There is no catchment model yet: results are the **in-lake** climate effect only. Say so in every summary.

630 runs (10 x 21 x 3), each 1988-2084 in one piece, about 5.5 GB of `output.nc` while running (deleted after the summary).

## Steps (stop and report if a check fails; do not work around it)

1. **Set up.** `bash calibration/transient/setup_linux.sh`, run the two `export` lines, get the GLM build and the input bundle
   (`transient_inputs_model.zip` and the `transient_inputs_met_*.zip` files; where they are is in the message that started you), unzip them
   into one folder.
2. **Tests.** `Rscript --vanilla tests/test_transient_runner.R` and `Rscript --vanilla tests/test_glm_exe.R`: all must pass.
3. **Input checks.** `run_scenarios.R --inputs <dir> --branches all --check-only`. Every check must pass.
4. **Reproducibility.** Run `--members ens01 --branches control --alum D1 --stop 2027-06-30`, then
   `Rscript --vanilla calibration/transient/compare_reference.R --inputs <dir> --out <out>`. It compares the historical years with the same
   run made on Windows (`reference/` in the bundle). The model is chaotic in its bottom-water terms, so it will not be identical; it must be
   within the tolerances the script prints. Report the table. If it fails, stop: the Linux build differs and the results are not
   comparable with the calibration.
5. **Pilot.** All 10 members x `control,nodelta,ACCESS-CM2_ssp370` x `D0,D1`. Check: `nodelta` minus `control` is small (both are no
   change; they differ only in the baseline year mix); ACCESS-CM2 ssp370 warms the surface by about the branch's air-temperature change
   times the lake response; D1 has lower TP than D0 in every member. Report the ensemble spread before going on.
6. **Full set.** `--members all --branches all --alum D0,D2,D1`. The command can simply be repeated after an interruption: finished
   runs are skipped. Use `--jobs` to fit the machine (the runner cuts it to fit the disk).
7. **Summaries.** The runner writes `scenario_minus_control.csv` (per member) and the ensemble tables
   `ensemble_climate_effect.csv`, `ensemble_climate_by_ssp.csv` and `ensemble_alum_effect.csv` (median, 10-90 % and full range over members,
   and the share of members agreeing on the sign), each with a `trust` grade (`variable_trust.csv`).
8. **Report** on a branch or pull request: the summary CSVs and a short `RESULTS.md` (no run outputs: they are git-ignored). Do not merge.

## Reporting rules (trust grades, `calibration/transient/variable_trust.csv`)

- **None** (NH4, cyanobacteria; alum effect on NH4 and NO3): never in headline figures or text. Cyanobacteria are never reported; use
  stratified days, anoxic days and surface temperature as the conditions that favour blooms.
- **Low** (TLI3, TLI4, TN, DRP, NO3, phytoplankton groups; the alum benefit in TLI4): direction and ensemble spread only, always with its caveat.
  TLI4 is Low because of its TN term: report the TLI terms separately beside it.
- **Medium / High:** report the ensemble median with the 10-90 % range over members, and the GCM spread.
- Alum results hold for **steady dosing, as long-run averages**. The model does not follow the lake through a change of dose (the 2018-20
  pause and HY2023-26 are graded None), so leave the first years after 1 July 2026 out of dose contrasts and do not interpret single years.
- The ensemble spread is parameter uncertainty only, and a lower bound (an iterative ensemble smoother is under-dispersed). It does not cover
  the structural problems (cyanobacteria, dosed-era DIN about 3 times observed, the dosing-pause response) or the missing catchment response.
- Never mention the size or cost of the decision: write "downstream management decisions".
