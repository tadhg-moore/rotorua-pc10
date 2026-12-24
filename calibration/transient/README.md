# Transient climate runs (Linux or cloud)

Runs the calibrated GLM-AED folder on from June 2026 to June 2084 under each climate branch and alum scenario. Written December 2026 to replace the
pilot scripts, which were never in the repository.

**Design.** Each run is one uninterrupted simulation. It takes a finished forward run of the calibrated member as its model (namelists, parameters,
forcing), leaves everything before 1 July 2026 as it is, and appends the branch. No GLM restart is needed, and every run has the same history.

| After 1 July 2026 | Source |
|---|---|
| Hourly met | target `scenario_transient_hourly_met`, on the UTC clock of the calibrated folder, times the calibrated `MET_*` factors (as the folder's own met; `pack_inputs.R` checks they reproduce it) |
| Stream flows | the source year's untreated PC10 inflows (delivery tier T1) |
| Stream N and P loads | `--loads present` (default): concentrations scaled per stream and source year to the HY2017–26 flow-weighted mean; the WWTP (no flow since about 1991) off. `--loads source`: the source year's own loads |
| Stream temperature and oxygen | shifted by k × the branch's air-temperature change (`stream_temp_k()`) |
| Rain on the lake | the branch's daily rain x the lake area (from the calibrated record, about 85.9 km²), at the 3-day mean air temperature; deposition concentrations held (as `calibration/climate_alum/04_worker.R`) |
| Alum | `alum_scenario_dose()`: a constant daily load (HY2022–25 mean with downtime; D1 = Puarenga 2,297, Utuhina 1,348 L/day, D2 half, D0 none), then the in-stream reaction (rule V1) |
| Parameters | the 10-member stage 4 ensemble (`members/ens01`–`ens10`, `--members`); every member runs every branch and dose |

T1 shows the **in-lake climate effect only**. Catchment flows and loads (T2, T2L) are not included yet.

## 1. Pack the inputs (computer with the targets store and the model runs)

```bash
Rscript calibration/transient/pack_inputs.R
```

Packs `control` and `ACCESS-CM2_ssp370` with the stage 4 ensemble: the shared model folder from `s4l_ens01`, each member's `glm4.nml` and
`aed/` from `runs/s4l_ens01`–`s4l_ens10` (built by `calibration/rebuild_m29/79_build_ensemble.R` from the members `78_ensemble_select.R`
chose), untreated inflows from `s4l_best_off`. `--branches all` packs all 21; `--members none` packs `--on` alone. Members must share
their inflows and met with `--on` (checked). It rebuilds nothing. It stops if the scenario met predates the longwave fix of 22 December 2026, and prints
the commands to rebuild it. Needs the `targets` and `zip` packages.

## 2. Run (Linux)

```bash
bash calibration/transient/setup_linux.sh
```

Then run the two `export` lines it prints, unzip the packed files into one folder, and:

```bash
Rscript --vanilla calibration/transient/run_scenarios.R --inputs <folder> --branches all --alum D0,D2,D1 --members all --jobs 3 --exe <path to glm>
```

The cloud runs follow `CLOUD_BRIEF.md` (order of runs, checks, reporting rules). Before the scenarios, check the platform with
`compare_reference.R` (historical-period means against the same run on Windows, tolerances set from the model's own chaotic noise).

`--branches all` runs every packed branch. Without `--exe` the build comes from OneDrive (`R/glm_exe.R`). Repeat the command after an interruption:
finished runs are skipped unless their inputs, code or GLM build changed. `output.nc` is deleted after each summary (about 5.5 GB for
1976–2084 with `--max-layers 100`, which gives the same results as 300); the number of runs at a time is cut to fit the disk. Use one platform for a scenario and its control.

Before running, the script checks that the dose record and rule V1 rebuild the model folder's dosed inflows, and that the scenario met has the same clock
and a similar level as the folder's met. It stops if either fails.

## Results (`calibration/transient/runs/`, git-ignored)

| File | Content |
|---|---|
| `daily_<run>.rds` | Daily summary: level, temperature, oxygen, nutrients, chl-a, phytoplankton groups, light, lake-wide sediment and alum terms |
| `annual_<run>.csv` | Hydrological years: means, TLI3, TLI4, stratified and anoxic days, longest spells |
| `scenario_minus_control.csv` | 2027–46, 2041–60 and 2065–84, same member and alum scenario in both |
| `ensemble_climate_effect.csv` | the same over members: median, 10–90 %, range, share agreeing on the sign, trust grade |
| `ensemble_climate_by_ssp.csv` | pooled over the GCMs of each SSP |
| `ensemble_alum_effect.csv` | D0 minus each dose by branch and period, over members, with the alum trust grade |
| `lake_`, `mass_balance_<run>.csv.gz` | GLM's own tables |
| `info_<run>.json` | GLM build, input checksums, run time |

Trust grades: `variable_trust.csv` (`make_variable_trust.R` from `target_trust_s4l.csv`, the calibration trust table of the stage 4
ensemble). Regrade when the parameters change. Single years are dominated by the model's chaotic noise (a 10⁻⁹ parameter change moves
single-year anoxic days by up to 32); report period means only.

**Light.** `kd_water`, `kd_ss`, `kd_phy` and `kd_om` are the parts of light extinction (0-6 m, 1/m), rebuilt from the model's own formula; `kd_calc` is their sum.
GLM's own value (`kd`) is too low on some days, because a layer formed after the last water-quality step is written with the clear-water value only. `secchi` uses
`kd`, as the calibration did; `secchi_calc` uses `kd_calc`. `ss1`, `ss2` (g/m3), `poc`, `doc` (g C/m3) and `NCS_resus` show the suspended matter. These are
diagnostics without a trust grade: there are no suspended-solids observations to check them against.

HY2084 lacks its last day (GLM stops at the start of 30 June 2084).

Tests: `Rscript --vanilla tests/test_transient_runner.R` (no GLM needed).

## Storing results

```bash
Rscript --vanilla calibration/transient/collect_runs.R --inputs <folder> --out <runs> --to <archive folder> --name <run set> --commit <commit the runs used>
```

Run sets are kept on OneDrive in `rotorua-pc10/transient_runs/<run set>/`. The cloud machine has no OneDrive login, so the archive is downloaded from the
session to a computer that has one, into one folder, and stored from there (repository root):

```r
source("R/transient_runs.R")
store_transient_runs("<folder with the downloaded files>")                 # checks every file, uploads, checks again
d <- get_transient_runs("<run set>", daily = "ens01")                      # tables, and daily results of the members named
x <- read_transient_daily(d, "ens01", "ACCESS-CM2_ssp370", "D1")
```

The small tables kept in the repository (`results/<run set>/`) are made from the archive's `annual.csv.gz`:

```bash
Rscript --vanilla calibration/transient/report_tables.R --archive <archive folder>/<run set> --to calibration/transient/results/<run set>
```

A run set is never overwritten. For the website or a target, use `sync_onedrive_file()` on the table needed, for example
`rotorua-pc10/transient_runs/<run set>/ensemble_climate_effect.csv`. Summary tables and `RESULTS.md` are also committed to this repository.

Cloud machines are temporary: archive a run set and copy it off the machine as soon as it finishes. What others need to repeat the runs, and what is
still missing, is in `REPRODUCIBILITY.md`.
