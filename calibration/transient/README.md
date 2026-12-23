# Transient climate runs (Linux or cloud)

Runs the calibrated GLM-AED folder on from June 2026 to June 2084 under each climate branch and alum scenario. Written December 2026 to replace the
pilot scripts, which were never in the repository.

**Design.** Each run is one uninterrupted simulation. It takes a finished forward run of the calibrated member as its model (namelists, parameters,
forcing), leaves everything before 1 July 2026 as it is, and appends the branch. No GLM restart is needed, and every run has the same history.

| After 1 July 2026 | Source |
|---|---|
| Hourly met | target `scenario_transient_hourly_met` |
| Stream flows and loads | the source year's untreated PC10 inflows, unscaled (delivery tier T1) |
| Stream temperature and oxygen | shifted by k × the branch's air-temperature change (`stream_temp_k()`) |
| Rain on the lake | the source day's, times the branch's rain change; deposition concentrations held |
| Alum | `alum_scenario_dose()` as a daily load, then the in-stream reaction (rule V1) |

T1 shows the **in-lake climate effect only**. Catchment flows and loads (T2, T2L) are not included yet.

## 1. Pack the inputs (computer with the targets store and the model runs)

```bash
Rscript calibration/transient/pack_inputs.R
```

Packs `control` and `ACCESS-CM2_ssp370` with member 224 (`s3l_log224`, untreated inflows from `s2l_log224_to2026`). `--branches all` packs all 21;
`--on` and `--off` choose another member. It rebuilds nothing. It stops if the scenario met predates the longwave fix of 22 December 2026, and prints
the commands to rebuild it. Needs the `targets` and `zip` packages.

## 2. Run (Linux)

```bash
bash calibration/transient/setup_linux.sh
```

Then run the two `export` lines it prints, unzip the packed files into one folder, and:

```bash
Rscript --vanilla calibration/transient/run_scenarios.R --inputs <folder> --branches control,ACCESS-CM2_ssp370 --alum D0,D1 --jobs 3 --exe <path to glm>
```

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
| `scenario_minus_control.csv` | 2027–46, 2041–60 and 2065–84, same alum scenario in both |
| `lake_`, `mass_balance_<run>.csv.gz` | GLM's own tables |
| `info_<run>.json` | GLM build, input checksums, run time |

HY2084 lacks its last day (GLM stops at the start of 30 June 2084).

Tests: `Rscript --vanilla tests/test_transient_runner.R` (no GLM needed).
