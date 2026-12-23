# Project brief: Lake Rotorua research talk (Quarto revealjs)

## KEY NOTE: why this project exists
The overarching goal of this project is to provide context for **downstream management decisions**, which will be based on the model outcome. They turn on two linked questions:
1. Is Lake Rotorua water quality predicted to **worsen** into the future under climate change?
2. If it is, can **alum dosing** be used to help offset the climate-driven effects?

Keep this in mind in all modelling, analysis and communication: results carry real decision weight, so be rigorous, state uncertainty honestly, and never overstate (or understate) what the model can support.

**Cost-sensitive wording:** never mention the size or cost of the decision (e.g. "multi-million dollar") in any output: talk, website, docs, notes, commit messages or code comments. Always call it "downstream management decisions".

## Goal
Informal 35-45 min talk to my research group giving a general overview of my work on Lake Rotorua and Plan Change 10 (PC10). The talk is **interactive and non-linear**: the audience chooses the next topic from a hub slide. The topics are separate but inherently linked.

**Headline message:** Climate change may increase the length and number of stratification events in Lake Rotorua, driving nutrient loading and algal blooms. Alum dosing has been shown to reduce phosphorus and could help mitigate those effects.

**Key questions:**
1. How will Lake Rotorua water quality change under future climate?
2. To what extent does stream alum dosing affect water quality?

## Tech stack
- Quarto `revealjs`, R, `targets` pipeline (use `tar_read()` for results; do not run `tar_make()` inside the qmd).
- Lake model: GLM-AED (General Lake Model coupled with the Aquatic Ecodynamics library). Calibration with PEST++.
- Climate data: CMIP6, SSPs `ssp126`, `ssp245`, `ssp370`, `ssp585`.

## GLM builds (read before any model run)
- Builds are chosen by `R/glm_exe.R` (versions in `builds.csv`, pins per job).
- Builds with libaed-water `6d5d297` or later (from 2026-12-18) swap the meaning of `theta_grz_zoo` and `theta_resp_zoo` in `aed_zoop_pars.csv`. Every existing parameter set was calibrated on the old meaning. Before running one on such a build, exchange the two rows, or recalibrate as described in `calibration/GLM_BUILD_zoop-fix.md`, which also has the helper functions.

## Run speed and disk use (apply to all GLM runs)
- Set `max_layers = 100` (`&glm_setup` in `glm3.nml`). Reported from testing on 24 Dec 2026: byte-identical results, a third of the disk use and 37% faster. Check that a run's nml has it before launching a batch.
- Treat any GLM write error as a failed run in any runner (e.g. a full disk), even if GLM carries on or exits normally.
- As of 24 Dec 2026 neither is built into `calibration/climate_alum/` yet. Update this line once it is.

## Climate x alum scenario runs (follow these steps every time they are rerun)
**Parameters (user decision, 24 Dec 2026): the stage 4 ensemble of 10 members** (`calibration/rebuild_m29/pest_s4l/par_s4l_ens01.csv` to `ens10.csv`, chosen by `78_ensemble_select.R`). Run every member; never pick a single "best" member (the lowest logged stage 4 score did not reproduce: the model is chaotic in its bottom-water terms and the members lie within that noise). Report period means only, as the ensemble median with its spread; single years are noise.

Two runners:
- **Linux or cloud: `calibration/transient/`** (current; follow `calibration/transient/CLOUD_BRIEF.md`). One uninterrupted run per member x branch x dose, inputs packed on Windows (`79_build_ensemble.R`, then `calibration/transient/pack_inputs.R --branches all`), a reproducibility check against the Windows build (`compare_reference.R`) before any scenario, ensemble tables with trust grades (`variable_trust.csv`, from `target_trust_s4l.csv` via `make_variable_trust.R`). Same rules as below: `--loads present`, constant dose, D0 / D2 / D1, the fixed met longwave (`pack_inputs.R` refuses stale met).
- **Windows: `calibration/climate_alum/`** (restart-based, one parameter set; the 18 Dec 2026 runs used stage 2e). Steps below.

Pipeline in `calibration/climate_alum/` (21 climate branches x alum doses D0 none / D2 half / D1 current; at most 4 cores; never run while a calibration is running). From the repository root:
1. `01_select_best.R`: picks the best member from the calibration run logs and writes the parameter set. (Stage 2e only; for stage 4 pass each ensemble file to `02_historical.R` instead.)
2. Smoke test first: `bash calibration/climate_alum/smoke.sh` (`CC_SMOKE=1`; checks the met transform, restart continuity and the alum response). Fix anything it flags.
3. `02_historical.R` (spin-up to 1 July 2026 and the restart file), then `03_prepare.R` (branch forcing and `work/queue.csv`).
4. `05_queue.R` in the background (`CC_WORKERS`, default 4; resumable; a `work/STOP` file stops it cleanly).
5. `06_summarise.R`: summary tables and `output/RESULTS.md` (keep its caveats current). It adds a trust grade per reported variable (`variable_trust.csv`) and the reporting rules, from the calibration trust table (`CC_TRUST`, made by `calibration/rebuild_m29/76_target_trust.R`). That table must be for the member the runs used: regrade it whenever step 1 picks another member. Variables graded None never go in headline figures.
6. Lake viewer data: `Rscript -e 'source("R/export_lake_viewer.R"); export_lake_viewer(push = TRUE)'`. This rebuilds `website/lake-viewer/data/bundle.js` and uploads it to OneDrive (`rotorua-pc10/website_assets/lake-viewer/`). The site build gets it from there (target `website_assets_lake_viewer_dir`).
7. Check the viewer over http, not `file://` (launch config `website-static` in `.claude/launch.json`).

Scenario inflows (tier T1, `04_worker.R`): each future day replays the flows of a source hydrological year (1980-2026, `transient_year_map`). Only stream temperature (and O2 saturation) responds to the climate branch. Rain on the lake follows the branch; stream flows do not (no catchment model yet). Nutrient loads are set by `CC_LOADS` (`cc_common.R`):
- `present` (default since 19 Dec 2026): N and P concentrations are scaled per stream and source year to the HY2017-26 flow-weighted mean, and any inflow with no flow in that period is switched off. That is the WWTP, whose direct discharge to the lake ended about 1991 and carried about 35 t P/yr. Factors are in `work/inputs/load_scale.csv`, written by `03_prepare.R`.
- `source`: replays each source year's own loads, including the WWTP years. The 18 Dec 2026 runs used this (11 of 58 scenario years carry WWTP discharge; period TP about 43.5 vs 38.5 t/yr with `present`). Report them as such.

Scenario met longwave (fixed 22 Dec 2026): `metscale::expand_met()` recomputes longwave about 7 W/m² below ERA5, which put every scenario lake cooler than the historical run (a visible step at 2026). `.finalise_delta_met()` (`R/scenario_climate_workflow.R`) now keeps the source day's ERA5 longwave plus the change `expand_met()` predicts. The 18 Dec runs used the old, low longwave. After any change to the daily scenario met: `tar_invalidate("scenario_transient_hourly_met")`, then `tar_make(names = "scenario_transient_hourly_met")`. Before a rerun, check that the `nodelta` branch's met matches the historical met file on matched source years.

Alum dose in the scenarios (user decision, 22 Dec 2026): a **constant daily dose** per stream, the HY2022-25 mean with plant downtime included. D1 = Puarenga 2,297 L/day, Utuhina 1,348 L/day (75.1 t Al/yr); D2 = half; D0 = none. It is a load, the same on every day, year and climate branch, and is never resampled with the inflows. Set by `CC_DOSE` (`cc_common.R`, default `constant`) and by `shape = "constant"` in `alum_scenario_dose()` (`R/build_alum_scenarios.R`). `CC_DOSE=doy` is the old mean by calendar day, which repeated single-year outages every year; the 18 Dec 2026 runs used it. Do not put runs with different dose shapes in the same `output/runs` (the queue does not check this).

`05_queue.R` refuses to mix load modes in `output/runs`. Before a rerun in another mode, rename `output/runs` (e.g. to `output/runs_source`), then rerun `03_prepare.R` and the queue (`02_historical.R` only if the model changed).

Git rules: `bundle.js` is never committed (it changes often), and neither are the run outputs (`work/`, `output/runs/`, `*.parquet`, `annual_metrics.csv`), all git-ignored. Commit only scripts, the small summary CSVs and `RESULTS.md`. If the GLM build, parameter set or alum calibration changes, rerun from step 1 and say so in `RESULTS.md`.

## Talk structure (file order matters: right arrow should still make sense)
1. **Opening (linear, ~5 min):** Short version, What is PC10?, PC10 lake modelling questions, "How it all fits together" concept map.
2. **Hub** (`#hub`): links to the four modules (~6 min each) plus the closing section. Visited links get greyed out.
3. **Modules** (each: core slides, "Go deeper?" slide, "Connections" slide ending with a link back to hub):
   - Lake Modelling (`#model-core`): question, workflow, models, calibration result. Deep dives: Frequentist vs Bayes (`#bayes`), PEST++ (`#pestpp`).
   - Data (`#data-core`): sources, management, access. Deep dive: observation uncertainty (detection limits, algal blooms). CMIP6 is covered in Climate, so link to it.
   - Alum dosing (`#alum-core`): what it is, how it works, modelling and calibration impact.
   - Climate change (`#climate-core`): CMIP6, methodology and bias correction, impacts.
4. **Closing (linear): "What can we actually say?"** (`#synthesis`). Uncertainty as the synthesis: observation, climate, model (parameter and structural), then combined. Includes a "which dominates?" poll of the room, then a conclusion slide.
5. **Lessons and tips** (~3 min, take questions).

Dependencies: Data and Climate feed the lake model; alum modelling depends on the lake model. Keep results inside each module so skipping a module does not break the story. Uncertainty is NOT covered in the modelling module; it is deferred to the closing section.

## Implementation notes
- YAML: `hash: true`, `slide-number: true`, `controls: false`, `include-after-body: hub.html`.
- `hub.html` holds: a fixed centred "Hub" button (`#hub-button`, `left: 50%; transform: translateX(-50%)`) shown only on slides between `#hub` and `#synthesis` using `Reveal.getIndices()`; click calls `Reveal.slide()`; marks `a.hublink` as `.visited` on click.
- Unique slide IDs for every link target. Avoid duplicate titles (overview mode gets confusing).
- Borrowed images: wrap the credit in `::: {.credit}` (small, right-aligned, 0.4em, 60% opacity) and download images locally rather than hotlinking. xkcd #1132 (Frequentists vs Bayesians) is CC BY-NC 2.5, credit Randall Munroe.
- Maps: `tmap` in view mode (`tmap_mode("view")`, tmap v4 uses `fill =`). Tiles need internet, so keep a static fallback slide. Store `sf` objects as targets and build the map in the qmd.
- Figures: store data in targets, plot in the qmd. Use the Okabe-Ito palette (orange `#D55E00`, blue `#0072B2`), large base font for projector use.

## Hypothesis figure (schematic, made-up values until real results exist)
Tile plot (`geom_tile` + `scale_fill_gradient2`, midpoint 0, symmetric limits):
- x: period (`2015-2040`, `2041-2070`, `2071-2100`)
- y: SSP scenario
- fill: change in TLI (delta), relative to a stated baseline (e.g. historical 1995-2014)
- facets: alum dosing (current dose, half dose, none)

Remove cell labels on the hypothesis slide so it does not look like a result. Replace the fake `delta_tli` with the real target (columns: `period`, `ssp`, `alum`, `delta_tli`) for the results version. Later option: show GCM spread or hatch cells where models disagree on sign.

## Still to do
- Fill in Alum, Data and Climate modules; write Connections slides for each.
- Write the four uncertainty slides in the closing section.
- Replace the placeholder mermaid concept map with the real connections (clean, non-looping).
- Fix typos in the draft; drop the "1." numbering on the modelling "Where to start" slide.
- Add `tar_quarto()` to `_targets.R` and confirm `tar_read()` finds the store from the qmd folder.
- Prepare offline fallbacks (map screenshot, local images) and rehearse hub navigation once.
