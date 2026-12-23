# Can someone else repeat the climate x alum runs?

State on 24 December 2026. **Not yet from public sources alone:** the source of the alum module is not public.

| Part | Open and available? | Where, and which version |
|---|---|---|
| Runner, checks and summaries | Yes, GPL-3 | this repository; each archive names the commit and checks it against the code hash stored with every run |
| R 4.5.3 and libraries on Linux | Yes | `environment-linux-64.lock`: exact conda-forge builds with checksums, installed by `setup_linux.sh` |
| GLM and the public AED modules | Yes, GPL-3 | `limnotrack/GLM` 2b2ee31, `limnotrack/libaed-water` 6d5d297 (`glm_sources.csv`) |
| **Alum module `aed_alum`** | **No** | `AquaticEcoDynamics/libaed-dev` efcf1ff, a private repository. Every run uses it, D0 included (the alum dosed before July 2026) |
| **Linux build of GLM** | **Not public** | The exe is known by its SHA-256 only. The public `limnotrack/GLM` has a workflow for the Windows build, not for this one |
| Packages that prepare the inputs (Windows) | Yes | `renv.lock`; AEME, metscale and bathytools are public on GitHub |
| **Packed inputs** | **Not deposited** | checksums in `inputs.csv` of each archive. The right to republish the VCSN rain, the climate-model data and the PC10 loads has to be checked first |
| **Run outputs** | **On request only** | kept on OneDrive (`rotorua-pc10/transient_runs/`; decision of 24 December 2026); summary tables are in this repository |
| **Calibration scripts** | **Partly** | The 10 parameter files are here. Not in the repository: `04_build_runs.R`, `05_run.sh`, `15_calib_s2.R`, `74_pest_s4l_setup.R`, `75_calib_s4l.R` and other steps of `calibration/rebuild_m29/` |

The exe also contains other private AED+ modules (riparian, light). They are not in this set-up's `models` list, so a public build can leave them out.

## To close the gaps

1. Ask the AED developers to release `aed_alum.F90` (or agree to its release) under GPL-3, for example in `limnotrack/libaed-water`.
2. Build GLM from public repositories only, with a public Linux workflow, and pass `compare_reference.R` with that build.
3. Add the missing calibration scripts to this repository.
4. Give others access to the packed inputs, the GLM build and the run archive, once the data licences allow it. OneDrive is not open: publication may
   need a public copy, and the archives are already in a form that can be deposited as they are.

## What repeats exactly

The same exe, inputs and package lock gave identical results in repeated runs on one machine. Another build or platform does not: the model is
chaotic in its bottom-water terms. On 23 December (UTC) member ens01 (control, D1) was compared with the Windows run over HY1990-2026. Twelve of 13
means were within tolerance; TP was 1.18 % lower on Linux (tolerance 1 %). Twelve Linux runs with parameters changed by less than 1e-8 spread over 1.3 %
in TP; the Windows value lay 0.4 % above the highest. Most of the difference is in HY1990-93. So compare period means and scenario differences
made on one platform, never single years.

## Archive of a run set

`collect_runs.R` packs finished runs into CSV and JSON with a manifest, input checksums and `SHA256SUMS`. It refuses a set whose runs differ in code,
inputs, build or settings, or that was not made by the commit given.
