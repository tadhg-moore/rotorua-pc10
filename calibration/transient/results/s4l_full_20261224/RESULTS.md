# Full set: 10 stage 4 members x 21 climate branches x 3 alum doses (24 December 2026)

630 runs, none failed. Six climate models, each under SSP126, SSP245 and SSP370, plus `control` (climate of 1997-2026 held), `control2026` and `nodelta`; alum doses D0 (none),
D2 (half) and D1 (current, constant 75.1 t Al/yr). SSP585 was not run. Provenance is in `MANIFEST.json`; the daily results go to OneDrive
(`rotorua-pc10/transient_runs/s4l_full_20261224/`). The tables here are made by `calibration/transient/report_tables.R` from the archive's `annual.csv.gz`.

**In-lake climate effect only (tier T1):** stream flows and nutrient loads do not respond to the climate. There is no catchment model yet, so this is not the total effect of
climate change on the lake.

## What the runs support

1. **Worse under climate change?** Yes for stratification, bottom-water anoxia and chlorophyll-a: they rise in all 18 climate branches, and grow with the SSP. For total
   phosphorus (TP) it depends on the warming: no clear rise under SSP126, mixed under SSP245, a rise under SSP370 whose size is very uncertain.
2. **Can alum help offset it?** For TP and chlorophyll-a, yes in these runs. With the current dose both stay below the no-alum, control-climate lake in every run (2065-84 means). Half the dose
   does this for TP (in 97 % of the SSP370 runs in the last decade, 2075-84), but for chlorophyll-a only in about two thirds of the SSP370 runs.
3. **What alum does not do.** It does not stop the longer stratification and anoxia. Nor does it stop chlorophyll-a rising: a lake kept on the current dose still gets worse than the
   same dosed lake without climate change.

## Climate effect in 2065-84: scenario minus control at the same dose

Median of the six climate models (lowest to highest model); each model is first the median over the 10 members.

| Variable (trust) | Alum | SSP126 | SSP245 | SSP370 |
|---|---|---|---|---|
| Surface temperature, degC (High) | D1 | +0.5 (0.3 to 1.0) | +1.1 (0.8 to 1.7) | +1.6 (1.1 to 2.1) |
| Stratified days per year (High) | D1 | +15 (9 to 30) | +31 (24 to 51) | +45 (30 to 63) |
| Anoxic days per year (High) | D1 | +12 (4 to 23) | +25 (21 to 46) | +38 (25 to 61) |
| Chlorophyll-a, ug/L (Medium) | D0 | +1.0 (0.4 to 1.8) | +2.2 (1.6 to 3.2) | +3.0 (2.0 to 4.2) |
| | D2 | +0.7 (0.2 to 1.6) | +2.0 (1.3 to 3.8) | +3.2 (1.9 to 5.3) |
| | D1 | +0.9 (0.3 to 1.7) | +1.9 (1.4 to 3.5) | +2.9 (1.8 to 4.9) |
| TP, mg/m3 (High; see caveat 2) | D0 | -1.2 (-1.5 to +1.7) | +0.9 (-0.5 to +12.9) | +8.6 (1.5 to 27.7) |
| | D2 | -2.8 (-3.3 to -1.5) | -2.9 (-3.3 to +0.4) | -0.8 (-2.2 to +5.2) |
| | D1 | +0.2 (-0.1 to +0.8) | +0.9 (0.5 to 2.8) | +1.9 (0.9 to 5.7) |

Control climate, 2065-84 (median over members): 90 stratified and 42 anoxic days (D1); TP 34 (D0), 19 (D2), 9 (D1) mg/m3; chlorophyll-a 15.5, 11.3, 6.6 ug/L.
Earlier periods and the other variables are in `climate_effect_by_ssp.csv`, each climate model with its member spread in `climate_effect_by_branch.csv`.

TLI4 (Low, because of its TN term), direction only: up in nearly every run with the current dose, and under SSP245 and SSP370 with none. With half the dose it is
down under SSP126, mostly down under SSP245 and mixed under SSP370, following TP and TN (caveat 3).

## Alum effect in 2065-84 (trust for alum effects: Medium)

Ratio to the no-alum lake, median of the six climate models (lowest to highest).

| | Dose | SSP126 | SSP245 | SSP370 |
|---|---|---|---|---|
| TP, against no alum in the **same** climate | D2 | 0.49 | 0.47 | 0.43 |
| | D1 | 0.28 | 0.28 | 0.25 |
| TP, against no alum in the **control** climate | D2 | 0.48 (0.47 to 0.51) | 0.48 (0.47 to 0.57) | 0.53 (0.49 to 0.71) |
| | D1 | 0.27 (0.26 to 0.28) | 0.28 (0.27 to 0.35) | 0.31 (0.28 to 0.43) |
| Chlorophyll-a, against no alum in the **same** climate | D2 | 0.74 | 0.76 | 0.79 |
| | D1 | 0.44 | 0.46 | 0.50 |
| Chlorophyll-a, against no alum in the **control** climate | D2 | 0.78 (0.75 to 0.83) | 0.86 (0.81 to 0.97) | 0.93 (0.85 to 1.05) |
| | D1 | 0.46 (0.43 to 0.51) | 0.53 (0.50 to 0.62) | 0.59 (0.52 to 0.69) |

Below 1 in the control-climate rows means that the dose more than offsets the in-lake climate effect. Runs below 1 for chlorophyll-a with half the dose: 100 % (SSP126), 92 % (SSP245)
and 68 % (SSP370); all other cells 100 %.

## The pilot was the most extreme branch

ACCESS-CM2 SSP370, used in the pilot, warms the lake most of all 18 branches. Its TP rise without alum (+27.7 mg/m3) is about three times the SSP370 median (+8.6), and more than
twice that of any other climate model in SSP370 (1.5 to 13.6). Do not quote the pilot figures as typical.

## Checks

- **Complete:** 630 of 630 runs, no missing values; the 60 pilot runs were repeated in this set and match the first pilot in every column it had.
- **History:** identical in all 63 runs of each member up to HY2026, so branches and doses differ only from 1 July 2026.
- **`nodelta` minus `control`:** -0.13 degC, about -3 stratified days, TP within 0.5 mg/m3: small beside the scenario effects.
- **Dose order:** TP falls from D0 to D2 to D1 in every branch and member (2065-84).
- **Windows comparison** (one reference run): 12 of 13 period means within tolerance; TP 1.18 % lower on Linux (tolerance 1 %).

## Caveats

1. **Spread:** the climate-model range comes from six models and is not a probability range. The members differ in biology, sediment and alum parameters, not in physics, so their spread
   is a lower bound for parameter uncertainty and says nothing about uncertainty in the lake's warming. Structural uncertainty and catchment change are not covered.
2. **Late TP rise without alum:** under SSP370 the median rise is +2.1 mg/m3 in 2065-74 and +14.6 in 2075-84 (models: 2.8 to 44.5). It comes with long anoxia, and the potential
   sediment release rate is a fixed parameter, so the sediment never runs out of phosphorus. The direction is better supported than the size. The trust grade covers the past record,
   not this state.
3. **TP falls slightly in some warmer runs** (SSP126 without alum, and mostly with half the dose). The cause has not been traced; do not present it as a benefit of warming.
4. **Clarity: do not report a climate effect.** The change in Secchi depth is about 0.1 m or less in every climate model and rests on suspended sediment, for which there are no observations (see the pilot's
   `RESULTS.md`, caveat 3).
5. **Baseline:** compare with `control`, never with recent years: the replayed years (1980-2026) are cooler than HY2007-26.
6. **Alum:** steady dosing and long-run averages only. The alum rates are weakly identified by the calibration, and the model does not follow the lake through changes of dose.
   Two doses do not show where between them a target would be met.
7. **Not reported:** cyanobacteria and NH4 (trust None), so the chlorophyll-a result says nothing about toxic blooms.
