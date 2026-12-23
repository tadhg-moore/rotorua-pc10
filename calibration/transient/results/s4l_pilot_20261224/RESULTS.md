# Pilot: 10 stage 4 members, one climate scenario (24 December 2026)

**A test of the method, not a projection.** One climate model and one scenario (ACCESS-CM2, SSP370), `control` and `nodelta`, each with no alum (D0) and the
current dose (D1): 60 runs, none failed. Provenance is in `MANIFEST.json`; the daily results are on OneDrive (`rotorua-pc10/transient_runs/s4l_pilot_20261224/`).

**In-lake climate effect only (tier T1):** stream flows and nutrient loads do not respond to the climate. There is no catchment model yet.

## Climate effect: scenario minus control, 0-6 m or as named, median (10-90 % over members)

| Variable (trust) | Alum | 2027-46 | 2041-60 | 2065-84 |
|---|---|---|---|---|
| Surface temperature, degC (High) | D1 | +0.9 | +1.3 | +2.1 |
| Stratified days per year (High) | D1 | +30 (29 to 31) | +45 (43 to 46) | +63 (62 to 64) |
| Anoxic days per year (High) | D1 | +27 (25 to 29) | +42 (41 to 45) | +61 (58 to 63) |
| TP, mg/m3 (High; see caveat 2) | D0 | +1.4 (0.8 to 3.0) | +4.7 (2.6 to 6.7) | +27.7 (24.2 to 35.1) |
| | D1 | +0.7 (0.6 to 1.1) | +1.5 (1.2 to 1.9) | +5.7 (3.2 to 7.3) |
| Chlorophyll-a, ug/L (Medium) | D0 | +2.0 (1.8 to 2.4) | +2.9 (2.6 to 3.3) | +3.8 (3.4 to 4.7) |
| | D1 | +1.7 (1.4 to 1.9) | +2.7 (2.6 to 3.1) | +4.9 (4.3 to 5.3) |

TLI4 (Low, because of its TN term) rises in every member, period and dose: direction only.

## Alum: TP in 2065-84, median over members (range), mg/m3

| | No alum | Current dose |
|---|---|---|
| Control climate | 34 (30 to 38) | 9 (8 to 10) |
| ACCESS-CM2 SSP370 | 62 (55 to 72) | 15 (11 to 17) |

In these runs TP with alum under the warmer climate stays below TP without alum under the control climate, in every member. Alum does not remove the change in
stratification: stratified days rise as much with it as without it. The alum effect on TP is graded Medium.

## Checks

- **Handoff at 1 July 2026:** on matched source hours the no-change forcing equals the historical forcing on average (longwave difference below 0.001 W/m2). Matched
  years differ by -0.016 to -0.023 degC, -1 to -4 stratified and -1.5 to -3 anoxic days (range over the 10 members).
- **History:** identical in all runs of a member.
- **`nodelta` minus `control`:** -0.13 degC (air -0.19 degC), -3 to -5 stratified days, TP within 1 mg/m3 (median within 0.3).
- **Windows comparison:** 12 of 13 period means within tolerance; TP 1.18 % lower on Linux (tolerance 1 %). See `../../REPRODUCIBILITY.md`.

## Caveats

1. **Spread:** the members differ in biology, sediment and alum parameters, not in physics, so the spread says nothing about uncertainty in the warming. It is a lower
   bound for parameter uncertainty and leaves out the spread between climate models.
2. **Late TP rise without alum:** it comes mostly from 2075-84 (77 against 33 mg/m3 in the control; 47 against 36 in 2065-74), with 100 to 170 anoxic days in the
   warmest years. The potential sediment release rate is a fixed parameter, so the sediment never runs out of phosphorus. The trust grade covers the past record, not this state.
3. **Clarity: do not report yet.** Secchi depth changes by less than 0.1 m although chlorophyll-a rises by 4 to 5 ug/L. Traced in a repeat of all
   60 runs with the parts of light extinction saved (2065-84 minus control, median of 10 members): phytoplankton add 0.03 (D0) to 0.05 (D1) 1/m, but about 16 %
   less resuspension under longer stratification removes 0.04 1/m of sediment shading, in every member. The offset rests on the model's suspended sediment, for
   which there are no observations. GLM's written light extinction is also slightly too low on some days (README, "Light"); corrected, the median change in
   Secchi is +0.05 m (D0) and -0.03 m (D1) instead of +0.06 and -0.01 m. All other results of the repeat are identical to the first pilot.
4. **Baseline:** compare with `control`, never with recent years. The replayed years (1980-2026) are cooler than HY2007-26, and HY2027 replays the cool HY1983.
5. **Alum:** steady dosing and long-run averages only. The model does not follow the lake through changes of dose.
6. **Not reported:** cyanobacteria and NH4 (trust None).
