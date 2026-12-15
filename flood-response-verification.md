# Flood-response calibration: change register, verification and review summary

Baseline: reach.hydro 0.77.0, commit 22724d4b. Three stacked branches:
`claude/epic-edison-ty15wq` (A: specification, catalogue, reference objective),
`claude/flood-response-integration` (B: wiring) and `claude/flood-response-native` (C: compiled
kernel). No pull request is open and nothing is merged. The design and its decisions are in
`flood-response-design.md`.

## Change register

| Area | Change | Files |
|---|---|---|
| Catalogue | Events, baselines, peaks, windows, classes, weights, fixed before the search | `R/flood_response_prepare.R` |
| Objective | Components response, peak, timing, shape, volume, false; fixed scales; composite | `R/flood_response_objective.R` |
| Events | `.screened_events()` extracted from `.event_windows()`, behaviour unchanged | `R/event_objective.R` |
| `calibrate_pdm()` | `objective = "flood_response"`, `flood_settings`, `constraint`; L-BFGS-B warning; band into the catalogue | `R/configuration_part2.R` |
| Staged route | `pdm_stages(flood = TRUE, refine = TRUE)`; stage C reference is the fit before the flood stages | `R/staged.R` |
| Multi-objective | `flood_response_loss` in `calibrate_pdm_multi()` | `R/calibrate_multi.R` |
| Project | `log_auto_calibration()` accepts the objective and constraint; entry stores the catalogue record | `R/project_entries.R` |
| `site.yml` | `flood_response:` block, off by default | `R/site_settings.R`, `R/calib_calibrate.R`, `inst/examples/site.yml` |
| Report | Classes, weights, components, events scored and left out, stage C limits | `R/project_report.R` |
| Diagnostics | `flood_diagnostics()`, flags, `freeze` for validation | `R/flood_response_objective.R` |
| Native | `pdm_flood_losses()` in the C core, cpp11 binding, R fallback option | `src/pdm_core.c`, `src/pdm_core.h`, `src/flood.cpp` |
| Scripts | Loss-form comparison; real-catchment benchmark | `inst/scripts/` |

No default changed. Every new behaviour is off unless asked for.

## Verification evidence

All results are from this environment, on hand-built and synthetic data.

- **Existing objectives unchanged.** `rmse`, `nse`, `log_rmse`, `log_nse`, `boxcox`, `threshold`
  and `events` were run with fixed seeds at the base commit and on the integration branch. The
  returned objective values and parameters are bit-identical for all seven.
- **Unit tests.** `test-flood-response.R` (124 expectations) on hand-built hydrographs: a perfect
  hydrograph scores zero; a response of 5 on a rise of 80 gives a response ratio of 5/80 with a
  zero absolute peak error; timing in response times and capped; multi-peak splitting; masks,
  rating band, unit invariance, event-order independence, time-step invariance, class weighting,
  sparse and empty classes, NA handling.
- **Calibration tests.** `test-flood-response-calibrate.R`: DDS recovers a known time delay of 2
  hours (to 0.15 h) on a noiseless synthetic record; the truth scores below 1e-9; the staged
  route, stage C, the project log and report, `site.yml`, the multi-objective loss and frozen
  boundaries all run and reproduce (`verify_project(rerun = TRUE)` passes).
- **R and C agree.** `test-flood-response-native.R`: kernel and reference match to 1e-12 on
  default settings, six setting variants, masked windows and flat-topped flows.
- **Full suite on part A.** 9,560 expectations, 2 failed, 45 errors, all in
  `test-reach-io-compat.R`, `test-reach-hydro.R` and `test-logo.R`, caused by the stand-in
  reach.io in this environment; the same failures occur on a clean `origin/main`.
- **Lint.** New code is clean except findings that were already in the touched files. The
  complexity of `calibrate_pdm()` fell from 24 to 23; of `.multi_metrics()` rose from 17 to 18.
- **Compile.** The core compiles with `gcc -std=c99 -O2 -Wall -Wextra -pedantic` with no warning
  from the new code. Not run: the Windows toolchain, `R CMD check`.

## Loss form

Squared and absolute relative error were compared on three synthetic catchments, calibrated and
then scored on a second record (`inst/scripts/flood_response_loss_form.R`). The forms differ by
at most about 20% of a small loss, with the same median timing error. The default stays squared.
Three catchments and one noise level rule out a large effect and no more.

## Performance

Ten-year hourly synthetic record (87,600 steps), one model run about 0.06 s.

| Scorer | 282 events | 2,343 events |
|---|---|---|
| First R reference | 31 ms after the first fix; 2.3 s before it on 2,343 events | 2.3 s |
| R after removing per-event data frames | 31 ms | 0.32 s |
| Compiled kernel | 2.6 ms | 10.5 ms |

The kernel takes scoring from 39% of a trial to 4% at 282 events. Measured on a debug build, one
machine. Nothing here times a real calibration end to end.

## Limitations

- **No real catchment has been run.** Everything above shows the code does what the design says.
  It does not show that the objective improves a forecast. `inst/scripts/flood_response_benchmark.R`
  is the test to run: four routes fitted on a calibration window and scored on a held-out one on
  frozen class boundaries.
- Class weights, tolerances, profile weights and window rules are experimental decisions, not
  published values. Class names from QMED or event quantiles are flood-magnitude classes, never
  warning performance; only supplied thresholds are labelled as warning classes.
- Stage C is a feasibility ranking, not a hard constraint. A start already outside the limits is
  pulled back towards them and the record says so.
- The catalogue depends on `find_events()` and its screen. A merged flood with two physical
  responses is split by a fixed rule.
- `calibrate_pdm_multi()` scores the loss on tolerance scales only; `scale = "reference"` is
  refused there.
- The flood-response loss changes in steps, so L-BFGS-B is not appropriate; DDS is the route used
  in every test.
- Operational readiness is not claimed.

## Review summary

Two assumptions deserve independent challenge before use. First, that the baseline rule (median
before the event) is stable on real, noisy gauges. Second, that class-stratified weights behave
with the small flood counts of short records; the report and `flood_diagnostics()` flag empty
classes, thin classes and one influential event, and a person should read them.
