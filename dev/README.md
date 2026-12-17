# Design notes

Notes for people working on reach.hydro. They are not part of the installed package. For using
it, start with the README, the vignettes and `vignette("settings-files")`.

## Where a catchment goes through the package

| Note | What it says |
|---|---|
| `rain-to-calibration-flow.md` | From rain gauges to a calibrated PDM, end to end |
| `catchment-layout-design.md` | One folder per catchment, and the numbered modules |
| `yaml-guide.md` | The YAML files and every key in them |
| `compare-rain-entry-design.md`, `compare-rain-refactor-plan.md` | The rain comparison |
| `calibration-functions-plan.md`, `calibration-log-design.md` | The calibration functions and the trial log |
| `postprocessing-plan.md`, `batch-layout-plan.md` | 7_postprocessing and the batch layout |

## Calibration decisions

| Note | What it says |
|---|---|
| `flood-response-design.md` | The flood-response objective: specification, and the 16 December 2026 review |
| `flood-response-verification.md` | Its change register and verification |
| `calibration-mask-design.md`, `mask-routes-design.md` | The mask and the peak tolerance |
| `fc-bounds-design.md` | The rainfall factor's range |
| `multi-objective.md`, `performance.md`, `snow-model.md` | Objectives, speed, the PACK snow model |

## Reference and review

| Note | What it says |
|---|---|
| `source-notes.md`, `validation.md` | Sources, numerical conventions, the validation record |
| `benchmark-protocol.md` | The PDM and LSTM benchmark protocol |
| `code-review.md`, `tier3-review.md` | Reviews |
| `roadmap.md`, `future-directions.md`, `UPCOMING_FEATURES.md` | What is planned |
