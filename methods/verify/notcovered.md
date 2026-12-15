PASS

Passes after one correction. Claims checked against methods/*.qmd and R/.

| Claim | Evidence | Result |
|---|---|---|
| flow_stats, baseflow_separate, q_n_day called by no function | grep of R/, tools, inst, src; inline callers() run in R returns character(0) for all three | Pass |
| Functions in R/flow_statistics.R (FDC, annual maxima, POT, monthly, deficits, recession) | File lists them | Pass |
| Listed in README and reference | README.md, _pkgdown.yml | Pass |
| Module 3 has its own flood and baseflow-index routines | 03-checks.qmd, find_events | Pass |
| correct_state, state_updater, three schemes, state_correction only when given, no pipeline function gives it | R/updating.R, hindcast.R, grep of calls | Pass |
| Module 7 names the state method without schemes or gains; AR and ARMA covered | 07-postprocessing.qmd | Pass |
| Batch: module 4b states route, defaults, seeds, no cross-basin averaging | 04-calibration.qmd | Pass |
| Batch: book "does not cover" basin.yml, resuming, reading results | 04-calibration.qmd names all three in one line each | Corrected to "names ... does not describe" |
| Benchmark protocol: PDM and LSTM, decisions to sign off, no pipeline module runs it, uses calibrate_batch | benchmark-protocol.md; no qmd mentions LSTM | Pass |
| Fourteen uncited articles exist and are on the website | grep of methods/*.qmd (cited only here), vignettes/, _pkgdown.yml | Pass |
| FEH separate appendix; snow model covered in 04-pdm with equations, conventions, example | appendix-feh.qmd; 04-pdm.qmd lines 252 to 258, 575 to 586 | Pass |
| Voice rules | grep | Pass |

Failed claims: none after correction.
