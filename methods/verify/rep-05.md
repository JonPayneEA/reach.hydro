PASS

Verifier: independent of the author. Scope: section `## Reading the report {#sec-diag-report}` of `methods/05-diagnostics.qmd`, and the seven rows appended to `methods/defects/05.yml` (rows 11 to 17). Evidence: the practice-site run in `methods/_reportsite/site/5_diagnostics` (run 2026-12-14, reach.hydro 0.77.0, effort quick), each of the 16 PNGs viewed, the six CSVs read, and the code in `R/calib_diagnose.R`, `R/visuals_series.R`, `R/visuals_calibration.R`, `R/calibration_checks.R`, `R/recession.R`, `R/events.R`, `R/calib_common.R`, `inst/notes/calibration_plots.R`. All 41 inline R expressions in the section were evaluated against the files and give the values the prose implies. No full render was run. No git command run. Voice checked by search: no em dash, en dash, exclamation mark, double hyphen, banned phrase, "I", "novel" or US spelling in the section.

## Coverage

All 16 files in `plots/` are described (hydrograph, duration, volume, residuals, bounds, peaks, timing, balance, stages, starts, windows, thresholds, lead time, annual maxima, seasonal, recessions). All 6 files in `tables/` have a row in the table section. The five plots this run did not draw are named and match `diagnose_site()` (sensitivity and forecast skill at standard and thorough, drift at thorough, regional and comparison only with their settings).

## Claims checked

| Claim | Evidence | Result |
|---|---|---|
| Five files and two folders; 16 plots, 6 tables | Folder listing | Pass |
| `summary.md` is the same words without the plots | `.calib_report`: only `note()` blocks and the opening line are in the summary; the notes under plots are not | Corrected (see below) |
| Opening line: site, settings file, effort, version, date | `.calib_report` format string; report.md line 3 | Pass |
| No alert box in the report | No `report_alert` in `diagnose_site` or `.calib_finish` | Pass |
| Conditional lines: validation NSE raw and masked; no-crossing line; regional and earlier-model sections | `diagnose_site` lines 218, 359 to 369, 390, 481 | Pass |
| Plot notes read from `HOW TO READ` comments | `.calib_report` calls `read_plot_notes` on `inst/notes/calibration_plots.R` | Pass |
| 0.1 fall guide has no code test | Only in the note text | Pass |
| Opening list ends with "Parameters at a limit: fc" | report.md; `rep_flag` | Pass |
| Validation window 01 January to 28 September 2012 | `settings_used.yml` | Pass |
| Hydrograph: observed, modelled, rain bars summed, window shaded, dashed Q1 and Q5 | PNG; `.spec_hydrograph`; scorecard thresholds Q1 4.49, Q5 2.93, source "flow marker" | Pass |
| Duration curve axes (exceedance across, log flow up, left floods) | PNG; `.spec_duration` | Pass |
| Volume subtitle gives modelled against observed total as a percentage | PNG ("-3.6%"); `.spec_volume` | Pass |
| Residuals: faint line, 30-day mean, axis spans middle 98 per cent | PNG; `.spec_residuals`, `.running_mean` | Pass |
| Bounds: 0 to 1 position, log scale for logged parameters, flagged point in alert colour, subtitle counts, `edge` | `.bounds_spec`; `.bound_flags`; PNG | Pass |
| fc at lower limit, range 1 to 1.05; recharge.kg at 98.6 per cent of log range | `parameters.csv`; inline R | Pass |
| Peaks: 20 per cent band, subtitle counts, 94 of 106 | `.spec_peaks`; CSV recomputed with the plot's own rule: 94 of 106 | Pass |
| Timing: positive is late, median in subtitle, latest 29 h, median 0 | `.spec_timing`; CSV | Pass |
| Balance: log axes, ratio-1 dashed, 1 of 106 above | `.spec_balance`; CSV; PNG subtitle | Pass |
| Stages: NSE, log NSE, 1 minus absolute volume error; 16 stages; second stage drops log NSE; only some labels shown | `.spec_stages`; `calibration_path`; PNG (log NSE 0.54 at stage 2) | Pass, but see failure 1 on typed ordinals |
| Starts: 2 starts per stage, kept start filled, lower is better | `.spec_starts`; inline R | Pass |
| Starts: far apart "in this figure, the eighth stage and the last" | Gaps best to other: stage 8 0.150, stage 10 0.065, stage 16 0.060, stage 3 0.034 | Fail (failure 1) |
| Windows: validation NSE 0.981 against 0.977; KGE 0.938 against 0.981; axis cropped | `calibration_path` windows; `.spec_windows` has `zero = FALSE` | Pass |
| Thresholds plot: counts per threshold, plain run, 6 h tolerance, Half QMED 5 hits 1 miss | `pdm_threshold_scores` default `tolerance_h = 6`; bars use `simulated` (plain run); CSV | Pass |
| Stand-ins half QMED and QMED; QMED from 2 maxima, mean of two flows | `diagnose_site`; `annual_maxima.csv` (9.2381, 5.9599, mean 7.599) | Pass |
| QMED: no observed events, so scores blank | CSV: event scores blank, but `pofd_step` is 0 | Corrected (see below) |
| Lead-time plot: one row per crossing, filled updated, open plain, hourly origins, 12 h look-back, max 12 | `diagnose_site` lines 241 to 279; PNG | Pass |
| 3 of 6 crossings at 12 h; plain run none for 1; median leaves it out | CSV; summary line 11.0 over five | Pass |
| "so the true lead is at least that" | `lead_for` does not require the forecast to reach the threshold near the crossing (defect row 2) | Corrected (removed) |
| Annual maxima: complete water year, diagonal, 20 per cent lines, dashed highest gauged 9.054, amber above it, 1 of 2 amber | `diagnose_site` lines 282 to 310; PNG; CSV | Pass |
| Seasonal plot: calendar months October to September; window holds 1 autumn month and 2 winter months; empty October to December | Code; PNG; inline R | Pass |
| Recession plot: river first (black), model second (blue), 95 per cent intervals, store slopes 1, 5/3, 2 | `.recession_spec`; PNG legend ("Store slopes 1, 1.67, 2") | Pass |
| Slopes 1.96 and 2.57; model slope inside river interval | Legend: river 1.19 to 2.66, model 2.03 to 3.25 | Pass on this run, but typed, see failure 2 |
| Report note describes model line as orange | `calibration_plots.R`; PNG is blue | Pass (the chapter reports the mismatch correctly) |
| Table rows: columns named for `parameters`, `thresholds_validation`, `warning_lead_time`, `annual_maxima`, `seasons_validation` | CSV headers | Pass |
| `largest_floods.csv` columns; "window NSE" | `nse` is NSE over each event's flow window (`event_scores`), not the calibration or validation window | Corrected (reworded) |
| `largest_floods.csv` holds all 106 events (69 and 37); `use` FALSE for screened | CSV; 5 rows FALSE | Pass |
| `top = 20` limits the summary only | `calibration_checks`, `.event_summary` | Pass |

## The seven defect rows (reproduced)

| Row | Reproduction | Real |
|---|---|---|
| 11 recessions_model.png note says orange, image black and blue, legend First and Second | Note text in `calibration_plots.R`; `.recession_spec` names `c("First","Second")`; PNG | Yes |
| 12 model labelled "Entry 0034"; hydrograph draws Q1 4.494 and Q5, report scores Half QMED 3.80 and QMED 7.60 | `project_series` labels; PNGs; scorecard Q1 4.49, Q5 2.93; `thresholds_validation.csv` | Yes |
| 13 sixteen stages, every third tick labelled, twelve "Calibration 00NN" and four "n of 4" | `calibration_path` stage table; PNG ticks at 1, 4, 7, 10, 13, 16 | Yes |
| 14 Autumn is September alone, Winter is January and February, plot empty October to December | Inline R months per season; PNG | Yes |
| 15 `largest_floods.csv` holds 106 events, 69 and 37; plots draw all; text says largest | CSV; PNG subtitles ("94 of 106", "106 events"); report captions | Yes |
| 16 plain-run median drops no-notice crossings (11.0 over five of six); no-notice count is updated only | CSV; report line; code line 364 | Yes |
| 17 stand-in QMED from two years (7.60), river never reached it, report prints zeros, scores NA | CSV; `annual_maxima.csv` (2012 maximum 5.96 m3/s); report line | Yes |

## Corrections made in the chapter

1. "`summary.md` is the same words without the plots" now says it keeps only the summary lines (opening line, the list, the "Floods and warnings" lines), with no plots and no notes under them.
2. Table row for `largest_floods.csv`: "and window NSE" now reads "and NSE over the event's flow window", since "window" already meant calibration or validation in that row.
3. QMED paragraph: "its scores are blank" now says its event scores are blank and `pofd_step` is 0.
4. Lead-time paragraph: removed "so the true lead is at least that". The code does not require a forecast to reach the threshold near the crossing (defect row 2), so a cap at 12 h does not show a lead of at least 12 h.

## Failed claims (left for the author)

1. Starts plot: "Stop when they finish far apart (in this figure, the eighth stage and the last)." Cannot be traced to any threshold, and the selection is not supported by the data. Stage 10 has a larger absolute gap (0.065) than the last stage (0.060) and a larger ratio (2.8 against 1.4). The ordinals "eighth" and "second" (stages paragraph) are typed by hand, against the rule that numbers in prose come from inline R. Either compute the stages from `rep_path$starts` with a stated rule, or drop the named stages.
2. Recession paragraph: "the model's slope lies inside the river's interval in the legend" is a data-dependent statement with no inline value behind it. The interval limits (1.19 to 2.66) appear only in the PNG legend. Compute it from `recession_analysis()` or the saved handoff, or word it as what the figure shows without the claim.
3. Bounds paragraph: `td` sits at 0 on its lower limit (blue point at the left end of the plot) and is not flagged, because `.bound_flags` treats a zero lower bound as natural. The text says good looks like every point away from the ends and tells the reader to stop only at flagged points, then offers `recharge.kg` as the unflagged example. A reader meets `td = 0` at the end of its row with no explanation. One sentence is needed. This is an omission, not a contradiction.

## Observation outside scope

`defects/05.yml` row 2 says every lead on the practice site is 12 h, with and without updating. The current `warning_lead_time.csv` gives 11, 10, 12, 12, 12, 10 (updated) and 11, 10, 11, 12, 12, NA (plain). The row's mechanism (filter acts on origin) is still sound, but its practice-site sentence is wrong for this run. Not edited.

## Re-verification after fixes

| Earlier failure | Now | Result |
|---|---|---|
| 1 Starts plot named stages | Text says far apart "shows as hollow points standing well above the filled one"; no stage named. Matches the PNG and the `.spec_starts` legend | Resolved |
| 2 Recession interval claim | Text now tells the reader to read the two intervals in the legend; slopes 1.96 and 2.57 still inline | Resolved |
| 3 td at zero | New sentence says a zero lower bound is left unflagged and names td at 0. `.bound_flags` flags the lower end only when `lower != 0` (or split alpha, free beta); `parameters.csv` has td 0 with lower 0 and blank `at_bound`; PNG shows td at 0, blue | Resolved. The gloss "no time delay was needed" is an interpretation of td = 0, not traced to a test |
| `defects/05.yml` row 2 | Now says leads run 10 to 12 h; `warning_lead_time.csv` gives 10 to 12 | Confirmed |

Residual note, not a failure: the stages paragraph still types "the second stage drops log NSE here". It is true (log NSE 0.54 at stage 2) but hand-typed.
