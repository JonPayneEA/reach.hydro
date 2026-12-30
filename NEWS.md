# reach.hydro (development version)

- **`diagnose_site()` grades the time of threshold crossings too.** Each time the river rose to a warning threshold is set against the time the model did, by the standards' limits for timing, for the calibration and the validation years. It lists the crossings missed and the false alarms.
- **`feh_single_site()` gives wider confidence bounds.** They were too narrow: they took QMED as exact, so the 2-year flood had no range at all, and they resampled the record, which varies too little in the tail. They now come from records drawn from the fitted distribution, each with its own QMED. The estimates themselves have not changed. `boot` in the result now holds flows, where it held growth factors.
- **`diagnose_site()` grades the floods against the performance standards.** The 20 highest peaks of the calibration years and of the validation years are graded for size, time and volume, with the share Moderate or better. Flow the mask leaves out is not graded. `performance_standards` in `site.yml` takes a project's own limits.
- **It installs with S7 before 1.0 again.** Installing stopped with "object 'autoplot' not found".
- **`diagnose_site()` runs on a short record.** With fewer than two complete water years after the warm-up it stopped for want of QMED, even with warning thresholds of your own. With none given, Q5 and Q1 now stand in, here and in `postprocess_site()`.
- **`plan_windows()` plans the calibration and validation windows from series in memory**, by the rules of `suggest_windows()`, for a catchment that has no `site.yml` yet.
- **`register_data()` checks the flow's times against the rain's.** It compared only the number of rows, so a flow file that started a day late was accepted. It now stops at the first row that differs, and refuses times that run backwards.
- **The test stays unseen until it is run.** `calibration_checks()`, `batch_events()`, `event_workbench(window = "all")`, `project_series()` and the report leave out the model's flow in the test window and the held-back wettest years until `test_candidate()` has scored them. Events in the test window are labelled `test`; they were `outside`.
- **A run is tested once.** Proposing the same run again on the same data gave it a second test. The first test now stands, and counts for sign-off.
- **The app keeps projects apart.** Opening another project clears the preview, the events, the validation table and the report, which could be saved or downloaded under the wrong project. The report is built again if the log has moved on.
- **The app logs only the parameters you changed, and only values you previewed.** Calibrated values came back from the form rounded in the last digit and were logged as changes. Preview again if you edit a value after the preview.
- **A reopened project no longer reads as signed off** in the report's summary or its appendix.
- The report's chart of the record shades the test window, and calls the held-back years "Held back". The sensitivity chart keeps the best values on the scale for scores where low is good, such as RMSE.
- **The FSR rainfall-runoff method follows the Flood Estimation Handbook.** The time to peak, percentage runoff, baseflow, areal reduction and design storm did not use the published equations, and `fsr_run()` lost all but the last step of the flood. They are rebuilt from FEH Volume 4 and give its worked example, the 50-year flood of the Almond at Craigiehall. **Do again any work that used them.** Every coefficient names its page in `feh_sources()`.
- The calls change. `fsr_params()` takes SPRHOST, DPSBAR, PROPWET and DPLBAR, or your own time to peak, wetness and baseflow. `fsr_run()` gives flow in m3/s and runs on until the flood has gone. `fsr_unit_hydrograph()` gives m3/s for 10 mm of rain. `fsr_storm_duration()` and `fsr_storm_return_period()` are new.
- **`feh_ddf()` is the FEH rainfall model.** It takes the six parameters that come with a catchment's descriptors. `feh_design_storm()` takes a depth, so a depth from FEH13 or FEH22 works too.
- **`read_nrfa_peak_flows()` leaves out the years the archive rejects.** It listed them but kept their peaks, so they counted towards QMED and the pooled growth curve. Estimates that used a station with rejected years change.
- **One flood gives one peak over the threshold.** `peaks_over_threshold()`, `as_pot()` and `feh_pot()` counted a flood several times, most of all in 15-minute data. Two peaks are now separate when they are 3 days apart and the flow between falls to two thirds of the lower one. Set `min_sep_days` and `trough` for your river; `min_sep`, in steps, is gone.
- **Part years no longer count as annual maxima.** `as_amax()` leaves out a water year with flow for less than 90% of it, and names it. `annual_maxima()` gives each year's share in a new `complete` column.
- **`q_n_day()` averages over the n days.** It gave the lowest single value.
- **`flow_stats()` and `monthly_flow_stats()` name percentiles as `flow_markers()` does.** Q95 is now the low flow and Q5 the high one. They were the other way round.
- Boughton's filter in `baseflow_separate()` has its published coefficients. It gave too much baseflow. The default filter is unchanged.
- `flow_deficit()` and `rainfall_events()` give the right duration at any step, and their start and end keep the time of day. The deficit volume is in m3 when there are dates.
- A calibration warns when it starts from a flow that the mask leaves out. It still runs.
- `compare_calibrations()` gives the time of each flood's peak. It gave the start of the flood. `api()` takes a single value.
- **A short gap in the flow no longer cuts a flood short.** `reach.forcing::find_events()` fills gaps of 3 hours or less with a straight line. It used to count missing flow as zero, which ended a flood at the gap. The events report, the checks, an events-scored calibration and the baseflow index use it, so their numbers change where the flow has gaps. `reach.forcing` 0.12.0 is needed for this.
- An event with missing rain in its rain window is set aside, as `missing_rain`. The checks count it with the other reasons.
- **`autoplot()` draws the results of `flood_diagnostics()` and `split_responses()`**, the last two that had only `plot()`. Both draw the same thing.
- **More floods are found, most of all in daily data.** `reach.forcing::find_events()` used to miss a flood that rose on the same step as its rain, or put its peak outside the event. It also dropped some long wet spells. The events report, the checks, an events-scored calibration and the baseflow index use it, so their numbers change a little. `reach.forcing` 0.11.0 is needed.
- **The model and its parts print to be read.** `pdm_model()` prints its area, step, soil store, recharge, routing and factors, with units. So do each part, the model's state, the snow model, the models of several zones, the two updaters and the parameters of a fitted distribution. They printed as raw structure.
- **Any series goes anywhere.** The classes for rainfall, flow, level and evaporation are now in `reach.utils`, and `read_hydro_series()` returns them as `reach.io` does. So `sim_pdm()`, `as_pdm_input()`, `monthly_flow_stats()` and the rest take a series read from a CSV file, at any step. Say what the file holds: `read_hydro_series("rain.csv", parameter = "rainfall")`. `reach.io` need not be installed for any of this.
- A script that uses `read_hydro_series()` directly needs a change: `x$time` is `x@readings$dateTime` (or `hydrodata_datetimes(x)`), and `x$value` is `x@readings$value`.
- `pdm_to_hydrodata()` gives a flow series at any step. It stopped unless the step was daily or 15 minutes.
- **`as_obs_flow()` no longer changes the series it is given.** It set the flagged values to missing in the object itself, so whatever used the object next lost them too.
- `as_amax()` names the length of a record that is too short. It stopped with an error about formats.
- **The charts of events, the water balance and the flow's quality flags move to `reach.forcing`**, which makes those results. They are unchanged, and `plot()` and `autoplot()` find them whenever either package is loaded. The functions that draw every standard plot move to `reach.viz`.
- **"What each lag adds" is right for floods.** `postprocess_site()`'s partial autocorrelation assumed one unbroken series, so for floods and rising limbs it went far beyond 1. It now uses Burg's method within each flood, which cannot. `error_structure.csv` changes: slightly for the whole record, a great deal for the rest. A lag that too few floods reach is blank in both columns. No recommended set, score or forecast uses these values.
- **Charts take the Flode style from `reach.viz`.** Observed flow is black and the model is blue in every chart; some were grey and teal. Titles and legends sit at the top left, and rain has a panel of its own above the flow. This covers `plot()`, `autoplot()`, the project report, the workflow's reports, the app and the articles.
- `theme_pdm()`, `pdm_colours()` and `pdm_palette()` are gone. Use `reach.viz::theme_flood()`, `flood_colours()` and `flood_palette()`. There is no wrapper here: `library(flode)` attaches both packages. `pdm_save()` stays.
- **`ggplot2` is now needed**, through `reach.viz`. It was optional.
- `compare_calibrations()`, `event_run()` and `fit_well_level()` results have an `autoplot()` method.
- The warning lead time chart joins each crossing's two forecasts, and the annual maxima chart says what its lines are.
- **Floods whose rain eases but never stops are found.** `reach.forcing::find_events()` used to drop them. The events report, the checks, an events-scored calibration and the baseflow index use it, so their numbers change where such a flood is found. `join_rain = FALSE` keeps the published behaviour.
- **Water years start at 09:00 GMT on 1 October, as the hydrometric day does.** They started at midnight. This changes the annual maxima, QMED, the wettest years, the stress tests and `suggest_windows()` for sub-daily records, but only through the nine hours before 09:00 on 1 October. Daily values go by their date, as before. A record that starts at midnight on 1 October does not gain a year for its first nine hours.
- `camels_windows()` starts its windows at 09:00, so they move by nine hours. The years in each are the same.
- `annual_maxima()`, `q_n_day()` and `idf_empirical()` go by the time of each value. They cut times down to dates.
- **One KGE.** `score_responses()` now gives the KGE of Gupta and others (2009), as the scorecard and the calibration already do. It gave the 2012 form, so its `kge` changes wherever the simulated flow is biased. `reach.validate::kge(form = "2012")` still gives that one.
- **The general scores move to `reach.validate`.** `nse()`, `kge()`, `pbias()`, `far()`, `gof_metrics()`, `crps_ensemble()`, `brier_score()` and `ensemble_scores()` are there now. There is no wrapper here: `library(flode)` attaches both packages. `score_responses()` takes its efficiencies and bias from there, unchanged. The objectives a calibration is fitted to, `pdm_scorecard()` and `pdm_threshold_scores()` stay.
- **`areal_rainfall()` moves to `reach.forcing`.** `reach.basin` works out gauge weights and `reach.forcing` applies them. There is no wrapper here: `library(flode)` attaches them all. A step where every gauge is missing now gives a missing value. It used to give 0 mm.
- **`new_catchment()` and `set_catchment()` move to `flode`.** They write the settings of every step, not only this package's. There is no wrapper here: `library(flode)` attaches both packages. The files they write are unchanged. `site_setting_groups()` is new: the settings `site.yml` may hold, for a function that writes the file. `suggest_windows(write = TRUE)` writes `site.yml` through `reach.utils::set_yaml_setting()`.
- **Two articles run ahead of time.** "Settings files" and "Comparing catchment rain" need a whole catchment, which `flode` sets up. Their sources are now `vignettes/*.Rmd.orig`, and `dev/build_articles.R` runs them and writes the articles.

- **The rating review moves to `reach.rate`.** `review_rating()` and `read_rating_settings()` are there now. There is no wrapper here: `library(flode)` attaches both packages, and this one no longer uses `reach.rate`. `new_catchment()` still puts `rating.yml` in a catchment's folder, and `site.yml` still takes the highest gauging, the rating's band and the flow to leave out from `2_rating`, read with `reach.utils::read_rating_handoff()`. Results are unchanged but for one fix: `gauging_station_id` had no effect, so a gaugings file holding several stations had all of them used. **Run a review again if its gaugings file held more than one station.**

- **The rain comparison moves to `reach.forcing`.** `compare_rain()`, `read_rain_settings()`, `write_calibration_inputs()`, `read_calibration_inputs()`, `balance_diagnosis()`, `fc_range()` and `rating_follow_up()` are there now, with the `rain.yml` templates and the `compare_rain.R` script. There is no wrapper here: `library(flode)` attaches both packages. `new_catchment()` still puts `rain.yml` in a catchment's folder, and `calibrate_site()` still takes its rain from the comparison. Results are unchanged. A comparison's hand-off and report now name `reach.forcing` as their maker.

- **The parts of the rain comparison that stand alone move to `reach.forcing`.** These are `merge_rainfall()`, `rainfall_field()`, `rainfall_variogram()`, `rainfall_cross_validation()` and `catchment_mask()`; `h19_radar()`, `h19_layouts()` and `h19_processed()`; `read_boundary()` and `distance_to_boundary()`; `read_lta_grid()` and `lta_at()`; and the checks `clock_check()`, `gauge_influence()`, `gauge_response()`, `radar_by_season()`, `radar_season_factors()`, `test_season_factors()`, `pet_check()` and `oudin_pet()`. There is no wrapper here: `library(flode)` attaches both packages. `compare_rain()` uses them from there. Results are unchanged.

- **Finding events and checking the water balance move to `reach.forcing`.** `find_events()`, `response_time_dmca()`, `screen_events()`, `water_balance()` and `flow_quality()` are there now, with no wrapper here: `library(flode)` attaches both packages. This package now needs `reach.forcing`, and still draws their plots and scores a model on each event (`event_scores()`, `batch_events()`). Results are unchanged. To run the event search in R rather than C, set `options(reach.forcing.engine = "r")`; `reach.hydro.engine` no longer reaches it. The C core's interface version rises to 4, as `pdm_dmca_rho()`, `pdm_find_events()` and `pdm_event_summary()` leave it for `reach.forcing`'s `src/events_core.h`.

- **The functions that read and prepare series move to `reach.utils`.** `read_hydro_series()`, `align_series()`, `convert_units()`, `fill_gaps()`, `zero_negatives()` and `preparation_notes()` are there now, with no wrapper here: `library(flode)` attaches both packages. The rain comparison, the rating review and the calibration all read series, and will soon be in different packages. `check_inputs()` stays. Results are unchanged.
- **`run_catchment()` moves to `flode`, and `catchment_status()` to `reach.utils`.** Neither is here any more, and there is no wrapper: `library(flode)` attaches both. `flode` runs a catchment from start to finish, and this package does the work of each step. `new_catchment()` and `set_catchment()` stay, as they write this package's settings files. The code that writes each step's `handoff.yml` goes to `reach.utils` with the status, so a step can move to another package and still hand on. What a run writes is unchanged, except that `index.md` now names `reach.utils` as its writer.

- **Seeded steps use `reach.utils::with_seed()`.** The package's own copy goes, with three written out by hand in the rain comparison and the practice catchment. Those three left their fixed seed behind in a session that had not yet drawn a random number, so the numbers drawn next were the same every time. Every seeded result is unchanged, and no longer depends on a random number generator chosen with `RNGkind()`.

- **The report builder moves to `reach.utils`.** `write_report()`, `in_summary()`, `read_plot_notes()` and the `report_*()` blocks are no longer here: put `reach.utils::` in front of them, or load `reach.utils`. There is no wrapper. The reports themselves are unchanged. `reach.utils` also makes public what only this package could use before: `report_note()`, `report_code()`, long tables cut short with the whole in a CSV file, and SVG and PDF copies. A missing PDF engine now gives an R warning, not a log line.

- **Water years are named one way throughout, and formed in one place.** Some outputs named a water year by the year it ends in (2024), some by the year it starts in (2023) and some by both (2023-24). A printed water year is now `2023/24`, and a number is always the year it starts in, as the National River Flow Archive has it. `reach.utils::water_year()` replaces every version kept here. **A bare year from `water_balance()`, `flow_quality()`, `split_sample_test()`, `parameter_drift()`, `test_season_factors()`, the rain comparison or the diagnostics' `annual_maxima.csv` was the ending year before: old 2024 is now 2023/24** (2023 in the `years` of `split_sample_test()`). Calendar years are still named by themselves. No calculation changes: water years still start at midnight on 1 October, except for the archive's annual maxima, which start at 09:00 as before. Projects registered earlier keep the labels they were written with.

- **`calibrate_site()` no longer keeps a calibration made on other data.** Run again after the rain, PET, flow, area, windows, mask, peak tolerance or thresholds had changed, it kept the old candidate, registered none of the new data, and wrote a hand-off that `catchment_status()` read as up to date. It now compares what it would register with what the project holds. If they differ, the old project is renamed `project_outdated_<time>`, its log and trials by hand kept whole, and the calibration starts afresh; the report and the hand-off (`set_aside`) say what changed. If they are the same the project is reused, as before. **Calibrations rerun on changed data with an earlier version should be run again.**

- **`find_events()` starts each flow window at the foot of its rise (new `foot` argument, on by default).** DMCA-ESR can start a flow window well up the rising limb, so the baseflow line began on the rise, cut under the peak and left the rise outside the event; small floods were then set aside as `small_rise`. The start now walks back to the lowest flow before the rise, without running into the previous event or back by more than `max_response_h`. `foot = FALSE` gives the published starts. Event tables, runoff ratios and the events report change slightly as a result.

- **`suggest_windows()` proposes the calibration and validation windows from the record.** It reads the flow, PET and rain a catchment's settings point at and proposes whole water years: a warm-up (a year, less any data already before the first whole year), the first two years to calibrate on, and every third year and the last held back for checking, so nine scored years come out as two to fit, one to check, two to fit, one to check, two more and one more. With `purpose = "water_resources"` the driest and wettest years are held back instead. Years that are not whole, or are missing more than 20% of their flow, are left out and named. It then says what the split leaves out of balance, without changing it: how many floods each window holds (once `check_record()` has found them), whether the three largest floods all fall in one window, and whether one window is much wetter than the other. A record without a warm-up and three whole scored years is split by time (about 70:30 after a short warm-up) and the suggestion says so. Nothing is written unless `write = TRUE`, which sets `calibration` and `validation` in `site.yml` through `set_catchment()`. It does not know about a rating change, a gauge move or a catchment change; put a boundary on one by hand. The walkthrough, the Start here article and the blank-catchment script show where it fits.

- **A walkthrough of every stage, and a first script for new users.** `inst/examples/practice_walkthrough.R` runs the practice catchment through all seven modules by hand (rain, rating, checks, calibration, diagnostics, input uncertainty and error correction), printing each headline and saying what to read in each report, then shows `catchment_status()` and `run_catchment()` (about five minutes, no data of your own). `inst/scripts/getting_started.R` is the first script for a new user: it builds a model, runs it on a made-up river whose true parameters are known, scores and calibrates it in about half a minute, then lays out the route to a study of your own catchment. The Start here article said that changing a setting and calling `run_catchment()` reran only what the change reached. It does not: `run_catchment()` reruns a module that has not run or whose upstream module has been run again, and does not look at settings. The article now says to run the module yourself after a change.

- **The examples show the new settings.** `site.yml`, `site_short.yml` and `new_catchment_flood.R` say how to give calibration and validation as blocks; the starter script's header lists the starting-state check; `state_recovery.png` has its "how to read" note beside the other plots; and `set_catchment()` and `new_catchment()` accept a list of pairs for a window, so blocks can be set from R as well as in the file.

- **`diagnose_site()` shows how long the starting state matters.** At the first step of each validation block it restarts the model cold (a half-full soil store, empty routing stores) and compares it with the run that carried its state through the record, over the next 120 days in 3-day bins, as a share of the block's mean flow. `state_recovery.png` has three panels: the first block's hydrograph with both runs, the cold start's extra error by day since each block began, and, from two blocks up, the carried state's own error as each block begins, in time order, which shows a model that drifts. A block settles once a running mean of three bins stays below 10% of the mean flow; the report gives each block's settling time, says so when a block never settles (a slow store, usually groundwater), and sets the result beside the warm-up the calibration was given. `state_recovery.csv` and the hand-off carry the table. It works with one validation window as well as with blocks.

- **Calibration and validation may be blocks.** `calibration` and `validation` in `site.yml` take a list of pairs as well as one pair, such as two years to calibrate on, one to check, two more to calibrate on and one more to check. The model runs once through the whole record; the search scores only the calibration blocks and the checks score only the validation blocks, so a validation block starts from the state the calibration left it in and needs no warm-up of its own. The windows may interleave but never share a step, and the first block must be a calibration block. A flood that straddles a boundary belongs to neither window, as before. Every module reads the blocks: the calibration and its mask, the diagnostics, the uncertainty module, the error correction (fitted to the calibration floods, scored on the validation floods) and the plots, which shade each block. `read_site_settings()` gives `calibration` and `validation` as the span from the first start to the last end, as before, and the pairs in `calibration_blocks` and `validation_blocks`; one pair gives the same settings and the same project card as it always did. A hydrograph of a window of blocks joins the blocks with a straight line across the gap. `register_data()` takes the same lists.

- **The recommended error-correction set is refitted to the calibration and validation floods together.** `postprocess_site()` still fits the candidate sets to the calibration floods and scores them on the validation floods, so the choice is honest. A new setting, `refit_on_both` (on by default, in `postproc.yml`), then refits the recommended set, when it is a fitted AR or ARMA set, to the complete floods of both windows, runs the same checks, and puts that set forward for sign-off, with the set as scored kept beside it in the hand-off (`scored_coefficients`, `refit`). A refit that fails the checks is dropped and the report says so. On 32 synthetic catchments the fitting window changed test skill by 0.0000 to 0.0003, inside the noise, so the refit costs nothing and doubles the floods behind the coefficients; `inst/scripts/arma_fit_window_benchmark.R` repeats the comparison on any record.

- **`new_site()` and `new_rain_site()` are removed.** `new_catchment()` is the one way to set up a folder: it writes the same `rain.yml` and data folder, `site.yml`, `rating.yml` and `postproc.yml`, and takes settings by name. Both had said since the last release that they were superseded. The six-year practice site that `new_site(practice = TRUE)` made is kept as a test helper (`tests/testthat/helper-practice-site.R`), because the calibration tests are tuned to that data; a catchment's practice folder (`new_catchment(practice = TRUE)`) is the two-year, four-gauge one. A script that called either: `new_catchment("My_River")` then `set_catchment("My_River", ...)`, and `read_rain_settings("My_River/rain.yml")` for the rain file `new_rain_site()` returned.

- **The module examples start from `new_catchment()`.** The examples of `check_record()`, `calibrate_site()`, `diagnose_site()`, `input_uncertainty()` and `postprocess_site()` make a practice catchment, run `compare_rain()` for the rain the site modules use (about 11 s), and go on; the calibration example takes about 90 s at quick effort, as before. Nothing outside the tests and `new_site()`'s own page uses `new_site()` now, so it can go in a later release.

- **`new_catchment()` is the one front door.** `new_rain_site()` and `new_site()` say once a session that it supersedes them, and still work. `new_rain_site()` is a pure duplicate (it writes the `rain.yml` and data folder that `new_catchment()` writes with the other modules' files) and will go in a later release. `new_site()` stays for now because the single-module examples (`check_record()`, `calibrate_site()` and the rest) need its self-contained six-year practice site, which has no equivalent in a catchment's folder. The README, the settings-files article, the starter script's messages and the `site.yml` header now start from `new_catchment()` and `run_catchment()`, and the older two are last in the website's reference.

- **Two views in the checks report that put the water balance in time.** `budyko_by_year.png` repeats the Budyko plot with each complete water year named and any year above the energy limit (more rain lost than potential evaporation allows) in amber, and the report lists those years. `events_ratio_by_date.png` plots each flood's runoff ratio at its date, the floods set aside in amber, with the median of the used floods of 5 mm or more in each complete water year (the first and last years are left out, being likely part years, and small floods because the event separation's minimum rise lifts their ratio). The report gives the Theil-Sen change a decade and the Kendall trend of those medians. On ten synthetic years, a rating drifting 50% high gives +57% a decade (p = 0.08) and a steady one +13% (p = 0.62); the test has little power, so the plot is the better judge.

- **The website is rebuilt** (`docs/`) for everything since the last rebuild: the "Start here" article, `set_catchment()`, the reference for the new settings, and the shortened news.

- **Five more long functions are cut into named steps, and reading a time column is about 2.6 times faster.** `calibrate_site()` (195 lines to 117: `.calib_stages()`, `.calib_scoring_notes()`, `.calib_review()`, `.calib_result_notes()`, `.calib_write_inp()`, `.calib_next_notes()`), `.check_rain_settings()` (189 lines: a shared checker, then the site, the gauges, and the averages, long-term average, radar and events), `rating_follow_up()` (200 lines: the gaugings, the band, the top of the rating, the record and the verdict) and `.diagnosis_suspects()` (175 lines: one helper for each suspect). The code is unchanged. Checked against the old code: the practice catchment's outputs are the same; `rating_follow_up()` gives identical results over eight input patterns that reach every verdict; `.diagnosis_suspects()` gives identical results, including the same errors, over 512 combinations of gap, events and record. `read_hydro_series()` read each time column through text twice when the file was already in UTC; it now cuts to whole seconds and stops (a 280,000-row file in three layouts: 14.0 s to 5.3 s, identical times and values). Files read in another zone are unchanged.

- **Flood frequency distributions, and two fits corrected.** The package now fits the GLO, GEV,
  Gumbel, generalised normal, Pearson type III, generalised Pareto and four-parameter Kappa by
  L-moments, with `qglo()`, `qgev()`, `qgumbel()`, `qgno()`, `qpe3()`, `qgpa()` and `qkap()`.
  `feh_single_site(dist =)` takes any of them, and `pooled_growth_curve(distribution =)` takes any
  but the Kappa, which needs a pooled L-kurtosis that neither FEH report gives. Only the GLO is the
  FEH method, and the provenance of any other curve says so. Each fit is checked by recovering its
  input L-moments through an independent quadrature of the definition.
  Two existing fits were wrong and are replaced by exact solves. The GEV missed its L-skew by up to
  0.03 (at L-skew -0.2 and 0.3). The generalised normal was wrong at every skew: for a mean of 1,
  L-CV 0.25 and L-skew 0.2 it returned a mean of 0.82, a scale of 0.79 and an L-skew of 0.06, so
  `feh_single_site(dist = "gno")` gave wrong growth curves. The peaks-over-threshold generalised
  Pareto fit also mixed two sign conventions, taking its shape from one and its scale from the
  other, and is fixed. Growth factors now agree with UKFE for the GLO, Gumbel and generalised Pareto.
  They differ for the GEV by up to 0.15 per cent at 1000 years, because UKFE uses the published
  rational approximation of the GEV shape and this package solves it exactly.

- **The rain comparison's four big stages are cut into named steps.** `.rain_stage_data` (783 lines), `.rain_stage_checks` (776), `.rain_stage_report` (741) and `.rain_stage_decide` (395) are now small runners over 8, 9, 14 and 6 steps, one per section of the old code (`.rain_data_gauges`, `.rain_checks_balance`, `.rain_decide_handoff`, `.rain_report_tests`, and so on, none over about 320 lines; the report's 670-line `blocks <- c(...)` is twelve groups joined by `.rain_report_assemble`). The code in each step is the old code, unchanged; a step is given every name found so far and hands back every name it holds, so the three name tables still apply. One change in the code itself: the tally of averages that could not be built (`skip_method()`) lived in a variable a closure changed with `<<-`; it is now a small environment, so steps that follow add to the same record. On the practice catchment the rain module's `report.html`, `report.md`, tables and series, and every module's `handoff.yml`, `settings_used.yml` and `summary.md`, are the same before and after. The radar, long-term average, kriging and hydrology API branches are not exercised by that catchment; they were cut at the same section boundaries, and the existing tests of them pass.

- **`site.yml` is read by the same reader as `rain.yml`, `rating.yml` and `postproc.yml`, and its checker is in named steps.** `read_site_settings()` now uses the shared flat reader, so a setting may sit in any group or at the top level (the groups are for reading only), a setting given twice is refused by name, and a key it does not know is named with the file to check it against, as before. `.check_site_settings()`, a 269-line function, is now a small caller of `.site_check_inputs()` (the site, the data files, the rain, the scoring, the windows), `.site_check_run()` (where results go, the limits, the quality codes, the search, the optional files) and a shared checker; the checks themselves are unchanged. On the practice catchment the settings object, and every module's `handoff.yml`, `settings_used.yml` and `summary.md`, are the same before and after. One visible difference: unknown settings are listed in the order the file gives them.

- **One writer for what a module leaves.** `R/module_output.R` holds the three steps the modules each did their own way: the opening of `handoff.yml` (`.module_handoff()`), writing the hand-off, report, summary and `settings_used.yml` (`.module_finish()`), and the refresh of `index.md`. The calibration modules, the rating review and the rain comparison use it (postprocessing already did, through the calibration modules). On the practice catchment every module's `handoff.yml`, `settings_used.yml` and `summary.md` are the same before and after. One difference: `settings_used.yml` now writes any data frame given in R of up to 50 rows as its rows (the rating review and rain comparison wrote a note of its size); longer ones are still noted.

- **Faster calibration, and a `cores` setting.** A search checked the whole forcing series at every trial, though it never changes; it now checks it once (about 15 to 25 percent less time per search on a six-year record, with identical parameters). `site.yml` has a new key, `cores` (default 1), passed to the structure comparison and to each search's starts; the results do not depend on it, as the seeds are fixed (a quick practice calibration took 62 s on one core and 49 s on two, with the same validation score). A defect fixed: with `cores` above 1, a worker could load an older reach.hydro from its default library, because the set-up function it was sent carried this package's namespace; where two versions were installed, every trial failed with "No valid calibration evaluation".

- **A "Start here" article**, `vignette("start-here")`: one catchment from files to a calibration in four functions (`new_catchment()`, `set_catchment()`, `run_catchment()`, `catchment_status()`), first in the website's Getting started group and linked from the README and "Where to start".

- **A short `rain.yml` for new catchments**, `inst/examples/rain_short.yml`: the settings most people set (area, step, boundary, files, period, gauges), the rest at their defaults and listed in `inst/examples/rain.yml`. `set_catchment()` reaches any of them. The practice catchment names its four averages on a line of its own.

- **`NEWS.md` trimmed.** Releases before 0.75.0 are in `dev/NEWS-archive.md`, unchanged.

- **Simpler to set up.** `set_catchment(folder, ...)` changes settings in a catchment's `rain.yml` and `site.yml` by name (`gauge_ids`, `effort`, `flood_response`, `period` and the rest), each into the right file, so the files need no hand editing. `new_catchment()` takes the same arguments, so a catchment is set up in one call. The `site.yml` that `new_catchment()` writes is now the short form, `inst/examples/site_short.yml`: the dozen settings most people set, with the other thirty-five left to their defaults (all listed with comments in `inst/examples/site.yml`). Nothing is removed: a setting left out takes the default it always had, and `set_catchment()` adds any of them. `inst/examples/new_catchment_flood.R` now runs on `run_catchment()`.

- **Design notes moved to `dev/`.** The 25 notes that sat in the package's top folder (and shipped in the built package) are in `dev/`, with an index in `dev/README.md`, and excluded from the build. References in the code, the README and the vignettes point there. Some of the README's links pointed at `docs/`, which is the website, and were already broken.

- **A blank-catchment script**, `inst/examples/new_catchment_flood.R`: from your flow, PET and boundary through the nearby-gauge search, the rain comparison and every check to a flood-response calibration. The gauge search also no longer repeats reach.io's warning about measure notations that do not split into parameter, type and period (flow and level measures); the rain measures are unaffected and other warnings still show.

- **The settings-files tour shows the events report.** `inst/examples/settings_files.R`, section 12, now lists `3_checks/events/`, says how to read the report, and shows `events_report: false` and the standalone `events_report()` call.

- **A short guide to the flood-response objective**, the vignette `flood-response-objective`: what it scores (ten diagrams drawn by `inst/scripts/flood_response_figures.R`), when to use it, the events report first, calibrating with DDS, reading `flood_diagnostics()` and its plots, the settings that matter, and what to check before trusting a fit.

- **Flood-response review.** A defect fixed: a perfect simulation now scores zero when the
  observed peak is the first or last step of its window (an edge maximum is matched where the
  observed peak is there). With `response = "log_ratio"` a simulated rise below zero now scores
  worse the deeper it is, rather than as no response; values for rises of zero or more are
  unchanged. `flood_diagnostics()` adds `match_status`, `simulated_window_max`,
  `simulated_matched_peak` and a local rise against the trough for later peaks of a split flood.
  New opt-in settings, each defaulting to the old arithmetic: `false_basis` (`"reference"`,
  `"episode"`), `peaks$timing_loss = "huber"` and `event_unit = "episode"`.
  `inst/scripts/flood_response_twin.R` compares smooth and peak-based objectives under L-BFGS-B
  and DDS on synthetic twins. See `dev/flood-response-design.md`. Parameter sets calibrated earlier
  change only as that document states.

- **The events report runs with the checks.** `check_record()` now writes the events report to
  `3_checks/events/`, using the same screens as the checks' own flood step, and the calibration
  report cites the checksum of its catalogue. A new site setting, `events_report` (default
  `true`), turns it off. A failure in the report is noted and never stops the checks.

- **An events report.** `events_report(rain, observed, time, dt, area_km2, output = )` reports
  on the floods of an observed record before any model is fitted: the record's fitness (gaps,
  flat runs, quality codes, complete water years), the catalogue the flood-response objective
  would score with each event's class and weight, why events were set aside, the largest scored
  and excluded events drawn, the classes, events by month and size, and how the catalogue moves
  when its settings change one at a time. It writes `catalogue.csv` and records its checksum, so a
  calibration can cite the events it was fitted to, and it records who accepted the catalogue
  when you say so. It scores no model, and calls a class a warning class only where thresholds
  were supplied. Report tables now print whole numbers as they are, not as `1.21e+03`.

- **Calibration report: eight changes.** The report opens with a summary (status, integrity,
  the candidate's headline score in each window, sign-off, flood-response flags) and a contents
  list that links to every section. The scorecard adds the change from the calibration window to
  validation and test. A flood-response calibration now logs how the calibrated model did on each
  event, so the report shows the flags, the events heaviest first (the first 20, the rest in
  `tables/*.csv`), the contributions chart, and the events drawn on the candidate's hydrograph.
  Long tables are cut with a note and written in full beside the report. Short notes under key
  tables and figures say how to read them. The appendix gains a provenance table (package, R,
  platform, checksum chain). Figures are drawn at 150 dpi. `build_report(svg = TRUE)` also writes
  SVG figures and `build_report(pdf = TRUE)` a PDF where pagedown and Chrome are present.
  Reports of calibrations logged before this change say that per-event results were not kept.

- **Plots for the flood-response objective.** `plot()` on a `flood_diagnostics()` result draws
  three views: the events on the hydrograph with the windows the objective read (`"events"`), the
  classes with their share of events and of weight (`"classes"`), and the events that add most to
  the composite, stacked by component (`"contributions"`). `flood_diagnostics()` now also returns
  the `observed` and `simulated` series, and a `contribution` column in `events` whose rows add up
  to the score. The project report draws the class chart for a flood-response calibration.

- **The time delay `td` now acts on the rain, not the outflow.** The corrected rain (rain times
  `fc`) reaches the soil store `td` hours after it falls, through the first delay queue
  (`delay_surface`, in mm). The surface and groundwater outflows are no longer delayed. PET,
  abstraction and `qc` are not delayed. Moore (2007), Table 1, does not say where `td` acts.
  Results are unchanged for `td = 0`. For `td > 0`, the flow differs and the rain in transit is
  reported as `delay_mm`. A start from an observed flow now leaves the delay queues empty, so no
  rain reaches the soil for the first `td` hours, which a warm-up discards. The other three queue
  slots are unused and kept for the state layout. State correction is still refused for `td > 0`.
  The golden files of the four cases with `td > 0` (`quarter_hour_delay`, `custom_state`,
  `snow_quarter_hour`, `flow_delay`) are regenerated; all others are unchanged. Saved
  calibrations with `td > 0` simulate differently and need refitting.
- **A flood-response objective for calibration.** `calibrate_pdm(objective = "flood_response")`
  scores a fixed catalogue of observed floods on the rise above a baseline, the timing of the
  peak, the shape of the hydrograph and the volume, with fixed scales, class weights and an
  optional rating band. Off unless asked for: no existing objective changed (checked bit for bit
  against the base commit on seven objectives). It joins the staged route
  (`pdm_stages(flood = TRUE)`, and `refine = TRUE` for a last stage that refines every parameter
  inside limits on the continuous fit), `calibrate_pdm_multi()` (`flood_response_loss`), the
  project log and report, and `site.yml` (`flood_response:`). `flood_diagnostics()` scores a model
  against the catalogue and flags what looks wrong. The design, the choices and their limits are in
  `dev/flood-response-design.md`; nothing has yet been run on a real catchment.

- **The rain's good codes now decide the rain flags.** `screen_events()` takes `rain_good_codes`
  (default `NULL`, which uses `good_codes`, as before). The record checks pass
  `rain_good_codes` from `site.yml`; until now they passed the flow's good codes, so the setting
  had no effect. The record checks also say, in the report and as `screen_applied: false` in the
  handoff, when the first rain series has no quality codes and the rain screen was not applied.
  A catchment run's `1_rain/series/` files hold only time and value, so there the screen applies
  only if `site.yml` points at a rain file that carries the codes.
- **Print methods for the FEH classes now register.** The five top-level
  `S7::method(print, X) <-` calls assigned an object named `print` in the namespace, which
  shadowed base `print` and stopped every `S3method(print, ...)` entry taking effect on the
  installed package. Under `load_all` they all registered, so the tests missed it. They are now S3
  methods on the S7 classes, and `test-print-registration.R` checks the installed namespace.

- **Floods whose rain is flagged are set aside too.** `screen_events()` takes `rain_quality`, the
  rain's code at each step, and `max_flagged_rain`, and raises `flagged_rain` (more than
  `max_flagged_rain` of the steps of the event's rain window are flagged; 0 means any) with the
  same effect as the flow flags. A flagged rain step is not an observation of that storm: a
  donor gauge can miss the burst that drove the peak. The record checks read the codes from the
  first rain file and take `rain_good_codes`, `rain_missing_codes`, `rain_flagged_codes` (the same
  defaults as the flow) and `event_max_flagged_rain_pct` (0, untuned). An unnamed code stops the
  checks. The handoff records the flagged share of the rain and how much of it lies outside any
  flood, which the model still receives unchanged: this does not infill or mask rain.

- **Plots for the flags and the gaps.** A flood set aside is now drawn hollow in the colour of the
  reason that set it aside (flagged peak, flagged rise, flagged rain, gaps, quick flow above rain, small rise) in
  `plot()` and `autoplot()` of the events, and the reasons are named in the legend. The six reasons
  are new roles in `pdm_colours()`. `flow_quality()` now keeps the record, and `plot()` and
  `autoplot()` of it draw three figures: `type = "band"` (the flagged share by flow band),
  `"year"` (by water year) and `"record"` (the flow with flagged steps and missing steps marked,
  and with `events` and `event`, the flood's window shaded and its rise darker). The record checks
  write `flow_quality_by_band.png` and, for the largest flood set aside for flagged flow,
  `flagged_flood.png` into `3_checks`.

- **Floods that rest on flagged flow are set aside.** `screen_events()` takes `quality`, the code at
  each step, and raises `flagged_peak` (the peak step carries a code that is not good) and
  `flagged_rise` (more than `max_flagged_rise` of the steps from the start of the rise to the peak
  are flagged or missing). Both leave the event out by default. A flagged step on the recession
  alone leaves it in. Without `quality` nothing changes. A peak someone drew through a gap is not
  an observation, so the event goes, not its weight.
  The record checks (module 3) read the codes from the flow file and take four new keys in
  `site.yml`: `flow_good_codes`, `flow_missing_codes`, `flow_flagged_codes` (defaults follow
  reach.io: `Good` and `1` are good, `Missing` is a gap, `Estimated`, `Suspect`, `Rejected` and
  `2` to `4` are flagged) and `event_max_flagged_rise_pct` (25, untuned). A code in none of the
  lists stops the checks and is named, so a mislabelled code cannot pass as good. The handoff
  records how many floods each screen reason set aside and the flagged share of the flow.
  Calibration scoring is not changed by this: `mask_quality` remains the lever there, and the
  checks now say how many floods flags removed. Level gap filling belongs with the rating, in reach.rate.

- **The NRFA download now lives in reach.io.** `read_nrfa_peak_flows()` still takes a folder, a zip
  or an `https://` address, but an address is fetched and unpacked by
  `reach.io::download_nrfa_peak_flows()`, which is input and output only. reach.hydro keeps the
  reading, the manifest checksums and the provenance. An address needs a reach.io that has that
  function (merged into its development version); without one the error says so and a zip or
  folder still works. The live download has not been run against the NRFA site.

- **The error correction runs out to 3 or 5 days, and its report shows each forecast run.**
  `postproc.yml` takes `horizon_days` (default 3; 3 or 5 as IMFS runs them; any whole number of days
  from 1 to 7; `null` scores `lead_times_h` alone). The horizon adds the lead times 9, 12, 18, 24, 36,
  48 and 72 hours to the hourly ones, and 96 and 120 hours for 5 days. `extra_lead_times_h` adds any
  others, up to 168 hours, and the key lead time may be any lead time scored. The old single-origin
  figure of the largest floods is replaced by `forecast_runs.png` and `forecast_runs.csv`: each of the
  three largest validation floods forecast from the centre of its rainfall and from origins stepping
  in whole hours to its peak, in panels left to right from the furthest origin to the nearest, on one
  time axis in hours from the observed peak, with the rain drawn down from the top. Each panel is
  titled by its lead to the peak and says what the forecast made of the peak: its height, and early
  or late. A point marks each lead time scored. Each panel is the length of the event's flow window, so a
  complex recession is shown whole, and the forecast stops at the horizon; the CSV holds the whole
  run. `forecast_run_steps_h` sets the gap between runs, and `forecast_run_after_peak_h` adds runs
  after the peak (such as `[3, 6]`), judged on the recession's error, not on a peak. The rain is as it fell, so the longer lead times measure the model, not a
  forecast; the report says so. The hand-off records `lead_times_h` and `horizon_h`. The check that
  `key_lead_h` is among the lead times now counts the horizon's, so a file that listed only
  `lead_times_h` and a key lead time outside it needs `horizon_days: null` to fail as before.

- **`run_catchment()` stops a record that cannot support a calibration.** `check_record()` now hands on
  `stops` and `notes`. A stop is more flow than rain over the record, more water lost than evaporation
  can take, more flow missing than `check_max_missing_pct` (default 25) or fewer floods kept than
  `check_min_floods` (default 10). A share of floods set aside above `check_max_set_aside_pct` (default
  25) and a shift in the runoff ratio are only noted. A stop halts the run before calibration and
  `proceed = TRUE` does not pass it: only `proceed = "checks"`, by name. The checks gate now honours
  `stop_after_checks`: with it false a sound record goes straight on, its notes still printed. The
  three limits are new `site.yml` settings. The defaults are judgement, not tuned on data.

- **One call runs a catchment: `run_catchment(folder)`.** It reads `catchment_status()`, runs the first
  module that has not run or is out of date, and repeats. It runs the same functions as each module
  by hand, so a result is the same either way. Changing a setting and calling it again reruns what
  the change reaches and nothing else. It stops where a person decides, and says what it found and
  which line to change: after the rain comparison (the series recommended and its warnings), after
  the rating review (only when the rating needs work) and after the record checks, which replaces
  `stop_after_checks`. Call it again to carry on, or pass `proceed = TRUE` (or gate names) to run
  through. It always stops for a rain comparison that ended early and for a manual calibration with
  no candidate. A module with no settings file is skipped, with the reason. It adds no new
  thresholds: each gate reads a flag the module already sets.

- **Two ways to tighten a stretched rain window.** `find_events()` takes `max_rain_gap_h`. A merged
  flood's rain window runs from its first burst to its last and can hold long dry spells. With the
  option, the window's bursts (runs of steps above `rain_min`, joined across dry gaps of that many
  hours or fewer) are found and only the one with the most rain is kept, from its first to its last
  wet step. Rain in the other bursts no longer counts against the event, so its `rain_mm` falls and its
  runoff ratio rises. The new column `rain_trimmed_mm` says by how much. For light rain that did not
  drive the flow, raise `rain_min`. The rain comparison reads both as `event_max_rain_gap_h` and
  `event_rain_min` in `rain.yml`; both are `null` (off) by default.

- **Rain windows say how wet they are.** The event table from `find_events()` gains `rain_wet_h`, the
  hours in the rain window with rain above `rain_min`, and `rain_gap_h`, its longest dry run. A merged
  flood's rain window runs from its first burst to its last, so it can hold days of dry time. On five
  years of synthetic hourly data the median merged window was 62 per cent dry, against 40 per cent
  for one-burst events. The windows themselves are unchanged. The flood-windows plot now shades each
  burst of rain and not the dry time between, and its titles give the wet hours and longest gap.

- **Flow windows now run down the recession.** `find_events()` takes `recession = 0.1`. DMCA-ESR ends
  a flow window where the sign of the flow fluctuation turns, which on a slow recession can be while
  the flow is still far above where it started. The baseline then climbs to the window's end, and the
  quick flow, runoff ratio and scored window are too short. A window ending above `start + 0.1 * (peak
  - start)` is now extended while the flow keeps falling, to that level, the next event, or
  `max_response_h`, and it stops where the flow rises again. On five years of synthetic hourly data
  the share of events ending above a quarter of their rise fell from 13 to 5 per cent. This departs
  from the published routine, so events differ from the reference code's. `recession = NULL` gives the
  published windows.

- **FEH 2025 worked example.** `inst/scripts/feh_2025_worked_example.R` runs the 2025 method on the
  report's Dover Beck example, step by step, and prints each value beside the one in the report.
  The package finds the eight donors and the pooling group itself from the NRFA Peak Flow Dataset
  (not bundled), prints each station's discordancy, and compares every step with the report.
- `flood_quantile()` now labels an estimate from a 2025 curve as 2025, and warns if `uaf` is also
  passed, because a 2025 curve already carries the urban adjustment of L-CV.

- **Gauged QMED (2025).** `qmed_gauged()` gives QMED as the exponentiated median of ln AMAX, with the
  2025 standard error `2 beta / sqrt(n)` and 95 per cent interval. The interval formula reproduces
  Cynon at Abercynon from its printed standard error, and Avon Water to 0.1 per cent. The report
  prints neither record, so the standard error is not rebuilt from printed data.

- **2025 pooling.** `pooling_group(generation = "2025")` and `similarity_distance(generation = "2025")`
  use SDM5 (AREA, SAAR9120, FARL2015, FPEXT, BFIHOST19SCALED), a group of 800 station-years, and
  allow urban stations by de-urbanising each L-CV with `0.5269^URBEXT2015`.
  `pooled_growth_curve()` then weights with the 2025 structural variances, with no enhancement of
  the at-site record, and applies the urban L-CV adjustment (`urban = TRUE`). The weights of the
  report's Table 12 (Dover Beck) and Table 13 (Avon Water) reproduce, as do the pooled L-CV and
  L-skew (0.280 and 0.134) and the quantiles of the worked example within rounding. A `PoolingGroup`
  now records its `generation`, and a `PooledGrowthCurve` keeps `t2_pooled`, the L-CV before the
  urban adjustment. For 2025 multiply the curve by the urban QMED and pass no `uaf`.

- **Donor transfer from several donors (2025), found from station data.**
  `qmed_donor_transfer()` implements the multiple-donor procedure of the FEH 2025 statistical method
  update: weights `alpha = solve(Omega, b)` from the model error correlation, eight donors
  recommended. Give it a `gauged_stations()` object and it finds the donors itself: the nearest
  stations by centroid distance that are suitable for QMED and rural (`URBEXT2015` within the
  equation's limit of 0.03). Each donor's gauged QMED is divided by its own 2025 urban adjustment
  factor before use. That step reproduces the report's printed 3.797 m3/s. An earlier version of this
  entry said the report's worked example did not reproduce and the cause was unknown. That was a
  missing step in this package, not an error in the report, and it is corrected here. No interval is
  returned.

- **No dataset to manage.** `read_nrfa_peak_flows()` now takes the NRFA zip as downloaded, or an
  `https://` address of it, as well as an unpacked folder. A zip or download is unpacked into R's
  temporary folder, checked against its manifest and deleted when the call ends. The package still
  bundles nothing. The download path is tested with a stand-in for the network and has not been run
  against the NRFA site. The example script reads `REACH_NRFA_DATA` for this.

- **Pooling reports discordancy.** `pooling_discordancy()` gives the Hosking and Wallis (1997)
  discordancy of each station on L-CV, L-skew and L-kurtosis, with the critical value for the group
  size. `pooling_group()` now computes it, adds a `discordancy` column, and warns and names any
  discordant station. It keeps them: the FEH advises interrogating a discordant station, not
  dropping it, and `exclude =` lets you see the effect of leaving one out. The formula matches UKFE's
  printed values on the same L-moments.

- **The 2025 QMED equation and urban adjustment.** `qmed_cds(generation = "2025")` implements the
  recalibrated equation of UKCEH's "FEH 2025 statistical method update" (issue 1.4), which takes
  `SAAR9120`, `FARL2015` and `BFIHOST19SCALED`. `qmed_urban(generation = "2025")` and
  `urban_adjustment_factor(generation = "2025")` implement its recalibrated urban factor, capped at
  10, which the report says applies to every catchment. The report's worked example (Dover Beck at
  Lowdham) reproduces: rural QMED 3.823 m3/s with its 95 per cent interval, and the urban step.
  The report prints its constants to four decimals, so exact Table 3 coefficients give 3.825, and
  the tests say so. The only interval is the 95 per cent one, with exponent 1.96. The 2008
  equation is unchanged. Donor transfer and pooling for 2025 are not yet implemented.

- **The descriptor catalogue knows the 2025 vintages, and keeps them apart.** It now lists
  `SAAR6190`, `SAAR9120`, `FARL2015`, `URBEXT2015`, `BFIHOST19` and `BFIHOST19SCALED`, from UKCEH's
  "New FEH Catchment Descriptors 2025" (issue 3.2). They are different quantities from `SAAR`
  (1961 to 1990, the same as `SAAR6190`), `FARL`, `URBEXT2000` and `BFIHOST`, and the package never
  converts between them. `qmed_cds()` says so when it finds only a newer vintage. The 2008 equation
  was fitted with the older ones. The new QMED and pooling equations are due with WINFAP 6 and are
  not implemented.

- **The donor adjustment now allows for a short donor record.** Give `qmed_donor_adjust()` the
  donor's `donor_years` and `donor_descriptors` and it scales the weight by
  sigma2 / (sigma2 + h), where h = 4 beta^2 / n is the sampling variance of the donor's log QMED
  (Science Report SC050050, equations 4.6, 4.8 and 5.3, Table 4.2). A short record moves the
  subject's QMED less. The report prints no worked example of this. The tests reproduce Table 5.3
  in the long-record limit and check the weight against hand arithmetic from the equations. With
  no `donor_years` the weight assumes a long record, and the estimate warns.

- **Plots for the pooling workflow.** `plot()` and `autoplot()` now work on a `PoolingGroup`
  (distance from the subject, and L-CV against L-skew with the pooled point) and on a
  `PooledGrowthCurve` (the growth curve, the weights each station carries, and the flood frequency
  curve with an optional urban curve). Return periods are drawn on the logistic reduced variate.
  The flood view shows QMED's interval as dashed lines when QMED has one, and its subtitle says
  that the growth curve's uncertainty is not shown, because the sources held give none.

- **Pooling and the pooled growth curve (FEH 2008).** `similarity_distance()`, `pooling_group()`,
  `pooled_growth_curve()`, `growth_factor()` and `flood_quantile()` follow Science Report SC050050:
  the similarity distance, a group of the nearest rural stations holding 500 station-years, L-CV and
  L-skew weighted by record length and distance (with the large at-site weight for a gauged subject),
  and the pooled GLO curve. Every figure in the report's worked example reproduces: the distances
  to four decimal places, and the pooled L-CV and L-skew for the gauged and ungauged cases. The
  report prints the growth curve's exponent without its minus sign in equation 8.4. That form returns
  the negatives of the L-moments it was fitted to, so the Volume 3 form (equation 15.6) is used,
  and the provenance says so. Only the GLO distribution is implemented. There is no interval on a
  flood quantile, because the sources held give none.
- **`feh_pooled()` is deprecated, and it is not the FEH pooled method.** It stacks standardised
  series and fits one distribution. The FEH weights each station's L-moment ratios by record length
  and distance. The two give different growth curves. It warns on every call and still runs.

- **`read_nrfa_peak_flows()` reads the NRFA Peak Flow Dataset.** Give it the folder the archive's
  zip unpacks to. It returns a `gauged_stations()` object with each station's descriptors, centroid
  and outlet grid references, and annual maxima by water year. It checks every file against the
  manifest and keeps the release. The package bundles no station data. Checked against the
  archive's own `amax.csv` for all 949 stations of release 15.0.2: every flow and water year
  agrees. The archive's -9999 becomes `NA`. Any other value outside a descriptor's physical range
  stops the read and names the station. The archive has two (`URBLOC2000` of -9.999 at stations
  21036 and 48013), which look like typing slips.
- **The descriptor catalogue now has `FPEXT`, and dated `URBCONC` and `URBLOC`.** `URBLOC` is not a
  proportion: the archive holds values up to 1.64, so it has no upper bound. Checking the
  catalogue against the 949 stations found this, and found that no other bound was too tight.

- **The urban adjustment (FEH Volume 3, 1999).** `urban_adjustment_factor()`, `qmed_urban()` and
  `urban_adjust_growth()` apply the urban adjustment factor to QMED and to the growth curve. They
  reproduce Example 9.1 of the handbook. Example 9.2 prints a second step that disagrees with
  its own equation (PRUAF 1.15 where equation 18.2 gives 1.115), so the tests use only the step
  that agrees. The update to `URBEXT2000` (Bayliss et al., 2006) is not implemented, because its
  source is not held. `URBEXT` is used as given and is not brought forward or back to a
  date. The estimate carries no interval, and says that the 1999 factor is being applied to a
  2008 rural estimate.

- **QMED from catchment descriptors, and the donor adjustment.** `qmed_cds()` estimates QMED for
  rural catchments from `AREA`, `SAAR`, `FARL` and `BFIHOST` with the equation of Science Report
  SC050050 (2008), and returns the 68 or 95 per cent interval the report defines.
  `qmed_donor_adjust()` applies the report's distance-weighted donor scheme, or the original FEH
  ratio. Both reproduce the report's worked example (Tables 4.6 and 5.3). Not implemented, and
  raising an error or a warning: the 1999 equation, and other interval levels. Both return a `flood_estimate()` with its
  provenance.

- **Foundations for the catchment-descriptor (CD) methods of the FEH.** New typed inputs and outputs:
  `catchment_descriptors()`, `gauged_stations()`, `flood_estimate()` and a provenance record
  (`feh_provenance()`, `write_provenance()`, `read_provenance()`). Every coefficient will live in a
  file under `inst/feh` that names its source, location, checker and worked example. `feh_sources()`
  lists them. A method whose coefficients are not verified raises a "Not implemented" error and is
  never run on a guess. No method is added yet and no coefficient is shipped. No station data is
  bundled.

- **The ReFH code is removed.** `ReFH_params()`, `ReFH_run()` and `ReFH_summary()` are gone. The
  regression coefficients in `ReFH_params()` were generated by an AI model and never verified
  against a source, and the full ReFH2 equations are proprietary, so the code should not have been
  published. ReFH1 (Kjeldsen 2007) is public and will be rebuilt from that document, with every
  coefficient checked against it. Until then, `fsr_params()` and `fsr_run()` remain the unit
  hydrograph route to a design hydrograph.
- **A startup logo.** In an interactive session, attaching the package draws a river with the name
  and version in its bends, in plain ASCII, then a fact sheet of what it holds. Scripts, CI and
  `R CMD check` get the one-line message as before. `options(reach.hydro.logo = FALSE)` turns the
  logo off.
- **`reach_info()` prints the startup fact sheet on demand.** It shows the version, the counts of
  distributions, recharge schemes, routing schemes and presets, and the status, which makes it
  useful in a bug report. `reach_info(logo = TRUE)` adds the river. The README shows the same river.
- **Recharge scheme counts corrected.** The README, the package help and two comments said three
  recharge schemes. There are four: `standard`, `demand`, `split` and `split_unrestricted`.
- **pdmS7 is now part of reach.hydro.** The package that was pdmS7 (last release 0.77.0) is the PDM
  of reach.hydro, and its git history is kept. The entries below were written when the package was
  called pdmS7. Read `pdmS7::` in them as `reach.hydro::`.
- **The original reach.hydro PDM is replaced.** These functions are gone: `capacity_cstar()`, `capacity_runoff()`, `capacity_smax()`, `compare_distributions()`, `pdm()`, `pdm_params()`, `pdm_validate_params()`, `update_pdm_states()`.
  `calibrate_pdm()` and `capacity_cdf()` are pdmS7's. The flow and rainfall statistics, the
  goodness-of-fit metrics and the FEH, ReFH2 and FSR code are unchanged.
- **The `reach.io` adapters now feed the new PDM.** `as_pdm_input()` also returns `timestep_min`
  (1440 for daily data, 15 for 15-minute data) and a `forcing` table with `rain`, `pet` and `time`.
  `sim_pdm(inputs$rain, inputs$pet, model, inputs$timestep_min, datetime = inputs$datetimes)` and
  `calibrate_pdm(config, inputs$forcing, observed, lower, upper)` take them directly. The PDM cannot
  run with gaps in its forcing, so `as_pdm_input()` now stops when rainfall or PET has `NA` left
  after the quality flags, and names the gaps. It used to message and carry on. Nothing is filled in.
- **`sim_pdm()` takes reach.io objects and returns one.** Pass a rainfall object and a potential
  evaporation object in place of the two vectors. `timestep_min` and `datetime` then come from the
  series. Both arguments must be reach.io objects, or both must be vectors. The new
  `pdm_to_hydrodata()` turns the output into a `Flow_Daily` or `Flow_15min` object, so the flow
  functions that take HydroData objects, such as `monthly_flow_stats()`, run on simulated flow.
  Other timesteps stop with a message, because reach.io has no class for them. `sim_pdm()` stamps each row with the interval end. Check that against reach.io's
  `dateTime` convention before comparing with gauged flow from another source.
- **The adapters read the real reach.io class names.** They now recognise `reach.io::Flode*`
  objects, including `FlodePotEvap_*`. Daily series join on the date and sub-daily series on the
  time. An object that holds several readings per step stops with a message. The reach.io tests need
  reach.io, so it is now in Suggests and Remotes, and they skip without it.
- **Flood responses inside DMCA episodes.** `split_responses()` finds one or more flood responses
  inside each `find_events()` episode, each with its own rainfall attribution, start, peak and
  evaluation end, a class (`separate_response`, `compound_response`, `unexplained_response`),
  a baseline, quality flags and an exclusion status. DMCA is not changed: its boundaries and `Tr`
  ride along in every row, and the wider recession stays as an extended diagnostic window. The
  primary evaluation window ends at 90% recession recovery or `5 * Tr` after the peak, so a long
  recession no longer decides a score and a material later peak is scored on its own. Internal
  subpeaks are listed with the reason they were not promoted. `response_config()` holds the
  settings, `score_responses()` matches observed and simulated peaks one to one and scores each
  response, and `plot_episode()` draws the decisions. **Every default is provisional and has not
  been validated across catchment types.** The review columns are in place and empty. See
  `vignette("flood-responses")`.
- **Responses on the hydrograph.** `pdm_series(responses = )` takes the output of `split_responses()`,
  and `plot()` then shades each DMCA episode and each response's evaluation window on the
  hydrograph and marks the principal peaks, in the style of `plot_episode()`.
- **Fixes to the FEH code and its tests.** `feh_single_site()` bootstrap bounds (`ci_lo`, `ci_hi`)
  were growth factors beside a `flow` column in m3/s; they are now flows, as in `feh_pooled()`. The
  ReFH tests called `refh2_*` functions that do not exist and now call `ReFH_*`.
- **Dependencies declared.** `checkmate` and `collapse` are used throughout the package and are
  now in Imports; `remotes` is in Suggests. They were missing from DESCRIPTION.
- **Settings were renamed.** Anything that sets them in a script, an `.Rprofile`, an `.Renviron` or
  a CI job must change. The old names are not read.
  - R options:
    - `pdmS7.cores` is now `reach.hydro.cores`
    - `pdmS7.engine` is now `reach.hydro.engine`
    - `pdmS7.progress_every` is now `reach.hydro.progress_every`
    - `pdmS7.progress_file` is now `reach.hydro.progress_file`
    - `pdmS7.progress_label` is now `reach.hydro.progress_label`
    - `pdmS7.register` is now `reach.hydro.register`
    - `pdmS7.role` is now `reach.hydro.role`
    - `pdmS7.run_log` is now `reach.hydro.run_log`
    - `pdmS7.run_tag` is now `reach.hydro.run_tag`
    - `pdmS7.user` is now `reach.hydro.user`
  - Environment variables:
    - `PDMS7_REGISTER` is now `REACH_HYDRO_REGISTER`
    - `PDMS7_ROLE` is now `REACH_HYDRO_ROLE`
    - `PDMS7_RUN_LOG` is now `REACH_HYDRO_RUN_LOG`
    - `PDMS7_USER` is now `REACH_HYDRO_USER`
  - The project marker file `pdms7-project.yml` keeps its name, so existing project folders are
    still found.
- **Not a release.** The version stays at 0.77.0 until the first checked release of the merged package.

# pdmS7 0.77.0

- **An ARMA set among the candidates in `7_postprocessing`.** Item 1 of
  `dev/postprocessing-plan.md`: an ARMA set fitted to the calibration floods with reach.postproc
  0.13.0's `fit_arma_from_events()`, AR order `order` and MA order `ma_order` (1 by default).
  It is checked on its AR part's roots and for an invertible MA part, and scored at each lead
  time as the AR sets are, from the errors and the innovations. The rule is unchanged: within
  2% the simpler set wins, and an AR set counts as simpler than the ARMA set. pdmS7 takes it
  that IMFS runs MA terms; the FEWS pages leave that unclear.
- **The hand-off as FEWS takes it.** The recommended set is written as FEWS' `parameters`
  block (`orderSelection` false, `order_ar`, `order_ma`, one row a coefficient with its type
  and order), with the equation the coefficients solve.
- **Six diagnostics** (items 9, 11, 13, 14, 15 and 16), each a table in `tables/` and a line in
  the report:
  - `transformed_sets.csv`: each set on Box-Cox flows (`boxcox_lambda`, 0.3 by default, no
    offset, as FEWS documents it) and with the calibration window's mean error subtracted, as
    FEWS' `subtractMean` does. Box-Cox stays a diagnostic until FEWS' handling is confirmed.
  - `yearly_sets.csv`: a set fitted to each water year's floods.
  - `warnings_updated.csv`: hits, misses and false alarms at the warning thresholds with each
    set's update at each lead time, against none. The thresholds are
    `warning_thresholds_m3s`, else `site.yml`'s, else stand-ins at half QMED and QMED.
  - `innovation_band.csv`: the 95% band the innovations give at each lead time, and how often
    it covers the flow over the validation window and its floods.
  - `rain_error_updates.csv`: the updates with the rain 10% out, as `input_uncertainty()` runs
    the model.
  - `calibration_runs_correction.csv`: the correction each of the latest 30 calibration runs
    needs with the set judged.
- `postproc.yml` gains `ma_order` under `sets`, and a `diagnostics` group with
  `boxcox_lambda` and `warning_thresholds_m3s`. `candidates` takes `arma`, and has it by
  default.
- reach.postproc is suggested at 0.13.0 or later.

# pdmS7 0.76.0

- **The error correction as a module.** The last step of `dev/catchment-layout-design.md`, as
  `dev/postprocessing-plan.md` set out. `postprocess_site("My_River")` writes `7_postprocessing`
  from the model in `4_calibration` and the floods `3_checks` kept. Its settings are in
  `postproc.yml`, which `new_catchment()` now writes and `read_postproc_settings()` reads; with
  none, it takes the defaults.
  - Three candidate AR sets, each reach.postproc's: the EA 2024 default; the default family,
    its principal decay the model's time to peak at the median flood peak, checked against
    the FEH's when the descriptors are given; and a set fitted to the calibration floods.
  - Each set checked with `reach.postproc::assess()` and scored at lead times of 1 to 6 hours
    over the validation window and its floods. The steps the calibration masked are left out.
  - The recommendation, for sign-off and never adopted: of the sets that pass, the lowest mean
    absolute error over the validation floods at the key lead time (2 hours); a simpler set
    within 2% wins; none when none beats no updating.
  - Diagnostics: what each root contributes; how often the lower limit holds an update; the
    sets against the published default family; the error's autocorrelation by part of the
    flood; what the update leaves, with a Ljung-Box test; each flood's timing error against the
    gain from updating.
  - Two proofs of concept, never recommended and recorded as `operational: false` under
    `proof_of_concept` in the hand-off: event-triggered AR with a rainfall trigger, and sets
    fitted to rising limbs, recessions and seasons apart.
  - `catchment_status()` lists `7_postprocessing`, out of date when `3_checks` or
    `4_calibration` runs again.
- **15 minutes is the normal step.** IMFS runs at 15 minutes, and the EA default and
  `assess()`'s criteria are set for it. A model at another step, such as an hourly trial, still
  runs: the criteria are converted from hours (60 at most, 2 at least), the EA default is shown
  for reference only, a family set unstable at that step is left out with the reason, and the
  hand-off says the sets are for testing only.
- **reach.postproc in Suggests**, with `Remotes: JonPayneEA/reach.postproc`, so the tests run
  in CI. `postprocess_site()` stops, naming the install line, without it.
- **The tour and the article.** `settings_files.R` runs `postprocess_site()` when reach.postproc
  is installed; "Settings files" documents `postproc.yml`, and a test holds it to every key.

# pdmS7 0.75.0

- **The batch in the catchment layout.** The fourth step of `dev/catchment-layout-design.md`, as
  `dev/batch-layout-plan.md` set out.
  - Each basin in a `calibrate_batch()` output folder is a catchment folder holding only
    `4_calibration`, as a site's. The project is at `<output>/<basin>/4_calibration/project`,
    not `<output>/<basin>`.
  - Once a basin is done, `handoff.yml` (the candidate, its structure, its scores, the
    protocol and what wants review) and `summary.md` are written beside the project, and
    `index.md` in the basin's folder. They are written again only when what they say changes.
  - `catchment_status()` and `calibration_app()` take a basin's folder as they take a
    catchment's.
  - `batch_results()`, `review_batch()` and `batch_events()` read the new layout.
    `batch_results()$path` gives each project's folder.
- **Batches from before 0.75.0 carry on.** A basin's project in the old layout is moved into
  `4_calibration/project` before its steps, checked with `verify_project()`, and noted in
  `batch-status.csv`. No step is repeated. A basin whose move was cut off stops with the folder
  its project is in.
- **No calibration changes.** The batch keeps its own steps rather than calling
  `calibrate_site()`, which would change every basin's result. On a synthetic batch of three
  basins, plain and staged with a test window, `batch_results()`, `review_batch()` and
  `batch_events()` match 0.74.1's exactly, and so do they after 0.74.1's own output folders are
  moved.
- **The settings tour rewritten** (`inst/examples/settings_files.R`). It starts from
  `new_catchment(practice = TRUE)`, reviews the rating, compares the rain, then calls one
  function a module (`check_record()`, `calibrate_site()`, `diagnose_site()`,
  `input_uncertainty()`) with `index.md` read between, and ends with a batch in the new
  layout. The articles "Settings files" and "Calibrating many catchments" follow, and the
  project paths in `large-sample.Rmd` and `ar-error-correction.Rmd` are the new ones.

Release notes before 0.75.0 are in `dev/NEWS-archive.md`.
