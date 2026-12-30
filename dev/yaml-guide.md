# YAML files in reach.hydro

reach.hydro is driven by YAML in two ways. Model files describe a PDM and are read by
`read_pdm_config()`. Settings files describe a piece of work, such as a calibration, and are read
by a `read_*_settings()` function. This guide covers both, then worked examples.

Every example here was checked against the readers in this repository.

## 1. The two families

| Family | Files | Read by | Describes |
|---|---|---|---|
| Model | `standard.yml`, `presets.yml`, `pack.yml`, any file you write | `read_pdm_config()`, `load_pdm_model()`, `pack_presets()` | The equations and parameters of one model |
| Settings | `rating.yml`, `rain.yml`, `site.yml`, `postproc.yml`, `basin.yml` | `read_rating_settings()`, `read_rain_settings()`, `read_site_settings()`, `read_postproc_settings()`, `calibrate_batch()` | The data, windows and choices for a module run |

Templates for every settings file are in `system.file("examples", package = "reach.hydro")`.
Model templates are in `system.file("config", package = "reach.hydro")`. Each template carries a
comment on every key. This guide is the map; the templates are the detail.

### 1.1 Choosing a route

Four routes cover most work. Pick by what you hold and what you want out.

```mermaid
flowchart TD
    start{{"What do you want to do?"}}
    start -->|"Run or build one PDM"| m1["Model file route"]
    start -->|"One gauge, the full workflow"| c1["Catchment route"]
    start -->|"One gauge, calibration only"| s1["Single site route"]
    start -->|"Many basins, calibrated alike"| b1["Batch route"]

    m1 --> m2["Write or copy a model YAML"]
    m2 --> m3["read_pdm_config or load_pdm_model"]
    m3 --> m4["Run, calibrate or save the model"]

    c1 --> c2["new_catchment"]
    c2 --> c3["Edit rating.yml, rain.yml, site.yml, postproc.yml"]
    c3 --> c4["Modules 1 to 7, one call each"]

    s1 --> s2["new_site"]
    s2 --> s3["Edit site.yml"]
    s3 --> s4["read_site_settings then the calibration script"]

    b1 --> b2["One folder per basin with basin.yml"]
    b2 --> b3["calibrate_batch"]
    b3 --> b4["batch_status, batch_results, review_batch"]
```

## 2. Rules common to every file

- **Unknown keys are errors.** A misspelt key is refused by name, so it cannot be ignored without
  a word. Problems in a settings file are reported together, not one at a time.
- **Groups are for reading.** In `rain.yml`, a key may sit under any group or at the top level.
  Once read, the settings are one flat list.
- **Paths are relative to the file.** Folders resolve from the folder holding the YAML, so a
  catchment folder can be moved or copied without editing paths. File names resolve inside
  `data_folder`.
- **Times are UTC.** Windows are written as quoted strings, such as `"2019-09-30 23:45"`.
- **Quote identifiers.** `gauge: "12345"` and WISKI IDs stay as text. Unquoted digits read as
  numbers.
- **No code runs.** `read_pdm_config()` refuses the YAML `!expr` tag outright.
- **Defaults fill gaps.** A key left out takes its default. A key given always wins.
- **Settings can be edited in R.** Read the file, change the list, then read it again: the
  reader checks the object too.

```r
settings <- read_site_settings("site.yml")
settings$effort <- "quick"
settings <- read_site_settings(settings)   # checked again
```

## 3. Model files

### 3.1 A PDM configuration

A configuration is a nested map. Each component has a `type` and its own parameters.

```yaml
distribution:               # the capacity distribution
  type: pareto
  cmin: 0.0                 # mm
  cmax: 140.0               # mm
  b: 0.4
recharge:                   # soil to groundwater
  type: standard
  kg: 24.0
  bg: 1.0
  st: 0.0
surface:                    # fast routing
  type: cascade
  k1: 2.0                   # h
  k2: 4.0                   # h
groundwater:                # slow routing
  type: cubic
  kb: 10000.0
  solver: adaptive
be: 1.0
fc: 1.0                     # rainfall factor
td: 0.0                     # time delay on the rain, h
qc: 0.0                     # constant flow, m3/s
area_km2: 44
dt: 1.0                     # model step, h
```

Top-level keys allowed: `distribution`, `recharge`, `surface`, `groundwater`, `be`, `fc`, `td`,
`qc`, `area_km2`, `dt`. Any other key is an error. Anything omitted takes the model default.
Units are millimetres and hours.

Component types:

| Component | `type` | Parameters |
|---|---|---|
| `distribution` | `pareto` | `cmin`, `cmax`, `b` |
| | `rectangular`, `triangular` | `cmin`, `cmax` |
| | `exponential` | `mean` |
| | `lognormal` | `meanlog`, `sdlog` |
| `recharge` | `standard` | `kg`, `bg`, `st` |
| | `demand` | `alpha`, `beta`, `qsat` |
| | `split` | `alpha` |
| | `split_unrestricted` | `alpha`, `beta` |
| `surface`, `groundwater` | `cascade` | `k1`, `k2` |
| | `linear` | `kb` |
| | `quadratic` | `kb` |
| | `cubic` | `kb`, `solver` (`adaptive` or `smith`) |
| | `power` | `k`, `m`, `solver`, `rtol`, `atol` |
| | `exponential` | `a`, `gamma` |

`parameter_catalog()` lists every parameter with units, domain and provenance. A wrong type
fails with the list of valid ones. A wrong parameter name fails as an unused argument.

The path a model file takes when it is read:

```mermaid
flowchart LR
    f["model.yml"] --> e{{"Contains !expr?"}}
    e -->|"Yes"| x1["Refused: expressions not permitted"]
    e -->|"No"| y["Parse YAML, no code evaluated"]
    y --> z{{"Has a zones map?"}}
    z -->|"Yes"| mz["Multi-zone build"]
    z -->|"No"| sz["Single-zone build"]
    sz --> k{{"Top-level keys known?"}}
    k -->|"No"| x2["Error naming the key"]
    k -->|"Yes"| r["Each component built from its type"]
    mz --> r
    r --> v{{"Type and parameters valid?"}}
    v -->|"No"| x3["Error: valid types, or unused argument"]
    v -->|"Yes"| ok["Validated configuration list"]
    ok --> lm["load_pdm_model returns the model"]
```

### 3.2 Groundwater extension

An `extension` block under `groundwater` wraps a linear, quadratic or cubic store with underflow,
spring loss and abstraction.

```yaml
groundwater:
  type: cubic
  kb: 5000
  extension:
    ku: 12000      # underflow time constant, h (Inf for none)
    dbu: 400       # baseflow-underflow deficit, mm
    ca: 0.002      # constant abstraction, mm/h
```

Further keys are `alpha_b`, `fa`, `smax_b`, `ys` and `hw`. See `?groundwater_extension`.

### 3.3 Two or more zones

A configuration with a `zones` map is a multi-zone model. The top level takes only `zones`,
`area_km2`, `dt` and `fc`. Each zone is a full single-zone configuration without `area_km2` or
`dt`. Every zone after the first gives a `share`, its fraction of the area. The first zone takes
the rest.

```yaml
area_km2: 100
dt: 0.25
fc: 1
zones:
  main:
    distribution: {type: pareto, cmin: 0, cmax: 140, b: 0.4}
    recharge: {type: standard}
    surface: {type: cascade, k1: 2, k2: 4}
    groundwater: {type: cubic, kb: 10000}
  fast:
    distribution: {type: pareto, cmin: 0, cmax: 40, b: 0.4}
    recharge: {type: standard}
    surface: {type: cascade, k1: 0.5, k2: 1}
    groundwater: {type: cubic, kb: 2000}
    share: 0.1
```

`two_zone_config()` builds this from a single-zone configuration. Parameters in a multi-zone
model are addressed as `zones.<name>.<path>`, such as `zones.fast.share`.

### 3.4 Presets

`pdm_presets()` lists thirteen named starting points. `pdm_presets("standard")` returns one as a
list. They are illustrative templates, not calibrations.

| Preset | What it varies |
|---|---|
| `standard` | A lowland water balance: slow groundwater drainage, baseflow index near 0.6 |
| `paper_cubic`, `figure5` | Moore (2007) settings |
| `rectangular`, `triangular`, `exponential`, `lognormal` | The capacity distribution |
| `demand`, `split` | The recharge option |
| `linear_groundwater`, `quadratic_groundwater`, `general_power`, `exponential_routing` | The groundwater store |

### 3.5 Writing a model back

```r
cfg <- pdm_presets("standard")
cfg$fc <- 1 / 3
write_pdm_config(cfg, "my_model.yml")
identical(read_pdm_config("my_model.yml")$fc, 1 / 3)   # TRUE
```

`write_pdm_config()` writes each number with the fewest digits that reproduce it exactly.
`yaml::write_yaml()` rounds to seven significant figures, which can change a calibrated model.
Use the package function for any file a model is read back from.

### 3.6 PACK snow model

`pack.yml` holds two named parameter sets, `image_hourly` and `report_daily`. Read one with
`pack_presets("report_daily")`, build the model with `pack_from_config()`. Unknown keys are
rejected. All rates are per hour, temperatures in degrees Celsius.

| Key | Meaning |
|---|---|
| `precipitation_factor` | Multiplier on precipitation before it is split |
| `snow_threshold_c` | Below this, precipitation falls as snow |
| `melt_threshold_c`, `melt_factor_mmh_c` | Degree-hour melt above the threshold |
| `retention_fraction` | Liquid the pack holds, in `[0, 1)` |
| `lower_rate_h`, `upper_rate_h` | Drainage rates of the wet store |
| `drain_threshold_c` | Below this the wet store does not drain |
| `areal_depletion`, `adc_depth_mm`, `adc_alpha` | How snow cover shrinks as the pack thins |
| `max_step_min` | Longest internal sub-step, minutes |

## 4. How the settings files connect

A catchment is one folder. Each module writes a numbered subfolder of the same shape:
`report.html`, `summary.md`, `handoff.yml`, `settings_used.yml`, `tables/` and `plots/`. A later
module takes what it needs from an earlier module's `handoff.yml`, never by hand.

```text
My_River/
  rating.yml     ->  review_rating()      2_rating/
  rain.yml       ->  compare_rain()       1_rain/
  site.yml       ->  check_record()       3_checks/
                     calibrate_site()     4_calibration/
                     diagnose_site()      5_diagnostics/
                     input_uncertainty()  6_uncertainty/
  postproc.yml   ->  postprocess_site()   7_postprocessing/
  data/
  index.md                                  what has run, and what is out of date
```

Run `review_rating()` first, because the rain comparison's water balance reads
`2_rating/handoff.yml`. `catchment_status()` rewrites `index.md`.

`new_catchment("My_River")` writes the folder and copies the templates. It never overwrites a
file already there. `new_catchment(path, practice = TRUE)` fills it with made-up data, with faults
on purpose, for the modules to find. `new_site()` is the single-file version for a calibration
alone.

The same chain as a map of what each module reads and writes. Dashed arrows are optional
inputs.

```mermaid
flowchart LR
    rating["rating.yml"] --> rr["review_rating"]
    rr --> h2[("2_rating/handoff.yml")]

    rain["rain.yml"] --> cr["compare_rain"]
    h2 --> cr
    cr --> h1[("1_rain/handoff.yml")]

    site["site.yml"] --> ck["check_record"]
    ck --> h3[("3_checks")]
    h1 -.-> cs
    h2 -.-> cs
    h3 --> cs["calibrate_site"]
    site --> cs
    cs --> h4[("4_calibration")]

    h4 --> dg["diagnose_site"]
    h4 --> iu["input_uncertainty"]
    dg --> h5[("5_diagnostics")]
    iu --> h6[("6_uncertainty")]

    pp["postproc.yml"] -.-> ps["postprocess_site"]
    h4 --> ps
    h3 --> ps
    ps --> h7[("7_postprocessing")]

    h1 --> idx["index.md via catchment_status"]
    h2 --> idx
    h4 --> idx
    h7 --> idx
```

## 5. Settings file reference

### 5.1 `rating.yml`

Read by `read_rating_settings()`. Reviews a flow station's rating and writes `2_rating`. Every
input left null leaves its own check out, and the report says so.

| Group | Key | Default in template | Meaning |
|---|---|---|---|
| `files` | `data_folder` | `data` | Where the files are |
| | `output_folder` | `2_rating` | Where the module writes |
| | `flow_file` | `flow.csv` | Flow, m3/s |
| | `step_hours` | `0.25` | The record check needs 15-minute data |
| | `period_from`, `period_to` | null | Null takes the flow's whole record |
| `stage` | `stage_file` | null | Stage, m |
| | `flow_station_wiski` | null | Downloads stage with reach.io if there is no file |
| | `top_stage_m` | null | Rating's top; null takes the highest gauging |
| | `bankfull_stage_m` | null | Stage above which water may bypass the section |
| | `stage_uncertainty_m` | `0.005` | Systematic stage error to test |
| `gaugings` | `gaugings_file`, `gauging_station_id` | null | The gaugings, and the station id if the file holds others |
| | `ratings_file`, `rating_station_id` | null | The operational ratings export |
| `dry_weather` | `rain_file` | null | A rain series, for stage rising in dry weather |
| | `dry_hours`, `dry_rain_mm` | `48`, `0.5` | What counts as dry |
| `candidate` | `candidate_rating` | `auto` | `auto`, `always` or `never` |
| | `candidate_boot` | `500` | Draws for the band; 100 or more, or 0 for none |
| | `gauging_uncertainty` | null | Shared gauging error as a fraction, such as `0.03` |
| | `gauging_group` | null | A column whose values share an error |

A candidate rating is for the hydrometry team to review. It never replaces the operational one.

### 5.2 `rain.yml`

Read by `read_rain_settings()`. Builds catchment rainfall several ways, and finds which best
explains the flow. Only `area_km2` must be given.

| Group | Key | Meaning |
|---|---|---|
| `catchment` | `area_km2` | Required. Catchment area, km2 |
| | `step_hours` | `0.25` or `1` |
| | `catchment_boundary` | Shapefile, GeoPackage, or CSV with `x` and `y`, in `data_folder` |
| | `grid_spacing_m` | Averaging grid. 500 suits most catchments; 250 below about 20 km2 |
| `files` | `data_folder`, `output_folder` | Defaults `data`, `1_rain` |
| | `flow_file`, `pet_file` | Flow in m3/s; PET in mm per step |
| | `temperature_file`, `latitude` | Check PET against Oudin's estimate |
| `period` | `period_from`, `period_to` | From inclusive, to exclusive, UTC |
| | `year_start_month` | `10` for water years, `1` for calendar years |
| `rain_gauges` | `gauge_source` | `hydrology_api` or `files` |
| | `search_radius_km` | Null searches to the boundary's farthest point plus 10 km |
| | `gauge_ids` | WISKI IDs. Empty lists nearby gauges and stops |
| | `gauges` | For `files`: `name`, `file`, `x`, `y` (British National Grid, m) |
| | `thiessen_weights` | Name or ID to share, adding to 1. Empty works them out |
| `averages` | `rain_methods` | See below |
| | `drop_one_gauge` | Rebuild without each gauge in turn. `true` by default |
| `long_term_average` | `lta_rain_file` | NetCDF on British National Grid, mm a year |
| | `lta_correction` | `none`, `relative` or `absolute` |
| | `correction_from`, `correction_to` | The long record used for the factors |
| `radar` | `radar_folder`, `radar_pattern` | Daily H19 files |
| | `radar_scan_only` | `true` lists file layouts and stops |
| | `radar_processed_folder`, `radar_polygon_id` | The yearly extracts: much faster |
| `other_rain` | `other_rain_files` | Named series built elsewhere |
| `events` | `event_max_response_h` | Longest response time searched, h. Default 150 |
| | `event_independent` | Merge the bursts of one event. Default `true` |
| | `missed_share`, `missed_min_mm` | When a series counts as having missed a storm |

`rain_methods` takes any of: `thiessen`, `equal`, `equal_all`, `idw`, `multiquadric`,
`multiquadric_lta`, `kriging`, `ked_lta`, `h19`, `h19_bias`, `h19_season`, `multiquadric_h19`,
`ked_h19`. A method whose inputs are missing is skipped, and the report says why.

Two settings stop a first run early on purpose. An empty `gauge_ids` lists the gauges near the
catchment, with a map. `radar_scan_only: true` lists the radar files' layouts.

The rating's keys (`stage_file`, `gaugings_file` and the rest) belong in `rating.yml`. A
`rain.yml` that still gives one is refused, with a message saying where it goes.

### 5.3 `site.yml`

Read by `read_site_settings()`. Required: `site: area_km2`, `data: flow` and `data: pet`, the rain
(`data: rain` or `rain_comparison`), `calibration` and `validation`.

| Where | Key | Meaning |
|---|---|---|
| `site:` | `name`, `gauge`, `area_km2` | The site. Quote the gauge number |
| `data:` | `folder`, `step_hours` | `0.25` for 15-minute, `1` for hourly |
| | `flow`, `pet`, `rain` | CSVs with a date-time and a value column. `rain` may be a named map, and the first calibrates |
| | `rain_gauges` | Single gauges to check against the river |
| windows | `calibration`, `validation` | Two-element lists. Use whole water years, with a year of warm-up before |
| run | `output` | `.` puts modules beside the file |
| | `stop_after_checks` | `true` checks the data and stops. Default in the template |
| | `calibration_mode` | `auto`, `manual` or `both` |
| | `effort` | `quick`, `standard` or `thorough` |
| | `bayes_generations` | With `thorough`. 2000 takes about half an hour on ten years of 15-minute data |
| rain | `rainfall_factor` | `fixed`, a range such as `[0.9, 1.3]`, `auto`, or null |
| | `rain_error` | A fraction. 0.1 to 0.2 suits several gauges. Null takes the comparison's, or 0.15 |
| | `rain_comparison` | The `compare_rain()` output folder. Then drop `data: rain` |
| | `choices` | `auto` or `manual` |
| snow | `snow`, `temperature` | PACK before the PDM. Worth it when 5% or more falls as snow |
| floods | `thresholds` | List of `{name, value}` in m3/s |
| | `performance_standards` | Only the limits a project has changed: `flow_pct`, `timing_min`, `volume_pct`, `share_pct` |
| | `highest_gauged_m3s` | Peaks above it are flagged |
| scoring | `forecast_use` | `stage`, `hydrodynamic_rated` or `hydrodynamic_own` |
| | `peak_tolerance` | `auto`, `0`, or a multiple of the rating's band |
| | `peak_tolerance_cap` | Most the tolerance may be, as a share of the flow |
| | `mask_quality`, `mask_periods` | Flow known to be wrong, left out of scores |
| comparison | `pdm_for_pcs_inp`, `previous_project`, `regional_results` | An existing model, an earlier run, the CAMELS-GB bulk results |
| record | `owner`, `steward` | Written into the calibration log |

`rain_gauges` here means single gauges checked against the river. In `rain.yml` it heads the
gauges that build the averages. The word is shared; the jobs differ.

A mask period looks like this:

```yaml
mask_periods:
  - {from: "2015-12-05 06:00", to: "2015-12-07 18:00", reason: "gauge drowned out"}
```

`calibration_mode` decides who calibrates. `auto` searches and proposes a candidate. `manual`
registers the data and stops, ready for `calibration_app()`. `both` searches, then opens the app
to refine. All trials go in one log, `4_calibration/project`.

```mermaid
flowchart TD
    cm{{"calibration_mode"}}
    cm -->|"auto"| a1["calibrate_site searches"]
    a1 --> a2["Proposes the best result as candidate"]
    a2 --> a3["Validates it"]
    cm -->|"manual"| m1["calibrate_site registers the data and stops"]
    m1 --> m2["calibration_app: each trial logged with reasoning"]
    m2 --> m3["Run calibrate_site again to validate"]
    cm -->|"both"| b1["calibrate_site searches"]
    b1 --> b2["calibration_app refines the candidate"]
    b2 --> m3
    a3 --> log[("4_calibration/project: one log of every trial")]
    m3 --> log
```

`choices: auto` takes every automatic choice that a null setting leaves open, records each with
its reason, and marks the run for review. `choices: manual` takes each setting's own default. A
setting you give wins in both. Run `review_calibration()` afterwards.

`forecast_use` says how the forecast will be used, and so how hard to score peaks where the
rating is least sure.

| Value | Meaning | Peak tolerance under `auto` |
|---|---|---|
| `stage` | Flow goes back through the same rating | None: rating errors cancel |
| `hydrodynamic_rated` | Flow feeds a model fitted to rated flow | None |
| `hydrodynamic_own` | Flow feeds a model with its own hydraulics | Half the rating's 95% band |

### 5.4 `postproc.yml`

Read by `read_postproc_settings()`. Tries AR error correction on the calibrated model, as IMFS
updates a forecast. It recommends a set for sign-off and never adopts one. With no file, defaults
apply.

| Group | Key | Template value | Rule |
|---|---|---|---|
| `scoring` | `lead_times_h` | `[1, 2, 3, 4, 5, 6]` | Hours scored |
| | `key_lead_h` | `2` | Must be one of `lead_times_h` |
| | `lower_limit` | `0` | Flow below which an update is held, m3/s |
| `sets` | `candidates` | `[default, family, fitted, arma]` | Sets tried |
| | `order` | `3` | 2 or 3 |
| | `ma_order` | `1` | 1 or 2 |
| `feh` | `propwet`, `dplbar`, `dpsbar`, `urbext` | null | Checks time to peak. Give the first three or none |
| `diagnostics` | `boxcox_lambda` | `0.3` | 0 is the natural log |
| | `warning_thresholds_m3s` | null | Null takes `site.yml`'s, or half QMED and QMED |
| `proof_of_concept` | `et_ar`, `et_ar_window_h`, `et_ar_trigger_mm`, `regime_sets` | `true`, `3`, `5`, `true` | Never recommended |

Within 2%, the simpler set wins, in this order: an AR set over the ARMA set. The coefficients and
checks are for 15-minute models. A model at another step runs for testing only, and the hand-off
says so.

### 5.5 `basin.yml`

Read by `calibrate_batch()`, one per basin. Only `area_km2` and `calibration` are required.

| Key | Meaning | Default |
|---|---|---|
| `area_km2` | Catchment area, km2 | Required |
| `calibration` | Start and end | Required |
| `validation`, `test` | Check window, and a window kept back and scored once with `test = TRUE` | None |
| `catchment`, `gauge` | Names for the project | The folder name |
| `config` | The basin's own model file, in the folder | The batch's `structure` |
| `headline` | The score runs are ranked by | `nse` |
| `tie_tolerance` | Scores within this of the best count as equal | `0.02` |
| `thresholds` | `{name, value, unit}`; `unit` is `flow` or `level` | None |
| `rating` | A rating CSV, for thresholds given as level | None |
| `highest_gauged_m3s` | Flows above it are flagged | None |
| `wettest_years` | Wettest water years held back for the test | `2` |
| `snow` | `true`, a PACK preset name, or a PACK YAML file in the folder | None |

The scoring keys (`forecast_use`, `peak_tolerance`, `peak_tolerance_cap`, `rating_band`,
`mask_periods`, `mask_quality`, `rain_comparison`, `rainfall_factor`, `choices`) are read by the
same code as `site.yml`, so a site and a basin are scored alike.

Each basin folder holds `forcing.csv` (`time`, `rain`, `pet`, in UTC and mm per interval),
`flow.csv` (`q_m3s`) and `basin.yml`. With `snow: true`, `forcing.csv` also needs a
`temperature` column, and `rain` holds all precipitation.

## 6. Worked examples

### 6.1 Calibrate one site from scratch

```r
library(reach.hydro)

new_catchment("My_River")          # folder, templates, empty data/
# Put flow.csv, pet.csv, rain.csv and catchment.shp in My_River/data, then edit the YAML.

review_rating("My_River")          # 2_rating: is the flow record sound?
compare_rain("My_River")           # 1_rain: first run lists nearby gauges and stops
# Fill gauge_ids in rain.yml, run compare_rain() again.

settings <- read_site_settings("My_River/site.yml")
settings                           # shows what will be run
check_record(settings)             # 3_checks: read report.html before going on

settings$stop_after_checks <- FALSE
calibrate_site(settings)           # 4_calibration
diagnose_site(settings)            # 5_diagnostics
input_uncertainty(settings)        # 6_uncertainty
postprocess_site("My_River/site.yml")   # 7_postprocessing, from postproc.yml
catchment_status("My_River")       # index.md: what has run, what is stale
```

The first run stops twice on purpose. This is the route through those stops:

```mermaid
flowchart TD
    a["new_catchment"] --> b["Fill data/ and the YAML"]
    b --> c["review_rating"]
    c --> d["compare_rain"]
    d --> g{{"gauge_ids empty?"}}
    g -->|"Yes"| g2["Lists nearby gauges with a map, then stops"]
    g2 --> g3["Put chosen WISKI IDs in rain.yml"]
    g3 --> d
    g -->|"No"| e["Rain comparison written to 1_rain"]
    e --> f["read_site_settings, then check_record"]
    f --> s{{"stop_after_checks true?"}}
    s -->|"Yes"| s2["Read 3_checks/report.html, then stop"]
    s2 --> s3["Set stop_after_checks to false"]
    s3 --> h
    s -->|"No"| h["calibrate_site"]
    h --> i["diagnose_site and input_uncertainty"]
    i --> j["postprocess_site"]
    j --> k["catchment_status"]
```

### 6.2 Try it on made-up data first

This is the whole route, modules 1 to 7, on a made-up catchment. It needs no network and writes
only to a temporary folder. The practice `site.yml` already sets `effort: quick`, so the
calibration takes about a minute. Run it one block at a time and read what each prints.

```r
library(reach.hydro)

# Make the catchment: data/, rating.yml, rain.yml, site.yml, postproc.yml.
# The data hold faults on purpose, for the modules to find.
dir <- file.path(tempdir(), "practice")
new_catchment(dir, practice = TRUE)
list.files(dir, recursive = TRUE)
catchment_status(dir)                      # nothing has run yet

# 2_rating: is the flow record sound? Hydrometry's file, so it goes first.
rating <- review_rating(dir)
rating

# 1_rain: which catchment rain explains the flow best?
rain_settings <- read_rain_settings(file.path(dir, "rain.yml"))
rain_settings                              # every key, defaults included
comparison <- compare_rain(rain_settings)
comparison                                 # the recommendation, and its warnings

# 3_checks: a first look at the record. A new site.yml stops here on purpose.
settings <- read_site_settings(file.path(dir, "site.yml"))
settings$stop_after_checks                 # TRUE
checks <- check_record(settings)           # read 3_checks/summary.md before going on
calibrate_site(settings)                   # NULL, and a note: it stops after the checks

# 4_calibration, 5_diagnostics, 6_uncertainty.
settings$stop_after_checks <- FALSE
calibration <- calibrate_site(settings)    # the project and the log of every run
diagnostics <- diagnose_site(settings)     # hydrographs, residuals, floods
uncertainty <- input_uncertainty(settings) # rain and evaporation errors carried

# 7_postprocessing: AR error correction, from postproc.yml. Needs reach.postproc.
# The practice data are hourly, so the hand-off marks the sets as for testing only.
if (requireNamespace("reach.postproc", quietly = TRUE)) {
  corrected <- postprocess_site(settings)
  corrected$sets
}

# The front door: each module, when it ran, and whether anything is out of date.
catchment_status(dir)
```

The same route as a map:

```mermaid
flowchart LR
    n["new_catchment, practice = TRUE"] --> r["review_rating"]
    r --> c["compare_rain"]
    c --> k["check_record"]
    k --> stop{{"stop_after_checks"}}
    stop -->|"TRUE: stops"| set["Set it to FALSE"]
    set --> cal
    stop -->|"FALSE"| cal["calibrate_site"]
    cal --> d["diagnose_site"]
    cal --> u["input_uncertainty"]
    cal --> p["postprocess_site"]
    d --> s["catchment_status"]
    u --> s
    p --> s
```

Changing a setting in R is checked again when read, so a mistake shows at once:

```r
settings$effort <- "thorough"
settings <- read_site_settings(settings)   # checked, with every problem reported together
```

A misspelt key is refused by name. To see it, write a file beside `site.yml` with `effrot: quick`
and read it with `read_site_settings()`.

The full tour, which also covers a batch, is
`system.file("examples", "settings_files.R", package = "reach.hydro")`. It takes about five
minutes.

### 6.3 Let the rain comparison choose

In `site.yml`, point at the comparison and let it make the choices:

```yaml
data:
  folder: data
  step_hours: 0.25
  flow: flow.csv
  pet: pet.csv
  # no rain: line, as the comparison supplies it
rain_comparison: 1_rain
choices: auto
rainfall_factor: auto
forecast_use: stage
```

The run takes the recommended series, its rain error, its mask and its warnings. Each automatic
choice is recorded with its reason. A value you give still wins.

### 6.4 Hand-calibrate with the app

```yaml
calibration_mode: manual
effort: quick
```

```r
settings <- read_site_settings("My_River/site.yml")
calibrate_site(settings)                 # registers the data and stops
calibration_app("My_River")              # each trial logged with its reasoning
calibrate_site(settings)                 # validates the candidate, updates 4_calibration
```

### 6.5 A basin with snow

```yaml
# B07/basin.yml
area_km2: 52.3
calibration: ["2015-10-01", "2021-09-30 23:00"]
validation: ["2021-10-01", "2024-09-30 23:00"]
snow: report_daily          # or true, or a PACK file in this folder
forecast_use: stage
thresholds:
  - {name: Alert, value: 12, unit: flow}
```

`forcing.csv` needs a `temperature` column. PACK is not calibrated; only the PDM is.

### 6.6 A batch

```r
file.copy(system.file("examples", "basin.yml", package = "reach.hydro"), "basins/B01/basin.yml")

calibrate_batch("basins", "batch_out", starts = 10, test = TRUE)
batch_status("batch_out")     # while it runs
batch_results("batch_out")
review_batch("batch_out")     # what each basin chose
```

A batch can be stopped at any time and restarted with the same call. Each basin resumes from the
last step in its log. A failure is recorded with its reason, and the batch moves on. Fix the
cause, then run the same call again. Each basin's random starts depend on the seed and the basin's
name, so results do not change when other basins are added or removed.

A different model structure for every basin:

```r
calibrate_batch("basins", "batch_out", structure = "my_structure.yml")
```

A basin that names its own `config:` in `basin.yml` overrides it.

What a batch does for each basin, and how it recovers:

```mermaid
flowchart TD
    run["calibrate_batch"] --> q["Every basin queued in batch-status.csv"]
    q --> step{{"Next step in the basin's log?"}}
    step -->|"Done already"| skip["Skipped"]
    step -->|"Not done"| do["Start project, register data, select structure"]
    do --> cal["Automatic calibration"]
    cal --> cand["Propose candidate, then validate"]
    cand --> t{{"test = TRUE?"}}
    t -->|"Yes"| test["Test once on the held-back window"]
    t -->|"No"| fin
    test --> fin["Basin recorded as finished"]
    skip --> fin
    do -->|"Error"| fail["Failure and reason recorded; batch moves on"]
    fail --> fix["Fix the cause"]
    fix --> run
    fin --> out["batch_results and review_batch"]
```

### 6.7 Build, tweak and save a model

```r
cfg <- read_pdm_config(system.file("config", "standard.yml", package = "reach.hydro"))
cfg$area_km2 <- 44
cfg$dt <- 0.25
cfg$groundwater$extension <- list(ku = 12000, dbu = 400, ca = 0.002)
write_pdm_config(cfg, "my_model.yml")
model <- load_pdm_model("my_model.yml")
```

## 7. Errors you will meet

| Message | Cause | Fix |
|---|---|---|
| `Settings the script does not know: grid_spaceing_m` | Misspelt key in `rain.yml` | Correct the name |
| `The rating's settings belong in rating.yml` | A rating key in `rain.yml` | Move it, then run `review_rating()` |
| `YAML !expr expressions are not permitted` | The `!expr` tag in a model file | Write the value as a number |
| `type must be one of pareto, rectangular, ...` | Unknown component type | Use a type from section 3.1 |
| `Config contains unknown/duplicate/unnamed keys` | Misspelt top-level model key | Check the allowed list in 3.1 |
| `Zone configurations take their area from share and their step from the model` | `area_km2` or `dt` inside a zone | Remove them. Give `share` instead |
| `key_lead_h must be one of lead_times_h` | `postproc.yml` | Put the key lead in the list |

`site.yml` and `rain.yml` readers report every problem in one message, so fix them as a batch.

## 8. Where to read more

- `vignette("settings-files")` explains the same files in prose, with a worked tour.
- `vignette("rain-comparison")` reads a comparison's results.
- `vignette("many-catchments")` runs a batch.
- `vignette("calibration-log")` shows where each decision is recorded.
- `?read_pdm_config`, `?pdm_presets`, `?parameter_catalog`, `?two_zone_config`,
  `?groundwater_extension`.
