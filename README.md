# reach.hydro

<img src="man/figures/logo.svg" align="right" width=160/>

**Hydrological modelling for flood forecasting, for the REACH framework**  
Forecasting and Warning Team | Tier 1/2

---

## Overview

`reach.hydro` is the hydrology module of the REACH framework within the flode meta-package.
Forecasting comes first. The Probability Distributed Model (PDM, Moore 2007) is the primary method,
with calibration, restartable states and forecast updating. Flow and rainfall statistics and
goodness-of-fit metrics support it. The Flood Estimation Handbook (FEH), ReFH2 and FSR methods
support design flood estimation and are secondary.

> **Status.** The PDM in this package is the original reach.hydro implementation. It is being
> replaced by the pdmS7 implementation, which adds five capacity distributions, three recharge
> schemes, routing, PACK snow processing, multi-objective calibration and forecast updating. The
> import is scripted (`tools/import-pdms7.py`) and waits for the go-ahead. The plan is in
> `tools/import/README.md`. The design hydrology code is unaffected.

## Priorities

| Priority | Method | Standard | Key functions |
|----------|--------|----------|---------------|
| Primary | PDM rainfall-runoff | Moore (2007) | `pdm()`, `calibrate_pdm()`, `update_pdm_states()` |
| Supporting | Goodness of fit | - | `nse()`, `kge()`, `pbias()`, `far()`, `gof_metrics()` |
| Supporting | Flow and rainfall statistics | - | `flow_stats()`, `flow_duration_curve()`, `baseflow_separate()`, `rainfall_events()` |
| Supporting | `reach.io` HydroData adapters | - | `as_amax()`, `as_obs_flow()`, `hydrodata_values()` |
| Secondary | Statistical flood frequency | FEH Vol 3 | `feh_single_site()`, `feh_pooled()`, `feh_pot()` |
| Secondary | Rainfall frequency (DDF) | FEH Vol 4 | `feh_ddf()`, `feh_design_storm()` |
| Secondary | ReFH2 rainfall-runoff | Kjeldsen (2007) | `ReFH_params()`, `ReFH_run()` |
| Secondary | FSR/FEH unit hydrograph | NERC (1975) | `fsr_params()`, `fsr_run()` |

---

## Installation

```r
# install.packages("remotes")
remotes::install_github("JonPayneEA/reach.hydro")
```

---

## Quick start

### PDM rainfall-runoff

```r
library(reach.hydro)

p   <- pdm_params(dist = "pareto", cmax = 350, b = 0.4, St = 20, kg = 150, k1 = 8)
res <- pdm(rain, pet, params = p)
summary(res)

# Performance against observed flow
gof_metrics(obs_q, res$Q, warmup = 365)

# Compare all five distributions
tbl <- compare_distributions(rain, pet, obs_q = obs_q)

# Calibrate
cal <- calibrate_pdm(rain, pet, obs_q, dist = "pareto", metric = "kge")
cal$kge
```

### Original PDM files

These files are replaced when pdmS7 is imported.

| File | Contents |
|------|----------|
| `R/pdm_classes.R` | `PdmParams` and `ReachHydroResult` S3 classes |
| `R/pdm_numerical.R` | Numerical integration and root-finding helpers |
| `R/pdm_distributions.R` | Capacity distributions and dispatch functions |
| `R/pdm_stores.R` | AET, soil drainage, groundwater, surface store updates |
| `R/pdm_core.R` | Main `pdm()` function |
| `R/pdm_state_update.R` | State updating from observed flow |
| `R/pdm_calibration.R` | `calibrate_pdm()`, `compare_distributions()` |

---

## Design hydrology (secondary)

The Flood Estimation Handbook, ReFH2 and FSR methods are useful, and they sit behind the PDM in
priority. Forecasting is the primary use of the package; these functions support design flood
estimation. The same package also holds the flow and rainfall statistics (`flow_stats()`,
`baseflow_separate()`, `flow_duration_curve()`, `rainfall_events()` and others), the goodness-of-fit
metrics (`nse()`, `kge()`, `pbias()`, `far()`, `gof_metrics()`) and the `reach.io` HydroData adapters
(`as_amax()`, `as_obs_flow()`, `hydrodata_values()` and others).

### FEH Vol 3 - statistical flood frequency

```r
# Single-site GLO fit with bootstrap confidence intervals
fit <- feh_single_site(amax, dist = "glo", n_boot = 1000)
fit$growth_curve

# Pooled analysis with donor sites
fit_pool <- feh_pooled(
  subject_amax = amax,
  donor_list   = list(site_a = amax_a, site_b = amax_b),
  dist         = "glo"
)
fit_pool$growth_curve

# POT analysis
peaks <- peaks_over_threshold(flow, dates, threshold = 150)
fit_pot <- feh_pot(peaks$peak_flow, threshold = 150, n_years = 30)
```

### FEH Vol 4 - rainfall frequency and design storm

```r
# T-year rainfall depth at multiple durations
feh_ddf(duration_hr = c(1, 2, 4, 6, 12, 24),
        return_period = 100,
        rmed_1h = 12, rmed_1d = 38, saar = 900)

# Design storm hyetograph (15-minute timestep, summer profile)
storm <- feh_design_storm(duration_hr = 4, return_period = 100,
                           rmed_1h = 12, rmed_1d = 38, saar = 900,
                           dt_min = 15, season = "summer")
```

### ReFH2

```r
# Derive parameters from catchment descriptors
p <- ReFH_params(area = 250, bfihost = 0.45, saar = 850, farl = 0.98)

# Run model on design storm
res <- ReFH_run(storm, p)
ReFH_summary(res, area_km2 = 250)
```

### FSR/FEH unit hydrograph

```r
p   <- fsr_params(area = 150, bfihost = 0.4, saar = 800)
res <- fsr_run(storm, p, m5_60min = feh_m5_ratios(12, 38)["m5_60min"])
max(res$Q_mm)
```

| File | Contents |
|------|----------|
| `R/feh_lmoments.R` | L-moments engine: sample L-moments, GLO/GEV/GNO/PE3 fitting |
| `R/feh_vol3_statistical.R` | FEH Vol 3: single-site, pooled, POT flood frequency |
| `R/feh_vol4_rainfall.R` | FEH Vol 4: DDF model, design storm, M5 ratios, ARF |
| `R/feh_refh2.R` | ReFH2: parameter estimation, model run, summary |
| `R/feh_fsr_uh.R` | FSR/FEH: unit hydrograph, percentage runoff, full run |
| `R/flood_frequency.R` | Convenience wrappers: `fit_glo()`, `fit_gev()`, `return_period_flow()` |
| `R/flow_statistics.R` | `flow_stats()`, BFI, FDC, annual maxima, POT extraction |
| `R/rainfall_statistics.R` | Rainfall events, antecedent precipitation index, empirical IDF |
| `R/unit_conversions.R` | mm and m3/s conversions |
| `R/catchment_aggregation.R` | Areal rainfall, weighted spatial means |
| `R/reach_io_compat.R` | `reach.io` HydroData adapters |
| `R/gof_metrics.R` | NSE, KGE, PBIAS, FAR, `gof_metrics()` |

### Known gaps in the design hydrology code

- FEH DDF regional parameter sets (currently UK national average only); add regional coefficients
  from the FEH CD-ROM when available.
- Thiessen polygon weight computation for `areal_rainfall()`.
- L-moment ratio diagram plotting function using `lmrd_theoretical()`.
- Benchmark the FEH Vol 3 GLO/GEV fits against WINFAP outputs on real AMAX series before operational
  use.

---

## Governance

| Attribute | Value |
|-----------|-------|
| Version | see `DESCRIPTION` |
| Tier | 1 (PDM, metrics) / 2 (FEH methods, flow statistics) |
| Owner | Deputy Director (Technology) |
| Steward | Lead Developer (G7) |
| Parent document | Data & Digital Asset Governance Framework v1.3 |
| Testing | `testthat`; 70% line coverage required for Tier 1 functions |

---

## Upcoming features

See [UPCOMING_FEATURES.md](UPCOMING_FEATURES.md). Forecasting work is prioritised. Design hydrology
extensions (ReFH2 verification, regional DDF, FSR) are secondary.

---

## References

Moore, R.J. (2007). The PDM rainfall-runoff model. *Hydrology and Earth System
Sciences*, 11, 483-499. <https://doi.org/10.5194/hess-11-483-2007>

Faulkner, D. (1999). *Rainfall Frequency Estimation*. FEH Vol. 2.
CEH Wallingford.

Hosking, J.R.M. (1990). L-moments: Analysis and estimation of distributions
using linear combinations of order statistics. *JRSS-B*, 52(1), 105–124.

Hosking, J.R.M. & Wallis, J.R. (1997). *Regional Frequency Analysis*.
Cambridge University Press.

Kjeldsen, T.R. (2007). *The revitalised FSR/FEH rainfall-runoff method*.
Flood Studies Report Technical Note No. 1. CEH Wallingford.

NERC (1975). *Flood Studies Report*. Vol. 1. Natural Environment Research
Council, London.

Robson, A. & Reed, D. (1999). *Statistical Procedures for Flood Frequency
Estimation*. FEH Vol. 3. CEH Wallingford.
