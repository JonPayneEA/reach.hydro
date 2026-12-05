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
p <- refh2_params(area = 250, bfihost = 0.45, saar = 850, farl = 0.98)

# Run model on design storm
res <- refh2_run(storm, p)
refh2_summary(res, area_km2 = 250)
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

### References for the design hydrology methods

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
