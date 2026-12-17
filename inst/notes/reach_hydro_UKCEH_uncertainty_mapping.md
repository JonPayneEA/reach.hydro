# reach.hydro: Integration of UKCEH Hydrometric Uncertainty Analyses into Reporting and Performance Metrics

**Technical development proposal | 17 December 2026**

Observational uncertainty should inform the entire model-development process, beginning with rainfall and rating assessment, continuing through calibration, and ultimately influencing how model performance is interpreted and reported. Module 6 should consolidate and propagate uncertainty, not become the first place where it is considered.

The following mapping uses the seven-module architecture of reach.hydro, the recently reviewed flood-response implementation and the UKCEH WP3 source code. Additional metrics and report sections are proposed developments, not claims that they already exist in the package.

# 1. Master mapping of UKCEH analyses to reach.hydro

| UKCEH analysis | Primary reach.hydro module | Secondary modules | Integration priority |
|---|---|---|---|
| Rainfall instrument uncertainty | 1. Rain | 3, 4, 6 | High |
| Rainfall intensity-dependent uncertainty | 1. Rain | 4, 5, 6 | High |
| Stage measurement uncertainty | 2. Rating | 5, 6, 7 | Critical |
| Gauge-zero uncertainty | 2. Rating | 5, 6, 7 | Critical |
| Rating standard error | 2. Rating | 3, 4, 5 | Critical |
| Rating mean relationship uncertainty | 2. Rating | 4, 6 | Critical |
| Rating-limb uncertainty | 2. Rating | 4, 5, 6 | Critical |
| Rated discharge uncertainty | 2. Rating | 3, 4, 5, 6 | Critical |
| Weir measurement uncertainty | 2. Rating | 4, 5, 6 | High |
| Ultrasonic measurement uncertainty | 2. Rating | 4, 5, 6 | High |
| Highest gauging relative to QMED | 2. Rating | 3, 5 | High |
| Recent gauging deviation | 2. Rating | 3, 5 | High |
| Missing and suspect observations | 3. Checks | 1, 2, 4, 5 | High |
| Hydrometric traffic-light metrics | 3. Checks | 5, 6 | High |
| QMED uncertainty | 3. Checks / 6. Uncertainty | 4, 5 | High |
| Annual maxima uncertainty | 6. Uncertainty | 3, 5 | High |
| Flood-frequency uncertainty | 6. Uncertainty | 5 | High |
| Pooling group uncertainty | 6. Uncertainty | Extreme-event testing | Medium |
| Spatial uncertainty mapping | 3. Checks | Operational delivery | Medium |
| Combined uncertainty propagation | 6. Uncertainty | All modules | Strategic |

# 2. Module 1: Rainfall assessment

## 2.1 Additional metrics

| Proposed metric | Definition | Units |
|---|---|---|
| rain_u_standard | Standard rainfall measurement uncertainty | mm |
| rain_u_expanded | Expanded rainfall measurement uncertainty | mm |
| rain_u_relative | Relative standard uncertainty | % |
| rain_u_high_intensity | Measurement uncertainty under intense rainfall | % |
| rain_u_low_intensity | Measurement uncertainty under low rainfall intensity | % |
| rain_undercatch | Estimated systematic undercatch | % |
| rain_resolution | Measurement resolution | mm |
| rain_u_event_total | Uncertainty in storm rainfall accumulation | mm |
| rain_u_annual_total | Uncertainty in annual rainfall accumulation | mm |
| rain_u_catchment | Combined catchment rainfall uncertainty | mm |
| rain_gauge_influence | Sensitivity of catchment rainfall to individual gauges | % |
| rain_leave_one_out | Change in catchment rainfall following gauge removal | % |

## 2.2 Mapping to existing analyses

| Existing analysis | Proposed uncertainty enhancement |
|---|---|
| Double-mass plots | Compare accumulation departures against plausible measurement uncertainty |
| Rainfall ratios | Include uncertainty in relative rainfall accumulation |
| Rainfall weight assessment | Assess sensitivity to instrument bias |
| SAAR adjustment | Include uncertainty in long-term rainfall references |
| Seasonal rainfall assessment | Investigate seasonally dependent undercatch |
| Event rainfall assessment | Quantify uncertainty in individual storm totals |
| Gauge redundancy | Assess uncertainty following loss of individual gauges |
| Rainfall optimisation | Investigate whether alternative weights are distinguishable given measurement uncertainty |

## 2.3 Additional plots

- Rainfall intensity against relative uncertainty.
- Gauge-specific uncertainty component breakdown.
- Event rainfall totals with uncertainty intervals.
- Catchment rainfall uncertainty hydrographs.
- Double-mass plots with uncertainty envelopes.
- Leave-one-gauge-out comparison.
- Spatial distribution of rainfall measurement confidence.

## 2.4 Important scientific distinction

For a double-mass analysis, I would not generate cumulative uncertainty by assuming that rainfall measurement errors are independent at every timestep. Persistent undercatch and gauge calibration errors may be correlated over an entire storm or season. Ignoring that correlation would give deceptively narrow cumulative uncertainty intervals. The rainfall uncertainty model should distinguish random errors, systematic bias and spatial representativeness.

# 3. Module 2: Rating assessment

Proposed report section: Stage, rating and discharge uncertainty. The supplied scripts include stage uncertainty, rating derivatives, rating standard errors, inverse ratings and uncertainty propagation.

## 3.1 Stage uncertainty metrics

| Proposed metric | Description | Units |
|---|---|---|
| stage_u_instrument | Instrument standard uncertainty | mm |
| stage_u_datum | Gauge-zero standard uncertainty | mm |
| stage_u_combined | Combined stage standard uncertainty | mm |
| stage_u_expanded | Expanded stage uncertainty | mm |
| stage_u_low | Low-stage uncertainty | mm |
| stage_u_high | High-stage uncertainty | mm |

## 3.2 Rating statistical metrics

| Proposed metric | Description |
|---|---|
| rating_see_log | Standard error of logarithmic gauging residuals |
| rating_fse_factor | Fractional standard error expressed as a multiplicative factor |
| rating_fse_ea_pct | Existing EA-style percentage residual statistic |
| rating_smr | Standard error of the estimated mean relationship |
| rating_bias_pct | Systematic gauging deviation |
| rating_rmse | Absolute gauging residual RMSE |
| rating_recent_bias | Deviation among recent gaugings |
| rating_fse_high | High-flow rating error statistic |
| rating_fse_low | Low-flow rating error statistic |
| rating_n_gaugings | Number of valid gaugings |
| rating_n_per_limb | Number of valid gaugings per rating segment |

The UKCEH rating FSE script explicitly distinguishes logarithmic residual calculations from the existing EA workbook percentage formulation. Both could be retained, with unambiguous definitions and naming.

## 3.3 Rating extrapolation metrics

| Proposed metric | Definition |
|---|---|
| highest_gauging_qmed_ratio | Highest gauged discharge divided by QMED |
| highest_gauging_amax_ratio | Highest gauged discharge divided by largest annual maximum |
| peak_extrapolation_ratio | Event peak divided by highest supported gauging |
| threshold_extrapolation_ratio | Threshold-equivalent flow divided by highest gauging |
| events_extrapolated_pct | Percentage of assessed events exceeding gauging support |
| volume_extrapolated_pct | Percentage of assessed runoff volume occurring above gauging support |
| time_extrapolated_pct | Percentage of assessed timesteps exceeding gauging support |

## 3.4 Discharge uncertainty metrics

For a rating relationship $Q=C(h-a)^b$, the stage contribution is $u_{Q,h}=|dQ/dh|u_h$. Subject to appropriate independence assumptions, $u_Q=\sqrt{u_{Q,h}^2+u_{Q,r}^2}$.

| Proposed metric | Description |
|---|---|
| flow_u_stage | Discharge uncertainty attributable to stage measurement |
| flow_u_rating | Discharge uncertainty attributable to the rating |
| flow_u_combined | Combined discharge standard uncertainty |
| flow_u_expanded | Expanded discharge uncertainty |
| flow_u_lower | Lower observational uncertainty limit |
| flow_u_upper | Upper observational uncertainty limit |
| flow_u_relative_pct | Relative discharge uncertainty |
| flow_u_qmed | Discharge uncertainty evaluated at QMED |
| flow_u_q95 | Discharge uncertainty evaluated at Q95 |
| flow_u_warning | Discharge uncertainty evaluated at warning thresholds |

## 3.5 Additional rating report figures

- Rating curve with uncertainty envelope.
- Gauging residuals against stage and time.
- Rating derivative against stage.
- Absolute and relative discharge uncertainty against flow.
- Uncertainty component decomposition.
- Rating uncertainty by segment.
- Warning thresholds within or beyond gauging coverage.
- Comparison of old and proposed rating uncertainty.

This module should produce the authoritative observational uncertainty object consumed by downstream reach.hydro modules.

# 4. Module 3: Hydrological checks

## 4.1 Data quality metrics

| Proposed metric | Description |
|---|---|
| flow_missing_pct | Percentage of expected flow observations missing |
| flow_suspect_pct | Percentage of suspect flow observations |
| stage_missing_pct | Percentage of expected stage observations missing |
| rain_missing_pct | Percentage of expected rainfall observations missing |
| amax_rejected_pct | Percentage of rejected annual maxima |
| flood_event_completeness | Completeness during identified flood events |
| peak_observation_available_pct | Percentage of event peaks supported by valid observations |
| effective_calibration_years | Duration of usable calibration evidence |

Missing-data percentages should use the expected observation grid as the denominator, not merely the observations returned by an API.

## 4.2 Purpose-specific suitability assessment

| Assessment | Supporting metrics |
|---|---|
| Continuous calibration suitability | Completeness, general discharge uncertainty, rating stability |
| Flood calibration suitability | High-flow uncertainty, event completeness, gauging support |
| Baseflow calibration suitability | Low-flow uncertainty, lowest gauging, data quality |
| Peak timing suitability | Temporal resolution, timestamps, peak completeness |
| Threshold performance suitability | Stage uncertainty, rating support at thresholds |
| Extreme-event suitability | Extrapolation, QMED uncertainty, flood-frequency evidence |

## 4.3 Water-balance uncertainty

$B=P-Q-ET-\Delta S$. Its uncertainty depends on all constituent terms and their covariance.

| Proposed metric | Description |
|---|---|
| water_balance_residual | Estimated water-balance residual |
| water_balance_u | Uncertainty in the residual |
| water_balance_z | Residual divided by its standard uncertainty |
| runoff_coefficient_u | Uncertainty in the runoff coefficient |
| annual_balance_interval | Plausible annual water-balance range |

This would prevent insignificant residuals from being interpreted as evidence of groundwater losses, catchment leakage or incorrect rainfall weights. Conversely, a persistent residual substantially greater than plausible observational uncertainty would provide stronger evidence that the model conceptualisation needs investigation.

# 5. Module 4: Calibration

## 5.1 Additional calibration metrics

| Proposed metric | Definition |
|---|---|
| nse_raw | Conventional NSE |
| kge_raw | Conventional KGE |
| rmse_raw | Conventional RMSE |
| rmse_uncertainty_normalised | RMSE normalised by fixed observational uncertainty scales |
| observation_band_coverage | Fraction of simulations within observational uncertainty bounds |
| outside_band_rmse | RMS discrepancy outside observation uncertainty bounds |
| outside_band_bias | Signed discrepancy outside the bounds |
| uncertainty_weighted_loss | Loss using fixed observational uncertainty weights |
| flood_response_loss_raw | Original flood-response objective |
| flood_response_loss_uq | Experimental uncertainty-aware flood-response objective |

Standardised residual: $z_t=(Q_{sim,t}-Q_{obs,t})/\sqrt{u_{Q,t}^2+\sigma_0^2}$. The additional scale prevents observations with very small estimated uncertainty from acquiring disproportionate influence.

## 5.2 Calibration strategy comparison

| Strategy | Purpose |
|---|---|
| Conventional calibration | Baseline comparison |
| Uncertainty-weighted calibration | Investigate observational weighting |
| Uncertainty-band calibration | Investigate discrepancies beyond observation bounds |
| Observation-ensemble calibration | Propagate observational uncertainty into parameters |
| Combined rainfall and discharge ensembles | Investigate forcing and response uncertainty jointly |

## 5.3 Additional calibration report outputs

- Objective contributions before and after uncertainty treatment.
- Changes in calibrated parameters, flood-event performance and continuous performance.
- High-flow versus low-flow trade-offs.
- Sensitivity to uncertainty assumptions.
- Comparison on independent validation periods.
- Parameter distributions across observation ensembles.

If high-flow observations possess larger uncertainty, inverse-variance weighting could systematically reduce their influence. We would then have developed a sophisticated mathematical mechanism for ignoring floods. Rather unfortunate for a flood forecasting model.

# 6. Module 5: Model diagnostics and event reporting

## 6.1 Mapping uncertainty to existing performance metrics

| Existing metric | Additional uncertainty diagnostic |
|---|---|
| NSE | NSE distribution across plausible observation series |
| KGE | KGE distribution across plausible observation series |
| RMSE | RMSE relative to observational uncertainty |
| PBIAS | Confidence interval for estimated bias |
| Peak flow error | Peak-specific discharge uncertainty |
| Peak level error | Peak-specific stage uncertainty |
| Peak timing error | Uncertainty in identification of observed peak time |
| Event volume error | Propagated uncertainty in observed event volume |
| Rising-limb error | Observation uncertainty during the rising limb |
| Peak-rise error | Uncertainty in incremental flood response |
| Baseflow error | Low-flow observation uncertainty |
| Threshold crossing error | Uncertainty in observed crossing time |
| FAR | Sensitivity to uncertain threshold exceedance classification |
| POD | Sensitivity to uncertain observed exceedance episodes |
| CSI | Distribution across alternative observation realisations |

## 6.2 Proposed event-level metrics

| Metric identifier | Meaning |
|---|---|
| event_peak_obs_u | Standard uncertainty of observed peak flow |
| event_peak_obs_lower | Lower peak flow uncertainty limit |
| event_peak_obs_upper | Upper peak flow uncertainty limit |
| event_peak_error_std | Peak error relative to observational uncertainty |
| event_peak_outside_band | Whether the simulated peak lies outside observation bounds |
| event_peak_stage_u | Peak stage uncertainty |
| event_peak_time_u | Uncertainty in observed peak timing |
| event_volume_u | Uncertainty in observed event volume |
| event_rise_u | Uncertainty in incremental flood response |
| event_rise_error_std | Flood-response error relative to response uncertainty |
| event_rating_extrapolated | Whether the peak exceeds gauging support |
| event_qmed_class_confidence | Confidence in event magnitude classification |
| event_observation_confidence | Structured evidence-quality assessment |

## 6.3 Incremental flood-response uncertainty

For $R=Q_p-Q_b$, the response uncertainty is $u_R=\sqrt{u_p^2+u_b^2-2\rho u_pu_b}$, where rho represents correlation between peak and baseline errors.

Both peak and baseline discharge estimates have fixed standard uncertainties of 10 and 5 m3/s respectively (illustrative).

| Error correlation | Response standard uncertainty (m3/s) |
|---:|---:|
| -1.0 | 15.0 |
| 0.0 | 11.2 |
| 0.5 | 8.7 |
| 1.0 | 5.0 |

Correlation can substantially affect the confidence with which an incremental flood response is assessed. A shared additive datum error and a shared multiplicative rating error need not propagate in the same way. The preferred approach is to perturb the underlying rating and datum model coherently, rather than assign an arbitrary correlation coefficient.

## 6.4 Illustrative enhanced event report

| Event | Observed peak | Simulated peak | Peak error | Expanded observation uncertainty | RTMDG flow grade | Observation comparison |
|---|---:|---:|---:|---:|---|---|
| E01 | 100 | 92 | -8% | +/-5% | Very High | Outside interval |
| E02 | 100 | 92 | -8% | +/-20% | Very High | Within interval |
| E03 | 200 | 170 | -15% | +/-25% | High | Within interval |
| E04 | 200 | 170 | -15% | +/-5% | High | Outside interval |
| E05 | 400 | 280 | -30% | +/-35% | Moderate | Within interval |

Observation confidence and model performance are separate assessment dimensions. They should not be combined into an artificial uncertainty-adjusted pass mark.

# 7. Module 6: Uncertainty analysis

## 7.1 Proposed uncertainty submodules

| Submodule | Analysis |
|---|---|
| 6.1 | Rainfall measurement uncertainty |
| 6.2 | Catchment rainfall representation uncertainty |
| 6.3 | Stage and rating uncertainty |
| 6.4 | Observation-ensemble uncertainty |
| 6.5 | Parameter uncertainty |
| 6.6 | Model structural uncertainty |
| 6.7 | Initial-state uncertainty |
| 6.8 | QMED and flood-frequency uncertainty |
| 6.9 | Combined predictive uncertainty |
| 6.10 | Uncertainty attribution |

## 7.2 QMED and flood-frequency metrics

| Proposed metric | Description |
|---|---|
| qmed_obs | Observed QMED estimate |
| qmed_descriptor | Catchment descriptor QMED estimate |
| qmed_ci_lower / qmed_ci_upper | QMED interval limits |
| qmed_sampling_u | Sampling contribution to QMED uncertainty |
| qmed_rating_u | Rating contribution to QMED uncertainty |
| qmed_class_stability | Stability of flood classifications |
| amax_rating_u | Rating-related annual maximum uncertainty |
| q100_lower / q100_upper | 1% AEP flood uncertainty interval |
| q1000_lower / q1000_upper | 0.1% AEP flood uncertainty interval |
| growth_curve_u | Flood growth-curve uncertainty |
| pooling_u | Uncertainty propagated through the pooling procedure |

The report should identify whether these intervals represent observational, sampling, regionalisation or combined uncertainty.

## 7.3 Parameter uncertainty metrics

| Proposed metric | Description |
|---|---|
| parameter_median | Median parameter estimate across retained solutions |
| parameter_p05 / parameter_p95 | Lower and upper parameter quantiles |
| parameter_cv | Relative parameter variability, where meaningful |
| parameter_obs_sensitivity | Parameter sensitivity to observation perturbations |
| parameter_rain_sensitivity | Parameter sensitivity to rainfall perturbations |
| parameter_correlation | Compensatory behaviour between parameters |
| parameter_bound_frequency | Frequency with which a parameter reaches its bound |

## 7.4 Predictive uncertainty metrics

| Proposed metric | Purpose |
|---|---|
| flow_p05, flow_p50, flow_p95 | Simulation ensemble quantiles |
| stage_p05, stage_p50, stage_p95 | Stage ensemble quantiles |
| peak_prediction_interval | Predictive uncertainty in event peaks |
| timing_prediction_interval | Predictive uncertainty in peak timing |
| volume_prediction_interval | Predictive uncertainty in event volume |
| rise_prediction_interval | Predictive uncertainty in incremental response |
| prediction_interval_width | Predictive precision |
| prediction_interval_coverage | Empirical interval coverage |
| prob_threshold_exceedance | Ensemble probability of threshold exceedance |
| crps | Probabilistic predictive performance |

## 7.5 Uncertainty attribution

| Experiment | Rainfall | Rating | Parameters | Initial states |
|---|---|---|---|---|
| E0 | Fixed | Fixed | Fixed | Fixed |
| E1 | Varied | Fixed | Fixed | Fixed |
| E2 | Fixed | Varied | Fixed | Fixed |
| E3 | Fixed | Fixed | Varied | Fixed |
| E4 | Fixed | Fixed | Fixed | Varied |
| E5 | Varied | Varied | Fixed | Fixed |
| E6 | Varied | Varied | Recalibrated | Fixed |
| E7 | Varied | Varied | Recalibrated | Varied |

The distinction between varying parameters independently and recalibrating parameters conditional on perturbed observations is essential. These experiments should not be interpreted as additive variance contributions unless the experimental design and interaction effects support that interpretation.

# 8. Module 7: Forecast post-processing

## 8.1 Additional metrics

| Existing forecast assessment | Proposed uncertainty enhancement |
|---|---|
| ARMA residual error | Residual relative to observation uncertainty |
| Forecast RMSE by lead time | Distribution across observation realisations |
| Forecast bias | Confidence interval for estimated bias |
| Corrected forecast performance | Distinguish correction benefit from observational noise |
| Forecast peak error | Peak-specific observational confidence |
| Forecast threshold performance | Sensitivity to uncertain exceedance classification |
| Updating effectiveness | Response to observation perturbations |
| Model correction magnitude | Magnitude of correction relative to measurement uncertainty |

Proposed identifiers:

- innovation_u_standardised
- correction_to_observation_u_ratio
- forecast_rmse_by_lead_uq
- forecast_bias_by_lead_ci
- forecast_interval_coverage
- forecast_interval_width
- forecast_threshold_probability
- forecast_brier_score
- forecast_crps
- forecast_skill_vs_uncorrected

## 8.2 Scientific opportunity

For state estimation or forecast updating, the measurement error covariance can influence how strongly observations should correct the model. Where the updating methodology supports it, hydrometric uncertainty could provide an evidential basis for observation-error covariance rather than adopting arbitrary values. For conventional ARMA correction, the uncertainty estimates would initially be better used for diagnostic and sensitivity assessment rather than directly altering the correction algorithm.

# 9. Proposed Module 8: Operational Delivery and Assurance

## 9.1 Mapping to RTMDG deliverables

| Deliverable | Uncertainty information |
|---|---|
| Data Register | Measurement uncertainty and provenance |
| Rainfall assessment | Rain gauge and catchment rainfall uncertainty |
| Rating assessment | Rating uncertainty and gauging support |
| Calibration report | Sensitivity to observational uncertainty |
| Validation report | Performance metric uncertainty |
| Event hydrographs | Observational uncertainty envelopes |
| Table A performance assessment | Conventional grades plus supplementary observation confidence |
| Threshold performance | Sensitivity to observation uncertainty |
| Extreme-event assessment | Flood-frequency and rating extrapolation uncertainty |
| Configuration Guide | Applicable rating and observation limitations |
| FIF summary | Operational interpretation of known uncertainties |
| Data Improvement Plan | Prioritised observational improvements |
| Technical assurance register | Method validity and uncertainty evidence |

These additional reporting outputs should be supplementary to existing RTMDG requirements unless formally adopted into the guidance.

## 9.2 Proposed operational uncertainty scorecard

| Assessment | Metric | Illustrative result |
|---|---|---|
| Rainfall confidence | Expanded catchment rainfall uncertainty | +/-12% |
| High-flow observation confidence | Expanded discharge uncertainty at QMED | +/-18% |
| Rating support | Highest gauging / QMED | 1.25 |
| Flood classification confidence | Events with uncertain magnitude classification | 8% |
| Rating extrapolation | Events exceeding available gauging support | 22% |
| Flood response | Median expanded peak-rise uncertainty | +/-15% |
| Calibration sensitivity | NSE range across observation ensembles | 0.84-0.91 |
| Extreme-flow evidence | Q100 uncertainty interval | 250-470 m3/s |
| Operational confidence | Threshold sensitivity assessment | Review required |

# 10. Proposed output file architecture

```text
outputs/
|-- rain/
|   |-- rainfall_uncertainty.csv
|   |-- rainfall_event_uncertainty.csv
|   `-- rainfall_sensitivity.csv
|-- rating/
|   |-- stage_uncertainty.csv
|   |-- rating_uncertainty.csv
|   |-- rating_limb_statistics.csv
|   |-- discharge_uncertainty.parquet
|   `-- rating_extrapolation.csv
|-- checks/
|   |-- hydrometric_suitability.csv
|   |-- data_quality_metrics.csv
|   `-- water_balance_uncertainty.csv
|-- calibration/
|   |-- calibration_uncertainty_metrics.csv
|   `-- observation_ensemble_results.parquet
|-- diagnostics/
|   |-- event_uncertainty_metrics.csv
|   |-- flood_response_uncertainty.csv
|   `-- threshold_uncertainty.csv
|-- uncertainty/
|   |-- parameter_uncertainty.csv
|   |-- qmed_uncertainty.csv
|   |-- flood_frequency_uncertainty.csv
|   |-- predictive_ensemble.parquet
|   `-- uncertainty_contributions.csv
|-- postprocessing/
|   |-- forecast_uncertainty_by_lead.csv
|   `-- forecast_verification.csv
`-- operational_delivery/
    |-- uncertainty_summary.html
    |-- scientific_confidence_register.csv
    `-- data_improvement_plan.csv
```

The underlying data should have consistent identifiers, units, uncertainty definitions, coverage factors, applicability periods and provenance records.

# 11. Cross-package implementation responsibilities

| Package | Responsibility |
|---|---|
| reach.io | Hydrometric data ingestion, instrument metadata and quality flags |
| reach.rate | Stage, gauging, rating and discharge uncertainty |
| reach.meteo | Rainfall instrument uncertainty |
| reach.basin | Spatial aggregation and catchment rainfall uncertainty |
| reach.hydro.feh | QMED, annual maxima and flood-frequency uncertainty |
| reach.hydro | Calibration, diagnostics and uncertainty propagation |
| reach.postproc | Forecast correction and updating uncertainty |
| reach.validate, planned | Standardised uncertainty-aware verification |
| reach.viz | Common uncertainty visualisations |
| reach.utils | Provenance, configuration and shared uncertainty utilities |
| flode | Integration and shared software environment |

# 12. Prioritised development plan

| Phase | Development | Reports affected |
|---|---|---|
| P0.1 | Verify UKCEH rating and stage equations | Rating |
| P0.2 | Create standard observation uncertainty objects | Rating, Calibration, Diagnostics |
| P0.3 | Generate discharge uncertainty time series | Rating, Diagnostics |
| P0.4 | Add event-specific rating uncertainty metrics | Diagnostics |
| P0.5 | Add incremental flood-response uncertainty | Calibration, Diagnostics |
| P0.6 | Add observation uncertainty envelopes to event hydrographs | Diagnostics |
| P1.1 | Rainfall instrument uncertainty | Rain |
| P1.2 | Catchment rainfall uncertainty | Rain, Checks |
| P1.3 | Hydrometric suitability assessment | Checks |
| P1.4 | QMED uncertainty and event classification sensitivity | Checks, Diagnostics |
| P1.5 | Flood-frequency uncertainty | Uncertainty |
| P2.1 | Observation-ensemble calibration | Calibration, Uncertainty |
| P2.2 | Combined forcing and parameter experiments | Uncertainty |
| P2.3 | Operational threshold uncertainty | Diagnostics, Operational Delivery |
| P3.1 | Forecast uncertainty propagation | Postprocessing |
| P3.2 | Probabilistic skill assessment | Postprocessing |
| P3.3 | Automated scientific confidence reporting | Operational Delivery |

# 13. Recommended UKCEH reference implementations

UKCEH WP3, Quantifying and Communicating Hydrometric Uncertainty, code updated 10 December 2026:

- combined_uncertainty_functions.R
- FEH_POOLING_2025.R
- getting_ratings_and_gaugings.R
- metric_calculation.R
- Rating_curve_FSE_general.R
- Stage_slider_general.R
- Traffic_Lights.R
- Uncertainty_In_Pooling_Group.R
- Rain_uncert_calculator/server.R and ui.R
- ISO_sources.csv
- NRFA_uncertainty_tab_outline3.csv

The scripts should be treated as scientific reference material requiring verification, rather than production-ready package code.

# 14. Recommended reporting philosophy

| Dimension | Scientific question | Example metric |
|---|---|---|
| Performance | How closely does the model reproduce the observations? | NSE, peak error, timing error |
| Observational confidence | How well constrained are those observations? | Rating uncertainty, gauging coverage |
| Model confidence | How stable are the predictions under plausible alternative assumptions? | Parameter and predictive intervals |
| Operational relevance | What does the remaining uncertainty mean for forecasting? | Threshold exceedance, warning lead time |

The five new metrics to implement first are:

1. Event peak discharge uncertainty.
2. Event peak-flow error relative to observational uncertainty.
3. Incremental flood-response uncertainty.
4. Event peak relative to highest supported gauging.
5. Observed event-volume uncertainty.

These could all be integrated directly into the new flood-response event report. The more computationally ambitious uncertainty propagation experiments could follow once the underlying observational uncertainty models have been verified.

**The immediate objective is not to make every model prediction probabilistic. It is to ensure that every performance assessment is interpreted in the context of the quality of the evidence supporting it.**
