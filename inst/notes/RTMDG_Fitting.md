# reach.hydro and the flode Ecosystem

## Operational Model Delivery, Scientific Development and RTMDG Integration

### Technical Gap Assessment and Strategic Development Roadmap

**Prepared by:** Jonathan Payne  
**Organisation:** Environment Agency  
**Service:** National Flood Warning Service  
**Date:** 17 December 2026  
**Version:** 0.1  
**Status:** Draft for Technical Discussion

**Guidance baseline:** LIT 56380 – Real-Time Flood Forecasting Model Development Guidance

**Future guidance development:** LIT 73158 and supporting toolkit

*Scientifically defensible. Computationally reproducible. Operationally relevant.*

---

# Document control

| Document information | Details |
|---|---|
| Document title | reach.hydro and the flode Ecosystem: Operational Model Delivery, Scientific Development and RTMDG Integration |
| Author | Jonathan Payne |
| Organisation | Environment Agency |
| Service | National Flood Warning Service |
| Version | 0.1 |
| Date | 17 December 2026 |
| Status | Draft for Technical Discussion |
| Guidance baseline | LIT 56380, issued 1 July 2024 |
| Future guidance development | LIT 73158 |
| Intended audience | Flood forecasting specialists, hydrological modellers, technical reviewers, model asset owners and RTMDG development teams |
| Scope | Scientific methodology, hydrometric assessment, model development, technical assurance, operational delivery and model lifecycle management |

## Revision history

| Version | Date | Author | Description |
|---|---|---|---|
| 0.1 | 17 December 2026 | Jonathan Payne | Initial integrated technical gap assessment and strategic development roadmap |

## Review and approval

| Role | Name | Date | Status |
|---|---|---|---|
| Author | Jonathan Payne | 17 December 2026 | Draft |
| Technical reviewer | To be confirmed | | Pending |
| Scientific reviewer | To be confirmed | | Pending |
| Operational representative | To be confirmed | | Pending |
| Approval authority | To be confirmed | | Pending |

## Document status and limitations

This document presents a preliminary technical and scientific assessment of the reach.hydro project and wider flode package ecosystem against the issued Real-Time Flood Forecasting Model Development Guidance.

It also identifies potential scientific methodologies and software capabilities that could inform future revisions of the guidance and associated toolkit.

Recommendations contained within this document do not constitute formal Environment Agency policy, approval of scientific methodologies or authorisation for operational deployment.

---

# Executive summary

The reach.hydro project and wider flode package ecosystem provide a substantial scientific and computational framework for developing, calibrating, assessing and maintaining flood forecasting models.

Recent developments, particularly the flood-response calibration objective, have strengthened alignment with the hydrological performance priorities established in the Real-Time Flood Forecasting Model Development Guidance (RTMDG).

However, the relationship between the software and the guidance should not be considered exclusively in terms of software compliance. Several scientific methods and computational capabilities developed within the ecosystem could themselves inform future revisions of the RTMDG.

Three complementary development opportunities have therefore been identified.

| Workstream | Purpose |
|---|---|
| Operational delivery | Generate consistent model-development evidence and operational handover packages that satisfy existing RTMDG requirements. |
| Scientific enhancement | Introduce improved hydrological assessment, calibration, uncertainty and verification methodologies into future guidance. |
| Digital transformation | Establish reproducible, governed and maintainable model-development workflows supported by shared scientific software and authoritative datasets. |

The principal immediate gap is not necessarily the availability of scientific analysis, but the conversion of that analysis into standardised operational deliverables, formal performance assessments and evidence suitable for independent technical assurance.

This report recommends extending reach.hydro through an additional Operational Delivery and Assurance module, which consolidates outputs from existing analytical modules rather than duplicating their functionality.

The proposed development would support:

- RTMDG performance assessment.
- Calibration and independent validation reporting.
- Stage and threshold performance assessment.
- Existing and proposed model comparison.
- Model robustness and stress testing.
- Parameter and model structure justification.
- Operational data suitability and provenance.
- IMFS configuration documentation.
- PDM for PCs model delivery.
- Technical assurance and requirements traceability.
- Data Improvement Plans.
- Forecast Information File summaries.

In parallel, the wider flode ecosystem provides opportunities to strengthen the scientific content of future RTMDG revisions through:

- Rainfall consistency and representativeness assessment.
- Catchment water-balance diagnostics.
- Observational uncertainty assessment.
- Incremental flood-response calibration.
- Flood-magnitude-stratified model assessment.
- Multi-objective optimisation.
- Parameter identifiability and equifinality.
- Model dependency assessment.
- Lead-time-dependent forecast verification.
- Probabilistic forecast assessment.

The initial priority should be to establish reach.hydro as an offline model development, calibration and assurance tool that delivers models compatible with the UKCEH PDM implementation used operationally in IMFS.

Replacement of the operational PDM simulation engine would require a separate programme of software assurance and compatibility assessment.

The longer-term opportunity is to establish the flode ecosystem as a maintained reference implementation supporting the scientific methodologies, technical requirements and operational deliverables defined within the RTMDG.

---

# Table of contents

## Part I. Operational delivery and existing RTMDG requirements

1. Overall gap assessment
2. RTMDG performance compliance reporting
3. Stage and discharge reporting
4. Threshold performance and false alarms
5. Existing versus proposed model comparison
6. Parameter compliance and model structure justification
7. Model robustness and stress testing
8. Warm-up and initial-state sensitivity
9. Sensitivity and equifinality reporting
10. Operational data suitability and provenance
11. Rating curve handover

## Part II. Operational configuration, assurance and handover

12. IMFS Configuration Guide
13. Operational handover bundle
14. Forecast Information File summary
15. Technical risks and Data Improvement Plans
16. Stage 4 performance testing
17. Automated technical assurance matrix
18. Proposed Operational Delivery and Assurance module
19. Prioritised software development roadmap
20. Operational compatibility and software assurance

## Part III. Scientific enhancement and future RTMDG integration

21. Integration of the flode and reach package ecosystem
22. Scientific and technical capabilities suitable for incorporation into the RTMDG
    - 22.1 Hydrometric data acquisition and reproducibility
    - 22.2 Rainfall representativeness and consistency
    - 22.3 Catchment water-balance assessment
    - 22.4 Rating assessment and observational uncertainty
    - 22.5 Automated model calibration
    - 22.6 Flood-response calibration
    - 22.7 Event stratification and flood magnitude
    - 22.8 Multi-objective calibration and model selection
    - 22.9 Sensitivity, identifiability and equifinality
    - 22.10 Flood frequency and extreme-event assessment
    - 22.11 Model connectivity and cascading dependencies
    - 22.12 Forecast post-processing and error prediction
    - 22.13 Probabilistic forecasting and ensemble assessment
    - 22.14 Standardised model and forecast verification
    - 22.15 Standardised scientific visualisation
23. Mapping package capabilities against RTMDG development stages
24. Proposed enhancements to future versions of the RTMDG
25. Proposed relationship between the RTMDG and supporting software
26. Scientific validation of methods proposed for RTMDG adoption

## Part IV. Conclusions

27. Conclusions and recommendations

## Appendices

- Appendix A. Proposed operational deliverables checklist
- Appendix B. Proposed scientific methodology register
- Appendix C. Reference documents
- Appendix D. Abbreviations

---

# PART I

## Operational delivery and existing RTMDG requirements

# 1. Overall gap assessment

The existing reach.hydro analytical framework provides a substantial foundation for RTMDG-compatible model development.

The following assessment identifies where existing capabilities require consolidation, extension or formal verification.

| Reporting requirement | Current capability | Additional development required | Priority |
|---|---|---|---|
| Rainfall assessment | Extensive | Operational input suitability and justification | Medium |
| Rating assessment | Extensive | Formal rating handover | High |
| Hydrological consistency | Extensive | Technical risks and improvement actions | Medium |
| Calibration methodology | Extensive | Formal RTMDG performance assessment | Critical |
| Flood-event diagnostics | Substantial | Event grading, stage plots and threshold assessment | Critical |
| Independent validation | Available | Consistent assessment criteria and independence | High |
| Existing model comparison | Partially supported | Standardised comparative assessment | High |
| Parameter sensitivity | Available | Qualitative conclusions and equifinality | High |
| Model structure selection | Available | Structure and parameter deviation register | High |
| Extreme-event robustness | Not established sufficiently | Extreme flood and drought testing | Critical |
| Model runtime | Requires confirmation | Standardised simulation benchmark | High |
| Configuration Guide | Partial | Formal IMFS configuration deliverable | Critical |
| Model handover | INP export available | Complete PDM for PCs delivery bundle | Critical |
| Operational performance summary | Partial | FIF narrative | High |
| Technical assurance | Partial | LIT 56344 requirements mapping | Critical |
| Data Improvement Plan | Supporting evidence available | Structured recommendations | High |

These are preliminary gap judgements based on the documented architecture and reviewed code, rather than certification of the latest package.

---

# 2. RTMDG performance compliance reporting

**Priority: Critical**

## 2.1 Hydrological performance priorities

The RTMDG establishes the following broad priorities for rainfall–runoff model performance:

1. Peak flow.
2. Event peak timing.
3. Timing and shape of the rising limb.
4. Hydrograph volume.
5. Receding limb.
6. Hydrograph shape.
7. Inter-event baseflow.

The recently implemented flood-response objective is closely aligned with these priorities.

However, calibration objective values must be distinguished from formal performance compliance.

## 2.2 Table A performance classification

| Classification | Peak level error | Peak or threshold timing error | Peak flow and volume error |
|---|---:|---:|---:|
| Very High | ±100 mm | ±15 minutes | ±10% |
| High | ±200 mm | ±30 minutes | ±20% |
| Moderate | ±300 mm | ±45 minutes | ±30% |
| Low | ±400 mm | ±60 minutes | ±40% |
| Very Low | Outside ±400 mm | Outside ±60 minutes | Outside ±40% |

The guidance establishes a target of 80% of calibration events achieving Moderate performance or higher.

The definitions, applicability and interpretation of these criteria should be formally encoded against the issued guidance.

## 2.3 Proposed development

Introduce a dedicated RTMDG performance assessment subsystem.

Proposed functions:

```r
rtmdg_event_scores()
rtmdg_event_grades()
rtmdg_performance_summary()
rtmdg_performance_report()
```

These are proposed interfaces rather than existing package functions.

For each assessed event, report:

- Observed and simulated peak flow.
- Observed and simulated peak level.
- Signed and absolute peak errors.
- Peak timing errors.
- Threshold crossing timing errors.
- Event-volume errors.
- Individual performance grades.
- Calibration or validation designation.
- Data-quality status.
- Reasons for exclusions.
- Proportion achieving Moderate performance or higher.

Individual performance grades should be retained. Any rule used to derive a combined event grade must be explicit and agreed.

**Optimisation weights must not be used when calculating formal compliance percentages.**

An event-weighted calibration objective and the percentage of events meeting a performance standard represent different quantities.

## 2.4 Calibration and validation summary

An example summary is presented below.

All performance results are illustrative.

| Performance indicator | Calibration | Validation | Guidance target |
|---|---:|---:|---:|
| Assessed events | 60 | 25 | Record coverage assessed |
| Peak flow: Moderate or higher | 87% | 84% | 80% |
| Peak timing: Moderate or higher | 82% | 80% | 80% |
| Volume: Moderate or higher | 92% | 88% | 80% |
| Peak level: Moderate or higher | 85% | 84% | 80% |
| FAR at bankfull | 0.24 | 0.29 | ≤0.33 |
| Continuous NSE | 0.89 | 0.86 | Supplementary |
| Median event response ratio | 0.93 | 0.90 | Proposed diagnostic |

The applicable assessment rules should be confirmed with the technical lead.

---

# 3. Stage and discharge reporting

**Priority: Critical**

PDM predicts discharge, whereas operational flood warning frequently depends on river level.

The existing rating module provides much of the functionality required to extend discharge-based model assessment into stage-based operational assessment.

## 3.1 Required reporting outputs

| Output | Required content |
|---|---|
| Flow hydrographs | Observed, existing and proposed model discharge |
| Stage hydrographs | Observed and simulated levels |
| Flow peak comparison | 1:1 line and ±10%, 20%, 30% and 40% bounds |
| Stage peak comparison | 1:1 line and ±100, 200, 300 and 400 mm bounds |
| Timing comparison | Signed timing error against observed peak flow |
| Threshold crossings | Observed and simulated crossing times |
| Rating uncertainty | Applicable limits, extrapolation and uncertainty |

Plots should cover all identified calibration and validation reporting events, ordered from largest to smallest.

An interactive HTML event browser could provide convenient access to individual events, alongside static reporting outputs.

## 3.2 Scientific considerations

A given percentage discharge error does not translate into a uniform stage error. The operational significance depends on the local gradient of the rating relationship.

Calibration may therefore remain in discharge space, with a separate assessment undertaken in stage space.

Where a suitable single-valued rating is unavailable, the reason why stage performance cannot be assessed must be documented.

---

# 4. Threshold performance and false alarms

**Priority: Critical**

The RTMDG establishes a target false alarm ratio no greater than 0.33 over the extended calibration record at applicable thresholds, including:

- Bankfull.
- Result Flood Alert threshold.
- Result Flood Warning threshold.

Where bankfull is unknown, QMED and LMED may be used as statistical proxies for bankfull flow and level respectively.

## 4.1 Threshold performance scorecard

| Statistic | Purpose |
|---|---|
| Threshold value and units | Identifies the assessed hydraulic condition |
| Threshold provenance | Distinguishes actual thresholds from proxies |
| Observed exceedance episodes | Number of observed occurrences |
| Simulated exceedance episodes | Number of simulated occurrences |
| Hits | Correctly simulated exceedances |
| Misses | Observed exceedances not reproduced |
| False alarms | Simulated exceedances not observed |
| POD | Probability of detection |
| FAR | False alarm ratio |
| CSI | Critical success index |
| Crossing timing error | Timing of matched exceedances |
| Duration error | Time spent above the threshold |

The calculation of FAR must follow the applicable RTMDG Appendix G definition rather than being assumed equivalent to the smooth false-response calibration penalty.

## 4.2 Supplementary threshold diagnostics

Additional scientific assessment could include:

- 0.5 × QMED.
- 1.0 × QMED.
- 2.0 × QMED.
- Q5 and Q1 flow-duration statistics.

These diagnostics must not be represented as actual flood-warning performance where operational warning thresholds are unavailable.

---

# 5. Existing versus proposed model comparison

**Priority: High**

For model improvement projects, the existing operational model should be assessed against the proposed replacement.

## 5.1 Comparative assessment requirements

Both models should be assessed using:

- Identical observed forcing.
- Identical assessment periods.
- Consistent rating application.
- Identical performance event catalogues.
- Identical scoring masks.
- Consistent initialisation conventions.

## 5.2 Example comparative assessment

Illustrative results.

| Metric | Existing model | Proposed model | Change |
|---|---:|---:|---:|
| NSE | 0.91 | 0.88 | −0.03 |
| Peak flow: Moderate or higher | 58% | 85% | +27 percentage points |
| Median absolute peak-rise error | 42% | 13% | −29 percentage points |
| Median timing error | 75 min | 30 min | −45 min |
| FAR | 0.40 | 0.25 | −0.15 |

This illustrates how a model with lower continuous NSE could nevertheless be more suitable for operational flood forecasting.

Additional reporting should identify:

- Events improved.
- Events deteriorated.
- Events newly meeting performance targets.
- Events no longer meeting performance targets.
- Changes in missed threshold crossings.

A replacement model should not be recommended solely on the basis of improved aggregate performance.

---

# 6. Parameter compliance and model structure justification

**Priority: High**

The RTMDG expects model parameters to be hydrologically plausible and requires justification where non-standard structures or parameters outside established indicative ranges are used.

## 6.1 Parameter compliance register

Calibrated parameter values are illustrative.

| Parameter | Existing | Calibrated | Indicative range | Status |
|---|---:|---:|---:|---|
| Rainfall factor | 1.00 | 1.12 | 1.00 | Justification required |
| cmax | 140 mm | 180 mm | 75–150 mm | Outside indicative range |
| b | 1.0 | 1.4 | 0.5–2.0 | Within range |
| be | 1.5 | 2.0 | 1.0–2.5 | Within range |
| k1 | 3 h | 4 h | 1–20 h | Within range |
| kg | 10,000 | 15,000 | 1,000–100,000 | Within range |

For each flagged parameter, retain:

- Physical interpretation.
- Justification for the calibrated value.
- Supporting catchment evidence.
- Parameter sensitivity.
- Whether an optimisation bound was reached.
- Alternative formulations investigated.
- Reviewer decision.

A parameter outside an indicative range is not necessarily incorrect. Equally, a parameter inside every recommended range is not necessarily correct.

## 6.2 Model structure selection

The structure selection report should document:

- Standard PDM structure.
- Alternative structures evaluated.
- Reasons for evaluating alternatives.
- Continuous and event performance.
- Additional parameter complexity.
- Hydrological justification.
- IMFS compatibility.
- Selected structure.
- Required Client agreement.

The standard Pareto storage, normal runoff, linear cascade surface routing and cubic groundwater routing structure should remain the starting point, unless alternatives are scientifically justified.

---

# 7. Model robustness and stress testing

**Priority: Critical**

Historical calibration performance does not establish that a model will behave plausibly outside its calibration range.

The RTMDG requires consideration of robustness up to the 0.1% AEP event and under drought or low-flow conditions beyond those observed historically.

## 7.1 Proposed robustness test suite

| Test | Purpose |
|---|---|
| Historical largest flood | Reproduction of known extreme behaviour |
| 0.1% AEP design-event forcing | Extreme-flow robustness |
| Prolonged drought | Low-flow stability |
| Extreme antecedent wetness | Saturated response |
| Extreme antecedent dryness | Dry-store response |
| Repeated storms | State persistence |
| Missing rain gauge | Input resilience |
| Complete rainfall-input loss | Failure handling |
| Restart from saved states | State consistency |
| Different initial conditions | Warm-up sensitivity |
| Extreme rating extrapolation | Stage plausibility |

The design-event methodology must be hydrologically justified. Arbitrarily multiplying historical rainfall does not establish an event's annual exceedance probability.

## 7.2 Required robustness reporting

For each test, record:

- Input forcing and provenance.
- Initial conditions.
- Maximum predicted flow and level.
- Water-balance residual.
- Storage behaviour.
- Numerical failures.
- Physical plausibility.
- Rating range exceedance.
- Operational relevance.
- Reviewer conclusion.

Successful numerical execution must be distinguished from scientifically plausible behaviour.

---

# 8. Warm-up and initial-state sensitivity

**Priority: High**

The PDM warm-up period should be assessed on a catchment-specific basis and excluded from calibration performance assessment.

## 8.1 Proposed experiments

| Experiment | Initial condition |
|---|---|
| A | Dry soil and low groundwater storage |
| B | Partially filled stores |
| C | Saturated soil |
| D | High groundwater storage |
| E | Default PDM for PCs initialisation |

Compare state and discharge convergence through time.

## 8.2 Reporting outputs

- Soil storage convergence.
- Groundwater storage convergence.
- Discharge differences between runs.
- Event peak sensitivity to initialisation.
- Water-balance differences.

The selected warm-up period should be justified by demonstrating that remaining initialisation effects are immaterial to the intended application.

---

# 9. Sensitivity and equifinality reporting

**Priority: High**

The existing uncertainty and multi-objective calibration functionality provides a foundation for the qualitative assessment of parameter sensitivity and equifinality required by the guidance.

## 9.1 Parameter sensitivity

Report which parameters materially affect:

- Peak flow.
- Incremental peak rise.
- Peak timing.
- Event volume.
- Annual water balance.
- Seasonal baseflow.
- Threshold crossings.

## 9.2 Equifinality

Report:

- Number of similarly performing parameter sets retained.
- Parameter ranges amongst acceptable sets.
- Parameter correlations.
- Differences in predicted extreme flows.
- Differences in threshold behaviour.
- Poorly identifiable parameters.

## 9.3 Example qualitative conclusion

Illustrative narrative.

> The surface-routing parameters are reasonably constrained by historical event timing. However, cmax and the groundwater recharge coefficient exhibit substantial compensatory behaviour. Alternative acceptable parameter sets produce materially different responses under dry antecedent conditions, indicating uncertainty in summer flood predictions.

Qualitative conclusions should explain the operational implications of parameter uncertainty, rather than simply presenting additional diagnostic graphics.

---

# 10. Operational data suitability and provenance

**Priority: High**

The existing rainfall, rating and hydrological checks modules undertake extensive observational assessment.

Additional reporting should establish that the data used during development are consistent with the data available during real-time operation.

## 10.1 Operational input register

| Field | Description |
|---|---|
| Input identifier | Unique input reference |
| WISKI ID | Hydrometric identifier |
| IMRD ID | Operational identifier |
| Data type | Rainfall, flow, stage, PE or abstraction |
| Source | HDE, Hyrad or other approved source |
| Units | Physical measurement units |
| Temporal resolution | Input timestep |
| Record start and end | Coverage |
| Data completeness | Missing-data information |
| Processing applied | Scaling, lagging, interpolation or corrections |
| Dataset version | Version or checksum |
| Real-time availability | Confirmed, unavailable or unverified |
| Fallback source | Operational data hierarchy |
| Ownership | Responsible data function |

## 10.2 Specific reporting checks

The assessment should address:

- Rain gauge redundancy, normally at least two gauges.
- Constant rain gauge weights.
- Justification for radar rainfall use.
- H19 product suitability.
- MOSES PE Real Land Use provenance.
- PE disaggregation.
- PE scaling and lagging.
- Calibration duration, normally at least ten years.
- Recorded agreement for shorter records, subject to the guidance minimum.
- Separate warm-up period.
- Explicit treatment of unrepresented snow processes.

Where requirements cannot be demonstrated, reporting should identify the outstanding evidence rather than assume compliance.

The proposed register should support version-controlled observational data and reproducible model development.

---

# 11. Rating curve handover

**Priority: High**

The operational rating handover should consolidate existing scientific rating assessment outputs.

## 11.1 Required information

- Current WISKI rating.
- Existing IMRD rating.
- Proposed rating.
- Rating segment coefficients C, a and b.
- Upper and lower segment limits.
- Period of applicability.
- Gauge datum and history.
- Spot flow gaugings.
- Bankfull.
- Warning thresholds.
- Highest gauged flow.
- Extrapolated range.
- Rating uncertainty.
- Hydraulic justification.
- Required operational configuration changes.

Where an existing rating is replaced, old and new ratings should be presented on the same plot.

For hybrid flow derivation, report source gauges, transition rules, scaling and operational availability.

Recommendations for changes to WISKI and NRFA datasets and metadata should also be included where applicable, together with indicative suitability for QMED and pooling.

A common rating handover format should be supported across reach.rate and reach.hydro to avoid duplicating rating-management functionality.

---

# PART II

## Operational configuration, assurance and handover

# 12. IMFS Configuration Guide

**Priority: Critical**

A separate Configuration Guide should provide the information required to configure delivered models into IMFS.

Proposed interface:

```r
build_configuration_guide()
```

## 12.1 Model identification

- Basin and sub-basin.
- Model name and identifier.
- Model version and type.
- Catchment area and polygon.
- Forecast location.
- Model owner.
- Intended application.

## 12.2 Model network

- Model schematic.
- Upstream and downstream dependencies.
- PDM inputs and outputs.
- Flood Modeller connections.
- Forecasting locations.
- Locations proposed for ARMA error prediction.

## 12.3 Rainfall configuration

- Rain gauge identifiers.
- Rainfall weights.
- Rainfall zones.
- Radar rainfall use.
- Precipitation hierarchy.
- Missing-input fallback arrangements.

## 12.4 Model parameters

- Complete PDM structure.
- Parameter values.
- Number of zones.
- Non-standard parameters.
- Initialisation arrangements.
- PE scaling and lagging.

## 12.5 Forecast locations

- WISKI and IMRD identifiers.
- National Grid Reference.
- Output type.
- Stage conversion method.
- Applicable rating.
- Error-prediction arrangements.

## 12.6 Runtime information

- Software version.
- Hardware specification.
- Forecast simulation length.
- Average execution time.
- Maximum observed execution time.
- Relevant limitations.

The current guidance recommends that individual models complete a 60-hour simulation within two to three minutes on IMFS-equivalent hardware, with catchment model networks completing within ten minutes.

Network-level information that is unavailable to reach.hydro should be explicitly identified as requiring external input.

---

# 13. Operational handover bundle

**Priority: Critical**

The current INP export functionality should be extended into a complete operational model delivery bundle.

## 13.1 Required deliverables

- PDM `.inp` file.
- PDM `.conf` file.
- Calibration and validation data readable directly by PDM for PCs.
- Appropriately labelled catchment shapefiles.
- Rain gauge weights.
- PE scaling and lag information.
- Rainfall zones for multi-zone models.
- Editable data underpinning performance plots and tables.

Proposed interface:

```r
export_operational_delivery()
```

## 13.2 Proposed delivery structure

```text
operational_delivery/
|
|-- 01_model/
|   |-- model.inp
|   |-- model.conf
|   `-- model_metadata.yml
|
|-- 02_data/
|   |-- calibration/
|   |-- validation/
|   |-- observed_original/
|   |-- processed_data/
|   `-- data_register.csv
|
|-- 03_spatial/
|   |-- catchment_shapefile/
|   `-- rainfall_weights.csv
|
|-- 04_reporting/
|   |-- calibration_validation_report.html
|   |-- configuration_guide.html
|   |-- operational_summary.md
|   `-- technical_assurance/
|
|-- 05_evidence/
|   |-- event_performance.csv
|   |-- threshold_performance.csv
|   |-- parameter_compliance.csv
|   |-- model_comparison.csv
|   |-- robustness_tests.csv
|   `-- plots/
|
|-- 06_governance/
|   |-- model_log/
|   |-- decisions.csv
|   |-- technical_risks.csv
|   `-- data_improvement_plan.csv
|
`-- delivery_manifest.yml
```

The proposed internal structure should map onto the established Modelling Workspace arrangements in RTMDG Appendix E rather than create a competing corporate storage standard.

---

# 14. Forecast Information File summary

**Priority: High**

A concise qualitative summary of model performance should be produced for forecasting duty officers and inclusion in the Forecast Information File (FIF).

## 14.1 Required content

| Topic | Information |
|---|---|
| Catchment response | Flashy, slow or groundwater-influenced |
| Model strengths | Conditions reproduced reliably |
| Model weaknesses | Conditions associated with poor forecasts |
| Peak bias | Overprediction or underprediction |
| Timing bias | Early or late predictions |
| Seasonal differences | Summer and winter behaviour |
| Rainfall dependence | Critical gauges and limitations |
| Rating limitations | Uncertain level predictions |
| Exceptional events | Conditions requiring particular caution |

## 14.2 Example operational summary

Illustrative narrative.

> The model generally reproduces winter frontal rainfall events well. Summer convective events show greater uncertainty, particularly when rainfall is localised away from the primary rain gauges.
>
> Rapid secondary peaks following earlier rainfall may be attenuated. Forecasting duty officers should exercise caution during closely spaced rainfall pulses.
>
> Predicted levels above the highest gauged rating range carry additional uncertainty. Where the primary rain gauge is unavailable, forecast confidence may be reduced substantially.

The package may generate a draft narrative from diagnostic evidence.

The modeller and Local Forecasting Service should review the narrative before operational use.

---

# 15. Technical risks and Data Improvement Plans

**Priority: High**

The existing diagnostic modules can identify potential problems concerning rainfall representativeness, rating consistency, water balance, groundwater exchanges, data gaps, model response and parameter identifiability.

These findings should be consolidated into structured technical risk and improvement registers.

The RTMDG establishes live documentation requirements, including the Technical Programme of Works, Model Log, Data Improvement Plan, Data Register and RAID Log.

## 15.1 Example Data Improvement Plan

| Finding | Evidence | Proposed action | Expected benefit |
|---|---|---|---|
| Rainfall underrepresentation | Double-mass inconsistency | Review gauge network and SAAR-adjusted weights | Improved runoff magnitude |
| High-flow rating uncertainty | Peaks exceed gauged rating range | Additional high-flow gaugings | Reduced calibration uncertainty |
| Seasonal bias | Persistent summer runoff deficit | Investigate PE and groundwater exchanges | Improved antecedent-state representation |
| Slow model response | Consistently late rising limbs | Investigate routing and temporal alignment | Improved warning lead time |
| Insufficient extreme events | Limited high-flow observations | Extend observational dataset | Stronger extreme-flow evidence |

## 15.2 Register fields

- Risk identifier.
- Evidence reference.
- Severity.
- Scientific confidence.
- Proposed mitigation.
- Expected operational benefit.
- Responsible function, where agreed.
- Review status.
- Outstanding information.

Proposed actions must not be represented as approved work orders.

This functionality would help distinguish problems requiring model improvement from those requiring investment in the observational evidence supporting the model.

---

# 16. Stage 4 performance testing

**Priority: Essential, but outside immediate model-development delivery**

The RTMDG distinguishes calibration and validation from formal IMFS performance testing.

Stage 4 encompasses:

- Configuration in IMFS.
- Standardised IMFS Performance Testing.
- ARMA parameter generation.
- Semi-operational testing over 12–18 months.
- Testing reports.
- Duty officer documentation and training.
- Acceptance into the model asset management regime.

The existing reach.hydro hindcast and ARMA reporting should be regarded as pre-operational screening rather than formal operational approval.

## 16.1 Proposed Stage 4 evidence integration

A future evidence importer could compare:

1. reach.hydro simulation performance.
2. PDM for PCs simulation performance.
3. IMFS simulation performance.
4. IMFS forecast performance.
5. Semi-operational performance.

Where discrepancies occur, investigation should address:

- Different input data.
- Initial state differences.
- Numerical implementation differences.
- Rainfall processing.
- Rating configuration.
- Model updating.
- ARMA settings.
- Forecast origin and lead time.

This would establish a useful connection between model development and operational model performance management.

---

# 17. Automated technical assurance matrix

**Priority: Critical**

Technical assurance should be supported through a requirements traceability register aligned with RTMDG and LIT 56344, the Real-time Review Template.

The existing calibration project record, project verification and Steward sign-off arrangements provide useful foundations but do not replace independent technical review.

## 17.1 Example assurance register

| Requirement | Source | Evidence | Automated assessment |
|---|---|---|---|
| Calibration duration | Appendix A | Data register | Pass |
| Warm-up sensitivity | Appendix A | Initial-state tests | Pass |
| Event performance | Table A | Performance summary | Pass |
| Rating suitability | Appendix A | Rating assessment | Review required |
| Extreme robustness | Appendix A | Stress-testing report | Not tested |
| IMFS-compatible structure | Appendix A | Compatibility register | Unverified |
| Parameter justification | Appendix C | Parameter register | Review required |
| Handover completeness | Appendix A | Delivery manifest | Pass |

Statuses are illustrative.

Each requirement should also include a reviewer decision and supporting rationale.

## 17.2 Assessment states

The assurance system should distinguish:

- Meets requirement.
- Does not meet requirement.
- Insufficient evidence.
- Not assessed.
- Not applicable.
- Deviation proposed.
- Deviation approved.

A package-generated pass must not be represented as independent technical approval.

---

# 18. Proposed Operational Delivery and Assurance module

It is recommended that the additional requirements are consolidated into an eighth reach.hydro module.

## 18.1 Module architecture

| Existing module | Contribution to operational delivery |
|---|---|
| 1. Rain | Rainfall suitability, weights and provenance |
| 2. Rating | Rating assessment and operational conversion |
| 3. Checks | Hydrological consistency and data suitability |
| 4. Calibration | Parameters, structure and calibration record |
| 5. Diagnostics | Event and continuous model performance |
| 6. Uncertainty | Sensitivity and equifinality |
| 7. Postprocessing | Experimental forecasting and updating evidence |
| 8. Operational Delivery | Compliance, assurance, configuration and handover |

The new module should consume outputs from the existing modules rather than repeat their scientific analyses.

Where capabilities are shared with other model types, generic components should ultimately reside within the appropriate flode package rather than becoming unnecessarily dependent on reach.hydro.

## 18.2 Proposed interfaces

```r
assess_rtmdg_compliance()

build_calibration_validation_report()

build_configuration_guide()

build_operational_summary()

build_data_improvement_plan()

build_assurance_register()

export_operational_delivery()

verify_delivery()
```

## 18.3 Delivery modes

### Draft delivery

Produces available information and evidence, whilst identifying missing or incomplete requirements.

### Final delivery

Requires documented completion of mandatory artefacts and approved treatment of unresolved requirements.

Final delivery remains a technical submission for review rather than approval for operational deployment.

---

# 19. Prioritised software development roadmap

## 19.1 Phase 1: Scientific performance and compatibility

| Reference | Development task | Expected outcome |
|---|---|---|
| P0.1 | RTMDG Table A assessment | Formal performance evidence |
| P0.2 | Stage and threshold reporting | Operationally relevant assessment |
| P0.3 | PDM for PCs compatibility verification | Reproducible delivered model performance |
| P0.4 | Robustness and stress testing | Evidence of model applicability |

## 19.2 Phase 2: Operational delivery and assurance

| Reference | Development task | Expected outcome |
|---|---|---|
| P1.1 | Configuration Guide | IMFS configuration information |
| P1.2 | Operational handover exporter | Consistent model delivery |
| P1.3 | Technical assurance matrix | Reviewer-ready evidence |
| P1.4 | Existing model comparison | Justification for replacement |

## 19.3 Phase 3: Scientific interpretation and operational knowledge

| Reference | Development task | Expected outcome |
|---|---|---|
| P2.1 | Parameter compliance narrative | Scientific justification |
| P2.2 | Sensitivity and equifinality summary | Calibration uncertainty assessment |
| P2.3 | Data Improvement Plan generation | Actionable observational improvements |
| P2.4 | FIF operational summary | Duty officer information |

## 19.4 Phase 4: Operational lifecycle integration

| Reference | Development task | Expected outcome |
|---|---|---|
| P3.1 | IMFS performance-testing import | Stage 4 evidence integration |
| P3.2 | Model condition reporting | Asset-management integration |

---

# 20. Operational compatibility and software assurance

The current RTMDG identifies the UKCEH implementation of PDM for operational rainfall–runoff modelling in IMFS. It permits auto-optimisation where appropriate.

This creates two distinct potential applications for reach.hydro.

| Application | Assurance implication |
|---|---|
| Offline calibration and diagnostic tool delivering UKCEH PDM files | Demonstrate that the delivered UKCEH model reproduces reported performance |
| Replacement operational PDM simulation engine | Separate software assurance, compatibility assessment and agreement to departures from the specified implementation |

The recommended initial application is offline model development, calibration, diagnosis and assurance.

## 20.1 Numerical equivalence

The numerical-equivalence programme comparing reach.hydro with PDM for PCs remains fundamental.

Verification should demonstrate:

- Parameter equivalence.
- Input-data equivalence.
- Initial-state equivalence.
- Timestep consistency.
- Discharge numerical agreement.
- State-variable agreement, where accessible.
- Water-balance consistency.
- Extreme-condition behaviour.
- Restart consistency.
- Reproducible calibration outcomes.

The delivered UKCEH PDM configuration must reproduce the performance attributed to it during model development.

A scientifically impressive calibration report is of limited operational value if the delivered model cannot reproduce its results.

---

# PART III

## Scientific enhancement and future RTMDG integration

# 21. Integration of the flode and reach package ecosystem

## 21.1 Purpose

The flode ecosystem provides a modular framework of reusable scientific software for hydrometric data processing, hydrological analysis, rainfall–runoff modelling, forecast post-processing and performance assessment.

Its development presents two complementary opportunities:

1. Supporting consistent implementation of existing RTMDG requirements.
2. Introducing additional scientific methods and technical capabilities into future revisions of the RTMDG.

The second opportunity is particularly important because several capabilities extend beyond conventional model development and reporting practices.

The intention should not be to make a particular R package mandatory within the guidance. Instead, the guidance should establish scientifically defensible methods, evidence requirements and reproducibility standards, supported by maintained reference implementations.

## 21.2 Package ecosystem

The documented flode architecture comprises the following packages and responsibilities.

| Package | Principal responsibility | Potential RTMDG contribution |
|---|---|---|
| flode | Shared package ecosystem | Standardised development environment |
| reach.io | Data ingestion and export | Data acquisition, quality assessment and provenance |
| reach.meteo | Meteorological data | Consistent meteorological forcing |
| reach.rate | Rating relationships | Rating assessment and uncertainty |
| reach.basin | Catchment spatial analysis | Rainfall weighting and spatial consistency |
| reach.network | River network topology | Model connectivity and dependency assessment |
| reach.hydro | Hydrological modelling | Calibration, diagnostics and uncertainty |
| reach.postproc | Forecast post-processing | Error prediction and forecast updating |
| reach.ensemble | Ensemble processing | Probabilistic forecasting assessment |
| reach.validate | Model and forecast verification | Consistent performance assessment |
| reach.viz | Scientific visualisation | Consistent reporting outputs |
| reach.utils | Shared computational utilities | Reproducibility and configuration management |

The October 2026 ecosystem architecture explicitly identifies reach.ensemble and reach.validate as planned packages. Other package capabilities should be verified against current implementations before being described as operationally available.

## 21.3 Architectural principles

The package ecosystem should support:

- Clear package responsibilities.
- Small, composable scientific components.
- Standardised data structures.
- Consistent units and timestamps.
- Explicit data transformations.
- Version-controlled configurations.
- Reusable scientific methodologies.
- Traceable model-development evidence.
- Shared testing and documentation standards.

The purpose is not to establish a single monolithic modelling application, but a coherent set of scientific components from which reproducible workflows can be constructed.

---

# 22. Scientific and technical capabilities suitable for incorporation into the RTMDG

## 22.1 Hydrometric data acquisition and reproducibility

**Supporting packages:** reach.io, reach.utils

### Existing and documented capabilities

- HDE data retrieval.
- Gauge discovery.
- Standardised hydrometric time-series structures.
- Data ingestion and export.
- Data availability assessment.
- Parquet-based storage and retrieval.
- Shared date and time handling.
- Configuration and logging.

### Proposed additions to the RTMDG

The guidance should establish more explicit requirements for:

- Reproducible acquisition of calibration datasets.
- Unique source identifiers.
- Dataset versioning.
- Recording extraction dates.
- Preservation of original observations.
- Documentation of data transformations.
- Automated completeness assessment.
- Consistent timestamp and unit handling.

### Recommended deliverables

- Machine-readable Data Register.
- Data availability report.
- Missing-data assessment.
- Data provenance manifest.
- Original and processed dataset inventory.

### Expected benefit

Model calibration should remain reproducible even when the underlying hydrometric datasets are subsequently revised.

A report identifying a gauge and a calibration period is insufficient if the actual observations used during calibration cannot be reconstructed.

---

## 22.2 Rainfall representativeness and consistency

**Supporting packages:** reach.io, reach.basin, reach.hydro, reach.meteo

### Scientific capabilities

- Double-mass analysis.
- Rainfall gauge comparison.
- Weighted reference rainfall series.
- Catchment rainfall aggregation.
- Thiessen polygon weighting.
- Spatial rainfall assessment.
- Rainfall–runoff consistency assessment.
- Rainfall weighting sensitivity analysis.
- Identification of potential rainfall inconsistencies.

### Proposed additions to the RTMDG

The guidance should include a more formal methodology for assessing rainfall suitability before calibration.

This should address:

1. Temporal consistency between rainfall gauges.
2. Changes in rainfall accumulation relationships.
3. Spatial representativeness.
4. Seasonal differences.
5. Extreme-event rainfall representation.
6. Sensitivity to individual gauges.
7. Consequences of gauge failure.
8. Consistency between development and operational rainfall products.

### Recommended reporting outputs

| Diagnostic | Purpose |
|---|---|
| Double-mass plots | Identify changes in relative rainfall accumulation |
| Cumulative rainfall ratios | Identify persistent differences |
| Seasonal rainfall comparison | Investigate seasonal representativeness |
| Gauge contribution assessment | Quantify dependence on individual gauges |
| Leave-one-gauge-out assessment | Investigate operational resilience |
| Alternative weighting comparison | Support rainfall weight selection |
| Event rainfall comparison | Assess representation of significant storms |

Double-mass analysis should be interpreted carefully. A departure from linearity identifies a change in relative accumulation, not necessarily which gauge is responsible or whether the cause is instrumental rather than meteorological.

### Expected benefit

Reduced risk of compensating for inadequate rainfall observations through inappropriate calibration of model parameters.

---

## 22.3 Catchment water-balance assessment

**Supporting packages:** reach.hydro, reach.io

### Scientific capabilities

- Rainfall and runoff accumulation.
- Catchment water-balance assessment.
- Flow-volume conversion.
- Rainfall–runoff double-mass analysis.
- Seasonal hydrological consistency assessment.
- Flow-duration analysis.
- Investigation of apparent hydrological gains and losses.

### Proposed additions to the RTMDG

A formal catchment water-balance assessment should precede calibration.

The assessment should consider:

$$
P-Q-ET=\Delta S+G
$$

Where:

- $P$ is precipitation.
- $Q$ is runoff.
- $ET$ is actual evapotranspiration.
- $\Delta S$ is change in catchment storage.
- $G$ represents net groundwater and other unaccounted exchanges, using an explicitly stated sign convention.

The equation should be evaluated consistently in equivalent catchment-depth units.

### Recommended reporting outputs

- Annual and seasonal water balances.
- Cumulative rainfall and runoff.
- Runoff coefficients.
- Rainfall and runoff double-mass plots.
- Apparent catchment water-balance residuals.
- Interannual consistency.
- Potential groundwater influences.
- Implications for model structure and parameter selection.

### Expected benefit

Earlier identification of catchments for which standard rainfall–runoff model assumptions may be inappropriate.

A plausible calibrated hydrograph does not establish that the underlying catchment water balance is correct.

---

## 22.4 Rating assessment and observational uncertainty

**Supporting packages:** reach.rate, reach.hydro

### Scientific capabilities

- Rating relationship evaluation.
- Stage-to-discharge conversion.
- Rating parameter assessment.
- Comparison with spot flow gaugings.
- Rating uncertainty assessment.
- Rating extrapolation diagnostics.
- Assessment of calibration flow suitability.

### Proposed additions to the RTMDG

The guidance should explicitly recognise that observed discharge is generally a derived quantity rather than a direct continuous measurement.

The assessment should distinguish:

- Stage measurement uncertainty.
- Rating parameter uncertainty.
- Rating structural uncertainty.
- Temporal changes in rating relationships.
- Extrapolation uncertainty.
- Hydraulic effects that invalidate single-valued relationships.

### Recommended reporting outputs

| Output | Purpose |
|---|---|
| Rating and gauging comparison | Assess observational support |
| Rating applicability periods | Establish temporal consistency |
| Gauging residuals | Identify systematic rating departures |
| Rating uncertainty envelope | Represent uncertainty in derived discharge |
| Extrapolation assessment | Identify unsupported high-flow estimates |
| Warning threshold assessment | Establish operational relevance |
| Calibration suitability statement | Determine whether observations are appropriate for model fitting |

### Additional methodological opportunity

Where defensible observational uncertainty estimates are available, calibration objectives could account for this uncertainty rather than assuming that all observed discharges are equally accurate.

However, uncertainty allowances must not become an unrestricted mechanism for excusing poor model performance.

---

## 22.5 Automated model calibration

**Supporting package:** reach.hydro

### Scientific and computational capabilities

- Automated PDM calibration.
- Parameter optimisation.
- Parameter-bound management.
- Alternative model structure assessment.
- Multi-objective calibration.
- Staged calibration.
- Event-based calibration.
- Calibration project records.
- Native computational implementations.

### Proposed additions to the RTMDG

The guidance currently permits auto-optimisation where appropriate. Future revisions could provide more explicit expectations for its scientific application.

Recommended requirements include:

- Documentation of optimisation algorithms.
- Justification of objective functions.
- Parameter-bound justification.
- Model evaluation budgets.
- Initial parameter selection.
- Random seed recording.
- Assessment of convergence.
- Multiple-start experiments where appropriate.
- Independent validation.
- Preservation of alternative acceptable solutions.
- Hydrological review of calibrated parameters.

### Recommended reporting outputs

- Optimisation configuration.
- Objective function definitions.
- Parameter search ranges.
- Convergence history.
- Final objective component contributions.
- Alternative parameter sets.
- Reasons for final model selection.
- Reproducibility information.

### Expected benefit

Automated calibration would become a transparent and repeatable scientific procedure rather than an unexplained parameter-generation exercise.

---

## 22.6 Flood-response calibration

**Supporting package:** reach.hydro

### Scientific capabilities

The recently developed flood-response framework extends the calibration process beyond conventional continuous time-series efficiency measures.

Capabilities include:

- Fixed observed-event catalogues.
- Peak magnitude assessment.
- Incremental flood-response assessment.
- Peak timing assessment.
- Hydrograph shape assessment.
- Event-volume assessment.
- QMED-based event stratification.
- False simulated response penalties.
- Fixed objective scaling.
- Optional rating uncertainty allowances.
- Continuous-performance constraints.

### Proposed additions to the RTMDG

The guidance should explicitly distinguish between:

- Reproduction of absolute peak discharge.
- Reproduction of the additional runoff response generated by rainfall.
- Reproduction of antecedent discharge.
- Reproduction of individual responses within multi-peaked events.

A model that reproduces absolute discharge but fails to respond adequately to new rainfall may be unsuitable for operational flood forecasting.

### Example

| Quantity | Observed | Simulated |
|---|---:|---:|
| Pre-event discharge | 20 m³/s | 70 m³/s |
| Peak discharge | 100 m³/s | 95 m³/s |
| Flood-response amplitude | 80 m³/s | 25 m³/s |

The simulated peak discharge error is only −5%.

However, the simulated incremental flood response is approximately 69% too small.

Conventional peak-discharge statistics alone may therefore conceal a substantial deficiency in model response.

### Recommended additional diagnostics

- Incremental peak-rise error.
- Response-amplitude ratio.
- Secondary peak-response error.
- Rising-limb timing.
- Event-excess volume.
- False simulated flood responses.
- Performance by antecedent condition.

### Implementation qualification

The flood-response methodology should undergo independent scientific validation, numerical verification and real-catchment benchmarking before being recommended as a standard calibration method.

Its diagnostic concepts could nevertheless be investigated for earlier inclusion in model assessment guidance.

---

## 22.7 Event stratification and flood magnitude

**Supporting package:** reach.hydro

### Scientific capabilities

- Event identification.
- QMED-based event classification.
- Event-specific performance assessment.
- Peak-response diagnostics.
- Assessment of multi-peaked events.

### Proposed additions to the RTMDG

The existing overall event-performance assessment could be supplemented by performance stratified according to:

- Flood magnitude.
- Antecedent wetness.
- Season.
- Rainfall duration.
- Catchment response time.
- Single-peaked and multi-peaked events.
- Warning threshold exceedance.

### Example flood-magnitude classification

Proposed research classification, not an existing RTMDG standard.

| Event class | Peak magnitude |
|---|---|
| Small response | Less than 0.5 × QMED |
| Moderate response | 0.5–1.0 × QMED |
| Significant flood | 1.0–2.0 × QMED |
| Extreme observed flood | Greater than 2.0 × QMED |

The number of available events within each class must be reported, and class boundaries should be justified for the intended assessment.

### Expected benefit

Identification of models that perform acceptably across the complete record but systematically deteriorate during important flood events.

QMED is a useful statistical reference, but it is not universally equivalent to a warning threshold or hydraulic bankfull condition.

---

## 22.8 Multi-objective calibration and model selection

**Supporting package:** reach.hydro

### Scientific capabilities

- Simultaneous assessment of competing objectives.
- Multi-objective optimisation.
- Alternative model performance assessment.
- Identification of trade-offs between continuous and event performance.

### Proposed additions to the RTMDG

Model selection should explicitly acknowledge that improving one aspect of model performance may deteriorate another.

Potential competing objectives include:

- Peak flow.
- Peak timing.
- Flood-response amplitude.
- Event volume.
- Baseflow.
- Annual water balance.
- False threshold exceedances.

### Recommended reporting outputs

- Objective-specific performance.
- Pareto-front assessment.
- Model selection rationale.
- Operational consequences of competing objectives.
- Performance of alternative acceptable solutions.

### Expected benefit

A more transparent and defensible basis for selecting operational models.

The guidance should not encourage selection of a mathematically optimal solution without specifying the operational meaning of optimality.

---

## 22.9 Sensitivity, identifiability and equifinality

**Supporting package:** reach.hydro

### Scientific capabilities

- Parameter sensitivity assessment.
- Alternative acceptable parameter sets.
- Multi-objective optimisation.
- Uncertainty analysis.
- Model response assessment.

### Proposed additions to the RTMDG

The existing qualitative sensitivity requirement could be strengthened through explicit assessment of parameter identifiability.

The assessment should address:

- Which parameters are constrained by available observations.
- Which parameters exhibit compensatory behaviour.
- Whether alternative parameter sets reproduce historical events equally well.
- Whether those parameter sets produce different extreme-event responses.
- Whether additional observations could improve parameter identification.

### Recommended reporting outputs

- Parameter sensitivity rankings.
- Parameter interaction plots.
- Acceptable parameter distributions.
- Predictive envelopes.
- Extreme-event sensitivity.
- Operational uncertainty statements.

### Expected benefit

Improved understanding of model limitations beyond the calibration period.

This would help distinguish a well-constrained hydrological model from one that simply possesses a sufficiently flexible parameterisation.

---

## 22.10 Flood frequency and extreme-event assessment

**Supporting package:** reach.hydro

### Documented scope

- Flood-frequency analysis.
- Flow statistics.
- Catchment calculations.
- Design hydrology methods.

These are identified within the documented reach.hydro architecture.

### Proposed additions to the RTMDG

Extreme-event robustness testing should be supported by consistent hydrological evidence.

Potential assessments include:

- Comparison with observed annual maxima.
- QMED estimation and provenance.
- Comparison with available flood-frequency estimates.
- Assessment of simulated annual maxima.
- Model response under plausible extreme forcing.
- Sensitivity to antecedent conditions.
- Assessment of extrapolated rating relationships.

### Recommended reporting outputs

- Observed and simulated annual maxima.
- Flood-frequency comparison.
- Extreme-response hydrographs.
- Storage and water-balance diagnostics.
- Physical robustness conclusions.

### Scientific qualification

Flood-frequency estimates and rainfall–runoff simulations represent different forms of hydrological evidence.

Agreement between them can provide useful corroboration, but one must not be assumed to establish the correctness of the other.

---

## 22.11 Model connectivity and cascading dependencies

**Supporting packages:** reach.network, reach.basin

### Documented scope

- River topology.
- Upstream and downstream relationships.
- Catchment spatial relationships.
- Cascade structure.
- Model connectivity.

### Proposed additions to the RTMDG

The guidance should require explicit representation of model dependencies rather than relying exclusively on descriptive model schematics.

Recommended information includes:

- Upstream model dependencies.
- Downstream dependent models.
- Shared rainfall inputs.
- Shared rating relationships.
- Shared hydrometric observations.
- Intermediate flow contributions.
- Model network boundaries.
- Version relationships between connected models.

### Recommended reporting outputs

- Machine-readable dependency register.
- Model network schematic.
- Upstream and downstream impact assessment.
- Shared data dependency register.
- Catchment change impact assessment.

### Expected benefit

Improved assessment of the consequences of changes to:

- Hydrometric gauges.
- Ratings.
- Catchment boundaries.
- Rainfall weights.
- Upstream model parameters.
- Hydraulic structures.
- Operational model configurations.

This is particularly important where a change to one asset may invalidate assumptions used by several other models.

---

## 22.12 Forecast post-processing and error prediction

**Supporting packages:** reach.postproc, reach.hydro

### Scientific capabilities and documented scope

- AR and ARMA-style forecast correction.
- Error-prediction assessment.
- Forecast updating.
- Hindcast evaluation.
- State-aware post-processing as a documented development area.

### Proposed additions to the RTMDG

The guidance could establish more explicit requirements for evaluating forecast correction independently of the underlying hydrological model.

Assessment should distinguish:

1. Raw hydrological simulation.
2. Updated simulation.
3. Uncorrected forecast.
4. Corrected forecast.
5. Forecast performance as a function of lead time.

### Recommended reporting outputs

| Diagnostic | Purpose |
|---|---|
| Residual autocorrelation | Identify persistent model errors |
| Error-prediction performance | Assess correction effectiveness |
| Lead-time performance | Identify deterioration with forecast horizon |
| Corrected and uncorrected comparison | Quantify correction benefit |
| Extreme-event performance | Detect inappropriate correction |
| Missing observation tests | Assess operational resilience |
| Correction stability assessment | Identify unstable error behaviour |

### Expected benefit

Prevention of situations in which post-processing conceals underlying deficiencies in hydrological model behaviour.

Forecast correction should improve the operational forecast, not provide immunity from scrutiny for the model generating it.

---

## 22.13 Probabilistic forecasting and ensemble assessment

**Supporting package:** reach.ensemble, planned

### Proposed capabilities

- Ensemble member weighting.
- Quantile extraction.
- Probability of threshold exceedance.
- Ensemble spread assessment.
- Probabilistic thresholding.

### Proposed additions to the RTMDG

Future revisions could establish a more comprehensive framework for assessing probabilistic flood forecasts.

Recommended methods include:

- Continuous ranked probability score (CRPS).
- Brier score.
- Reliability diagrams.
- Rank histograms.
- Spread–skill relationships.
- Probability calibration.
- Threshold-specific verification.
- Lead-time-dependent verification.

### Expected benefit

Transition from assessing only deterministic accuracy towards assessing the quality of information presented to operational decision-makers.

This would support better interpretation of forecast uncertainty and probabilistic flood-warning decisions.

---

## 22.14 Standardised model and forecast verification

**Supporting package:** reach.validate, planned

### Proposed capabilities

- Continuous performance statistics.
- Event identification and matching.
- Peak magnitude and timing assessment.
- Threshold verification.
- Calibration and validation separation.
- Forecast skill assessment.

### Proposed additions to the RTMDG

A maintained reference implementation could establish consistent calculation of the guidance performance metrics.

This should include explicit definitions for:

- Event boundaries.
- Peak matching.
- Threshold crossing.
- Exceedance episodes.
- Missing observations.
- False alarms.
- Event exclusions.
- Timing error.
- Hydrograph volume.
- Performance classifications.

### Recommended principle

The same model and observations should produce the same RTMDG performance results irrespective of the modeller undertaking the assessment.

A performance standard is only reproducible when the calculation method is sufficiently defined.

---

## 22.15 Standardised scientific visualisation

**Supporting package:** reach.viz

### Documented scope

- Hydrographs.
- Diagnostic plots.
- Mapping.
- Ensemble fan charts.
- Shared visualisation conventions.

### Proposed additions to the RTMDG

The guidance could provide maintained standard specifications for performance graphics.

These should establish consistent:

- Units.
- Axis definitions.
- Performance bands.
- Threshold representations.
- Calibration and validation distinctions.
- Missing-data representations.
- Uncertainty representations.
- Observed and simulated series conventions.

### Expected benefit

Improved comparability between model development projects and reduced time spent manually generating and formatting routine reporting outputs.

---

# 23. Mapping package capabilities against RTMDG development stages

The package ecosystem could support model development throughout the asset lifecycle rather than solely during calibration.

## 23.1 Development activity mapping

| Development activity | Supporting packages | Potential evidence |
|---|---|---|
| Initial catchment assessment | reach.basin, reach.network, reach.hydro | Catchment characteristics and dependencies |
| Data acquisition | reach.io, reach.meteo | Data Register and availability |
| Hydrometric assessment | reach.io, reach.rate | Data quality and rating suitability |
| Rainfall assessment | reach.io, reach.basin, reach.hydro | Rainfall representativeness |
| Model structure selection | reach.hydro | Structural justification |
| Calibration | reach.hydro | Reproducible optimisation record |
| Independent validation | reach.hydro, planned reach.validate | Standardised performance evidence |
| Uncertainty assessment | reach.hydro | Sensitivity and equifinality |
| Extreme-event testing | reach.hydro | Robustness evidence |
| Model configuration | reach.hydro, reach.utils | Configuration records |
| Forecast performance testing | reach.postproc, planned reach.validate | Lead-time and threshold performance |
| Ensemble forecast assessment | Planned reach.ensemble | Probabilistic verification |
| Technical reporting | reach.viz, flode | Consistent reporting |
| Model maintenance | flode, reach.io, reach.network | Reproducibility and change impact |

This mapping represents the proposed combined capability of the ecosystem, not confirmation that every listed workflow is currently implemented.

## 23.2 Lifecycle contribution

| Lifecycle stage | Principal opportunity |
|---|---|
| Project initiation | Improved catchment understanding and identification of existing asset dependencies |
| Data assessment | Automated identification of observational limitations |
| Model development | Transparent and reproducible hydrological analysis |
| Calibration and validation | Consistent scientific assessment |
| Technical assurance | Automatically generated evidence and traceability |
| Operational configuration | Standardised handover information |
| Performance testing | Consistent assessment of simulation and forecast behaviour |
| Operational maintenance | Detection of deterioration and invalidated assumptions |
| Model replacement | Reproducible comparison of existing and candidate models |

The proposed approach would make evidence generated during initial model development reusable during subsequent model maintenance and improvement.

---

# 24. Proposed enhancements to future versions of the RTMDG

## 24.1 Priority assessment

| Reference | Proposed guidance enhancement | Priority |
|---|---|---|
| G01 | Reproducible data acquisition and dataset versioning | Critical |
| G02 | Formal rainfall consistency and representativeness assessment | High |
| G03 | Pre-calibration catchment water-balance assessment | High |
| G04 | Explicit treatment of rating uncertainty | High |
| G05 | Standardised event identification and matching | Critical |
| G06 | Incremental flood-response performance assessment | High |
| G07 | Flood-magnitude-stratified assessment | High |
| G08 | Automated calibration reproducibility requirements | High |
| G09 | Multi-objective model selection guidance | High |
| G10 | Parameter identifiability assessment | High |
| G11 | Quantitative equifinality assessment | Medium |
| G12 | Standardised extreme-event robustness experiments | Critical |
| G13 | Machine-readable model dependency registers | High |
| G14 | Lead-time-dependent forecast verification | High |
| G15 | Independent evaluation of forecast correction | High |
| G16 | Probabilistic forecast verification | Strategic |
| G17 | Reference implementations of performance calculations | Critical |
| G18 | Standardised machine-readable technical deliverables | Critical |
| G19 | Automated requirements traceability | Critical |
| G20 | Reproducible model-development environments | High |

## 24.2 Proposed disposition

The enhancements should be separated into three categories.

### Category A: Existing requirements supported by additional tools

- Data Register generation.
- Rainfall analysis.
- Rating assessment.
- Performance reporting.
- Model comparison.
- Configuration Guide production.
- Technical assurance evidence.

These primarily improve implementation efficiency and consistency.

### Category B: Additional scientific requirements

- Formal water-balance diagnostics.
- Incremental flood-response assessment.
- Event-magnitude stratification.
- Parameter identifiability.
- Model dependency assessment.
- Explicit observational uncertainty.

These require methodological review and agreement before becoming formal requirements.

### Category C: Strategic future developments

- Probabilistic forecast verification.
- Ensemble uncertainty assessment.
- Automated model condition monitoring.
- Lifecycle change-impact assessment.
- Continuous operational performance verification.

These could form part of a longer-term RTMDG development programme.

## 24.3 Immediate candidate methodologies

The strongest candidates for further scientific investigation and potential RTMDG integration are:

| Methodology | Principal scientific contribution |
|---|---|
| Incremental flood-response assessment | Distinguishes hydrological response from absolute peak reproduction |
| Catchment water-balance assessment | Identifies inconsistencies before calibration |
| Rainfall representativeness assessment | Identifies potential deficiencies in model forcing |
| Rating uncertainty assessment | Recognises limitations in derived flow observations |
| Event-stratified performance | Reveals systematic deterioration during important floods |
| Parameter identifiability | Establishes whether model parameters are adequately constrained |
| Equifinality assessment | Identifies alternative explanations and predictive uncertainty |

These methodologies address scientific limitations rather than simply improving reporting efficiency.

---

# 25. Proposed relationship between the RTMDG and supporting software

## 25.1 Separation of responsibilities

The RTMDG should define what constitutes acceptable scientific and technical practice.

The supporting software should provide tested and maintained implementations of that practice.

| Component | Responsibility |
|---|---|
| RTMDG | Scientific requirements and performance expectations |
| RTMDG technical appendices | Defined assessment methodologies |
| RTMDG toolkit | Reference implementations and worked examples |
| flode ecosystem | Reusable scientific software and workflow components |
| Model developer | Scientific judgement and implementation |
| Technical reviewer | Independent assurance |
| Operational model owner | Accountability for the operational model asset |

This separation avoids making the validity of the guidance dependent on a particular software implementation.

It also distinguishes responsibility for the technical management framework from ownership and accountability for operational model assets.

## 25.2 Proposed three-layer guidance architecture

### Layer 1: Formal guidance

- Requirements.
- Performance expectations.
- Responsibilities.
- Acceptance criteria.
- Allowable deviations.

### Layer 2: Technical methodologies

- Mathematical definitions.
- Scientific rationale.
- Assessment procedures.
- Standardised reporting specifications.
- Reference test cases.

### Layer 3: Reference implementations

- Maintained R packages.
- Worked examples.
- Reproducible workflows.
- Automated tests.
- Example reporting templates.
- Version-controlled configurations.

This arrangement would be particularly relevant to the development of the LIT 73158 RTMDG toolkit.

## 25.3 Software independence

The guidance should allow alternative software implementations provided they demonstrate equivalent calculation methods, evidence quality and reproducibility.

The flode ecosystem could act as a supported reference implementation without becoming the only permissible development environment.

## 25.4 Data governance

The toolkit should consume centrally managed, quality-controlled and versioned model-development data wherever practicable.

It should not require every model project to establish an independent copy of the same reference datasets without a clear provenance relationship to the authoritative source.

The separation should be:

| Asset | Governance requirement |
|---|---|
| Source observations | Authoritative ownership and versioning |
| Processed model inputs | Reproducible transformations |
| Model configurations | Version-controlled model records |
| Scientific software | Tested and versioned releases |
| Performance evidence | Traceability to exact model and data versions |
| Operational decisions | Recorded approval and accountability |

The wider flode governance documentation already identifies reusable software, clear package responsibilities and shared standards as important architectural principles.

## 25.5 Maintenance and accountability

A reference implementation must have an identified maintenance arrangement.

This should address:

- Scientific ownership of methodologies.
- Software ownership and maintenance.
- Release management.
- Dependency management.
- Regression testing.
- Reproducibility of historical assessments.
- Management of changes to RTMDG requirements.
- Communication of known defects.
- Compatibility between software versions.
- Responsibility for technical acceptance.

The adoption of software into an RTMDG toolkit should not transfer accountability for an operational model away from its designated model owner.

---

# 26. Scientific validation of methods proposed for RTMDG adoption

Before newly developed methods become formal or recommended RTMDG practice, they should undergo a structured scientific assurance process.

## 26.1 Proposed validation framework

| Stage | Purpose |
|---|---|
| Mathematical specification | Establish precisely what the method calculates |
| Independent implementation | Check the mathematical implementation |
| Synthetic test cases | Test known and pathological behaviour |
| Historical catchment testing | Establish performance with real observations |
| Comparative benchmarking | Compare against established methods |
| Sensitivity assessment | Investigate assumptions and methodological parameters |
| Independent validation | Establish generalisability |
| Operational relevance assessment | Determine benefit to forecasting |
| Independent technical review | Challenge assumptions and conclusions |
| Controlled release | Make an assured implementation available |

## 26.2 Specific validation priorities

| Method | Required evidence |
|---|---|
| Flood-response objective | Improved independent event response without unacceptable deterioration elsewhere |
| Rating uncertainty-aware calibration | Scientifically justified uncertainty treatment |
| Automated model structure selection | Robust selection across different catchment types |
| Multi-objective calibration | Meaningful operational trade-offs |
| Rainfall weight optimisation | Independent rainfall and runoff consistency |
| Extreme-event stress testing | Plausible hydrological behaviour outside historical conditions |
| ARMA post-processing | Improvement across lead times and event magnitudes |
| Native PDM implementation | Numerical equivalence against UKCEH PDM |
| Automated RTMDG assessment | Agreement with independently calculated assessment results |

## 26.3 Recommended maturity classifications

Capabilities should be assigned an explicit scientific and software maturity status.

| Level | Classification | Permitted application |
|---|---|---|
| M0 | Concept | Research proposal |
| M1 | Experimental implementation | Exploratory analysis |
| M2 | Mathematically and computationally verified | Controlled technical testing |
| M3 | Independently validated | Candidate recommended methodology |
| M4 | Operationally assured | Approved application within agreed scope |
| M5 | Maintained reference implementation | Supported routine application |

These are proposed classifications, not existing Environment Agency standards.

The existence of functioning software should not automatically establish scientific maturity or operational suitability.

---

# PART IV

## Conclusions

# 27. Conclusions and recommendations

The development of reach.hydro and the wider flode ecosystem presents an opportunity to modernise both the implementation and scientific content of real-time flood forecasting model development guidance.

The opportunity operates in two directions.

## 27.1 Bringing the packages into alignment with the RTMDG

The package ecosystem should support:

- Existing model-development requirements.
- Standardised performance reporting.
- Reproducible calibration and validation.
- Operational model handover.
- Independent technical assurance.
- Model lifecycle management.

The recommended development is a consolidated Operational Delivery and Assurance module supporting a workflow conceptually equivalent to:

```r
run_site("site.yml")

assess_rtmdg_compliance()

export_operational_delivery()
```

The resulting deliverables should include:

- A calibrated PDM.
- Independent validation evidence.
- RTMDG performance reporting.
- An IMFS Configuration Guide.
- A complete operational handover bundle.
- A technical assurance register.
- A Data Improvement Plan.
- A concise operational performance summary.

## 27.2 Bringing new scientific capabilities into the RTMDG

Future revisions of the guidance should consider:

- Improved rainfall representativeness assessment.
- More comprehensive catchment water-balance diagnostics.
- Explicit observational uncertainty.
- Incremental flood-response assessment.
- Event-stratified model evaluation.
- Automated calibration reproducibility.
- Multi-objective model selection.
- Parameter identifiability.
- Quantitative uncertainty assessment.
- Machine-readable model dependencies.
- Forecast lead-time verification.
- Probabilistic forecast assessment.

These capabilities should be introduced according to their scientific maturity and demonstrated operational relevance.

## 27.3 Strategic recommendation

Rather than treating the RTMDG as a static document accompanied by a collection of spreadsheets and individually maintained scripts, consideration should be given to establishing a maintained scientific framework comprising:

1. Formal model-development guidance.
2. Defined scientific methodologies.
3. Assured reference software implementations.
4. Centrally governed model-development datasets.
5. Standardised digital deliverables.
6. Automated reporting and evidence generation.
7. Independent technical assurance.
8. Operational model lifecycle management.

The flode and reach ecosystem could provide a substantial part of the computational foundation for this framework.

## 27.4 Human responsibilities

The remaining human responsibilities would principally concern:

- Scientific judgement.
- Hydrological interpretation.
- Justification of development decisions.
- Assessment of limitations.
- Investigation of unexpected model behaviour.
- Independent technical assurance.
- Formal operational acceptance.
- Ongoing model ownership and accountability.

Automation should reduce repetitive and inconsistent technical work without removing the responsibility to exercise professional judgement.

## 27.5 Recommended governing principles

1. Evidence should be generated automatically wherever practicable.
2. Scientific judgement should remain explicit and accountable.
3. Model delivery must be reproducible.
4. Operational performance should take precedence over attractive aggregate calibration statistics.
5. Missing evidence must never be interpreted as compliance.
6. Automated assurance must not replace independent technical approval.
7. Model inputs, parameters, software versions and reporting evidence must be traceable.
8. Existing corporate model management and storage arrangements should be supported rather than duplicated.
9. Scientific methodologies should remain independent of particular software implementations.
10. New methodologies should be adopted only after appropriate verification and validation.
11. Shared reference datasets should have authoritative ownership and version control.
12. Model ownership and operational accountability should remain explicit throughout the asset lifecycle.

## 27.6 Final recommendation

The longer-term opportunity for reach.hydro extends considerably beyond automated PDM calibration.

By integrating scientific model development, observational assessment, performance reporting, reproducibility and operational handover, the wider flode ecosystem could automate much of the evidence production required to develop, assure, deliver and subsequently maintain operational flood forecasting models.

The intended outcome would be a model development process that is:

- Scientifically defensible.
- Computationally reproducible.
- Operationally relevant.
- Independently assessable.
- Maintainable.
- Consistent across model development projects.

**The objective should be to produce a complete, scientifically defensible and operationally usable model asset, rather than merely a calibrated parameter set.**

**The RTMDG should define good scientific practice. The toolkit should make good scientific practice easier to undertake, easier to verify and considerably harder to circumvent.**

---

# Appendix A. Proposed operational deliverables checklist

| Reference | Deliverable | Proposed status |
|---|---|---|
| D01 | PDM INP file | Mandatory |
| D02 | PDM CONF file | Mandatory |
| D03 | Calibration data | Mandatory |
| D04 | Validation data | Mandatory |
| D05 | Catchment spatial data | Mandatory |
| D06 | Rainfall weights | Mandatory |
| D07 | PE configuration | Mandatory |
| D08 | Data Register | Mandatory |
| D09 | RTMDG event assessment | Mandatory |
| D10 | Flow hydrographs | Mandatory |
| D11 | Stage hydrographs | Where applicable |
| D12 | Threshold performance | Where applicable |
| D13 | Existing model comparison | For model improvement projects |
| D14 | Parameter justification | Mandatory |
| D15 | Structure justification | Mandatory |
| D16 | Sensitivity assessment | Mandatory |
| D17 | Equifinality assessment | Mandatory |
| D18 | Warm-up assessment | Mandatory |
| D19 | Robustness testing | Mandatory |
| D20 | Runtime assessment | Mandatory |
| D21 | Configuration Guide | Mandatory |
| D22 | FIF summary | Mandatory |
| D23 | Model Log | Mandatory |
| D24 | Data Improvement Plan | Mandatory |
| D25 | Technical assurance register | Mandatory |
| D26 | Delivery manifest | Proposed additional control |
| D27 | Numerical-equivalence report | Proposed software assurance control |
| D28 | Stage 4 evidence | Subsequent operational stage |
| D29 | Model dependency register | Proposed additional control |
| D30 | Dataset provenance manifest | Proposed additional control |
| D31 | Software environment record | Proposed additional control |
| D32 | Methodology maturity register | Proposed scientific assurance control |

The proposed classifications must be checked against project-specific applicability and the formally agreed guidance requirements.

---

# Appendix B. Proposed scientific methodology register

| Reference | Scientific methodology | Supporting package | Proposed application |
|---|---|---|---|
| S01 | Hydrometric data consistency | reach.io | Pre-calibration assessment |
| S02 | Double-mass rainfall analysis | reach.io, reach.hydro | Rainfall suitability |
| S03 | Rainfall weighting assessment | reach.basin, reach.hydro | Model forcing |
| S04 | Catchment water-balance analysis | reach.hydro | Hydrological consistency |
| S05 | Rating uncertainty assessment | reach.rate | Observational suitability |
| S06 | Automated PDM calibration | reach.hydro | Parameter estimation |
| S07 | Flood-response calibration | reach.hydro | Operationally focused calibration |
| S08 | Incremental response diagnostics | reach.hydro | Event assessment |
| S09 | QMED event stratification | reach.hydro | Flood magnitude assessment |
| S10 | Multi-objective calibration | reach.hydro | Model selection |
| S11 | Staged calibration | reach.hydro | Parameter optimisation |
| S12 | Parameter sensitivity | reach.hydro | Scientific assurance |
| S13 | Parameter identifiability | reach.hydro | Scientific assurance |
| S14 | Equifinality assessment | reach.hydro | Predictive uncertainty |
| S15 | Flood-frequency comparison | reach.hydro | Extreme-event assessment |
| S16 | Extreme-condition stress testing | reach.hydro | Robustness assurance |
| S17 | Model dependency assessment | reach.network | Lifecycle management |
| S18 | ARMA error prediction | reach.postproc, reach.hydro | Forecast updating |
| S19 | Hindcast verification | reach.hydro, reach.postproc | Forecast assessment |
| S20 | Probabilistic forecast verification | reach.ensemble, planned | Ensemble assessment |
| S21 | Standardised performance verification | reach.validate, planned | RTMDG compliance |
| S22 | Automated scientific visualisation | reach.viz | Technical reporting |
| S23 | Reproducible data acquisition | reach.io | Data governance |
| S24 | Reproducible computational environments | flode, reach.utils | Software assurance |
| S25 | Automated operational delivery | reach.hydro, proposed extension | Model handover |

The register identifies candidate capabilities and methodologies. It does not establish that each is fully implemented, scientifically validated or approved for operational application.

---

# Appendix C. Reference documents

1. Environment Agency. LIT 56380 – Real-Time Flood Forecasting Model Development Guidance. Issued 1 July 2024.
2. Environment Agency. LIT 56344 – Real-time Review Template.
3. Environment Agency. LIT 73158 – Real-Time Flood Forecasting Model Development Guidance. Development documentation and supporting toolkit proposals.
4. reach.hydro Methods Documentation. December 2026.
5. reach.hydro source code and flood-response calibration implementation. December 2026.
6. flode: A Package Ecosystem Made of Reaches. October 2026.
7. Data and Digital Asset Governance. Supporting documentation.
8. reach.rate: Rating Curves in R. November 2026.

---

# Appendix D. Abbreviations

| Abbreviation | Definition |
|---|---|
| AEP | Annual Exceedance Probability |
| AR | Autoregressive |
| ARMA | Autoregressive Moving Average |
| CRPS | Continuous Ranked Probability Score |
| CSI | Critical Success Index |
| FAR | False Alarm Ratio |
| FEH | Flood Estimation Handbook |
| FIF | Forecast Information File |
| HDE | Hydrology Data Explorer |
| IMFS | Integrated Monitoring and Forecasting System |
| IMRD | Integrated Monitoring Reference Database |
| KGE | Kling–Gupta Efficiency |
| LMED | Median annual maximum water level |
| NFWS | National Flood Warning Service |
| NRFA | National River Flow Archive |
| NSE | Nash–Sutcliffe Efficiency |
| NWP | Numerical Weather Prediction |
| PDM | Probability Distributed Model |
| PE | Potential Evaporation |
| POD | Probability of Detection |
| QMED | Median annual maximum discharge |
| RAID | Risks, Assumptions, Issues and Dependencies |
| ReFH2 | Revitalised Flood Hydrograph Method, version 2 |
| RMSE | Root Mean Square Error |
| RTMDG | Real-Time Flood Forecasting Model Development Guidance |
| SAAR | Standard Average Annual Rainfall |
| UKCEH | UK Centre for Ecology & Hydrology |
| WISKI | Water Information System by KISTERS |

---

**END OF REPORT**

**Version 0.1 | 17 December 2026 | Draft for Technical Discussion**
