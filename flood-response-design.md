# Flood-response calibration: design and specification

Status: agreed 2026-12-15 with the decisions below. Part A (the observed-event catalogue and the
reference R objective) is built; integration into `calibrate_pdm()`, the staged route and the
multi-objective route follows in part B; a compiled kernel, only if profiling justifies it, in
part C.

## The problem

A calibration can reach NSE above 0.9 and still miss the floods. Typical signs are flood peaks
that are too flat, little response to rain that produced an observed event, a hydrograph that is
too smooth, a poor rising limb, and moderate floods missed while the largest are fitted. The
continuous objective rewards the discharge the river is already carrying. It does not reward the
increment the storm adds, and that increment is what a flood forecast is for.

`objective = "flood_response"` scores that increment event by event, on a fixed catalogue of
observed events, and keeps the continuous objectives available beside it. Raising the weight of
high flows inside NSE is not the answer: it fits the large flows the model already carries.

## What this part builds

| File | Role |
|---|---|
| `R/flood_response_prepare.R` | The catalogue: settings, baselines, peaks, classes, weights |
| `R/flood_response_objective.R` | The losses, scales, composite, and the diagnostic table |
| `R/event_objective.R` | `.screened_events()` extracted so both objectives share it |
| `tests/testthat/test-flood-response.R` | 112 expectations on hand-built hydrographs |
| `DESCRIPTION` | The two new files added to `Collate` |

The existing `events` objective is unchanged. Its tests give the same 425 passes, 0 failures and
1 skip before and after the extraction of `.screened_events()`.

## Decisions agreed

Every constant that no published method fixes is a **Decision**: configurable, written into the
catalogue and logged. None is a recommendation from the literature.

1. **Delivery in three parts.** A: specification, catalogue and reference objective. B: wiring
   into the calibration routes, YAML, log and reports. C: a C kernel, only if the profiled R
   scoring is a material share of run time.
2. **Baseline.** The median of the flow over a window just before the event's flow window, the
   same steps in the observed and simulated series. The window is half a response time long, at
   least 2 steps and at most 24 hours, and lies after the warm-up. If it overlaps an earlier
   event, or has fewer than 2 usable observations, the baseline is the flow at the start of the
   flow window, and the row says so.
3. **Peaks.** Within an event a local maximum is a separate peak if its prominence is at least
   25 per cent of the event rise and it lies at least one response time from every higher kept
   peak. The event is split at the lowest observed flow between kept peaks, so the windows are
   disjoint and one simulated peak cannot satisfy two observed ones. The observed peak of a window
   is its highest flow. A simulated peak is the largest interior local maximum in the window
   (the last window runs on past the event, up to a response time, to the lowest flow before the
   observed flow rises again by more than 5 per cent). A window with no simulated local maximum
   is recorded as unmatched, never dropped.
4. **Scales.** Each component is divided by a fixed scale, the squared error at a stated
   tolerance: 50 per cent for response, peak, shape and volume (scale 0.25), one response time
   for timing (scale 1). A `reference` mode sets each scale from a named reference simulation,
   floored at a twentieth of the tolerance scale. Scales are never recomputed from the search
   population.
5. **Classes.** In order: operational warning thresholds if supplied; a QMED established
   independently and supplied; QMED from the calibration record by `flow_markers()` (complete
   October to September water years, 90 per cent complete; a warning below 10 years, none
   estimable below 2); the 0.50, 0.80 and 0.95 quantiles of the calibration event peaks. Only the
   first is reported as warning performance. Every other route is flood-magnitude performance.
   Boundaries use the calibration observations only and are frozen for validation. The default
   boundaries are 0.5, 1 and 2 times QMED. They are not hydrological standards and are not return
   periods.
6. **Sparse and empty classes.** An empty class is renormalised and reported by default (the
   policy may be `error` or `pool_adjacent_classes`). A group with fewer than 3 events joins the
   next lower non-empty group. A warning is raised if one event carries more than 25 per cent of
   the objective. No event is capped or discarded for being influential.
7. **Masks, invalid candidates and rating.** Masks are resolved once into the catalogue; a
   masked peak removes the event, listed with the reason. A candidate that is not finite on any
   step the catalogue reads scores 1e30; the denominators are fixed at catalogue time, so a bad
   candidate cannot score better by losing terms. The default peak loss uses the reported
   observation. `peak_band = "soft"` blends it with the distance outside the rating band:
   `0.25 e_ref^2 + 0.75 e_band^2`, so the loss is never exactly zero inside the band. Both errors
   are always reported.
8. **Stages (part B).** Stage B replaces the events stage, with the same parameters (surface
   stores, `b` and `td`) and DDS. Stage C refines all parameters under a feasibility ranking: a
   candidate that breaks either limit scores `1e6` plus its violation. The limits, relative to
   Stage A, are a rise in (1 - NSE) of at most 0.05 and an absolute volume bias of at most 5 per
   cent. This is a ranking rule, not a hard constraint.
9. **Components.** Default profile `reduced`: response 0.40, timing 0.25, shape 0.20, volume 0.15.
   Alternative `full`: response 0.30, peak 0.20, timing 0.20, shape 0.15, volume 0.15. The
   absolute peak differs from the response only by the baseline, so it is a diagnostic in the
   default profile. Response loss: `relative_squared`, with `log_ratio` optional.
10. **False responses.** Diagnostics always: simulated peaks above the first class boundary
    outside every event, and the high-flow duration there. An optional component `false`, weight
    0 by default: `mean(max(sim - marker, 0)^2) / marker^2` over steps outside every event.
    Pareto (part B): the composite against the continuous loss, with the volume loss as a
    switchable third.
11. **Branches.** Part A on `claude/epic-edison-ty15wq`; part B and C on stacked branches,
    opened only when asked. Nothing is merged until the owner says so.

## Specification

Notation: `obs`, `sim` are flows (m3/s), `dt` the step in hours, `Tr = max(response time, dt)`.
For event row `e`: `b_o`, `b_s` the baselines; `P_o`, `P_s` the peaks; `R_o = P_o - b_o`,
`R_s = P_s - b_s` the rises. `F` is the flow floor and `R_min` the rise floor; both equal
`0.02 x` the median observed event peak (units follow the flow). A row with `R_o < R_min` is
listed with weight 0 and the reason.

| Component | Per-event loss | Notes |
|---|---|---|
| response | `((R_s - R_o) / max(R_o, R_min))^2` | `log_ratio`: `ln((max(R_s,0)+eps)/(R_o+eps))^2`, `eps = 0.1 R_min` |
| peak | `w x ((P_s - P_o) / max(P_o, F))^2` | `w` is the under or over weight (default 1 and 1) |
| timing | `(clamp((t_s - t_o) / Tr, -3, 3))^2` | an unmatched peak scores the cap, 9 |
| shape | `mean(((sim - b_s) - (obs - b_o))^2) / max(R_o, R_min)^2` | over the shape window |
| volume | `((V_s - V_o) / max(V_o, F dt_s n))^2` | `V = sum(Q) dt_s`, interval means; `excess` basis optional |

An unmatched response sets `P_s = b_s`, so `R_s = 0` and the response loss is 1 (relative form).
A negative `R_s` is kept and flagged `negative_rise`. The shape window runs from the segment start
to the observed peak plus two response times, so a long recession does not dominate shape; the
volume window is the whole segment.

Aggregation: with event weights `w_e` (class weight over the class's event count, after pooling
and renormalisation, summing to 1), `J_k = sum_e w_e L_{k,e}`. This equals the class-weighted mean
of class means. The composite is `J = sum_k W_k J_k / S_k`, with `W_k` the component weights and
`S_k` the fixed scales. The `false` term is `mean(max(sim - m, 0)^2) / m^2` over the steps outside
every event zone, where `m` is the first class boundary; it is evaluated only when its weight is
above zero.

Diagnostics (not in the loss): signed peak and rise errors, the response ratio, peak timing in
hours, the error relative to the rating band, total and excess volumes, and rising-limb crossing
times at 25, 50 and 75 per cent of the rise, against the observed rise and against each
hydrograph's own, with missing crossings flagged.

## Literature status

**Read this first.** Two of the three principal papers were read in full-text form on the
publisher's page on 2026-12-15 (Thirel et al., 2024; Wagener et al., 2026). The third (Huynh et al.,
2023), and every older reference, was not available to this session. No equation in this note is
taken from a paper. Each row says how far a claim has been checked.

| Item | Status | Basis |
|---|---|---|
| Event separation by DMCA-ESR (Giani et al., 2022) | Published | Already implemented and verified in `find_events()` |
| Response time by DMCA (Giani et al., 2021) | Published | Already implemented and verified |
| QMED from water-year maxima (FEH) | Published | Already implemented in `flow_markers()` |
| Prominence, plateau and peak-matching rules | Decision | New to this work |
| Baseline window, 25% prominence, one-Tr separation | Decision | New to this work |
| Tolerance scales, class weights 0.1/0.2/0.3/0.4, profile weights | Decision | New to this work |
| Squared relative errors for peak, rise, volume and timing | Adapted | Conventional relative-error losses; no paper traced |
| Streamflow transformations (Thirel et al., 2024) | Read | See below |
| Objective choice and signature representation (Wagener et al., 2026) | Read | See below |
| Signature-based multi-criteria calibration (Huynh et al., 2023) | Not read | The brief describes it; transfer to a lumped PDM is untested |
| Multi-objective calibration (Gupta et al., 1998; Madsen, 2000) | Not read | Cited in the brief |
| Diagnostic evaluation (Gupta et al., 2008); KGE (Gupta et al., 2009) | Not read | Cited in the brief |
| Signatures (Yilmaz et al., 2008); DDS (Tolson and Shoemaker, 2007) | Not read | Cited in the brief |

**Thirel, Santos, Delaigue and Perrin (2024), HESS 28, 4837-4860.** They calibrated the GR4J model
on a catchment set with 11 transformations of the flow inside the Nash-Sutcliffe efficiency. Their
abstract reports that extreme transformations (squared, inverse squared) give models specialised
for extreme flows that perform poorly outside the targeted range and are less robust, and that the
power 0.2, Box-Cox and logarithmic transformations behave as generalists with acceptable
performance at extremes. They also conclude that no assumption about a transformation's effect
can be taken as warranted, and list peak flows, timing and flash-flood modelling as aspects not
covered. For this design it supports two cautions, not a method: do not expect heavier weighting of
high flows inside NSE to fix flood response, and test any transformation of the continuous term
rather than assume its behaviour.

**Wagener, Knoben, Schuetze and Spieler (2026), HESS 30, 4867-4888.** They calibrated 47 conceptual
models on 10 CARAVAN catchments with eight objective functions (KGE, NSE, a transformed variant of
each, and four newer metrics) and scored 15 signatures. They find that the choice of objective is
often more influential than the choice of model structure for signature representation, that
catchment characteristics remain the dominant control, that some signatures (flow variability) are
insensitive to the objective, and that no objective is best for every signature. Their signatures
for high flows are percentile, duration and frequency measures (for example the 95th percentile of
flow), not event peaks or rises. They note that timing signatures are largely insensitive to the
objectives they tested and suggest this may be partly due to their choice of objectives, none of
which targeted time offset; metrics aimed at peak timing (for example a mean absolute peak time
error) are less often used. It supports the case for a
dedicated timing term and for not choosing a structure by NSE alone. It is not evidence that
event-response objectives work, because it did not test one.

Assumptions that need independent testing: that the baseline rule is stable across catchments;
that class weights stratify usefully with few floods; that the response loss and the peak loss
carry different information; that the timing cap does not flatten the landscape the optimiser
needs; that a feasibility ranking behaves under DDS; that the objective transfers from the
distributed models of the main reference to a lumped PDM. Techniques deferred for lack of
evidence: a sensitivity-based choice of signatures (Morris or Sobol), asymmetric peak weights as
a default, Huber losses, and any fused simulate-and-score kernel.

## Known limits

- Event identification: the catalogue is only as good as `find_events()`. A merged flood with
  two physical responses is split by a fixed rule, not by hydrology.
- Identifiability: the components share information. The default profile drops the absolute peak
  for that reason; the others are not shown to be independent.
- Rating uncertainty: the baseline and the peak both carry it; only the peak has a band option.
- Classification: QMED from a short record is uncertain, and class labels are not return periods.
- Validation: nothing here has been run on a real catchment. The tests use hand-built and
  synthetic hydrographs and show that the code does what this document says, not that it
  improves a forecast.
