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
| `tests/testthat/test-flood-response.R` | 124 expectations on hand-built hydrographs |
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
11. **Loss form.** `loss_form = "squared"` (the default, as the brief specifies) or `"absolute"`
    (as Huynh et al. score a signature). It applies to every component, and the tolerance scales
    follow it (the tolerance squared, or the tolerance itself). The response option is `relative`
    or `log_ratio`; the brief's `relative_squared` is accepted as an alias for `relative`. The two
    forms are compared on the synthetic catchments in part B; the default changes only if they
    differ materially.
12. **Branches.** Part A on `claude/epic-edison-ty15wq`; part B and C on stacked branches,
    opened only when asked. Nothing is merged until the owner says so.

## Specification

Notation: `obs`, `sim` are flows (m3/s), `dt` the step in hours, `Tr = max(response time, dt)`.
For event row `e`: `b_o`, `b_s` the baselines; `P_o`, `P_s` the peaks; `R_o = P_o - b_o`,
`R_s = P_s - b_s` the rises. `F` is the flow floor and `R_min` the rise floor; both equal
`0.02 x` the median observed event peak (units follow the flow). A row with `R_o < R_min` is
listed with weight 0 and the reason.

| Component | Per-event loss | Notes |
|---|---|---|
| response | `((R_s - R_o) / max(R_o, R_min))^2` | squared form shown; absolute form drops the square. `log_ratio`: `ln((max(R_s,0)+eps)/(R_o+eps))^2`, `eps = 0.1 R_min` |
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

**Read this first.** The three principal papers were read on 2026-12-15: Thirel et al. (2024) and
Wagener et al. (2026) in full text on the publisher's page, and Huynh et al. (2023) from the
accepted manuscript (arXiv 2305.19307v2) supplied by the owner. The older references were not
available to this session. Each row says how far a claim has been checked. Where this design
differs from a paper, the difference is stated below.

| Item | Status | Basis |
|---|---|---|
| Event separation by DMCA-ESR (Giani et al., 2022) | Published | Already implemented and verified in `find_events()` |
| Response time by DMCA (Giani et al., 2021) | Published | Already implemented and verified |
| QMED from water-year maxima (FEH) | Published | Already implemented in `flow_markers()` |
| Prominence, plateau and peak-matching rules | Decision | New to this work |
| Baseline window, 25% prominence, one-Tr separation | Decision | New to this work |
| Tolerance scales, class weights 0.1/0.2/0.3/0.4, profile weights | Decision | New to this work |
| Squared relative errors for peak, rise, volume and timing | Adapted | Huynh et al. use the mean absolute relative error of a signature; the brief specifies squares |
| Event rise above a baseline, response ratio, shape and volume losses | Decision | Not in Huynh et al., whose flood signatures use no baseline |
| Streamflow transformations (Thirel et al., 2024) | Read | See below |
| Objective choice and signature representation (Wagener et al., 2026) | Read | See below |
| Signature-based multi-criteria calibration (Huynh et al., 2023) | Read | See below; transfer to a lumped PDM is untested |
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

**Huynh, Garambois, Colleoni and Javelle (2023), J. Hydrol. 625, 129992.** They calibrated a
distributed hourly model (SMASH, structure S6, six parameters per cell) on 141 French Mediterranean
catchments (23 outlets and 118 upstream gauges, 2006 to 2019), calibrating on 2006 to 2013. A cost
is `J = d_d j_d + d_c j_c + d_f j_f`: a classical term `j_d = 1 - NSE` or `1 - KGE`, a continuous
signature term and a flood-event signature term. Each signature loss is the absolute relative error
of the simulated signature against the observed one (`|S_sim / S_obs - 1|`), averaged over events
for event signatures. Events come from their own segmentation: peaks above the 0.995 quantile of
flow, a start set by a rainfall-gradient and a rainfall-energy criterion, an end set by baseflow
separation within 10 days, and events within 10 days merged. Their flood-event signatures are
quickflow, baseflow, four event runoff coefficients, lag time (peak rain to peak flow) and peak
flow. Global sensitivity (first and total order Sobol indices) found the transfer, routing and water-exchange
parameters dominant for the event signatures and the interception and production parameters
negligible. In the experiments reported, only peak flow was used as a flood signature (others are
said to be reachable). Adding it to the classical term cut the mean peak-flow relative error in
calibration by roughly 15 to 18 times but in temporal validation by only about 1.4 to 1.7 times,
at the cost of NSE or KGE values about 1.4 to 1.6 times worse in calibration and 1.4 to 1.5 times
worse in temporal validation. A multi-objective version kept
NSE and KGE acceptable while improving peak flow, and a solution was chosen from the Pareto front
by simple additive weighting constrained on the classical metric.

What follows for this design, and what does not:

- It supports an event-based signature term beside a continuous one, on events fixed from the
  observations, with the simulated signature taken in the same event windows. Our catalogue does
  the same.
- It does not support the response ratio, the event rise above a baseline, the shape loss or the
  volume loss; none is in the paper. Those are decisions here.
- It uses an absolute relative error. This design uses squares, as the brief specifies. A square
  weights a large miss more, which suits a flood but makes one bad event dominate; the choice is
  open and worth testing against the absolute form.
- The large gap between calibration and validation gain is a warning of over-fitting to the
  calibration floods, which the held-out evaluation must test.
- Their lag time is the gap between peak rain and peak flow within each series. Our timing is the
  gap between the observed and simulated peak times. They answer different questions.
- Their selection rule for a Pareto solution is a candidate for part B, not adopted.
- The event segmentation differs from DMCA-ESR; this design keeps `find_events()` as the brief
  directs.

Assumptions that need independent testing: that the baseline rule is stable across catchments;
that class weights stratify usefully with few floods; that the response loss and the peak loss
carry different information; that the timing cap does not flatten the landscape the optimiser
needs; that a feasibility ranking behaves under DDS; that the objective transfers from the
distributed model of the main reference to a lumped PDM; that squared and absolute relative errors
rank parameter sets differently; that the calibration-to-validation gap seen by Huynh et al. is
smaller with the class weighting here. Techniques deferred for lack of
evidence: a sensitivity-based choice of signatures (Morris or Sobol), asymmetric peak weights as
a default, Huber losses, and any fused simulate-and-score kernel.

## Loss form: squared against absolute (tested, synthetic only)

`inst/scripts/flood_response_loss_form.R` calibrates three synthetic catchments (flashy,
moderate, slow; 5% noise) with each form and scores both fits on a second record from the same
truth, on both forms. On that common footing the forms differ by at most about 20% of a small
loss (flashy: 0.0148 squared against 0.0123 absolute on the squared loss; moderate 0.0312 against
0.0309; slow 0.0126 against 0.0124), the median timing error is the same, and the median response
ratio is within 2% of one for both. The parameters moved by more than that, because the lumped
stores trade against one another, but the flood response did not. The difference is not material,
so the default stays squared. Three catchments, one noise level and one seed is a thin test; it
rules out a large effect in this setting and no more.

## Existing objectives are unchanged

`calibrate_pdm()` was run with `rmse`, `nse`, `log_rmse`, `log_nse`, `boxcox`, `threshold` and
`events` on a fixed synthetic record at the base commit (22724d4b) and on the integration branch.
The returned objective values and parameters are bit-identical for all seven.

## Profiling and the compiled kernel (part C)

Profiled on a ten-year hourly synthetic record (87,600 steps), one model run takes about 0.06 s.
The first R scorer took 2.3 s on 2,343 events, nearly all of a trial; removing the per-event data
frames cut that to 0.32 s. On a more realistic 282 events it still took 31 ms, 39% of a trial.
That is material, so `pdm_flood_losses()` in `pdm_core.c` scores the component losses of every
event in C (R/C equivalence is tested to 1e-12 on default settings, each setting that changes the
arithmetic, masked windows and flat-topped flows). Scoring then takes 2.6 ms on 282 events (4% of
a trial) and 10.5 ms on 2,343 (15%), measured on a debug build. The R functions stay the
specification, are used for the diagnostic table, and are the fallback when
`options(reach.hydro.flood_native = FALSE)`. The kernel returns losses only; the diagnostic path
is unchanged. These timings are one machine and one synthetic record.

## Review of 16 December 2026

A targeted review of the objective, with a counterexample or measurement before each change.
Scratch probes are reproduced by `tests/testthat/test-flood-response-review.R` and
`inst/scripts/flood_response_twin.R`. Nothing here is evidence of operational improvement: the
tests use hand-built hydrographs and a synthetic twin with no structural error.

| # | Question | Finding | Class | Action |
|---|----------|---------|-------|--------|
| 1 | A perfect simulation has zero loss | It did not when the observed peak is the first step of its window (an event that starts at its peak, a flat top that starts the window) or its last. 61 of 300 random hydrographs failed; 0 now, in R and compiled | Confirmed defect | `.flood_sim_peak()` accepts an edge maximum where the observed peak lies in that end run; the same rule in C |
| 1b | Masked observations | A simulation may peak on a masked step; that step has no observed value to compare with, so a perfect simulation is not defined there. Interpolated across gaps, a perfect simulation scores zero | Design trade-off | Kept |
| 2 | Unmatched response takes the baseline as its peak | A response delayed past the window and an absent one score identically (peak loss 0.64, timing at the cap in the reference case). The brief's rule, a response with no peak in the window is no response to that peak, is kept | Design trade-off | Loss unchanged. `flood_diagnostics()` now returns `simulated_window_max`, `simulated_window_max_index`, `simulated_matched_peak` and `match_status` (`matched`, `late`, `early`, `flat`); `simulated_peak` keeps its old meaning |
| 3 | Parent baseline for later peaks | Every peak of a split event is measured from the event's baseline, so a peak on a recession carries the recession in its "rise" (reference case: observed rise 36.6 against a local rise of 26.5 above the trough) | Design trade-off; diagnostic added | Loss unchanged. New columns `local_baseline_observed`, `local_rise_observed`, `local_baseline_simulated`, `local_rise_simulated`, `local_response_ratio`. A simulation can hold the parent response ratio above 0.9 while the local one is below 0.6 |
| 4 | False loss diluted by record length | The mean over all non-event steps: the same six-step false flood scores 0.199 in 400 steps, 0.0107 in 4,000 and 0.0010 in 40,000 | Confirmed property, a design trade-off | Default `false_basis = "mean"` unchanged. `"reference"` (sum over a fixed `false_reference_hours`, default 168) and `"episode"` (each run above the marker is one false event, divided by the scored events) do not depend on the record |
| 5 | Capped timing loss | Flat beyond the cap (3 response times: 18 steps at 6 h). In a one-parameter lag search from a start beyond the cap, Nelder-Mead and a greedy DDS stall with the capped loss and recover with a Huber one; L-BFGS-B stalls with both (it cannot follow a step-valued peak position) | Design trade-off with a measured consequence | Default unchanged. `peaks$timing_loss = "huber"` (quadratic to the cap, linear beyond to `timing_cap_outer`, default 4 caps, flat after). An absent response scores the farthest step the window allows, never better than a late peak |
| 6 | Negative rises in the log response | `response = "log_ratio"` clipped the rise at zero: rises of 0 and -60 scored the same (38.65) | Confirmed defect (non-default option) | Odd extension of log1p below zero: identical for rises of zero or more, continuous in value and slope at zero, worse as the dip deepens |
| 7 | Weighting of split events | Each observed peak is an event of its class, so a flood split into five peaks takes up to five shares | Design trade-off | Default `event_unit = "peak"` unchanged. `"episode"`: each parent event counts once, in the class of its highest peak, its weight shared equally among its peaks |
| 8 | Smooth shape against exact peak objectives | See below | Experimental | `inst/scripts/flood_response_twin.R` |
| 9 | Fixed during optimisation | The catalogue, windows, mask, class boundaries, weights and scales are built before the search and the scoring closures hold no mutable state (`<<-` appears once, in a local helper of the pooling of sparse classes). A rating band is used only in the catalogue's peak band, never as a dead band on the simulation. Tested, with `scale = "reference"` as well | Verified | Test |
| 10 | R and compiled kernel | Agree to 1e-9 on 150 random cases, on every pathological shape (flat, scaled, inverted, below baseline, late, early, monotone, plateau, false flood) and for every timing option and form; losses of a scaled simulation match a separate hand calculation | Verified | Tests |

### Twin experiment (finding 8)

Six replicates, a synthetic 1.5-year hourly record from a known five-parameter PDM with 10%
multiplicative noise, random starts, L-BFGS-B first and DDS given the same count of model runs
(finite differences included; the counts differ between objectives because L-BFGS-B stops where
it likes). Validation: a second record. Medians over replicates; "rmse" is the parameter error in
shares of each parameter's range.

| objective | DDS rmse | L-BFGS-B rmse | DDS validation NSE | DDS median response ratio |
|---|---|---|---|---|
| nse | 0.092 | 0.127 | 0.986 | 0.89 |
| shape only | 0.170 | 0.101 | 0.986 | 0.91 |
| response, peak, timing | 0.130 | 0.269 | 0.980 | 0.98 |
| reduced (default) | 0.094 | 0.215 | 0.983 | 0.96 |
| full | 0.106 | 0.143 | 0.982 | 0.96 |
| reduced, Huber timing | 0.079 | 0.235 | 0.983 | 0.96 |

What it supports: with the derivative-free search, the peak-based profiles recover the parameters
about as well as NSE and keep the response ratio near one (0.96 to 0.98 against 0.89 for NSE); a
shape-only objective is the weakest of them for DDS (0.170) and its response ratio is 0.91. With
L-BFGS-B the order reverses: shape-only (0.101) and NSE (0.127) do best and the peak-based
objectives do worst (0.215 to 0.269), as the warning in `calibrate_pdm()` says. So a smooth shape
objective is the right partner for a gradient search and an exact peak objective for DDS.
What it does not support: any claim that the Huber timing loss helps (median 0.079 against 0.094
for DDS, but the worst replicate is worse, 0.241 against 0.168, and L-BFGS-B is worse); six
replicates cannot separate them. The default stays capped.

## Effect on parameter sets calibrated before this review

- Default settings (`false_basis = "mean"`, `timing_loss = "capped"`, `event_unit = "peak"`,
  `response = "relative"`): the objective value changes only for an event whose observed peak lies
  on the first or last step of its peak window, and only where the simulation also peaks there. A
  set calibrated before may have been pushed away from a correct edge response; re-score it with
  `flood_diagnostics()` and compare `match_status`. In the synthetic records tested, no default
  calibration changed beyond rounding.
- `response = "log_ratio"`: values change only for a simulated rise below zero.
- Nothing else changes. No setting is silently different.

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
