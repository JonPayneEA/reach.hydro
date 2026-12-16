## Status at the pdmS7 import

The PDM work planned below has been delivered by the pdmS7 implementation, which replaced the
original reach.hydro PDM. Its own [roadmap](dev/roadmap.md) now leads the forecasting work. This table
records what became of each planned item.

| Item | Status |
|------|--------|
| 1.1 Compiled PDM loop | Delivered. A cpp11 and C core, in `src/`. |
| 1.2 Multi-objective calibration | Delivered: `calibrate_pdm_multi()`, `pareto_front()`. |
| 1.3 Dual-zone and multi-zone PDM | Delivered in part: `two_zone_config()`. Multi-zone snow and catchment models are on the roadmap. |
| 1.4 Monte Carlo uncertainty propagation | Open. On the roadmap under Uncertainty. |
| 1.5 State updating | Delivered: `update_forecast()`, restartable states. |
| 2 Operational data ingestion | Open, unchanged. |
| 3 Flow statistics and baseflow | Delivered before the import and kept. |
| 4 `reach.validate` integration | Open, unchanged. |
| 5.1 Compiled-code package structure | Delivered by the import. |
| 5.2 S7 class migration | Delivered by the import. |
| 5.3 HydroData round-trip for PDM output | Open. The follow-up to the import wires the adapters to the new entry points. |
| 5.4 Thiessen polygon weights | Open, unchanged. |
| 5.5 PDM run storage | To review against pdmS7's project log and calibration log before building anything. |
| 6, 7 Design hydrology and documentation | Open, unchanged. Secondary to the PDM. |

The sections below are the plan as written before the import. Items marked delivered above are
kept for the record.

