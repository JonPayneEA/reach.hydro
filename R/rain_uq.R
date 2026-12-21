# ============================================================ #
# Tool:         rain_uq
# Description:  PROTOTYPE. The uncertainty of the rain comparison's runoff ratio, with the rain
#               gauge's calibration error shared across every step and the rating's error
#               shared across every step. Shared errors do not average away, so a total over
#               many steps keeps them; reach.uq tracks that. The calls to reach.uq are passed
#               in, as the package calls neither reach.io nor reach.rate: it is a Suggests
#               dependency and nothing here runs without it. Not wired into compare_rain().
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-12-21
# Tier:         1
# Inputs:       Rain, mm; flow, m3/s; catchment area, km2; assumed relative uncertainties
# Outputs:      The runoff ratio, its standard uncertainty, and what each source contributes
# Dependencies: reach.uq (Suggests)
# ============================================================ #

# reach.uq's functions as a list, the form `.rain_runoff_uq()` takes, or NULL when the package
# is not installed.
.rain_uq_fns <- function() {
  if (!requireNamespace("reach.uq", quietly = TRUE)) return(NULL)
  ns <- asNamespace("reach.uq")
  nm <- c("uq_rainfall", "uq_budget", "uq_component", "uq_from_budget", "uq_weighted_sum",
          "uq_ratio", "uq_standard")
  stats::setNames(lapply(nm, get, envir = ns), nm)
}

# The total runoff ratio (flow volume / rain volume) over the steps where both are known, and
# its uncertainty. `rain_rel` is the gauge calibration's relative standard uncertainty and
# `rating_rel` the rating's: both ASSUMED by the caller, and each shared by every step. Pass 0
# for a source known exactly. `uq` is `.rain_uq_fns()`. Returns `ratio`, `u`, `u_rain` and
# `u_rating` (the uncertainty with only that source active), and `n` (steps used).
.rain_runoff_uq <- function(rain_mm, flow_cms, area_km2, step_hours = 0.25,
                            rain_rel = 0.05, rating_rel = 0.10, uq) {
  if (is.null(uq)) stop("reach.uq is needed for the runoff ratio's uncertainty.", call. = FALSE)
  if (length(rain_mm) != length(flow_cms)) {
    stop("rain_mm and flow_cms must be the same length.", call. = FALSE)
  }
  if (!is.finite(area_km2) || area_km2 <= 0) stop("area_km2 must be positive.", call. = FALSE)
  ok <- is.finite(rain_mm) & is.finite(flow_cms)
  if (!any(ok)) stop("No step has both rain and flow.", call. = FALSE)
  r <- rain_mm[ok]
  q <- flow_cms[ok]
  n <- length(r)
  one <- function(rr, qr) {
    rain <- uq$uq_rainfall(r, id = "rain", calibration_rel = rr, calibration_id = "rain_calibration")
    flow <- uq$uq_from_budget(
      uq$uq_budget(uq$uq_component("rating", standard_uncertainty = qr, scaling = "relative",
                                   dependence_group = "rating")),
      q, id = "flow", units = "m3/s")
    rain_vol <- uq$uq_weighted_sum(rain, rep(area_km2 * 1e3, n))   # mm over km2 -> m3
    flow_vol <- uq$uq_weighted_sum(flow, rep(step_hours * 3600, n))
    ratio <- uq$uq_ratio(flow_vol, rain_vol)
    c(est = ratio@estimate, u = uq$uq_standard(ratio))
  }
  both <- one(rain_rel, rating_rel)
  list(ratio = unname(both["est"]), u = unname(both["u"]),
       u_rain = unname(one(rain_rel, 0)["u"]), u_rating = unname(one(0, rating_rel)["u"]), n = n)
}
