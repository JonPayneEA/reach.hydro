# ============================================================ #
# Tool:         feh_2025_worked_example
# Description:  The FEH 2025 statistical method, step by step, on the worked example of the UKCEH
#               report (Dover Beck at Lowdham, section 13.1): rural QMED, donor transfer, urban
#               adjustment, the pooled growth curve and the flood quantiles. Each step prints
#               the package's value beside the value printed in the report. Everything it needs
#               is typed in from the report, so it runs without downloading data
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Modified:     2026-12-06 - First version
# Tier:         1
# Inputs:       None. The report's Dover Beck descriptors, Tables 11 and 12
# Outputs:      A printed comparison, and the provenance of the final estimate
# Dependencies: reach.hydro
# ============================================================
#
# Source: UK Centre for Ecology & Hydrology (2025). FEH 2025 statistical method update, issue 1.4.
#
# Run from R with:   source(system.file("scripts", "feh_2025_worked_example.R", package = "reach.hydro"))
# or from a shell:   Rscript inst/scripts/feh_2025_worked_example.R
#
# To estimate your own catchment, replace the three blocks marked INPUT: the descriptors, the
# donor table and the pooling group. In real use the pooling group comes from pooling_group()
# applied to a gauged_stations() object; here the report's printed group is typed in because the
# report prints no descriptors or annual maxima for its stations.

suppressPackageStartupMessages(library(reach.hydro))

results <- data.frame(step = character(), package = numeric(), report = numeric(),
                      agrees = logical(), stringsAsFactors = FALSE)

# Print one comparison. 'rel' is the relative tolerance that the report's own rounding allows.
compare <- function(step, ours, printed, rel) {
  ok <- abs(ours / printed - 1) <= rel
  cat(sprintf("  %-34s package %9.4f   report %9.4f   %s\n", step, ours, printed,
              if (ok) "agrees" else "DIFFERS"))
  results[nrow(results) + 1L, ] <<- list(step, ours, printed, ok)
  invisible(ok)
}

# ---- INPUT 1: the subject catchment's 2025 descriptors (Dover Beck at Lowdham) -------------
subject <- catchment_descriptors(
  AREA = 62.6725, SAAR9120 = 703, FARL2015 = 0.9972, FPEXT = 0.063,
  BFIHOST19SCALED = 0.689, URBEXT2015 = 0.0557)
centroid <- c(easting = 460975, northing = 351551)   # metres, British National Grid

# ---- INPUT 2: the eight nearest donors by centroid distance (report Table 11) ---------------
donors <- data.frame(
  id       = c("28055", "28024", "28058", "30005", "31023", "28070", "28008", "28011"),
  easting  = c(428773, 476502, 422845, 490684, 495230, 426300, 412867, 418164),
  northing = c(349408, 316706, 349881, 325071, 325298, 382090, 354823, 376340),
  observed = c(14.400, 34.366, 10.600, 6.901, 1.778, 4.302, 86.869, 113.921),  # gauged, rural
  cd       = c(13.843, 47.473, 11.281, 5.008, 1.261, 4.633, 73.897, 123.835))  # equation, rural

# ---- INPUT 3: the pooling group (report Table 12): record length, SDM5, L-CV and L-skew ----
# L-CV is de-urbanised, as the report prints it. Ids are the NRFA station numbers.
pool <- data.frame(
  id  = c("30004", "26013", "38002", "39033", "34012", "43014", "26003", "33032", "54036",
          "33054", "7010", "36003", "36007", "53023", "39028", "38004"),
  n   = c(62, 14, 83, 62, 58, 54, 63, 56, 52, 48, 19, 64, 59, 48, 56, 65),
  sdm = c(0.674, 0.681, 0.728, 0.812, 0.841, 0.884, 0.987, 1.042, 1.051, 1.080, 1.109, 1.119,
          1.132, 1.133, 1.134, 1.192),
  t2  = c(0.227, 0.269, 0.301, 0.348, 0.259, 0.216, 0.255, 0.302, 0.325, 0.255, 0.219, 0.316,
          0.373, 0.232, 0.241, 0.322),
  t3  = c(0.029, 0.212, 0.083, 0.390, 0.037, 0.080, 0.033, 0.138, 0.298, 0.281, 0.153, 0.095,
          0.104, 0.133, -0.001, 0.149),
  stringsAsFactors = FALSE)

cat("FEH 2025 statistical method: Dover Beck at Lowdham (report section 13.1)\n\n")

# ---- 1. Rural QMED from the descriptors ----------------------------------------------------
# The report prints its constants to four decimals, so the exact equation differs from the
# printed 3.823 in the third place. The tolerance allows for that.
cat("1. QMED from catchment descriptors\n")
rural <- qmed_cds(subject, generation = "2025")
compare("QMED rural (m3/s)", rural@value, 3.823, 1e-3)
compare("95% interval, lower", rural@lower, 1.894, 2e-3)
compare("95% interval, upper", rural@upper, 7.718, 2e-3)

# ---- 2. Donor transfer from eight donors ---------------------------------------------------
# The weights reproduce Table 11. The adjusted QMED does not reproduce the report's 3.797: its
# own Table 11 gives 3.854 by the algebra it states. The cause is not known, so this step reports
# the difference and the script goes on with both values.
cat("\n2. Donor transfer\n")
adjusted <- suppressWarnings(qmed_donor_transfer(rural, donors, centroid[["easting"]],
                                                 centroid[["northing"]]))
step <- function(est, name) {
  s <- est@provenance$steps
  s[[which(vapply(s, function(x) x$step, character(1)) == name)]]$value
}
table11 <- c(0.1068, 0.0896, 0.0556, 0.0677, 0.0506, 0.0558, 0.0246, 0.0314)
cat("  weights (package, then report Table 11)\n")
print(rbind(package = round(step(adjusted, "weights"), 4), report = table11), digits = 4)
compare("QMED after donors (m3/s)", adjusted@value, 3.797, 1e-3)
cat("  The weights agree. The adjusted QMED does not: Table 11 gives 3.856 by the stated algebra,\n",
    " and the cause of the report's 3.797 is not known.\n")

# ---- 3. Urban adjustment --------------------------------------------------------------------
# Applied to every catchment. Shown on the report's 3.797 (which reproduces its 4.406) and on
# this package's own donor-adjusted value.
cat("\n3. Urban adjustment (applied to all catchments)\n")
report_donor <- flood_estimate("QMED", 3.797, "m3/s", feh_provenance("report value", "report"))
urban_report <- qmed_urban(report_donor, urbext = subject@values[["URBEXT2015"]],
                           generation = "2025", bfihost = subject@values[["BFIHOST19SCALED"]])
urban_ours <- qmed_urban(adjusted, urbext = subject@values[["URBEXT2015"]],
                         generation = "2025", bfihost = subject@values[["BFIHOST19SCALED"]])
compare("QMED urban, from 3.797 (m3/s)", urban_report@value, 4.406, 1e-3)
cat(sprintf("  QMED urban, from this package's own donor value: %.3f m3/s\n", urban_ours@value))

# ---- 4. Pooled growth curve ----------------------------------------------------------------
cat("\n4. Pooled growth curve (800 station-years, no at-site enhancement)\n")
group <- PoolingGroup(members = pool, subject = subject, gauged = FALSE, generation = "2025",
                      provenance = feh_provenance("report pooling group", "FEH 2025 report, Table 12"))
curve <- pooled_growth_curve(group)
cat(sprintf("  station-years in the group: %d\n", sum(pool$n)))
compare("pooled L-CV (before urban)", curve@t2_pooled, 0.280, 2e-3)
compare("pooled L-skew", curve@t3, 0.134, 5e-3)
compare("L-CV urban", curve@t2, 0.271, 5e-3)
compare("kappa", curve@kappa, -0.134, 5e-3)
compare("beta", curve@beta, 0.279, 1e-2)

# ---- 5. Flood quantiles ---------------------------------------------------------------------
# The curve already carries the urban adjustment of L-CV, so it multiplies the urban QMED and no
# uaf is passed. The report's quantiles follow from its urban QMED of 4.406.
cat("\n5. Flood quantiles from the report's urban QMED of 4.406 m3/s\n")
report_urban <- flood_estimate("QMED", 4.406, "m3/s", feh_provenance("report value", "report"))
printed <- c("30" = 9.645, "100" = 12.227, "200" = 13.897, "1000" = 18.413)
for (tt in as.numeric(names(printed))) {
  q <- flood_quantile(report_urban, curve, tt)
  compare(sprintf("Q%d (m3/s)", tt), q@value, printed[[as.character(tt)]], 1.5e-3)
}
cat("\n  The same quantiles from this package's own urban QMED:\n")
for (tt in as.numeric(names(printed))) {
  cat(sprintf("  Q%-5d %8.3f m3/s\n", tt, flood_quantile(urban_ours, curve, tt)@value))
}

# ---- Summary and provenance ----------------------------------------------------------------
cat(sprintf("\n%d of %d comparisons agree with the report within its own rounding.\n",
            sum(results$agrees), nrow(results)))
if (any(!results$agrees)) {
  cat("Differences:", paste(results$step[!results$agrees], collapse = "; "), "\n")
}
final <- flood_quantile(urban_ours, curve, 100)
cat("\nThe 100-year flood from this package's own donor value, with its provenance:\n")
cat(sprintf("  %.3f m3/s, %s\n", final@value, final@provenance$generation))
cat("  coefficient files used:", paste(final@provenance$sources, collapse = ", "), "\n")
for (w in final@provenance$warnings) cat("  warning:", w, "\n")
