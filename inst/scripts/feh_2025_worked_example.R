# ============================================================ #
# Tool:         feh_2025_worked_example
# Description:  The FEH 2025 statistical method on the worked example of the UKCEH report (Dover
#               Beck at Lowdham, section 13.1). The package finds the donors and the pooling
#               group itself from the NRFA Peak Flow Dataset, reports each station's discordancy,
#               and prints every step beside the value printed in the report
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Modified:     2026-12-07 - Donors and pooling group are found from station data, not typed in
# Tier:         1
# Inputs:       The NRFA Peak Flow Dataset zip, its https address or a folder (see below). The subject's
#               descriptors and centroid, from the report
# Outputs:      A printed comparison, the group's discordancy, and the provenance of the estimate
# Dependencies: reach.hydro, and the NRFA Peak Flow Dataset (not bundled: it is not ours to ship)
# ============================================================
#
# Source: UK Centre for Ecology & Hydrology (2025). FEH 2025 statistical method update, issue 1.4.
#
# The Peak Flow Dataset is read straight from the NRFA's zip, or from an https address of it. It
# is unpacked into R's temporary folder, checked against its manifest and deleted when the read
# ends, so there is nothing to extract, store or manage. Run, from R:
#   source(system.file("scripts", "feh_2025_worked_example.R", package = "reach.hydro"))
# after setting the location once per session:
#   Sys.setenv(REACH_NRFA_DATA = "path/to/NRFAPeakFlow.zip")     # or the https address of the zip
# or from a shell:
#   Rscript inst/scripts/feh_2025_worked_example.R path/to/NRFAPeakFlow.zip
#
# Only the subject catchment is entered by hand, as it would be for any site of your own. Replace
# the block marked INPUT with its descriptors and centroid. The report's printed donor table and
# pooling group appear below only as values to compare with, never as inputs.
#
# The NRFA dataset moves on between releases, so a newer release can select slightly different
# stations from the report's. The comparisons say where that happens.

suppressPackageStartupMessages(library(reach.hydro))

# ---- Where the data is -----------------------------------------------------------------------
# The first command-line argument wins, so `Rscript script.R my.zip` works. Otherwise the
# REACH_NRFA_DATA environment variable is used. Either can be a zip, an https address or a folder.
args <- commandArgs(trailingOnly = TRUE)
nrfa_dir <- if (length(args)) args[[1]] else Sys.getenv("REACH_NRFA_DATA")
if (!nzchar(nrfa_dir)) {
  stop("Give the NRFA Peak Flow Dataset zip, its https address, or an unpacked folder, as the first ",
       "argument or in the REACH_NRFA_DATA environment variable. The script finds the donors and ",
       "the pooling group from it. It is not bundled with the package.", call. = FALSE)
}

# ---- Helpers that print each step beside the report's value ------------------------------------
# One row per comparison, filled by compare() and summarised at the end.
results <- data.frame(step = character(), package = numeric(), report = numeric(),
                      agrees = logical(), stringsAsFactors = FALSE)

# Print one comparison. 'rel' is the relative tolerance that the report's own rounding allows:
# the report prints three or four significant figures, so an exact match would be too strict.
compare <- function(step, ours, printed, rel) {
  ok <- abs(ours / printed - 1) <= rel              # relative difference, not absolute
  cat(sprintf("  %-34s package %9.4f   report %9.4f   %s\n", step, ours, printed,
              if (ok) "agrees" else "DIFFERS"))
  results[nrow(results) + 1L, ] <<- list(step, ours, printed, ok)   # <<- writes to the table above
  invisible(ok)
}

# Every estimate keeps a provenance record of the steps taken. This pulls one step's value out of
# it, for instance the donor ids or the weights.
step_value <- function(est, name) {
  s <- est@provenance$steps
  s[[which(vapply(s, function(x) x$step, character(1)) == name)]]$value
}

# ---- INPUT: the subject catchment's 2025 descriptors and centroid (Dover Beck at Lowdham) --
# The only values typed in. The names are the 2025 vintages: SAAR9120 (not SAAR), FARL2015,
# BFIHOST19SCALED and URBEXT2015. The package never converts an older vintage into these.
subject <- catchment_descriptors(
  AREA = 62.6725, SAAR9120 = 703, FARL2015 = 0.9972, FPEXT = 0.063,
  BFIHOST19SCALED = 0.689, URBEXT2015 = 0.0557)
centroid <- c(easting = 460975, northing = 351551)   # metres, British National Grid

cat("FEH 2025 statistical method: Dover Beck at Lowdham (report section 13.1)\n\n")

# Reading checks every file against the dataset's manifest, so a corrupt download stops here.
# suitable_for = "all" keeps every station: donors need the QMED flag, pooling needs its own, and
# each search applies its own flag later.
cat("Reading the Peak Flow Dataset from", nrfa_dir, "\n")
stations <- read_nrfa_peak_flows(nrfa_dir, suitable_for = "all")
cat(sprintf("  %d stations\n\n", nrow(stations@stations)))

# ---- 1. Rural QMED from the descriptors ----------------------------------------------------
# The report prints its constants to four decimals, so the exact equation differs from the
# printed 3.823 in the third place. The tolerance allows for that.
cat("1. QMED from catchment descriptors\n")
rural <- qmed_cds(subject, generation = "2025")   # the 2025 equation, not the 2008 one
# The interval is the 95 per cent one, which is multiplicative: QMED divided and multiplied by a
# factor, so it is asymmetric on the flow scale.
compare("QMED rural (m3/s)", rural@value, 3.823, 1e-3)
compare("95% interval, lower", rural@lower, 1.894, 2e-3)
compare("95% interval, upper", rural@upper, 7.718, 2e-3)

# ---- 2. Donor transfer: the package finds the eight nearest donors -------------------------
# It takes the nearest stations by centroid distance that are suitable for QMED and rural
# (URBEXT2015 within the equation's limit), de-urbanises each donor's gauged QMED by its own
# urban adjustment factor, and weights them (report Table 11). Passing the station set, not a
# donor table, is what makes the package do the search.
cat("\n2. Donor transfer (donors found by the package)\n")
adjusted <- qmed_donor_transfer(rural, stations, centroid[["easting"]], centroid[["northing"]])
found <- step_value(adjusted, "donors")           # the station ids it chose, nearest first
# The report's own donors, for comparison only. They are not used as input.
printed_donors <- c("28055", "28024", "28058", "30005", "31023", "28070", "28008", "28011")
cat("  donors found:  ", paste(found, collapse = " "), "\n")
cat("  report Table 11:", paste(printed_donors, collapse = " "), "\n")
cat("  same donors:   ", identical(as.character(found), printed_donors), "\n")
# The weights come from the model error correlation between the subject and each donor, which
# falls with the distance between their centroids. They do not depend on the flow records.
table11 <- c(0.1068, 0.0896, 0.0556, 0.0677, 0.0506, 0.0558, 0.0246, 0.0314)
cat("  weights (package, then report Table 11)\n")
print(rbind(package = round(step_value(adjusted, "weights"), 4), report = table11), digits = 4)
# This one depends on the gauged records, so it is the first to move when the NRFA release
# differs from the one the report used.
compare("QMED after donors (m3/s)", adjusted@value, 3.797, 1e-3)

# ---- 3. Urban adjustment --------------------------------------------------------------------
# Applied to every catchment, gauged or not, after the donor step. It uses the subject's own
# URBEXT2015 and BFIHOST19SCALED.
cat("\n3. Urban adjustment (applied to all catchments)\n")
urban <- qmed_urban(adjusted, urbext = subject@values[["URBEXT2015"]],
                    generation = "2025", bfihost = subject@values[["BFIHOST19SCALED"]])
compare("QMED urban (m3/s)", urban@value, 4.406, 1e-3)

# ---- 4. Pooling group: the package selects it, with discordancy ----------------------------
# Stations are ranked by SDM5, a distance from the subject on its descriptors, and added
# nearest first until the group holds 800 station-years. The subject has no gauge here, so it is
# an ungauged group and no at-site record is weighted in.
cat("\n4. Pooling group (800 station-years, found by the package)\n")
group <- pooling_group(subject, stations, generation = "2025")
# The report's own group, for comparison only. A different NRFA release can change which
# stations qualify, so a mismatch is not necessarily an error.
printed_pool <- c("30004", "26013", "38002", "39033", "34012", "43014", "26003", "33032", "54036",
                  "33054", "7010", "36003", "36007", "53023", "39028", "38004")
cat("  stations found:  ", paste(group@members$id, collapse = " "), "\n")
cat("  report Table 12: ", paste(printed_pool, collapse = " "), "\n")
cat("  same stations:   ", identical(group@members$id, printed_pool), "\n\n")

# Discordancy measures how unlike the rest of the group a station's L-moments are (L-CV,
# L-skew and L-kurtosis together). Above the critical value for the group size the FEH advises
# looking at the station. The package keeps it and warns: dropping it is your call, made with
# pooling_group(..., exclude = "<id>").
cat("  Discordancy (Hosking and Wallis 1997), critical value for this group size:\n")
disc <- pooling_discordancy(group)
print(transform(disc, d = round(d, 3)), row.names = FALSE)

# Pool the group's L-moments into one growth curve, weighting each station by its record length
# and its distance. The fitted curve is the generalised logistic.
curve <- pooled_growth_curve(group)
cat(sprintf("\n  station-years in the group: %d\n", sum(group@members$n)))
compare("pooled L-CV (before urban)", curve@t2_pooled, 0.280, 2e-3)
compare("pooled L-skew", curve@t3, 0.134, 5e-3)
compare("L-CV urban", curve@t2, 0.271, 5e-3)       # pooled L-CV times 0.5269 ^ URBEXT2015
compare("kappa", curve@kappa, -0.134, 5e-3)        # the GLO shape parameter
compare("beta", curve@beta, 0.279, 1e-2)           # the GLO scale parameter

# ---- 5. Flood quantiles ---------------------------------------------------------------------
# The curve already carries the urban adjustment of L-CV, so it multiplies the urban QMED and no
# uaf is passed. Passing one as well would count the urban effect twice, and the package warns.
cat("\n5. Flood quantiles\n")
printed <- c("30" = 9.645, "100" = 12.227, "200" = 13.897, "1000" = 18.413)   # return period: m3/s
for (tt in as.numeric(names(printed))) {
  q <- flood_quantile(urban, curve, tt)   # QMED times the growth factor at return period tt
  compare(sprintf("Q%d (m3/s)", tt), q@value, printed[[as.character(tt)]], 1.5e-3)
}

# ---- Summary and provenance ----------------------------------------------------------------
cat(sprintf("\n%d of %d comparisons agree with the report within its own rounding.\n",
            sum(results$agrees), nrow(results)))
if (any(!results$agrees)) {
  cat("Differences:", paste(results$step[!results$agrees], collapse = "; "), "\n")
}
# Every estimate records its method generation, the coefficient files it used and any warnings.
# That record is what makes a result traceable to an equation in a report.
final <- flood_quantile(urban, curve, 100)
cat("\nThe 100-year flood, with its provenance:\n")
cat(sprintf("  %.3f m3/s, %s\n", final@value, final@provenance$generation))
cat("  coefficient files used:", paste(final@provenance$sources, collapse = ", "), "\n")
# No interval is given on a flood quantile: the sources held do not give the curve's uncertainty.
for (w in final@provenance$warnings) cat("  warning:", w, "\n")
