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

args <- commandArgs(trailingOnly = TRUE)
nrfa_dir <- if (length(args)) args[[1]] else Sys.getenv("REACH_NRFA_DATA")
if (!nzchar(nrfa_dir)) {
  stop("Give the NRFA Peak Flow Dataset zip, its https address, or an unpacked folder, as the first ",
       "argument or in the REACH_NRFA_DATA environment variable. The script finds the donors and ",
       "the pooling group from it. It is not bundled with the package.", call. = FALSE)
}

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
step_value <- function(est, name) {
  s <- est@provenance$steps
  s[[which(vapply(s, function(x) x$step, character(1)) == name)]]$value
}

# ---- INPUT: the subject catchment's 2025 descriptors and centroid (Dover Beck at Lowdham) --
subject <- catchment_descriptors(
  AREA = 62.6725, SAAR9120 = 703, FARL2015 = 0.9972, FPEXT = 0.063,
  BFIHOST19SCALED = 0.689, URBEXT2015 = 0.0557)
centroid <- c(easting = 460975, northing = 351551)   # metres, British National Grid

cat("FEH 2025 statistical method: Dover Beck at Lowdham (report section 13.1)\n\n")
cat("Reading the Peak Flow Dataset from", nrfa_dir, "\n")
stations <- read_nrfa_peak_flows(nrfa_dir, suitable_for = "all")
cat(sprintf("  %d stations\n\n", nrow(stations@stations)))

# ---- 1. Rural QMED from the descriptors ----------------------------------------------------
# The report prints its constants to four decimals, so the exact equation differs from the
# printed 3.823 in the third place. The tolerance allows for that.
cat("1. QMED from catchment descriptors\n")
rural <- qmed_cds(subject, generation = "2025")
compare("QMED rural (m3/s)", rural@value, 3.823, 1e-3)
compare("95% interval, lower", rural@lower, 1.894, 2e-3)
compare("95% interval, upper", rural@upper, 7.718, 2e-3)

# ---- 2. Donor transfer: the package finds the eight nearest donors -------------------------
# It takes the nearest stations by centroid distance that are suitable for QMED, de-urbanises
# each donor's gauged QMED by its own urban adjustment factor, and weights them (report Table 11).
cat("\n2. Donor transfer (donors found by the package)\n")
adjusted <- qmed_donor_transfer(rural, stations, centroid[["easting"]], centroid[["northing"]])
found <- step_value(adjusted, "donors")
printed_donors <- c("28055", "28024", "28058", "30005", "31023", "28070", "28008", "28011")
cat("  donors found:  ", paste(found, collapse = " "), "\n")
cat("  report Table 11:", paste(printed_donors, collapse = " "), "\n")
cat("  same donors:   ", identical(as.character(found), printed_donors), "\n")
table11 <- c(0.1068, 0.0896, 0.0556, 0.0677, 0.0506, 0.0558, 0.0246, 0.0314)
cat("  weights (package, then report Table 11)\n")
print(rbind(package = round(step_value(adjusted, "weights"), 4), report = table11), digits = 4)
compare("QMED after donors (m3/s)", adjusted@value, 3.797, 1e-3)

# ---- 3. Urban adjustment --------------------------------------------------------------------
cat("\n3. Urban adjustment (applied to all catchments)\n")
urban <- qmed_urban(adjusted, urbext = subject@values[["URBEXT2015"]],
                    generation = "2025", bfihost = subject@values[["BFIHOST19SCALED"]])
compare("QMED urban (m3/s)", urban@value, 4.406, 1e-3)

# ---- 4. Pooling group: the package selects it, with discordancy ----------------------------
cat("\n4. Pooling group (800 station-years, found by the package)\n")
group <- pooling_group(subject, stations, generation = "2025")
printed_pool <- c("30004", "26013", "38002", "39033", "34012", "43014", "26003", "33032", "54036",
                  "33054", "7010", "36003", "36007", "53023", "39028", "38004")
cat("  stations found:  ", paste(group@members$id, collapse = " "), "\n")
cat("  report Table 12: ", paste(printed_pool, collapse = " "), "\n")
cat("  same stations:   ", identical(group@members$id, printed_pool), "\n\n")
cat("  Discordancy (Hosking and Wallis 1997), critical value for this group size:\n")
disc <- pooling_discordancy(group)
print(transform(disc, d = round(d, 3)), row.names = FALSE)

curve <- pooled_growth_curve(group)
cat(sprintf("\n  station-years in the group: %d\n", sum(group@members$n)))
compare("pooled L-CV (before urban)", curve@t2_pooled, 0.280, 2e-3)
compare("pooled L-skew", curve@t3, 0.134, 5e-3)
compare("L-CV urban", curve@t2, 0.271, 5e-3)
compare("kappa", curve@kappa, -0.134, 5e-3)
compare("beta", curve@beta, 0.279, 1e-2)

# ---- 5. Flood quantiles ---------------------------------------------------------------------
# The curve already carries the urban adjustment of L-CV, so it multiplies the urban QMED and no
# uaf is passed.
cat("\n5. Flood quantiles\n")
printed <- c("30" = 9.645, "100" = 12.227, "200" = 13.897, "1000" = 18.413)
for (tt in as.numeric(names(printed))) {
  q <- flood_quantile(urban, curve, tt)
  compare(sprintf("Q%d (m3/s)", tt), q@value, printed[[as.character(tt)]], 1.5e-3)
}

# ---- Summary and provenance ----------------------------------------------------------------
cat(sprintf("\n%d of %d comparisons agree with the report within its own rounding.\n",
            sum(results$agrees), nrow(results)))
if (any(!results$agrees)) {
  cat("Differences:", paste(results$step[!results$agrees], collapse = "; "), "\n")
}
final <- flood_quantile(urban, curve, 100)
cat("\nThe 100-year flood, with its provenance:\n")
cat(sprintf("  %.3f m3/s, %s\n", final@value, final@provenance$generation))
cat("  coefficient files used:", paste(final@provenance$sources, collapse = ", "), "\n")
for (w in final@provenance$warnings) cat("  warning:", w, "\n")
