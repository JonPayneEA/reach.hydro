# Shared helpers for the HydroData tests.
#
# .make_mock_hydrodata() builds the real objects of reach.utils.
#
# class_name  Name without the Flode prefix: "Flow_Daily", "Rainfall_15min",
#             "PotEvap_Hourly" and so on.
# values      Values to use; n is then the length of values. Default: positive noise.
# quality     Quality flags, recycled to n. Default: about 15 per cent flagged.
# start       Start of the series; the step comes from the class unless freq is given.

.make_mock_hydrodata <- function(class_name, n = 100L, start = "2020-01-01", freq = NULL,
                                 values = NULL, quality = NULL) {
  if (is.null(freq)) {
    freq <- if (grepl("15min", class_name, fixed = TRUE)) "15 min"
            else if (grepl("Hourly", class_name, fixed = TRUE)) "hour"
            else "day"
  }
  if (!is.null(values)) n <- length(values)
  dts   <- seq(as.POSIXct(start, tz = "UTC"), by = freq, length.out = n)
  dates <- as.Date(dts, tz = "UTC")
  vals  <- if (is.null(values)) pmax(0, rnorm(n, mean = 5, sd = 2)) else values
  if (is.null(quality)) {
    quality <- sample(c("Good", "Suspect", "Missing"), n, replace = TRUE,
                      prob = c(0.85, 0.1, 0.05))
  }
  readings <- data.table::data.table(
    dateTime         = dts,
    date             = dates,
    value            = vals,
    measure_notation = rep("m", n),
    quality          = rep_len(quality, n)
  )
  make <- getExportedValue("reach.utils", paste0("Flode", class_name))
  args <- list(readings = readings, from_date = min(dates), to_date = max(dates))
  # 15-minute PET is always split from a coarser step and must say how.
  if (class_name == "PotEvap_15min") args$disagg_method <- "uniform_hourly"
  do.call(make, args)
}

.make_mock_flow_hd <- function(vals, start = "2020-10-01", freq = "day") {
  .make_mock_hydrodata("Flow_Daily", start = start, freq = freq, values = vals, quality = "Good")
}

.make_mock_rain_hd <- function(vals, start = "2020-10-01", freq = "day") {
  .make_mock_hydrodata("Rainfall_Daily", start = start, freq = freq, values = vals,
                       quality = "Good")
}
